{-# LANGUAGE NamedFieldPuns #-}

-- | Deterministic non-overlapping auto-fix engine applying 'PatchSafe' AST
-- edits right-to-left while skipping 'PatchPlaceholder', invalid-span, and
-- overlapping patches with explicit skip reasons.
module Strict.Diagnostics.Fix
  ( SpanValidationError (..)
  , renderSpanValidationError
  , PatchSkipReason (..)
  , ValidatedEdit (..)
  , SchedulerState (..)
  , FixResult (..)
  , frAppliedCount
  , frSkippedCount
  , FixDiffOutcome (..)
  , computeFixDiff
  , applySafeFixes
  , renderFixDiff
  ) where

import Data.Either (partitionEithers)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

-- | Validation failure raised when an 'EditPatch' target span cannot be safely
-- spliced into the source document.
data SpanValidationError
  = NegativeStartOffset !Int
  | InvertedSpanOffsets !Int !Int
  | EmptyEditSpan !Int
  | OutOfBoundsEndOffset !Int !Int
  deriving stock (Eq, Show)

-- | Render a 'SpanValidationError' into human-readable text.
renderSpanValidationError :: SpanValidationError -> Text
renderSpanValidationError = \case
  NegativeStartOffset sOff ->
    "Negative patch start offset: " <> T.pack (show sOff)
  InvertedSpanOffsets sOff eOff ->
    "Inverted patch span offsets: start "
      <> T.pack (show sOff)
      <> " > end "
      <> T.pack (show eOff)
  EmptyEditSpan off ->
    "Empty edit span at offset " <> T.pack (show off)
  OutOfBoundsEndOffset eOff docLen ->
    "Patch end offset "
      <> T.pack (show eOff)
      <> " exceeds document length "
      <> T.pack (show docLen)

-- | Explicit reason explaining why a 'Diagnostic' was not automatically fixed.
data PatchSkipReason
  = SkipNoPatches
  | SkipPlaceholderOnly !(NonEmpty EditPatch)
  | SkipInvalidSpan !EditPatch !SpanValidationError
  | SkipOverlapsApplied !EditPatch !EditPatch
  deriving stock (Eq, Show)

-- | Bounds-validated half-open edit span ready for overlap scheduling and
-- right-to-left splicing.
data ValidatedEdit = ValidatedEdit
  { veStart       :: !Int
  , veEnd         :: !Int
  , veReplacement :: !Text
  , vePatch       :: !EditPatch
  }
  deriving stock (Eq, Show)

-- | Explicit state machine for greedy non-overlapping interval scheduling.
data SchedulerState
  = SchedStart
  | SchedAfter !Int
  deriving stock (Eq, Show)

-- | Outcome of applying non-overlapping 'PatchSafe' rewrites across diagnostics.
data FixResult = FixResult
  { frFixedText :: !Text
  , frApplied   :: ![EditPatch]
  , frSkipped   :: ![(Diagnostic, PatchSkipReason)]
  }
  deriving stock (Eq, Show)

-- | Number of patches applied in a 'FixResult'.
frAppliedCount :: FixResult -> Int
frAppliedCount = length . frApplied

-- | Number of diagnostics skipped in a 'FixResult'.
frSkippedCount :: FixResult -> Int
frSkippedCount = length . frSkipped

-- | Explicit outcome of computing a unified line-level preview diff.
data FixDiffOutcome
  = DiffUnchanged
  | DiffUnified !Text
  deriving stock (Eq, Show)

data IndexedEdit = IndexedEdit
  { ieDiagIdx :: !Int
  , ieCandIdx :: !Int
  , ieDiag    :: !Diagnostic
  , ieEdit    :: !ValidatedEdit
  }
  deriving stock (Eq, Show)

data SchedAcc = SchedAcc
  { saState     :: !SchedulerState
  , saApplied   :: ![ValidatedEdit]
  , saDoneDiags :: !(Set Int)
  , saConflicts :: !(Map Int (Diagnostic, PatchSkipReason))
  }

-- | Apply deterministic non-overlapping 'PatchSafe' patches right-to-left so
-- character offsets remain exact across multiple rewrites.
applySafeFixes :: Text -> [Diagnostic] -> FixResult
applySafeFixes docText diags =
  let docLen = T.length docText
      indexedDiags = zip [0 :: Int ..] diags
      (preSkippedEntries, candidateGroups) =
        partitionEithers (map (classifyDiagnostic docLen docText) indexedDiags)
      preSkippedMap = Map.fromList preSkippedEntries
      sortedCandidates =
        L.sortOn
          (\IndexedEdit { ieDiagIdx, ieCandIdx, ieEdit = ValidatedEdit { veStart, veEnd } } ->
             (veStart, Down (veEnd - veStart), ieDiagIdx, ieCandIdx))
          (concat candidateGroups)
      initAcc = SchedAcc
        { saState     = SchedStart
        , saApplied   = []
        , saDoneDiags = Set.empty
        , saConflicts = Map.empty
        }
      finalAcc    = L.foldl' stepScheduler initAcc sortedCandidates
      descEdits   = saApplied finalAcc
      ascEdits    = reverse descEdits
      fixedTxt    = L.foldl' applyOneEdit docText descEdits
      appliedPs   = map vePatch ascEdits
      allSkipped  = Map.elems (Map.union preSkippedMap (saConflicts finalAcc))
  in FixResult
       { frFixedText = fixedTxt
       , frApplied   = appliedPs
       , frSkipped   = allSkipped
       }
  where
    classifyDiagnostic
      :: Int
      -> Text
      -> (Int, Diagnostic)
      -> Either (Int, (Diagnostic, PatchSkipReason)) [IndexedEdit]
    classifyDiagnostic docLen txt (diagIdx, diag) =
      case diagPatches diag of
        [] ->
          Left (diagIdx, (diag, SkipNoPatches))
        p0 : ps0 ->
          case filter (isPatchSafe . patchApplicability) (p0 : ps0) of
            [] ->
              Left (diagIdx, (diag, SkipPlaceholderOnly (p0 :| ps0)))
            sp0 : sps ->
              case partitionValidEdits docLen (sp0 :| sps) of
                Left (badPatch, valErr) ->
                  Left (diagIdx, (diag, SkipInvalidSpan badPatch valErr))
                Right validEdits ->
                  Right
                    [ IndexedEdit
                        { ieDiagIdx = diagIdx
                        , ieCandIdx = candIdx
                        , ieDiag    = diag
                        , ieEdit    = normalizeDeletionEdit txt ve
                        }
                    | (candIdx, ve) <- zip [0 :: Int ..] (NE.toList validEdits)
                    ]

    isPatchSafe :: PatchApplicability -> Bool
    isPatchSafe = \case
      PatchSafe        -> True
      PatchPlaceholder -> False

    partitionValidEdits
      :: Int
      -> NonEmpty EditPatch
      -> Either (EditPatch, SpanValidationError) (NonEmpty ValidatedEdit)
    partitionValidEdits docLen (p0 :| ps) =
      let firstRes = validatePatch docLen p0
          restOks  = mapMaybe (either (const Nothing) Just . validatePatch docLen) ps
      in case firstRes of
           Right ok0 ->
             Right (ok0 :| restOks)
           Left err0 ->
             case NE.nonEmpty restOks of
               Just nonEmptyOks -> Right nonEmptyOks
               Nothing          -> Left err0

    validatePatch :: Int -> EditPatch -> Either (EditPatch, SpanValidationError) ValidatedEdit
    validatePatch docLen p =
      let sp   = patchTargetSpan p
          sOff = posOffset (spanStart sp)
          eOff = posOffset (spanEnd sp)
      in if sOff < 0
           then Left (p, NegativeStartOffset sOff)
           else if eOff < sOff
             then Left (p, InvertedSpanOffsets sOff eOff)
             else if eOff == sOff
               then Left (p, EmptyEditSpan sOff)
               else if eOff > docLen
                 then Left (p, OutOfBoundsEndOffset eOff docLen)
                 else Right ValidatedEdit
                        { veStart       = sOff
                        , veEnd         = eOff
                        , veReplacement = patchReplacement p
                        , vePatch       = p
                        }

    canSchedule :: SchedulerState -> Int -> Bool
    canSchedule state startOff = case state of
      SchedStart       -> True
      SchedAfter endAt -> startOff >= endAt

    stepScheduler :: SchedAcc -> IndexedEdit -> SchedAcc
    stepScheduler acc IndexedEdit { ieDiagIdx, ieDiag, ieEdit }
      | Set.member ieDiagIdx (saDoneDiags acc) =
          acc
      | canSchedule (saState acc) (veStart ieEdit) =
          acc
            { saState     = SchedAfter (veEnd ieEdit)
            , saApplied   = ieEdit : saApplied acc
            , saDoneDiags = Set.insert ieDiagIdx (saDoneDiags acc)
            , saConflicts = Map.delete ieDiagIdx (saConflicts acc)
            }
      | otherwise =
          case listToMaybe (saApplied acc) of
            Just blockingVe ->
              acc
                { saConflicts =
                    Map.insertWith
                      (\_new old -> old)
                      ieDiagIdx
                      (ieDiag, SkipOverlapsApplied (vePatch ieEdit) (vePatch blockingVe))
                      (saConflicts acc)
                }
            Nothing ->
              acc

    applyOneEdit :: Text -> ValidatedEdit -> Text
    applyOneEdit txt ValidatedEdit { veStart, veEnd, veReplacement } =
      T.take veStart txt <> veReplacement <> T.drop veEnd txt

-- | Normalize deletion edits BEFORE overlap scheduling so surrounding
-- whitespace cleanup expands the half-open span directly and preserves true
-- character-range disjointness across all right-to-left splices.
normalizeDeletionEdit :: Text -> ValidatedEdit -> ValidatedEdit
normalizeDeletionEdit docText ve@ValidatedEdit { veStart, veEnd, veReplacement }
  | not (T.null veReplacement) = ve
  | otherwise =
      let before = T.take veStart docText
          after  = T.drop veEnd docText
      in if " " `T.isSuffixOf` before && " " `T.isPrefixOf` after
           then ve { veStart = veStart - 1 }
           else if (T.null before || "\n" `T.isSuffixOf` before) && " " `T.isPrefixOf` after
             then ve { veEnd = veEnd + 1 }
             else if " " `T.isSuffixOf` before
                  && any (`T.isPrefixOf` after) [".", ",", ";", "!", "?", ":"]
               then ve { veStart = veStart - 1 }
               else ve

-- | Compute a readable line-level preview diff for `--fix-dry-run`.
computeFixDiff :: FilePath -> Text -> Text -> FixDiffOutcome
computeFixDiff fp beforeTxt afterTxt
  | beforeTxt == afterTxt = DiffUnchanged
  | otherwise =
      let bLines = T.lines beforeTxt
          aLines = T.lines afterTxt
          maxLen = max (length bLines) (length aLines)
          pad xs n = xs <> replicate (n - length xs) ""
          pairs  = zipWith3 formatChange [1 :: Int ..] (pad bLines maxLen) (pad aLines maxLen)
          diffs  = concat pairs
      in DiffUnified $ T.unlines $
           [ "--- " <> T.pack fp
           , "+++ " <> T.pack fp <> " (fixed)"
           ] <> diffs
  where
    formatChange ln b a
      | b == a    = []
      | otherwise =
          [ "@@ line " <> T.pack (show ln) <> " @@"
          , "- " <> b
          , "+ " <> a
          ]

-- | Render a readable line-level preview diff for `--fix-dry-run`.
renderFixDiff :: FilePath -> Text -> Text -> Text
renderFixDiff fp beforeTxt afterTxt = case computeFixDiff fp beforeTxt afterTxt of
  DiffUnchanged   -> ""
  DiffUnified txt -> txt
