-- | Deterministic non-overlapping auto-fix engine applying 'PatchSafe' AST
-- edits right-to-left while skipping 'PatchPlaceholder' hints.
module Strict.Diagnostics.Fix
  ( FixResult (..)
  , applySafeFixes
  , renderFixDiff
  ) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

data FixResult = FixResult
  { frFixedText      :: !Text
  , frAppliedCount   :: !Int
  , frSkippedCount   :: !Int
  , frAppliedPatches :: ![EditPatch]
  }
  deriving stock (Eq, Show)

-- | Apply deterministic non-overlapping 'PatchSafe' patches right-to-left so
-- character offsets remain exact across multiple rewrites.
applySafeFixes :: Text -> [Diagnostic] -> FixResult
applySafeFixes docText diags =
  let safeCandidates =
        [ (sOff, eOff, p)
        | d <- diags
        , (p : _) <- [[p | p <- diagPatches d, patchApplicability p == PatchSafe]]
        , let sOff = posOffset (spanStart (patchTargetSpan p))
              eOff = posOffset (spanEnd (patchTargetSpan p))
        , sOff >= 0 && eOff > sOff && eOff <= T.length docText
        ]
      sortedAsc = sortOn (\(s, e, _) -> (s, Down (e - s))) safeCandidates
      nonOverlapping = selectNonOverlapping (-1) sortedAsc
      -- Apply right-to-left in descending start offset order
      descEdits = sortOn (\(s, _, _) -> Down s) nonOverlapping
      fixedTxt  = foldl applyOneEdit docText descEdits
      appliedPs = [p | (_, _, p) <- nonOverlapping]
      skipped   = length diags - length appliedPs
  in FixResult
       { frFixedText      = fixedTxt
       , frAppliedCount   = length appliedPs
       , frSkippedCount   = max 0 skipped
       , frAppliedPatches = appliedPs
       }
  where
    selectNonOverlapping :: Int -> [(Int, Int, EditPatch)] -> [(Int, Int, EditPatch)]
    selectNonOverlapping _ [] = []
    selectNonOverlapping lastEnd (item@(s, e, _) : rest)
      | s >= lastEnd = item : selectNonOverlapping e rest
      | otherwise    = selectNonOverlapping lastEnd rest

    applyOneEdit :: Text -> (Int, Int, EditPatch) -> Text
    applyOneEdit txt (sOff, eOff, EditPatch { patchReplacement = rep }) =
      let before0 = T.take sOff txt
          after0  = T.drop eOff txt
      in if T.null rep
           then cleanDeletionJoin before0 after0
           else before0 <> rep <> after0

    cleanDeletionJoin :: Text -> Text -> Text
    cleanDeletionJoin before after
      | (" " `T.isSuffixOf` before || T.null before || "\n" `T.isSuffixOf` before)
      , " " `T.isPrefixOf` after =
          before <> T.drop 1 after
      | " " `T.isSuffixOf` before
      , any (`T.isPrefixOf` after) [".", ",", ";", "!", "?", ":"] =
          T.dropEnd 1 before <> after
      | otherwise = before <> after

-- | Render a readable line-level preview diff for `--fix-dry-run`.
renderFixDiff :: FilePath -> Text -> Text -> Text
renderFixDiff fp beforeTxt afterTxt
  | beforeTxt == afterTxt = ""
  | otherwise =
      let bLines = T.lines beforeTxt
          aLines = T.lines afterTxt
          pairs  = zipWith3 formatChange [1 :: Int ..] (pad bLines maxLen) (pad aLines maxLen)
          maxLen = max (length bLines) (length aLines)
          pad xs n = xs <> replicate (n - length xs) ""
          diffs  = concat pairs
      in T.unlines $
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
