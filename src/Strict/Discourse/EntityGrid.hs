{-# LANGUAGE NamedFieldPuns #-}

-- | Barzilay & Lapata (2008) Entity-Grid discourse coherence representation:
-- constructs an (m sentences x n discourse entities) grammatical-role matrix
-- over {S, O, X, -}, extracts local role-transition probabilities P(r_t -> r_{t+1}),
-- and computes salience-weighted entity continuity scores.
module Strict.Discourse.EntityGrid
  ( GridCell (..)
  , renderGridCell
  , RoleTransitionClass (..)
  , classifyRoleTransition
  , GridScoreOutcome (..)
  , EntityGridResult (..)
  , analyzeEntityGrid
  , analyzeEntityGridSegmented
  , renderEntityGridTable
  ) where

import Data.List (nub, sortOn)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Semigroup (sconcat)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Env.SymbolTable
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Barzilay & Lapata (2008) grammatical role lattice per (sentence, entity) cell:
--   GridS (Subject) > GridO (Object) > GridX (Oblique) > GridAbsent (-)
data GridCell
  = GridAbsent
  | GridX
  | GridO
  | GridS
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderGridCell :: GridCell -> Text
renderGridCell = \case
  GridS      -> "S"
  GridO      -> "O"
  GridX      -> "X"
  GridAbsent -> "-"

roleToCell :: GramRole -> GridCell
roleToCell = \case
  RoleSubj    -> GridS
  RoleObj     -> GridO
  RoleOblique -> GridX

-- | Semantic classification of a 2-sentence entity role transition @(r_t, r_{t+1})@.
data RoleTransitionClass
  = TrInactive
  | TrCoherent
  | TrIntroduction
  | TrDrop
  | TrObliqueDemotion
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Exhaustive 16-case automaton classifying local Barzilay-Lapata transitions.
classifyRoleTransition :: GridCell -> GridCell -> RoleTransitionClass
classifyRoleTransition prev next = case prev of
  GridAbsent -> case next of
    GridAbsent -> TrInactive
    GridS      -> TrIntroduction
    GridO      -> TrIntroduction
    GridX      -> TrIntroduction
  GridS -> case next of
    GridAbsent -> TrDrop
    GridS      -> TrCoherent
    GridO      -> TrCoherent
    GridX      -> TrCoherent
  GridO -> case next of
    GridAbsent -> TrDrop
    GridS      -> TrCoherent
    GridO      -> TrCoherent
    GridX      -> TrObliqueDemotion
  GridX -> case next of
    GridAbsent -> TrDrop
    GridS      -> TrCoherent
    GridO      -> TrCoherent
    GridX      -> TrObliqueDemotion

isActiveTransition :: RoleTransitionClass -> Bool
isActiveTransition = \case
  TrInactive        -> False
  TrCoherent        -> True
  TrIntroduction    -> True
  TrDrop            -> True
  TrObliqueDemotion -> True

isCoherentTransition :: RoleTransitionClass -> Bool
isCoherentTransition = \case
  TrInactive        -> False
  TrCoherent        -> True
  TrIntroduction    -> False
  TrDrop            -> False
  TrObliqueDemotion -> False

-- | Explicit outcome of Entity-Grid coherence scoring, separating degenerate
-- short or disjoint grids from numerically scored segments.
data GridScoreOutcome
  = GridTooFewSentences
  | GridNoActiveTransitions
  | GridScored !Double !Double
  deriving stock (Eq, Show)

data EntityGridResult = EntityGridResult
  { egrEntities          :: ![Text]
  , egrMatrix            :: ![[GridCell]] -- ^ Rows = sentences, Columns = egrEntities
  , egrTransitionProbs   :: !(Map (GridCell, GridCell) Double)
  , egrCoherenceScore    :: !Double       -- ^ \Phi_{EG} \in [0, 1]
  , egrSingleMentionRate :: !Double       -- ^ Fraction of entities appearing only once (ephemeral bursts)
  , egrDiagnostics       :: ![Diagnostic]
  }
  deriving stock (Eq, Show)

-- | Construct and score the Barzilay-Lapata Entity Grid for a sequence of
-- parsed sentences in a section.
analyzeEntityGrid :: SymbolTable -> Map Text SymbolId -> FilePath -> [SentenceLF] -> EntityGridResult
analyzeEntityGrid symTbl boundDefs fp sentences =
  case NE.nonEmpty sentences of
    Nothing      -> analyzeEntityGridSegmented symTbl boundDefs fp []
    Just sentsNE -> analyzeEntityGridSegmented symTbl boundDefs fp [sentsNE]

-- | Segment-aware Entity Grid analysis: builds the section-wide grammatical-role
-- matrix for telemetry while checking local role incoherence ('E406_EntityGridIncoherence')
-- strictly within contiguous Grosz & Sidner (1986) discourse segments (so independent
-- bullet list items do not emit spurious cross-bullet incoherence warnings).
analyzeEntityGridSegmented
  :: SymbolTable
  -> Map Text SymbolId
  -> FilePath
  -> [NonEmpty SentenceLF]
  -> EntityGridResult
analyzeEntityGridSegmented symTbl boundDefs _fp segments =
  case NE.nonEmpty segments of
    Nothing ->
      EntityGridResult [] [] Map.empty 1.0 0.0 []
    Just segsNE ->
      let allSentsNE = sconcat segsNE
          (entities, matrix, transProbs, scoreOutcome, singleRate) =
            scoreGrid allSentsNE
          diags = concatMap checkSegment segments
      in EntityGridResult
           { egrEntities          = entities
           , egrMatrix            = matrix
           , egrTransitionProbs   = transProbs
           , egrCoherenceScore    = outcomeToCoherence scoreOutcome
           , egrSingleMentionRate = singleRate
           , egrDiagnostics       = diags
           }
  where
    outcomeToCoherence :: GridScoreOutcome -> Double
    outcomeToCoherence = \case
      GridTooFewSentences     -> 1.0
      GridNoActiveTransitions -> 0.0
      GridScored coh _single  -> coh

    checkSegment :: NonEmpty SentenceLF -> [Diagnostic]
    checkSegment segNE =
      let segLen = NE.length segNE
      in if segLen >= 3
           then
             let (_ents, _mat, _probs, segOutcome, _single) = scoreGrid segNE
             in case segOutcome of
                  GridTooFewSentences     -> []
                  GridNoActiveTransitions -> []
                  GridScored segScore segSingleRate
                    | segScore < 0.15 && segSingleRate > 0.75 ->
                        let sp = sentenceSpan (NE.head segNE) (NE.last segNE)
                        in [ Diagnostic
                               { diagCode = E406_EntityGridIncoherence
                               , diagSeverity = SevWarning
                               , diagSpan = sp
                               , diagHeadline =
                                   "Low Entity-Grid local role continuity (\\Phi_EG = "
                                   <> formatScore segScore <> ", ephemeral-entity rate = "
                                   <> formatScore segSingleRate <> ")"
                               , diagExplanation =
                                   "Barzilay & Lapata (2008) Entity-Grid analysis shows sparse S/O/X role "
                                   <> "chains across " <> T.pack (show segLen)
                                   <> " sentences: most discourse referents appear as isolated (-, S/O, -) "
                                   <> "bursts rather than sustained grammatical centers."
                               , diagAlgorithm = "Barzilay-Lapata Entity Grid (T-RoleGrid)"
                               , diagPatches = []
                               }
                           ]
                    | otherwise -> []
           else []

    scoreGrid :: NonEmpty SentenceLF -> ([Text], [[GridCell]], Map (GridCell, GridCell) Double, GridScoreOutcome, Double)
    scoreGrid sentsNE =
      let sents = NE.toList sentsNE
          sentEntMaps :: [Map Text GridCell]
          sentEntMaps = map extractSentenceRoles sents

          allEntitiesRaw = nub $ concatMap Map.keys sentEntMaps
          entityFreq e = length (filter (\m -> Map.findWithDefault GridAbsent e m /= GridAbsent) sentEntMaps)
          entities = sortOn (Down . entityFreq) allEntitiesRaw

          matrix :: [[GridCell]]
          matrix =
            [ [ Map.findWithDefault GridAbsent e rowMap | e <- entities ]
            | rowMap <- sentEntMaps
            ]

          columns :: [[GridCell]]
          columns =
            [ [ Map.findWithDefault GridAbsent e rowMap | rowMap <- sentEntMaps ]
            | e <- entities
            ]

          transitions :: [(GridCell, GridCell)]
          transitions = concatMap (\col -> zip col (drop 1 col)) columns
          totalTrans  = max 1 (length transitions)

          transCounts :: Map (GridCell, GridCell) Int
          transCounts = L.foldl' (\acc tr -> Map.insertWith (+) tr 1 acc) Map.empty transitions

          transProbs :: Map (GridCell, GridCell) Double
          transProbs = Map.map (\c -> fromIntegral c / fromIntegral totalTrans) transCounts

          classifiedTransitions =
            [ classifyRoleTransition prevCell nextCell
            | (prevCell, nextCell) <- transitions
            ]
          activeTransitions   = filter isActiveTransition classifiedTransitions
          coherentTransitions = filter isCoherentTransition activeTransitions

          singleMentions = length [e | e <- entities, entityFreq e == 1]
          singleRate
            | null entities = 0.0
            | otherwise     = fromIntegral singleMentions / fromIntegral (length entities)

          outcome
            | NE.length sentsNE <= 1 = GridTooFewSentences
            | null activeTransitions = GridNoActiveTransitions
            | otherwise =
                let coh = fromIntegral (length coherentTransitions) / fromIntegral (length activeTransitions)
                in GridScored coh singleRate
      in (entities, matrix, transProbs, outcome, singleRate)

    extractSentenceRoles :: SentenceLF -> Map Text GridCell
    extractSentenceRoles sLF =
      let ents = concatMap clauseEntities (NE.toList (sentenceClauses sLF))
      in L.foldl' insertHighestRole Map.empty ents

    insertHighestRole :: Map Text GridCell -> EntityRef -> Map Text GridCell
    insertHighestRole m ent =
      case entStatus ent of
        Grounded {}       -> insertKey (entityCanonicalKey ent)
        BoundAlias {}     -> insertKey (entityCanonicalKey ent)
        StdPrimitive {}   -> insertKey (entityCanonicalKey ent)
        AutonymousCode {} -> insertKey (entityCanonicalKey ent)
        OpenTerm {}       -> insertKey (entityCanonicalKey ent)
        UnboundMetaphor meta ->
          case Map.lookup (T.toCaseFold meta) boundDefs of
            Just (SymbolId sid) -> insertKey ("sym:" <> T.toCaseFold sid)
            Nothing             -> insertKey (entityCanonicalKey ent)
        Deictic dk -> case dk of
          BareDemonstrative {}    -> m
          PersonalAnaphor {}      -> m
          DiscourseParticipant {} -> insertKey (entityCanonicalKey ent)
          DetDemonstrative {} ->
            let k = case listToMaybe (lookupByHeadNoun (entHeadLemma ent) symTbl) of
                  Just se -> "sym:" <> T.toCaseFold (unSymbolId (symId se))
                  Nothing -> entityCanonicalKey ent
            in insertKey k
      where
        cell = roleToCell (entRole ent)
        insertKey k = Map.insertWith max k cell m

    sentenceSpan :: SentenceLF -> SentenceLF -> Span
    sentenceSpan firstS lastS =
      let firstClause = NE.head (sentenceClauses firstS)
          lastClause  = NE.last (sentenceClauses lastS)
      in mergeSpan (clfSpan firstClause) (clfSpan lastClause)

    formatScore :: Double -> Text
    formatScore x =
      let scaled = round (x * 100) :: Int
          sign   = if scaled < 0 then "-" else ""
          mag    = abs scaled
      in sign
           <> T.pack (show (mag `quot` 100))
           <> "."
           <> T.justifyRight 2 '0' (T.pack (show (mag `rem` 100)))

-- | Render a compact ASCII visualization of the Entity Grid for CLI inspection.
renderEntityGridTable :: EntityGridResult -> Text
renderEntityGridTable EntityGridResult { egrEntities, egrMatrix }
  | null egrEntities = "(empty entity grid)"
  | otherwise =
      let cols   = take 8 egrEntities
          labels = map shortEntityLabel cols
          widths = [ max 4 (T.length lbl) | lbl <- labels ]
          header = "Sent | " <> T.intercalate "  " [ T.justifyLeft w ' ' l | (w, l) <- zip widths labels ]
          sep    = T.replicate (T.length header) "-"
          rows   =
            [ T.justifyLeft 4 ' ' ("S" <> T.pack (show idx)) <> " | "
              <> T.intercalate "  "
                   [ T.justifyLeft w ' ' (renderGridCell c)
                   | (w, c) <- zip widths (take 8 row)
                   ]
            | (idx, row) <- zip [1 :: Int ..] egrMatrix
            ]
      in T.unlines (header : sep : rows)
  where
    shortEntityLabel k =
      let stripped = snd (T.breakOnEnd ":" k)
      in T.take 12 (if T.null stripped then k else stripped)
