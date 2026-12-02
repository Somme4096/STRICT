-- | Barzilay & Lapata (2008) Entity-Grid discourse coherence representation:
-- constructs an (m sentences x n discourse entities) grammatical-role matrix
-- over {S, O, X, -}, extracts local role-transition probabilities P(r_t -> r_{t+1}),
-- and computes salience-weighted entity continuity scores.
module Strict.Discourse.EntityGrid
  ( GridCell (..)
  , renderGridCell
  , EntityGridResult (..)
  , analyzeEntityGrid
  , analyzeEntityGridSegmented
  , renderEntityGridTable
  ) where

import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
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
  analyzeEntityGridSegmented symTbl boundDefs fp
    [ (idx == 0, s) | (idx, s) <- zip [0 :: Int ..] sentences ]

-- | Segment-aware Entity Grid analysis: builds the section-wide grammatical-role
-- matrix for telemetry while checking local role incoherence ('E406_EntityGridIncoherence')
-- strictly within contiguous Grosz & Sidner (1986) discourse segments (so independent
-- bullet list items do not emit spurious cross-bullet incoherence warnings).
analyzeEntityGridSegmented
  :: SymbolTable
  -> Map Text SymbolId
  -> FilePath
  -> [(Bool, SentenceLF)]
  -> EntityGridResult
analyzeEntityGridSegmented symTbl boundDefs fp segSentences
  | null sentences = EntityGridResult [] [] Map.empty 1.0 0.0 []
  | otherwise =
      let (entities, matrix, transProbs, coherenceScore, singleRate) =
            scoreGrid sentences
          segments = splitIntoProseSegments segSentences
          diags = concatMap checkSegment segments
      in EntityGridResult
           { egrEntities          = entities
           , egrMatrix            = matrix
           , egrTransitionProbs   = transProbs
           , egrCoherenceScore    = coherenceScore
           , egrSingleMentionRate = singleRate
           , egrDiagnostics       = diags
           }
  where
    sentences = map snd segSentences

    splitIntoProseSegments :: [(Bool, SentenceLF)] -> [[SentenceLF]]
    splitIntoProseSegments [] = []
    splitIntoProseSegments ((_, firstS) : rest) =
      let (cont, remSegs) = break fst rest
      in (firstS : map snd cont) : splitIntoProseSegments remSegs

    checkSegment :: [SentenceLF] -> [Diagnostic]
    checkSegment seg = case seg of
      (sFirst : _)
        | length seg >= 3 ->
            let (_, _, _, segScore, segSingleRate) = scoreGrid seg
            in if segScore < 0.15 && segSingleRate > 0.75
                 then
                   let sp = sentenceSpan fp sFirst (last seg)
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
                              <> "chains across " <> T.pack (show (length seg))
                              <> " sentences: most discourse referents appear as isolated (-, S/O, -) "
                              <> "bursts rather than sustained grammatical centers."
                          , diagAlgorithm = "Barzilay-Lapata Entity Grid (T-RoleGrid)"
                          , diagPatches = []
                          }
                      ]
                 else []
      _ -> []

    scoreGrid :: [SentenceLF] -> ([Text], [[GridCell]], Map (GridCell, GridCell) Double, Double, Double)
    scoreGrid sents =
      let sentEntMaps :: [Map Text GridCell]
          sentEntMaps = map extractSentenceRoles sents

          allEntitiesRaw = nub $ concatMap Map.keys sentEntMaps
          entityFreq e = length [() | m <- sentEntMaps, Map.findWithDefault GridAbsent e m /= GridAbsent]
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
          transCounts = foldr (\tr -> Map.insertWith (+) tr 1) Map.empty transitions

          transProbs :: Map (GridCell, GridCell) Double
          transProbs = Map.map (\c -> fromIntegral c / fromIntegral totalTrans) transCounts

          activeTransitions = [ tr | tr@(a, b) <- transitions, a /= GridAbsent || b /= GridAbsent ]
          coherentActive =
            [ tr
            | tr <- activeTransitions
            , tr `elem`
                [ (GridS, GridS), (GridS, GridO), (GridS, GridX)
                , (GridO, GridS), (GridO, GridO), (GridX, GridS), (GridX, GridO)
                ]
            ]
          coherenceScore
            | length sents <= 1 = 1.0
            | null activeTransitions = 0.0
            | otherwise =
                fromIntegral (length coherentActive) / fromIntegral (length activeTransitions)

          singleMentions = length [e | e <- entities, entityFreq e == 1]
          singleRate
            | null entities = 0.0
            | otherwise     = fromIntegral singleMentions / fromIntegral (length entities)
      in (entities, matrix, transProbs, coherenceScore, singleRate)

    extractSentenceRoles :: SentenceLF -> Map Text GridCell
    extractSentenceRoles sLF =
      let ents = concatMap clauseEntities (sentenceClauses sLF)
      in foldr insertHighestRole Map.empty ents

    insertHighestRole :: EntityRef -> Map Text GridCell -> Map Text GridCell
    insertHighestRole ent m =
      case entStatus ent of
        Deictic (BareDemonstrative _) -> m
        Deictic (PersonalAnaphor _)   -> m
        Deictic (DetDemonstrative _)  ->
          let k = case lookupByHeadNoun (entHeadLemma ent) symTbl of
                (se : _) -> "sym:" <> T.toCaseFold (unSymbolId (symId se))
                []       -> entityCanonicalKey ent
          in Map.insertWith max k (roleToCell (entRole ent)) m
        UnboundMetaphor meta
          | Just (SymbolId sid) <- Map.lookup (T.toCaseFold meta) boundDefs ->
              Map.insertWith max ("sym:" <> T.toCaseFold sid) (roleToCell (entRole ent)) m
        _ ->
          let k = entityCanonicalKey ent
              r = roleToCell (entRole ent)
          in Map.insertWith max k r m

    sentenceSpan :: FilePath -> SentenceLF -> SentenceLF -> Span
    sentenceSpan defFp firstS lastS =
      case (sentenceClauses firstS, reverse (sentenceClauses lastS)) of
        (c1 : _, cN : _) -> mergeSpan (clfSpan c1) (clfSpan cN)
        _                -> dummySpan defFp

    formatScore :: Double -> Text
    formatScore x =
      let scaled = round (x * 100) :: Int
      in T.pack (show (scaled `div` 100)) <> "."
         <> T.justifyRight 2 '0' (T.pack (show (scaled `mod` 100)))

-- | Render a compact ASCII visualization of the Entity Grid for CLI inspection.
renderEntityGridTable :: EntityGridResult -> Text
renderEntityGridTable EntityGridResult {..}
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
