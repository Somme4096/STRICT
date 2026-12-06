{-# LANGUAGE NamedFieldPuns #-}

-- | Bottom-up CKY tabular chart parser equipped with Eisner (1996) normal-form
-- constraints, alpha-modulo semantic equivalence quotienting, and maximal-span
-- chunk recovery.
module Strict.Syntax.ChartNF
  ( RawCKYMeasure (..)
  , ParseStatus (..)
  , ChunkPriority (..)
  , ChartCell (..)
  , ChartStats (..)
  , ParseOutcome (..)
  , poPrimaryLF
  , parseSentenceChartNF
  , parseSentenceChartNFWith
  ) where

import Data.List (nubBy, sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (LexiconPolicy, emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Syntax.CCG
import Strict.Types.Span

-- | Explicit outcome of optional unconstrained CKY spurious-ambiguity measurement.
data RawCKYMeasure
  = RawNotRequested
  | RawSkippedTooLong !Int
  | RawCompleted !Int
  deriving stock (Eq, Show)

-- | Explicit algebraic classification of CKY parse results.
data ParseStatus
  = ParseUnique !SentenceLF
  | ParseAmbiguous !(NonEmpty SentenceLF)
  | ParseRecovered !SentenceLF
  | ParseFailedNoFragment
  deriving stock (Eq, Show)

-- | Priority ordering of categorial projections during maximal-span fragment recovery.
data ChunkPriority
  = PrioNone
  | PrioNom
  | PrioNP
  | PrioVP
  | PrioSent
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Span-indexed chart derivation candidate used in maximal-projection recovery.
data ChartCell = ChartCell
  { ccStart :: !Int
  , ccEnd   :: !Int
  , ccDeriv :: !Deriv
  }
  deriving stock (Eq, Show)

data ChartStats = ChartStats
  { csNumTokens          :: !Int
  , csRawCKYRootParses   :: !Int -- ^ Unconstrained CKY S-derivations (includes spurious ambiguity)
  , csRawMeasure         :: !RawCKYMeasure
  , csEisnerNFRootParses :: !Int -- ^ Derivations surviving Eisner (1996) normal-form filter
  , csSemanticClasses    :: !Int -- ^ Distinct denotational SemSig equivalence classes
  , csTotalChartEdges    :: !Int -- ^ Total normal-form edges populated across triangular chart
  , csRecoveredFallback  :: !Bool
  }
  deriving stock (Eq, Show)

data ParseOutcome = ParseOutcome
  { poStatus         :: !ParseStatus
  , poAllDistinctLFs :: ![SentenceLF]
  , poDiagnostics    :: ![Diagnostic]
  , poStats          :: !ChartStats
  }
  deriving stock (Eq, Show)

-- | Total accessor extracting the primary 'SentenceLF' from a 'ParseOutcome'.
poPrimaryLF :: ParseOutcome -> Maybe SentenceLF
poPrimaryLF ParseOutcome { poStatus } = case poStatus of
  ParseUnique lf        -> Just lf
  ParseAmbiguous lfs    -> Just (NE.head lfs)
  ParseRecovered lf     -> Just lf
  ParseFailedNoFragment -> Nothing

-- | Parse a tokenized sentence using CKY dynamic programming with Eisner (1996)
-- normal-form constraints, quotienting root S derivations by 'SemSig'.
parseSentenceChartNF
  :: SymbolTable
  -> Bool -- ^ Also run unconstrained CKY pass to measure spurious ambiguity compression
  -> NonEmpty Token
  -> ParseOutcome
parseSentenceChartNF = parseSentenceChartNFWith emptyLexiconPolicy

-- | Policy-aware variant of 'parseSentenceChartNF'.
parseSentenceChartNFWith
  :: LexiconPolicy
  -> SymbolTable
  -> Bool
  -> NonEmpty Token
  -> ParseOutcome
parseSentenceChartNFWith lexPol symTbl measureRaw toksNE =
  let firstTok  = NE.head toksNE
      lastTok   = NE.last toksNE
      supertags = supertagSentenceWith lexPol symTbl (NE.toList toksNE)
      n         = length supertags
      nfChart   = buildCKYChart lexPol symTbl True supertags
      rootCells = Map.findWithDefault [] (0, n) nfChart
      nfRootsDecl = mapMaybe extractRootSent rootCells
      nfRootsImp  = concatMap (mapMaybe extractRootSent . imperativeRootShift) rootCells
      nfRoots     = if null nfRootsDecl then nfRootsImp else nfRootsDecl
      totalEdges  = sum (map length (Map.elems nfChart))
      -- Quotient root derivations by canonical SemSig
      bySemSig :: Map SemSig (SentenceLF, Deriv)
      bySemSig = Map.fromListWith (\_old new -> new)
        [ (sentenceSemSig sLF, (sLF, d))
        | (sLF, d) <- reverse nfRoots
        ]
      distinctLFs = sortOn (length . dischargeSentenceEffects) (map fst (Map.elems bySemSig))
      numClasses  = Map.size bySemSig
      fullSpan    = mergeSpan (tokSpan firstTok) (tokSpan lastTok)
  in case distinctLFs of
       (primaryLF : restLFs) ->
         let rawMeasure
               | not measureRaw = RawNotRequested
               | n > 16         = RawSkippedTooLong n
               | otherwise =
                   let rawChart = buildCKYChart lexPol symTbl False supertags
                       rawCells = Map.findWithDefault [] (0, n) rawChart
                       rawCnt   = length (mapMaybe extractRootCat rawCells)
                   in RawCompleted rawCnt
             rawRoots = case rawMeasure of
               RawNotRequested     -> 0
               RawSkippedTooLong {} -> 0
               RawCompleted cnt    -> cnt
             clauseDiags = dischargeSentenceEffects primaryLF
             (status, ambigDiag) = case restLFs of
               [] -> (ParseUnique primaryLF, [])
               (secondLF : moreLFs) ->
                 ( ParseAmbiguous (primaryLF :| (secondLF : moreLFs))
                 , [mkAmbiguityDiag fullSpan primaryLF restLFs (length nfRoots)]
                 )
         in ParseOutcome
              { poStatus         = status
              , poAllDistinctLFs = distinctLFs
              , poDiagnostics    = clauseDiags <> ambigDiag
              , poStats          = ChartStats
                  { csNumTokens          = n
                  , csRawCKYRootParses   = max rawRoots (length nfRoots)
                  , csRawMeasure         = rawMeasure
                  , csEisnerNFRootParses = length nfRoots
                  , csSemanticClasses    = numClasses
                  , csTotalChartEdges    = totalEdges
                  , csRecoveredFallback  = False
                  }
              }
       [] ->
         -- Maximal-projection chunk recovery over populated chart spans
         let (mFallbackLF, fbDiags) = recoverMaximalProjections fullSpan nfChart
             (status, lfs) = case mFallbackLF of
               Just fbLF -> (ParseRecovered fbLF, [fbLF])
               Nothing   -> (ParseFailedNoFragment, [])
             rawMeasure
               | not measureRaw = RawNotRequested
               | n > 16         = RawSkippedTooLong n
               | otherwise      = RawCompleted 0
         in ParseOutcome
              { poStatus         = status
              , poAllDistinctLFs = lfs
              , poDiagnostics    = fbDiags
              , poStats          = ChartStats
                  { csNumTokens          = n
                  , csRawCKYRootParses   = 0
                  , csRawMeasure         = rawMeasure
                  , csEisnerNFRootParses = 0
                  , csSemanticClasses    = 0
                  , csTotalChartEdges    = totalEdges
                  , csRecoveredFallback  = True
                  }
              }

extractRootCat :: Deriv -> Maybe Deriv
extractRootCat d = case drvCat d of
  CatS           -> Just d
  CatN {}        -> Nothing
  CatNP {}       -> Nothing
  CatPP {}       -> Nothing
  CatComma       -> Nothing
  CatAliasMarker -> Nothing
  Slash {}       -> Nothing

extractRootSent :: Deriv -> Maybe (SentenceLF, Deriv)
extractRootSent d = case drvCat d of
  CatS -> case drvSem d of
    SemSent sLF        -> Just (sLF, d)
    SemNom {}          -> Nothing
    SemNP {}           -> Nothing
    SemDet {}          -> Nothing
    SemMod {}          -> Nothing
    SemVP {}           -> Nothing
    SemTrans {}        -> Nothing
    SemCopulaAdj {}    -> Nothing
    SemPrep {}         -> Nothing
    SemGerund {}       -> Nothing
    SemDiscourseMod {} -> Nothing
    SemCondSub {}      -> Nothing
    SemSentMod {}      -> Nothing
    SemCoordConj {}    -> Nothing
    SemCoordPart {}    -> Nothing
    SemPunct           -> Nothing
    SemAliasBind       -> Nothing
    SemBindPart {}     -> Nothing
  CatN {}        -> Nothing
  CatNP {}       -> Nothing
  CatPP {}       -> Nothing
  CatComma       -> Nothing
  CatAliasMarker -> Nothing
  Slash {}       -> Nothing

-- | Triangular CKY chart indexed by half-open token intervals (i, j) with
-- 0 <= i < j <= n. Cell deduplication preserves distinct (Cat, RuleTag, SemSig)
-- states when @enforceNF@ is True, and distinct derivation histories when False.
buildCKYChart :: LexiconPolicy -> SymbolTable -> Bool -> [[Deriv]] -> Map (Int, Int) [Deriv]
buildCKYChart lexPol symTbl enforceNF lexCells =
  let n = length lexCells
      initChart = Map.fromList
        [ ((i, i + 1), tags)
        | (i, tags) <- zip [0 ..] lexCells
        ]
  in List.foldl' (fillSpanLength n) initChart [2 .. n]
  where
    fillSpanLength :: Int -> Map (Int, Int) [Deriv] -> Int -> Map (Int, Int) [Deriv]
    fillSpanLength n chart len =
      List.foldl' (fillCell len) chart [0 .. n - len]

    fillCell :: Int -> Map (Int, Int) [Deriv] -> Int -> Map (Int, Int) [Deriv]
    fillCell len chart i =
      let j = i + len
          rawCombined0 =
            [ d
            | k <- [i + 1 .. j - 1]
            , l <- Map.findWithDefault [] (i, k) chart
            , r <- Map.findWithDefault [] (k, j) chart
            , d <- tryCombineBinaryWith lexPol symTbl enforceNF l r
            ]
          rawCombined = rawCombined0 <> concatMap chierchiaBareShift rawCombined0
          pruned =
            if enforceNF
              then pruneCellNF rawCombined
              else take 48 rawCombined
      in if null pruned
           then chart
           else Map.insert (i, j) pruned chart

    -- Deduplicate identical (Cat, RuleTag, semantic-projection) within a chart cell
    -- while keeping distinct attachment structures alive!
    pruneCellNF :: [Deriv] -> [Deriv]
    pruneCellNF ds = take 24 $ nubBy sameCellState ds

    sameCellState :: Deriv -> Deriv -> Bool
    sameCellState d1 d2 =
      drvCat d1 == drvCat d2
      && drvRule d1 == drvRule d2
      && sameSemProjection (drvSem d1) (drvSem d2)

    sameSemProjection :: SemVal -> SemVal -> Bool
    sameSemProjection s1 s2 = case s1 of
      SemSent lf1 -> case s2 of
        SemSent lf2        -> sentenceSemSig lf1 == sentenceSemSig lf2
        SemNom {}          -> False
        SemNP {}           -> False
        SemDet {}          -> False
        SemMod {}          -> False
        SemVP {}           -> False
        SemTrans {}        -> False
        SemCopulaAdj {}    -> False
        SemPrep {}         -> False
        SemGerund {}       -> False
        SemDiscourseMod {} -> False
        SemCondSub {}      -> False
        SemSentMod {}      -> False
        SemCoordConj {}    -> False
        SemCoordPart {}    -> False
        SemPunct           -> False
        SemAliasBind       -> False
        SemBindPart {}     -> False
      SemNom {}          -> s1 == s2
      SemNP {}           -> s1 == s2
      SemDet {}          -> s1 == s2
      SemMod {}          -> s1 == s2
      SemVP {}           -> s1 == s2
      SemTrans {}        -> s1 == s2
      SemCopulaAdj {}    -> s1 == s2
      SemPrep {}         -> s1 == s2
      SemGerund {}       -> s1 == s2
      SemDiscourseMod {} -> s1 == s2
      SemCondSub {}      -> s1 == s2
      SemSentMod {}      -> s1 == s2
      SemCoordConj {}    -> s1 == s2
      SemCoordPart {}    -> s1 == s2
      SemPunct           -> s1 == s2
      SemAliasBind       -> s1 == s2
      SemBindPart {}     -> s1 == s2

mkAmbiguityDiag :: Span -> SentenceLF -> [SentenceLF] -> Int -> Diagnostic
mkAmbiguityDiag sp lf1 rest nfCount =
  let readings = map summarizeReading (lf1 : take 2 rest)
  in Diagnostic
       { diagCode = E102_StructuralAmbiguity
       , diagSeverity = SevWarning
       , diagSpan = sp
       , diagHeadline =
           "Genuine structural attachment ambiguity (" <> T.pack (show (1 + length rest))
           <> " non-isomorphic logical forms survived Eisner NF)"
       , diagExplanation =
           "After Eisner (1996) normal-form filtering (" <> T.pack (show nfCount)
           <> " normal-form trees) and \\alpha-equivalence quotienting on SemSig, "
           <> "multiple incompatible predicate-argument / modifier attachments remain: "
           <> T.intercalate "  VS  " readings
           <> ". Disambiguate modifier attachment via punctuation or fronting."
       , diagAlgorithm = "Eisner Normal-Form CKY + SemSig Quotienting (T-UniqueLF)"
       , diagPatches = []
       }
  where
    summarizeReading :: SentenceLF -> Text
    summarizeReading s =
      let atts = concatMap clfAttachments (sentenceClauses s)
          attTxt =
            if null atts
              then "base-predication"
              else T.intercalate ", "
                     [ maModLemma <> " -> " <> renderAttachTargetCat maTargetCat <> "(" <> maTargetKey <> ")"
                     | ModAttachment { maModLemma, maTargetKey, maTargetCat } <- atts
                     ]
      in "[" <> attTxt <> "]"

-- | Greedy non-overlapping maximal-span cover when a sentence does not reduce to
-- a single root S (e.g. fragments, complex list items), ensuring coeffect &
-- terminology checks still inspect all sub-constituents.
recoverMaximalProjections
  :: Span
  -> Map (Int, Int) [Deriv]
  -> (Maybe SentenceLF, [Diagnostic])
recoverMaximalProjections fullSpan chart =
  let candidates =
        sortOn (\ChartCell { ccStart, ccEnd, ccDeriv } ->
                  (Down (chunkPriority ccDeriv), Down (ccEnd - ccStart), ccStart))
          [ ChartCell i j d
          | ((i, j), ds) <- Map.toList chart
          , d <- ds
          , isUsefulChunk d
          ]
      chosen     = selectNonOverlapping [] candidates
      chunkFoils = concatMap (extractChunkFoils . ccDeriv) chosen
      diags      = concatMap (extractChunkDiags chunkFoils . ccDeriv) chosen
      sLFs    = mapMaybe (extractSentLF . ccDeriv) chosen
      synthLF = case listToMaybe sLFs of
        Just s  -> Just s
        Nothing -> synthesizeFallbackClause fullSpan (map ccDeriv chosen)
  in (synthLF, diags)
  where
    chunkPriority :: Deriv -> ChunkPriority
    chunkPriority Deriv { drvCat } = case drvCat of
      CatS             -> PrioSent
      CatNP {}         -> PrioNP
      CatN {}          -> PrioNom
      Slash {}
        | drvCat == vpCat -> PrioVP
        | otherwise       -> PrioNone
      CatPP {}         -> PrioNone
      CatComma         -> PrioNone
      CatAliasMarker   -> PrioNone

    isUsefulChunk :: Deriv -> Bool
    isUsefulChunk d = case chunkPriority d of
      PrioSent -> True
      PrioVP   -> True
      PrioNP   -> True
      PrioNom  -> False
      PrioNone -> False

    selectNonOverlapping :: [(Int, Int)] -> [ChartCell] -> [ChartCell]
    selectNonOverlapping _covered [] = []
    selectNonOverlapping covered (cell@ChartCell { ccStart, ccEnd } : rest)
      | any (\(a, b) -> max ccStart a < min ccEnd b) covered =
          selectNonOverlapping covered rest
      | otherwise =
          cell : selectNonOverlapping ((ccStart, ccEnd) : covered) rest

    extractSentLF :: Deriv -> Maybe SentenceLF
    extractSentLF Deriv { drvSem } = case drvSem of
      SemSent sLF        -> Just sLF
      SemNom {}          -> Nothing
      SemNP {}           -> Nothing
      SemDet {}          -> Nothing
      SemMod {}          -> Nothing
      SemVP {}           -> Nothing
      SemTrans {}        -> Nothing
      SemCopulaAdj {}    -> Nothing
      SemPrep {}         -> Nothing
      SemGerund {}       -> Nothing
      SemDiscourseMod {} -> Nothing
      SemCondSub {}      -> Nothing
      SemSentMod {}      -> Nothing
      SemCoordConj {}    -> Nothing
      SemCoordPart {}    -> Nothing
      SemPunct           -> Nothing
      SemAliasBind       -> Nothing
      SemBindPart {}     -> Nothing

    extractNPEnt :: Deriv -> Maybe EntityRef
    extractNPEnt Deriv { drvSem } = case drvSem of
      SemNP ent _isPre _atts -> Just ent
      SemNom {}              -> Nothing
      SemDet {}              -> Nothing
      SemMod {}              -> Nothing
      SemVP {}               -> Nothing
      SemTrans {}            -> Nothing
      SemCopulaAdj {}        -> Nothing
      SemPrep {}             -> Nothing
      SemGerund {}           -> Nothing
      SemSent {}             -> Nothing
      SemDiscourseMod {}     -> Nothing
      SemCondSub {}          -> Nothing
      SemSentMod {}          -> Nothing
      SemCoordConj {}        -> Nothing
      SemCoordPart {}        -> Nothing
      SemPunct               -> Nothing
      SemAliasBind           -> Nothing
      SemBindPart {}         -> Nothing

    extractChunkFoils :: Deriv -> [Witness]
    extractChunkFoils Deriv { drvSem, drvEffects } = case drvSem of
      SemSent sLF ->
        extractPrivativeFoils drvEffects
        <> concatMap (extractPrivativeFoils . clfEffects) (NE.toList (sentenceClauses sLF))
      SemNom {}          -> extractPrivativeFoils drvEffects
      SemNP {}           -> extractPrivativeFoils drvEffects
      SemDet {}          -> extractPrivativeFoils drvEffects
      SemMod {}          -> extractPrivativeFoils drvEffects
      SemVP {}           -> extractPrivativeFoils drvEffects
      SemTrans {}        -> extractPrivativeFoils drvEffects
      SemCopulaAdj {}    -> extractPrivativeFoils drvEffects
      SemPrep {}         -> extractPrivativeFoils drvEffects
      SemGerund {}       -> extractPrivativeFoils drvEffects
      SemDiscourseMod {} -> extractPrivativeFoils drvEffects
      SemCondSub {}      -> extractPrivativeFoils drvEffects
      SemSentMod {}      -> extractPrivativeFoils drvEffects
      SemCoordConj {}    -> extractPrivativeFoils drvEffects
      SemCoordPart {}    -> extractPrivativeFoils drvEffects
      SemPunct           -> extractPrivativeFoils drvEffects
      SemAliasBind       -> extractPrivativeFoils drvEffects
      SemBindPart {}     -> extractPrivativeFoils drvEffects

    extractChunkDiags :: [Witness] -> Deriv -> [Diagnostic]
    extractChunkDiags extraFoils Deriv { drvSem, drvEffects } = case drvSem of
      SemSent sLF        -> dischargeSentenceEffectsWithFoils extraFoils sLF
      SemNom {}          -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemNP {}           -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemDet {}          -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemMod {}          -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemVP {}           -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemTrans {}        -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemCopulaAdj {}    -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemPrep {}         -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemGerund {}       -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemDiscourseMod {} -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemCondSub {}      -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemSentMod {}      -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemCoordConj {}    -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemCoordPart {}    -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemPunct           -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemAliasBind       -> dischargeClauseEffectsWithFoils extraFoils drvEffects
      SemBindPart {}     -> dischargeClauseEffectsWithFoils extraFoils drvEffects

    synthesizeFallbackClause :: Span -> [Deriv] -> Maybe SentenceLF
    synthesizeFallbackClause sp ds =
      let nps = mapMaybe extractNPEnt ds
      in case nps of
           [] -> Nothing
           (firstEnt : restEnts) ->
             Just $ SentSimplex ClauseLF
               { clfPredLemma   = "fragment"
               , clfPredSurface = "fragment"
               , clfAgent       = Just (firstEnt { entRole = RoleSubj })
               , clfTheme       = fmap (\e -> e { entRole = RoleObj }) (listToMaybe restEnts)
               , clfObliques    = [ ("in", e { entRole = RoleOblique }) | e <- drop 1 restEnts ]
               , clfAttachments = []
               , clfPolarity    = PolPos
               , clfRhetorical  = RNullParataxis
               , clfInfo        = InfoAssertion "fragment"
               , clfQudDomains  = mempty
               , clfEffects     = mconcat (map drvEffects ds)
               , clfRawText     = T.intercalate " " (map drvSurface ds)
               , clfSpan        = sp
               }
