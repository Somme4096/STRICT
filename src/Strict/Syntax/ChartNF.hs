-- | Bottom-up CKY tabular chart parser equipped with Eisner (1996) normal-form
-- constraints, alpha-modulo semantic equivalence quotienting, and maximal-span
-- chunk recovery.
module Strict.Syntax.ChartNF
  ( ChartStats (..)
  , ParseOutcome (..)
  , parseSentenceChartNF
  , parseSentenceChartNFWith
  ) where

import Data.List (nubBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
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

data ChartStats = ChartStats
  { csNumTokens          :: !Int
  , csRawCKYRootParses   :: !Int -- ^ Unconstrained CKY S-derivations (includes spurious ambiguity)
  , csEisnerNFRootParses :: !Int -- ^ Derivations surviving Eisner (1996) normal-form filter
  , csSemanticClasses    :: !Int -- ^ Distinct denotational SemSig equivalence classes
  , csTotalChartEdges    :: !Int -- ^ Total normal-form edges populated across triangular chart
  , csRecoveredFallback  :: !Bool
  }
  deriving stock (Eq, Show)

data ParseOutcome = ParseOutcome
  { poPrimaryLF      :: !(Maybe SentenceLF)
  , poAllDistinctLFs :: ![SentenceLF]
  , poDiagnostics    :: ![Diagnostic]
  , poStats          :: !ChartStats
  }
  deriving stock (Eq, Show)

-- | Parse a tokenized sentence using CKY dynamic programming with Eisner (1996)
-- normal-form constraints, quotienting root S derivations by 'SemSig'.
parseSentenceChartNF
  :: SymbolTable
  -> Bool -- ^ Also run unconstrained CKY pass to measure spurious ambiguity compression
  -> [Token]
  -> ParseOutcome
parseSentenceChartNF = parseSentenceChartNFWith emptyLexiconPolicy

-- | Policy-aware variant of 'parseSentenceChartNF'.
parseSentenceChartNFWith
  :: LexiconPolicy
  -> SymbolTable
  -> Bool
  -> [Token]
  -> ParseOutcome
parseSentenceChartNFWith _ _ _ [] = ParseOutcome
  { poPrimaryLF      = Nothing
  , poAllDistinctLFs = []
  , poDiagnostics    = []
  , poStats          = ChartStats 0 0 0 0 0 False
  }
parseSentenceChartNFWith lexPol symTbl measureRaw toks@(firstTok : _) =
  let supertags = supertagSentenceWith lexPol symTbl toks
      n         = length supertags
      nfChart   = buildCKYChart lexPol symTbl True supertags
      rawRoots  =
        if measureRaw && n <= 16
          then length [d | d <- Map.findWithDefault [] (0, n) (buildCKYChart lexPol symTbl False supertags)
                         , CatS <- [drvCat d]]
          else 0
      nfRootsDecl =
        [ (sLF, d)
        | d <- Map.findWithDefault [] (0, n) nfChart
        , CatS <- [drvCat d]
        , SemSent sLF <- [drvSem d]
        ]
      nfRootsImp =
        [ (sLF, impD)
        | d <- Map.findWithDefault [] (0, n) nfChart
        , impD <- imperativeRootShift d
        , SemSent sLF <- [drvSem impD]
        ]
      nfRoots = if null nfRootsDecl then nfRootsImp else nfRootsDecl
      totalEdges = sum (map length (Map.elems nfChart))
      -- Quotient root derivations by canonical SemSig
      bySemSig :: Map SemSig (SentenceLF, Deriv)
      bySemSig = Map.fromListWith (\_old new -> new)
        [ (sentenceSemSig sLF, (sLF, d))
        | (sLF, d) <- reverse nfRoots
        ]
      distinctLFs = map fst (Map.elems bySemSig)
      numClasses  = Map.size bySemSig
      fullSpan    = mergeSpan (tokSpan firstTok) (tokSpan (last toks))
  in case distinctLFs of
       (primaryLF : restLFs) ->
         let clauseDiags =
               concatMap (dischargeClauseEffects . clfEffects) (sentenceClauses primaryLF)
             ambigDiag =
               if null restLFs
                 then []
                 else [mkAmbiguityDiag fullSpan primaryLF restLFs (length nfRoots)]
         in ParseOutcome
              { poPrimaryLF      = Just primaryLF
              , poAllDistinctLFs = distinctLFs
              , poDiagnostics    = clauseDiags <> ambigDiag
              , poStats          = ChartStats
                  { csNumTokens          = n
                  , csRawCKYRootParses   = max rawRoots (length nfRoots)
                  , csEisnerNFRootParses = length nfRoots
                  , csSemanticClasses    = numClasses
                  , csTotalChartEdges    = totalEdges
                  , csRecoveredFallback  = False
                  }
              }
       [] ->
         -- Maximal-projection chunk recovery over populated chart spans
         let (mFallbackLF, fbDiags) = recoverMaximalProjections fullSpan nfChart n
         in ParseOutcome
              { poPrimaryLF      = mFallbackLF
              , poAllDistinctLFs = maybe [] pure mFallbackLF
              , poDiagnostics    = fbDiags
              , poStats          = ChartStats
                  { csNumTokens          = n
                  , csRawCKYRootParses   = 0
                  , csEisnerNFRootParses = 0
                  , csSemanticClasses    = 0
                  , csTotalChartEdges    = totalEdges
                  , csRecoveredFallback  = True
                  }
              }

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
  in foldl (fillSpanLength n) initChart [2 .. n]
  where
    fillSpanLength :: Int -> Map (Int, Int) [Deriv] -> Int -> Map (Int, Int) [Deriv]
    fillSpanLength n chart len =
      foldl (fillCell len) chart [0 .. n - len]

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
    sameSemProjection (SemSent s1) (SemSent s2) =
      sentenceSemSig s1 == sentenceSemSig s2
    sameSemProjection x y = x == y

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
                     [ maModLemma a <> " -> " <> maTargetCat a <> "(" <> maTargetKey a <> ")"
                     | a <- atts
                     ]
      in "[" <> attTxt <> "]"

-- | Greedy non-overlapping maximal-span cover when a sentence does not reduce to
-- a single root S (e.g. fragments, complex list items), ensuring coeffect &
-- terminology checks still inspect all sub-constituents.
recoverMaximalProjections
  :: Span
  -> Map (Int, Int) [Deriv]
  -> Int
  -> (Maybe SentenceLF, [Diagnostic])
recoverMaximalProjections fullSpan chart n =
  let candidates =
        sortOn (\(i, j, d) -> (Down (rankDeriv d), Down (j - i), i))
          [ (i, j, d)
          | ((i, j), ds) <- Map.toList chart
          , d <- ds
          , isUsefulChunk d
          ]
      chosen = selectNonOverlapping [] candidates
      diags  = concatMap (\(_, _, d) -> extractChunkDiags d) chosen
      sLFs   = [sLF | (_, _, d) <- chosen, SemSent sLF <- [drvSem d]]
      synthLF = case sLFs of
        (s : _) -> Just s
        []      -> synthesizeFallbackClause fullSpan [d | (_, _, d) <- chosen]
      _ = n
  in (synthLF, diags)
  where
    rankDeriv :: Deriv -> Int
    rankDeriv d = case drvCat d of
      CatS   -> 4
      c | c == vpCat -> 3
      CatNP _ -> 2
      CatN _  -> 1
      _       -> 0

    isUsefulChunk :: Deriv -> Bool
    isUsefulChunk d = rankDeriv d >= 2

    selectNonOverlapping _ [] = []
    selectNonOverlapping covered ((i, j, d) : rest)
      | any (\(a, b) -> max i a < min j b) covered =
          selectNonOverlapping covered rest
      | otherwise =
          (i, j, d) : selectNonOverlapping ((i, j) : covered) rest

    extractChunkDiags :: Deriv -> [Diagnostic]
    extractChunkDiags d = case drvSem d of
      SemSent sLF ->
        concatMap (dischargeClauseEffects . clfEffects) (sentenceClauses sLF)
      _ -> dischargeClauseEffects (drvEffects d)

    synthesizeFallbackClause :: Span -> [Deriv] -> Maybe SentenceLF
    synthesizeFallbackClause sp ds =
      let nps = [ent | d <- ds, SemNP ent _ _ <- [drvSem d]]
      in case nps of
           [] -> Nothing
           (firstEnt : restEnts) ->
             Just $ SentSimplex ClauseLF
               { clfPredLemma   = "fragment"
               , clfPredSurface = "fragment"
               , clfAgent       = Just (firstEnt { entRole = RoleSubj })
               , clfTheme       = fmap (\e -> e { entRole = RoleObj }) ( safeHead restEnts )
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

    safeHead []      = Nothing
    safeHead (x : _) = Just x
