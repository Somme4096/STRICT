-- | Agenda-driven beam Shift-Reduce categorial parser (Clark & Curran 2007;
-- Zhang & Clark 2011 transition architecture) with shift-reduce & reduce-reduce
-- conflict telemetry for head-to-head comparison against Eisner NF CKY.
module Strict.Syntax.ShiftReduce
  ( SRStats (..)
  , SROutcome (..)
  , parseSentenceShiftReduce
  , parseSentenceShiftReduceWith
  ) where

import Data.List (nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Strict.Config (LexiconPolicy, emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Syntax.CCG
import Strict.Types.Span

data SRConfig = SRConfig
  { srcStack  :: ![Deriv]   -- ^ Top of stack is head of list: s_0 : s_1 : ...
  , srcBuffer :: ![[Deriv]] -- ^ Remaining supertagger token lattices
  , srcScore  :: !Int       -- ^ Heuristic preference score for beam pruning
  }
  deriving stock (Eq, Show)

data SRStats = SRStats
  { srsBeamWidth             :: !Int
  , srsStatesExplored        :: !Int
  , srsShiftReduceConflicts  :: !Int
  , srsReduceReduceConflicts :: !Int
  , srsCompletedParses       :: !Int
  , srsSemanticClasses       :: !Int
  }
  deriving stock (Eq, Show)

data SROutcome = SROutcome
  { sroPrimaryLF      :: !(Maybe SentenceLF)
  , sroAllDistinctLFs :: ![SentenceLF]
  , sroDiagnostics    :: ![Diagnostic]
  , sroStats          :: !SRStats
  }
  deriving stock (Eq, Show)

-- | Parse a tokenized sentence via an agenda-pruned Shift-Reduce transition
-- system of configurable @beamWidth@ (use @beamWidth = 1@ for deterministic
-- greedy LR-like categorial parsing, or @beamWidth = 16@ for bounded beam search).
parseSentenceShiftReduce
  :: SymbolTable
  -> Int
  -> [Token]
  -> SROutcome
parseSentenceShiftReduce = parseSentenceShiftReduceWith emptyLexiconPolicy

-- | Policy-aware variant of 'parseSentenceShiftReduce'.
parseSentenceShiftReduceWith
  :: LexiconPolicy
  -> SymbolTable
  -> Int
  -> [Token]
  -> SROutcome
parseSentenceShiftReduceWith _ _ beamW [] = SROutcome
  { sroPrimaryLF      = Nothing
  , sroAllDistinctLFs = []
  , sroDiagnostics    = []
  , sroStats          = SRStats beamW 0 0 0 0 0
  }
parseSentenceShiftReduceWith lexPol symTbl beamW toks =
  let supertags = supertagSentenceWith lexPol symTbl toks
      initCfg   = SRConfig [] supertags 0
      maxSteps  = 4 * length supertags + 4
      (accepted, stExplored, srConf, rrConf) =
        stepBeam maxSteps [initCfg] [] 0 0 0
      rootSentPairs =
        [ (sLF, d)
        | d <- accepted
        , CatS <- [drvCat d]
        , SemSent sLF <- [drvSem d]
        ]
      bySemSig = Map.fromListWith (\_ new -> new)
        [ (sentenceSemSig sLF, (sLF, d))
        | (sLF, d) <- reverse rootSentPairs
        ]
      distinctLFs = map fst (Map.elems bySemSig)
      diags = case distinctLFs of
        (lf : _) -> concatMap (dischargeClauseEffects . clfEffects) (sentenceClauses lf)
        []       -> []
  in SROutcome
       { sroPrimaryLF      = case distinctLFs of (x : _) -> Just x; [] -> Nothing
       , sroAllDistinctLFs = distinctLFs
       , sroDiagnostics    = diags
       , sroStats          = SRStats
           { srsBeamWidth             = beamW
           , srsStatesExplored        = stExplored
           , srsShiftReduceConflicts  = srConf
           , srsReduceReduceConflicts = rrConf
           , srsCompletedParses       = length rootSentPairs
           , srsSemanticClasses       = Map.size bySemSig
           }
       }
  where
    stepBeam
      :: Int
      -> [SRConfig]
      -> [Deriv]
      -> Int
      -> Int
      -> Int
      -> ([Deriv], Int, Int, Int)
    stepBeam 0 _ acc explored srC rrC = (acc, explored, srC, rrC)
    stepBeam _ [] acc explored srC rrC = (acc, explored, srC, rrC)
    stepBeam stepsLeft frontier acc explored srC rrC =
      let (doneNow, activeNow) = partitionAccepted frontier
          stepped = map expandConfig activeNow
          nextConfigsRaw = concatMap (\(cfgs, _, _) -> cfgs) stepped
          srDelta = sum [c | (_, c, _) <- stepped]
          rrDelta = sum [c | (_, _, c) <- stepped]
          prunedNext =
            take (max 1 beamW)
              $ nubBy sameStackSignature
              $ sortOn (Down . srcScore) nextConfigsRaw
      in stepBeam
           (stepsLeft - 1)
           prunedNext
           (doneNow <> acc)
           (explored + length activeNow)
           (srC + srDelta)
           (rrC + rrDelta)

    partitionAccepted :: [SRConfig] -> ([Deriv], [SRConfig])
    partitionAccepted = foldr splitOne ([], [])
      where
        splitOne cfg@SRConfig {..} (done, act)
          | null srcBuffer, [top] <- srcStack, CatS <- drvCat top =
              (top : done, act)
          | null srcBuffer, [top] <- srcStack, (impTop : _) <- imperativeRootShift top =
              (impTop : done, act)
          | otherwise =
              (done, cfg : act)

    expandConfig :: SRConfig -> ([SRConfig], Int, Int)
    expandConfig SRConfig {..} =
      let lookaheadCats = case srcBuffer of
            (nxt : _) -> map drvCat nxt
            []        -> []
          lookaheadHasN = any isNomCat lookaheadCats
          lookaheadHasPostMod = any isBwdModCat lookaheadCats

          reductions =
            case srcStack of
              (s0 : s1 : restStack) ->
                [ SRConfig
                    { srcStack  = lifted : restStack
                    , srcBuffer = srcBuffer
                    , srcScore  =
                        srcScore
                        + scoreReduce restStack lookaheadHasN lookaheadHasPostMod s0 (drvRule lifted) (drvCat lifted)
                    }
                | combined <- tryCombineBinaryWith lexPol symTbl True s1 s0
                , lifted   <- combined : chierchiaBareShift combined
                ]
              _ -> []
          shifts =
            case srcBuffer of
              (nextLexs : restBuf) ->
                let afterCats = case restBuf of (n2 : _) -> map drvCat n2; [] -> []
                    afterHasN = any isNomCat afterCats
                in [ SRConfig
                       { srcStack  = lexD : srcStack
                       , srcBuffer = restBuf
                       , srcScore  = srcScore + scoreShift srcStack afterHasN (drvCat lexD)
                       }
                   | lexD <- nextLexs
                   ]
              [] -> []
          srConflict = if not (null reductions) && not (null shifts) then 1 else 0
          rrConflict = if length reductions > 1 then length reductions - 1 else 0
      in (reductions <> shifts, srConflict, rrConflict)

    isNomCat :: Cat -> Bool
    isNomCat = \case
      CatN _ -> True
      _      -> False

    isBwdModCat :: Cat -> Bool
    isBwdModCat = \case
      Slash Bwd _ res arg -> res == arg
      Slash Fwd _ (Slash Bwd _ r a) _ -> r == a
      _ -> False

    stackTopExpectsN :: [Deriv] -> Bool
    stackTopExpectsN (top : _) = case drvCat top of
      Slash Fwd _ _ (CatN _) -> True
      CatN _ | drvRule top == RLex -> True
      _ -> False
    stackTopExpectsN [] = False

    -- LR(1) 1-token lookahead transition scoring:
    --   * Delays premature [Adj + N^0] reduction when lookahead starts a compound N^0.
    --   * Delays premature [NP + VP] -> S reduction when post-verbal adjuncts (within 5ms,
    --     by retrying...) remain in lookahead!
    --   * Selects Chierchia bare-NP projection once left-hand N/N & NP/N functors are exhausted.
    scoreReduce :: [Deriv] -> Bool -> Bool -> Deriv -> RuleTag -> Cat -> Int
    scoreReduce restStack laHasN laHasPostMod rightDaughter r c =
      let baseR = case r of
            RPunct    -> 16
            RBind     -> 16
            RCompound -> 15
            RFA       -> 12
            RBA       -> 12
            RFC       -> 7
            RBC       -> 7
            RLex      -> 2
          -- Penalize reducing [Adj + N^0] if next token in buffer is another N^0 (compound!)
          compoundDelay =
            if laHasN && drvRule rightDaughter == RLex && isNomCat (drvCat rightDaughter) && r == RFA
              then -12
              else 0
          -- Penalize closing S = NP + VP before post-verbal VP\VP modifiers shift & attach!
          postModDelay =
            if c == CatS && laHasPostMod then -10 else 0
          -- Prefer CatNP over CatN only when no further N-level functor sits below on stack
          bareShiftPref = case c of
            CatNP _ | not (stackTopExpectsN restStack) && not laHasN -> 4
            CatN _  | stackTopExpectsN restStack || laHasN           -> 4
            CatS    -> 10
            _ | c == vpCat -> 6
            _       -> 2
      in baseR + compoundDelay + postModDelay + bareShiftPref

    scoreShift :: [Deriv] -> Bool -> Cat -> Int
    scoreShift st afterHasN = \case
      CatN _
        | stackTopExpectsN st || afterHasN -> 9
        | otherwise                        -> 3
      CatNP _
        | stackTopExpectsN st || afterHasN -> 2
        | otherwise                        -> 8
      Slash _ _ _ _ -> 7
      _             -> 5

    sameStackSignature :: SRConfig -> SRConfig -> Bool
    sameStackSignature a b =
      length (srcBuffer a) == length (srcBuffer b)
      && map drvCat (srcStack a) == map drvCat (srcStack b)
      && map drvSemProj (take 2 (srcStack a)) == map drvSemProj (take 2 (srcStack b))

    drvSemProj :: Deriv -> Maybe SemSig
    drvSemProj d = case drvSem d of
      SemSent s -> Just (sentenceSemSig s)
      _         -> Nothing
