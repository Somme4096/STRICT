{-# LANGUAGE NamedFieldPuns #-}

-- | Agenda-driven beam Shift-Reduce categorial parser (Clark & Curran 2007;
-- Zhang & Clark 2011 transition architecture) with shift-reduce & reduce-reduce
-- conflict telemetry for head-to-head comparison against Eisner NF CKY.
module Strict.Syntax.ShiftReduce
  ( BeamWidthError (..)
  , renderBeamWidthError
  , BeamWidth (..)
  , mkBeamWidth
  , beamWidth1
  , beamWidth16
  , SRTermination (..)
  , AcceptKind (..)
  , SRConfigPhase (..)
  , SRStepOutcome (..)
  , SRParseStatus (..)
  , StackSemKey (..)
  , SRStats (..)
  , SROutcome (..)
  , sroPrimaryLF
  , parseSentenceShiftReduce
  , parseSentenceShiftReduceWith
  ) where

import Data.Bifunctor (second)
import Data.List (sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (LexiconPolicy, emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Syntax.CCG
import Strict.Types.Span

-- | Validation failure when constructing a positive 'BeamWidth'.
newtype BeamWidthError = NonPositiveBeamWidth Int
  deriving stock (Eq, Show)

-- | Render a 'BeamWidthError' into human-readable text.
renderBeamWidthError :: BeamWidthError -> Text
renderBeamWidthError = \case
  NonPositiveBeamWidth w ->
    "Shift-Reduce beam width must be positive (>= 1), got " <> T.pack (show w)

-- | Strictly positive beam capacity controlling agenda width in Shift-Reduce search.
newtype BeamWidth = BeamWidth { unBeamWidth :: Int }
  deriving stock (Eq, Ord, Show)

-- | Construct a validated positive 'BeamWidth'.
mkBeamWidth :: Int -> Either BeamWidthError BeamWidth
mkBeamWidth w
  | w >= 1    = Right (BeamWidth w)
  | otherwise = Left (NonPositiveBeamWidth w)

-- | Deterministic greedy beam width (@1@).
beamWidth1 :: BeamWidth
beamWidth1 = BeamWidth 1

-- | Standard bounded beam width (@16@).
beamWidth16 :: BeamWidth
beamWidth16 = BeamWidth 16

-- | Explicit termination reason of the Shift-Reduce beam loop.
data SRTermination
  = SRCompleted
  | SRStepBudgetExhausted !Int
  deriving stock (Eq, Show)

-- | Whether an accepted root derivation was declarative or imperative-shifted.
data AcceptKind
  = AcceptDeclarative
  | AcceptImperative
  deriving stock (Eq, Show)

data SRConfig = SRConfig
  { srcStack  :: ![Deriv]   -- ^ Top of stack is head of list: s_0 : s_1 : ...
  , srcBuffer :: ![[Deriv]] -- ^ Remaining supertagger token lattices
  , srcScore  :: !Int       -- ^ Heuristic preference score for beam pruning
  }
  deriving stock (Eq, Show)

-- | Explicit lifecycle phase of an agenda configuration.
data SRConfigPhase
  = ConfigAccepted !AcceptKind !Deriv
  | ConfigActive !SRConfig
  | ConfigDeadEnd
  deriving stock (Eq, Show)

-- | Outcome of expanding a single active 'SRConfig'.
data SRStepOutcome = SRStepOutcome
  { srsNextConfigs     :: ![SRConfig]
  , srsStepSRConflicts :: !Int
  , srsStepRRConflicts :: !Int
  }
  deriving stock (Eq, Show)

-- | Explicit algebraic parse status returned by the Shift-Reduce parser.
data SRParseStatus
  = SRNoParse !SRTermination
  | SRParsed !(NonEmpty SentenceLF) !SRTermination
  deriving stock (Eq, Show)

-- | Structural-semantic key for beam deduplication across all 18 'SemVal'
-- constructors, preserving distinct attachment heights and sort/binding states.
data StackSemKey
  = KeyNom !Text !RefStatus !OntoSort ![ModAttachment]
  | KeyNP !EntityKey !OntoSort ![ModAttachment]
  | KeyDet !Text !(Maybe Polarity) !(Maybe DeicticKind)
  | KeyMod !Text !CollocMode !(Maybe (Text, EntityKey)) ![ModAttachment]
  | KeyVP !Text !(Maybe EntityKey) ![(Text, EntityKey)] ![ModAttachment] !Polarity
  | KeyTrans !Text !(Maybe EntityKey) ![(Text, EntityKey)] ![ModAttachment] !Polarity
  | KeyCopulaAdj !Polarity
  | KeyPrep !Text !CollocMode !OntoSort !Bool
  | KeyGerund !Text
  | KeySent !SemSig
  | KeyDiscourseMod !RhetoricalRel
  | KeyCondSub !Bool
  | KeySentMod !RhetoricalRel !SemSig
  | KeyCoordConj !RhetoricalRel
  | KeyCoordPart !RhetoricalRel !SemSig
  | KeyPunct
  | KeyAliasBind
  | KeyBindPart !EntityKey
  deriving stock (Eq, Ord, Show)

data StackDedupKey = StackDedupKey
  { sdkBufLen    :: !Int
  , sdkStackCats :: ![Cat]
  , sdkTopSem    :: ![StackSemKey]
  }
  deriving stock (Eq, Ord, Show)

data BeamLoopResult = BeamLoopResult
  { blrAccepted :: ![Deriv]
  , blrExplored :: !Int
  , blrSRConf   :: !Int
  , blrRRConf   :: !Int
  , blrTerm     :: !SRTermination
  }
  deriving stock (Eq, Show)

data SRStats = SRStats
  { srsBeamWidth             :: !BeamWidth
  , srsStatesExplored        :: !Int
  , srsShiftReduceConflicts  :: !Int
  , srsReduceReduceConflicts :: !Int
  , srsCompletedParses       :: !Int
  , srsSemanticClasses       :: !Int
  , srsTermination           :: !SRTermination
  }
  deriving stock (Eq, Show)

data SROutcome = SROutcome
  { sroStatus         :: !SRParseStatus
  , sroAllDistinctLFs :: ![SentenceLF]
  , sroDiagnostics    :: ![Diagnostic]
  , sroStats          :: !SRStats
  }
  deriving stock (Eq, Show)

-- | Total accessor extracting the primary 'SentenceLF' from an 'SROutcome'.
sroPrimaryLF :: SROutcome -> Maybe SentenceLF
sroPrimaryLF SROutcome { sroStatus } = case sroStatus of
  SRNoParse {}      -> Nothing
  SRParsed lfs _trm -> Just (NE.head lfs)

-- | Parse a tokenized sentence via an agenda-pruned Shift-Reduce transition
-- system of configurable 'BeamWidth' (use 'beamWidth1' for deterministic
-- greedy LR-like categorial parsing, or 'beamWidth16' for bounded beam search).
parseSentenceShiftReduce
  :: SymbolTable
  -> BeamWidth
  -> NonEmpty Token
  -> SROutcome
parseSentenceShiftReduce = parseSentenceShiftReduceWith emptyLexiconPolicy

-- | Policy-aware variant of 'parseSentenceShiftReduce'.
parseSentenceShiftReduceWith
  :: LexiconPolicy
  -> SymbolTable
  -> BeamWidth
  -> NonEmpty Token
  -> SROutcome
parseSentenceShiftReduceWith lexPol symTbl beamW toksNE =
  let supertags = supertagSentenceWith lexPol symTbl (NE.toList toksNE)
      initCfg   = SRConfig [] supertags 0
      BeamLoopResult
        { blrAccepted = accepted
        , blrExplored = stExplored
        , blrSRConf   = srConf
        , blrRRConf   = rrConf
        , blrTerm     = termReason
        } = stepBeam stepBudget [initCfg] [] 0 0 0
      rootSentPairs = mapMaybe extractRootSent accepted
      bySemSig = Map.fromListWith (\_old new -> new)
        [ (sentenceSemSig sLF, (sLF, d))
        | (sLF, d) <- reverse rootSentPairs
        ]
      distinctLFs = map fst (Map.elems bySemSig)
      (status, diags) = case NE.nonEmpty distinctLFs of
        Just lfsNE ->
          ( SRParsed lfsNE termReason
          , concatMap (dischargeClauseEffects . clfEffects) (sentenceClauses (NE.head lfsNE))
          )
        Nothing ->
          (SRNoParse termReason, [])
  in SROutcome
       { sroStatus         = status
       , sroAllDistinctLFs = distinctLFs
       , sroDiagnostics    = diags
       , sroStats          = SRStats
           { srsBeamWidth             = beamW
           , srsStatesExplored        = stExplored
           , srsShiftReduceConflicts  = srConf
           , srsReduceReduceConflicts = rrConf
           , srsCompletedParses       = length rootSentPairs
           , srsSemanticClasses       = Map.size bySemSig
           , srsTermination           = termReason
           }
       }
  where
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

    stepBudget :: Int
    stepBudget = 4 * length (NE.toList toksNE) + 4

    stepBeam
      :: Int
      -> [SRConfig]
      -> [Deriv]
      -> Int
      -> Int
      -> Int
      -> BeamLoopResult
    stepBeam !stepsLeft frontier acc !explored !srC !rrC = case frontier of
      [] ->
        BeamLoopResult acc explored srC rrC SRCompleted
      (_firstCfg : _restCfgs) ->
        let (doneNow, activeNow) = partitionFrontier frontier
        in if stepsLeft <= 0
             then
               let term = case activeNow of
                     []             -> SRCompleted
                     (_act : _rest) -> SRStepBudgetExhausted stepBudget
               in BeamLoopResult (doneNow <> acc) explored srC rrC term
             else
               let stepped        = map expandConfig activeNow
                   nextConfigsRaw = concatMap srsNextConfigs stepped
                   srDelta        = List.foldl' (\s o -> s + srsStepSRConflicts o) 0 stepped
                   rrDelta        = List.foldl' (\s o -> s + srsStepRRConflicts o) 0 stepped
                   prunedNext     =
                     take (unBeamWidth beamW)
                       $ dedupConfigs
                       $ sortOn (Down . srcScore) nextConfigsRaw
               in stepBeam
                    (stepsLeft - 1)
                    prunedNext
                    (doneNow <> acc)
                    (explored + length activeNow)
                    (srC + srDelta)
                    (rrC + rrDelta)

    classifyConfig :: SRConfig -> SRConfigPhase
    classifyConfig cfg@SRConfig { srcStack, srcBuffer } = case srcBuffer of
      (_next : _restBuf) -> ConfigActive cfg
      [] -> case srcStack of
        [] -> ConfigDeadEnd
        (top : restStack) -> case restStack of
          (_second : _more) -> ConfigActive cfg
          [] -> case drvCat top of
            CatS           -> ConfigAccepted AcceptDeclarative top
            CatN {}        -> tryImp top
            CatNP {}       -> tryImp top
            CatPP {}       -> tryImp top
            CatComma       -> tryImp top
            CatAliasMarker -> tryImp top
            Slash {}       -> tryImp top
      where
        tryImp top = case listToMaybe (imperativeRootShift top) of
          Just impTop -> ConfigAccepted AcceptImperative impTop
          Nothing     -> ConfigDeadEnd

    partitionFrontier :: [SRConfig] -> ([Deriv], [SRConfig])
    partitionFrontier = foldr splitOne ([], [])
      where
        splitOne cfg (done, act) = case classifyConfig cfg of
          ConfigAccepted _kind top -> (top : done, act)
          ConfigActive activeCfg   -> (done, activeCfg : act)
          ConfigDeadEnd            -> (done, act)

    expandConfig :: SRConfig -> SRStepOutcome
    expandConfig SRConfig { srcStack, srcBuffer, srcScore } =
      let lookaheadCats       = maybe [] (map drvCat) (listToMaybe srcBuffer)
          lookaheadHasN       = any isNomCat lookaheadCats
          lookaheadHasPostMod = any isBwdModCat lookaheadCats

          reductions = case srcStack of
            [] -> []
            (s0 : rest0) -> case rest0 of
              [] -> []
              (s1 : restStack) ->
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
          shifts = case srcBuffer of
            [] -> []
            (nextLexs : restBuf) ->
              let afterCats = maybe [] (map drvCat) (listToMaybe restBuf)
                  afterHasN = any isNomCat afterCats
              in [ SRConfig
                     { srcStack  = lexD : srcStack
                     , srcBuffer = restBuf
                     , srcScore  = srcScore + scoreShift srcStack afterHasN (drvCat lexD)
                     }
                 | lexD <- nextLexs
                 ]
          srConflict = if not (null reductions) && not (null shifts) then 1 else 0
          rrConflict = if length reductions > 1 then length reductions - 1 else 0
      in SRStepOutcome
           { srsNextConfigs     = reductions <> shifts
           , srsStepSRConflicts = srConflict
           , srsStepRRConflicts = rrConflict
           }

    isNomCat :: Cat -> Bool
    isNomCat = \case
      CatN {}        -> True
      CatNP {}       -> False
      CatS           -> False
      CatPP {}       -> False
      CatComma       -> False
      CatAliasMarker -> False
      Slash {}       -> False

    isBwdModCat :: Cat -> Bool
    isBwdModCat = \case
      Slash dir _meta res arg -> case dir of
        Bwd -> res == arg
        Fwd -> case res of
          Slash dir2 _m2 r a -> case dir2 of
            Bwd -> r == a
            Fwd -> False
          CatN {}        -> False
          CatNP {}       -> False
          CatS           -> False
          CatPP {}       -> False
          CatComma       -> False
          CatAliasMarker -> False
      CatN {}        -> False
      CatNP {}       -> False
      CatS           -> False
      CatPP {}       -> False
      CatComma       -> False
      CatAliasMarker -> False

    stackTopExpectsN :: [Deriv] -> Bool
    stackTopExpectsN st = case listToMaybe st of
      Nothing  -> False
      Just top -> case drvCat top of
        Slash dir _meta _res arg -> case dir of
          Fwd -> case arg of
            CatN {}        -> True
            CatNP {}       -> False
            CatS           -> False
            CatPP {}       -> False
            CatComma       -> False
            CatAliasMarker -> False
            Slash {}       -> False
          Bwd -> False
        CatN {}        -> drvRule top == RLex
        CatNP {}       -> False
        CatS           -> False
        CatPP {}       -> False
        CatComma       -> False
        CatAliasMarker -> False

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
            CatNP {}
              | not (stackTopExpectsN restStack) && not laHasN -> 4
              | otherwise                                      -> 2
            CatN {}
              | stackTopExpectsN restStack || laHasN           -> 4
              | otherwise                                      -> 2
            CatS -> 10
            Slash {}
              | c == vpCat -> 6
              | otherwise  -> 2
            CatPP {}       -> 2
            CatComma       -> 2
            CatAliasMarker -> 2
      in baseR + compoundDelay + postModDelay + bareShiftPref

    scoreShift :: [Deriv] -> Bool -> Cat -> Int
    scoreShift st afterHasN = \case
      CatN {}
        | stackTopExpectsN st || afterHasN -> 9
        | otherwise                        -> 3
      CatNP {}
        | stackTopExpectsN st || afterHasN -> 2
        | otherwise                        -> 8
      Slash {}       -> 7
      CatS           -> 5
      CatPP {}       -> 5
      CatComma       -> 5
      CatAliasMarker -> 5

    dedupConfigs :: [SRConfig] -> [SRConfig]
    dedupConfigs = go Set.empty
      where
        go _seen [] = []
        go seen (cfg : rest) =
          let k = configDedupKey cfg
          in if Set.member k seen
               then go seen rest
               else cfg : go (Set.insert k seen) rest

        configDedupKey SRConfig { srcStack, srcBuffer } = StackDedupKey
          { sdkBufLen    = length srcBuffer
          , sdkStackCats = map drvCat srcStack
          , sdkTopSem    = map drvSemKey (take 2 srcStack)
          }

    drvSemKey :: Deriv -> StackSemKey
    drvSemKey Deriv { drvSem } = case drvSem of
      SemNom NomSem { nsHeadLemma, nsStatus, nsSort, nsAttaches } ->
        KeyNom nsHeadLemma nsStatus nsSort nsAttaches
      SemNP ent _isPre atts ->
        KeyNP (entityKey ent) (entSort ent) atts
      SemDet detSurf mPol mDeic ->
        KeyDet detSurf mPol mDeic
      SemMod ModSem { msLemma, msMode, msOblique, msAttaches } ->
        KeyMod msLemma msMode (fmap (second entityKey) msOblique) msAttaches
      SemVP VPSem { vpPredLemma, vpTheme, vpObliques, vpAttaches, vpPolarity } ->
        KeyVP
          vpPredLemma
          (fmap entityKey vpTheme)
          [(p, entityKey e) | (p, e) <- vpObliques]
          vpAttaches
          vpPolarity
      SemTrans VPSem { vpPredLemma, vpTheme, vpObliques, vpAttaches, vpPolarity } ->
        KeyTrans
          vpPredLemma
          (fmap entityKey vpTheme)
          [(p, entityKey e) | (p, e) <- vpObliques]
          vpAttaches
          vpPolarity
      SemCopulaAdj pol ->
        KeyCopulaAdj pol
      SemPrep p mode reqSort isMech ->
        KeyPrep p mode reqSort isMech
      SemGerund gStem ->
        KeyGerund gStem
      SemSent s ->
        KeySent (sentenceSemSig s)
      SemDiscourseMod rel ->
        KeyDiscourseMod rel
      SemCondSub isUnless ->
        KeyCondSub isUnless
      SemSentMod rel s ->
        KeySentMod rel (sentenceSemSig s)
      SemCoordConj rel ->
        KeyCoordConj rel
      SemCoordPart rel s ->
        KeyCoordPart rel (sentenceSemSig s)
      SemPunct ->
        KeyPunct
      SemAliasBind ->
        KeyAliasBind
      SemBindPart ent ->
        KeyBindPart (entityKey ent)
