{-# LANGUAGE NamedFieldPuns #-}

-- | Sort-refined Combinatory Categorial Grammar (CCG) categories, semantic
-- combinators, selectional restriction checking, and Eisner provenance tags.
module Strict.Syntax.CCG
  ( SlashDir (..)
  , SlashMeta (..)
  , plainSlash
  , Cat (..)
  , vpCat
  , renderCat
  , RuleTag (..)
  , NFAllowance (..)
  , eisnerFwdAllowance
  , eisnerBwdAllowance
  , NomSem (..)
  , ModSem (..)
  , VPSem (..)
  , SemVal (..)
  , Deriv (..)
  , tryCombineBinary
  , tryCombineBinaryWith
  , chierchiaBareShift
  , imperativeRootShift
  ) where

import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (LexiconPolicy (..), emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Semantics.TCL
import Strict.Types.Span

data SlashDir
  = Fwd -- ^ X / Y : functor looks right for argument Y
  | Bwd -- ^ X \ Y : functor looks left for argument Y (Steedman result-first)
  deriving stock (Eq, Ord, Show)

data SlashMeta = SlashMeta
  { smMode    :: !CollocMode
  , smReqSort :: !OntoSort
  }
  deriving stock (Eq, Ord, Show)

plainSlash :: OntoSort -> SlashMeta
plainSlash = SlashMeta Intersective

-- | Syntactic categories of the refined directional categorial calculus.
-- Atomic categories carry their ontological sort \kappa for unification/subsumption;
-- rich denotational payloads reside in the paired 'SemVal'.
data Cat
  = CatN !OntoSort
  | CatNP !OntoSort
  | CatS
  | CatPP !Text !OntoSort
  | CatComma
  | CatAliasMarker -- ^ "hereafter", "called", "termed", "known as"
  | Slash !SlashDir !SlashMeta !Cat !Cat
  deriving stock (Eq, Ord, Show)

vpCat :: Cat
vpCat = Slash Bwd (plainSlash TopSort) CatS (CatNP TopSort)

renderCat :: Cat -> Text
renderCat = \case
  CatN s        -> "N[" <> ontoSortName s <> "]"
  CatNP s       -> "NP[" <> ontoSortName s <> "]"
  CatS          -> "S"
  CatPP p s     -> "PP[" <> p <> ":" <> ontoSortName s <> "]"
  CatComma      -> "Punct[,]"
  CatAliasMarker -> "BindAlias"
  Slash dir meta res arg ->
    let op = case dir of
          Fwd -> "/" <> modeSub (smMode meta)
          Bwd -> "\\" <> modeSub (smMode meta)
    in "(" <> renderCat res <> op <> renderCat arg <> ")"
  where
    modeSub = \case
      Intersective         -> ""
      SubsectiveGradable   -> "grad"
      EvaluativeSpeaker    -> "eval"
      VeridicalModifier {} -> "verid"
      EvidentialQuant      -> "quant"
      PrivativeFoil        -> "foil"

-- | Combinatory rule provenance tag (used by Eisner 1996 normal-form filter).
data RuleTag
  = RLex
  | RFA        -- ^ Forward Application (>)
  | RBA        -- ^ Backward Application (<)
  | RFC        -- ^ Forward Harmonic Composition (>B)
  | RBC        -- ^ Backward Harmonic Composition (<B)
  | RCompound  -- ^ Nominal Compounding (N + N -> N)
  | RBind      -- ^ Appositive Metaphor Binding
  | RPunct     -- ^ Punctuation Absorption
  deriving stock (Eq, Ord, Show)

-- | Explicit Eisner (1996) normal-form automaton transition allowance for a
-- child derivation.
data NFAllowance
  = AllowRule
  | BlockByEisnerNF
  deriving stock (Eq, Show)

-- | Eisner (1996) normal-form allowance for the left child of forward rules
-- ('RFA' or 'RFC'): forbids left-nested forward composition chains.
eisnerFwdAllowance :: RuleTag -> NFAllowance
eisnerFwdAllowance = \case
  RFC       -> BlockByEisnerNF
  RLex      -> AllowRule
  RFA       -> AllowRule
  RBA       -> AllowRule
  RBC       -> AllowRule
  RCompound -> AllowRule
  RBind     -> AllowRule
  RPunct    -> AllowRule

-- | Eisner (1996) normal-form allowance for the right child of backward rules
-- ('RBA' or 'RBC'): forbids right-nested backward composition chains.
eisnerBwdAllowance :: RuleTag -> NFAllowance
eisnerBwdAllowance = \case
  RBC       -> BlockByEisnerNF
  RLex      -> AllowRule
  RFA       -> AllowRule
  RBA       -> AllowRule
  RFC       -> AllowRule
  RCompound -> AllowRule
  RBind     -> AllowRule
  RPunct    -> AllowRule

allowEisnerChild :: Bool -> NFAllowance -> Bool
allowEisnerChild enforce allow = case enforce of
  False -> True
  True  -> case allow of
    AllowRule       -> True
    BlockByEisnerNF -> False

-- | Denotational payload for nominal bars (N).
data NomSem = NomSem
  { nsHeadLemma :: !Text
  , nsSurface   :: !Text
  , nsStatus    :: !RefStatus
  , nsSort      :: !OntoSort
  , nsMods      :: ![Text]
  , nsFocus     :: !FocusMark
  , nsAttaches  :: ![ModAttachment]
  , nsPrecond   :: !Bool -- ^ True if modified by precondition-violating adj ("nonexistent", "invalid")
  , nsBareNP    :: !Bool -- ^ True if plural or mass head eligible for Chierchia (1998) bare N -> NP shift
  , nsIsCode    :: !Bool -- ^ True if projected from an autonymous inline `code` span
  }
  deriving stock (Eq, Show)

-- | Denotational payload for modifiers (N/N, N\N, VP/VP, VP\VP).
data ModSem = ModSem
  { msLemma      :: !Text
  , msSurface    :: !Text
  , msMode       :: !CollocMode
  , msReqSort    :: !OntoSort
  , msReqAnim    :: !AnimacyGrade       -- ^ TCL type presupposition \pi(x : AnimacyGrade)
  , msPolarity   :: !(Maybe Polarity)   -- ^ Just PolNeg for "not", "never", "nonexistent"
  , msPrecondAdj :: !Bool               -- ^ True for "nonexistent", "invalid", "missing", "malformed", "empty"
  , msWitness    :: !(Maybe Witness)
  , msOblique    :: !(Maybe (Text, EntityRef))
  , msAttaches   :: ![ModAttachment]
  }
  deriving stock (Eq, Show)

-- | Denotational payload for verb phrases (S\NP) and transitive functors ((S\NP)/NP).
data VPSem = VPSem
  { vpPredLemma     :: !Text
  , vpPredSurface   :: !Text
  , vpPredSpan      :: !Span
  , vpSubjReqSort   :: !OntoSort
  , vpSubjReqAnim   :: !AnimacyGrade         -- ^ TCL subject animacy presupposition \pi_{subj}
  , vpAdvAnimOrigin :: !(Maybe (Text, Span)) -- ^ Percolated subject-oriented psych adverb
  , vpObjReqSort    :: !OntoSort
  , vpTheme         :: !(Maybe EntityRef)
  , vpObliques      :: ![(Text, EntityRef)]
  , vpAttaches      :: ![ModAttachment]
  , vpPolarity      :: !Polarity
  , vpIsFaultVerb   :: !Bool -- ^ "fail", "error", "reject", "crash", "throw"
  , vpIsSpecific    :: !Bool -- ^ Upgraded by grounded fault symbol or HTTP code
  , vpIsCopula      :: !Bool
  , vpDomains       :: !(Set.Set Text)
  }
  deriving stock (Eq, Show)

-- | Typed semantic values paired with categorial nodes.
data SemVal
  = SemNom !NomSem
  | SemNP !EntityRef !Bool ![ModAttachment] -- ^ EntityRef, isPrecondViolationNP, internal NP attachments
  | SemDet !Text !(Maybe Polarity) !(Maybe DeicticKind)
  | SemMod !ModSem
  | SemVP !VPSem
  | SemTrans !VPSem
  | SemCopulaAdj !Polarity                  -- ^ (S\NP)/(N/N) copula awaiting predicative adjective
  | SemPrep !Text !CollocMode !OntoSort !Bool -- ^ prep lemma, mode, target head sort, isMechWitness
  | SemGerund !Text                           -- ^ Deverbal gerund functor (NP[Process]/NP)
  | SemSent !SentenceLF
  | SemDiscourseMod !RhetoricalRel          -- ^ S/S connective ("However", "Therefore")
  | SemCondSub !Bool                        -- ^ ((S/S)/S) or ((S\S)/S); Bool = True if negated ("unless")
  | SemSentMod !RhetoricalRel !SentenceLF   -- ^ Partially applied (If Premise) : S/S or (unless Premise) : S\S
  | SemCoordConj !RhetoricalRel             -- ^ Coordinator ("and", "but", "whereas")
  | SemCoordPart !RhetoricalRel !SentenceLF -- ^ Partially applied coordinator : S\S
  | SemPunct
  | SemAliasBind
  | SemBindPart !EntityRef                  -- ^ Partially applied `NP[Grounded] + hereafter` awaiting metaphor NP
  deriving stock (Eq, Show)

data Deriv = Deriv
  { drvCat     :: !Cat
  , drvSem     :: !SemVal
  , drvRule    :: !RuleTag
  , drvSpan    :: !Span
  , drvSurface :: !Text
  , drvEffects :: !CoeffectBag
  }
  deriving stock (Eq, Show)

-- | Attempt all valid binary combinatory reductions between adjacent constituents
-- @left@ and @right@. When @enforceEisnerNF@ is True, Eisner (1996) normal-form
-- constraints prune spuriously equivalent composition chains.
tryCombineBinary
  :: SymbolTable
  -> Bool
  -> Deriv
  -> Deriv
  -> [Deriv]
tryCombineBinary = tryCombineBinaryWith emptyLexiconPolicy

-- | Policy-aware variant of 'tryCombineBinary' honoring configured idioms.
tryCombineBinaryWith
  :: LexiconPolicy
  -> SymbolTable
  -> Bool
  -> Deriv
  -> Deriv
  -> [Deriv]
tryCombineBinaryWith lexPol symTbl enforceEisnerNF left right =
  punctRules <> aliasRules <> compoundRules <> appAndCompRules
  where
    mergedSpan = mergeSpan (drvSpan left) (drvSpan right)
    mergedSurf = drvSurface left <> " " <> drvSurface right
    baseBag    = drvEffects left <> drvEffects right

    -- 1. Punctuation absorption (normal-form: absorb comma onto left constituent)
    punctRules = case drvCat right of
      CatComma -> case drvCat left of
        CatComma       -> []
        CatN {}        -> absorbed
        CatNP {}       -> absorbed
        CatS           -> absorbed
        CatPP {}       -> absorbed
        CatAliasMarker -> absorbed
        Slash {}       -> absorbed
      CatN {}        -> []
      CatNP {}       -> []
      CatS           -> []
      CatPP {}       -> []
      CatAliasMarker -> []
      Slash {}       -> []
      where
        absorbed =
          [ left
              { drvRule = RPunct
              , drvSpan = mergedSpan
              }
          ]

    -- 2. Explicit Terminological Binding Frame & Focus Appositive:
    --    * `HttpRouter`, hereafter `the gateway` ==> NP[BoundAlias "gateway" "HttpRouter"]
    --    * Potts (2005) / Rooth (1992) Metalinguistic Focus Appositive:
    --      `HttpRouter`, the *gateway*, ... or `HttpRouter` (**gateway**)
    aliasRules = case drvSem left of
      SemNP groundEnt _leftPre _leftAtts ->
        case entStatus groundEnt of
          Grounded groundSymId -> case drvCat right of
            CatAliasMarker ->
              [ Deriv
                  { drvCat = Slash Fwd (plainSlash TopSort) (CatNP (entSort groundEnt)) (CatNP TopSort)
                  , drvSem = SemBindPart groundEnt
                  , drvRule = RBind
                  , drvSpan = mergedSpan
                  , drvSurface = mergedSurf
                  , drvEffects = baseBag
                  }
              ]
            CatNP {} -> case drvSem right of
              SemNP metaEnt _metaPre atts
                | drvRule left == RPunct ->
                    case entStatus metaEnt of
                      UnboundMetaphor aliasName -> case entFocus metaEnt of
                        RoothFocused ->
                          let boundEnt = groundEnt
                                { entStatus  = BoundAlias aliasName groundSymId
                                , entSurface = mergedSurf
                                , entSpan    = mergedSpan
                                }
                          in [ Deriv
                                 { drvCat = CatNP (entSort groundEnt)
                                 , drvSem = SemNP boundEnt False atts
                                 , drvRule = RBind
                                 , drvSpan = mergedSpan
                                 , drvSurface = mergedSurf
                                 , drvEffects = baseBag
                                 }
                             ]
                        Unfocused -> []
                      Grounded {}        -> []
                      BoundAlias {}      -> []
                      StdPrimitive {}    -> []
                      AutonymousCode {}  -> []
                      Deictic {}         -> []
                      OpenTerm {}        -> []
                | otherwise -> []
              SemNom {}          -> []
              SemDet {}          -> []
              SemMod {}          -> []
              SemVP {}           -> []
              SemTrans {}        -> []
              SemCopulaAdj {}    -> []
              SemPrep {}         -> []
              SemGerund {}       -> []
              SemSent {}         -> []
              SemDiscourseMod {} -> []
              SemCondSub {}      -> []
              SemSentMod {}      -> []
              SemCoordConj {}    -> []
              SemCoordPart {}    -> []
              SemPunct           -> []
              SemAliasBind       -> []
              SemBindPart {}     -> []
            CatN {}        -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            Slash {}       -> []
          BoundAlias {}      -> []
          StdPrimitive {}    -> []
          UnboundMetaphor {} -> []
          AutonymousCode {}  -> []
          Deictic {}         -> []
          OpenTerm {}        -> []
      SemBindPart groundEnt ->
        case entStatus groundEnt of
          Grounded groundSymId -> case drvCat right of
            CatNP {} -> case drvSem right of
              SemNP metaEnt _metaPre atts ->
                let aliasName = entHeadLemma metaEnt
                    boundEnt  = groundEnt
                      { entStatus  = BoundAlias aliasName groundSymId
                      , entSurface = mergedSurf
                      , entSpan    = mergedSpan
                      }
                in [ Deriv
                       { drvCat = CatNP (entSort groundEnt)
                       , drvSem = SemNP boundEnt False atts
                       , drvRule = RBind
                       , drvSpan = mergedSpan
                       , drvSurface = mergedSurf
                       , drvEffects = baseBag
                       }
                   ]
              SemNom {}          -> []
              SemDet {}          -> []
              SemMod {}          -> []
              SemVP {}           -> []
              SemTrans {}        -> []
              SemCopulaAdj {}    -> []
              SemPrep {}         -> []
              SemGerund {}       -> []
              SemSent {}         -> []
              SemDiscourseMod {} -> []
              SemCondSub {}      -> []
              SemSentMod {}      -> []
              SemCoordConj {}    -> []
              SemCoordPart {}    -> []
              SemPunct           -> []
              SemAliasBind       -> []
              SemBindPart {}     -> []
            CatN {}        -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
            Slash {}       -> []
          BoundAlias {}      -> []
          StdPrimitive {}    -> []
          UnboundMetaphor {} -> []
          AutonymousCode {}  -> []
          Deictic {}         -> []
          OpenTerm {}        -> []
      SemNom {}          -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []

    -- 3. Right-branching N^0 Nominal Compounding & Jackendoff (1984) N-E Metalinguistic Apposition:
    --    * Standard English compound (`HTTP router`, `` `dsh` runtime ``): right-headed (`n2`).
    --    * Close Apposition (`runtime \`@deepseek-ai/dsh\``, `plugin \`rdsh-settings\``):
    --      when `n1` is an unquoted common noun and `n2` is an autonymous inline `code`
    --      mention, `n1` is the sortal & morphological head (`runtime : Component`)!
    compoundRules = case drvCat left of
      CatN {}
        | drvRule left == RLex -> case drvCat right of
            CatN {} -> case drvSem left of
              SemNom n1 -> case drvSem right of
                SemNom n2 -> buildCompound n1 n2
                SemNP {}           -> []
                SemDet {}          -> []
                SemMod {}          -> []
                SemVP {}           -> []
                SemTrans {}        -> []
                SemCopulaAdj {}    -> []
                SemPrep {}         -> []
                SemGerund {}       -> []
                SemSent {}         -> []
                SemDiscourseMod {} -> []
                SemCondSub {}      -> []
                SemSentMod {}      -> []
                SemCoordConj {}    -> []
                SemCoordPart {}    -> []
                SemPunct           -> []
                SemAliasBind       -> []
                SemBindPart {}     -> []
              SemNP {}           -> []
              SemDet {}          -> []
              SemMod {}          -> []
              SemVP {}           -> []
              SemTrans {}        -> []
              SemCopulaAdj {}    -> []
              SemPrep {}         -> []
              SemGerund {}       -> []
              SemSent {}         -> []
              SemDiscourseMod {} -> []
              SemCondSub {}      -> []
              SemSentMod {}      -> []
              SemCoordConj {}    -> []
              SemCoordPart {}    -> []
              SemPunct           -> []
              SemAliasBind       -> []
              SemBindPart {}     -> []
            CatNP {}       -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
            Slash {}       -> []
        | otherwise -> []
      CatNP {}       -> []
      CatS           -> []
      CatPP {}       -> []
      CatComma       -> []
      CatAliasMarker -> []
      Slash {}       -> []
      where
        buildCompound n1 n2 =
          let isCloseAppos = not (nsIsCode n1) && nsIsCode n2
              concatIdent  = T.filter (/= ' ') (nsSurface n1 <> nsSurface n2)
              -- Soundness guard: if N1 + N2 ("billing router") does NOT match an exact
              -- compound identifier in \Gamma_{ext}, do NOT let N2 silently inherit a
              -- head-noun-derived Grounded symbol ("HttpRouter")!
              unmatchedHeadStatus = case nsStatus n2 of
                Grounded (SymbolId sid)
                  | T.toCaseFold (nsSurface n2) /= T.toCaseFold sid ->
                      OpenTerm (nsHeadLemma n2)
                  | otherwise -> Grounded (SymbolId sid)
                BoundAlias a sid   -> BoundAlias a sid
                StdPrimitive p     -> StdPrimitive p
                UnboundMetaphor m  -> UnboundMetaphor m
                AutonymousCode c   -> AutonymousCode c
                Deictic dk         -> Deictic dk
                OpenTerm t         -> OpenTerm t
              (headLemma, resolvedStatus, resolvedSort, bareFlag, codeFlag)
                | isCloseAppos =
                    let (apposStatus, apposSort) = case nsStatus n2 of
                          Grounded sid       -> (Grounded sid, nsSort n2)
                          BoundAlias {}      -> (nsStatus n1, nsSort n1)
                          StdPrimitive {}    -> (nsStatus n1, nsSort n1)
                          UnboundMetaphor {} -> (nsStatus n1, nsSort n1)
                          AutonymousCode {}  -> (nsStatus n1, nsSort n1)
                          Deictic {}         -> (nsStatus n1, nsSort n1)
                          OpenTerm {}        -> (nsStatus n1, nsSort n1)
                    in (nsHeadLemma n1, apposStatus, apposSort, True, False)
                | otherwise =
                    case lookupExactSymbol concatIdent symTbl of
                      Just entry -> (nsHeadLemma n2, Grounded (symId entry), symSort entry, nsBareNP n2, nsIsCode n2)
                      Nothing    -> (nsHeadLemma n2, unmatchedHeadStatus, nsSort n2, nsBareNP n2, nsIsCode n2)
              att = ModAttachment
                      { maModLemma  = if isCloseAppos then nsHeadLemma n2 else nsHeadLemma n1
                      , maTargetKey = headLemma
                      , maTargetCat = if isCloseAppos then AttachNAppos else AttachNComp
                      }
              combinedNom = NomSem
                { nsHeadLemma = headLemma
                , nsSurface   = mergedSurf
                , nsStatus    = resolvedStatus
                , nsSort      = resolvedSort
                , nsMods      = (if isCloseAppos then nsHeadLemma n2 else nsHeadLemma n1)
                                  : (nsMods n1 <> nsMods n2)
                , nsFocus     = combineFocus (nsFocus n1) (nsFocus n2)
                , nsAttaches  = att : (nsAttaches n1 <> nsAttaches n2)
                , nsPrecond   = nsPrecond n1 || nsPrecond n2
                , nsBareNP    = bareFlag
                , nsIsCode    = codeFlag
                }
          in [ Deriv
                 { drvCat = CatN resolvedSort
                 , drvSem = SemNom combinedNom
                 , drvRule = RCompound
                 , drvSpan = mergedSpan
                 , drvSurface = mergedSurf
                 , drvEffects = baseBag
                 }
             ]

    -- 4. Core Categorial Rules: FA (>), BA (<), FC (>B), BC (<B)
    appAndCompRules =
      forwardApp <> backwardApp <> forwardComp <> backwardComp

    -- Forward Application (>): X/Y  Y  =>  X
    -- Eisner NF constraint: left child must NOT be produced by Forward Composition (RFC).
    forwardApp
      | allowEisnerChild enforceEisnerNF (eisnerFwdAllowance (drvRule left)) =
          case drvCat left of
            Slash dir meta resCat argCat -> case dir of
              Fwd
                | catUnifies argCat (drvCat right) ->
                    applyFunctor lexPol RFA Fwd meta resCat left right mergedSpan mergedSurf baseBag
                | otherwise -> []
              Bwd -> []
            CatN {}        -> []
            CatNP {}       -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
      | otherwise = []

    -- Backward Application (<): Y  X\Y  =>  X
    -- Eisner NF constraint: right child must NOT be produced by Backward Composition (RBC).
    backwardApp
      | allowEisnerChild enforceEisnerNF (eisnerBwdAllowance (drvRule right)) =
          case drvCat right of
            Slash dir meta resCat argCat -> case dir of
              Bwd
                | catUnifies argCat (drvCat left) ->
                    applyFunctor lexPol RBA Bwd meta resCat right left mergedSpan mergedSurf baseBag
                | otherwise -> []
              Fwd -> []
            CatN {}        -> []
            CatNP {}       -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
      | otherwise = []

    -- Forward Harmonic Composition (>B): (X/Y)  (Y/Z)  =>  X/Z
    -- Eisner NF constraint: left child must NOT be RFC.
    forwardComp
      | allowEisnerChild enforceEisnerNF (eisnerFwdAllowance (drvRule left)) =
          case drvCat left of
            Slash dir1 m1 xCat y1Cat -> case dir1 of
              Fwd -> case drvCat right of
                Slash dir2 m2 y2Cat zCat -> case dir2 of
                  Fwd
                    | catUnifies y1Cat y2Cat ->
                        composeFunctors RFC Fwd m1 m2 xCat zCat left right mergedSpan mergedSurf baseBag
                    | otherwise -> []
                  Bwd -> []
                CatN {}        -> []
                CatNP {}       -> []
                CatS           -> []
                CatPP {}       -> []
                CatComma       -> []
                CatAliasMarker -> []
              Bwd -> []
            CatN {}        -> []
            CatNP {}       -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
      | otherwise = []

    -- Backward Harmonic Composition (<B): (Y\Z)  (X\Y)  =>  X\Z
    -- Eisner NF constraint: right child must NOT be RBC.
    backwardComp
      | allowEisnerChild enforceEisnerNF (eisnerBwdAllowance (drvRule right)) =
          case drvCat left of
            Slash dir2 m2 y2Cat zCat -> case dir2 of
              Bwd -> case drvCat right of
                Slash dir1 m1 xCat y1Cat -> case dir1 of
                  Bwd
                    | catUnifies y1Cat y2Cat ->
                        composeFunctors RBC Bwd m1 m2 xCat zCat right left mergedSpan mergedSurf baseBag
                    | otherwise -> []
                  Fwd -> []
                CatN {}        -> []
                CatNP {}       -> []
                CatS           -> []
                CatPP {}       -> []
                CatComma       -> []
                CatAliasMarker -> []
              Fwd -> []
            CatN {}        -> []
            CatNP {}       -> []
            CatS           -> []
            CatPP {}       -> []
            CatComma       -> []
            CatAliasMarker -> []
      | otherwise = []

combineFocus :: FocusMark -> FocusMark -> FocusMark
combineFocus f1 f2 = case (f1, f2) of
  (RoothFocused, RoothFocused) -> RoothFocused
  (RoothFocused, Unfocused)    -> RoothFocused
  (Unfocused, RoothFocused)    -> RoothFocused
  (Unfocused, Unfocused)       -> Unfocused

-- | Chierchia (1998) / Carlson (1977) bare-argument nominal type-shift:
-- Lifts modified plural or mass nominal bars (N_{pl/mass} -> NP) after attributive
-- adjectives, nominal compounds, or adnominal PPs have attached.
-- Restricted to non-lexical derivations (drvRule /= RLex) because unmodified bare
-- nominals already project a lexical NP supertag, preventing spurious unary cycles.
chierchiaBareShift :: Deriv -> [Deriv]
chierchiaBareShift d@Deriv { drvCat, drvSem, drvRule, drvSpan, drvSurface }
  | drvRule /= RLex = case drvCat of
      CatN s -> case drvSem of
        SemNom NomSem { nsHeadLemma, nsStatus, nsMods, nsFocus, nsAttaches, nsPrecond, nsBareNP }
          | nsBareNP ->
              let ent = EntityRef
                    { entHeadLemma = nsHeadLemma
                    , entSurface   = drvSurface
                    , entStatus    = nsStatus
                    , entSort      = s
                    , entRole      = RoleSubj
                    , entMods      = nsMods
                    , entFocus     = nsFocus
                    , entSpan      = drvSpan
                    }
              in [ d
                     { drvCat = CatNP s
                     , drvSem = SemNP ent nsPrecond nsAttaches
                     }
                 ]
          | otherwise -> []
        SemNP {}           -> []
        SemDet {}          -> []
        SemMod {}          -> []
        SemVP {}           -> []
        SemTrans {}        -> []
        SemCopulaAdj {}    -> []
        SemPrep {}         -> []
        SemGerund {}       -> []
        SemSent {}         -> []
        SemDiscourseMod {} -> []
        SemCondSub {}      -> []
        SemSentMod {}      -> []
        SemCoordConj {}    -> []
        SemCoordPart {}    -> []
        SemPunct           -> []
        SemAliasBind       -> []
        SemBindPart {}     -> []
      CatNP {}       -> []
      CatS           -> []
      CatPP {}       -> []
      CatComma       -> []
      CatAliasMarker -> []
      Slash {}       -> []
  | otherwise = []

-- | Imperative Mood Root Closure (T-Imp):
-- Projects a root-level uninflected verb phrase (S\NP) to an imperative clause S
-- with covert addressee subject \mathsf{pro}_{caller} : Agent (e.g. "Run `./install.sh`.").
imperativeRootShift :: Deriv -> [Deriv]
imperativeRootShift Deriv { drvCat, drvSem, drvSpan, drvSurface, drvEffects }
  | drvCat == vpCat = case drvSem of
      SemVP VPSem { vpPredLemma, vpPredSurface, vpTheme, vpObliques, vpAttaches, vpPolarity, vpIsCopula, vpDomains }
        | not vpIsCopula
        , isBaseImperativeForm vpPredLemma vpPredSurface ->
            let covertYou = EntityRef
                  { entHeadLemma = "caller"
                  , entSurface   = "(you)"
                  , entStatus    = Deictic (DiscourseParticipant "you")
                  , entSort      = Agent
                  , entRole      = RoleSubj
                  , entMods      = []
                  , entFocus     = Unfocused
                  , entSpan      = drvSpan
                  }
                clause = ClauseLF
                  { clfPredLemma   = vpPredLemma
                  , clfPredSurface = vpPredSurface
                  , clfAgent       = Just covertYou
                  , clfTheme       = vpTheme
                  , clfObliques    = reverse vpObliques
                  , clfAttachments = vpAttaches
                  , clfPolarity    = vpPolarity
                  , clfRhetorical  = RNullParataxis
                  , clfInfo        = InfoAssertion vpPredLemma
                  , clfQudDomains  = Set.delete "precond_violation" vpDomains
                  , clfEffects     = drvEffects
                  , clfRawText     = drvSurface
                  , clfSpan        = drvSpan
                  }
            in [ Deriv
                   { drvCat     = CatS
                   , drvSem     = SemSent (SentSimplex clause)
                   , drvRule    = RBA
                   , drvSpan    = drvSpan
                   , drvSurface = drvSurface
                   , drvEffects = emptyBag
                   }
               ]
        | otherwise -> []
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []
  | otherwise = []
  where
    isBaseImperativeForm lemma surf =
      let low = T.toCaseFold surf
      in low == T.toCaseFold lemma && not ("ing" `T.isSuffixOf` low)

-- | Structural category unification (sort subsumption is checked separately in
-- semantic application so sort clashes produce explicit E301 diagnostics rather
-- than silent parse failure!).
catUnifies :: Cat -> Cat -> Bool
catUnifies c1 c2 = case c1 of
  CatN {} -> case c2 of
    CatN {}        -> True
    CatNP {}       -> False
    CatS           -> False
    CatPP {}       -> False
    CatComma       -> False
    CatAliasMarker -> False
    Slash {}       -> False
  CatNP {} -> case c2 of
    CatNP {}       -> True
    CatN {}        -> False
    CatS           -> False
    CatPP {}       -> False
    CatComma       -> False
    CatAliasMarker -> False
    Slash {}       -> False
  CatS -> case c2 of
    CatS           -> True
    CatN {}        -> False
    CatNP {}       -> False
    CatPP {}       -> False
    CatComma       -> False
    CatAliasMarker -> False
    Slash {}       -> False
  CatPP p1 _s1 -> case c2 of
    CatPP p2 _s2   -> p1 == p2
    CatN {}        -> False
    CatNP {}       -> False
    CatS           -> False
    CatComma       -> False
    CatAliasMarker -> False
    Slash {}       -> False
  CatComma       -> False
  CatAliasMarker -> False
  Slash d1 _m1 r1 a1 -> case c2 of
    Slash d2 _m2 r2 a2 -> d1 == d2 && catUnifies r1 r2 && catUnifies a1 a2
    CatN {}            -> False
    CatNP {}           -> False
    CatS               -> False
    CatPP {}           -> False
    CatComma           -> False
    CatAliasMarker     -> False

-- | Execute semantic function application alongside selectional restriction &
-- coeffect obligation tracking.
applyFunctor
  :: LexiconPolicy
  -> RuleTag
  -> SlashDir
  -> SlashMeta
  -> Cat
  -> Deriv -- ^ Functor derivation
  -> Deriv -- ^ Argument derivation
  -> Span
  -> Text
  -> CoeffectBag
  -> [Deriv]
applyFunctor lexPol ruleTag _dir _meta resCat fnDrv argDrv sp surf bag0 =
  case drvSem fnDrv of
    -- (a) Determiner + Nominal: (NP/N) + N -> NP
    SemDet detSurf mPol mDeictic -> case drvSem argDrv of
      SemNom NomSem { nsHeadLemma, nsStatus, nsSort, nsMods, nsFocus, nsAttaches, nsPrecond } ->
        let entStatus' = case mDeictic of
              Nothing -> nsStatus
              Just dk -> case dk of
                DetDemonstrative d      -> Deictic (DetDemonstrative d)
                BareDemonstrative {}    -> nsStatus
                PersonalAnaphor {}      -> nsStatus
                DiscourseParticipant {} -> nsStatus
            ent = EntityRef
              { entHeadLemma = nsHeadLemma
              , entSurface   = surf
              , entStatus    = entStatus'
              , entSort      = nsSort
              , entRole      = RoleSubj
              , entMods      = detSurf : nsMods
              , entFocus     = nsFocus
              , entSpan      = sp
              }
            -- Note: negative determiner ("no") can propagate to clause polarity when attached
            isPrecond =
              nsPrecond
              || (mPol == Just PolNeg && nsHeadLemma `elem` ["name", "input", "key", "value", "argument"])
        in [ Deriv
               { drvCat = CatNP nsSort
               , drvSem = SemNP ent isPrecond nsAttaches
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0
               }
           ]
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (b) Nominal Modifier or VP Modifier / Auxiliary:
    SemMod ModSem { msLemma, msSurface, msMode, msReqSort, msReqAnim, msPolarity, msPrecondAdj, msWitness, msOblique, msAttaches } ->
      case drvSem argDrv of
        -- (b1) Nominal Modifier: (N/N) + N -> N   or   N + (N\N) -> N
        SemNom nom@NomSem { nsHeadLemma, nsSurface, nsStatus, nsSort, nsMods, nsAttaches } ->
          let headQ        = resolveNominalQualia nsHeadLemma nsStatus nsSort
              extraIdioms  = lpAllowIdioms lexPol
              tclOutcome   = justifyModifierTCLWith extraIdioms msSurface nsHeadLemma nsSort headQ msReqAnim (drvSpan fnDrv)
              tclBag       = tclModOutcomeToBag tclOutcome
              veridOutcome =
                justifyVeridicalTCLWith
                  extraIdioms
                  msMode
                  msLemma
                  msSurface
                  nsHeadLemma
                  nsSurface
                  nsSort
                  headQ
                  (drvSpan fnDrv)
                  sp
              veridBag     = tclVeridicalOutcomeToBag veridOutcome
              isIdiom      =
                isCoComposedIdiomWith extraIdioms msLemma nsHeadLemma
                || isVeridicalCoComposedWith extraIdioms msLemma nsHeadLemma
              selBag       =
                if isIdiom
                  then emptyBag
                  else checkModSort fnDrv msSurface nsSurface nsSort msReqSort sp
              dimSortBag   = checkMeasureSortCompatibility fnDrv msSurface nsSurface nsSort msWitness sp
              reboundBag   =
                rebindBagWitnesses (LocusEntity (T.toCaseFold nsHeadLemma)) (drvEffects fnDrv)
                <> drvEffects argDrv
              oblBag       = mkModObligation (LocusNominalAdj nsHeadLemma nsSurface) msMode msLemma msSurface (drvSpan fnDrv) sp
              att          = ModAttachment msLemma nsHeadLemma AttachN
              nom'         = nom
                { nsSurface  = surf
                , nsMods     = msLemma : nsMods
                , nsAttaches = att : (msAttaches <> nsAttaches)
                , nsPrecond  = nsPrecond nom || msPrecondAdj
                }
          in [ Deriv
                 { drvCat = CatN nsSort
                 , drvSem = SemNom nom'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = reboundBag <> tclBag <> veridBag <> selBag <> dimSortBag <> oblBag
                 }
             ]
        -- (b2) VP Modifier / Auxiliary: (VP/VP) + VP -> VP  or  VP + (VP\VP) -> VP
        --      Percolates TCL subject-oriented adverb animacy presupposition \pi_{subj}!
        SemVP vp@VPSem { vpPredLemma, vpPredSurface, vpSubjReqAnim, vpAdvAnimOrigin, vpObliques, vpAttaches, vpPolarity, vpIsSpecific } ->
          let pol' = case msPolarity of
                Just PolNeg -> flipPolarity vpPolarity
                Just PolPos -> vpPolarity
                Nothing     -> vpPolarity
              oblBag = mkModObligation (LocusVerbalOrClausal vpPredSurface) msMode msLemma msSurface (drvSpan fnDrv) sp
              obls'  = case msOblique of
                Just obl -> obl : vpObliques
                Nothing  -> vpObliques
              att    = ModAttachment msLemma vpPredLemma AttachVP
              spec'  = vpIsSpecific || witnessIsSpecific msWitness
              (anim', advOrig') =
                if msReqAnim > vpSubjReqAnim
                  then (msReqAnim, Just (msSurface, drvSpan fnDrv))
                  else (vpSubjReqAnim, vpAdvAnimOrigin)
              vp'    = vp
                { vpPolarity      = pol'
                , vpSubjReqAnim   = anim'
                , vpAdvAnimOrigin = advOrig'
                , vpObliques      = obls'
                , vpAttaches      = att : (msAttaches <> vpAttaches)
                , vpIsSpecific    = spec'
                }
          in [ Deriv
                 { drvCat = vpCat
                 , drvSem = SemVP vp'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> oblBag
                 }
             ]
        -- (b3) Adjectival Intensifier: ((N/N)/(N/N)) + (N/N) -> (N/N)
        --      Preserves inner adjective's head lemma, sort restriction, and mode
        --      while recording the outer intensifier's coeffect obligation.
        SemMod m2@ModSem
          { msLemma      = m2Lemma
          , msSurface    = m2Surface
          , msReqAnim    = m2ReqAnim
          , msPolarity   = m2Polarity
          , msPrecondAdj = m2PrecondAdj
          , msAttaches   = m2Attaches
          } ->
          let oblBag = mkModObligation (LocusVerbalOrClausal m2Surface) msMode msLemma msSurface (drvSpan fnDrv) sp
              att    = ModAttachment msLemma m2Lemma AttachN
              m2'    = m2
                { msSurface    = surf
                , msReqAnim    = max msReqAnim m2ReqAnim
                , msPolarity   = mergeOptionalPolarity msPolarity m2Polarity
                , msPrecondAdj = msPrecondAdj || m2PrecondAdj
                , msAttaches   = att : (msAttaches <> m2Attaches)
                }
          in [ Deriv
                 { drvCat = drvCat argDrv
                 , drvSem = SemMod m2'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> oblBag
                 }
             ]
        -- (b4) Clausal Adverbial / Preposed Contrastive PP: (S/S) + S -> S
        SemSent sent0 ->
          let oblBag = mkModObligation (LocusVerbalOrClausal "<clause>") msMode msLemma msSurface (drvSpan fnDrv) sp
              sent1  = case msOblique of
                Just oblPair
                  | fst oblPair == "unlike" -> attachRhetorical RContrast sent0
                  | otherwise               -> sent0
                Nothing -> sent0
              sentFinal = attachEffectsToSentence (bag0 <> oblBag) sent1
          in [ Deriv
                 { drvCat = CatS
                 , drvSem = SemSent sentFinal
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = emptyBag
                 }
             ]
        SemNP {}           -> []
        SemDet {}          -> []
        SemTrans {}        -> []
        SemCopulaAdj {}    -> []
        SemPrep {}         -> []
        SemGerund {}       -> []
        SemDiscourseMod {} -> []
        SemCondSub {}      -> []
        SemSentMod {}      -> []
        SemCoordConj {}    -> []
        SemCoordPart {}    -> []
        SemPunct           -> []
        SemAliasBind       -> []
        SemBindPart {}     -> []

    -- (c) Preposition + NP -> Adnominal (N\N) or Adverbial (VP\VP) Modifier
    SemPrep prepLemma pMode targetReqSort isMech -> case drvSem argDrv of
      SemNP ent0 _isPre npAtts ->
        let ent = ent0 { entRole = RoleOblique }
            refinedArgBag =
              if prepLemma `elem` ["within", "under"]
                then refineBagBoundUpper (drvEffects argDrv)
                else drvEffects argDrv
            prepBag = drvEffects fnDrv <> refinedArgBag
            hasExistingSymbolWit = any isConcreteSymbolWit (bagWitnesses refinedArgBag)
            mNewWit =
              if isMech && entSort ent /= Metric && isGroundedOrPrim (entStatus ent)
                then Just (WMechanistic LocusClauseEvent surf sp)
                else case entStatus ent of
                  Grounded sid
                    | entSort ent == Fault && not hasExistingSymbolWit ->
                        Just (WConcreteSymbol sid LocusClauseEvent sp)
                    | otherwise -> Nothing
                  BoundAlias _alias sid
                    | entSort ent == Fault && not hasExistingSymbolWit ->
                        Just (WConcreteSymbol sid LocusClauseEvent sp)
                    | otherwise -> Nothing
                  StdPrimitive {}    -> Nothing
                  UnboundMetaphor {} -> Nothing
                  AutonymousCode {}  -> Nothing
                  Deictic {}         -> Nothing
                  OpenTerm {}        -> Nothing
            finalBag = prepBag <> maybe emptyBag emitWitness mNewWit
            mSpecWit = case mNewWit of
              Just w  -> Just w
              Nothing -> findFirstSpecificWitness (bagWitnesses finalBag)
            modSem = ModSem
              { msLemma      = prepLemma <> ":" <> entityCanonicalKey ent
              , msSurface    = surf
              , msMode       = pMode
              , msReqSort    = targetReqSort
              , msReqAnim    = AnimInanimatePassive
              , msPolarity   = if prepLemma == "without" then Just PolPos else Nothing
              , msPrecondAdj = False
              , msWitness    = mSpecWit
              , msOblique    = Just (prepLemma, ent)
              , msAttaches   = npAtts
              }
        in [ Deriv
               { drvCat = resCat
               , drvSem = SemMod modSem
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = finalBag
               }
           ]
      SemNom {}          -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (c2) Gerund Nominalization + Object NP: (NP[Process]/NP) + NP -> NP[Process]
    SemGerund gStem -> case drvSem argDrv of
      SemNP obj _isPre atts ->
        let gEnt = EntityRef
              { entHeadLemma = gStem <> ":" <> entHeadLemma obj
              , entSurface   = surf
              , entStatus    = StdPrimitive gStem
              , entSort      = Process
              , entRole      = RoleObj
              , entMods      = []
              , entFocus     = Unfocused
              , entSpan      = sp
              }
        in [ Deriv
               { drvCat = CatNP Process
               , drvSem = SemNP gEnt False atts
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0
               }
           ]
      SemNom {}          -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (d) Transitive Verb + Object NP: ((S\NP)/NP) + NP -> (S\NP)
    SemTrans vp@VPSem { vpPredSurface, vpObjReqSort, vpAttaches, vpIsFaultVerb, vpIsSpecific, vpDomains } ->
      case drvSem argDrv of
        SemNP obj0 isObjPrecond objAtts ->
          let obj    = obj0 { entRole = RoleObj }
              selBag = checkVerbArgSort vpPredSurface obj (entSort obj) vpObjReqSort sp
              -- Check if object upgrades fault specificity (e.g. `ErrNotFound`, bound alias, or HTTP status)
              upgradedSpecific =
                vpIsSpecific
                || (isGroundedFaultStatus (entStatus obj) && entSort obj == Fault)
                || any (`T.isInfixOf` entSurface obj) ["404", "400", "401", "403", "409", "422", "500", "503"]
              domainsWithObj =
                (if isObjPrecond then Set.insert "precond_violation" else id)
                  (Set.insert (T.toCaseFold (entHeadLemma obj)) vpDomains)
              vp' = vp
                { vpTheme       = Just obj
                , vpAttaches    = objAtts <> vpAttaches
                , vpIsSpecific  = upgradedSpecific
                , vpIsFaultVerb = vpIsFaultVerb || entSort obj == Fault
                , vpDomains     = domainsWithObj
                }
          in [ Deriv
                 { drvCat = vpCat
                 , drvSem = SemVP vp'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> selBag
                 }
             ]
        SemNom {}          -> []
        SemDet {}          -> []
        SemMod {}          -> []
        SemVP {}           -> []
        SemTrans {}        -> []
        SemCopulaAdj {}    -> []
        SemPrep {}         -> []
        SemGerund {}       -> []
        SemSent {}         -> []
        SemDiscourseMod {} -> []
        SemCondSub {}      -> []
        SemSentMod {}      -> []
        SemCoordConj {}    -> []
        SemCoordPart {}    -> []
        SemPunct           -> []
        SemAliasBind       -> []
        SemBindPart {}     -> []

    -- (e) Copula + Predicative Adjective: ((S\NP)/(N/N)) + (N/N) -> (S\NP)
    SemCopulaAdj copPol -> case drvSem argDrv of
      SemMod ModSem { msLemma, msSurface, msMode, msReqSort, msReqAnim, msPolarity, msPrecondAdj, msAttaches } ->
        let finalPol = case msPolarity of
              Just PolNeg -> flipPolarity copPol
              Just PolPos -> copPol
              Nothing     -> copPol
            oblBag = mkModObligation LocusPredicativeAdj msMode msLemma msSurface (drvSpan argDrv) sp
            vpSem = VPSem
              { vpPredLemma     = "be:" <> msLemma
              , vpPredSurface   = msSurface
              , vpPredSpan      = drvSpan argDrv
              , vpSubjReqSort   = msReqSort
              , vpSubjReqAnim   = msReqAnim
              , vpAdvAnimOrigin = Nothing
              , vpObjReqSort    = TopSort
              , vpTheme         = Nothing
              , vpObliques      = []
              , vpAttaches      = msAttaches
              , vpPolarity      = finalPol
              , vpIsFaultVerb   = msLemma `elem` ["invalid", "erroneous", "rejected", "broken"]
              , vpIsSpecific    = False
              , vpIsCopula      = True
              , vpDomains       =
                  (if msPrecondAdj then Set.singleton "precond_violation" else Set.empty)
                  <> Set.singleton (T.toCaseFold msLemma)
              }
        in [ Deriv
               { drvCat = vpCat
               , drvSem = SemVP vpSem
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0 <> oblBag
               }
           ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (g) Subject NP + VP: NP + (S\NP) -> S  (Clausal Projection, TCL Justification & Coeffect Discharge!)
    SemVP VPSem
      { vpPredLemma
      , vpPredSurface
      , vpPredSpan
      , vpSubjReqSort
      , vpSubjReqAnim
      , vpAdvAnimOrigin
      , vpTheme
      , vpObliques
      , vpAttaches
      , vpPolarity
      , vpIsFaultVerb
      , vpIsSpecific
      , vpIsCopula
      , vpDomains
      } -> case drvSem argDrv of
        SemNP subj0 isSubjPrecond subjAtts ->
          let isExpletiveThere = T.toCaseFold (entHeadLemma subj0) == "there"
              isBareOrPronoun = case entStatus subj0 of
                Deictic dk -> case dk of
                  BareDemonstrative {}    -> True
                  PersonalAnaphor {}      -> True
                  DetDemonstrative {}     -> False
                  DiscourseParticipant {} -> False
                Grounded {}        -> False
                BoundAlias {}      -> False
                StdPrimitive {}    -> False
                UnboundMetaphor {} -> False
                AutonymousCode {}  -> False
                OpenTerm {}        -> False
              subj       = subj0 { entRole = RoleSubj }
              subjQ      = resolveNominalQualia (entHeadLemma subj) (entStatus subj) (entSort subj)
              animOrigin = case vpAdvAnimOrigin of
                Nothing               -> OriginVerb vpPredLemma vpPredSurface vpPredSpan
                Just (advSurf, advSp) -> OriginPercolatedAdverb advSurf advSp vpPredLemma vpPredSurface vpPredSpan
              tclOutcome =
                if isExpletiveThere || isBareOrPronoun
                  then TclSubjTrivial
                  else justifySubjectTCL
                         vpSubjReqAnim
                         (entHeadLemma <$> vpTheme)
                         (entHeadLemma subj)
                         (entSort subj)
                         subjQ
                         animOrigin
              tclBag = tclSubjOutcomeToBag tclOutcome
              -- Suppress duplicate E301 sort warning when TCL animacy clash already explains it!
              selBag =
                if isExpletiveThere
                  then emptyBag
                  else case tclOutcome of
                    TclSubjViolation {}          -> emptyBag
                    TclSubjTrivial               -> checkVerbArgSort vpPredSurface subj (entSort subj) vpSubjReqSort sp
                    TclSubjSatisfied             -> checkVerbArgSort vpPredSurface subj (entSort subj) vpSubjReqSort sp
                    TclSubjLockHoldCoComposition -> checkVerbArgSort vpPredSurface subj (entSort subj) vpSubjReqSort sp
              fullBag    = bag0 <> tclBag <> selBag
              hasPrecond = isSubjPrecond || Set.member "precond_violation" vpDomains
              aliasDefInfo = case vpTheme of
                Nothing -> Nothing
                Just th -> case entStatus th of
                  BoundAlias m sid
                    | vpIsCopula -> Just (InfoAliasDefinition m sid)
                    | otherwise  -> Nothing
                  Grounded {}        -> Nothing
                  StdPrimitive {}    -> Nothing
                  UnboundMetaphor {} -> Nothing
                  AutonymousCode {}  -> Nothing
                  Deictic {}         -> Nothing
                  OpenTerm {}        -> Nothing
              infoCls = case aliasDefInfo of
                Just aliasInfo -> aliasInfo
                Nothing
                  | hasPrecond && not vpIsFaultVerb -> InfoPrecondViolation surf
                  | vpIsFaultVerb && vpIsSpecific   -> InfoSpecificFault surf
                  | vpIsFaultVerb                   -> InfoGenericFault surf
                  | isExpletiveThere -> case vpTheme of
                      Just th
                        | entSort th == Fault ->
                            if vpIsSpecific then InfoSpecificFault surf else InfoGenericFault surf
                        | otherwise -> InfoExistentialIntro surf
                      Nothing -> InfoExistentialIntro surf
                  | otherwise -> InfoAssertion vpPredLemma
              domains =
                Set.insert (T.toCaseFold vpPredLemma)
                  $ Set.insert (T.toCaseFold (entHeadLemma subj)) vpDomains
              clause = ClauseLF
                { clfPredLemma   = vpPredLemma
                , clfPredSurface = vpPredSurface
                , clfAgent       = if isExpletiveThere then Nothing else Just subj
                , clfTheme       = vpTheme
                , clfObliques    = reverse vpObliques
                , clfAttachments = subjAtts <> vpAttaches
                , clfPolarity    = vpPolarity
                , clfRhetorical  = RNullParataxis
                , clfInfo        = infoCls
                , clfQudDomains  = Set.delete "precond_violation" domains
                , clfEffects     = fullBag
                , clfRawText     = surf
                , clfSpan        = sp
                }
          in [ Deriv
                 { drvCat = CatS
                 , drvSem = SemSent (SentSimplex clause)
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = emptyBag -- Coeffects captured inside clause for top-level S discharge!
                 }
             ]
        SemNom {}          -> []
        SemDet {}          -> []
        SemMod {}          -> []
        SemVP {}           -> []
        SemTrans {}        -> []
        SemCopulaAdj {}    -> []
        SemPrep {}         -> []
        SemGerund {}       -> []
        SemSent {}         -> []
        SemDiscourseMod {} -> []
        SemCondSub {}      -> []
        SemSentMod {}      -> []
        SemCoordConj {}    -> []
        SemCoordPart {}    -> []
        SemPunct           -> []
        SemAliasBind       -> []
        SemBindPart {}     -> []

    -- (h) Discourse Adverbial + S: (S/S) + S -> S
    SemDiscourseMod rel -> case drvSem argDrv of
      SemSent sent ->
        [ Deriv
            { drvCat = CatS
            , drvSem = SemSent (attachRhetorical rel sent)
            , drvRule = ruleTag
            , drvSpan = sp
            , drvSurface = surf
            , drvEffects = bag0
            }
        ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (i) Conditional Subordinator + Premise S: ((S/S)/S) + S -> (S/S)
    SemCondSub isUnless -> case drvSem argDrv of
      SemSent premSent ->
        let markedPrem = markConditionalPremise isUnless premSent
            condRel    = if isUnless then RException else RCondition
        in [ Deriv
               { drvCat = resCat
               , drvSem = SemSentMod condRel markedPrem
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0
               }
           ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (j) Partially Applied Conditional + Consequent S -> Duplex DRS K_1 => K_2
    SemSentMod _rel premSent -> case drvSem argDrv of
      SemSent consqSent ->
        let premClause  = primaryClauseWithEffects premSent
            consqClause = primaryClauseWithEffects consqSent
        in [ Deriv
               { drvCat = CatS
               , drvSem = SemSent (SentDuplexCond (DuplexCond premClause consqClause sp))
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0
               }
           ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (k) Coordinator + Right S -> Partially Applied S\S
    SemCoordConj rel -> case drvSem argDrv of
      SemSent rightSent ->
        [ Deriv
            { drvCat = Slash Bwd (plainSlash TopSort) CatS CatS
            , drvSem = SemCoordPart rel (attachRhetorical rel rightSent)
            , drvRule = ruleTag
            , drvSpan = sp
            , drvSurface = surf
            , drvEffects = bag0
            }
        ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    -- (l) Left S + (Conj Right S) -> Coordinated SentenceLF
    SemCoordPart rel rightSent -> case drvSem argDrv of
      SemSent leftSent ->
        [ Deriv
            { drvCat = CatS
            , drvSem = SemSent (SentCoord (CoordSentence rel leftSent rightSent sp))
            , drvRule = ruleTag
            , drvSpan = sp
            , drvSurface = surf
            , drvEffects = bag0
            }
        ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemMod {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    SemNom {}       -> []
    SemNP {}        -> []
    SemSent {}      -> []
    SemPunct        -> []
    SemAliasBind    -> []
    SemBindPart {}  -> []

isConcreteSymbolWit :: Witness -> Bool
isConcreteSymbolWit = \case
  WConcreteSymbol {} -> True
  WQuantitative {}   -> False
  WAsymptotic {}     -> False
  WMechanistic {}    -> False
  WPrivativeFoil {}  -> False

findFirstSpecificWitness :: [Witness] -> Maybe Witness
findFirstSpecificWitness = \case
  [] -> Nothing
  (w : ws)
    | witnessIsSpecific (Just w) -> Just w
    | otherwise                  -> findFirstSpecificWitness ws

witnessIsSpecific :: Maybe Witness -> Bool
witnessIsSpecific = \case
  Nothing -> False
  Just w -> case w of
    WQuantitative {}   -> True
    WAsymptotic {}     -> True
    WMechanistic {}    -> True
    WConcreteSymbol {} -> True
    WPrivativeFoil {}  -> False

isGroundedFaultStatus :: RefStatus -> Bool
isGroundedFaultStatus = \case
  Grounded {}        -> True
  BoundAlias {}      -> True
  StdPrimitive {}    -> False
  UnboundMetaphor {} -> False
  AutonymousCode {}  -> False
  Deictic {}         -> False
  OpenTerm {}        -> False

markConditionalPremise :: Bool -> SentenceLF -> SentenceLF
markConditionalPremise isUnless = \case
  SentSimplex prem0 ->
    SentSimplex (updatePremClause prem0)
  SentDuplexCond dc@DuplexCond { dcPremise } ->
    SentDuplexCond dc { dcPremise = updatePremClause dcPremise }
  SentCoord cs@CoordSentence { csLeft } ->
    SentCoord cs { csLeft = markConditionalPremise isUnless csLeft }
  where
    updatePremClause c =
      if isUnless
        then c { clfPolarity = flipPolarity (clfPolarity c), clfRhetorical = RException }
        else c { clfRhetorical = RCondition }

primaryClauseWithEffects :: SentenceLF -> ClauseLF
primaryClauseWithEffects = \case
  SentSimplex c -> c
  SentDuplexCond DuplexCond { dcPremise, dcConsequent, dcSpan } ->
    dcPremise
      { clfEffects     = clfEffects dcPremise <> clfEffects dcConsequent
      , clfQudDomains  = clfQudDomains dcPremise <> clfQudDomains dcConsequent
      , clfAttachments = clfAttachments dcPremise <> clfAttachments dcConsequent
      , clfSpan        = dcSpan
      }
  sent@(SentCoord CoordSentence { csSpan }) ->
    let clauses = sentenceClauses sent
        firstC  = NE.head clauses
        restCs  = NE.tail clauses
    in firstC
         { clfEffects     = clfEffects firstC <> foldMap clfEffects restCs
         , clfQudDomains  = clfQudDomains firstC <> foldMap clfQudDomains restCs
         , clfAttachments = clfAttachments firstC <> concatMap clfAttachments restCs
         , clfSpan        = csSpan
         }

-- | Harmonic Function Composition (>B and <B) for modifier stacks and
-- auxiliary/adverb + transitive-verb complexes!
composeFunctors
  :: RuleTag
  -> SlashDir
  -> SlashMeta
  -> SlashMeta
  -> Cat
  -> Cat
  -> Deriv -- ^ Outer functor (X/Y or X\Y)
  -> Deriv -- ^ Inner functor (Y/Z or Y\Z)
  -> Span
  -> Text
  -> CoeffectBag
  -> [Deriv]
composeFunctors ruleTag dir _mOuter mInner xCat zCat outerDrv innerDrv sp surf bag0 =
  case drvSem outerDrv of
    SemMod m1 ->
      case drvSem innerDrv of
        -- (VP/VP) + ((S\NP)/NP) -> (S\NP)/NP   (e.g. "does not accept", "eagerly routes")
        SemTrans vp@VPSem { vpPredLemma, vpPredSurface, vpSubjReqAnim, vpAdvAnimOrigin, vpObliques, vpAttaches, vpPolarity, vpIsSpecific } ->
          let pol' = case msPolarity m1 of
                Just PolNeg -> flipPolarity vpPolarity
                Just PolPos -> vpPolarity
                Nothing     -> vpPolarity
              oblBag = mkModObligation (LocusVerbalOrClausal vpPredSurface) (msMode m1) (msLemma m1) (msSurface m1) (drvSpan outerDrv) sp
              obls'  = case msOblique m1 of
                Just obl -> obl : vpObliques
                Nothing  -> vpObliques
              att    = ModAttachment (msLemma m1) vpPredLemma AttachVP
              spec'  = vpIsSpecific || witnessIsSpecific (msWitness m1)
              (anim', advOrig') =
                if msReqAnim m1 > vpSubjReqAnim
                  then (msReqAnim m1, Just (msSurface m1, drvSpan outerDrv))
                  else (vpSubjReqAnim, vpAdvAnimOrigin)
              vp'    = vp
                { vpPolarity      = pol'
                , vpSubjReqAnim   = anim'
                , vpAdvAnimOrigin = advOrig'
                , vpObliques      = obls'
                , vpAttaches      = att : (msAttaches m1 <> vpAttaches)
                , vpIsSpecific    = spec'
                }
          in [ Deriv
                 { drvCat = Slash dir mInner xCat zCat
                 , drvSem = SemTrans vp'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> oblBag
                 }
             ]

        -- (VP/VP) + ((S\NP)/(N/N)) -> (S\NP)/(N/N)   (e.g. "is not", "will be", "really is")
        SemCopulaAdj copPol ->
          let pol' = case msPolarity m1 of
                Just PolNeg -> flipPolarity copPol
                Just PolPos -> copPol
                Nothing     -> copPol
              obl1 = mkModObligation (LocusVerbalOrClausal "be") (msMode m1) (msLemma m1) (msSurface m1) (drvSpan outerDrv) sp
          in [ Deriv
                 { drvCat = Slash dir mInner xCat zCat
                 , drvSem = SemCopulaAdj pol'
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> obl1
                 }
             ]

        -- (N/N) + (N/N) -> N/N   or   (VP/VP) + (VP/VP) -> VP/VP
        -- Note: under Eisner NF, left-nested composition is blocked when applied,
        -- while raw CKY explores it, letting us measure exact spurious ambiguity!
        SemMod m2 ->
          let combinedMode = mergeCollocModes (msMode m1) (msMode m2)
              obl1 = mkModObligation (LocusVerbalOrClausal (msSurface m2)) (msMode m1) (msLemma m1) (msSurface m1) (drvSpan outerDrv) sp
              mComp = m2
                { msLemma      = msLemma m1 <> "+" <> msLemma m2
                , msSurface    = surf
                , msMode       = combinedMode
                , msReqAnim    = max (msReqAnim m1) (msReqAnim m2)
                , msPolarity   = mergeOptionalPolarity (msPolarity m1) (msPolarity m2)
                , msPrecondAdj = msPrecondAdj m1 || msPrecondAdj m2
                , msAttaches   = msAttaches m1 <> msAttaches m2
                }
          in [ Deriv
                 { drvCat = Slash dir mInner xCat zCat
                 , drvSem = SemMod mComp
                 , drvRule = ruleTag
                 , drvSpan = sp
                 , drvSurface = surf
                 , drvEffects = bag0 <> obl1
                 }
             ]

        SemNom {}          -> []
        SemNP {}           -> []
        SemDet {}          -> []
        SemVP {}           -> []
        SemPrep {}         -> []
        SemGerund {}       -> []
        SemSent {}         -> []
        SemDiscourseMod {} -> []
        SemCondSub {}      -> []
        SemSentMod {}      -> []
        SemCoordConj {}    -> []
        SemCoordPart {}    -> []
        SemPunct           -> []
        SemAliasBind       -> []
        SemBindPart {}     -> []

    -- (NP/N) + (N/N) -> NP/N  (Determiner + Adjective composition in raw CKY!)
    SemDet detSurf mPol mDeic -> case drvSem innerDrv of
      SemMod m2 ->
        let obl2 = mkModObligation (LocusVerbalOrClausal "<nominal>") (msMode m2) (msLemma m2) (msSurface m2) (drvSpan innerDrv) sp
            pol' = if msPrecondAdj m2 then Just PolNeg else mPol
        in [ Deriv
               { drvCat = Slash dir mInner xCat zCat
               , drvSem = SemDet (detSurf <> "+" <> msLemma m2) pol' mDeic
               , drvRule = ruleTag
               , drvSpan = sp
               , drvSurface = surf
               , drvEffects = bag0 <> obl2
               }
           ]
      SemNom {}          -> []
      SemNP {}           -> []
      SemDet {}          -> []
      SemVP {}           -> []
      SemTrans {}        -> []
      SemCopulaAdj {}    -> []
      SemPrep {}         -> []
      SemGerund {}       -> []
      SemSent {}         -> []
      SemDiscourseMod {} -> []
      SemCondSub {}      -> []
      SemSentMod {}      -> []
      SemCoordConj {}    -> []
      SemCoordPart {}    -> []
      SemPunct           -> []
      SemAliasBind       -> []
      SemBindPart {}     -> []

    SemNom {}          -> []
    SemNP {}           -> []
    SemVP {}           -> []
    SemTrans {}        -> []
    SemCopulaAdj {}    -> []
    SemPrep {}         -> []
    SemGerund {}       -> []
    SemSent {}         -> []
    SemDiscourseMod {} -> []
    SemCondSub {}      -> []
    SemSentMod {}      -> []
    SemCoordConj {}    -> []
    SemCoordPart {}    -> []
    SemPunct           -> []
    SemAliasBind       -> []
    SemBindPart {}     -> []

-- | Explicit priority rank of 'CollocMode' values for harmonic composition.
collocPriority :: CollocMode -> Int
collocPriority = \case
  Intersective                       -> 0
  PrivativeFoil                      -> 1
  EvidentialQuant                    -> 2
  SubsectiveGradable                 -> 3
  EvaluativeSpeaker                  -> 4
  VeridicalModifier VeridicalTrouser -> 5
  VeridicalModifier VeridicalVerum   -> 6

-- | Exhaustive merge of collocation modes following the strict lattice priority:
-- @VeridicalVerum > VeridicalTrouser > EvaluativeSpeaker > SubsectiveGradable > EvidentialQuant > PrivativeFoil > Intersective@.
mergeCollocModes :: CollocMode -> CollocMode -> CollocMode
mergeCollocModes m1 m2 =
  if collocPriority m1 >= collocPriority m2 then m1 else m2

-- | Exhaustive merge of optional modifier polarity flags.
mergeOptionalPolarity :: Maybe Polarity -> Maybe Polarity -> Maybe Polarity
mergeOptionalPolarity mp1 mp2 = case (mp1, mp2) of
  (Just PolNeg, Just PolNeg) -> Just PolPos
  (Just PolNeg, Just PolPos) -> Just PolNeg
  (Just PolNeg, Nothing)     -> Just PolNeg
  (Just PolPos, Just PolNeg) -> Just PolNeg
  (Nothing,     Just PolNeg) -> Just PolNeg
  (Just PolPos, Just PolPos) -> Just PolPos
  (Just PolPos, Nothing)     -> Just PolPos
  (Nothing,     Just PolPos) -> Just PolPos
  (Nothing,     Nothing)     -> Nothing

attachRhetorical :: RhetoricalRel -> SentenceLF -> SentenceLF
attachRhetorical rel = \case
  SentSimplex c ->
    SentSimplex (c { clfRhetorical = rel })
  SentDuplexCond dc@DuplexCond { dcConsequent } ->
    SentDuplexCond (dc { dcConsequent = dcConsequent { clfRhetorical = rel } })
  SentCoord cs@CoordSentence { csLeft } ->
    SentCoord (cs { csLeft = attachRhetorical rel csLeft })

attachEffectsToSentence :: CoeffectBag -> SentenceLF -> SentenceLF
attachEffectsToSentence extraBag = \case
  SentSimplex c ->
    SentSimplex (c { clfEffects = extraBag <> clfEffects c })
  SentDuplexCond dc@DuplexCond { dcConsequent } ->
    SentDuplexCond (dc { dcConsequent = dcConsequent { clfEffects = extraBag <> clfEffects dcConsequent } })
  SentCoord cs@CoordSentence { csLeft } ->
    SentCoord (cs { csLeft = attachEffectsToSentence extraBag csLeft })

-- | Syntactic locus of modifier application, distinguishing nominal modification
-- (whose veridical presuppositions are discharged through 'justifyVeridicalTCLWith')
-- from predicative copular complements and verbal/clausal modification.
data ObligationLocus
  = LocusNominalAdj !Text !Text
  | LocusPredicativeAdj
  | LocusVerbalOrClausal !Text
  deriving stock (Eq, Show)

mkModObligation
  :: ObligationLocus
  -> CollocMode
  -> Text
  -> Text
  -> Span
  -> Span
  -> CoeffectBag
mkModObligation locus mode modLemma modSurf modSp fullSp =
  let (headSurf, oblTarget) = case locus of
        LocusNominalAdj headLem nSurf -> (nSurf, TargetNominal headLem)
        LocusPredicativeAdj           -> ("<subject>", TargetClauseEvent)
        LocusVerbalOrClausal t        -> (t, TargetClauseEvent)
  in case mode of
       EvaluativeSpeaker ->
         let evalReq = lookupEvaluativeRequirement modLemma oblTarget
         in emitObligation (NeedEvaluativeWitness evalReq modSurf modSp headSurf fullSp)
       SubsectiveGradable ->
         let scaleReq = lookupGradableScale modLemma oblTarget
         in emitObligation (NeedMeasureWitness scaleReq modSurf modSp headSurf fullSp)
       VeridicalModifier vk -> case locus of
         LocusNominalAdj {} ->
           emptyBag
         LocusPredicativeAdj -> case vk of
           VeridicalTrouser ->
             emitObligation (NeedVeridicalFoil modSurf modSp VeridicalPredicative fullSp)
           VeridicalVerum ->
             emitObligation (NeedVeridicalVerum modSurf modSp headSurf fullSp)
         LocusVerbalOrClausal targetTxt -> case vk of
           VeridicalTrouser ->
             emitObligation (NeedVeridicalVerum modSurf modSp targetTxt fullSp)
           VeridicalVerum ->
             emitObligation (NeedVeridicalVerum modSurf modSp targetTxt fullSp)
       Intersective    -> emptyBag
       EvidentialQuant -> emptyBag
       PrivativeFoil   -> emptyBag

-- | Schwarzschild (2006) + Andrew Kennedy (1994, 1996) sort-dimension check:
-- reject non-computational physical dimensions (e.g. Length "12km", Mass "5kg")
-- directly modifying computational sorts (Component, Data, Container, Process).
checkMeasureSortCompatibility
  :: Deriv
  -> Text
  -> Text
  -> OntoSort
  -> Maybe Witness
  -> Span
  -> CoeffectBag
checkMeasureSortCompatibility modDrv modSurf headSurf headSort mWit fullSp =
  case mWit of
    Nothing -> emptyBag
    Just wit -> case wit of
      WQuantitative MeasureSpec { msDim } _loc _surf _sp
        | measureCompatibleWithSort msDim headSort -> emptyBag
        | otherwise ->
            emitDiag Diagnostic
              { diagCode = E301_SelectionalClash
              , diagSeverity = SevError
              , diagSpan = fullSp
              , diagHeadline =
                  "Dimensional sort clash: measure \"" <> modSurf <> "\" ("
                  <> renderDimVec msDim <> ") is incompatible with \"" <> headSurf
                  <> "\" : " <> ontoSortName headSort
              , diagExplanation =
                  "By Schwarzschild's (2006) nominal dimension constraints and Andrew Kennedy's "
                  <> "(1994, 1996) dimensional typing, physical dimension " <> renderDimVec msDim
                  <> " cannot measure computational sort " <> ontoSortName headSort <> "."
              , diagAlgorithm = "Schwarzschild Nominal Dimensions & Kennedy Dimension Types (T-Subsort)"
              , diagPatches =
                  [ EditPatch
                      { patchSummary = "Remove dimension-incompatible measure \"" <> modSurf <> "\""
                      , patchTargetSpan = drvSpan modDrv
                      , patchReplacement = ""
                      , patchApplicability = PatchSafe
                      }
                  ]
              }
      WAsymptotic {}     -> emptyBag
      WMechanistic {}    -> emptyBag
      WConcreteSymbol {} -> emptyBag
      WPrivativeFoil {}  -> emptyBag

-- | Check selectional sort subsumption / Pustejovsky coercion for modifier attachment.
checkModSort
  :: Deriv
  -> Text
  -> Text
  -> OntoSort
  -> OntoSort
  -> Span
  -> CoeffectBag
checkModSort modDrv modSurf headSurf headSort reqSort fullSp =
  case checkSelection headSort reqSort of
    Subsumed    -> emptyBag
    Coerced {}  -> emptyBag
    SortClash actual expected ->
      emitDiag Diagnostic
        { diagCode = E301_SelectionalClash
        , diagSeverity = SevError
        , diagSpan = fullSp
        , diagHeadline =
            "Selectional sort clash: modifier \"" <> modSurf <> "\" requires "
            <> ontoSortName expected <> ", got \"" <> headSurf <> "\" : "
            <> ontoSortName actual
        , diagExplanation =
            "In sort-refined CCG application (N/N + N), the head sort \\kappa_arg = "
            <> ontoSortName actual <> " fails lattice subsumption \\kappa_arg \\sqsubseteq "
            <> ontoSortName expected <> " and admits no licensed qualia coercion."
        , diagAlgorithm = "Pustejovsky Sort Lattice & Coercion (T-Subsort)"
        , diagPatches =
            [ EditPatch
                { patchSummary = "Remove sort-incompatible modifier \"" <> modSurf <> "\""
                , patchTargetSpan = drvSpan modDrv
                , patchReplacement = ""
                , patchApplicability = PatchSafe
                }
            ]
        }

checkVerbArgSort
  :: Text
  -> EntityRef
  -> OntoSort
  -> OntoSort
  -> Span
  -> CoeffectBag
checkVerbArgSort verbSurf EntityRef { entStatus, entSpan, entSurface } argSort reqSort _sp =
  case entStatus of
    Deictic {}         -> emptyBag
    Grounded {}        -> checkSort
    BoundAlias {}      -> checkSort
    StdPrimitive {}    -> checkSort
    UnboundMetaphor {} -> checkSort
    AutonymousCode {}  -> checkSort
    OpenTerm {}        -> checkSort
  where
    checkSort = case checkSelection argSort reqSort of
      Subsumed    -> emptyBag
      Coerced {}  -> emptyBag
      SortClash actual expected ->
        emitDiag Diagnostic
          { diagCode = E301_SelectionalClash
          , diagSeverity = SevWarning
          , diagSpan = entSpan
          , diagHeadline =
              "Verb \"" <> verbSurf <> "\" theta-role expects sort "
              <> ontoSortName expected <> ", but \"" <> entSurface <> "\" has sort "
              <> ontoSortName actual
          , diagExplanation =
              "Predicate subcategorization frame requires \\kappa \\sqsubseteq "
              <> ontoSortName expected <> " without a valid metonymic/telic coercion."
          , diagAlgorithm = "Pustejovsky Sort Lattice & Coercion (T-Subsort)"
          , diagPatches = []
          }
