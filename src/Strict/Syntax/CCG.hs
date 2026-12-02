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
  CatN s        -> "N[" <> T.pack (show s) <> "]"
  CatNP s       -> "NP[" <> T.pack (show s) <> "]"
  CatS          -> "S"
  CatPP p s     -> "PP[" <> p <> ":" <> T.pack (show s) <> "]"
  CatComma      -> "Punct[,]"
  CatAliasMarker -> "BindAlias"
  Slash dir meta res arg ->
    let op = case dir of
          Fwd -> "/" <> modeSub (smMode meta)
          Bwd -> "\\" <> modeSub (smMode meta)
    in "(" <> renderCat res <> op <> renderCat arg <> ")"
  where
    modeSub = \case
      Intersective       -> ""
      SubsectiveGradable -> "grad"
      EvaluativeSpeaker  -> "eval"
      EvidentialQuant    -> "quant"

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

-- | Denotational payload for nominal bars (N).
data NomSem = NomSem
  { nsHeadLemma :: !Text
  , nsSurface   :: !Text
  , nsStatus    :: !RefStatus
  , nsSort      :: !OntoSort
  , nsMods      :: ![Text]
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
  , msPolarity   :: !(Maybe Polarity)   -- ^ Just Neg for "not", "never", "nonexistent"
  , msPrecondAdj :: !Bool               -- ^ True for "nonexistent", "invalid", "missing", "malformed", "empty"
  , msWitness    :: !(Maybe Witness)
  , msOblique    :: !(Maybe (Text, EntityRef))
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
    punctRules = case (drvCat left, drvCat right) of
      (_, CatComma)
        | drvCat left /= CatComma ->
            [ left
                { drvRule = RPunct
                , drvSpan = mergedSpan
                }
            ]
      _ -> []

    -- 2. Explicit Terminological Binding Frame:
    --    `HttpRouter`, hereafter `the gateway`  ==>  NP[BoundAlias "gateway" "HttpRouter"]
    aliasRules = case (drvSem left, drvCat right, drvSem right) of
      (SemNP ent _ _, CatAliasMarker, _)
        | Grounded _ <- entStatus ent ->
            [ Deriv
                { drvCat = Slash Fwd (plainSlash TopSort) (CatNP (entSort ent)) (CatNP TopSort)
                , drvSem = SemBindPart ent
                , drvRule = RBind
                , drvSpan = mergedSpan
                , drvSurface = mergedSurf
                , drvEffects = baseBag
                }
            ]
      (SemBindPart groundEnt, CatNP _, SemNP metaEnt _ atts)
        | Grounded symId <- entStatus groundEnt ->
            let aliasName = entHeadLemma metaEnt
                boundEnt  = groundEnt
                  { entStatus  = BoundAlias aliasName symId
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
      -- Potts (2005) / Rooth (1992) Metalinguistic Focus Appositive:
      --   `HttpRouter`, the *gateway*, ...  or  `HttpRouter` (**gateway**)
      --   binds `gateway -> HttpRouter` when the appositive metaphor carries [F]-marking!
      (SemNP groundEnt _ _, CatNP _, SemNP metaEnt _ atts)
        | drvRule left == RPunct
        , Grounded symId <- entStatus groundEnt
        , UnboundMetaphor aliasName <- entStatus metaEnt
        , "[F]" `elem` entMods metaEnt ->
            let boundEnt = groundEnt
                  { entStatus  = BoundAlias aliasName symId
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
      _ -> []

    -- 3. Right-branching N^0 Nominal Compounding & Jackendoff (1984) N-E Metalinguistic Apposition:
    --    * Standard English compound (`HTTP router`, `` `dsh` runtime ``): right-headed (`n2`).
    --    * Close Apposition (`runtime \`@deepseek-ai/dsh\``, `plugin \`rdsh-settings\``):
    --      when `n1` is an unquoted common noun and `n2` is an autonymous inline `code`
    --      mention, `n1` is the sortal & morphological head (`runtime : Component`)!
    compoundRules = case (drvCat left, drvSem left, drvCat right, drvSem right) of
      (CatN _, SemNom n1, CatN _, SemNom n2)
        | drvRule left == RLex ->
            let isCloseAppos = not (nsIsCode n1) && nsIsCode n2
                concatIdent  = T.filter (/= ' ') (nsSurface n1 <> nsSurface n2)
                -- Soundness guard: if N1 + N2 ("billing router") does NOT match an exact
                -- compound identifier in \Gamma_{ext}, do NOT let N2 silently inherit a
                -- head-noun-derived Grounded symbol ("HttpRouter")!
                unmatchedHeadStatus = case nsStatus n2 of
                  Grounded (SymbolId sid)
                    | T.toCaseFold (nsSurface n2) /= T.toCaseFold sid ->
                        OpenTerm (nsHeadLemma n2)
                  other -> other
                (headLemma, resolvedStatus, resolvedSort, bareFlag, codeFlag)
                  | isCloseAppos =
                      let apposStatus = case nsStatus n2 of
                            Grounded sid -> Grounded sid
                            _            -> nsStatus n1
                          apposSort = case nsStatus n2 of
                            Grounded _ -> nsSort n2
                            _          -> nsSort n1
                      in (nsHeadLemma n1, apposStatus, apposSort, True, False)
                  | otherwise =
                      case lookupExactSymbol concatIdent symTbl of
                        Just entry -> (nsHeadLemma n2, Grounded (symId entry), symSort entry, nsBareNP n2, nsIsCode n2)
                        Nothing    -> (nsHeadLemma n2, unmatchedHeadStatus, nsSort n2, nsBareNP n2, nsIsCode n2)
                att = ModAttachment
                        (if isCloseAppos then nsHeadLemma n2 else nsHeadLemma n1)
                        headLemma
                        (if isCloseAppos then "N-appos" else "N-comp")
                combinedNom = NomSem
                  { nsHeadLemma = headLemma
                  , nsSurface   = mergedSurf
                  , nsStatus    = resolvedStatus
                  , nsSort      = resolvedSort
                  , nsMods      = (if isCloseAppos then nsHeadLemma n2 else nsHeadLemma n1)
                                    : (nsMods n1 <> nsMods n2)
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
      _ -> []

    -- 4. Core Categorial Rules: FA (>), BA (<), FC (>B), BC (<B)
    appAndCompRules =
      forwardApp <> backwardApp <> forwardComp <> backwardComp

    -- Forward Application (>): X/Y  Y  =>  X
    -- Eisner NF constraint: left child must NOT be produced by Forward Composition (RFC).
    forwardApp
      | enforceEisnerNF && drvRule left == RFC = []
      | Slash Fwd meta resCat argCat <- drvCat left
      , catUnifies argCat (drvCat right) =
          applyFunctor lexPol RFA Fwd meta resCat left right mergedSpan mergedSurf baseBag
      | otherwise = []

    -- Backward Application (<): Y  X\Y  =>  X
    -- Eisner NF constraint: right child must NOT be produced by Backward Composition (RBC).
    backwardApp
      | enforceEisnerNF && drvRule right == RBC = []
      | Slash Bwd meta resCat argCat <- drvCat right
      , catUnifies argCat (drvCat left) =
          applyFunctor lexPol RBA Bwd meta resCat right left mergedSpan mergedSurf baseBag
      | otherwise = []

    -- Forward Harmonic Composition (>B): (X/Y)  (Y/Z)  =>  X/Z
    -- Eisner NF constraint: left child must NOT be RFC.
    forwardComp
      | enforceEisnerNF && drvRule left == RFC = []
      | Slash Fwd m1 xCat y1Cat <- drvCat left
      , Slash Fwd m2 y2Cat zCat <- drvCat right
      , catUnifies y1Cat y2Cat =
          composeFunctors RFC Fwd m1 m2 xCat zCat left right mergedSpan mergedSurf baseBag
      | otherwise = []

    -- Backward Harmonic Composition (<B): (Y\Z)  (X\Y)  =>  X\Z
    -- Eisner NF constraint: right child must NOT be RBC.
    backwardComp
      | enforceEisnerNF && drvRule right == RBC = []
      | Slash Bwd m2 y2Cat zCat <- drvCat left
      , Slash Bwd m1 xCat y1Cat <- drvCat right
      , catUnifies y1Cat y2Cat =
          composeFunctors RBC Bwd m1 m2 xCat zCat right left mergedSpan mergedSurf baseBag
      | otherwise = []

-- | Chierchia (1998) / Carlson (1977) bare-argument nominal type-shift:
-- Lifts modified plural or mass nominal bars (N_{pl/mass} -> NP) after attributive
-- adjectives, nominal compounds, or adnominal PPs have attached.
-- Restricted to non-lexical derivations (drvRule /= RLex) because unmodified bare
-- nominals already project a lexical NP supertag, preventing spurious unary cycles.
chierchiaBareShift :: Deriv -> [Deriv]
chierchiaBareShift d@Deriv {..}
  | drvRule /= RLex
  , CatN s <- drvCat
  , SemNom NomSem {..} <- drvSem
  , nsBareNP =
      let ent = EntityRef
            { entHeadLemma = nsHeadLemma
            , entSurface   = drvSurface
            , entStatus    = nsStatus
            , entSort      = s
            , entRole      = RoleSubj
            , entMods      = nsMods
            , entSpan      = drvSpan
            }
      in [ d
             { drvCat = CatNP s
             , drvSem = SemNP ent nsPrecond nsAttaches
             }
         ]
  | otherwise = []

-- | Imperative Mood Root Closure (T-Imp):
-- Projects a root-level uninflected verb phrase (S\NP) to an imperative clause S
-- with covert addressee subject \mathsf{pro}_{caller} : Agent (e.g. "Run `./install.sh`.").
imperativeRootShift :: Deriv -> [Deriv]
imperativeRootShift Deriv {..}
  | drvCat == vpCat
  , SemVP VPSem {..} <- drvSem
  , not vpIsCopula
  , isBaseImperativeForm vpPredLemma vpPredSurface =
      let covertYou = EntityRef
            { entHeadLemma = "caller"
            , entSurface   = "(you)"
            , entStatus    = Deictic (DiscourseParticipant "you")
            , entSort      = Agent
            , entRole      = RoleSubj
            , entMods      = []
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
  | otherwise = []
  where
    isBaseImperativeForm lemma surf =
      let low = T.toCaseFold surf
      in low == T.toCaseFold lemma && not ("ing" `T.isSuffixOf` low)

-- | Structural category unification (sort subsumption is checked separately in
-- semantic application so sort clashes produce explicit E301 diagnostics rather
-- than silent parse failure!).
catUnifies :: Cat -> Cat -> Bool
catUnifies c1 c2 = case (c1, c2) of
  (CatN _, CatN _)     -> True
  (CatNP _, CatNP _)   -> True
  (CatS, CatS)         -> True
  (CatPP p1 _, CatPP p2 _) -> p1 == p2
  (Slash d1 _ r1 a1, Slash d2 _ r2 a2) ->
    d1 == d2 && catUnifies r1 r2 && catUnifies a1 a2
  _ -> False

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
  case (drvSem fnDrv, drvSem argDrv) of
    -- (a) Determiner + Nominal: (NP/N) + N -> NP
    (SemDet detSurf mPol mDeictic, SemNom NomSem {..}) ->
      let entStatus' = case mDeictic of
            Just (DetDemonstrative d) -> Deictic (DetDemonstrative d)
            _                         -> nsStatus
          ent = EntityRef
            { entHeadLemma = nsHeadLemma
            , entSurface   = surf
            , entStatus    = entStatus'
            , entSort      = nsSort
            , entRole      = RoleSubj
            , entMods      = detSurf : nsMods
            , entSpan      = sp
            }
          -- Note: negative determiner ("no") can propagate to clause polarity when attached
          isPrecond = nsPrecond || mPol == Just PolNeg && nsHeadLemma `elem` ["name", "input", "key", "value", "argument"]
      in [ Deriv
             { drvCat = CatNP nsSort
             , drvSem = SemNP ent isPrecond nsAttaches
             , drvRule = ruleTag
             , drvSpan = sp
             , drvSurface = surf
             , drvEffects = bag0
             }
         ]

    -- (b) Nominal Modifier: (N/N) + N -> N   or   N + (N\N) -> N
    (SemMod ModSem {..}, SemNom nom@NomSem {..}) ->
      let headQ  = resolveNominalQualia nsHeadLemma nsStatus nsSort
          extraIdioms = lpAllowIdioms lexPol
          tclBag = justifyModifierTCLWith extraIdioms msLemma msSurface (drvSpan fnDrv) msReqAnim nsHeadLemma nsSurface headQ sp
          selBag =
            if isCoComposedIdiomWith extraIdioms msLemma nsHeadLemma
              then emptyBag
              else checkModSort fnDrv argDrv msSurface nsSurface nsSort msReqSort sp
          oblBag = mkModObligation msMode msSurface (drvSpan fnDrv) nsSurface sp msWitness
          att    = ModAttachment msLemma nsHeadLemma "N"
          nom'   = nom
            { nsSurface  = surf
            , nsMods     = msLemma : nsMods
            , nsAttaches = att : nsAttaches
            , nsPrecond  = nsPrecond || msPrecondAdj
            }
      in [ Deriv
             { drvCat = CatN nsSort
             , drvSem = SemNom nom'
             , drvRule = ruleTag
             , drvSpan = sp
             , drvSurface = surf
             , drvEffects = bag0 <> tclBag <> selBag <> oblBag
             }
         ]

    -- (c) Preposition + NP -> Adnominal (N\N) or Adverbial (VP\VP) Modifier
    (SemPrep prepLemma pMode targetReqSort isMech, SemNP ent0 _ npAtts) ->
      let ent = ent0 { entRole = RoleOblique }
          mWit =
            if isMech && isGroundedOrPrim (entStatus ent)
              then Just (WMechanistic surf sp)
              else case entStatus ent of
                Grounded sid | entSort ent == Fault -> Just (WConcreteSymbol sid sp)
                _ -> if pMode == EvidentialQuant
                       then Just (WQuantitative surf sp)
                       else Nothing
          modSem = ModSem
            { msLemma      = prepLemma <> ":" <> entityCanonicalKey ent
            , msSurface    = surf
            , msMode       = pMode
            , msReqSort    = targetReqSort
            , msReqAnim    = AnimInanimatePassive
            , msPolarity   = if prepLemma == "without" then Just PolPos else Nothing
            , msPrecondAdj = False
            , msWitness    = mWit
            , msOblique    = Just (prepLemma, ent)
            }
          -- Preserve internal NP attachments in effects/trace via lemma
          _ = npAtts
      in [ Deriv
             { drvCat = resCat
             , drvSem = SemMod modSem
             , drvRule = ruleTag
             , drvSpan = sp
             , drvSurface = surf
             , drvEffects = bag0 <> maybe emptyBag emitWitness mWit
             }
         ]

    -- (c2) Gerund Nominalization + Object NP: (NP[Process]/NP) + NP -> NP[Process]
    (SemGerund gStem, SemNP obj _ atts) ->
      let gEnt = EntityRef
            { entHeadLemma = gStem <> ":" <> entHeadLemma obj
            , entSurface   = surf
            , entStatus    = StdPrimitive gStem
            , entSort      = Process
            , entRole      = RoleObj
            , entMods      = []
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

    -- (d) Transitive Verb + Object NP: ((S\NP)/NP) + NP -> (S\NP)
    (SemTrans vp@VPSem {..}, SemNP obj0 isObjPrecond objAtts) ->
      let obj = obj0 { entRole = RoleObj }
          termBag = checkArgGrounding vpPredLemma obj
          selBag  = checkVerbArgSort vpPredSurface obj (entSort obj) vpObjReqSort sp
          -- Check if object upgrades fault specificity (e.g. `ErrNotFound` or HTTP status)
          upgradedSpecific =
            vpIsSpecific
            || (case entStatus obj of
                  Grounded _ -> entSort obj == Fault
                  _          -> False)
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
             , drvEffects = bag0 <> termBag <> selBag
             }
         ]

    -- (e) Copula + Predicative Adjective: ((S\NP)/(N/N)) + (N/N) -> (S\NP)
    (SemCopulaAdj copPol, SemMod ModSem {..}) ->
      let finalPol = case msPolarity of
            Just PolNeg -> flipPolarity copPol
            _           -> copPol
          oblBag = mkModObligation msMode msSurface (drvSpan argDrv) "<subject>" sp msWitness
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
            , vpAttaches      = []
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

    -- (f) VP Modifier / Auxiliary: (VP/VP) + VP -> VP  or  VP + (VP\VP) -> VP
    --     Percolates TCL subject-oriented adverb animacy presupposition \pi_{subj}!
    (SemMod ModSem {..}, SemVP vp@VPSem {..}) ->
      let pol' = case msPolarity of
            Just PolNeg -> flipPolarity vpPolarity
            _           -> vpPolarity
          oblBag = mkModObligation msMode msSurface (drvSpan fnDrv) vpPredSurface sp msWitness
          obls'  = maybe vpObliques (: vpObliques) msOblique
          att    = ModAttachment msLemma vpPredLemma "VP"
          spec'  = vpIsSpecific || case msWitness of
            Just (WQuantitative _ _)   -> True
            Just (WConcreteSymbol _ _) -> True
            Just (WMechanistic _ _)    -> True
            _                          -> False
          (anim', advOrig') =
            if msReqAnim > vpSubjReqAnim
              then (msReqAnim, Just (msSurface, drvSpan fnDrv))
              else (vpSubjReqAnim, vpAdvAnimOrigin)
          vp'    = vp
            { vpPolarity      = pol'
            , vpSubjReqAnim   = anim'
            , vpAdvAnimOrigin = advOrig'
            , vpObliques      = obls'
            , vpAttaches      = att : vpAttaches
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

    -- (g) Subject NP + VP: NP + (S\NP) -> S  (Clausal Projection, TCL Justification & Coeffect Discharge!)
    (SemVP VPSem {..}, SemNP subj0 isSubjPrecond subjAtts) ->
      let isExpletiveThere = T.toCaseFold (entHeadLemma subj0) == "there"
          isBareOrPronoun  = case entStatus subj0 of
            Deictic (BareDemonstrative _) -> True
            Deictic (PersonalAnaphor _)   -> True
            _                             -> False
          subj    = subj0 { entRole = RoleSubj }
          subjQ   = resolveNominalQualia (entHeadLemma subj) (entStatus subj) (entSort subj)
          tclBag  =
            if isExpletiveThere || isBareOrPronoun
              then emptyBag
              else justifySubjectTCL
                     vpPredLemma
                     vpPredSurface
                     vpPredSpan
                     vpSubjReqAnim
                     vpAdvAnimOrigin
                     (entHeadLemma subj)
                     (entSurface subj)
                     subjQ
                     (entSpan subj)
                     (entHeadLemma <$> vpTheme)
          termBag = if isExpletiveThere then emptyBag else checkArgGrounding vpPredLemma subj
          -- Suppress duplicate E301 sort warning when TCL animacy clash already explains it!
          selBag  = if isExpletiveThere || not (null (bagDiagnostics tclBag))
                      then emptyBag
                      else checkVerbArgSort vpPredSurface subj (entSort subj) vpSubjReqSort sp
          fullBag = bag0 <> tclBag <> termBag <> selBag
          hasPrecond = isSubjPrecond || Set.member "precond_violation" vpDomains
          infoCls
            | Just (BoundAlias m sid) <- fmap entStatus vpTheme
            , vpIsCopula = InfoAliasDefinition m sid
            | hasPrecond && not vpIsFaultVerb = InfoPrecondViolation surf
            | vpIsFaultVerb && vpIsSpecific   = InfoSpecificFault surf
            | vpIsFaultVerb                   = InfoGenericFault surf
            | isExpletiveThere
            , Just th <- vpTheme
            , entSort th == Fault             =
                if vpIsSpecific then InfoSpecificFault surf else InfoGenericFault surf
            | isExpletiveThere                = InfoExistentialIntro surf
            | otherwise                       = InfoAssertion vpPredLemma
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

    -- (h) Discourse Adverbial + S: (S/S) + S -> S
    (SemDiscourseMod rel, SemSent sent) ->
      [ Deriv
          { drvCat = CatS
          , drvSem = SemSent (attachRhetorical rel sent)
          , drvRule = ruleTag
          , drvSpan = sp
          , drvSurface = surf
          , drvEffects = bag0
          }
      ]

    -- (i) Conditional Subordinator + Premise S: ((S/S)/S) + S -> (S/S)
    (SemCondSub isUnless, SemSent (SentSimplex prem0)) ->
      let prem = if isUnless
                   then prem0 { clfPolarity = flipPolarity (clfPolarity prem0), clfRhetorical = RException }
                   else prem0 { clfRhetorical = RCondition }
      in [ Deriv
             { drvCat = resCat
             , drvSem = SemSentMod (if isUnless then RException else RCondition) (SentSimplex prem)
             , drvRule = ruleTag
             , drvSpan = sp
             , drvSurface = surf
             , drvEffects = bag0
             }
         ]

    -- (j) Partially Applied Conditional + Consequent S -> Duplex DRS K_1 => K_2
    (SemSentMod _ (SentSimplex prem), SemSent (SentSimplex consq)) ->
      [ Deriv
          { drvCat = CatS
          , drvSem = SemSent (SentDuplexCond prem consq sp)
          , drvRule = ruleTag
          , drvSpan = sp
          , drvSurface = surf
          , drvEffects = bag0
          }
      ]

    -- (k) Coordinator + Right S -> Partially Applied S\S
    (SemCoordConj rel, SemSent rightSent) ->
      [ Deriv
          { drvCat = Slash Bwd (plainSlash TopSort) CatS CatS
          , drvSem = SemCoordPart rel (attachRhetorical rel rightSent)
          , drvRule = ruleTag
          , drvSpan = sp
          , drvSurface = surf
          , drvEffects = bag0
          }
      ]

    -- (l) Left S + (Conj Right S) -> Coordinated SentenceLF
    (SemCoordPart rel rightSent, SemSent leftSent) ->
      [ Deriv
          { drvCat = CatS
          , drvSem = SemSent (SentCoord rel leftSent rightSent sp)
          , drvRule = ruleTag
          , drvSpan = sp
          , drvSurface = surf
          , drvEffects = bag0
          }
      ]

    _ -> []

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
  case (drvSem outerDrv, drvSem innerDrv) of
    -- (VP/VP) + ((S\NP)/NP) -> (S\NP)/NP   (e.g. "does not accept", "eagerly routes")
    (SemMod ModSem {..}, SemTrans vp@VPSem {..}) ->
      let pol' = case msPolarity of
            Just PolNeg -> flipPolarity vpPolarity
            _           -> vpPolarity
          oblBag = mkModObligation msMode msSurface (drvSpan outerDrv) vpPredSurface sp msWitness
          att    = ModAttachment msLemma vpPredLemma "VP"
          (anim', advOrig') =
            if msReqAnim > vpSubjReqAnim
              then (msReqAnim, Just (msSurface, drvSpan outerDrv))
              else (vpSubjReqAnim, vpAdvAnimOrigin)
          vp'    = vp
            { vpPolarity      = pol'
            , vpSubjReqAnim   = anim'
            , vpAdvAnimOrigin = advOrig'
            , vpAttaches      = att : vpAttaches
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

    -- (VP/VP) + ((S\NP)/(N/N)) -> (S\NP)/(N/N)   (e.g. "is not", "will be")
    (SemMod ModSem {..}, SemCopulaAdj copPol) ->
      let pol' = case msPolarity of
            Just PolNeg -> flipPolarity copPol
            _           -> copPol
      in [ Deriv
             { drvCat = Slash dir mInner xCat zCat
             , drvSem = SemCopulaAdj pol'
             , drvRule = ruleTag
             , drvSpan = sp
             , drvSurface = surf
             , drvEffects = bag0
             }
         ]

    -- (N/N) + (N/N) -> N/N   or   (VP/VP) + (VP/VP) -> VP/VP
    -- Note: under Eisner NF, left-nested composition is blocked when applied,
    -- while raw CKY explores it, letting us measure exact spurious ambiguity!
    (SemMod m1, SemMod m2) ->
      let combinedMode = case (msMode m1, msMode m2) of
            (EvaluativeSpeaker, _)  -> EvaluativeSpeaker
            (_, EvaluativeSpeaker)  -> EvaluativeSpeaker
            (SubsectiveGradable, _) -> SubsectiveGradable
            (_, SubsectiveGradable) -> SubsectiveGradable
            _                       -> Intersective
          obl1 = mkModObligation (msMode m1) (msSurface m1) (drvSpan outerDrv) (msSurface m2) sp (msWitness m1)
          mComp = m2
            { msLemma      = msLemma m1 <> "+" <> msLemma m2
            , msSurface    = surf
            , msMode       = combinedMode
            , msReqAnim    = max (msReqAnim m1) (msReqAnim m2)
            , msPolarity   = case (msPolarity m1, msPolarity m2) of
                (Just PolNeg, Just PolNeg) -> Just PolPos
                (Just PolNeg, _)           -> Just PolNeg
                (_, Just PolNeg)           -> Just PolNeg
                _                          -> Nothing
            , msPrecondAdj = msPrecondAdj m1 || msPrecondAdj m2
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

    -- (NP/N) + (N/N) -> NP/N  (Determiner + Adjective composition in raw CKY!)
    (SemDet detSurf mPol mDeic, SemMod m2) ->
      let obl2 = mkModObligation (msMode m2) (msSurface m2) (drvSpan innerDrv) "<nominal>" sp (msWitness m2)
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

    _ -> []

attachRhetorical :: RhetoricalRel -> SentenceLF -> SentenceLF
attachRhetorical rel = \case
  SentSimplex c -> SentSimplex (c { clfRhetorical = rel })
  SentDuplexCond p q s -> SentDuplexCond p (q { clfRhetorical = rel }) s
  SentCoord r a b s -> SentCoord r (attachRhetorical rel a) b s

mkModObligation
  :: CollocMode
  -> Text
  -> Span
  -> Text
  -> Span
  -> Maybe Witness
  -> CoeffectBag
mkModObligation mode modSurf modSp headSurf fullSp mWit =
  let witBag = maybe emptyBag emitWitness mWit
  in witBag <> case mode of
       EvaluativeSpeaker ->
         emitObligation NeedEvaluativeWitness
           { oblModifier = modSurf
           , oblModSpan  = modSp
           , oblHeadText = headSurf
           , oblFullSpan = fullSp
           }
       SubsectiveGradable ->
         emitObligation NeedMeasureWitness
           { oblModifier = modSurf
           , oblModSpan  = modSp
           , oblHeadText = headSurf
           , oblFullSpan = fullSp
           }
       _ -> emptyBag

-- | Check selectional sort subsumption / Pustejovsky coercion for modifier attachment.
checkModSort
  :: Deriv
  -> Deriv
  -> Text
  -> Text
  -> OntoSort
  -> OntoSort
  -> Span
  -> CoeffectBag
checkModSort modDrv _headDrv modSurf headSurf headSort reqSort fullSp =
  case checkSelection headSort reqSort of
    Subsumed    -> emptyBag
    Coerced _ _ -> emptyBag
    SortClash actual expected ->
      emitDiag Diagnostic
        { diagCode = E301_SelectionalClash
        , diagSeverity = SevError
        , diagSpan = fullSp
        , diagHeadline =
            "Selectional sort clash: modifier \"" <> modSurf <> "\" requires "
            <> T.pack (show expected) <> ", got \"" <> headSurf <> "\" : "
            <> T.pack (show actual)
        , diagExplanation =
            "In sort-refined CCG application (N/N + N), the head sort \\kappa_arg = "
            <> T.pack (show actual) <> " fails lattice subsumption \\kappa_arg \\sqsubseteq "
            <> T.pack (show expected) <> " and admits no licensed qualia coercion."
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
checkVerbArgSort verbSurf EntityRef {..} argSort reqSort _sp
  | Deictic _ <- entStatus = emptyBag
  | otherwise =
      case checkSelection argSort reqSort of
        Subsumed    -> emptyBag
        Coerced _ _ -> emptyBag
        SortClash actual expected ->
          emitDiag Diagnostic
            { diagCode = E301_SelectionalClash
            , diagSeverity = SevWarning
            , diagSpan = entSpan
            , diagHeadline =
                "Verb \"" <> verbSurf <> "\" theta-role expects sort "
                <> T.pack (show expected) <> ", but \"" <> entSurface <> "\" has sort "
                <> T.pack (show actual)
            , diagExplanation =
                "Predicate subcategorization frame requires \\kappa \\sqsubseteq "
                <> T.pack (show expected) <> " without a valid metonymic/telic coercion."
            , diagAlgorithm = "Pustejovsky Sort Lattice & Coercion (T-Subsort)"
            , diagPatches = []
            }

-- | Local mark for unbound metaphors in argument positions (full context-sensitive
-- resolution against dynamic \Delta_{def} and \Gamma candidate ranking happens in
-- the discourse pass so forward/prior bindings in the section are respected!).
checkArgGrounding :: Text -> EntityRef -> CoeffectBag
checkArgGrounding _verb _ent = emptyBag
