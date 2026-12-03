{-# LANGUAGE DataKinds, GADTs, KindSignatures, NamedFieldPuns #-}

-- | Ontological sort semilattice, Pustejovsky-style coercive subtyping,
-- referent grounding discipline, modification modes, and the graded
-- witness/obligation coeffect algebra.
module Strict.Semantics.Sort
  ( SymbolId (..)
  , SymbolIdError (..)
  , renderSymbolIdError
  , mkSymbolId
  , OntoSort (..)
  , SortParseError (..)
  , renderSortParseError
  , ontoSortName
  , parseOntoSort
  , ParentRelation (..)
  , parentRelation
  , parentSort
  , ancestorsNE
  , ancestors
  , isSubsort
  , joinSort
  , meetSort
  , CoercionRule (..)
  , renderCoercionRule
  , CoercionResult (..)
  , checkSelection
  , DeicticKind (..)
  , RefStatus (..)
  , isGroundedOrPrim
  , VeridicalKind (..)
  , AttributiveVeridicalTarget (..)
  , VeridicalTarget (..)
  , CollocMode (..)
  , Witness (..)
  , Obligation (..)
  , CoeffectBag (..)
  , emptyBag
  , emitObligation
  , emitWitness
  , emitDiag
  , EffectPhase (..)
  , CoeffectState (..)
  , WitnessStrength (..)
  , FoilWitnessState (..)
  , classifyWitnesses
  , classifyPrivativeFoils
  , extractPrivativeFoils
  , dischargeCoeffects
  , dischargeClauseEffects
  , dischargeClauseEffectsWithFoils
  ) where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

-- | Canonical identifier in the static repository signature \Sigma / \Gamma.
newtype SymbolId = SymbolId { unSymbolId :: Text }
  deriving stock (Eq, Ord, Show)

-- | Validation failures when constructing a canonical 'SymbolId'.
data SymbolIdError
  = EmptySymbolId
  | BlankSymbolId
  deriving stock (Eq, Show)

-- | Render a 'SymbolIdError' into human-readable text.
renderSymbolIdError :: SymbolIdError -> Text
renderSymbolIdError = \case
  EmptySymbolId -> "Symbol identifier cannot be empty"
  BlankSymbolId -> "Symbol identifier cannot be blank whitespace"

-- | Construct a validated non-blank 'SymbolId'.
mkSymbolId :: Text -> Either SymbolIdError SymbolId
mkSymbolId raw
  | T.null raw     = Left EmptySymbolId
  | T.null trimmed = Left BlankSymbolId
  | otherwise      = Right (SymbolId trimmed)
  where
    trimmed = T.strip raw

-- | Bounded ontological sort hierarchy (\mathcal{K}, \sqsubseteq) inspired by
-- Pustejovsky's Generative Lexicon formal/telic/agentive qualia structure.
--
-- Hasse diagram (upward = supertype):
--
--               TopSort
--       /       |       \        \
--   Artifact  Eventuality Abstract  Agent
--    /   \       |       /   |   \
-- Component Data Process Fault Metric Protocol
--   /   \     \
-- Endpoint Channel Container Config
data OntoSort
  = TopSort
  | Artifact
  | Component
  | Endpoint
  | Channel
  | Data
  | Container
  | Config
  | Eventuality
  | Process
  | Abstract
  | Fault
  | Metric
  | Protocol
  | Agent
  | BotSort
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Validation failure when parsing an 'OntoSort' from text.
newtype SortParseError = UnknownSortName Text
  deriving stock (Eq, Show)

-- | Render a 'SortParseError' into human-readable text.
renderSortParseError :: SortParseError -> Text
renderSortParseError = \case
  UnknownSortName raw -> "Unknown ontological sort: \"" <> raw <> "\""

-- | Canonical constructor name of an 'OntoSort'.
ontoSortName :: OntoSort -> Text
ontoSortName = \case
  TopSort     -> "TopSort"
  Artifact    -> "Artifact"
  Component   -> "Component"
  Endpoint    -> "Endpoint"
  Channel     -> "Channel"
  Data        -> "Data"
  Container   -> "Container"
  Config      -> "Config"
  Eventuality -> "Eventuality"
  Process     -> "Process"
  Abstract    -> "Abstract"
  Fault       -> "Fault"
  Metric      -> "Metric"
  Protocol    -> "Protocol"
  Agent       -> "Agent"
  BotSort     -> "BotSort"

ontoSortByName :: Map Text OntoSort
ontoSortByName =
  Map.fromList
    [ (T.toCaseFold (ontoSortName s), s)
    | s <- [minBound .. maxBound]
    ]

-- | Case-insensitively parse any of the 16 'OntoSort' constructors.
parseOntoSort :: Text -> Either SortParseError OntoSort
parseOntoSort raw =
  let stripped = T.strip raw
  in case Map.lookup (T.toCaseFold stripped) ontoSortByName of
       Just s  -> Right s
       Nothing -> Left (UnknownSortName stripped)

-- | Direct parent position of an 'OntoSort' in the bounded semilattice.
data ParentRelation
  = AtTop
  | HasParent !OntoSort
  | AtBottom
  deriving stock (Eq, Show)

-- | Explicit parent relation across all 16 ontological sorts.
parentRelation :: OntoSort -> ParentRelation
parentRelation = \case
  TopSort     -> AtTop
  Artifact    -> HasParent TopSort
  Eventuality -> HasParent TopSort
  Abstract    -> HasParent TopSort
  Agent       -> HasParent TopSort
  Component   -> HasParent Artifact
  Data        -> HasParent Artifact
  Endpoint    -> HasParent Component
  Channel     -> HasParent Component
  Container   -> HasParent Data
  Config      -> HasParent Data
  Process     -> HasParent Eventuality
  Fault       -> HasParent Abstract
  Metric      -> HasParent Abstract
  Protocol    -> HasParent Abstract
  BotSort     -> AtBottom

-- | Immediate supertype of an 'OntoSort', if one exists.
parentSort :: OntoSort -> Maybe OntoSort
parentSort s = case parentRelation s of
  AtTop       -> Nothing
  HasParent p -> Just p
  AtBottom    -> Nothing

-- | Reflexive-transitive subsort relation \kappa_1 \sqsubseteq \kappa_2.
isSubsort :: OntoSort -> OntoSort -> Bool
isSubsort s1 s2
  | s1 == s2      = True
  | s1 == BotSort = True
  | s2 == TopSort = True
  | otherwise = case parentRelation s1 of
      AtTop       -> False
      HasParent p -> isSubsort p s2
      AtBottom    -> True

-- | Non-empty upward chain of ancestors ending at 'TopSort'.
ancestorsNE :: OntoSort -> NonEmpty OntoSort
ancestorsNE s = case parentRelation s of
  AtTop       -> TopSort :| []
  HasParent p -> s NE.<| ancestorsNE p
  AtBottom    -> BotSort :| ([Artifact .. Agent] <> [TopSort])

ancestors :: OntoSort -> [OntoSort]
ancestors = NE.toList . ancestorsNE

-- | Least upper bound (\sqcup) in (\mathcal{K}, \sqsubseteq).
joinSort :: OntoSort -> OntoSort -> OntoSort
joinSort s1 s2
  | isSubsort s1 s2 = s2
  | isSubsort s2 s1 = s1
  | otherwise =
      let a2 = NE.toList (ancestorsNE s2)
      in case find (`elem` a2) (ancestorsNE s1) of
           Just lub -> lub
           Nothing  -> TopSort

-- | Greatest lower bound (\sqcap) in (\mathcal{K}, \sqsubseteq).
meetSort :: OntoSort -> OntoSort -> OntoSort
meetSort s1 s2
  | isSubsort s1 s2 = s1
  | isSubsort s2 s1 = s2
  | otherwise       = BotSort

-- | Licensed Pustejovsky-style generative / metonymic sort coercions.
data CoercionRule
  = EventiveQualiaEndpointToProcess
  | ConstitutiveContainerToComponent
  | FormalRepProtocolToData
  | MetonymicAgentToComponent
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Render a 'CoercionRule' into a human-readable explanation.
renderCoercionRule :: CoercionRule -> Text
renderCoercionRule = \case
  EventiveQualiaEndpointToProcess  -> "eventive-qualia coercion (Endpoint ~> Process)"
  ConstitutiveContainerToComponent -> "constitutive coercion (Container ~> Component)"
  FormalRepProtocolToData          -> "formal-representation coercion (Protocol ~> Data)"
  MetonymicAgentToComponent        -> "metonymic-subsystem coercion (Agent ~> Component)"

-- | Result of checking argument sort \kappa_{arg} against functor selectional
-- restriction \kappa_{req}. Supports Pustejovsky-style dot-object / qualia
-- type coercion when extensional subtyping fails.
data CoercionResult
  = Subsumed
  | Coerced !CoercionRule !OntoSort
  | SortClash !OntoSort !OntoSort
  deriving stock (Eq, Ord, Show)

-- | Selectional restriction check with licensed metonymic / qualia coercions
-- (note: blanket Component ~> Agent coercion is intentionally omitted per
-- Asher 2011 TCL so inanimate artifacts cannot satisfy animate Agent frames;
-- constitutive Container ~> Component coercion verifies @Component `isSubsort` reqSort@
-- so Container never falsely satisfies Endpoint, Channel, or BotSort).
checkSelection :: OntoSort -> OntoSort -> CoercionResult
checkSelection argSort reqSort
  | argSort `isSubsort` reqSort = Subsumed
  | argSort == Endpoint && reqSort == Process =
      Coerced EventiveQualiaEndpointToProcess Process
  | argSort == Container && Component `isSubsort` reqSort =
      Coerced ConstitutiveContainerToComponent Component
  | argSort == Protocol && reqSort == Data =
      Coerced FormalRepProtocolToData Data
  | argSort == Agent && reqSort == Component =
      Coerced MetonymicAgentToComponent Component
  | otherwise = SortClash argSort reqSort

-- | Referential / anaphoric indexicality kinds.
data DeicticKind
  = BareDemonstrative !Text  -- ^ Bare "this", "that", "these", "those" (discourse-deictic hazard)
  | DetDemonstrative !Text   -- ^ Complex demonstrative "this <N>" (sortally restricted)
  | PersonalAnaphor !Text    -- ^ "it", "they", "them"
  | DiscourseParticipant !Text -- ^ "I", "we", "you", "caller", "user"
  deriving stock (Eq, Ord, Show)

-- | Denotational grounding status \rho of a nominal or clause argument.
data RefStatus
  = Grounded !SymbolId             -- ^ Verified in exogenous static signature \Gamma_{ext}
  | BoundAlias !Text !SymbolId     -- ^ Explicitly bound in dynamic \Delta_{def} to \Gamma_{ext}
  | StdPrimitive !Text             -- ^ Closed-class domain/CS primitive ("byte", "JSON", "request")
  | UnboundMetaphor !Text          -- ^ Architectural metaphor absent from \Gamma_{ext} \cup \Delta_{def}
  | AutonymousCode !Text           -- ^ Quinean autonymous object-language mention \ulcorner s \urcorner
  | Deictic !DeicticKind           -- ^ Indexical, demonstrative, or pronoun
  | OpenTerm !Text                 -- ^ Ordinary open-class nominal (cannot forge witnesses!)
  deriving stock (Eq, Ord, Show)

-- | Strictly true ONLY for verified \Gamma_{ext} symbols, bound aliases, or
-- closed-class CS primitives (OpenTerm, AutonymousCode, and Unbound* cannot forge witnesses!).
isGroundedOrPrim :: RefStatus -> Bool
isGroundedOrPrim = \case
  Grounded {}        -> True
  BoundAlias {}      -> True
  StdPrimitive {}    -> True
  UnboundMetaphor {} -> False
  AutonymousCode {}  -> False
  Deictic {}         -> False
  OpenTerm {}        -> False

-- | Semantic subclass of veridical and validity-emphasis modifiers.
data VeridicalKind
  = VeridicalTrouser
    -- ^ Austin (1962), Partee (2010), and Del Pinal (2015) trouser-word
    -- authenticity modifier ("real", "actual", "genuine", "authentic",
    -- "legitimate", "bona fide", "real-world"). Licensed only by GL/TCL
    -- co-composition or an explicit privative foil in the sentence.
  | VeridicalVerum
    -- ^ Romero & Han (2004) epistemic certainty intensifier ("really",
    -- "actually", "genuinely", "truly", "literally", "authentically",
    -- "legitimately", "undeniably", "unquestionably"). Redundant over
    -- declarative technical assertions.
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Nominal head metadata captured at an attributive 'VeridicalTrouser' site.
data AttributiveVeridicalTarget = AttributiveVeridicalTarget
  { avtHeadSurface :: !Text
  , avtHeadLemma   :: !Text
  , avtHeadSort    :: !OntoSort
  , avtFormalQual  :: !OntoSort
  }
  deriving stock (Eq, Ord, Show)

-- | Syntactic attachment locus of a 'VeridicalTrouser' modifier, governing
-- diagnostic explanation and rewrite safety.
data VeridicalTarget
  = VeridicalAttributive !AttributiveVeridicalTarget
  | VeridicalPredicative
  deriving stock (Eq, Ord, Show)

-- | Semantic modification / collocation mode \mu (Kamp & Partee 1995, Kennedy 2007).
data CollocMode
  = Intersective
    -- ^ Extensional predicate conjunction \lambda P \lambda x. P(x) \wedge M(x). Zero obligation.
  | SubsectiveGradable
    -- ^ Context-dependent degree \ge d_s(C) ("fast", "compact", "lightweight").
    -- Emits NeedMeasureWitness requiring a quantitative or asymptotic bound.
  | EvaluativeSpeaker
    -- ^ Intensional speaker-attitude / promotional modifier ("robust", "seamless",
    -- "gracefully", "clean", "effortlessly"). Emits NeedEvaluativeWitness.
  | VeridicalModifier !VeridicalKind
    -- ^ Trouser-word ontological validity or epistemic VERUM emphasis ("real",
    -- "actual", "genuine", "really", "actually", "truly", "literally").
  | EvidentialQuant
    -- ^ Measure phrase, asymptotic complexity, or concrete protocol bound.
    -- Supplies a Witness to discharge open obligations in the governing clause.
  | PrivativeFoil
    -- ^ Counterfeit, simulated, or stub domain-expanding modifier ("mock", "fake",
    -- "stub", "dummy", "simulated", "synthetic", "virtual"). Supplies WPrivativeFoil.
  deriving stock (Eq, Ord, Show)

-- | Concrete evidential witnesses capable of discharging modifier coeffects.
data Witness
  = WQuantitative !Text !Span   -- ^ Numeric/unit bound ("< 5ms", "64 bytes", "3 retries")
  | WAsymptotic !Text !Span     -- ^ Complexity bound ("O(1)", "O(n log n)")
  | WMechanistic !Text !Span    -- ^ Instrumental "by/via + grounded mechanism" adjunct
  | WConcreteSymbol !SymbolId !Span -- ^ Inline code or grounded fault/type witness
  | WPrivativeFoil !Text !Span  -- ^ Privative contrast foil ("mock", "stub", "virtual", "fake")
  deriving stock (Eq, Ord, Show)

-- | Unpaid proof obligations emitted by non-intersective modifiers during
-- bottom-up categorial composition.
data Obligation
  = NeedEvaluativeWitness !Text !Span !Text !Span
    -- ^ Modifier surface, modifier span, head text, combined span.
  | NeedMeasureWitness !Text !Span !Text !Span
    -- ^ Modifier surface, modifier span, head text, combined span.
  | NeedVeridicalFoil !Text !Span !VeridicalTarget !Span
    -- ^ Modifier surface, modifier span, veridical target locus, combined span.
  | NeedVeridicalVerum !Text !Span !Text !Span
    -- ^ Modifier surface, modifier span, modified target text, combined span.
  deriving stock (Eq, Ord, Show)

-- | Commutative monoid of coeffects and local diagnostics threaded through
-- categorial derivation steps.
data CoeffectBag = CoeffectBag
  { bagObligations :: ![Obligation]
  , bagWitnesses   :: ![Witness]
  , bagDiagnostics :: ![Diagnostic]
  }
  deriving stock (Eq, Show)

instance Semigroup CoeffectBag where
  CoeffectBag o1 w1 d1 <> CoeffectBag o2 w2 d2 =
    CoeffectBag (o1 <> o2) (w1 <> w2) (d1 <> d2)

instance Monoid CoeffectBag where
  mempty = emptyBag

emptyBag :: CoeffectBag
emptyBag = CoeffectBag [] [] []

emitObligation :: Obligation -> CoeffectBag
emitObligation o = CoeffectBag [o] [] []

emitWitness :: Witness -> CoeffectBag
emitWitness w = CoeffectBag [] [w] []

emitDiag :: Diagnostic -> CoeffectBag
emitDiag d = CoeffectBag [] [] [d]

-- | Type-level lifecycle phase of a clause's coeffect state.
data EffectPhase
  = PhaseOpen
  | PhaseDischarged
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Indexed coeffect container enforcing that open obligations are discharged
-- before diagnostics are extracted.
data CoeffectState (p :: EffectPhase) where
  OpenCoeffects       :: !CoeffectBag -> CoeffectState 'PhaseOpen
  DischargedCoeffects :: ![Diagnostic] -> CoeffectState 'PhaseDischarged

-- | Evidential strength classification of the witnesses present in a clause.
data WitnessStrength
  = NoWitness
  | MechanisticOnly !(NonEmpty Witness)
  | QuantitativeCapable !(NonEmpty Witness)
  deriving stock (Eq, Show)

-- | Explicit presence or absence of privative/counterfeit contrast foils
-- ("mock", "fake", "stub", "simulated", "virtual") in a clause or sentence.
data FoilWitnessState
  = NoPrivativeFoil
  | HasPrivativeFoil !(NonEmpty Witness)
  deriving stock (Eq, Show)

-- | Classify a clause's witness bag into its evidential 'WitnessStrength'.
-- Note that 'WPrivativeFoil' is orthogonal and never discharges evaluative or
-- gradable obligations.
classifyWitnesses :: [Witness] -> WitnessStrength
classifyWitnesses ws =
  let (quants, mechs) = foldr partitionWitness ([], []) ws
  in case NE.nonEmpty quants of
       Just qNE -> QuantitativeCapable qNE
       Nothing  -> case NE.nonEmpty mechs of
         Just mNE -> MechanisticOnly mNE
         Nothing  -> NoWitness
  where
    partitionWitness w (qs, ms) = case w of
      WQuantitative {}   -> (w : qs, ms)
      WAsymptotic {}     -> (w : qs, ms)
      WMechanistic {}    -> (qs, w : ms)
      WConcreteSymbol {} -> (qs, w : ms)
      WPrivativeFoil {}  -> (qs, ms)

-- | Extract only 'WPrivativeFoil' witnesses from a 'CoeffectBag'.
extractPrivativeFoils :: CoeffectBag -> [Witness]
extractPrivativeFoils CoeffectBag { bagWitnesses } =
  filter isPrivativeFoilWitness bagWitnesses

isPrivativeFoilWitness :: Witness -> Bool
isPrivativeFoilWitness = \case
  WPrivativeFoil {}  -> True
  WQuantitative {}   -> False
  WAsymptotic {}     -> False
  WMechanistic {}    -> False
  WConcreteSymbol {} -> False

-- | Classify whether any privative contrast foils are present in a witness list.
classifyPrivativeFoils :: [Witness] -> FoilWitnessState
classifyPrivativeFoils ws =
  case NE.nonEmpty (filter isPrivativeFoilWitness ws) of
    Just foils -> HasPrivativeFoil foils
    Nothing    -> NoPrivativeFoil

-- | Discharge open coeffect obligations into final diagnostics using an
-- indexed phase transition from 'PhaseOpen' to 'PhaseDischarged'.
dischargeCoeffects :: CoeffectState 'PhaseOpen -> CoeffectState 'PhaseDischarged
dischargeCoeffects (OpenCoeffects CoeffectBag { bagObligations, bagWitnesses, bagDiagnostics }) =
  let strength  = classifyWitnesses bagWitnesses
      foilState = classifyPrivativeFoils bagWitnesses
  in DischargedCoeffects (bagDiagnostics <> concatMap (checkObl strength foilState) bagObligations)
  where
    strengthDischargesEval :: WitnessStrength -> Bool
    strengthDischargesEval = \case
      NoWitness              -> False
      MechanisticOnly {}     -> True
      QuantitativeCapable {} -> True

    strengthDischargesMeasure :: WitnessStrength -> Bool
    strengthDischargesMeasure = \case
      NoWitness              -> False
      MechanisticOnly {}     -> False
      QuantitativeCapable {} -> True

    foilDischargesTrouser :: FoilWitnessState -> Bool
    foilDischargesTrouser = \case
      NoPrivativeFoil     -> False
      HasPrivativeFoil {} -> True

    checkObl :: WitnessStrength -> FoilWitnessState -> Obligation -> [Diagnostic]
    checkObl strength foilState = \case
      NeedEvaluativeWitness oblModifier oblModSpan oblHeadText oblFullSpan
        | strengthDischargesEval strength -> []
        | otherwise ->
            [ Diagnostic
                { diagCode = E303_UnwitnessedEvaluative
                , diagSeverity = SevError
                , diagSpan = oblModSpan
                , diagHeadline =
                    "Unwitnessed evaluative modifier \"" <> oblModifier
                    <> "\" on \"" <> oblHeadText <> "\""
                , diagExplanation =
                    "Speaker-oriented evaluative modifier (\"" <> oblModifier
                    <> "\", mode = EvaluativeSpeaker) introduces an ungrounded degree "
                    <> "standard \\theta_vague without a quantitative bound or mechanistic "
                    <> "by/via witness in the minimal governing clause."
                , diagAlgorithm = "Graded Coeffect Discharge (T-EvalDischarge)"
                , diagPatches =
                    [ EditPatch
                        { patchSummary = "Elide evaluative modifier \"" <> oblModifier <> "\""
                        , patchTargetSpan = oblModSpan
                        , patchReplacement = ""
                        , patchApplicability = PatchSafe
                        }
                    , EditPatch
                        { patchSummary = "Supply a concrete mechanism or bound witness"
                        , patchTargetSpan = oblFullSpan
                        , patchReplacement = oblHeadText <> " (within <bound> via `<symbol>`)"
                        , patchApplicability = PatchPlaceholder
                        }
                    ]
                }
            ]
      NeedMeasureWitness oblModifier oblModSpan oblHeadText oblFullSpan
        | strengthDischargesMeasure strength -> []
        | otherwise ->
            [ Diagnostic
                { diagCode = E304_UnmeasuredGradable
                , diagSeverity = SevWarning
                , diagSpan = oblModSpan
                , diagHeadline =
                    "Unmeasured relative gradable modifier \"" <> oblModifier
                    <> "\" on \"" <> oblHeadText <> "\""
                , diagExplanation =
                    "Subsective gradable predicate (\"" <> oblModifier
                    <> "\", Kennedy 2007 relative standard) lacks an explicit comparison "
                    <> "class, numeric threshold, or asymptotic complexity witness (e.g. O(1), < 10ms)."
                , diagAlgorithm = "Graded Coeffect Discharge (T-DegreeWitness)"
                , diagPatches =
                    [ EditPatch
                        { patchSummary =
                            "Replace vague gradable \"" <> oblModifier <> "\" with explicit bound"
                        , patchTargetSpan = oblFullSpan
                        , patchReplacement =
                            T.strip oblHeadText <> " (<metric bound>)"
                        , patchApplicability = PatchPlaceholder
                        }
                    , EditPatch
                        { patchSummary = "Delete unmeasured modifier \"" <> oblModifier <> "\""
                        , patchTargetSpan = oblModSpan
                        , patchReplacement = ""
                        , patchApplicability = PatchSafe
                        }
                    ]
                }
            ]
      NeedVeridicalFoil oblModifier oblModSpan oblTarget oblFullSpan
        | foilDischargesTrouser foilState -> []
        | otherwise -> case oblTarget of
            VeridicalAttributive AttributiveVeridicalTarget { avtHeadSurface, avtHeadLemma, avtHeadSort, avtFormalQual } ->
              let sortDesc =
                    if avtHeadSort == avtFormalQual
                      then "Q_F = " <> ontoSortName avtHeadSort
                      else "sort = " <> ontoSortName avtHeadSort <> ", Q_F = " <> ontoSortName avtFormalQual
              in [ Diagnostic
                     { diagCode = E305_UnlicensedVeridical
                     , diagSeverity = SevError
                     , diagSpan = oblModSpan
                     , diagHeadline =
                         "Unlicensed veridical modifier \"" <> oblModifier
                         <> "\" on \"" <> avtHeadSurface <> "\" adds zero extensional restriction"
                     , diagExplanation =
                         "By Austin's (1962) trouser-word principle, Partee (2010), and Del Pinal's (2015) "
                         <> "Dual Content Semantics in Asher's (2011) TCL, nominal \"" <> avtHeadLemma
                         <> "\" (" <> sortDesc <> ") already denotes bona fide instances via its formal "
                         <> "and constitutive qualia. Without a Pustejovsky (1995) co-composed technical "
                         <> "sense (such as \"real number\" or \"actual parameter\") or an explicit privative "
                         <> "contrast foil (such as \"mock\", \"stub\", or \"virtual\") in the sentence, \""
                         <> oblModifier <> "\" is vacuous validity emphasis."
                     , diagAlgorithm = "Austin Trouser-Word, TCL Presupposition & GL Co-Composition (T-TCL-Veridical)"
                     , diagPatches =
                         [ EditPatch
                             { patchSummary = "Elide vacuous veridical modifier \"" <> oblModifier <> "\""
                             , patchTargetSpan = oblModSpan
                             , patchReplacement = ""
                             , patchApplicability = PatchSafe
                             }
                         ]
                     }
                 ]
            VeridicalPredicative ->
              [ Diagnostic
                  { diagCode = E305_UnlicensedVeridical
                  , diagSeverity = SevError
                  , diagSpan = oblModSpan
                  , diagHeadline =
                      "Unlicensed predicative veridical \"" <> oblModifier
                      <> "\" asserts vacuous ontological validity"
                  , diagExplanation =
                      "By Austin's (1962) trouser-word principle and Asher's (2011) TCL, predicative \""
                      <> oblModifier <> "\" contributes no positive truth-conditional property unless "
                      <> "contrasted against an explicit privative or simulated foil (such as \"mock\", "
                      <> "\"stub\", or \"virtual\") in the sentence."
                  , diagAlgorithm = "Austin Trouser-Word & TCL Presupposition (T-TCL-Veridical)"
                  , diagPatches =
                      [ EditPatch
                          { patchSummary =
                              "Replace vacuous veridical \"" <> oblModifier <> "\" with a concrete predicate"
                          , patchTargetSpan = oblFullSpan
                          , patchReplacement = "is <concrete property>"
                          , patchApplicability = PatchPlaceholder
                          }
                      ]
                  }
              ]
      NeedVeridicalVerum oblModifier oblModSpan oblHeadText oblFullSpan ->
        [ Diagnostic
            { diagCode = E305_UnlicensedVeridical
            , diagSeverity = SevError
            , diagSpan = oblModSpan
            , diagHeadline =
                "Unlicensed epistemic verum modifier \"" <> oblModifier
                <> "\" on \"" <> oblHeadText <> "\""
            , diagExplanation =
                "In Romero & Han's (2004) epistemic semantics, \"" <> oblModifier
                <> "\" lexicalizes the conversational certainty operator VERUM(p). "
                <> "Declarative technical specifications already carry full Stalnakerian "
                <> "assertion commitment, making unmotivated validity emphasis pleonastic."
            , diagAlgorithm = "Romero-Han Epistemic VERUM & TCL Modification (T-TCL-Veridical)"
            , diagPatches =
                [ EditPatch
                    { patchSummary = "Elide pleonastic verum modifier \"" <> oblModifier <> "\""
                    , patchTargetSpan = oblModSpan
                    , patchReplacement = ""
                    , patchApplicability = PatchSafe
                    }
                , EditPatch
                    { patchSummary = "State the concrete invariant directly"
                    , patchTargetSpan = oblFullSpan
                    , patchReplacement = "<direct technical claim>"
                    , patchApplicability = PatchPlaceholder
                    }
                ]
            }
        ]

-- | Clausal boundary discharge rule (T-EvalDischarge, T-DegreeWitness, T-TCL-Veridical):
-- Quantitative or asymptotic witnesses discharge both SubsectiveGradable and
-- EvaluativeSpeaker obligations, mechanistic adjuncts ("by retrying...",
-- "via `RingBuffer`") discharge EvaluativeSpeaker obligations, and privative
-- contrast foils ("mock", "stub", "virtual") discharge VeridicalTrouser obligations.
dischargeClauseEffects :: CoeffectBag -> [Diagnostic]
dischargeClauseEffects bag =
  case dischargeCoeffects (OpenCoeffects bag) of
    DischargedCoeffects diags -> diags

-- | Discharge a clause's coeffect obligations while pooling sentence-level
-- privative contrast foils ('WPrivativeFoil') across coordinated or conditional
-- sister clauses in the same sentence.
dischargeClauseEffectsWithFoils :: [Witness] -> CoeffectBag -> [Diagnostic]
dischargeClauseEffectsWithFoils extraFoils bag =
  let foilOnlyBag = CoeffectBag [] (filter isPrivativeFoilWitness extraFoils) []
  in dischargeClauseEffects (bag <> foilOnlyBag)
