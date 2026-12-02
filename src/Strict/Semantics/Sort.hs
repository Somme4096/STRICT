-- | Ontological sort semilattice, Pustejovsky-style coercive subtyping,
-- referent grounding discipline, modification modes, and the graded
-- witness/obligation coeffect algebra.
module Strict.Semantics.Sort
  ( SymbolId (..)
  , OntoSort (..)
  , isSubsort
  , joinSort
  , meetSort
  , CoercionResult (..)
  , checkSelection
  , DeicticKind (..)
  , RefStatus (..)
  , isGroundedOrPrim
  , CollocMode (..)
  , Witness (..)
  , Obligation (..)
  , CoeffectBag (..)
  , emptyBag
  , emitObligation
  , emitWitness
  , emitDiag
  , dischargeClauseEffects
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

-- | Canonical identifier in the static repository signature \Sigma / \Gamma.
newtype SymbolId = SymbolId { unSymbolId :: Text }
  deriving stock (Eq, Ord, Show)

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

-- | Reflexive-transitive subsort relation \kappa_1 \sqsubseteq \kappa_2.
isSubsort :: OntoSort -> OntoSort -> Bool
isSubsort s1 s2
  | s1 == s2      = True
  | s1 == BotSort = True
  | s2 == TopSort = True
  | otherwise     = case parentSort s1 of
      Nothing -> False
      Just p  -> isSubsort p s2

parentSort :: OntoSort -> Maybe OntoSort
parentSort = \case
  TopSort     -> Nothing
  Artifact    -> Just TopSort
  Eventuality -> Just TopSort
  Abstract    -> Just TopSort
  Agent       -> Just TopSort
  Component   -> Just Artifact
  Data        -> Just Artifact
  Endpoint    -> Just Component
  Channel     -> Just Component
  Container   -> Just Data
  Config      -> Just Data
  Process     -> Just Eventuality
  Fault       -> Just Abstract
  Metric      -> Just Abstract
  Protocol    -> Just Abstract
  BotSort     -> Nothing

ancestors :: OntoSort -> [OntoSort]
ancestors BotSort = [minBound .. maxBound]
ancestors s = s : maybe [] ancestors (parentSort s)

-- | Least upper bound (\sqcup) in (\mathcal{K}, \sqsubseteq).
joinSort :: OntoSort -> OntoSort -> OntoSort
joinSort s1 s2
  | isSubsort s1 s2 = s2
  | isSubsort s2 s1 = s1
  | otherwise =
      let a2 = ancestors s2
      in case [x | x <- ancestors s1, x `elem` a2] of
           (lub : _) -> lub
           []        -> TopSort

-- | Greatest lower bound (\sqcap) in (\mathcal{K}, \sqsubseteq).
meetSort :: OntoSort -> OntoSort -> OntoSort
meetSort s1 s2
  | isSubsort s1 s2 = s1
  | isSubsort s2 s1 = s2
  | otherwise       = BotSort

-- | Result of checking argument sort \kappa_{arg} against functor selectional
-- restriction \kappa_{req}. Supports Pustejovsky-style dot-object / qualia
-- type coercion when extensional subtyping fails.
data CoercionResult
  = Subsumed
  | Coerced !Text !OntoSort
  | SortClash !OntoSort !OntoSort
  deriving stock (Eq, Ord, Show)

-- | Selectional restriction check with licensed metonymic / qualia coercions
-- (note: blanket Component ~> Agent coercion is intentionally omitted per
-- Asher 2011 TCL so inanimate artifacts cannot satisfy animate Agent frames!).
checkSelection :: OntoSort -> OntoSort -> CoercionResult
checkSelection argSort reqSort
  | argSort `isSubsort` reqSort = Subsumed
  | argSort == Endpoint && reqSort == Process =
      Coerced "eventive-qualia coercion (Endpoint ~> Process)" Process
  | argSort == Container && reqSort `isSubsort` Component =
      Coerced "constitutive coercion (Container ~> Component)" Component
  | argSort == Protocol && reqSort == Data =
      Coerced "formal-representation coercion (Protocol ~> Data)" Data
  | argSort == Agent && reqSort == Component =
      Coerced "metonymic-subsystem coercion (Agent ~> Component)" Component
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
  Grounded _        -> True
  BoundAlias _ _    -> True
  StdPrimitive _    -> True
  UnboundMetaphor _ -> False
  AutonymousCode _  -> False
  Deictic _         -> False
  OpenTerm _        -> False

-- | Semantic modification / collocation mode \mu (Kamp & Partee 1995; Kennedy 2007).
data CollocMode
  = Intersective
    -- ^ Extensional predicate conjunction \lambda P \lambda x. P(x) \wedge M(x). Zero obligation.
  | SubsectiveGradable
    -- ^ Context-dependent degree \ge d_s(C) ("fast", "compact", "lightweight").
    -- Emits NeedMeasureWitness requiring a quantitative or asymptotic bound.
  | EvaluativeSpeaker
    -- ^ Intensional speaker-attitude / promotional modifier ("robust", "seamless",
    -- "gracefully", "clean", "effortlessly"). Emits NeedEvaluativeWitness.
  | EvidentialQuant
    -- ^ Measure phrase, asymptotic complexity, or concrete protocol bound.
    -- Supplies a Witness to discharge open obligations in the governing clause.
  deriving stock (Eq, Ord, Show)

-- | Concrete evidential witnesses capable of discharging modifier coeffects.
data Witness
  = WQuantitative !Text !Span   -- ^ Numeric/unit bound ("< 5ms", "64 bytes", "3 retries")
  | WAsymptotic !Text !Span     -- ^ Complexity bound ("O(1)", "O(n log n)")
  | WMechanistic !Text !Span    -- ^ Instrumental "by/via + grounded mechanism" adjunct
  | WConcreteSymbol !SymbolId !Span -- ^ Inline code or grounded fault/type witness
  deriving stock (Eq, Ord, Show)

-- | Unpaid proof obligations emitted by non-intersective modifiers during
-- bottom-up categorial composition.
data Obligation
  = NeedEvaluativeWitness
      { oblModifier :: !Text
      , oblModSpan  :: !Span
      , oblHeadText :: !Text
      , oblFullSpan :: !Span
      }
  | NeedMeasureWitness
      { oblModifier :: !Text
      , oblModSpan  :: !Span
      , oblHeadText :: !Text
      , oblFullSpan :: !Span
      }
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

-- | Clausal boundary discharge rule (T-EvalDischarge / T-DegreeWitness):
-- Quantitative or asymptotic witnesses discharge both SubsectiveGradable and
-- EvaluativeSpeaker obligations; mechanistic adjuncts ("by retrying...",
-- "via `RingBuffer`") discharge EvaluativeSpeaker obligations.
dischargeClauseEffects :: CoeffectBag -> [Diagnostic]
dischargeClauseEffects CoeffectBag {..} =
  bagDiagnostics <> concatMap checkObl bagObligations
  where
    hasQuantWitness = any isQuant bagWitnesses
    hasAnyEvalWitness = hasQuantWitness || any isMech bagWitnesses

    isQuant = \case
      WQuantitative _ _ -> True
      WAsymptotic _ _   -> True
      _                 -> False

    isMech = \case
      WMechanistic _ _    -> True
      WConcreteSymbol _ _ -> True
      _                   -> False

    checkObl = \case
      NeedEvaluativeWitness {..}
        | hasAnyEvalWitness -> []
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
      NeedMeasureWitness {..}
        | hasQuantWitness -> []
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
