-- | Source coordinates, half-open character spans, structured diagnostics,
-- and AST-guided rewrite patches.
module Strict.Types.Span
  ( Pos (..)
  , Span (..)
  , mergeSpan
  , dummySpan
  , Located (..)
  , Severity (..)
  , Pillar (..)
  , LintCode (..)
  , lintCodeTag
  , lintPillar
  , lintFormalRule
  , EditPatch (..)
  , Diagnostic (..)
  ) where

import Data.Text (Text)

-- | 1-indexed line and column coordinates plus 0-indexed byte/char offset.
data Pos = Pos
  { posLine   :: !Int
  , posCol    :: !Int
  , posOffset :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | Contiguous source span within a document.
data Span = Span
  { spanFile  :: !FilePath
  , spanStart :: !Pos
  , spanEnd   :: !Pos
  }
  deriving stock (Eq, Ord, Show)

dummySpan :: FilePath -> Span
dummySpan fp = Span fp (Pos 1 1 0) (Pos 1 1 0)

mergeSpan :: Span -> Span -> Span
mergeSpan s1 s2 = Span
  { spanFile  = spanFile s1
  , spanStart = min (spanStart s1) (spanStart s2)
  , spanEnd   = max (spanEnd s1) (spanEnd s2)
  }

data Located a = Located
  { locSpan :: !Span
  , locVal  :: !a
  }
  deriving stock (Eq, Ord, Show, Functor)

data Severity
  = SevError
  | SevWarning
  | SevInfo
  deriving stock (Eq, Ord, Show)

-- | The four static-analysis pillars of STRICT.
data Pillar
  = PillarSyntax
  | PillarTerminology
  | PillarCollocation
  | PillarRelational
  | PillarStructure
  deriving stock (Eq, Ord, Show)

-- | Formal static-analysis error codes emitted by STRICT passes.
data LintCode
  = E000_EmptySignature
  | E001_UnboundMetaphor
  | E002_AliasCollision
  | E003_SelectionalClash
  | E004_UnwitnessedEvaluative
  | E005_UnmeasuredGradable
  | E006_BroadDemonstrative
  | E007_DanglingAnaphor
  | E008_UnlicensedNegation
  | E009_ParatacticAntithesis
  | E010_RoughShift
  | E011_EntityGridIncoherence
  | E012_VacuousConditional
  | E013_PleonasticPredication
  | E014_StructuralAmbiguity
  | E015_SiblingOverlap
  | E016_SiblingImbalance
  | E017_PropositionalDilution
  | E018_AnthropomorphicAnimacy
  | E019_QuotationalAbuse
  deriving stock (Eq, Ord, Enum, Bounded, Show)

lintCodeTag :: LintCode -> Text
lintCodeTag = \case
  E000_EmptySignature        -> "E000"
  E001_UnboundMetaphor       -> "E001"
  E002_AliasCollision        -> "E002"
  E003_SelectionalClash      -> "E003"
  E004_UnwitnessedEvaluative -> "E004"
  E005_UnmeasuredGradable    -> "E005"
  E006_BroadDemonstrative    -> "E006"
  E007_DanglingAnaphor       -> "E007"
  E008_UnlicensedNegation    -> "E008"
  E009_ParatacticAntithesis  -> "E009"
  E010_RoughShift            -> "E010"
  E011_EntityGridIncoherence -> "E011"
  E012_VacuousConditional    -> "E012"
  E013_PleonasticPredication -> "E013"
  E014_StructuralAmbiguity   -> "E014"
  E015_SiblingOverlap        -> "E015"
  E016_SiblingImbalance      -> "E016"
  E017_PropositionalDilution -> "E017"
  E018_AnthropomorphicAnimacy-> "E018"
  E019_QuotationalAbuse      -> "E019"

lintPillar :: LintCode -> Pillar
lintPillar = \case
  E000_EmptySignature        -> PillarTerminology
  E001_UnboundMetaphor       -> PillarTerminology
  E002_AliasCollision        -> PillarTerminology
  E003_SelectionalClash      -> PillarCollocation
  E004_UnwitnessedEvaluative -> PillarCollocation
  E005_UnmeasuredGradable    -> PillarCollocation
  E006_BroadDemonstrative    -> PillarTerminology
  E007_DanglingAnaphor       -> PillarTerminology
  E008_UnlicensedNegation    -> PillarRelational
  E009_ParatacticAntithesis  -> PillarRelational
  E010_RoughShift            -> PillarRelational
  E011_EntityGridIncoherence -> PillarRelational
  E012_VacuousConditional    -> PillarRelational
  E013_PleonasticPredication -> PillarRelational
  E014_StructuralAmbiguity   -> PillarSyntax
  E015_SiblingOverlap        -> PillarStructure
  E016_SiblingImbalance      -> PillarStructure
  E017_PropositionalDilution -> PillarStructure
  E018_AnthropomorphicAnimacy-> PillarCollocation
  E019_QuotationalAbuse      -> PillarSyntax

-- | Name of the formal typing / discourse rule violated.
lintFormalRule :: LintCode -> Text
lintFormalRule = \case
  E000_EmptySignature        -> "T-SigNonEmpty (Exogenous Signature Existence)"
  E001_UnboundMetaphor       -> "T-Ground (Closed-World Signature)"
  E002_AliasCollision        -> "T-UniqueLexicalization (Bijective Denotation)"
  E003_SelectionalClash      -> "T-Subsort (Selectional Lattice Subsumption)"
  E004_UnwitnessedEvaluative -> "T-EvalDischarge (Speaker-Oriented Coeffect)"
  E005_UnmeasuredGradable    -> "T-DegreeWitness (Relative Gradable Standard)"
  E006_BroadDemonstrative    -> "T-EndophoraUnique (DRS Accessibility)"
  E007_DanglingAnaphor       -> "T-AnaphBound (Non-Empty Antecedent Frontier)"
  E008_UnlicensedNegation    -> "T-NegQUD (Roberts Asymmetrical QUD Licensing)"
  E009_ParatacticAntithesis  -> "T-ContrastConn (SDRT Antithesis Realization)"
  E010_RoughShift            -> "T-Centering (Grosz-Joshi-instein Continuity)"
  E011_EntityGridIncoherence -> "T-RoleGrid (Barzilay-Lapata Salience Transition)"
  E012_VacuousConditional    -> "T-StalnakerInf (Non-Zero Presuppositional Gain)"
  E013_PleonasticPredication -> "T-NonAnalytic (Cognate Theta-Redundancy)"
  E014_StructuralAmbiguity   -> "T-UniqueLF (Quotiented Attachment Determinism)"
  E015_SiblingOverlap        -> "T-DisjointSum (Section Partition Orthogonality)"
  E016_SiblingImbalance      -> "T-BalancedSum (Propositional Entropy Bound)"
  E017_PropositionalDilution -> "T-GriceQuantity (Eventuality-to-Token Density)"
  E018_AnthropomorphicAnimacy-> "T-TCL-Animacy (Asher TCL Presupposition & GL Qualia)"
  E019_QuotationalAbuse      -> "T-Quotation (Quine-Potts Opacity & Myers-Scotton MLF)"

-- | Concrete rewrite suggestion attached to a diagnostic.
data EditPatch = EditPatch
  { patchSummary     :: !Text
  , patchTargetSpan  :: !Span
  , patchReplacement :: !Text
  }
  deriving stock (Eq, Ord, Show)

data Diagnostic = Diagnostic
  { diagCode        :: !LintCode
  , diagSeverity    :: !Severity
  , diagSpan        :: !Span
  , diagHeadline    :: !Text
  , diagExplanation :: !Text
  , diagAlgorithm   :: !Text
  , diagPatches     :: ![EditPatch]
  }
  deriving stock (Eq, Ord, Show)
