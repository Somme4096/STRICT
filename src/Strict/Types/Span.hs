{-# LANGUAGE NamedFieldPuns #-}

-- | Source coordinates, half-open character spans, banded diagnostic taxonomy,
-- formal typing judgments, and AST-guided rewrite patches.
module Strict.Types.Span
  ( Pos (..)
  , SpanError (..)
  , renderSpanError
  , mkPos
  , Span (..)
  , mkSpan
  , mergeSpan
  , mergeSpanChecked
  , dummySpan
  , SourceLocation (..)
  , Located (..)
  , Severity (..)
  , Pillar (..)
  , pillarName
  , RuleStability (..)
  , stabilityName
  , LintBand (..)
  , lintBandOf
  , renderLintBand
  , LintCode (..)
  , allLintCodes
  , lintCodeTag
  , lintCodeSlug
  , lintBand
  , lintPillar
  , lintFormalRule
  , lintDefaultSeverity
  , lintStability
  , lintCitation
  , LintSelectorError (..)
  , renderLintSelectorError
  , parseLintSelector
  , PatchApplicability (..)
  , EditPatch (..)
  , Diagnostic (..)
  ) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 1-indexed line and column coordinates plus 0-indexed character offset.
data Pos = Pos
  { posLine   :: !Int
  , posCol    :: !Int
  , posOffset :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | Validation errors raised when constructing or merging source coordinates.
data SpanError
  = InvalidPosCoords !Int !Int !Int
  | InvertedSpan !Pos !Pos
  | CrossFileSpanMerge !FilePath !FilePath
  deriving stock (Eq, Show)

-- | Render a 'SpanError' into human-readable text.
renderSpanError :: SpanError -> Text
renderSpanError = \case
  InvalidPosCoords ln col off ->
    "Invalid source position coordinates (line="
      <> T.pack (show ln)
      <> ", col="
      <> T.pack (show col)
      <> ", offset="
      <> T.pack (show off)
      <> "; expected line >= 1, col >= 1, offset >= 0)"
  InvertedSpan startPos endPos ->
    "Inverted source span: start "
      <> renderPos startPos
      <> " is after end "
      <> renderPos endPos
  CrossFileSpanMerge f1 f2 ->
    "Cannot merge spans from different files: \""
      <> T.pack f1
      <> "\" vs \""
      <> T.pack f2
      <> "\""
  where
    renderPos Pos { posLine, posCol, posOffset } =
      T.pack (show posLine)
        <> ":"
        <> T.pack (show posCol)
        <> "@"
        <> T.pack (show posOffset)

-- | Construct a validated 1-indexed 'Pos' with non-negative character offset.
mkPos :: Int -> Int -> Int -> Either SpanError Pos
mkPos ln col off
  | ln >= 1 && col >= 1 && off >= 0 =
      Right Pos { posLine = ln, posCol = col, posOffset = off }
  | otherwise =
      Left (InvalidPosCoords ln col off)

-- | Contiguous half-open source span within a document.
data Span = Span
  { spanFile  :: !FilePath
  , spanStart :: !Pos
  , spanEnd   :: !Pos
  }
  deriving stock (Eq, Ord, Show)

-- | Construct a validated 'Span' requiring @start <= end@.
mkSpan :: FilePath -> Pos -> Pos -> Either SpanError Span
mkSpan fp start end
  | start <= end =
      Right Span { spanFile = fp, spanStart = start, spanEnd = end }
  | otherwise =
      Left (InvertedSpan start end)

dummySpan :: FilePath -> Span
dummySpan fp = Span fp (Pos 1 1 0) (Pos 1 1 0)

-- | Merge two spans known to originate from the same document.
mergeSpan :: Span -> Span -> Span
mergeSpan s1 s2 = Span
  { spanFile  = spanFile s1
  , spanStart = min (spanStart s1) (spanStart s2)
  , spanEnd   = max (spanEnd s1) (spanEnd s2)
  }

-- | Merge two spans after verifying that both belong to the same 'spanFile'.
mergeSpanChecked :: Span -> Span -> Either SpanError Span
mergeSpanChecked s1 s2
  | spanFile s1 /= spanFile s2 =
      Left (CrossFileSpanMerge (spanFile s1) (spanFile s2))
  | otherwise =
      Right (mergeSpan s1 s2)

-- | Either a concrete source span or a synthetic file-level location.
data SourceLocation
  = ConcreteSpan !Span
  | SyntheticLocation !FilePath
  deriving stock (Eq, Ord, Show)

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

-- | Static-analysis pillars ordered monotonically from most immutable
-- environmental/syntactic invariants to heuristic document macro-structure.
data Pillar
  = PillarEnvironment  -- ^ Band E0xx: exogenous signature & workspace axioms
  | PillarSyntax       -- ^ Band E1xx: inline quotation, code-switching & categorial syntax
  | PillarTerminology  -- ^ Band E2xx: closed-world terminology, aliases & reference
  | PillarCollocation  -- ^ Band E3xx: selectional sorts, TCL animacy, veridicality & graded coeffects
  | PillarRelational   -- ^ Band E4xx: clausal pragmatics, QUD, Centering & Entity Grid
  | PillarStructure    -- ^ Band E5xx: section-tree partitioning & propositional density
  deriving stock (Eq, Ord, Enum, Bounded, Show)

pillarName :: Pillar -> Text
pillarName = \case
  PillarEnvironment -> "Environment"
  PillarSyntax      -> "Syntax"
  PillarTerminology -> "Terminology"
  PillarCollocation -> "Collocation"
  PillarRelational  -> "Relational"
  PillarStructure   -> "Structure"

-- | Stability tier of a formal lint rule, separating axiomatic invariants from
-- threshold-tuned statistical checks.
data RuleStability
  = StabilityCore
  | StabilityStandard
  | StabilityHeuristic
  deriving stock (Eq, Ord, Enum, Bounded, Show)

stabilityName :: RuleStability -> Text
stabilityName = \case
  StabilityCore      -> "core"
  StabilityStandard  -> "standard"
  StabilityHeuristic -> "heuristic"

-- | Formal static-analysis error codes ordered by architectural immutability
-- across six well-separated bands:
--   * E0xx: Environment & exogenous signature axioms
--   * E1xx: Surface syntax, quotation & categorial parsing
--   * E2xx: Closed-world terminology & endophoric binding
--   * E3xx: Sort lattice, TCL animacy, veridicality & graded coeffects
--   * E4xx: Clause pragmatics & local discourse coherence
--   * E5xx: Document-tree macro-structure & statistical balance
data LintCode
  = E000_EmptySignature
  | E101_QuotationalAbuse
  | E102_StructuralAmbiguity
  | E103_CodeSwitchingSaturation
  | E104_OpaqueMacro
  | E201_UnboundMetaphor
  | E202_AliasCollision
  | E203_DanglingAnaphor
  | E204_BroadDemonstrative
  | E301_SelectionalClash
  | E302_AnthropomorphicAnimacy
  | E303_UnwitnessedEvaluative
  | E304_UnmeasuredGradable
  | E305_UnlicensedVeridical
  | E401_VacuousConditional
  | E402_PleonasticPredication
  | E403_ParatacticAntithesis
  | E404_UnlicensedNegation
  | E405_RoughShift
  | E406_EntityGridIncoherence
  | E501_SiblingOverlap
  | E502_SiblingImbalance
  | E503_PropositionalDilution
  deriving stock (Eq, Ord, Enum, Bounded, Show)

allLintCodes :: [LintCode]
allLintCodes = [minBound .. maxBound]

lintCodeTag :: LintCode -> Text
lintCodeTag = \case
  E000_EmptySignature         -> "E000"
  E101_QuotationalAbuse       -> "E101"
  E102_StructuralAmbiguity    -> "E102"
  E103_CodeSwitchingSaturation-> "E103"
  E104_OpaqueMacro            -> "E104"
  E201_UnboundMetaphor        -> "E201"
  E202_AliasCollision         -> "E202"
  E203_DanglingAnaphor        -> "E203"
  E204_BroadDemonstrative     -> "E204"
  E301_SelectionalClash       -> "E301"
  E302_AnthropomorphicAnimacy -> "E302"
  E303_UnwitnessedEvaluative  -> "E303"
  E304_UnmeasuredGradable     -> "E304"
  E305_UnlicensedVeridical    -> "E305"
  E401_VacuousConditional     -> "E401"
  E402_PleonasticPredication  -> "E402"
  E403_ParatacticAntithesis   -> "E403"
  E404_UnlicensedNegation     -> "E404"
  E405_RoughShift             -> "E405"
  E406_EntityGridIncoherence  -> "E406"
  E501_SiblingOverlap         -> "E501"
  E502_SiblingImbalance       -> "E502"
  E503_PropositionalDilution  -> "E503"

lintCodeSlug :: LintCode -> Text
lintCodeSlug = \case
  E000_EmptySignature         -> "empty-signature"
  E101_QuotationalAbuse       -> "quotational-abuse"
  E102_StructuralAmbiguity    -> "structural-ambiguity"
  E103_CodeSwitchingSaturation-> "code-switching-saturation"
  E104_OpaqueMacro            -> "opaque-macro"
  E201_UnboundMetaphor        -> "unbound-metaphor"
  E202_AliasCollision         -> "alias-collision"
  E203_DanglingAnaphor        -> "dangling-anaphor"
  E204_BroadDemonstrative     -> "broad-demonstrative"
  E301_SelectionalClash       -> "selectional-clash"
  E302_AnthropomorphicAnimacy -> "anthropomorphic-animacy"
  E303_UnwitnessedEvaluative  -> "unwitnessed-evaluative"
  E304_UnmeasuredGradable     -> "unmeasured-gradable"
  E305_UnlicensedVeridical    -> "unlicensed-veridical"
  E401_VacuousConditional     -> "vacuous-conditional"
  E402_PleonasticPredication  -> "pleonastic-predication"
  E403_ParatacticAntithesis   -> "paratactic-antithesis"
  E404_UnlicensedNegation     -> "unlicensed-negation"
  E405_RoughShift             -> "rough-shift"
  E406_EntityGridIncoherence  -> "entity-grid-incoherence"
  E501_SiblingOverlap         -> "sibling-overlap"
  E502_SiblingImbalance       -> "sibling-imbalance"
  E503_PropositionalDilution  -> "propositional-dilution"

-- | Architectural immutability band of a 'LintCode'.
data LintBand
  = BandE0
  | BandE1
  | BandE2
  | BandE3
  | BandE4
  | BandE5
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Classify a 'LintCode' into its architectural 'LintBand'.
lintBandOf :: LintCode -> LintBand
lintBandOf = \case
  E000_EmptySignature          -> BandE0
  E101_QuotationalAbuse        -> BandE1
  E102_StructuralAmbiguity     -> BandE1
  E103_CodeSwitchingSaturation -> BandE1
  E104_OpaqueMacro             -> BandE1
  E201_UnboundMetaphor         -> BandE2
  E202_AliasCollision          -> BandE2
  E203_DanglingAnaphor         -> BandE2
  E204_BroadDemonstrative      -> BandE2
  E301_SelectionalClash        -> BandE3
  E302_AnthropomorphicAnimacy  -> BandE3
  E303_UnwitnessedEvaluative   -> BandE3
  E304_UnmeasuredGradable      -> BandE3
  E305_UnlicensedVeridical     -> BandE3
  E401_VacuousConditional      -> BandE4
  E402_PleonasticPredication   -> BandE4
  E403_ParatacticAntithesis    -> BandE4
  E404_UnlicensedNegation      -> BandE4
  E405_RoughShift              -> BandE4
  E406_EntityGridIncoherence   -> BandE4
  E501_SiblingOverlap          -> BandE5
  E502_SiblingImbalance        -> BandE5
  E503_PropositionalDilution   -> BandE5

-- | Render a 'LintBand' as its canonical @Exx@ band label.
renderLintBand :: LintBand -> Text
renderLintBand = \case
  BandE0 -> "E0xx"
  BandE1 -> "E1xx"
  BandE2 -> "E2xx"
  BandE3 -> "E3xx"
  BandE4 -> "E4xx"
  BandE5 -> "E5xx"

lintBand :: LintCode -> Text
lintBand = renderLintBand . lintBandOf

lintPillar :: LintCode -> Pillar
lintPillar = \case
  E000_EmptySignature         -> PillarEnvironment
  E101_QuotationalAbuse       -> PillarSyntax
  E102_StructuralAmbiguity    -> PillarSyntax
  E103_CodeSwitchingSaturation-> PillarSyntax
  E104_OpaqueMacro            -> PillarSyntax
  E201_UnboundMetaphor        -> PillarTerminology
  E202_AliasCollision         -> PillarTerminology
  E203_DanglingAnaphor        -> PillarTerminology
  E204_BroadDemonstrative     -> PillarTerminology
  E301_SelectionalClash       -> PillarCollocation
  E302_AnthropomorphicAnimacy -> PillarCollocation
  E303_UnwitnessedEvaluative  -> PillarCollocation
  E304_UnmeasuredGradable     -> PillarCollocation
  E305_UnlicensedVeridical    -> PillarCollocation
  E401_VacuousConditional     -> PillarRelational
  E402_PleonasticPredication  -> PillarRelational
  E403_ParatacticAntithesis   -> PillarRelational
  E404_UnlicensedNegation     -> PillarRelational
  E405_RoughShift             -> PillarRelational
  E406_EntityGridIncoherence  -> PillarRelational
  E501_SiblingOverlap         -> PillarStructure
  E502_SiblingImbalance       -> PillarStructure
  E503_PropositionalDilution  -> PillarStructure

lintDefaultSeverity :: LintCode -> Severity
lintDefaultSeverity = \case
  E000_EmptySignature         -> SevError
  E101_QuotationalAbuse       -> SevError
  E102_StructuralAmbiguity    -> SevWarning
  E103_CodeSwitchingSaturation-> SevWarning
  E104_OpaqueMacro            -> SevInfo
  E201_UnboundMetaphor        -> SevError
  E202_AliasCollision         -> SevWarning
  E203_DanglingAnaphor        -> SevError
  E204_BroadDemonstrative     -> SevError
  E301_SelectionalClash       -> SevError
  E302_AnthropomorphicAnimacy -> SevError
  E303_UnwitnessedEvaluative  -> SevError
  E304_UnmeasuredGradable     -> SevError
  E305_UnlicensedVeridical    -> SevError
  E401_VacuousConditional     -> SevError
  E402_PleonasticPredication  -> SevWarning
  E403_ParatacticAntithesis   -> SevError
  E404_UnlicensedNegation     -> SevWarning
  E405_RoughShift             -> SevWarning
  E406_EntityGridIncoherence  -> SevWarning
  E501_SiblingOverlap         -> SevWarning
  E502_SiblingImbalance       -> SevWarning
  E503_PropositionalDilution  -> SevWarning

lintStability :: LintCode -> RuleStability
lintStability = \case
  E000_EmptySignature         -> StabilityCore
  E101_QuotationalAbuse       -> StabilityCore
  E102_StructuralAmbiguity    -> StabilityStandard
  E103_CodeSwitchingSaturation-> StabilityHeuristic
  E104_OpaqueMacro            -> StabilityStandard
  E201_UnboundMetaphor        -> StabilityCore
  E202_AliasCollision         -> StabilityCore
  E203_DanglingAnaphor        -> StabilityCore
  E204_BroadDemonstrative     -> StabilityCore
  E301_SelectionalClash       -> StabilityCore
  E302_AnthropomorphicAnimacy -> StabilityCore
  E303_UnwitnessedEvaluative  -> StabilityStandard
  E304_UnmeasuredGradable     -> StabilityStandard
  E305_UnlicensedVeridical    -> StabilityCore
  E401_VacuousConditional     -> StabilityStandard
  E402_PleonasticPredication  -> StabilityStandard
  E403_ParatacticAntithesis   -> StabilityStandard
  E404_UnlicensedNegation     -> StabilityStandard
  E405_RoughShift             -> StabilityHeuristic
  E406_EntityGridIncoherence  -> StabilityHeuristic
  E501_SiblingOverlap         -> StabilityHeuristic
  E502_SiblingImbalance       -> StabilityHeuristic
  E503_PropositionalDilution  -> StabilityHeuristic

-- | Name of the formal typing / discourse rule violated.
lintFormalRule :: LintCode -> Text
lintFormalRule = \case
  E000_EmptySignature         -> "T-SigNonEmpty (Exogenous Signature Existence)"
  E101_QuotationalAbuse       -> "T-Quotation (Quine-Potts Opacity, Poplack & Longobardi)"
  E102_StructuralAmbiguity    -> "T-UniqueLF (Quotiented Attachment Determinism)"
  E103_CodeSwitchingSaturation-> "T-Quote-MLF (Myers-Scotton Matrix-Language Frame)"
  E104_OpaqueMacro            -> "T-MacroClosed (Closed-World LaTeX Macro Interpretation)"
  E201_UnboundMetaphor        -> "T-Ground (Closed-World Signature)"
  E202_AliasCollision         -> "T-UniqueLexicalization (Bijective Denotation)"
  E203_DanglingAnaphor        -> "T-AnaphBound (Non-Empty Antecedent Frontier)"
  E204_BroadDemonstrative     -> "T-EndophoraUnique (DRS Accessibility)"
  E301_SelectionalClash       -> "T-Subsort (Selectional Lattice Subsumption)"
  E302_AnthropomorphicAnimacy -> "T-TCL-Animacy (Asher TCL Presupposition & GL Qualia)"
  E303_UnwitnessedEvaluative  -> "T-EvalDischarge (Multidimensional Coeffect & Witness Typing)"
  E304_UnmeasuredGradable     -> "T-DegreeWitness (Scale Structure, Dimension Algebra & Polarity)"
  E305_UnlicensedVeridical    -> "T-TCL-Veridical (Austin Trouser-Word, TCL Co-Composition & VERUM)"
  E401_VacuousConditional     -> "T-StalnakerInf (Non-Zero Presuppositional Gain)"
  E402_PleonasticPredication  -> "T-NonAnalytic (Cognate Theta-Redundancy)"
  E403_ParatacticAntithesis   -> "T-ContrastConn (SDRT Antithesis Realization)"
  E404_UnlicensedNegation     -> "T-NegQUD (Roberts Asymmetrical QUD Licensing)"
  E405_RoughShift             -> "T-Centering (Grosz-Joshi-Weinstein Continuity)"
  E406_EntityGridIncoherence  -> "T-RoleGrid (Barzilay-Lapata Salience Transition)"
  E501_SiblingOverlap         -> "T-DisjointSum (Section Partition Orthogonality)"
  E502_SiblingImbalance       -> "T-BalancedSum (Propositional Entropy Bound)"
  E503_PropositionalDilution  -> "T-GriceQuantity (Eventuality-to-Token Density)"

lintCitation :: LintCode -> Text
lintCitation = \case
  E000_EmptySignature         -> "Exogenous Closed-World Signature Assumption"
  E101_QuotationalAbuse       -> "Quine (1940); Poplack (1980); Longobardi (1994); Heim (1991); Percus (2006); Potts (2007)"
  E102_StructuralAmbiguity    -> "Eisner (1996); Steedman (2000)"
  E103_CodeSwitchingSaturation-> "Myers-Scotton (1993)"
  E104_OpaqueMacro            -> "Knuth (1984), Montague (1970)"
  E201_UnboundMetaphor        -> "Closed-World Signature Typing"
  E202_AliasCollision         -> "Bijective Referent Lexicalization"
  E203_DanglingAnaphor        -> "Kamp & Reyle (1993); Grosz, Joshi & Weinstein (1995)"
  E204_BroadDemonstrative     -> "King (2001); Kamp & Reyle (1993)"
  E301_SelectionalClash       -> "Pustejovsky (1995)"
  E302_AnthropomorphicAnimacy -> "Asher (2011); Pustejovsky (1995); Silverstein (1976); Dowty (1991); Levin (1993)"
  E303_UnwitnessedEvaluative  -> "Kamp & Partee (1995), Potts (2005), Sassoon (2013), Kennedy (1994, 1996)"
  E304_UnmeasuredGradable     -> "Kennedy & McNally (2005), Kennedy (2007), Kennedy (1994, 1996), Sassoon (2010, 2019), Schwarzschild (2006)"
  E305_UnlicensedVeridical    -> "Austin (1962), Pustejovsky (1995), Romero & Han (2004), Partee (2010), Asher (2011), Del Pinal (2015)"
  E401_VacuousConditional     -> "Stalnaker (1978); Grice (1975)"
  E402_PleonasticPredication  -> "Pustejovsky (1995); Grice (1975)"
  E403_ParatacticAntithesis   -> "Asher & Lascarides (2003); Grosz, Joshi & Weinstein (1995)"
  E404_UnlicensedNegation     -> "Horn (1989); Roberts (1996/2012); Rooth (1992)"
  E405_RoughShift             -> "Grosz, Joshi & Weinstein (1995); Grosz & Sidner (1986)"
  E406_EntityGridIncoherence  -> "Barzilay & Lapata (2008)"
  E501_SiblingOverlap         -> "Mann & Thompson (1988); Swales (1990); Genette (1997)"
  E502_SiblingImbalance       -> "Swales (1990); Genette (1997)"
  E503_PropositionalDilution  -> "Grice (1975); Parsons (1990)"

-- | Failures produced when resolving a user-supplied rule selector.
data LintSelectorError
  = EmptyRuleSelector
  | UnknownRuleSelector !Text
  deriving stock (Eq, Show)

-- | Render a 'LintSelectorError' into human-readable text.
renderLintSelectorError :: LintSelectorError -> Text
renderLintSelectorError = \case
  EmptyRuleSelector       -> "Empty rule selector"
  UnknownRuleSelector raw -> "Unknown rule selector: \"" <> raw <> "\""

-- | Lookup table mapping normalized group selector aliases to non-empty rule sets.
groupSelectorMap :: Map Text (NonEmpty LintCode)
groupSelectorMap = Map.fromList (mapMaybe resolveEntry rawGroupEntries)
  where
    resolveEntry (alias, rawCodes) = case NE.nonEmpty rawCodes of
      Nothing    -> Nothing
      Just codes -> Just (alias, codes)

    byPillar p = [c | c <- allLintCodes, lintPillar c == p]
    byStability s = [c | c <- allLintCodes, lintStability c == s]

    rawGroupEntries :: [(Text, [LintCode])]
    rawGroupEntries =
      [ ("all", allLintCodes)
      , ("*", allLintCodes)
      , ("e0xx", byPillar PillarEnvironment)
      , ("e0*", byPillar PillarEnvironment)
      , ("e0", byPillar PillarEnvironment)
      , ("environment", byPillar PillarEnvironment)
      , ("env", byPillar PillarEnvironment)
      , ("e1xx", byPillar PillarSyntax)
      , ("e1*", byPillar PillarSyntax)
      , ("e1", byPillar PillarSyntax)
      , ("syntax", byPillar PillarSyntax)
      , ("e2xx", byPillar PillarTerminology)
      , ("e2*", byPillar PillarTerminology)
      , ("e2", byPillar PillarTerminology)
      , ("terminology", byPillar PillarTerminology)
      , ("e3xx", byPillar PillarCollocation)
      , ("e3*", byPillar PillarCollocation)
      , ("e3", byPillar PillarCollocation)
      , ("collocation", byPillar PillarCollocation)
      , ("semantics", byPillar PillarCollocation)
      , ("e4xx", byPillar PillarRelational)
      , ("e4*", byPillar PillarRelational)
      , ("e4", byPillar PillarRelational)
      , ("relational", byPillar PillarRelational)
      , ("discourse", byPillar PillarRelational)
      , ("pragmatics", byPillar PillarRelational)
      , ("e5xx", byPillar PillarStructure)
      , ("e5*", byPillar PillarStructure)
      , ("e5", byPillar PillarStructure)
      , ("structure", byPillar PillarStructure)
      , ("core", byStability StabilityCore)
      , ("standard", byStability StabilityStandard)
      , ("heuristic", byStability StabilityHeuristic)
      ]

-- | Resolve a rule code (`E201`), slug (`unbound-metaphor`), band (`E2xx`,
-- `E2*`, `E2`), pillar (`terminology`, `collocation`, ...), stability group
-- (`core`, `standard`, `heuristic`), or `"all"`/`"*"` into matching 'LintCode's.
parseLintSelector :: Text -> Either LintSelectorError (NonEmpty LintCode)
parseLintSelector raw =
  let stripped = T.strip raw
      q = T.toCaseFold stripped
  in if T.null q
       then Left EmptyRuleSelector
       else case lookupExactCodeOrSlug q of
         Just c  -> Right (c :| [])
         Nothing -> case lookupGroupSelector q of
           Just cs -> Right cs
           Nothing -> Left (UnknownRuleSelector stripped)
  where
    lookupExactCodeOrSlug q =
      listToMaybe
        [ c
        | c <- allLintCodes
        , T.toCaseFold (lintCodeTag c) == q || T.toCaseFold (lintCodeSlug c) == q
        ]

    lookupGroupSelector = (`Map.lookup` groupSelectorMap)

-- | Whether a rewrite patch can be applied mechanically without human slot-filling.
data PatchApplicability
  = PatchSafe
  | PatchPlaceholder
  deriving stock (Eq, Ord, Show)

-- | Concrete rewrite suggestion attached to a diagnostic.
data EditPatch = EditPatch
  { patchSummary       :: !Text
  , patchTargetSpan    :: !Span
  , patchReplacement   :: !Text
  , patchApplicability :: !PatchApplicability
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
