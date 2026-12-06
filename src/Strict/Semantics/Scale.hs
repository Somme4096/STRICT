{-# LANGUAGE NamedFieldPuns #-}

-- | Dimensional algebra (Andrew Kennedy 1994, 1996), degree scale structure
-- (Christopher Kennedy & Louise McNally 2005, Kennedy 2007), antonym polarity
-- and measurement-theory scale types (Krantz et al. 1971, Sassoon 2010, 2019),
-- and multidimensional evaluative admissibility criteria (Sassoon 2013,
-- D'Ambrosio & Hedden 2023).
module Strict.Semantics.Scale
  ( -- * Andrew Kennedy (1994, 1996) Free Abelian Dimension Algebra
    BaseDim (..)
  , renderBaseDim
  , DimVec (..)
  , dimOne
  , dimBase
  , dimMul
  , dimInv
  , dimDiv
  , dimPow
  , dimTime
  , dimMemory
  , dimCount
  , dimLength
  , dimMass
  , dimTemperature
  , dimEnergy
  , dimRate
  , dimBandwidth
  , dimFrequency
  , dimVelocity
  , dimPower
  , isPhysicalNonComputationalDim
  , renderDimVec

    -- * Measurement Theory & Scale Structure
  , ScaleType (..)
  , renderScaleType
  , ScaleBoundedness (..)
  , BoundDir (..)
  , renderBoundDir
  , refineBoundUpper
  , ExpectedPolarity (..)
  , renderExpectedPolarity
  , polarityMatches
  , MeasureSpec (..)
  , renderMeasureSpec

    -- * Asymptotic Complexity Scales
  , AsympClass (..)
  , renderAsympClass
  , AsympResource (..)
  , renderAsympResource
  , AsympSpec (..)
  , renderAsympSpec

    -- * Target Scoping & Modifier Requirements
  , WitnessLocus (..)
  , renderWitnessLocus
  , OblTarget (..)
  , renderOblTarget
  , locusMatchesTarget
  , ScaleAxis (..)
  , AsympConstraint (..)
  , ScaleRequirement (..)
  , renderScaleRequirement
  , EvalDomain (..)
  , renderEvalDomain
  , EvalRequirement (..)
  , lookupGradableScale
  , lookupEvaluativeRequirement

    -- * Explicit Parse Errors & Unit/Measure Parsers
  , UnitParseError (..)
  , renderUnitParseError
  , WitnessParseError (..)
  , renderWitnessParseError
  , ParsedMeasure (..)
  , parseUnitDim
  , isStandaloneMeasureUnit
  , parseMeasureToken
  , parseMathMeasure
  , parseAsympSpec
  , parseCodeValuationMeasure
  ) where

import Data.Char (isDigit, isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- =============================================================================
-- 1. Andrew Kennedy (1994, 1996) Free Abelian Dimension Algebra
-- =============================================================================

-- | Orthogonal base dimensions generating the free abelian dimension group.
data BaseDim
  = DimTime        -- ^ T: duration (ns, us, ms, s, min, hr)
  | DimMemory      -- ^ B: information size (bit, byte, KB, MB, GB, TB, KiB, MiB, GiB)
  | DimCount       -- ^ C: discrete items (ops, reqs, retries, threads, lines, nodes)
  | DimLength      -- ^ L: spatial length (nm, um, mm, cm, m, km, in, ft, yd, mi)
  | DimMass        -- ^ M: physical mass (mg, g, kg, oz, lb)
  | DimTemperature -- ^ Theta: temperature (C, F, K)
  | DimEnergy      -- ^ E: energy (J, kJ, Wh, kWh)
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderBaseDim :: BaseDim -> Text
renderBaseDim = \case
  DimTime        -> "Time"
  DimMemory      -> "Memory"
  DimCount       -> "Count"
  DimLength      -> "Length"
  DimMass        -> "Mass"
  DimTemperature -> "Temperature"
  DimEnergy      -> "Energy"

-- | Element of the free abelian group over 'BaseDim', represented canonically
-- as a sparse map storing only non-zero integer exponents. The empty map is
-- the dimensionless identity element 1.
newtype DimVec = DimVec { unDimVec :: Map BaseDim Int }
  deriving stock (Eq, Ord, Show)

-- | Dimensionless identity element 1 (ratios, percentages, scalar parameters).
dimOne :: DimVec
dimOne = DimVec Map.empty

-- | Inject a single base dimension with exponent 1.
dimBase :: BaseDim -> DimVec
dimBase d = DimVec (Map.singleton d 1)

-- | Abelian group multiplication (adds exponents and removes zero entries).
dimMul :: DimVec -> DimVec -> DimVec
dimMul (DimVec m1) (DimVec m2) =
  DimVec (Map.filter (/= 0) (Map.unionWith (+) m1 m2))

-- | Abelian group inverse (negates all exponents).
dimInv :: DimVec -> DimVec
dimInv (DimVec m) = DimVec (Map.map negate m)

-- | Abelian group division @a * b^-1@.
dimDiv :: DimVec -> DimVec -> DimVec
dimDiv a b = dimMul a (dimInv b)

-- | Integer exponentiation in the dimension group.
dimPow :: Int -> DimVec -> DimVec
dimPow k (DimVec m)
  | k == 0    = dimOne
  | otherwise = DimVec (Map.filter (/= 0) (Map.map (* k) m))

dimTime :: DimVec
dimTime = dimBase DimTime

dimMemory :: DimVec
dimMemory = dimBase DimMemory

dimCount :: DimVec
dimCount = dimBase DimCount

dimLength :: DimVec
dimLength = dimBase DimLength

dimMass :: DimVec
dimMass = dimBase DimMass

dimTemperature :: DimVec
dimTemperature = dimBase DimTemperature

dimEnergy :: DimVec
dimEnergy = dimBase DimEnergy

-- | Throughput rate: @Count^1 * Time^-1@ (rps, qps, tps, ops/s).
dimRate :: DimVec
dimRate = dimDiv dimCount dimTime

-- | Data transfer bandwidth: @Memory^1 * Time^-1@ (MB/s, GB/s, mbps, gbps).
dimBandwidth :: DimVec
dimBandwidth = dimDiv dimMemory dimTime

-- | Frequency: @Time^-1@ (Hz, kHz, MHz, GHz).
dimFrequency :: DimVec
dimFrequency = dimInv dimTime

-- | Spatial velocity: @Length^1 * Time^-1@ (m/s, km/h, mph).
dimVelocity :: DimVec
dimVelocity = dimDiv dimLength dimTime

-- | Power: @Energy^1 * Time^-1@ (W, kW, mW).
dimPower :: DimVec
dimPower = dimDiv dimEnergy dimTime

-- | True when a dimension involves spatial length, physical mass, or
-- temperature, which do not apply to software components, data, or processes.
isPhysicalNonComputationalDim :: DimVec -> Bool
isPhysicalNonComputationalDim (DimVec m) =
  any isNonComp (Map.keys m)
  where
    isNonComp = \case
      DimLength      -> True
      DimMass        -> True
      DimTemperature -> True
      DimTime        -> False
      DimMemory      -> False
      DimCount       -> False
      DimEnergy      -> False

renderDimVec :: DimVec -> Text
renderDimVec dv@(DimVec m)
  | dv == dimOne         = "Dimensionless"
  | dv == dimTime        = "Time"
  | dv == dimMemory      = "Memory"
  | dv == dimCount       = "Count"
  | dv == dimLength      = "Length"
  | dv == dimMass        = "Mass"
  | dv == dimTemperature = "Temperature"
  | dv == dimEnergy      = "Energy"
  | dv == dimRate        = "Rate (Count * Time^-1)"
  | dv == dimBandwidth   = "Bandwidth (Memory * Time^-1)"
  | dv == dimFrequency   = "Frequency (Time^-1)"
  | dv == dimVelocity    = "Velocity (Length * Time^-1)"
  | dv == dimPower       = "Power (Energy * Time^-1)"
  | otherwise =
      T.intercalate " * "
        [ if e == 1
            then renderBaseDim d
            else renderBaseDim d <> "^" <> T.pack (show e)
        | (d, e) <- Map.toAscList m
        ]

-- =============================================================================
-- 2. Measurement Theory, Scale Boundedness & Polarity
-- =============================================================================

-- | Measurement-theory scale taxonomy (Krantz et al. 1971, Sassoon 2019).
data ScaleType
  = ScaleRatio    -- ^ True zero and ratio comparisons (ms, bytes, rps, counts, km)
  | ScaleInterval -- ^ Arbitrary zero with meaningful differences (celsius, fahrenheit)
  | ScaleOrdinal  -- ^ Ordered rank without metric intervals
  | ScaleNominal  -- ^ Unordered categorical identifier (HTTP status code 404)
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderScaleType :: ScaleType -> Text
renderScaleType = \case
  ScaleRatio    -> "Ratio"
  ScaleInterval -> "Interval"
  ScaleOrdinal  -> "Ordinal"
  ScaleNominal  -> "Nominal"

-- | Kennedy & McNally (2005) scale boundedness taxonomy.
data ScaleBoundedness
  = ScaleOpen
  | ScaleLowerClosed
  | ScaleUpperClosed
  | ScaleClosed
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Direction of a quantitative bound stated in prose.
data BoundDir
  = BoundUpper -- ^ Upper bound: "< 5ms", "<= 10ms", "within 5ms", "under 64KB"
  | BoundLower -- ^ Lower bound: "> 1000 rps", ">= 99.9%"
  | BoundExact -- ^ Exact or approximate point value: "5ms", "64 bytes", "~10ms", "n=15"
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderBoundDir :: BoundDir -> Text
renderBoundDir = \case
  BoundUpper -> "upper bound (< / <= / within)"
  BoundLower -> "lower bound (> / >=)"
  BoundExact -> "point bound"

-- | Refine an exact point bound to an upper bound when governed by an upper-bounding
-- preposition such as "within" or "under". Preserves explicit lower bounds so
-- contradictory expressions like "within > 10s" remain detectable.
refineBoundUpper :: BoundDir -> BoundDir
refineBoundUpper = \case
  BoundExact -> BoundUpper
  BoundUpper -> BoundUpper
  BoundLower -> BoundLower

-- | Monotonicity direction demanded by a gradable predicate along a scale axis
-- (Kennedy 2007, Sassoon 2010).
data ExpectedPolarity
  = PreferLower  -- ^ Lower degree satisfies the predicate (e.g. "fast" on Time, "compact" on Memory)
  | PreferHigher -- ^ Higher degree satisfies the predicate (e.g. "fast" on Rate, "large" on Memory)
  | AnyPolarity  -- ^ Any bound direction is admissible
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderExpectedPolarity :: ExpectedPolarity -> Text
renderExpectedPolarity = \case
  PreferLower  -> "upper-bounded (smaller is better)"
  PreferHigher -> "lower-bounded (larger is better)"
  AnyPolarity  -> "either bound direction"

-- | Check whether a stated 'BoundDir' respects the predicate's 'ExpectedPolarity'.
polarityMatches :: ExpectedPolarity -> BoundDir -> Bool
polarityMatches expected actual = case expected of
  PreferLower -> case actual of
    BoundUpper -> True
    BoundExact -> True
    BoundLower -> False
  PreferHigher -> case actual of
    BoundLower -> True
    BoundExact -> True
    BoundUpper -> False
  AnyPolarity -> case actual of
    BoundUpper -> True
    BoundLower -> True
    BoundExact -> True

-- | Typed quantitative measurement specification attached to 'WQuantitative'.
data MeasureSpec = MeasureSpec
  { msDim       :: !DimVec
  , msScaleType :: !ScaleType
  , msBound     :: !BoundDir
  }
  deriving stock (Eq, Ord, Show)

renderMeasureSpec :: MeasureSpec -> Text
renderMeasureSpec MeasureSpec { msDim, msScaleType, msBound } =
  renderDimVec msDim <> " [" <> renderScaleType msScaleType <> ", " <> renderBoundDir msBound <> "]"

-- =============================================================================
-- 3. Asymptotic Complexity Scales
-- =============================================================================

-- | Ordered asymptotic complexity classes used to verify polarity of O(...) bounds.
data AsympClass
  = AsympConst        -- ^ O(1)
  | AsympLog          -- ^ O(log n)
  | AsympLinear       -- ^ O(n), O(m + n)
  | AsympLinearithmic -- ^ O(n log n)
  | AsympPoly         -- ^ O(n^2), O(n^3), O(n^k)
  | AsympExp          -- ^ O(2^n), O(n!)
  | AsympOther        -- ^ Unclassified symbolic complexity expression
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderAsympClass :: AsympClass -> Text
renderAsympClass = \case
  AsympConst        -> "O(1)"
  AsympLog          -> "O(log n)"
  AsympLinear       -> "O(n)"
  AsympLinearithmic -> "O(n log n)"
  AsympPoly         -> "polynomial O(n^k)"
  AsympExp          -> "exponential/factorial"
  AsympOther        -> "symbolic O(...)"

-- | Resource dimension of an asymptotic bound.
data AsympResource
  = ResTime
  | ResSpace
  | ResUnspecified
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderAsympResource :: AsympResource -> Text
renderAsympResource = \case
  ResTime        -> "time"
  ResSpace       -> "space"
  ResUnspecified -> "unspecified resource"

-- | Typed asymptotic specification attached to 'WAsymptotic'.
data AsympSpec = AsympSpec
  { asClass    :: !AsympClass
  , asResource :: !AsympResource
  }
  deriving stock (Eq, Ord, Show)

renderAsympSpec :: AsympSpec -> Text
renderAsympSpec AsympSpec { asClass, asResource } =
  renderAsympClass asClass <> " (" <> renderAsympResource asResource <> ")"

-- =============================================================================
-- 4. Target Scoping & Modifier Scale / Evaluative Requirements
-- =============================================================================

-- | Syntactic/semantic attachment locus of a witness inside a clause.
data WitnessLocus
  = LocusClauseEvent  -- ^ Clause-level VP adjunct or direct metric complement
  | LocusEntity !Text -- ^ Adnominal modifier bound to a specific head noun lemma
  deriving stock (Eq, Ord, Show)

renderWitnessLocus :: WitnessLocus -> Text
renderWitnessLocus = \case
  LocusClauseEvent -> "clause event"
  LocusEntity e    -> "nominal \"" <> e <> "\""

-- | Syntactic/semantic target of a modifier obligation.
data OblTarget
  = TargetClauseEvent  -- ^ Verbal, predicative, or clausal modifier
  | TargetNominal !Text -- ^ Attributive nominal modifier bound to a head noun lemma
  deriving stock (Eq, Ord, Show)

renderOblTarget :: OblTarget -> Text
renderOblTarget = \case
  TargetClauseEvent -> "clause event"
  TargetNominal n   -> "nominal \"" <> n <> "\""

-- | Verify whether a witness locus can scope over an obligation target.
-- Clause-level witnesses can discharge both clausal and nominal-subject
-- obligations, whereas adnominal witnesses on entity X only discharge
-- obligations targeting that same entity X.
locusMatchesTarget :: WitnessLocus -> OblTarget -> Bool
locusMatchesTarget locus target = case locus of
  LocusClauseEvent -> case target of
    TargetClauseEvent -> True
    TargetNominal {}  -> True
  LocusEntity witEnt -> case target of
    TargetClauseEvent  -> False
    TargetNominal oEnt -> T.toCaseFold witEnt == T.toCaseFold oEnt

-- | Admissible (dimension, polarity) pair for a gradable or evaluative predicate.
data ScaleAxis = ScaleAxis
  { saDim      :: !DimVec
  , saPolarity :: !ExpectedPolarity
  }
  deriving stock (Eq, Ord, Show)

-- | Admissibility constraint for asymptotic O(...) witnesses.
data AsympConstraint
  = AsympDisallowed
  | AsympMaxClass !AsympResource !AsympClass
    -- ^ Expected resource ('ResUnspecified' allows any resource) and inclusive upper bound on class.
  | AsympAnyClass !AsympResource
    -- ^ Any complexity class on the compatible resource axis.
  deriving stock (Eq, Ord, Show)

-- | Full Kennedy & McNally (2005) / Kennedy (2007) / Andrew Kennedy (1994)
-- scale requirement emitted by a 'SubsectiveGradable' modifier.
data ScaleRequirement = ScaleRequirement
  { srBoundedness :: !ScaleBoundedness
  , srAxes        :: !(NonEmpty ScaleAxis)
  , srAsymp       :: !AsympConstraint
  , srTarget      :: !OblTarget
  }
  deriving stock (Eq, Ord, Show)

renderScaleRequirement :: ScaleRequirement -> Text
renderScaleRequirement ScaleRequirement { srAxes } =
  T.intercalate " or "
    [ renderDimVec saDim <> " (" <> renderExpectedPolarity saPolarity <> ")"
    | ScaleAxis { saDim, saPolarity } <- NE.toList srAxes
    ]

-- | Multidimensional admissibility domain for speaker-oriented evaluative
-- modifiers (Sassoon 2013, D'Ambrosio & Hedden 2023).
data EvalDomain
  = EvalFaultTolerance
    -- ^ "robust", "resilient", "reliable", "graceful", "gracefully", "battle-tested":
    -- admits grounded mechanisms, fault symbols, time/count/rate/ratio bounds,
    -- and non-exponential asymptotic bounds. Rejects physical length/mass/temp
    -- and unrelated memory-only metrics.
  | EvalOperationalGeneral
    -- ^ General operational/promotional evaluatives ("seamless", "clean",
    -- "elegant", "effortlessly", "powerful", custom denylist entries):
    -- admits grounded mechanisms, fault symbols, and computational quantitative
    -- or non-exponential asymptotic bounds. Rejects non-computational physical
    -- dimensions (Length, Mass, Temperature, Velocity) and nominal codes.
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderEvalDomain :: EvalDomain -> Text
renderEvalDomain = \case
  EvalFaultTolerance     -> "fault-tolerance / latency / recovery"
  EvalOperationalGeneral -> "operational mechanism or computational metric"

-- | Requirement payload carried by 'NeedEvaluativeWitness'.
data EvalRequirement = EvalRequirement
  { erDomain :: !EvalDomain
  , erAxes   :: !(NonEmpty ScaleAxis)
  , erAsymp  :: !AsympConstraint
  , erTarget :: !OblTarget
  }
  deriving stock (Eq, Ord, Show)

-- | Look up the Kennedy scale requirement for a relative gradable adjective or adverb.
lookupGradableScale :: Text -> OblTarget -> ScaleRequirement
lookupGradableScale rawLemma target =
  let low = T.toCaseFold rawLemma
  in case Map.lookup low gradableScaleMap of
       Just mkReq -> mkReq target
       Nothing    -> defaultComputationalScale target

gradableScaleMap :: Map Text (OblTarget -> ScaleRequirement)
gradableScaleMap = Map.fromList $
  [ (w, speedReq)
  | w <- ["fast", "quick", "quickly", "rapid", "rapidly", "low-latency"]
  ]
  <>
  [ ("high-throughput", throughputReq) ]
  <>
  [ (w, smallSizeReq)
  | w <- ["compact", "compactly", "lightweight", "lightly", "tiny", "small", "minimal"]
  ]
  <>
  [ (w, largeSizeReq)
  | w <- ["large", "heavy"]
  ]
  <>
  [ (w, shortReq)
  | w <- ["short", "brief"]
  ]
  <>
  [ ("long", longReq)
  , ("scalable", scalableReq)
  , ("efficient", efficientReq)
  , ("efficiently", efficientReq)
  ]
  where
    speedReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimTime PreferLower
            :| [ ScaleAxis dimRate PreferHigher
               , ScaleAxis dimBandwidth PreferHigher
               , ScaleAxis dimFrequency PreferHigher
               ]
      , srAsymp       = AsympMaxClass ResTime AsympLinearithmic
      , srTarget      = t
      }
    throughputReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimRate PreferHigher
            :| [ ScaleAxis dimBandwidth PreferHigher
               , ScaleAxis dimCount PreferHigher
               ]
      , srAsymp       = AsympMaxClass ResTime AsympLinearithmic
      , srTarget      = t
      }
    smallSizeReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimMemory PreferLower
            :| [ ScaleAxis dimCount PreferLower
               , ScaleAxis dimOne PreferLower
               ]
      , srAsymp       = AsympMaxClass ResSpace AsympLinear
      , srTarget      = t
      }
    largeSizeReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimMemory PreferHigher
            :| [ ScaleAxis dimCount PreferHigher ]
      , srAsymp       = AsympAnyClass ResSpace
      , srTarget      = t
      }
    shortReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimTime PreferLower
            :| [ ScaleAxis dimCount PreferLower
               , ScaleAxis dimMemory PreferLower
               ]
      , srAsymp       = AsympMaxClass ResTime AsympLinearithmic
      , srTarget      = t
      }
    longReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimTime PreferHigher
            :| [ ScaleAxis dimCount PreferHigher
               , ScaleAxis dimMemory PreferHigher
               ]
      , srAsymp       = AsympAnyClass ResTime
      , srTarget      = t
      }
    scalableReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimRate PreferHigher
            :| [ ScaleAxis dimBandwidth PreferHigher
               , ScaleAxis dimCount PreferHigher
               , ScaleAxis dimTime PreferLower
               , ScaleAxis dimOne AnyPolarity
               ]
      , srAsymp       = AsympMaxClass ResUnspecified AsympLinearithmic
      , srTarget      = t
      }
    efficientReq t = ScaleRequirement
      { srBoundedness = ScaleOpen
      , srAxes        =
          ScaleAxis dimTime PreferLower
            :| [ ScaleAxis dimMemory PreferLower
               , ScaleAxis dimRate PreferHigher
               , ScaleAxis dimBandwidth PreferHigher
               , ScaleAxis dimEnergy PreferLower
               , ScaleAxis dimPower PreferLower
               , ScaleAxis dimOne AnyPolarity
               ]
      , srAsymp       = AsympMaxClass ResUnspecified AsympLinearithmic
      , srTarget      = t
      }

defaultComputationalScale :: OblTarget -> ScaleRequirement
defaultComputationalScale t = ScaleRequirement
  { srBoundedness = ScaleOpen
  , srAxes        =
      ScaleAxis dimTime PreferLower
        :| [ ScaleAxis dimMemory PreferLower
           , ScaleAxis dimRate PreferHigher
           , ScaleAxis dimBandwidth PreferHigher
           , ScaleAxis dimCount AnyPolarity
           , ScaleAxis dimOne AnyPolarity
           ]
  , srAsymp       = AsympMaxClass ResUnspecified AsympLinearithmic
  , srTarget      = t
  }

-- | Look up the multidimensional evaluative requirement for an evaluative
-- modifier (Sassoon 2013).
lookupEvaluativeRequirement :: Text -> OblTarget -> EvalRequirement
lookupEvaluativeRequirement rawLemma target =
  let low = T.toCaseFold rawLemma
  in if low `elem` faultToleranceModifiers
       then EvalRequirement
              { erDomain = EvalFaultTolerance
              , erAxes   =
                  ScaleAxis dimTime PreferLower
                    :| [ ScaleAxis dimCount AnyPolarity
                       , ScaleAxis dimRate PreferHigher
                       , ScaleAxis dimBandwidth PreferHigher
                       , ScaleAxis dimOne AnyPolarity
                       ]
              , erAsymp  = AsympMaxClass ResUnspecified AsympLinearithmic
              , erTarget = target
              }
       else EvalRequirement
              { erDomain = EvalOperationalGeneral
              , erAxes   =
                  ScaleAxis dimTime PreferLower
                    :| [ ScaleAxis dimMemory PreferLower
                       , ScaleAxis dimCount AnyPolarity
                       , ScaleAxis dimRate PreferHigher
                       , ScaleAxis dimBandwidth PreferHigher
                       , ScaleAxis dimFrequency PreferHigher
                       , ScaleAxis dimEnergy PreferLower
                       , ScaleAxis dimPower PreferLower
                       , ScaleAxis dimOne AnyPolarity
                       ]
              , erAsymp  = AsympMaxClass ResUnspecified AsympLinearithmic
              , erTarget = target
              }
  where
    faultToleranceModifiers =
      [ "robust", "robustly", "resilient", "reliable", "reliably"
      , "graceful", "gracefully", "battle-tested"
      ]

-- =============================================================================
-- 5. Explicit Error ADTs & Parsers for Units, Measures, Math, and Asymptotics
-- =============================================================================

-- | Explicit failure reasons when parsing a unit string into a 'DimVec'.
data UnitParseError
  = EmptyUnitText
  | UnknownUnitAtom !Text
  | MalformedCompoundUnit !Text
  deriving stock (Eq, Show)

renderUnitParseError :: UnitParseError -> Text
renderUnitParseError = \case
  EmptyUnitText           -> "Empty unit string"
  UnknownUnitAtom u       -> "Unknown unit atom: \"" <> u <> "\""
  MalformedCompoundUnit u -> "Malformed compound unit: \"" <> u <> "\""

-- | Explicit failure reasons when parsing a token into a quantitative or asymptotic witness.
data WitnessParseError
  = EmptyWitnessText
  | NotAMeasureToken !Text
  | InvalidNumericMagnitude !Text
  | InvalidUnitSpec !UnitParseError
  | InvalidAsymptoticExpr !Text
  deriving stock (Eq, Show)

renderWitnessParseError :: WitnessParseError -> Text
renderWitnessParseError = \case
  EmptyWitnessText          -> "Empty witness text"
  NotAMeasureToken raw      -> "Token is not a quantitative or asymptotic measure: \"" <> raw <> "\""
  InvalidNumericMagnitude s -> "Invalid numeric magnitude: \"" <> s <> "\""
  InvalidUnitSpec uErr      -> renderUnitParseError uErr
  InvalidAsymptoticExpr s   -> "Invalid asymptotic complexity expression: \"" <> s <> "\""

-- | Typed parse result for a surface measure or math token.
data ParsedMeasure
  = ParsedQuantitative !MeasureSpec
  | ParsedAsymptotic !AsympSpec
  deriving stock (Eq, Ord, Show)

-- | Atomic unit lookup table mapping canonical unit tokens to Andrew Kennedy
-- dimensions and measurement-theory scale types.
atomicUnitTable :: Map Text (DimVec, ScaleType)
atomicUnitTable = Map.fromList $
  -- Time (DimTime)
  [ (u, (dimTime, ScaleRatio))
  | u <-
      [ "ns", "us", "µs", "ms", "s", "sec", "secs", "second", "seconds"
      , "min", "mins", "minute", "minutes", "h", "hr", "hrs", "hour", "hours"
      ]
  ]
  <>
  -- Memory / Information Size (DimMemory)
  [ (u, (dimMemory, ScaleRatio))
  | u <-
      [ "b", "bit", "bits", "byte", "bytes"
      , "kb", "mb", "gb", "tb", "pb"
      , "kib", "mib", "gib", "tib"
      ]
  ]
  <>
  -- Discrete Computational Counts (DimCount)
  [ (u, (dimCount, ScaleRatio))
  | u <-
      [ "retry", "retries", "thread", "threads", "op", "ops"
      , "req", "reqs", "request", "requests", "conn", "conns", "connection", "connections"
      , "worker", "workers", "node", "nodes", "core", "cores"
      , "line", "lines", "loc", "item", "items", "entry", "entries"
      , "key", "keys", "token", "tokens", "packet", "packets"
      , "frame", "frames", "file", "files", "dep", "deps", "dependency", "dependencies"
      ]
  ]
  <>
  -- Rate (Count * Time^-1)
  [ (u, (dimRate, ScaleRatio))
  | u <- ["rps", "qps", "tps", "fps", "ips"]
  ]
  <>
  -- Bandwidth (Memory * Time^-1)
  [ (u, (dimBandwidth, ScaleRatio))
  | u <- ["bps", "kbps", "mbps", "gbps", "tbps"]
  ]
  <>
  -- Frequency (Time^-1)
  [ (u, (dimFrequency, ScaleRatio))
  | u <- ["hz", "khz", "mhz", "ghz"]
  ]
  <>
  -- Dimensionless Ratios & Multipliers (dimOne)
  [ (u, (dimOne, ScaleRatio))
  | u <- ["%", "percent", "x"]
  ]
  <>
  -- Spatial Length (DimLength)
  [ (u, (dimLength, ScaleRatio))
  | u <-
      [ "nm", "um", "mm", "cm", "m", "km"
      , "meter", "meters", "metre", "metres"
      , "kilometer", "kilometers", "kilometre", "kilometres"
      , "centimeter", "centimeters", "millimeter", "millimeters"
      , "inch", "inches", "ft", "foot", "feet", "yd", "yard", "yards"
      , "mi", "mile", "miles"
      ]
  ]
  <>
  -- Spatial Velocity (Length * Time^-1)
  [ (u, (dimVelocity, ScaleRatio))
  | u <- ["mph", "kph", "kmh"]
  ]
  <>
  -- Physical Mass (DimMass)
  [ (u, (dimMass, ScaleRatio))
  | u <-
      [ "mg", "g", "kg", "gram", "grams", "kilogram", "kilograms"
      , "oz", "ounce", "ounces", "lb", "lbs", "pound", "pounds"
      ]
  ]
  <>
  -- Temperature (DimTemperature)
  [ ("c",          (dimTemperature, ScaleInterval))
  , ("celsius",    (dimTemperature, ScaleInterval))
  , ("f",          (dimTemperature, ScaleInterval))
  , ("fahrenheit", (dimTemperature, ScaleInterval))
  , ("k",          (dimTemperature, ScaleRatio))
  , ("kelvin",     (dimTemperature, ScaleRatio))
  ]
  <>
  -- Energy (DimEnergy) & Power (Energy * Time^-1)
  [ (u, (dimEnergy, ScaleRatio))
  | u <- ["j", "kj", "joule", "joules", "wh", "kwh"]
  ]
  <>
  [ (u, (dimPower, ScaleRatio))
  | u <- ["w", "mw", "kw", "watt", "watts"]
  ]

-- | Single-letter unit symbols that require direct adjacency to digits
-- (e.g. "12m", "5g", "2x", "50w") and must not be fused across whitespace
-- from unrelated prose tokens.
ambiguousStandaloneUnits :: [Text]
ambiguousStandaloneUnits = ["b", "m", "g", "h", "c", "f", "k", "j", "w", "x"]

-- | True when a standalone word token after a numeric literal can safely be
-- fused into a measure token (e.g. "10" + "ms", "12" + "km", "500" + "MB/s").
isStandaloneMeasureUnit :: Text -> Bool
isStandaloneMeasureUnit raw =
  let low = T.toCaseFold (T.strip raw)
  in low `notElem` ambiguousStandaloneUnits
     && case parseUnitDim low of
          Right {} -> True
          Left {}  -> False

-- | Parse an atomic or slash-composed unit expression (e.g. "ms", "km", "MB/s",
-- "ops/ms", "km/h", "bytes/req") into its Andrew Kennedy 'DimVec' and 'ScaleType'.
parseUnitDim :: Text -> Either UnitParseError (DimVec, ScaleType)
parseUnitDim raw =
  let cleaned = T.toCaseFold (T.strip (T.dropWhile (== '-') (T.strip raw)))
  in if T.null cleaned
       then Left EmptyUnitText
       else case T.splitOn "/" cleaned of
         [] -> Left EmptyUnitText
         [atom] -> lookupAtom atom
         [numAtom, denAtom] -> do
           (numDim, numScale) <- lookupAtom numAtom
           (denDim, denScale) <- lookupAtom denAtom
           let combinedScale = case (numScale, denScale) of
                 (ScaleNominal, ScaleNominal)   -> ScaleNominal
                 (ScaleNominal, ScaleOrdinal)   -> ScaleNominal
                 (ScaleNominal, ScaleInterval)  -> ScaleNominal
                 (ScaleNominal, ScaleRatio)     -> ScaleNominal
                 (ScaleOrdinal, ScaleNominal)   -> ScaleNominal
                 (ScaleOrdinal, ScaleOrdinal)   -> ScaleOrdinal
                 (ScaleOrdinal, ScaleInterval)  -> ScaleOrdinal
                 (ScaleOrdinal, ScaleRatio)     -> ScaleOrdinal
                 (ScaleInterval, ScaleNominal)  -> ScaleNominal
                 (ScaleInterval, ScaleOrdinal)  -> ScaleOrdinal
                 (ScaleInterval, ScaleInterval) -> ScaleRatio
                 (ScaleInterval, ScaleRatio)    -> ScaleRatio
                 (ScaleRatio, ScaleNominal)     -> ScaleNominal
                 (ScaleRatio, ScaleOrdinal)     -> ScaleOrdinal
                 (ScaleRatio, ScaleInterval)    -> ScaleRatio
                 (ScaleRatio, ScaleRatio)       -> ScaleRatio
           Right (dimDiv numDim denDim, combinedScale)
         (firstAtom : secondAtom : thirdAtom : restAtoms) ->
           Left (MalformedCompoundUnit (T.intercalate "/" (firstAtom : secondAtom : thirdAtom : restAtoms)))
  where
    lookupAtom a =
      let trimmed = T.strip a
      in case Map.lookup trimmed atomicUnitTable of
           Just pair -> Right pair
           Nothing   -> Left (UnknownUnitAtom trimmed)

-- | HTTP status codes treated as nominal categorical identifiers ('ScaleNominal'):
-- they refine Stalnakerian fault specificity (E401) but never discharge degree scales (E304).
nominalHttpStatusCodes :: [Text]
nominalHttpStatusCodes =
  ["400", "401", "403", "404", "409", "422", "429", "500", "502", "503", "504"]

-- | Parse an asymptotic expression such as "O(1)", "O(n log n)", "O(2^n)",
-- or "O(n) time" into a structured 'AsympSpec'.
parseAsympSpec :: Text -> Either WitnessParseError AsympSpec
parseAsympSpec raw =
  let trimmed = T.strip raw
      low     = T.toCaseFold trimmed
  in if T.null low
       then Left EmptyWitnessText
       else case extractAsympBody low of
         Nothing -> Left (InvalidAsymptoticExpr raw)
         Just (body, res) ->
           Right AsympSpec
             { asClass    = classifyAsympBody body
             , asResource = res
             }
  where
    extractAsympBody s =
      let (prefixOk, afterPrefix)
            | "o(" `T.isPrefixOf` s     = (True, T.drop 2 s)
            | "theta(" `T.isPrefixOf` s = (True, T.drop 6 s)
            | "omega(" `T.isPrefixOf` s = (True, T.drop 6 s)
            | otherwise                 = (False, s)
      in if not prefixOk
           then Nothing
           else case T.breakOnEnd ")" afterPrefix of
             (withClose, trailing)
               | ")" `T.isSuffixOf` withClose ->
                   let inner = T.strip (T.dropEnd 1 withClose)
                       res   = classifyTrailingResource (T.strip trailing)
                   in if T.null inner then Nothing else Just (inner, res)
               | otherwise -> Nothing

    classifyTrailingResource tr
      | any (`T.isInfixOf` tr) ["space", "memory", "ram", "heap"] = ResSpace
      | any (`T.isInfixOf` tr) ["time", "latency", "cpu"]         = ResTime
      | otherwise                                                  = ResUnspecified

    classifyAsympBody body =
      let compact = T.filter (not . isSpace) body
      in if compact == "1" || T.all isDigit compact
           then AsympConst
           else if "!" `T.isInfixOf` compact || isExponential compact
             then AsympExp
             else if hasPolyExponent compact || ("*" `T.isInfixOf` compact && not ("log" `T.isInfixOf` compact))
               then AsympPoly
               else if "log" `T.isInfixOf` compact
                 then if hasLinearFactorWithLog compact
                        then AsympLinearithmic
                        else AsympLog
                 else if compact `elem` ["n", "m", "k", "v", "e", "n+m", "m+n", "v+e", "e+v"]
                   then AsympLinear
                   else AsympOther

    isExponential c =
      any (`T.isInfixOf` c) ["2^", "3^", "c^n", "b^n", "k^n", "e^n", "^n", "^m"]
      && not ("n^" `T.isInfixOf` c)

    hasPolyExponent c =
      any (`T.isInfixOf` c) ["n^2", "n^3", "n^4", "n^k", "n^d", "m^2", "v^2", "n**2", "n**3"]

    hasLinearFactorWithLog c =
      "nlog" `T.isPrefixOf` c
      || "n*log" `T.isPrefixOf` c
      || "mlog" `T.isPrefixOf` c
      || "m*log" `T.isPrefixOf` c
      || "klog" `T.isPrefixOf` c
      || "logn*n" `T.isInfixOf` c

-- | Parse a prose measure token ("<10ms", "> 10s", "64 bytes", "64-byte",
-- "12km", "500 MB/s", "O(n log n)", "404") into a typed 'ParsedMeasure'.
parseMeasureToken :: Text -> Either WitnessParseError ParsedMeasure
parseMeasureToken raw =
  let trimmed = T.strip raw
      low     = T.toCaseFold trimmed
  in if T.null low
       then Left EmptyWitnessText
       else if "o(" `T.isPrefixOf` low && ")" `T.isSuffixOf` low
         then ParsedAsymptotic <$> parseAsympSpec trimmed
         else if low `elem` nominalHttpStatusCodes
           then Right (ParsedQuantitative (MeasureSpec dimOne ScaleNominal BoundExact))
           else parseQuantitativeExpr low

parseQuantitativeExpr :: Text -> Either WitnessParseError ParsedMeasure
parseQuantitativeExpr low =
  let (boundDir, rest) = stripBoundPrefix low
      strippedRest     = T.strip rest
      (numPart, rawUnit) = T.span (\c -> isDigit c || c == '.') strippedRest
      unitPart         = T.strip (T.dropWhile (\c -> isSpace c || c == '-') rawUnit)
  in if not (isValidUnsignedNumber numPart)
       then Left (NotAMeasureToken low)
       else if T.null unitPart
         then case boundDir of
           BoundExact -> Left (NotAMeasureToken low)
           BoundUpper -> Right (ParsedQuantitative (MeasureSpec dimOne ScaleRatio BoundUpper))
           BoundLower -> Right (ParsedQuantitative (MeasureSpec dimOne ScaleRatio BoundLower))
         else case parseUnitDim unitPart of
           Right (dv, st) -> Right (ParsedQuantitative (MeasureSpec dv st boundDir))
           Left uErr      -> Left (InvalidUnitSpec uErr)

-- | Parse an inline TeX math span (e.g. "$< 5\\text{ms}$", "$\\mathcal{O}(n \\log n)$",
-- "$\\le 64\\,\\text{KB}$", "$n = 15$") into a typed 'ParsedMeasure'.
parseMathMeasure :: Text -> Either WitnessParseError ParsedMeasure
parseMathMeasure raw =
  let normalized = normalizeLatex raw
  in if T.null normalized
       then Left EmptyWitnessText
       else case parseMeasureToken normalized of
         Right pm -> Right pm
         Left err ->
           if T.any isDigit normalized && T.any (`elem` ("=<>" :: String)) normalized
             then parseCodeValuationMeasure normalized
             else Left (combineMathErr err)
  where
    combineMathErr = \case
      EmptyWitnessText         -> EmptyWitnessText
      InvalidUnitSpec uErr     -> InvalidUnitSpec uErr
      InvalidAsymptoticExpr s  -> InvalidAsymptoticExpr s
      InvalidNumericMagnitude s -> InvalidNumericMagnitude s
      NotAMeasureToken {}      -> NotAMeasureToken raw

    normalizeLatex :: Text -> Text
    normalizeLatex =
      T.strip
        . replaceSeq
            [ ("\\mathcal{O}", "O")
            , ("\\mathrm{O}", "O")
            , ("\\Theta", "theta")
            , ("\\Omega", "omega")
            , ("\\leq", "<=")
            , ("\\le", "<=")
            , ("\\geq", ">=")
            , ("\\ge", ">=")
            , ("\\lt", "<")
            , ("\\gt", ">")
            , ("\\approx", "~")
            , ("\\sim", "~")
            , ("\\cdot", "*")
            , ("\\times", "*")
            , ("\\log", "log")
            , ("\\text{", "")
            , ("\\mathrm{", "")
            , ("\\mathsf{", "")
            , ("\\operatorname{", "")
            , ("\\,", " ")
            , ("\\:", " ")
            , ("\\ ", " ")
            , ("\\%", "%")
            , ("$", "")
            , ("{", "")
            , ("}", "")
            ]

    replaceSeq :: [(Text, Text)] -> Text -> Text
    replaceSeq pairs txt = foldl' (\acc (pat, rep) -> T.replace pat rep acc) txt pairs

-- | Parse a numeric inline-code valuation or inequality such as @`n=15`@,
-- @`k <= 4`@, @`timeout < 5ms`@, or @`O(1)`@.
parseCodeValuationMeasure :: Text -> Either WitnessParseError ParsedMeasure
parseCodeValuationMeasure raw =
  let trimmed = T.strip raw
      low     = T.toCaseFold trimmed
  in if "o(" `T.isPrefixOf` low && ")" `T.isSuffixOf` low
       then ParsedAsymptotic <$> parseAsympSpec trimmed
       else case parseMeasureToken trimmed of
         Right pm -> Right pm
         Left {}  -> parseRhsValuation low
  where
    parseRhsValuation s =
      case splitRelation s of
        Nothing -> Left (NotAMeasureToken raw)
        Just (dir, rhs) ->
          let rhsTrim = T.strip rhs
          in case parseMeasureToken rhsTrim of
               Right (ParsedQuantitative spec) ->
                 Right (ParsedQuantitative (spec { msBound = combineValBound dir (msBound spec) }))
               Right (ParsedAsymptotic aSpec) ->
                 Right (ParsedAsymptotic aSpec)
               Left {} ->
                 if T.any isDigit rhsTrim
                   then Right (ParsedQuantitative (MeasureSpec dimOne ScaleRatio dir))
                   else Left (NotAMeasureToken raw)

    combineValBound outer inner = case inner of
      BoundExact -> outer
      BoundUpper -> BoundUpper
      BoundLower -> BoundLower

    splitRelation s
      | "<=" `T.isInfixOf` s = Just (BoundUpper, snd (T.breakOnEnd "<=" s))
      | ">=" `T.isInfixOf` s = Just (BoundLower, snd (T.breakOnEnd ">=" s))
      | "<"  `T.isInfixOf` s = Just (BoundUpper, snd (T.breakOnEnd "<" s))
      | ">"  `T.isInfixOf` s = Just (BoundLower, snd (T.breakOnEnd ">" s))
      | "="  `T.isInfixOf` s = Just (BoundExact, snd (T.breakOnEnd "=" s))
      | otherwise            = Nothing

stripBoundPrefix :: Text -> (BoundDir, Text)
stripBoundPrefix s
  | "<=" `T.isPrefixOf` s = (BoundUpper, T.drop 2 s)
  | ">=" `T.isPrefixOf` s = (BoundLower, T.drop 2 s)
  | "<"  `T.isPrefixOf` s = (BoundUpper, T.drop 1 s)
  | ">"  `T.isPrefixOf` s = (BoundLower, T.drop 1 s)
  | "~"  `T.isPrefixOf` s = (BoundExact, T.drop 1 s)
  | otherwise             = (BoundExact, s)

isValidUnsignedNumber :: Text -> Bool
isValidUnsignedNumber s =
  not (T.null s)
  && T.any isDigit s
  && T.all (\c -> isDigit c || c == '.') s
  && not ("." `T.isPrefixOf` s)
  && not ("." `T.isSuffixOf` s)
  && T.count "." s <= 1
