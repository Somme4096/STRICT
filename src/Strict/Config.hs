{-# LANGUAGE NamedFieldPuns #-}

-- | Unified allowlist/denylist configuration, section-aware TOML manifest
-- parser (`strict.toml`), rule-policy resolution, glob matching, and
-- starter configuration scaffolding.
module Strict.Config
  ( LintLevel (..)
  , renderLintLevel
  , LintLevelParseError (..)
  , renderLintLevelParseError
  , parseLintLevel
  , RuleProfile (..)
  , renderRuleProfile
  , RuleProfileParseError (..)
  , renderRuleProfileParseError
  , parseRuleProfile
  , LintLevelOverride (..)
  , RuleSelection (..)
  , RuleAction (..)
  , RulePolicy (..)
  , defaultRulePolicy
  , effectiveLintLevel
  , effectiveRuleAction
  , isRuleForbidden
  , applyRulePolicy
  , mergeRuleCLI
  , setRuleLevel
  , LexiconPolicy (..)
  , emptyLexiconPolicy
  , LatexMacroRole (..)
  , LatexPolicy (..)
  , emptyLatexPolicy
  , normalizeLatexName
  , FilePolicy (..)
  , defaultFilePolicy
  , HarvestPolicy (..)
  , defaultHarvestPolicy
  , SectionPolicy (..)
  , emptySectionPolicy
  , ThresholdConfig (..)
  , defaultThresholdConfig
  , StrictConfig (..)
  , defaultStrictConfig
  , TomlSection (..)
  , renderTomlSection
  , ConfigErrorReason (..)
  , ConfigParseError (..)
  , renderConfigParseError
  , EscapeState (..)
  , TomlQuoteState (..)
  , stepTomlQuoteState
  , StmtCollectState (..)
  , stripCommentOutsideQuotes
  , parseStrictConfig
  , matchGlob
  , DiscoveryError (..)
  , renderDiscoveryError
  , discoverTargetFiles
  , scaffoldStrictToml
  ) where

import Control.Exception (IOException, displayException, try)
import Data.Char (isAlphaNum, isSpace)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Semantics.Sort
  ( OntoSort (..)
  , SortParseError (..)
  , parseOntoSort
  , renderSortParseError
  )
import Strict.Types.Span
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (makeRelative, takeFileName, (</>))
import Text.Read (readMaybe)

-- | Enforcement level for a lint rule.
data LintLevel
  = LevelAllow  -- ^ Suppress rule unless overridden by a higher-precedence policy
  | LevelInfo   -- ^ Report as informational notice (exit 0 even with --deny-warnings)
  | LevelWarn   -- ^ Report as warning (exit 0 unless --deny-warnings)
  | LevelDeny   -- ^ Report as error (exit 1)
  | LevelForbid -- ^ Report as error and CANNOT be suppressed inline or weakened
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderLintLevel :: LintLevel -> Text
renderLintLevel = \case
  LevelAllow  -> "allow"
  LevelInfo   -> "info"
  LevelWarn   -> "warn"
  LevelDeny   -> "deny"
  LevelForbid -> "forbid"

-- | Validation failure when parsing a 'LintLevel'.
newtype LintLevelParseError = UnknownLintLevel Text
  deriving stock (Eq, Show)

-- | Render a 'LintLevelParseError' into human-readable text.
renderLintLevelParseError :: LintLevelParseError -> Text
renderLintLevelParseError = \case
  UnknownLintLevel raw ->
    "Unknown lint level: \"" <> raw <> "\" (expected allow|info|warn|deny|forbid)"

lintLevelMap :: Map Text LintLevel
lintLevelMap = Map.fromList
  [ ("allow", LevelAllow)
  , ("off", LevelAllow)
  , ("info", LevelInfo)
  , ("notice", LevelInfo)
  , ("warn", LevelWarn)
  , ("deny", LevelDeny)
  , ("error", LevelDeny)
  , ("forbid", LevelForbid)
  ]

parseLintLevel :: Text -> Either LintLevelParseError LintLevel
parseLintLevel raw =
  let stripped = T.strip raw
  in case Map.lookup (T.toCaseFold stripped) lintLevelMap of
       Just lvl -> Right lvl
       Nothing  -> Left (UnknownLintLevel stripped)

-- | Baseline rule profile determining default enforcement across stability tiers.
data RuleProfile
  = ProfileStrict
  | ProfileStandard
  | ProfileRelaxed
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderRuleProfile :: RuleProfile -> Text
renderRuleProfile = \case
  ProfileStrict   -> "strict"
  ProfileStandard -> "standard"
  ProfileRelaxed  -> "relaxed"

-- | Validation failure when parsing a 'RuleProfile'.
newtype RuleProfileParseError = UnknownRuleProfile Text
  deriving stock (Eq, Show)

-- | Render a 'RuleProfileParseError' into human-readable text.
renderRuleProfileParseError :: RuleProfileParseError -> Text
renderRuleProfileParseError = \case
  UnknownRuleProfile raw ->
    "Unknown rule profile: \"" <> raw <> "\" (expected strict|standard|relaxed)"

ruleProfileMap :: Map Text RuleProfile
ruleProfileMap = Map.fromList
  [ (T.toCaseFold (renderRuleProfile p), p)
  | p <- [minBound .. maxBound]
  ]

parseRuleProfile :: Text -> Either RuleProfileParseError RuleProfile
parseRuleProfile raw =
  let stripped = T.strip raw
  in case Map.lookup (T.toCaseFold stripped) ruleProfileMap of
       Just prof -> Right prof
       Nothing   -> Left (UnknownRuleProfile stripped)

data LintLevelOverride = LintLevelOverride
  { lloSelector :: !Text
  , lloLevel    :: !LintLevel
  }
  deriving stock (Eq, Show)

-- | Allowlist filter state for active lint rules.
data RuleSelection
  = SelectAll
  | SelectOnly !(Set LintCode)
  deriving stock (Eq, Show)

-- | Concrete emission action determined for a rule under 'RulePolicy'.
data RuleAction
  = SuppressRule
  | EmitWithSeverity !Severity
  deriving stock (Eq, Show)

-- | Rule-level allowlist/denylist policy.
data RulePolicy = RulePolicy
  { rpProfile      :: !RuleProfile
  , rpSelect       :: !RuleSelection
    -- ^ Allowlist-only mode: if 'SelectOnly s', rules not in s become LevelAllow unless forbidden
  , rpLevels       :: !(Map LintCode LintLevel)
  , rpDenyWarnings :: !Bool
  }
  deriving stock (Eq, Show)

defaultRulePolicy :: RulePolicy
defaultRulePolicy = RulePolicy
  { rpProfile      = ProfileStandard
  , rpSelect       = SelectAll
  , rpLevels       = Map.empty
  , rpDenyWarnings = False
  }

-- | Set a rule level while preserving 'LevelForbid' monotonicity (a forbidden
-- rule cannot be downgraded by a weaker subsequent level).
setRuleLevel :: LintCode -> LintLevel -> Map LintCode LintLevel -> Map LintCode LintLevel
setRuleLevel =
  Map.insertWith $ \new old -> case old of
    LevelForbid -> LevelForbid
    LevelAllow  -> new
    LevelInfo   -> new
    LevelWarn   -> new
    LevelDeny   -> new

-- | Compute effective enforcement level for a rule under 'RulePolicy'.
effectiveLintLevel :: RulePolicy -> LintCode -> LintLevel
effectiveLintLevel RulePolicy { rpProfile, rpSelect, rpLevels, rpDenyWarnings } code =
  let mExplicit = Map.lookup code rpLevels
      selected = case rpSelect of
        SelectAll       -> True
        SelectOnly keep -> Set.member code keep
      promoteWarn lvl = case lvl of
        LevelWarn
          | rpDenyWarnings -> LevelDeny
          | otherwise      -> LevelWarn
        LevelAllow  -> LevelAllow
        LevelInfo   -> LevelInfo
        LevelDeny   -> LevelDeny
        LevelForbid -> LevelForbid
  in case mExplicit of
       Just LevelForbid -> LevelForbid
       Just explicitLvl ->
         if selected
           then promoteWarn explicitLvl
           else LevelAllow
       Nothing ->
         if not selected
           then LevelAllow
           else
             let base = case (rpProfile, lintStability code, lintDefaultSeverity code) of
                   (ProfileRelaxed,  StabilityHeuristic, SevError)   -> LevelAllow
                   (ProfileRelaxed,  StabilityHeuristic, SevWarning) -> LevelAllow
                   (ProfileRelaxed,  StabilityHeuristic, SevInfo)    -> LevelAllow
                   (ProfileRelaxed,  StabilityCore,      SevError)   -> LevelDeny
                   (ProfileRelaxed,  StabilityCore,      SevWarning) -> LevelWarn
                   (ProfileRelaxed,  StabilityCore,      SevInfo)    -> LevelInfo
                   (ProfileRelaxed,  StabilityStandard,  SevError)   -> LevelDeny
                   (ProfileRelaxed,  StabilityStandard,  SevWarning) -> LevelWarn
                   (ProfileRelaxed,  StabilityStandard,  SevInfo)    -> LevelInfo
                   (ProfileStandard, StabilityCore,      SevError)   -> LevelDeny
                   (ProfileStandard, StabilityCore,      SevWarning) -> LevelWarn
                   (ProfileStandard, StabilityCore,      SevInfo)    -> LevelInfo
                   (ProfileStandard, StabilityStandard,  SevError)   -> LevelDeny
                   (ProfileStandard, StabilityStandard,  SevWarning) -> LevelWarn
                   (ProfileStandard, StabilityStandard,  SevInfo)    -> LevelInfo
                   (ProfileStandard, StabilityHeuristic, SevError)   -> LevelDeny
                   (ProfileStandard, StabilityHeuristic, SevWarning) -> LevelWarn
                   (ProfileStandard, StabilityHeuristic, SevInfo)    -> LevelInfo
                   (ProfileStrict,   StabilityStandard,  SevError)   -> LevelDeny
                   (ProfileStrict,   StabilityStandard,  SevWarning) -> LevelDeny
                   (ProfileStrict,   StabilityStandard,  SevInfo)    -> LevelWarn
                   (ProfileStrict,   StabilityCore,      SevError)   -> LevelDeny
                   (ProfileStrict,   StabilityCore,      SevWarning) -> LevelWarn
                   (ProfileStrict,   StabilityCore,      SevInfo)    -> LevelWarn
                   (ProfileStrict,   StabilityHeuristic, SevError)   -> LevelDeny
                   (ProfileStrict,   StabilityHeuristic, SevWarning) -> LevelWarn
                   (ProfileStrict,   StabilityHeuristic, SevInfo)    -> LevelWarn
             in promoteWarn base

-- | Determine whether a rule should be suppressed or emitted with an adjusted 'Severity'.
effectiveRuleAction :: RulePolicy -> LintCode -> RuleAction
effectiveRuleAction rp code = case effectiveLintLevel rp code of
  LevelAllow  -> SuppressRule
  LevelInfo   -> EmitWithSeverity SevInfo
  LevelWarn   -> EmitWithSeverity SevWarning
  LevelDeny   -> EmitWithSeverity SevError
  LevelForbid -> EmitWithSeverity SevError

isRuleForbidden :: RulePolicy -> LintCode -> Bool
isRuleForbidden rp code = effectiveLintLevel rp code == LevelForbid

-- | Apply rule severity filtering and promotion/demotion to diagnostics.
applyRulePolicy :: RulePolicy -> [Diagnostic] -> [Diagnostic]
applyRulePolicy rp = mapMaybe applyOne
  where
    applyOne d = case effectiveRuleAction rp (diagCode d) of
      SuppressRule         -> Nothing
      EmitWithSeverity sev -> Just (d { diagSeverity = sev })

-- | Merge ordered CLI rule overrides onto an existing 'RulePolicy'.
mergeRuleCLI :: [LintLevelOverride] -> RulePolicy -> Either LintSelectorError RulePolicy
mergeRuleCLI [] rp = Right rp
mergeRuleCLI (LintLevelOverride { lloSelector, lloLevel } : rest) rp = do
  codesNE <- parseLintSelector lloSelector
  let levels' = foldr (`setRuleLevel` lloLevel) (rpLevels rp) (NE.toList codesNE)
  mergeRuleCLI rest (rp { rpLevels = levels' })

-- | Lexical allowlists and denylists customizing metaphors, modifiers, idioms,
-- object-language atoms, and anthropomorphic verbs.
data LexiconPolicy = LexiconPolicy
  { lpAllowMetaphors           :: !(Set Text)
  , lpDenyTerms                :: !(Set Text)
  , lpAllowModifiers           :: !(Set Text)
  , lpDenyEvaluatives          :: !(Set Text)
  , lpDenyVeridicals           :: !(Set Text)
  , lpAllowIdioms              :: !(Set (Text, Text))
  , lpAllowCodeAtoms           :: !(Set Text)
  , lpDenyAnthropomorphicVerbs :: !(Set Text)
  }
  deriving stock (Eq, Show)

emptyLexiconPolicy :: LexiconPolicy
emptyLexiconPolicy = LexiconPolicy
  { lpAllowMetaphors           = Set.empty
  , lpDenyTerms                = Set.empty
  , lpAllowModifiers           = Set.empty
  , lpDenyEvaluatives          = Set.empty
  , lpDenyVeridicals           = Set.empty
  , lpAllowIdioms              = Set.empty
  , lpAllowCodeAtoms           = Set.empty
  , lpDenyAnthropomorphicVerbs = Set.empty
  }

-- | Semantic role assigned to a custom LaTeX macro declared under `[latex]`.
data LatexMacroRole
  = MacroCode              -- ^ Inline code wrapper (`\code{HttpRouter}`)
  | MacroFocus             -- ^ Roothian focus wrapper (`\term{router}`)
  | MacroProse             -- ^ Transparent prose wrapper (`\enquote{...}`)
  | MacroNominal           -- ^ Declared nominal macro atom (`\sysname`)
  | MacroParentheticalCite -- ^ Parenthetical citation macro (`\mycite{key}`)
  | MacroTextualCite       -- ^ Textual author citation macro (`\mycitet{key}`)
  | MacroCrossRef          -- ^ Cross-reference macro (`\myref{sec:arch}`)
  | MacroIgnore            -- ^ Elided command and arguments (`\todo{...}`)
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Custom LaTeX macro and environment classifications parsed from `[latex]` in `strict.toml`.
data LatexPolicy = LatexPolicy
  { lxpMacros             :: !(Map Text LatexMacroRole)
  , lxpProseEnvironments  :: !(Set Text)
  , lxpIgnoreEnvironments :: !(Set Text)
  }
  deriving stock (Eq, Show)

emptyLatexPolicy :: LatexPolicy
emptyLatexPolicy = LatexPolicy
  { lxpMacros             = Map.empty
  , lxpProseEnvironments  = Set.empty
  , lxpIgnoreEnvironments = Set.empty
  }

-- | Normalize a user-supplied LaTeX macro or environment name by trimming
-- whitespace and stripping at most one leading backslash while rejecting empty
-- or whitespace-containing names.
normalizeLatexName :: Text -> Either ConfigErrorReason Text
normalizeLatexName raw =
  let trimmed = T.strip raw
      stripped = case T.stripPrefix "\\" trimmed of
        Just rest -> rest
        Nothing   -> trimmed
  in if T.null stripped || T.any isSpace stripped
       then Left (ErrMalformedLatexName raw)
       else Right stripped

-- | Path glob allowlist and denylist for Markdown and LaTeX discovery.
-- Denylist ('fpExclude') always takes precedence over allowlist ('fpInclude').
data FilePolicy = FilePolicy
  { fpInclude :: ![Text]
  , fpExclude :: ![Text]
  }
  deriving stock (Eq, Show)

defaultFilePolicy :: FilePolicy
defaultFilePolicy = FilePolicy
  { fpInclude = ["**/*.md", "**/*.markdown", "**/*.tex", "**/*.latex"]
  , fpExclude =
      [ ".git/**"
      , "node_modules/**"
      , "dist-newstyle/**"
      , "target/**"
      , ".stack-work/**"
      , "vendor/**"
      , "CHANGELOG.md"
      ]
  }

-- | Path filtering for the repository symbol harvester.
data HarvestPolicy = HarvestPolicy
  { hpIncludeDirs :: ![FilePath]
  , hpExcludeDirs :: ![FilePath]
  }
  deriving stock (Eq, Show)

defaultHarvestPolicy :: HarvestPolicy
defaultHarvestPolicy = HarvestPolicy
  { hpIncludeDirs = []
  , hpExcludeDirs = []
  }

-- | Section-level heading allowlist/denylist overrides.
data SectionPolicy = SectionPolicy
  { spIgnoreHeadings      :: !(Set Text)
  , spNegativeQudHeadings :: !(Set Text)
  }
  deriving stock (Eq, Show)

emptySectionPolicy :: SectionPolicy
emptySectionPolicy = SectionPolicy
  { spIgnoreHeadings      = Set.empty
  , spNegativeQudHeadings = Set.empty
  }

-- | Tunable numeric thresholds for heuristic structural and MLF checks.
data ThresholdConfig = ThresholdConfig
  { tcMlfMaxIslands      :: !Int
  , tcMlfMinCodePct      :: !Int
  , tcJaccardOverlap     :: !Double
  , tcJsdOverlap         :: !Double
  , tcGiniImbalance      :: !Double
  , tcShannonImbalance   :: !Double
  , tcDilutionMinTokens  :: !Int
  , tcDilutionMinRatio   :: !Double
  }
  deriving stock (Eq, Show)

defaultThresholdConfig :: ThresholdConfig
defaultThresholdConfig = ThresholdConfig
  { tcMlfMaxIslands     = 5
  , tcMlfMinCodePct     = 35
  , tcJaccardOverlap    = 0.42
  , tcJsdOverlap        = 0.25
  , tcGiniImbalance     = 0.50
  , tcShannonImbalance  = 0.58
  , tcDilutionMinTokens = 40
  , tcDilutionMinRatio  = 0.025
  }

-- | Complete project configuration parsed from `strict.toml` and overlaid by CLI flags.
data StrictConfig = StrictConfig
  { scTerms      :: ![(Text, OntoSort)]
  , scRules      :: !RulePolicy
  , scLexicon    :: !LexiconPolicy
  , scLatex      :: !LatexPolicy
  , scFiles      :: !FilePolicy
  , scHarvest    :: !HarvestPolicy
  , scSections   :: !SectionPolicy
  , scThresholds :: !ThresholdConfig
  , scSourcePath :: !(Maybe FilePath)
  }
  deriving stock (Eq, Show)

defaultStrictConfig :: StrictConfig
defaultStrictConfig = StrictConfig
  { scTerms      = []
  , scRules      = defaultRulePolicy
  , scLexicon    = emptyLexiconPolicy
  , scLatex      = emptyLatexPolicy
  , scFiles      = defaultFilePolicy
  , scHarvest    = defaultHarvestPolicy
  , scSections   = emptySectionPolicy
  , scThresholds = defaultThresholdConfig
  , scSourcePath = Nothing
  }

-- | Known top-level TOML sections in `strict.toml`.
data TomlSection
  = SecTerms
  | SecRules
  | SecLexicon
  | SecLatex
  | SecFiles
  | SecHarvest
  | SecSections
  | SecThresholds
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Render a 'TomlSection' to its canonical TOML header name.
renderTomlSection :: TomlSection -> Text
renderTomlSection = \case
  SecTerms      -> "terms"
  SecRules      -> "rules"
  SecLexicon    -> "lexicon"
  SecLatex      -> "latex"
  SecFiles      -> "files"
  SecHarvest    -> "harvest"
  SecSections   -> "sections"
  SecThresholds -> "thresholds"

tomlSectionMap :: Map Text TomlSection
tomlSectionMap = Map.fromList
  [ (renderTomlSection sec, sec)
  | sec <- [minBound .. maxBound]
  ]

-- | Specific structural, lexical, or schema error inside `strict.toml`.
data ConfigErrorReason
  = ErrUnknownSection !Text
  | ErrMalformedSectionHeader
  | ErrUnterminatedArray !Text
  | ErrUnterminatedQuote
  | ErrMissingEquals !Text
  | ErrEmptyKey
  | ErrEmptyValue !Text
  | ErrUnknownKey !TomlSection !Text
  | ErrInvalidBool !Text
  | ErrInvalidInt !Text
  | ErrInvalidDouble !Text
  | ErrOutOfRange !Text !Text
  | ErrExpectedString !Text
  | ErrExpectedArray !Text
  | ErrMalformedIdiom !Text
  | ErrMalformedLatexName !Text
  | ErrLintSelector !LintSelectorError
  | ErrLintLevel !LintLevelParseError
  | ErrRuleProfile !RuleProfileParseError
  | ErrUnknownSort !SortParseError
  deriving stock (Eq, Show)

-- | Located parse error for `strict.toml`.
data ConfigParseError = ConfigParseError
  { cpeFile   :: !FilePath
  , cpeLine   :: !Int
  , cpeReason :: !ConfigErrorReason
  }
  deriving stock (Eq, Show)

-- | Render a 'ConfigParseError' into human-readable text.
renderConfigParseError :: ConfigParseError -> Text
renderConfigParseError ConfigParseError { cpeFile, cpeLine, cpeReason } =
  T.pack cpeFile <> ":" <> T.pack (show cpeLine) <> ": " <> renderReason cpeReason
  where
    renderReason = \case
      ErrUnknownSection sec ->
        "Unknown [section] \"" <> sec <> "\""
      ErrMalformedSectionHeader ->
        "Malformed section header (missing closing ']')"
      ErrUnterminatedArray txt ->
        "Unterminated array starting on line " <> T.pack (show cpeLine) <> ": " <> txt
      ErrUnterminatedQuote ->
        "Unterminated quote in TOML value"
      ErrMissingEquals stmt ->
        "Expected `key = value`, got: " <> stmt
      ErrEmptyKey ->
        "Empty TOML key"
      ErrEmptyValue k ->
        "Empty value for key \"" <> k <> "\""
      ErrUnknownKey sec k ->
        "Unknown key in [" <> renderTomlSection sec <> "]: \"" <> k <> "\""
      ErrInvalidBool raw ->
        "Expected boolean true/false, got: " <> raw
      ErrInvalidInt raw ->
        "Expected integer, got: " <> raw
      ErrInvalidDouble raw ->
        "Expected number, got: " <> raw
      ErrOutOfRange nm constraint ->
        nm <> " " <> constraint
      ErrExpectedString raw ->
        "Expected quoted string, got: " <> raw
      ErrExpectedArray raw ->
        "Expected array [...], got: " <> raw
      ErrMalformedIdiom txt ->
        "allow_idioms entries must be \"<modifier> <head>\", got: \"" <> txt <> "\""
      ErrMalformedLatexName txt ->
        "[latex] macro and environment names must be non-empty single tokens, got: \"" <> txt <> "\""
      ErrLintSelector selErr ->
        renderLintSelectorError selErr
      ErrLintLevel lvlErr ->
        renderLintLevelParseError lvlErr
      ErrRuleProfile profErr ->
        renderRuleProfileParseError profErr
      ErrUnknownSort sortErr ->
        renderSortParseError sortErr

-- | Backslash escape state inside a TOML double-quoted string.
data EscapeState
  = Unescaped
  | Escaped
  deriving stock (Eq, Show)

-- | Quote/escape lexer state for TOML line scanning.
data TomlQuoteState
  = OutsideQuotes
  | InSingleQuote
  | InDoubleQuote !EscapeState
  deriving stock (Eq, Show)

-- | Deterministic transition function for 'TomlQuoteState'.
stepTomlQuoteState :: TomlQuoteState -> Char -> TomlQuoteState
stepTomlQuoteState st c = case st of
  OutsideQuotes
    | c == '"'  -> InDoubleQuote Unescaped
    | c == '\'' -> InSingleQuote
    | otherwise -> OutsideQuotes
  InSingleQuote
    | c == '\'' -> OutsideQuotes
    | otherwise -> InSingleQuote
  InDoubleQuote Escaped ->
    InDoubleQuote Unescaped
  InDoubleQuote Unescaped
    | c == '\\' -> InDoubleQuote Escaped
    | c == '"'  -> OutsideQuotes
    | otherwise -> InDoubleQuote Unescaped

-- | Statement accumulation phase for multi-line TOML arrays.
data StmtCollectState
  = ScanNewStmt
  | AccumulatingArray !Int !(NonEmpty Text)
  deriving stock (Eq, Show)

data ScanStep acc done
  = ScanContinue !acc
  | ScanStop !done
  deriving stock (Eq, Show)

data EqBreakResult
  = EqFound !Text !Text
  | NoEqFound
  | EqUnclosedQuote
  deriving stock (Eq, Show)

scanWithQuoteState
  :: (acc -> Char -> ScanStep acc done)
  -> (acc -> Char -> acc)
  -> (acc -> TomlQuoteState -> Either ConfigErrorReason done)
  -> acc
  -> Text
  -> Either ConfigErrorReason done
scanWithQuoteState onOutside onInside onEol initAcc =
  go OutsideQuotes initAcc . T.unpack
  where
    go st acc [] = onEol acc st
    go st acc (c : cs) = case st of
      OutsideQuotes -> case onOutside acc c of
        ScanStop done     -> Right done
        ScanContinue acc' -> go (stepTomlQuoteState st c) acc' cs
      InSingleQuote ->
        go (stepTomlQuoteState st c) (onInside acc c) cs
      InDoubleQuote {} ->
        go (stepTomlQuoteState st c) (onInside acc c) cs

data RuleConfigKey
  = RKProfile
  | RKDenyWarnings
  | RKSelect
  | RKAllow
  | RKInfo
  | RKWarn
  | RKDeny
  | RKForbid
  deriving stock (Eq, Ord, Show)

ruleConfigKeyMap :: Map Text RuleConfigKey
ruleConfigKeyMap = Map.fromList
  [ ("profile",       RKProfile)
  , ("deny_warnings", RKDenyWarnings)
  , ("select",        RKSelect)
  , ("allow",         RKAllow)
  , ("info",          RKInfo)
  , ("warn",          RKWarn)
  , ("deny",          RKDeny)
  , ("forbid",        RKForbid)
  ]

-- | Section-aware TOML parser supporting `[terms]`, `[rules]`, `[lexicon]`,
-- `[files]`, `[harvest]`, `[sections]`, and `[thresholds]`, quoted `#`, and
-- multi-line string arrays. Fails loudly on schema/type/selector typos.
parseStrictConfig :: FilePath -> Text -> Either ConfigParseError StrictConfig
parseStrictConfig fp content = do
  let numbered = zip [1 :: Int ..] (T.lines content)
  stmts <- collectStatements numbered
  foldMStatements (defaultStrictConfig { scSourcePath = Just fp }) SecTerms stmts
  where
    mkErr :: Int -> ConfigErrorReason -> ConfigParseError
    mkErr ln reason = ConfigParseError
      { cpeFile   = fp
      , cpeLine   = ln
      , cpeReason = reason
      }

    liftReason :: Int -> Either ConfigErrorReason a -> Either ConfigParseError a
    liftReason ln = either (Left . mkErr ln) Right

    foldMStatements
      :: StrictConfig
      -> TomlSection
      -> [(Int, Text)]
      -> Either ConfigParseError StrictConfig
    foldMStatements cfg curSec stmts = case stmts of
      [] -> Right cfg
      ((ln, stmt) : rest)
        | "[" `T.isPrefixOf` stmt ->
            if "]" `T.isSuffixOf` stmt
              then
                let secTxt = T.toCaseFold (T.strip (T.drop 1 (T.dropEnd 1 stmt)))
                in case Map.lookup secTxt tomlSectionMap of
                     Just sec -> foldMStatements cfg sec rest
                     Nothing  -> Left (mkErr ln (ErrUnknownSection secTxt))
              else Left (mkErr ln ErrMalformedSectionHeader)
        | otherwise -> do
            (rawKey, rawVal) <- splitKeyVal ln stmt
            cfg' <- applyKeyVal ln curSec rawKey rawVal cfg
            foldMStatements cfg' curSec rest

    collectStatements :: [(Int, Text)] -> Either ConfigParseError [(Int, Text)]
    collectStatements = go ScanNewStmt
      where
        go :: StmtCollectState -> [(Int, Text)] -> Either ConfigParseError [(Int, Text)]
        go ScanNewStmt [] = Right []
        go (AccumulatingArray startLn accNE) [] =
          Left (mkErr startLn (ErrUnterminatedArray (T.unwords (reverse (NE.toList accNE)))))
        go ScanNewStmt ((ln, rawLine) : rest) =
          let line = T.strip (stripCommentOutsideQuotes rawLine)
          in if T.null line
               then go ScanNewStmt rest
               else do
                 needsCont <- needsArrayContinuation ln line
                 if needsCont
                   then go (AccumulatingArray ln (line :| [])) rest
                   else ((ln, line) :) <$> go ScanNewStmt rest
        go (AccumulatingArray startLn accNE) ((ln, rawLine) : rest) =
          let line = T.strip (stripCommentOutsideQuotes rawLine)
          in if T.null line
               then go (AccumulatingArray startLn accNE) rest
               else do
                 let accNE' = NE.cons line accNE
                     joined = T.unwords (reverse (NE.toList accNE'))
                 depth <- liftReason ln (bracketBalance joined)
                 if depth <= 0
                   then ((startLn, joined) :) <$> go ScanNewStmt rest
                   else go (AccumulatingArray startLn accNE') rest

    needsArrayContinuation :: Int -> Text -> Either ConfigParseError Bool
    needsArrayContinuation ln s = case breakEqOutsideQuotes s of
      NoEqFound       -> Right False
      EqUnclosedQuote -> Left (mkErr ln ErrUnterminatedQuote)
      EqFound _lhs rawRhs ->
        let rhs = T.strip rawRhs
        in if "[" `T.isPrefixOf` rhs
             then do
               bal <- liftReason ln (arrayBalanced rhs)
               pure (not bal)
             else Right False

    arrayBalanced :: Text -> Either ConfigErrorReason Bool
    arrayBalanced t = (<= 0) <$> bracketBalance t

    bracketBalance :: Text -> Either ConfigErrorReason Int
    bracketBalance =
      scanWithQuoteState
        (\depth c ->
          if c == '['
            then ScanContinue (depth + 1)
            else if c == ']'
              then ScanContinue (depth - 1)
              else ScanContinue depth)
        const
        (\depth st -> case st of
          OutsideQuotes    -> Right depth
          InSingleQuote    -> Left ErrUnterminatedQuote
          InDoubleQuote {} -> Left ErrUnterminatedQuote)
        0

    splitKeyVal :: Int -> Text -> Either ConfigParseError (Text, Text)
    splitKeyVal ln stmt = case breakEqOutsideQuotes stmt of
      NoEqFound       -> Left (mkErr ln (ErrMissingEquals stmt))
      EqUnclosedQuote -> Left (mkErr ln ErrUnterminatedQuote)
      EqFound kRaw vRaw -> do
        k <- parseTomlKey ln kRaw
        let v = T.strip vRaw
        if T.null v
          then Left (mkErr ln (ErrEmptyValue k))
          else Right (k, v)

    parseTomlKey :: Int -> Text -> Either ConfigParseError Text
    parseTomlKey ln rawK =
      let k = T.strip rawK
      in case T.uncons k of
           Nothing -> Left (mkErr ln ErrEmptyKey)
           Just pair ->
             let firstChar = fst pair
             in if firstChar == '"' || firstChar == '\''
                  then do
                    decoded <- parseScalarString ln k
                    if T.null (T.strip decoded)
                      then Left (mkErr ln ErrEmptyKey)
                      else Right decoded
                  else Right k

    applyKeyVal
      :: Int
      -> TomlSection
      -> Text
      -> Text
      -> StrictConfig
      -> Either ConfigParseError StrictConfig
    applyKeyVal ln sec key val cfg = case sec of
      SecTerms -> do
        sortRaw <- parseScalarString ln val
        srt <- either (Left . mkErr ln . ErrUnknownSort) Right (parseOntoSort sortRaw)
        Right (cfg { scTerms = scTerms cfg <> [(key, srt)] })
      SecRules      -> applyRuleKV ln key val cfg
      SecLexicon    -> applyLexiconKV ln key val cfg
      SecLatex      -> applyLatexKV ln key val cfg
      SecFiles      -> applyFilesKV ln key val cfg
      SecHarvest    -> applyHarvestKV ln key val cfg
      SecSections   -> applySectionsKV ln key val cfg
      SecThresholds -> applyThresholdsKV ln key val cfg

    applyRuleKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyRuleKV ln key val cfg =
      let rp = scRules cfg
          kLow = T.toCaseFold key
          applyGroupLevel lvl = do
            xs <- parseStringArray ln val
            codeLists <- mapM (either (Left . mkErr ln . ErrLintSelector) (Right . NE.toList) . parseLintSelector) xs
            let levels' = foldr (`setRuleLevel` lvl) (rpLevels rp) (concat codeLists)
            Right (cfg { scRules = rp { rpLevels = levels' } })
      in case Map.lookup kLow ruleConfigKeyMap of
           Just rk -> case rk of
             RKProfile -> do
               s <- parseScalarString ln val
               p <- either (Left . mkErr ln . ErrRuleProfile) Right (parseRuleProfile s)
               Right (cfg { scRules = rp { rpProfile = p } })
             RKDenyWarnings -> do
               b <- parseTomlBool ln val
               Right (cfg { scRules = rp { rpDenyWarnings = b } })
             RKSelect -> do
               xs <- parseStringArray ln val
               codeLists <- mapM (either (Left . mkErr ln . ErrLintSelector) (Right . NE.toList) . parseLintSelector) xs
               Right (cfg { scRules = rp { rpSelect = SelectOnly (Set.fromList (concat codeLists)) } })
             RKAllow  -> applyGroupLevel LevelAllow
             RKInfo   -> applyGroupLevel LevelInfo
             RKWarn   -> applyGroupLevel LevelWarn
             RKDeny   -> applyGroupLevel LevelDeny
             RKForbid -> applyGroupLevel LevelForbid
           Nothing -> do
             lvlRaw  <- parseScalarString ln val
             lvl     <- either (Left . mkErr ln . ErrLintLevel) Right (parseLintLevel lvlRaw)
             codesNE <- either (Left . mkErr ln . ErrLintSelector) Right (parseLintSelector key)
             let levels' = foldr (`setRuleLevel` lvl) (rpLevels rp) (NE.toList codesNE)
             Right (cfg { scRules = rp { rpLevels = levels' } })

    applyLexiconKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyLexiconKV ln key val cfg =
      let lp = scLexicon cfg
          normSet = Set.fromList . map (T.toCaseFold . T.strip)
      in case T.toCaseFold key of
           "allow_metaphors" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpAllowMetaphors = lpAllowMetaphors lp <> normSet xs } })
           "deny_terms" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpDenyTerms = lpDenyTerms lp <> normSet xs } })
           "allow_modifiers" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpAllowModifiers = lpAllowModifiers lp <> normSet xs } })
           "deny_evaluatives" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpDenyEvaluatives = lpDenyEvaluatives lp <> normSet xs } })
           "deny_veridicals" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpDenyVeridicals = lpDenyVeridicals lp <> normSet xs } })
           "allow_idioms" -> do
             xs <- parseStringArray ln val
             pairs <- mapM parseIdiomPair xs
             Right (cfg { scLexicon = lp { lpAllowIdioms = lpAllowIdioms lp <> Set.fromList pairs } })
           "allow_code_atoms" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpAllowCodeAtoms = lpAllowCodeAtoms lp <> normSet xs } })
           "deny_anthropomorphic_verbs" -> do
             xs <- parseStringArray ln val
             Right (cfg { scLexicon = lp { lpDenyAnthropomorphicVerbs = lpDenyAnthropomorphicVerbs lp <> normSet xs } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecLexicon otherKey))
      where
        parseIdiomPair :: Text -> Either ConfigParseError (Text, Text)
        parseIdiomPair txt = case T.words (T.toCaseFold txt) of
          [] -> Left (mkErr ln (ErrMalformedIdiom txt))
          (m : rest1) -> case rest1 of
            [] -> Left (mkErr ln (ErrMalformedIdiom txt))
            (h : trailing)
              | null trailing -> Right (m, h)
              | otherwise     -> Left (mkErr ln (ErrMalformedIdiom txt))

    applyLatexKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyLatexKV ln key val cfg =
      let lxp = scLatex cfg
          addRole :: LatexMacroRole -> Either ConfigParseError StrictConfig
          addRole role = do
            rawNames <- parseStringArray ln val
            names <- mapM (liftReason ln . normalizeLatexName) rawNames
            let inserted = foldr (`Map.insert` role) (lxpMacros lxp) names
            Right (cfg { scLatex = lxp { lxpMacros = inserted } })
      in case T.toCaseFold key of
           "code_macros" -> addRole MacroCode
           "focus_macros" -> addRole MacroFocus
           "prose_macros" -> addRole MacroProse
           "nominal_macros" -> addRole MacroNominal
           "cite_macros" -> addRole MacroParentheticalCite
           "citet_macros" -> addRole MacroTextualCite
           "ref_macros" -> addRole MacroCrossRef
           "ignore_macros" -> addRole MacroIgnore
           "prose_environments" -> do
             rawEnvs <- parseStringArray ln val
             envs <- mapM (liftReason ln . normalizeLatexName) rawEnvs
             Right (cfg { scLatex = lxp { lxpProseEnvironments = lxpProseEnvironments lxp <> Set.fromList envs } })
           "ignore_environments" -> do
             rawEnvs <- parseStringArray ln val
             envs <- mapM (liftReason ln . normalizeLatexName) rawEnvs
             Right (cfg { scLatex = lxp { lxpIgnoreEnvironments = lxpIgnoreEnvironments lxp <> Set.fromList envs } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecLatex otherKey))

    applyFilesKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyFilesKV ln key val cfg =
      let fpPol = scFiles cfg
      in case T.toCaseFold key of
           "include" -> do
             xs <- parseStringArray ln val
             Right (cfg { scFiles = fpPol { fpInclude = xs } })
           "exclude" -> do
             xs <- parseStringArray ln val
             Right (cfg { scFiles = fpPol { fpExclude = xs } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecFiles otherKey))

    applyHarvestKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyHarvestKV ln key val cfg =
      let hp = scHarvest cfg
      in case T.toCaseFold key of
           "include_dirs" -> do
             xs <- parseStringArray ln val
             Right (cfg { scHarvest = hp { hpIncludeDirs = map T.unpack xs } })
           "exclude_dirs" -> do
             xs <- parseStringArray ln val
             Right (cfg { scHarvest = hp { hpExcludeDirs = map T.unpack xs } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecHarvest otherKey))

    applySectionsKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applySectionsKV ln key val cfg =
      let spPol = scSections cfg
          normSet = Set.fromList . map (T.toCaseFold . T.strip)
      in case T.toCaseFold key of
           "ignore_headings" -> do
             xs <- parseStringArray ln val
             Right (cfg { scSections = spPol { spIgnoreHeadings = spIgnoreHeadings spPol <> normSet xs } })
           "negative_qud_headings" -> do
             xs <- parseStringArray ln val
             Right (cfg { scSections = spPol { spNegativeQudHeadings = spNegativeQudHeadings spPol <> normSet xs } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecSections otherKey))

    applyThresholdsKV :: Int -> Text -> Text -> StrictConfig -> Either ConfigParseError StrictConfig
    applyThresholdsKV ln key val cfg =
      let tc = scThresholds cfg
      in case T.toCaseFold key of
           "mlf_max_islands" -> do
             n <- parseTomlInt ln val
             if n >= 1
               then Right (cfg { scThresholds = tc { tcMlfMaxIslands = n } })
               else Left (mkErr ln (ErrOutOfRange "mlf_max_islands" "must be >= 1"))
           "mlf_min_code_pct" -> do
             n <- parseTomlInt ln val
             if n >= 0 && n <= 100
               then Right (cfg { scThresholds = tc { tcMlfMinCodePct = n } })
               else Left (mkErr ln (ErrOutOfRange "mlf_min_code_pct" "must be between 0 and 100"))
           "jaccard_overlap" -> do
             d <- parseUnitDouble ln "jaccard_overlap" val
             Right (cfg { scThresholds = tc { tcJaccardOverlap = d } })
           "jsd_overlap" -> do
             d <- parseUnitDouble ln "jsd_overlap" val
             Right (cfg { scThresholds = tc { tcJsdOverlap = d } })
           "gini_imbalance" -> do
             d <- parseUnitDouble ln "gini_imbalance" val
             Right (cfg { scThresholds = tc { tcGiniImbalance = d } })
           "shannon_imbalance" -> do
             d <- parseUnitDouble ln "shannon_imbalance" val
             Right (cfg { scThresholds = tc { tcShannonImbalance = d } })
           "dilution_min_tokens" -> do
             n <- parseTomlInt ln val
             if n >= 1
               then Right (cfg { scThresholds = tc { tcDilutionMinTokens = n } })
               else Left (mkErr ln (ErrOutOfRange "dilution_min_tokens" "must be >= 1"))
           "dilution_min_ratio" -> do
             d <- parseUnitDouble ln "dilution_min_ratio" val
             Right (cfg { scThresholds = tc { tcDilutionMinRatio = d } })
           otherKey -> Left (mkErr ln (ErrUnknownKey SecThresholds otherKey))

    parseUnitDouble :: Int -> Text -> Text -> Either ConfigParseError Double
    parseUnitDouble ln nm raw = do
      d <- parseTomlDouble ln raw
      if d >= 0.0 && d <= 1.0
        then Right d
        else Left (mkErr ln (ErrOutOfRange nm "must be in [0.0, 1.0]"))

    parseTomlBool :: Int -> Text -> Either ConfigParseError Bool
    parseTomlBool ln raw =
      let stripped = T.strip raw
      in case Map.lookup (T.toCaseFold stripped) boolMap of
           Just b  -> Right b
           Nothing -> Left (mkErr ln (ErrInvalidBool stripped))
      where
        boolMap :: Map Text Bool
        boolMap = Map.fromList [("true", True), ("false", False)]

    parseTomlInt :: Int -> Text -> Either ConfigParseError Int
    parseTomlInt ln raw = case readMaybe (T.unpack (T.strip raw)) of
      Just n  -> Right n
      Nothing -> Left (mkErr ln (ErrInvalidInt raw))

    parseTomlDouble :: Int -> Text -> Either ConfigParseError Double
    parseTomlDouble ln raw = case readMaybe (T.unpack (T.strip raw)) of
      Just d  -> Right d
      Nothing -> Left (mkErr ln (ErrInvalidDouble raw))

    parseScalarString :: Int -> Text -> Either ConfigParseError Text
    parseScalarString ln raw =
      let s = T.strip raw
      in case T.uncons s of
           Nothing -> Left (mkErr ln (ErrExpectedString raw))
           Just (openChar, rest)
             | openChar == '"'  -> scanQuoted True (InDoubleQuote Unescaped) [] (T.unpack rest)
             | openChar == '\'' -> scanQuoted False InSingleQuote [] (T.unpack rest)
             | otherwise        -> Left (mkErr ln (ErrExpectedString raw))
      where
        scanQuoted :: Bool -> TomlQuoteState -> String -> String -> Either ConfigParseError Text
        scanQuoted isDouble st acc chars = case chars of
          [] -> case st of
            OutsideQuotes    -> Right (decodeIfDouble isDouble (T.pack (reverse acc)))
            InSingleQuote    -> Left (mkErr ln ErrUnterminatedQuote)
            InDoubleQuote {} -> Left (mkErr ln ErrUnterminatedQuote)
          (c : cs) ->
            let st' = stepTomlQuoteState st c
            in case st' of
                 OutsideQuotes ->
                   if null cs
                     then Right (decodeIfDouble isDouble (T.pack (reverse acc)))
                     else Left (mkErr ln (ErrExpectedString raw))
                 InSingleQuote ->
                   scanQuoted isDouble st' (c : acc) cs
                 InDoubleQuote {} ->
                   scanQuoted isDouble st' (c : acc) cs

        decodeIfDouble :: Bool -> Text -> Text
        decodeIfDouble True  txt = unescapeDouble txt
        decodeIfDouble False txt = txt

    parseStringArray :: Int -> Text -> Either ConfigParseError [Text]
    parseStringArray ln raw =
      let s = T.strip raw
      in if "[" `T.isPrefixOf` s && "]" `T.isSuffixOf` s
           then do
             bal <- liftReason ln (bracketBalance s)
             if bal /= 0
               then Left (mkErr ln (ErrExpectedArray raw))
               else
                 let inner = T.strip (T.drop 1 (T.dropEnd 1 s))
                 in if T.null inner
                      then Right []
                      else do
                        items <- liftReason ln (splitArrayItems inner)
                        mapM (parseScalarString ln) items
           else Left (mkErr ln (ErrExpectedArray raw))

    splitArrayItems :: Text -> Either ConfigErrorReason [Text]
    splitArrayItems =
      fmap (reverse . filter (not . T.null . T.strip))
        . scanWithQuoteState
            (\(cur, items) c ->
              if c == ','
                then ScanContinue ("", T.pack (reverse cur) : items)
                else ScanContinue (c : cur, items))
            (\(cur, items) c -> (c : cur, items))
            (\(cur, items) st -> case st of
              OutsideQuotes    -> Right (T.pack (reverse cur) : items)
              InSingleQuote    -> Left ErrUnterminatedQuote
              InDoubleQuote {} -> Left ErrUnterminatedQuote)
            ("", [])

    unescapeDouble :: Text -> Text
    unescapeDouble = goUnesc . T.unpack
      where
        goUnesc :: String -> Text
        goUnesc [] = ""
        goUnesc ('\\' : rest) = case rest of
          []         -> "\\"
          ('n' : cs) -> T.cons '\n' (goUnesc cs)
          ('t' : cs) -> T.cons '\t' (goUnesc cs)
          ('"' : cs) -> T.cons '"' (goUnesc cs)
          ('\\' : cs)-> T.cons '\\' (goUnesc cs)
          (c : cs)   -> T.cons c (goUnesc cs)
        goUnesc (c : cs) = T.cons c (goUnesc cs)

-- | Strip trailing `#` comments outside quoted TOML string literals.
stripCommentOutsideQuotes :: Text -> Text
stripCommentOutsideQuotes raw =
  case scanWithQuoteState
         (\acc c ->
           if c == '#'
             then ScanStop (T.pack (reverse acc))
             else ScanContinue (c : acc))
         (flip (:))
         (\acc st -> case st of
           OutsideQuotes    -> Right (T.pack (reverse acc))
           InSingleQuote    -> Right (T.pack (reverse acc))
           InDoubleQuote {} -> Right (T.pack (reverse acc)))
         ""
         raw of
    Left {}        -> raw
    Right stripped -> stripped

breakEqOutsideQuotes :: Text -> EqBreakResult
breakEqOutsideQuotes = go OutsideQuotes [] . T.unpack
  where
    go :: TomlQuoteState -> String -> String -> EqBreakResult
    go st acc chars = case chars of
      [] -> case st of
        OutsideQuotes    -> NoEqFound
        InSingleQuote    -> EqUnclosedQuote
        InDoubleQuote {} -> EqUnclosedQuote
      (c : cs) -> case st of
        OutsideQuotes
          | c == '='  -> EqFound (T.pack (reverse acc)) (T.pack cs)
          | otherwise -> go (stepTomlQuoteState st c) (c : acc) cs
        InSingleQuote ->
          go (stepTomlQuoteState st c) (c : acc) cs
        InDoubleQuote {} ->
          go (stepTomlQuoteState st c) (c : acc) cs

-- | Match a repository-relative path against a gitignore/glob pattern supporting
-- `*` (within segment), `**` (zero or more segments), and `?`.
matchGlob :: Text -> FilePath -> Bool
matchGlob rawPat rawPath =
  let patText  = T.replace "\\" "/" (dropLeadingDotSlash (T.strip rawPat))
      pathText = T.replace "\\" "/" (dropLeadingDotSlash (T.pack rawPath))
      patSegs  = filter (not . T.null) (T.splitOn "/" patText)
      pathSegs = filter (not . T.null) (T.splitOn "/" pathText)
      baseName = T.pack (takeFileName (T.unpack pathText))
  in case patSegs of
       [] -> False
       (singlePat : restSegs)
         | null restSegs && not ("/" `T.isInfixOf` patText) ->
             matchSeg (T.unpack singlePat) (T.unpack baseName)
             || matchSegments patSegs pathSegs
         | otherwise ->
             matchSegments patSegs pathSegs
  where
    dropLeadingDotSlash :: Text -> Text
    dropLeadingDotSlash t
      | "./" `T.isPrefixOf` t = dropLeadingDotSlash (T.drop 2 t)
      | otherwise             = t

    matchSegments :: [Text] -> [Text] -> Bool
    matchSegments [] [] = True
    matchSegments [] (_seg : _rest) = False
    matchSegments (pat : ps) ss
      | pat == "**" =
          matchSegments ps ss
          || case ss of
               []         -> False
               (_hd : tl) -> matchSegments (pat : ps) tl
      | otherwise = case ss of
          []       -> False
          (s : sr) -> matchSeg (T.unpack pat) (T.unpack s) && matchSegments ps sr

    matchSeg :: String -> String -> Bool
    matchSeg [] [] = True
    matchSeg [] (_ch : _rest) = False
    matchSeg (p : ps) ss
      | p == '*' =
          matchSeg ps ss
          || case ss of
               []         -> False
               (_hd : tl) -> matchSeg (p : ps) tl
      | p == '?' = case ss of
          []         -> False
          (_hd : tl) -> matchSeg ps tl
      | otherwise = case ss of
          []       -> False
          (c : cs) -> p == c && matchSeg ps cs

-- | Failures encountered when discovering target files or walking directories.
data DiscoveryError
  = MissingTargetPath !FilePath
  | UnreadableDirectory !FilePath !Text
  deriving stock (Eq, Show)

-- | Render a 'DiscoveryError' into human-readable text.
renderDiscoveryError :: DiscoveryError -> Text
renderDiscoveryError = \case
  MissingTargetPath target ->
    "Path does not exist: " <> T.pack target
  UnreadableDirectory dir msg ->
    "Cannot read directory \"" <> T.pack dir <> "\": " <> msg

-- | Discover target Markdown files from CLI file and directory arguments,
-- applying '[files]' include allowlists and exclude denylists (with denylist
-- precedence when walking directories), safely avoiding symlink cycles and
-- reporting missing targets or unreadable directories.
discoverTargetFiles
  :: FilePolicy
  -> Bool         -- ^ Bypass exclude denylist (`--no-ignore`)
  -> [FilePath]
  -> IO (Either DiscoveryError [FilePath])
discoverTargetFiles FilePolicy { fpInclude, fpExclude } noIgnore inputs = do
  results <- mapM discoverOne inputs
  case sequence results of
    Left err       -> pure (Left err)
    Right fileGrps -> pure (Right (sort (concat fileGrps)))
  where
    discoverOne :: FilePath -> IO (Either DiscoveryError [FilePath])
    discoverOne target = do
      isFile <- doesFileExist target
      if isFile
        then pure (Right [target])
        else do
          isDir <- doesDirectoryExist target
          if isDir
            then do
              canonRes <- try @IOException (canonicalizePath target)
              case canonRes of
                Left ioErr ->
                  pure (Left (UnreadableDirectory target (T.pack (displayException ioErr))))
                Right canonRoot -> do
                  walkRes <- walkTargetDir (Set.singleton canonRoot) target target
                  pure (fmap snd walkRes)
            else pure (Left (MissingTargetPath target))

    walkTargetDir
      :: Set FilePath
      -> FilePath
      -> FilePath
      -> IO (Either DiscoveryError (Set FilePath, [FilePath]))
    walkTargetDir visited root dir = do
      namesRes <- try @IOException (listDirectory dir)
      case namesRes of
        Left ioErr ->
          pure (Left (UnreadableDirectory dir (T.pack (displayException ioErr))))
        Right names ->
          walkEntries visited root (map (dir </>) names) []

    walkEntries
      :: Set FilePath
      -> FilePath
      -> [FilePath]
      -> [FilePath]
      -> IO (Either DiscoveryError (Set FilePath, [FilePath]))
    walkEntries visited root remaining acc = case remaining of
      [] -> pure (Right (visited, acc))
      (p : rest) -> do
        let rel = makeRelative root p
        isD <- doesDirectoryExist p
        if isD
          then
            if not noIgnore && isDirExcluded rel (takeFileName p)
              then walkEntries visited root rest acc
              else do
                canonRes <- try @IOException (canonicalizePath p)
                case canonRes of
                  Left ioErr ->
                    pure (Left (UnreadableDirectory p (T.pack (displayException ioErr))))
                  Right canonSub ->
                    if Set.member canonSub visited
                      then walkEntries visited root rest acc
                      else do
                        subRes <- walkTargetDir (Set.insert canonSub visited) root p
                        case subRes of
                          Left err -> pure (Left err)
                          Right (visited', subFiles) ->
                            walkEntries visited' root rest (acc <> subFiles)
          else do
            isF <- doesFileExist p
            if not isF
              then walkEntries visited root rest acc
              else
                let okInc = null fpInclude || any (`matchGlob` rel) fpInclude
                    okExc = not noIgnore && any (`matchGlob` rel) fpExclude
                    acc'  = if okInc && not okExc then p : acc else acc
                in walkEntries visited root rest acc'

    isDirExcluded :: FilePath -> FilePath -> Bool
    isDirExcluded rel name =
      name `elem` [".git", "dist-newstyle", ".stack-work", "node_modules", "target"]
      || any (`matchGlob` (rel <> "/dummy")) fpExclude
      || any (`matchGlob` rel) fpExclude

-- | Generate a starter `strict.toml` manifest seeded with discovered nominal
-- symbols from the target repository.
scaffoldStrictToml :: [(Text, Text)] -> Text
scaffoldStrictToml symbols =
  let nominalTerms = take 20
        [ (sym, srt)
        | (sym, srt) <- symbols
        , isCandidateTerm sym
        ]
      termLines =
        if null nominalTerms
          then [ "# MyComponent = \"Component\""
               , "# MyEndpoint = \"Endpoint\""
               ]
          else [ quoteIfNeeded sym <> " = \"" <> escapeTomlString srt <> "\""
               | (sym, srt) <- nominalTerms
               ]
  in T.unlines $
       [ "# STRICT configuration manifest (`strict init`)"
       , "# Documentation: https://github.com/Somme4096/STRICT"
       , ""
       , "[terms]"
       , "# Exogenous architectural terms and repository symbols -> OntoSort"
       ]
       <> termLines
       <> [ ""
          , "[rules]"
          , "profile = \"standard\"   # strict | standard | relaxed"
          , "deny_warnings = false"
          , "# forbid = [\"E000\", \"E101\", \"E201\"]"
          , "# allow = [\"E502\"]"
          , ""
          , "[lexicon]"
          , "# allow_metaphors = [\"pipeline\"]"
          , "# deny_terms = [\"magic\", \"leverage\"]"
          , "# allow_modifiers = [\"fast\"]"
          , "# deny_evaluatives = [\"blazingly\"]"
          , "# deny_veridicals = [\"definitely\"]"
          , "# allow_idioms = [\"lazy evaluation\", \"smart pointer\"]"
          , "# allow_code_atoms = []"
          , ""
          , "[latex]"
          , "# code_macros = [\"code\", \"ident\"]"
          , "# focus_macros = [\"term\"]"
          , "# prose_macros = [\"enquote\"]"
          , "# nominal_macros = [\"sysname\"]"
          , "# ignore_macros = [\"todo\"]"
          , ""
          , "[files]"
          , "include = [\"**/*.md\", \"**/*.markdown\", \"**/*.tex\", \"**/*.latex\"]"
          , "exclude = [\".git/**\", \"node_modules/**\", \"dist-newstyle/**\", \"target/**\", \"CHANGELOG.md\"]"
          , ""
          , "[harvest]"
          , "# include_dirs = [\"src\", \"app\"]"
          , "# exclude_dirs = [\"test\", \"bench\"]"
          , ""
          , "[sections]"
          , "# ignore_headings = [\"Changelog\"]"
          , "# negative_qud_headings = [\"Caveats\"]"
          ]
  where
    isCandidateTerm :: Text -> Bool
    isCandidateTerm s = case T.uncons s of
      Just pair -> let c = fst pair in (isAlphaNum c || c == '/') && not (isSpace c)
      Nothing   -> False

    escapeTomlString :: Text -> Text
    escapeTomlString =
      T.replace "\t" "\\t"
        . T.replace "\n" "\\n"
        . T.replace "\"" "\\\""
        . T.replace "\\" "\\\\"

    quoteIfNeeded :: Text -> Text
    quoteIfNeeded k
      | not (T.null k) && T.all (\c -> isAlphaNum c || c == '_' || c == '-') k = k
      | otherwise = "\"" <> escapeTomlString k <> "\""
