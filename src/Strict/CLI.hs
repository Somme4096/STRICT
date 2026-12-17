{-# LANGUAGE NamedFieldPuns #-}

-- | Pure CLI argument parser, configuration overlay merger, usage banner,
-- and JSON serialization helpers for the STRICT executable.
module Strict.CLI
  ( Command (..)
  , SubcommandState (..)
  , FixMode (..)
  , InputMode (..)
  , ParseScanMode (..)
  , CliParseError (..)
  , renderCliParseError
  , CLIArgs (..)
  , cliCmd
  , defaultCLI
  , CliAction (..)
  , parseCliArgs
  , mergeCliConfig
  , renderHarvestJson
  , usageText
  , formatToolVersion
  , renderVersionBanner
  ) where

import Data.List (isPrefixOf)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version, showVersion)
import Strict.Config
  ( FilePolicy (..)
  , LintLevel (..)
  , LintLevelOverride (..)
  , RulePolicy (..)
  , RuleProfile
  , RuleProfileParseError
  , RuleSelection (..)
  , StrictConfig (..)
  , mergeRuleCLI
  , parseRuleProfile
  , renderRuleProfileParseError
  )
import Strict.Diagnostics.Render
  ( JsonValue (..)
  , OutputFormatError
  , RenderOptions (..)
  , defaultRenderOptions
  , encodeJsonValue
  , parseOutputFormat
  , renderOutputFormatError
  )
import Strict.Env.SymbolTable (SymbolEntry (..))
import Strict.Pipeline
  ( DiscourseChoice (..)
  , ParserChoice (..)
  , StructureChoice (..)
  )
import Strict.Semantics.Sort (ontoSortName, unSymbolId)
import Strict.Syntax.ShiftReduce (beamWidth1, beamWidth16)
import Strict.Types.Span (LintSelectorError, parseLintSelector)

-- | Subcommands supported by the STRICT CLI.
data Command
  = CmdCheck
  | CmdCompare
  | CmdDumpTypes
  | CmdHarvest
  | CmdRules
  | CmdExplain
  | CmdInit
  deriving stock (Eq, Show)

-- | Explicit parser state recording whether a subcommand has already been chosen.
data SubcommandState
  = SubcommandUnset
  | SubcommandExplicit !Command
  deriving stock (Eq, Show)

-- | Rewrite application mode selected on the command line.
data FixMode
  = NoFix
  | FixDryRun
  | FixInPlace
  deriving stock (Eq, Show)

-- | Source input selection distinguishing file/directory arguments from stdin.
data InputMode
  = InputFiles ![FilePath]
  | InputStdin !FilePath
  deriving stock (Eq, Show)

-- | Scanner phase tracking whether options are still interpreted or @--@
-- switched all remaining tokens to positional file arguments.
data ParseScanMode
  = ScanOptions
  | ScanPositionalOnly
  deriving stock (Eq, Show)

-- | Structured errors produced while parsing CLI arguments.
data CliParseError
  = MissingOptionValue !Text
  | UnexpectedFlagAsValue !Text !Text
  | UnknownOption !Text
  | InvalidOptionValue !Text !Text
  | UnknownFormatOption !OutputFormatError
  | UnknownProfileOption !RuleProfileParseError
  | ConflictingInputModes !FilePath
  deriving stock (Eq, Show)

-- | Render a 'CliParseError' into human-readable diagnostic text.
renderCliParseError :: CliParseError -> Text
renderCliParseError = \case
  MissingOptionValue opt ->
    "Option `" <> opt <> "` requires an argument."
  UnexpectedFlagAsValue opt flagTok ->
    "Option `" <> opt <> "` requires an argument, but got flag `" <> flagTok <> "`."
  UnknownOption flagTok ->
    "Unrecognized flag: " <> flagTok <> "\n\n" <> usageText
  InvalidOptionValue opt val ->
    case opt of
      "--parser" ->
        "Unknown --parser mode: " <> val <> " (expected chart-nf|sr-greedy|sr-beam)"
      "--discourse" ->
        "Unknown --discourse mode: " <> val <> " (expected centering-qud|entity-grid|both)"
      "--structure" ->
        "Unknown --structure mode: " <> val <> " (expected jaccard-gini|jsd|both)"
      otherOpt ->
        "Invalid value for `" <> otherOpt <> "`: " <> val
  UnknownFormatOption fmtErr ->
    renderOutputFormatError fmtErr
  UnknownProfileOption profErr ->
    renderRuleProfileParseError profErr
  ConflictingInputModes fp ->
    "Cannot combine `--stdin` with positional input `" <> T.pack fp <> "`."

-- | Parsed command-line options and target selections.
data CLIArgs = CLIArgs
  { cliCmdState               :: !SubcommandState
  , cliInput                  :: !InputMode
  , cliFixMode                :: !FixMode
  , cliRepoDir                :: !(Maybe FilePath)
  , cliConfigPath             :: !(Maybe FilePath)
  , cliParser                 :: !ParserChoice
  , cliDiscourse              :: !DiscourseChoice
  , cliStructure              :: !StructureChoice
  , cliRender                 :: !RenderOptions
  , cliShowTiming             :: !Bool
  , cliQuiet                  :: !Bool
  , cliForce                  :: !Bool
  , cliNoIgnore               :: !Bool
  , cliReportUnusedDirectives :: !Bool
  , cliRuleOverrides          :: ![LintLevelOverride]
  , cliSelectSelectors        :: ![Text]
  , cliProfileOverride        :: !(Maybe RuleProfile)
  , cliDenyWarnings           :: !Bool
  , cliIncludeGlobs           :: ![Text]
  , cliExcludeGlobs           :: ![Text]
  }
  deriving stock (Eq, Show)

-- | Resolve the effective 'Command', defaulting to 'CmdCheck' when omitted.
cliCmd :: CLIArgs -> Command
cliCmd CLIArgs { cliCmdState } = case cliCmdState of
  SubcommandUnset        -> CmdCheck
  SubcommandExplicit cmd -> cmd

-- | Default CLI configuration prior to parsing @argv@.
defaultCLI :: CLIArgs
defaultCLI = CLIArgs
  { cliCmdState               = SubcommandUnset
  , cliInput                  = InputFiles []
  , cliFixMode                = NoFix
  , cliRepoDir                = Nothing
  , cliConfigPath             = Nothing
  , cliParser                 = UseChartNF
  , cliDiscourse              = UseHybridDiscourse
  , cliStructure              = UseHybridStructure
  , cliRender                 = defaultRenderOptions
  , cliShowTiming             = True
  , cliQuiet                  = False
  , cliForce                  = False
  , cliNoIgnore               = False
  , cliReportUnusedDirectives = False
  , cliRuleOverrides          = []
  , cliSelectSelectors        = []
  , cliProfileOverride        = Nothing
  , cliDenyWarnings           = False
  , cliIncludeGlobs           = []
  , cliExcludeGlobs           = []
  }

-- | Top-level action resulting from parsing CLI arguments.
data CliAction
  = ActionHelp
  | ActionVersion
  | ActionRun !CLIArgs
  deriving stock (Eq, Show)

data ImmediateAction
  = ImmediateHelp
  | ImmediateVersion
  deriving stock (Eq, Show)

data ValueOption
  = OptRepo
  | OptConfig
  | OptFormat
  | OptAllow
  | OptInfo
  | OptWarn
  | OptDeny
  | OptForbid
  | OptSelect
  | OptProfile
  | OptStdinFilename
  | OptInclude
  | OptExclude
  | OptParser
  | OptDiscourse
  | OptStructure
  deriving stock (Eq, Ord, Enum, Bounded, Show)

data FlagOption
  = FlagDenyWarnings
  | FlagFix
  | FlagFixDryRun
  | FlagStdin
  | FlagNoIgnore
  | FlagReportUnusedDirectives
  | FlagForce
  | FlagQuiet
  | FlagNoColor
  | FlagBrief
  deriving stock (Eq, Ord, Enum, Bounded, Show)

immediateActionMap :: Map String ImmediateAction
immediateActionMap = Map.fromList
  [ ("--help", ImmediateHelp)
  , ("-h", ImmediateHelp)
  , ("--version", ImmediateVersion)
  , ("-V", ImmediateVersion)
  ]

subcommandMap :: Map String Command
subcommandMap = Map.fromList
  [ ("check", CmdCheck)
  , ("lint", CmdCheck)
  , ("compare", CmdCompare)
  , ("dump-types", CmdDumpTypes)
  , ("harvest", CmdHarvest)
  , ("rules", CmdRules)
  , ("list-rules", CmdRules)
  , ("explain", CmdExplain)
  , ("init", CmdInit)
  ]

valueOptionFlag :: ValueOption -> Text
valueOptionFlag = \case
  OptRepo          -> "--repo"
  OptConfig        -> "--config"
  OptFormat        -> "--format"
  OptAllow         -> "--allow"
  OptInfo          -> "--info"
  OptWarn          -> "--warn"
  OptDeny          -> "--deny"
  OptForbid        -> "--forbid"
  OptSelect        -> "--select"
  OptProfile       -> "--profile"
  OptStdinFilename -> "--stdin-filename"
  OptInclude       -> "--include"
  OptExclude       -> "--exclude"
  OptParser        -> "--parser"
  OptDiscourse     -> "--discourse"
  OptStructure     -> "--structure"

valueOptionMap :: Map String ValueOption
valueOptionMap = Map.fromList
  [ (T.unpack (valueOptionFlag opt), opt)
  | opt <- [minBound .. maxBound]
  ]

flagOptionMap :: Map String FlagOption
flagOptionMap = Map.fromList
  [ ("--deny-warnings", FlagDenyWarnings)
  , ("--fix", FlagFix)
  , ("--fix-dry-run", FlagFixDryRun)
  , ("--stdin", FlagStdin)
  , ("--no-ignore", FlagNoIgnore)
  , ("--report-unused-directives", FlagReportUnusedDirectives)
  , ("--force", FlagForce)
  , ("--quiet", FlagQuiet)
  , ("-q", FlagQuiet)
  , ("--no-color", FlagNoColor)
  , ("--brief", FlagBrief)
  ]

parserChoiceMap :: Map String ParserChoice
parserChoiceMap = Map.fromList
  [ ("chart-nf", UseChartNF)
  , ("sr-greedy", UseShiftReduce beamWidth1)
  , ("sr-beam", UseShiftReduce beamWidth16)
  ]

discourseChoiceMap :: Map String DiscourseChoice
discourseChoiceMap = Map.fromList
  [ ("centering-qud", UseCenteringQUD)
  , ("entity-grid", UseEntityGrid)
  , ("both", UseHybridDiscourse)
  ]

structureChoiceMap :: Map String StructureChoice
structureChoiceMap = Map.fromList
  [ ("jaccard-gini", UseJaccardGini)
  , ("jsd", UseSortalJSD)
  , ("both", UseHybridStructure)
  ]

-- | Parse command-line arguments into an explicit 'CliAction' or 'CliParseError'.
parseCliArgs :: [String] -> Either CliParseError CliAction
parseCliArgs = go ScanOptions defaultCLI
  where
    go :: ParseScanMode -> CLIArgs -> [String] -> Either CliParseError CliAction
    go scanMode acc tokens = case tokens of
      [] -> Right (ActionRun acc)
      (tok : rest) -> case scanMode of
        ScanPositionalOnly -> do
          acc' <- addPositionalFile tok acc
          go ScanPositionalOnly acc' rest
        ScanOptions ->
          case Map.lookup tok immediateActionMap of
            Just ImmediateHelp    -> Right ActionHelp
            Just ImmediateVersion -> Right ActionVersion
            Nothing ->
              if tok == "--"
                then go ScanPositionalOnly acc rest
                else case Map.lookup tok valueOptionMap of
                  Just vOpt -> parseValueOpt vOpt rest acc
                  Nothing -> case Map.lookup tok flagOptionMap of
                    Just fOpt -> do
                      acc' <- applyFlagOpt fOpt acc
                      go ScanOptions acc' rest
                    Nothing ->
                      case (cliCmdState acc, hasNoFiles (cliInput acc)) of
                        (SubcommandUnset, True) ->
                          case Map.lookup tok subcommandMap of
                            Just cmd ->
                              go ScanOptions (acc { cliCmdState = SubcommandExplicit cmd }) rest
                            Nothing ->
                              parseNonSubcommand tok rest acc
                        (SubcommandUnset, False) ->
                          parseNonSubcommand tok rest acc
                        (SubcommandExplicit {}, True) ->
                          parseNonSubcommand tok rest acc
                        (SubcommandExplicit {}, False) ->
                          parseNonSubcommand tok rest acc

    parseValueOpt :: ValueOption -> [String] -> CLIArgs -> Either CliParseError CliAction
    parseValueOpt vOpt rest acc =
      let optName = valueOptionFlag vOpt
      in case rest of
           [] -> Left (MissingOptionValue optName)
           (val : remaining)
             | "-" `isPrefixOf` val ->
                 Left (UnexpectedFlagAsValue optName (T.pack val))
             | otherwise -> do
                 acc' <- applyValueOpt vOpt val acc
                 go ScanOptions acc' remaining

    parseNonSubcommand :: String -> [String] -> CLIArgs -> Either CliParseError CliAction
    parseNonSubcommand tok rest acc
      | "-" `isPrefixOf` tok = Left (UnknownOption (T.pack tok))
      | otherwise = do
          acc' <- addPositionalFile tok acc
          go ScanOptions acc' rest

    hasNoFiles :: InputMode -> Bool
    hasNoFiles = \case
      InputFiles files -> null files
      InputStdin {}    -> True

    addPositionalFile :: FilePath -> CLIArgs -> Either CliParseError CLIArgs
    addPositionalFile fp acc = case cliInput acc of
      InputFiles files -> Right (acc { cliInput = InputFiles (files <> [fp]) })
      InputStdin {}    -> Left (ConflictingInputModes fp)

    applyFlagOpt :: FlagOption -> CLIArgs -> Either CliParseError CLIArgs
    applyFlagOpt fOpt acc = case fOpt of
      FlagDenyWarnings ->
        Right (acc { cliDenyWarnings = True })
      FlagFix ->
        let nextFix = case cliFixMode acc of
              NoFix      -> FixInPlace
              FixInPlace -> FixInPlace
              FixDryRun  -> FixDryRun
        in Right (acc { cliFixMode = nextFix })
      FlagFixDryRun ->
        Right (acc { cliFixMode = FixDryRun })
      FlagStdin ->
        case cliInput acc of
          InputFiles files -> case listToMaybe files of
            Nothing        -> Right (acc { cliInput = InputStdin "<stdin>.md" })
            Just firstFile -> Left (ConflictingInputModes firstFile)
          InputStdin existingName ->
            Right (acc { cliInput = InputStdin existingName })
      FlagNoIgnore ->
        Right (acc { cliNoIgnore = True })
      FlagReportUnusedDirectives ->
        Right (acc { cliReportUnusedDirectives = True })
      FlagForce ->
        Right (acc { cliForce = True })
      FlagQuiet ->
        Right (acc { cliQuiet = True, cliShowTiming = False })
      FlagNoColor ->
        Right (acc { cliRender = (cliRender acc) { roUseColor = False } })
      FlagBrief ->
        Right
          ( acc
              { cliRender =
                  (cliRender acc)
                    { roShowExplanations = False
                    , roShowPatches = False
                    }
              }
          )

    applyValueOpt :: ValueOption -> String -> CLIArgs -> Either CliParseError CLIArgs
    applyValueOpt vOpt val acc = case vOpt of
      OptRepo ->
        Right (acc { cliRepoDir = Just val })
      OptConfig ->
        Right (acc { cliConfigPath = Just val })
      OptFormat ->
        case parseOutputFormat (T.pack val) of
          Right fmt   -> Right (acc { cliRender = (cliRender acc) { roFormat = fmt } })
          Left fmtErr -> Left (UnknownFormatOption fmtErr)
      OptAllow ->
        Right (appendRuleOverride LevelAllow val acc)
      OptInfo ->
        Right (appendRuleOverride LevelInfo val acc)
      OptWarn ->
        Right (appendRuleOverride LevelWarn val acc)
      OptDeny ->
        Right (appendRuleOverride LevelDeny val acc)
      OptForbid ->
        Right (appendRuleOverride LevelForbid val acc)
      OptSelect ->
        Right (acc { cliSelectSelectors = cliSelectSelectors acc <> [T.pack val] })
      OptProfile ->
        case parseRuleProfile (T.pack val) of
          Right prof   -> Right (acc { cliProfileOverride = Just prof })
          Left profErr -> Left (UnknownProfileOption profErr)
      OptStdinFilename ->
        case cliInput acc of
          InputFiles files -> case listToMaybe files of
            Nothing        -> Right (acc { cliInput = InputStdin val })
            Just firstFile -> Left (ConflictingInputModes firstFile)
          InputStdin {} ->
            Right (acc { cliInput = InputStdin val })
      OptInclude ->
        Right (acc { cliIncludeGlobs = cliIncludeGlobs acc <> [T.pack val] })
      OptExclude ->
        Right (acc { cliExcludeGlobs = cliExcludeGlobs acc <> [T.pack val] })
      OptParser ->
        case Map.lookup val parserChoiceMap of
          Just choice -> Right (acc { cliParser = choice })
          Nothing     -> Left (InvalidOptionValue "--parser" (T.pack val))
      OptDiscourse ->
        case Map.lookup val discourseChoiceMap of
          Just choice -> Right (acc { cliDiscourse = choice })
          Nothing     -> Left (InvalidOptionValue "--discourse" (T.pack val))
      OptStructure ->
        case Map.lookup val structureChoiceMap of
          Just choice -> Right (acc { cliStructure = choice })
          Nothing     -> Left (InvalidOptionValue "--structure" (T.pack val))

    appendRuleOverride :: LintLevel -> String -> CLIArgs -> CLIArgs
    appendRuleOverride lvl sel acc =
      acc { cliRuleOverrides = cliRuleOverrides acc <> [LintLevelOverride (T.pack sel) lvl] }

-- | Overlay parsed CLI flags onto a base 'StrictConfig'.
mergeCliConfig :: CLIArgs -> StrictConfig -> Either LintSelectorError StrictConfig
mergeCliConfig
  CLIArgs
    { cliRuleOverrides
    , cliSelectSelectors
    , cliProfileOverride
    , cliDenyWarnings
    , cliIncludeGlobs
    , cliExcludeGlobs
    }
  cfg0 = do
  let rp0 = scRules cfg0
      prof' = case cliProfileOverride of
        Just prof -> prof
        Nothing   -> rpProfile rp0
  sel' <- case cliSelectSelectors of
    [] -> Right (rpSelect rp0)
    (firstSel : restSels) -> do
      codeGroups <- mapM parseLintSelector (firstSel : restSels)
      let codes = concatMap NE.toList codeGroups
      Right (SelectOnly (Set.fromList codes))
  let rp1 = rp0
        { rpProfile      = prof'
        , rpSelect       = sel'
        , rpDenyWarnings = rpDenyWarnings rp0 || cliDenyWarnings
        }
  rpFinal <- mergeRuleCLI cliRuleOverrides rp1
  let fp0 = scFiles cfg0
      fpFinal = fp0
        { fpInclude = case cliIncludeGlobs of
            []             -> fpInclude fp0
            (inc1 : incs)  -> inc1 : incs
        , fpExclude = fpExclude fp0 <> cliExcludeGlobs
        }
  pure cfg0 { scRules = rpFinal, scFiles = fpFinal }

-- | Render harvested repository symbols as RFC-8259 JSON via 'encodeJsonValue'.
renderHarvestJson :: [SymbolEntry] -> Text
renderHarvestJson entries =
  encodeJsonValue
    ( JObject
        [ ("count", JInt (length entries))
        , ("symbols", JArray (map entryToJsonValue entries))
        ]
    )
    <> "\n"
  where
    entryToJsonValue :: SymbolEntry -> JsonValue
    entryToJsonValue SymbolEntry { symId, symSort, symOrigin } =
      JObject
        [ ("id", JString (unSymbolId symId))
        , ("sort", JString (ontoSortName symSort))
        , ("origin", JString (T.pack (show symOrigin)))
        ]

-- | Format a Cabal 'Version' into CLI text.
formatToolVersion :: Version -> Text
formatToolVersion = T.pack . showVersion

-- | Render the CLI version banner with optional ANSI red logo and inverted italic acronym expansion.
renderVersionBanner :: RenderOptions -> Version -> Text
renderVersionBanner RenderOptions { roUseColor } ver =
  let applyAnsi :: Text -> Text -> Text
      applyAnsi code txt =
        if roUseColor
          then "\ESC[" <> code <> "m" <> txt <> "\ESC[0m"
          else txt
      red :: Text -> Text
      red = applyAnsi "31"
      italic :: Text -> Text
      italic = applyAnsi "3"
      bannerLines :: [Text]
      bannerLines =
        [ red "   _______________  ________________"
        , red "  / ___/_  __/ __ \\/  _/ ____/_  __/"
        , red "  \\__ \\ / / / /_/ // // /     / /   "
        , red " ___/ // / / _, _// // /___  / /    "
        , red "/____//_/ /_/ |_/___/\\____/ /_/" <> "     by @Somme4096"
        , ""
        , "S"
            <> italic "yntactic "
            <> "T"
            <> italic "ype-checker for "
            <> "R"
            <> italic "elational "
            <> "I"
            <> italic "nference, "
            <> "C"
            <> italic "ollocation, and "
            <> "T"
            <> italic "erminology"
        , "version " <> formatToolVersion ver
        ]
  in T.unlines bannerLines

-- | Top-level CLI help banner.
usageText :: Text
usageText = T.unlines
  [ "Usage: strict <command> [options] <files|dirs...>"
  , ""
  , "STRICT -- Syntactic Type-checker for Relational Inference, Collocation, and Terminology"
  , ""
  , "Commands:"
  , "  check <paths...>       Type-check Markdown and LaTeX (.tex) files or directories (default)"
  , "  rules                  List all diagnostic rules, bands, stability tiers & active levels"
  , "  explain <CODE|SLUG>    Show formal judgment, literature citation & examples for a rule"
  , "  init                   Scaffold a starter `strict.toml` in --repo or current directory"
  , "  compare <files...>     Run head-to-head algorithmic comparison & telemetry"
  , "  dump-types <files...>  Inspect CCG supertags, SemSig LFs, Centering/QUD, and Entity Grids"
  , "  harvest --repo <dir>   Inspect static symbol table \\Gamma_ext harvested from a repository"
  , ""
  , "Allowlist / Denylist & Policy Options:"
  , "  --config <file>                        Explicit path to `strict.toml`"
  , "  --profile <strict|standard|relaxed>    Select baseline rule enforcement profile"
  , "  --select <CODE|SLUG|BAND|PILLAR>       Only run rules matching selector (repeatable)"
  , "  --allow <SELECTOR>                     Suppress matching rule(s) (repeatable)"
  , "  --info <SELECTOR>                      Downgrade matching rule(s) to info notices"
  , "  --warn <SELECTOR>                      Downgrade matching rule(s) to warnings"
  , "  --deny <SELECTOR>                      Promote matching rule(s) to errors"
  , "  --forbid <SELECTOR>                    Enforce as non-suppressible error"
  , "  --deny-warnings                        Treat all warnings as errors (exit code 1)"
  , "  --include <glob>                       Override file include glob (repeatable)"
  , "  --exclude <glob>                       Append file exclude glob (repeatable)"
  , "  --no-ignore                            Bypass [files] exclude globs during dir walk"
  , "  --report-unused-directives             Warn on unused inline strict-disable comments"
  , ""
  , "Execution & Output Options:"
  , "  --repo <dir>                           Harvest closed-world signature \\Gamma_ext from repo"
  , "  --format <text|compact|json|sarif|github>  Diagnostic output format (default: text)"
  , "  --fix                                  Apply safe deterministic rewrites in-place"
  , "  --fix-dry-run                          Preview safe rewrites as a unified-style diff"
  , "  --stdin [--stdin-filename <name>]      Read Markdown or LaTeX prose from stdin"
  , "  --parser <chart-nf|sr-greedy|sr-beam>  Select categorial parser"
  , "  --discourse <centering-qud|entity-grid|both>"
  , "  --structure <jaccard-gini|jsd|both>"
  , "  --brief                                Compact single-line compiler diagnostics"
  , "  --no-color                             Disable ANSI escape sequences"
  , "  -q, --quiet                            Suppress non-diagnostic status lines"
  , "  -V, --version                          Print STRICT version"
  , "  -h, --help                             Show this help message"
  ]
