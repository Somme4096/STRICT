module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Version (showVersion)
import Paths_strict (version)
import Strict.Config
import Strict.Diagnostics.Explain
import Strict.Diagnostics.Fix
import Strict.Diagnostics.Render
import Strict.Env.Harvester
import Strict.Env.SymbolTable
import Strict.Pipeline
import Strict.Semantics.Sort (unSymbolId)
import Strict.Types.Span
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
  = CmdCheck
  | CmdCompare
  | CmdDumpTypes
  | CmdHarvest
  | CmdRules
  | CmdExplain
  | CmdInit
  deriving stock (Eq, Show)

data CLIArgs = CLIArgs
  { cliCmd                    :: !Command
  , cliFiles                  :: ![FilePath]
  , cliExplainQuery           :: !(Maybe Text)
  , cliRepoDir                :: !(Maybe FilePath)
  , cliConfigPath             :: !(Maybe FilePath)
  , cliParser                 :: !ParserChoice
  , cliDiscourse              :: !DiscourseChoice
  , cliStructure              :: !StructureChoice
  , cliRender                 :: !RenderOptions
  , cliShowTiming             :: !Bool
  , cliQuiet                  :: !Bool
  , cliStdin                  :: !Bool
  , cliStdinName              :: !FilePath
  , cliFix                    :: !Bool
  , cliFixDryRun              :: !Bool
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

defaultCLI :: CLIArgs
defaultCLI = CLIArgs
  { cliCmd                    = CmdCheck
  , cliFiles                  = []
  , cliExplainQuery           = Nothing
  , cliRepoDir                = Nothing
  , cliConfigPath             = Nothing
  , cliParser                 = UseChartNF
  , cliDiscourse              = UseHybridDiscourse
  , cliStructure              = UseHybridStructure
  , cliRender                 = defaultRenderOptions
  , cliShowTiming             = True
  , cliQuiet                  = False
  , cliStdin                  = False
  , cliStdinName              = "<stdin>.md"
  , cliFix                    = False
  , cliFixDryRun              = False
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

toolVersionText :: Text
toolVersionText = T.pack (showVersion version)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  rawArgs <- getArgs
  case parseArgs defaultCLI rawArgs of
    Left (exitCode, msg) -> do
      if exitCode == ExitSuccess
        then TIO.putStrLn msg
        else TIO.hPutStrLn stderr msg
      exitWith exitCode
    Right cli@CLIArgs {..} -> do
      t0 <- getCurrentTime
      case cliCmd of
        CmdExplain -> do
          let q = fromMaybe "" (cliExplainQuery `orElse` listToMaybeText cliFiles)
          if T.null (T.strip q)
            then dieUsage "Usage: strict explain <CODE|SLUG|BAND>"
            else case renderRuleExplanation q of
              Left err  -> dieUsage err
              Right out -> TIO.putStr out >> exitSuccess

        CmdRules -> do
          ctxRes <- discoverProjectContext cliRepoDir cliConfigPath "."
          cfg <- case ctxRes of
            Left err          -> dieUsage err
            Right (_, c, _)   -> pure c
          merged <- either dieUsage pure (mergeCliConfig cli cfg)
          TIO.putStr (renderRulesTable (scRules merged))
          exitSuccess

        CmdInit -> do
          let targetDir = fromMaybe "." cliRepoDir
              outFile   = targetDir </> "strict.toml"
          exists <- doesFileExist outFile
          when (exists && not cliForce) $
            dieUsage ("`" <> T.pack outFile <> "` already exists (pass `--force` to overwrite).")
          tbl <- harvestRepository targetDir
          let entries = sortOn symId (Map.elems (stByExact tbl))
              pairs   =
                [ (unSymbolId (symId e), T.pack (show (symSort e)))
                | e <- entries
                ]
              tomlTxt = scaffoldStrictToml pairs
          BS.writeFile outFile (TE.encodeUtf8 tomlTxt)
          TIO.putStrLn ("Created `" <> T.pack outFile <> "` seeded with " <> T.pack (show (length pairs)) <> " discovered symbols.")
          exitSuccess

        CmdHarvest -> do
          let target = fromMaybe "." cliRepoDir
          ctxRes <- discoverProjectContext (Just target) cliConfigPath target
          (_, cfg, tbl) <- either dieUsage pure ctxRes
          let entries = sortOn symId (Map.elems (stByExact tbl))
          if null entries
            then do
              TIO.hPutStrLn stderr $
                "error[E000]: Empty exogenous signature \\Gamma_ext in '" <> T.pack target
                <> "' (no source declarations, build manifest, or strict.toml found)."
              exitWith (ExitFailure 1)
            else case roFormat cliRender of
              FmtJson -> do
                TIO.putStrLn (renderHarvestJson cfg entries)
                exitSuccess
              _ -> do
                TIO.putStrLn $
                  "Harvested " <> T.pack (show (length entries)) <> " symbols into \\Gamma_ext:"
                mapM_ (\e -> TIO.putStrLn $
                  "  " <> unSymbolId (symId e) <> " :: " <> T.pack (show (symSort e))
                  <> "  (" <> T.pack (show (symOrigin e)) <> ")") entries
                exitSuccess

        CmdDumpTypes -> do
          requireFilesOrStdin False cliFiles
          mapM_ (\fp -> do
            ctxRes <- discoverProjectContext cliRepoDir cliConfigPath fp
            (_, _, symTbl) <- either dieUsage pure ctxRes
            doc <- readUtf8 fp
            TIO.putStrLn (renderTypeDump symTbl fp doc)) cliFiles
          exitSuccess

        CmdCompare -> do
          requireFilesOrStdin False cliFiles
          forM_ cliFiles $ \fp -> do
            ctxRes <- discoverProjectContext cliRepoDir cliConfigPath fp
            (_, _, symTbl) <- either dieUsage pure ctxRes
            when (Map.null (stByExact symTbl)) $ do
              TIO.hPutStrLn stderr $
                "error[E000]: Cannot compare '" <> T.pack fp
                <> "' under empty exogenous signature \\Gamma_ext = \\emptyset."
              exitWith (ExitFailure 1)
            doc <- readUtf8 fp
            let cmp = compareAlgorithmsOnDoc symTbl fp doc
            TIO.putStrLn (renderComparisonReport fp cmp)
          t1 <- getCurrentTime
          when (cliShowTiming && not cliQuiet) $
            putStrLn $ "Completed comparative evaluation in " <> show (diffUTCTime t1 t0)
          exitSuccess

        CmdCheck -> do
          if cliStdin
            then runStdinCheck cli t0
            else runFileCheck cli t0

runStdinCheck :: CLIArgs -> UTCTime -> IO ()
runStdinCheck cli@CLIArgs {..} _t0 = do
  doc0 <- TE.decodeUtf8With lenientDecode <$> BS.getContents
  ctxRes <- discoverProjectContext cliRepoDir cliConfigPath cliStdinName
  (_, baseCfg, tbl) <- either dieUsage pure ctxRes
  cfg <- either dieUsage pure (mergeCliConfig cli baseCfg)
  let pipeCfg = makePipelineConfig cli cfg
      rep0    = analyzeDocument pipeCfg tbl cliStdinName doc0
  if cliFix || cliFixDryRun
    then do
      let fixRes = applySafeFixes doc0 (frDiagnostics rep0)
      if cliFixDryRun
        then do
          let diffTxt = renderFixDiff cliStdinName doc0 (frFixedText fixRes)
          unless (T.null diffTxt) (TIO.putStr diffTxt)
        else TIO.putStr (frFixedText fixRes)
      let repAfter = analyzeDocument pipeCfg tbl cliStdinName (frFixedText fixRes)
          errs     = countErrors [repAfter]
      exitWith (if errs > 0 then ExitFailure 1 else ExitSuccess)
    else do
      emitCheckOutputs cliRender toolVersionText [(cliStdinName, doc0, rep0)]
      let errs = countErrors [rep0]
      exitWith (if errs > 0 then ExitFailure 1 else ExitSuccess)

runFileCheck :: CLIArgs -> UTCTime -> IO ()
runFileCheck cli@CLIArgs {..} t0 = do
  when (null cliFiles) $
    dieUsage usageText
  let probeTarget = case cliFiles of (x : _) -> x; [] -> "."
  probeRes <- discoverProjectContext cliRepoDir cliConfigPath probeTarget
  (_, probeCfg, _) <- either dieUsage pure probeRes
  mergedProbeCfg <- either dieUsage pure (mergeCliConfig cli probeCfg)
  targetRes <- discoverTargetFiles (scFiles mergedProbeCfg) cliNoIgnore cliFiles
  targetFiles <- either dieUsage pure targetRes

  if null targetFiles
    then do
      case roFormat cliRender of
        FmtJson  -> TIO.putStr (renderReportsJson toolVersionText [])
        FmtSarif -> TIO.putStr (renderReportsSarif toolVersionText [])
        FmtText  -> unless cliQuiet (TIO.putStrLn "No matching Markdown files found.")
        _        -> pure ()
      exitSuccess
    else do
      -- Cache repository harvest when --repo is explicitly provided
      mExplicitCtx <- case cliRepoDir of
        Just _ -> do
          res <- discoverProjectContext cliRepoDir cliConfigPath probeTarget
          Just <$> either dieUsage pure res
        Nothing -> pure Nothing

      outcomes <- forM targetFiles $ \fp -> do
        (_, baseCfg, symTbl) <- case mExplicitCtx of
          Just ctx -> pure ctx
          Nothing  -> do
            res <- discoverProjectContext Nothing cliConfigPath fp
            either dieUsage pure res
        cfg <- either dieUsage pure (mergeCliConfig cli baseCfg)
        let pipeCfg = makePipelineConfig cli cfg
        doc0 <- readUtf8 fp
        let rep0 = analyzeDocument pipeCfg symTbl fp doc0
        if cliFix || cliFixDryRun
          then do
            let fixRes = applySafeFixes doc0 (frDiagnostics rep0)
                doc1   = frFixedText fixRes
            when (cliFix && not cliFixDryRun && frAppliedCount fixRes > 0) $
              BS.writeFile fp (TE.encodeUtf8 doc1)
            when cliFixDryRun $ do
              let diffTxt = renderFixDiff fp doc0 doc1
              unless (T.null diffTxt) (TIO.putStr diffTxt)
            let repFinal =
                  if cliFix && not cliFixDryRun && frAppliedCount fixRes > 0
                    then analyzeDocument pipeCfg symTbl fp doc1
                    else rep0
            when (not cliQuiet && frAppliedCount fixRes > 0 && not cliFixDryRun) $
              TIO.hPutStrLn stderr $
                "fixed " <> T.pack fp <> ": applied " <> T.pack (show (frAppliedCount fixRes))
                <> " safe rewrite(s), skipped " <> T.pack (show (frSkippedCount fixRes)) <> " manual diagnostic(s)"
            pure (fp, doc1, repFinal)
          else pure (fp, doc0, rep0)

      let reports = [r | (_, _, r) <- outcomes]
      unless cliFixDryRun $
        emitCheckOutputs cliRender toolVersionText outcomes

      t1 <- getCurrentTime
      when (cliShowTiming && not cliQuiet && roFormat cliRender == FmtText && not cliFixDryRun) $
        putStrLn $
          "Checked " <> show (length reports) <> " file(s) against "
          <> show (sum (map frSymbolCount reports)) <> " scoped symbols in "
          <> show (diffUTCTime t1 t0) <> "."

      let totalErrors = countErrors reports
      exitWith (if totalErrors > 0 then ExitFailure 1 else ExitSuccess)

emitCheckOutputs :: RenderOptions -> Text -> [(FilePath, Text, FileReport)] -> IO ()
emitCheckOutputs opts toolVer outcomes =
  let reports = [r | (_, _, r) <- outcomes]
  in case roFormat opts of
       FmtJson  -> TIO.putStr (renderReportsJson toolVer reports)
       FmtSarif -> TIO.putStr (renderReportsSarif toolVer reports)
       FmtText  ->
         mapM_ (\(_, doc, rep) -> TIO.putStr (renderDiagnostics opts doc (frDiagnostics rep))) outcomes
       FmtCompact ->
         mapM_ (\(_, doc, rep) ->
           let out = renderDiagnostics opts doc (frDiagnostics rep)
           in unless (T.null out) (TIO.putStr out)) outcomes
       FmtGithub ->
         mapM_ (\(_, doc, rep) ->
           let out = renderDiagnostics opts doc (frDiagnostics rep)
           in unless (T.null out) (TIO.putStr out)) outcomes

countErrors :: [FileReport] -> Int
countErrors reports =
  length
    [ d
    | r <- reports
    , d <- frDiagnostics r
    , diagSeverity d == SevError
    ]

makePipelineConfig :: CLIArgs -> StrictConfig -> PipelineConfig
makePipelineConfig CLIArgs {..} cfg = PipelineConfig
  { pcParser                 = cliParser
  , pcDiscourse              = cliDiscourse
  , pcStructure              = cliStructure
  , pcMeasureRawCKY          = False
  , pcStrictConfig           = cfg
  , pcReportUnusedDirectives = cliReportUnusedDirectives
  }

mergeCliConfig :: CLIArgs -> StrictConfig -> Either Text StrictConfig
mergeCliConfig CLIArgs {..} cfg0 = do
  let rp0 = scRules cfg0
      prof' = fromMaybe (rpProfile rp0) cliProfileOverride
  sel' <- if null cliSelectSelectors
            then Right (rpSelect rp0)
            else do
              codes <- concat <$> mapM parseLintSelector cliSelectSelectors
              Right (Just (Set.fromList codes))
  let rp1 = rp0
        { rpProfile      = prof'
        , rpSelect       = sel'
        , rpDenyWarnings = rpDenyWarnings rp0 || cliDenyWarnings
        }
  rpFinal <- mergeRuleCLI cliRuleOverrides rp1
  let fp0 = scFiles cfg0
      fpFinal = fp0
        { fpInclude = if null cliIncludeGlobs then fpInclude fp0 else cliIncludeGlobs
        , fpExclude = fpExclude fp0 <> cliExcludeGlobs
        }
  pure cfg0 { scRules = rpFinal, scFiles = fpFinal }

renderHarvestJson :: StrictConfig -> [SymbolEntry] -> Text
renderHarvestJson _cfg entries =
  T.unlines
    [ "{"
    , "  \"count\": " <> T.pack (show (length entries)) <> ","
    , "  \"symbols\": ["
      <> T.intercalate "," (map entryJson entries)
      <> (if null entries then "" else "\n  ")
      <> "]"
    , "}"
    ]
  where
    entryJson SymbolEntry {..} =
      "\n    {\"id\": " <> esc (unSymbolId symId)
      <> ", \"sort\": " <> esc (T.pack (show symSort))
      <> ", \"origin\": " <> esc (T.pack (show symOrigin)) <> "}"
    esc t = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t) <> "\""

readUtf8 :: FilePath -> IO Text
readUtf8 fp = TE.decodeUtf8With lenientDecode <$> BS.readFile fp

requireFilesOrStdin :: Bool -> [FilePath] -> IO ()
requireFilesOrStdin allowStdin files
  | allowStdin || not (null files) = pure ()
  | otherwise = dieUsage usageText

dieUsage :: Text -> IO a
dieUsage msg = do
  TIO.hPutStrLn stderr msg
  exitWith (ExitFailure 2)

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing  y = y

listToMaybeText :: [FilePath] -> Maybe Text
listToMaybeText (x : _) = Just (T.pack x)
listToMaybeText []      = Nothing

parseArgs :: CLIArgs -> [String] -> Either (ExitCode, Text) CLIArgs
parseArgs acc = \case
  [] -> Right acc
  ("--help" : _)    -> Left (ExitSuccess, usageText)
  ("-h" : _)        -> Left (ExitSuccess, usageText)
  ("--version" : _) -> Left (ExitSuccess, "strict " <> toolVersionText)
  ("-V" : _)        -> Left (ExitSuccess, "strict " <> toolVersionText)

  ("check" : rest)      | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdCheck }) rest
  ("lint" : rest)       | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdCheck }) rest
  ("compare" : rest)    | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdCompare }) rest
  ("dump-types" : rest) | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdDumpTypes }) rest
  ("harvest" : rest)    | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdHarvest }) rest
  ("rules" : rest)      | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdRules }) rest
  ("list-rules" : rest) | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdRules }) rest
  ("explain" : rest)    | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdExplain }) rest
  ("init" : rest)       | cliCmd acc == CmdCheck && null (cliFiles acc) -> parseArgs (acc { cliCmd = CmdInit }) rest

  ("--repo" : dir : rest) ->
    parseArgs (acc { cliRepoDir = Just dir }) rest
  ("--config" : cfg : rest) ->
    parseArgs (acc { cliConfigPath = Just cfg }) rest
  ("--format" : fmt : rest) ->
    case parseOutputFormat (T.pack fmt) of
      Right f -> parseArgs (acc { cliRender = (cliRender acc) { roFormat = f } }) rest
      Left e  -> Left (ExitFailure 2, e)
  ("--allow" : sel : rest) ->
    parseArgs (acc { cliRuleOverrides = cliRuleOverrides acc <> [LintLevelOverride (T.pack sel) LevelAllow] }) rest
  ("--warn" : sel : rest) ->
    parseArgs (acc { cliRuleOverrides = cliRuleOverrides acc <> [LintLevelOverride (T.pack sel) LevelWarn] }) rest
  ("--deny" : sel : rest) ->
    parseArgs (acc { cliRuleOverrides = cliRuleOverrides acc <> [LintLevelOverride (T.pack sel) LevelDeny] }) rest
  ("--forbid" : sel : rest) ->
    parseArgs (acc { cliRuleOverrides = cliRuleOverrides acc <> [LintLevelOverride (T.pack sel) LevelForbid] }) rest
  ("--select" : sel : rest) ->
    parseArgs (acc { cliSelectSelectors = cliSelectSelectors acc <> [T.pack sel] }) rest
  ("--profile" : p : rest) ->
    case parseRuleProfile (T.pack p) of
      Right prof -> parseArgs (acc { cliProfileOverride = Just prof }) rest
      Left e     -> Left (ExitFailure 2, e)
  ("--deny-warnings" : rest) ->
    parseArgs (acc { cliDenyWarnings = True }) rest
  ("--fix" : rest) ->
    parseArgs (acc { cliFix = True }) rest
  ("--fix-dry-run" : rest) ->
    parseArgs (acc { cliFix = True, cliFixDryRun = True }) rest
  ("--stdin" : rest) ->
    parseArgs (acc { cliStdin = True }) rest
  ("--stdin-filename" : nm : rest) ->
    parseArgs (acc { cliStdin = True, cliStdinName = nm }) rest
  ("--include" : pat : rest) ->
    parseArgs (acc { cliIncludeGlobs = cliIncludeGlobs acc <> [T.pack pat] }) rest
  ("--exclude" : pat : rest) ->
    parseArgs (acc { cliExcludeGlobs = cliExcludeGlobs acc <> [T.pack pat] }) rest
  ("--no-ignore" : rest) ->
    parseArgs (acc { cliNoIgnore = True }) rest
  ("--report-unused-directives" : rest) ->
    parseArgs (acc { cliReportUnusedDirectives = True }) rest
  ("--force" : rest) ->
    parseArgs (acc { cliForce = True }) rest
  ("--quiet" : rest) ->
    parseArgs (acc { cliQuiet = True, cliShowTiming = False }) rest
  ("-q" : rest) ->
    parseArgs (acc { cliQuiet = True, cliShowTiming = False }) rest
  ("--parser" : p : rest) ->
    case p of
      "chart-nf"  -> parseArgs (acc { cliParser = UseChartNF }) rest
      "sr-greedy" -> parseArgs (acc { cliParser = UseShiftReduce 1 }) rest
      "sr-beam"   -> parseArgs (acc { cliParser = UseShiftReduce 16 }) rest
      _           -> Left (ExitFailure 2, "Unknown --parser mode: " <> T.pack p <> " (expected chart-nf|sr-greedy|sr-beam)")
  ("--discourse" : d : rest) ->
    case d of
      "centering-qud" -> parseArgs (acc { cliDiscourse = UseCenteringQUD }) rest
      "entity-grid"   -> parseArgs (acc { cliDiscourse = UseEntityGrid }) rest
      "both"          -> parseArgs (acc { cliDiscourse = UseHybridDiscourse }) rest
      _               -> Left (ExitFailure 2, "Unknown --discourse mode: " <> T.pack d)
  ("--structure" : s : rest) ->
    case s of
      "jaccard-gini" -> parseArgs (acc { cliStructure = UseJaccardGini }) rest
      "jsd"          -> parseArgs (acc { cliStructure = UseSortalJSD }) rest
      "both"         -> parseArgs (acc { cliStructure = UseHybridStructure }) rest
      _              -> Left (ExitFailure 2, "Unknown --structure mode: " <> T.pack s)
  ("--no-color" : rest) ->
    parseArgs (acc { cliRender = (cliRender acc) { roUseColor = False } }) rest
  ("--brief" : rest) ->
    parseArgs (acc { cliRender = (cliRender acc) { roShowExplanations = False, roShowPatches = False } }) rest

  (opt : [])
    | opt `elem` ["--repo", "--config", "--format", "--allow", "--warn", "--deny", "--forbid", "--select", "--profile", "--stdin-filename", "--include", "--exclude", "--parser", "--discourse", "--structure"] ->
        Left (ExitFailure 2, "Option `" <> T.pack opt <> "` requires an argument.")
  (flag : _)
    | "-" `T.isPrefixOf` T.pack flag ->
        Left (ExitFailure 2, "Unrecognized flag: " <> T.pack flag <> "\n\n" <> usageText)
  (file : rest) ->
    parseArgs (acc { cliFiles = cliFiles acc <> [file] }) rest

usageText :: Text
usageText = T.unlines
  [ "Usage: strict <command> [options] <files|dirs...>"
  , ""
  , "STRICT -- Syntactic Type-checker for Relational Inference, Collocation, and Terminology"
  , ""
  , "Commands:"
  , "  check <paths...>       Type-check Markdown files or directories (default)"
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
  , "  --warn <SELECTOR>                      Downgrade matching rule(s) to warnings"
  , "  --deny <SELECTOR>                      Promote matching rule(s) to errors"
  , "  --forbid <SELECTOR>                    Enforce as non-suppressible error"
  , "  --deny-warnings                        Treat all warnings as errors (exit code 1)"
  , "  --include <glob>                       Override file include glob (repeatable)"
  , "  --exclude <glob>                       Append file exclude glob (repeatable)"
  , "  --no-ignore                            Bypass [files] exclude globs during dir walk"
  , "  --report-unused-directives             Warn on unused `<!-- strict-disable* -->` comments"
  , ""
  , "Execution & Output Options:"
  , "  --repo <dir>                           Harvest closed-world signature \\Gamma_ext from repo"
  , "  --format <text|compact|json|sarif|github>  Diagnostic output format (default: text)"
  , "  --fix                                  Apply safe deterministic rewrites in-place"
  , "  --fix-dry-run                          Preview safe rewrites as a unified-style diff"
  , "  --stdin [--stdin-filename <name>]      Read Markdown prose from stdin"
  , "  --parser <chart-nf|sr-greedy|sr-beam>  Select categorial parser"
  , "  --discourse <centering-qud|entity-grid|both>"
  , "  --structure <jaccard-gini|jsd|both>"
  , "  --brief                                Compact single-line compiler diagnostics"
  , "  --no-color                             Disable ANSI escape sequences"
  , "  -q, --quiet                            Suppress non-diagnostic status lines"
  , "  -V, --version                          Print STRICT version"
  , "  -h, --help                             Show this help message"
  ]
