{-# LANGUAGE NamedFieldPuns #-}

-- | Thin I/O entry point for the @strict@ executable.
module Main (main) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Paths_strict (version)
import Strict.CLI
import Strict.Config
  ( DiscoveryError
  , StrictConfig (..)
  , discoverTargetFiles
  , renderDiscoveryError
  , scaffoldStrictToml
  )
import Strict.Diagnostics.Explain (renderRuleExplanation, renderRulesTable)
import Strict.Diagnostics.Fix
  ( FixResult (..)
  , applySafeFixes
  , frAppliedCount
  , frSkippedCount
  , renderFixDiff
  )
import Strict.Diagnostics.Render
  ( OutputFormat (..)
  , RenderOptions (..)
  , SeverityCounts (..)
  , countSeverities
  , defaultRenderOptions
  , renderDiagnostics
  , renderReportsJson
  , renderReportsSarif
  )
import Strict.Env.Harvester
  ( HarvesterError
  , ProjectContext (..)
  , discoverProjectContext
  , harvestRepositoryChecked
  , renderHarvesterError
  )
import Strict.Env.SymbolTable (SymbolEntry (..), SymbolTable (..))
import Strict.Pipeline
  ( FileReport (..)
  , PipelineConfig (..)
  , analyzeDocument
  , compareAlgorithmsOnDoc
  , renderComparisonReport
  , renderTypeDump
  )
import Strict.Semantics.Sort (ontoSortName, unSymbolId)
import Strict.Types.Span (LintSelectorError, renderLintSelectorError)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stderr, stdout, utf8)

-- | Structured top-level application failures mapped to deterministic exit codes.
data AppError
  = AppCliError !CliParseError
  | AppHarvesterError !HarvesterError
  | AppDiscoveryError !DiscoveryError
  | AppSelectorError !LintSelectorError
  | AppExplainError !LintSelectorError
  | AppIoError !FilePath !Text
  | AppEmptySignature !FilePath
  | AppInitExists !FilePath
  | AppUsageError !Text
  deriving stock (Eq, Show)

-- | Map an 'AppError' to the executable's process exit code.
appErrorExitCode :: AppError -> ExitCode
appErrorExitCode = \case
  AppCliError {}       -> ExitFailure 2
  AppHarvesterError {} -> ExitFailure 2
  AppDiscoveryError {} -> ExitFailure 2
  AppSelectorError {}  -> ExitFailure 2
  AppExplainError {}   -> ExitFailure 2
  AppIoError {}        -> ExitFailure 2
  AppEmptySignature {} -> ExitFailure 1
  AppInitExists {}     -> ExitFailure 2
  AppUsageError {}     -> ExitFailure 2

-- | Render an 'AppError' into human-readable stderr diagnostic text.
renderAppError :: AppError -> Text
renderAppError = \case
  AppCliError cliErr ->
    renderCliParseError cliErr
  AppHarvesterError harvErr ->
    renderHarvesterError harvErr
  AppDiscoveryError discErr ->
    renderDiscoveryError discErr
  AppSelectorError selErr ->
    renderLintSelectorError selErr
  AppExplainError selErr ->
    renderLintSelectorError selErr
  AppIoError fp msg ->
    "I/O error on `" <> T.pack fp <> "`: " <> msg
  AppEmptySignature target ->
    "error[E000]: Empty exogenous signature \\Gamma_ext in '"
      <> T.pack target
      <> "' (no source declarations, build manifest, or strict.toml found)."
  AppInitExists outFile ->
    "`" <> T.pack outFile <> "` already exists (pass `--force` to overwrite)."
  AppUsageError msg ->
    msg

data FileOutcome = FileOutcome
  { foText   :: !Text
  , foReport :: !FileReport
  }
  deriving stock (Eq, Show)

toolVersionText :: Text
toolVersionText = formatToolVersion version

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  rawArgs <- getArgs
  case parseCliArgs rawArgs of
    Left cliErr ->
      exitWithError (AppCliError cliErr)
    Right ActionHelp -> do
      TIO.putStr usageText
      exitSuccess
    Right ActionVersion -> do
      let renderOpts = defaultRenderOptions { roUseColor = "--no-color" `notElem` rawArgs }
      TIO.putStr (renderVersionBanner renderOpts version)
      exitSuccess
    Right (ActionRun cli) -> do
      t0 <- getCurrentTime
      res <- runCliCommand cli t0
      case res of
        Left appErr    -> exitWithError appErr
        Right exitCode -> exitWith exitCode

exitWithError :: AppError -> IO a
exitWithError appErr = do
  TIO.hPutStrLn stderr (renderAppError appErr)
  exitWith (appErrorExitCode appErr)

runCliCommand :: CLIArgs -> UTCTime -> IO (Either AppError ExitCode)
runCliCommand cli t0 = case cliCmd cli of
  CmdExplain -> case runExplain (cliInput cli) of
    Left err -> pure (Left err)
    Right out -> do
      TIO.putStr out
      pure (Right ExitSuccess)

  CmdRules -> do
    ctxRes <- discoverProjectContext (cliRepoDir cli) (cliConfigPath cli) "."
    case ctxRes of
      Left harvErr -> pure (Left (AppHarvesterError harvErr))
      Right ProjectContext { pcConfig } ->
        case mergeCliConfig cli pcConfig of
          Left selErr -> pure (Left (AppSelectorError selErr))
          Right merged -> do
            TIO.putStr (renderRulesTable (scRules merged))
            pure (Right ExitSuccess)

  CmdInit -> do
    let targetDir = case cliRepoDir cli of
          Just dir -> dir
          Nothing  -> "."
        outFile   = targetDir </> "strict.toml"
    exists <- doesFileExist outFile
    if exists && not (cliForce cli)
      then pure (Left (AppInitExists outFile))
      else do
        tblRes <- harvestRepositoryChecked targetDir
        case tblRes of
          Left harvErr -> pure (Left (AppHarvesterError harvErr))
          Right tbl -> do
            let entries = sortOn symId (Map.elems (stByExact tbl))
                pairs   =
                  [ (unSymbolId (symId e), ontoSortName (symSort e))
                  | e <- entries
                  ]
                tomlTxt = scaffoldStrictToml pairs
            writeRes <- writeUtf8Checked outFile tomlTxt
            case writeRes of
              Left err -> pure (Left err)
              Right () -> do
                TIO.putStrLn
                  ( "Created `"
                      <> T.pack outFile
                      <> "` seeded with "
                      <> T.pack (show (length pairs))
                      <> " discovered symbols."
                  )
                pure (Right ExitSuccess)

  CmdHarvest -> do
    let target = case cliRepoDir cli of
          Just dir -> dir
          Nothing  -> "."
    ctxRes <- discoverProjectContext (Just target) (cliConfigPath cli) target
    case ctxRes of
      Left harvErr -> pure (Left (AppHarvesterError harvErr))
      Right ProjectContext { pcSymbols } -> do
        let entries = sortOn symId (Map.elems (stByExact pcSymbols))
        case entries of
          [] -> pure (Left (AppEmptySignature target))
          (firstEntry : restEntries) -> do
            let nonEmptyEntries = firstEntry : restEntries
            case roFormat (cliRender cli) of
              FmtJson    -> TIO.putStr (renderHarvestJson nonEmptyEntries)
              FmtText    -> TIO.putStr (renderHarvestText nonEmptyEntries)
              FmtCompact -> TIO.putStr (renderHarvestText nonEmptyEntries)
              FmtSarif   -> TIO.putStr (renderHarvestText nonEmptyEntries)
              FmtGithub  -> TIO.putStr (renderHarvestText nonEmptyEntries)
            pure (Right ExitSuccess)

  CmdDumpTypes -> case requireFiles (cliInput cli) of
    Left err -> pure (Left err)
    Right (firstFile :| restFiles) -> do
      res <- mapEitherM_ (dumpOneFile cli) (firstFile : restFiles)
      pure (fmap (\() -> ExitSuccess) res)

  CmdCompare -> case requireFiles (cliInput cli) of
    Left err -> pure (Left err)
    Right (firstFile :| restFiles) -> do
      res <- mapEitherM_ (compareOneFile cli) (firstFile : restFiles)
      case res of
        Left err -> pure (Left err)
        Right () -> do
          t1 <- getCurrentTime
          when (cliShowTiming cli && not (cliQuiet cli)) $
            putStrLn $ "Completed comparative evaluation in " <> show (diffUTCTime t1 t0)
          pure (Right ExitSuccess)

  CmdCheck -> case cliInput cli of
    InputStdin stdinName ->
      runStdinCheck cli stdinName
    InputFiles [] ->
      pure (Left (AppUsageError usageText))
    InputFiles (firstFile : restFiles) ->
      runFileCheck cli (firstFile :| restFiles) t0

runExplain :: InputMode -> Either AppError Text
runExplain = \case
  InputFiles rawArgs -> case rawArgs of
    [] ->
      Left (AppUsageError "Usage: strict explain <CODE|SLUG|BAND>")
    (rawQuery : extraArgs) -> case extraArgs of
      [] ->
        let query = T.pack rawQuery
        in if T.null (T.strip query)
             then Left (AppUsageError "Usage: strict explain <CODE|SLUG|BAND>")
             else mapLeft AppExplainError (renderRuleExplanation query)
      (extraQ : restExtras) ->
        let extras = T.unwords (map T.pack (extraQ : restExtras))
        in Left
             ( AppUsageError
                 ( "Unexpected extra argument(s) for `explain`: "
                     <> extras
                     <> "\nUsage: strict explain <CODE|SLUG|BAND>"
                 )
             )
  InputStdin stdinName ->
    Left
      ( AppUsageError
          ( "`explain` does not accept `--stdin` ("
              <> T.pack stdinName
              <> ").\nUsage: strict explain <CODE|SLUG|BAND>"
          )
      )

dumpOneFile :: CLIArgs -> FilePath -> IO (Either AppError ())
dumpOneFile cli fp = do
  ctxRes <- discoverProjectContext (cliRepoDir cli) (cliConfigPath cli) fp
  case ctxRes of
    Left harvErr -> pure (Left (AppHarvesterError harvErr))
    Right ProjectContext { pcSymbols } -> do
      docRes <- readUtf8Checked fp
      case docRes of
        Left err  -> pure (Left err)
        Right doc -> do
          TIO.putStrLn (renderTypeDump pcSymbols fp doc)
          pure (Right ())

compareOneFile :: CLIArgs -> FilePath -> IO (Either AppError ())
compareOneFile cli fp = do
  ctxRes <- discoverProjectContext (cliRepoDir cli) (cliConfigPath cli) fp
  case ctxRes of
    Left harvErr -> pure (Left (AppHarvesterError harvErr))
    Right ProjectContext { pcSymbols } ->
      if Map.null (stByExact pcSymbols)
        then pure (Left (AppEmptySignature fp))
        else do
          docRes <- readUtf8Checked fp
          case docRes of
            Left err  -> pure (Left err)
            Right doc -> do
              let cmp = compareAlgorithmsOnDoc pcSymbols fp doc
              TIO.putStrLn (renderComparisonReport fp cmp)
              pure (Right ())

runStdinCheck :: CLIArgs -> FilePath -> IO (Either AppError ExitCode)
runStdinCheck cli stdinName = do
  docRes <- readStdinChecked stdinName
  case docRes of
    Left err -> pure (Left err)
    Right doc0 -> do
      ctxRes <- discoverProjectContext (cliRepoDir cli) (cliConfigPath cli) stdinName
      case ctxRes of
        Left harvErr -> pure (Left (AppHarvesterError harvErr))
        Right ProjectContext { pcConfig, pcSymbols } ->
          case mergeCliConfig cli pcConfig of
            Left selErr -> pure (Left (AppSelectorError selErr))
            Right cfg -> do
              let pipeCfg = makePipelineConfig cli cfg
                  rep0    = analyzeDocument pipeCfg pcSymbols stdinName doc0
              case cliFixMode cli of
                NoFix -> do
                  emitCheckOutputs (cliRender cli) toolVersionText [FileOutcome doc0 rep0]
                  pure (Right (reportsExitCode [rep0]))
                FixDryRun -> do
                  let fixRes  = applySafeFixes doc0 (frDiagnostics rep0)
                      diffTxt = renderFixDiff stdinName doc0 (frFixedText fixRes)
                  unless (T.null diffTxt) (TIO.putStr diffTxt)
                  pure (Right (reportsExitCode [rep0]))
                FixInPlace -> do
                  let fixRes = applySafeFixes doc0 (frDiagnostics rep0)
                      doc1   = frFixedText fixRes
                  TIO.putStr doc1
                  let repFinal =
                        if frAppliedCount fixRes > 0
                          then analyzeDocument pipeCfg pcSymbols stdinName doc1
                          else rep0
                  pure (Right (reportsExitCode [repFinal]))

runFileCheck :: CLIArgs -> NonEmpty FilePath -> UTCTime -> IO (Either AppError ExitCode)
runFileCheck cli (firstFile :| restFiles) t0 = do
  let inputPaths = firstFile : restFiles
  probeRes <- discoverProjectContext (cliRepoDir cli) (cliConfigPath cli) firstFile
  case probeRes of
    Left harvErr -> pure (Left (AppHarvesterError harvErr))
    Right probeCtx ->
      case mergeCliConfig cli (pcConfig probeCtx) of
        Left selErr -> pure (Left (AppSelectorError selErr))
        Right mergedProbeCfg -> do
          targetRes <- discoverTargetFiles (scFiles mergedProbeCfg) (cliNoIgnore cli) inputPaths
          case targetRes of
            Left discErr -> pure (Left (AppDiscoveryError discErr))
            Right [] -> do
              case roFormat (cliRender cli) of
                FmtJson    -> TIO.putStr (renderReportsJson toolVersionText [])
                FmtSarif   -> TIO.putStr (renderReportsSarif toolVersionText [])
                FmtText    -> unless (cliQuiet cli) (TIO.putStrLn "No matching target files found.")
                FmtCompact -> pure ()
                FmtGithub  -> pure ()
              pure (Right ExitSuccess)
            Right (tf1 : tfs) -> do
              let targetFiles = tf1 : tfs
                  resolveFileCtx fp = case cliRepoDir cli of
                    Just {} -> pure (Right probeCtx)
                    Nothing -> mapLeft AppHarvesterError <$> discoverProjectContext Nothing (cliConfigPath cli) fp
              outcomesRes <- mapEitherM (checkOneFile cli resolveFileCtx) targetFiles
              case outcomesRes of
                Left err -> pure (Left err)
                Right outcomes -> do
                  let reports = map foReport outcomes
                  case cliFixMode cli of
                    NoFix      -> emitCheckOutputs (cliRender cli) toolVersionText outcomes
                    FixInPlace -> emitCheckOutputs (cliRender cli) toolVersionText outcomes
                    FixDryRun  -> pure ()
                  t1 <- getCurrentTime
                  let shouldPrintTiming =
                        cliShowTiming cli
                          && not (cliQuiet cli)
                          && isTextFormat (roFormat (cliRender cli))
                          && notDryRun (cliFixMode cli)
                  when shouldPrintTiming $
                    putStrLn $
                      "Checked "
                        <> show (length reports)
                        <> " file(s) against "
                        <> show (sum (map frSymbolCount reports))
                        <> " scoped symbols in "
                        <> show (diffUTCTime t1 t0)
                        <> "."
                  pure (Right (reportsExitCode reports))

checkOneFile
  :: CLIArgs
  -> (FilePath -> IO (Either AppError ProjectContext))
  -> FilePath
  -> IO (Either AppError FileOutcome)
checkOneFile cli resolveFileCtx fp = do
  ctxRes <- resolveFileCtx fp
  case ctxRes of
    Left err -> pure (Left err)
    Right ProjectContext { pcConfig, pcSymbols } ->
      case mergeCliConfig cli pcConfig of
        Left selErr -> pure (Left (AppSelectorError selErr))
        Right cfg -> do
          docRes <- readUtf8Checked fp
          case docRes of
            Left err -> pure (Left err)
            Right doc0 -> do
              let pipeCfg = makePipelineConfig cli cfg
                  rep0    = analyzeDocument pipeCfg pcSymbols fp doc0
              case cliFixMode cli of
                NoFix ->
                  pure (Right FileOutcome { foText = doc0, foReport = rep0 })
                FixDryRun -> do
                  let fixRes  = applySafeFixes doc0 (frDiagnostics rep0)
                      diffTxt = renderFixDiff fp doc0 (frFixedText fixRes)
                  unless (T.null diffTxt) (TIO.putStr diffTxt)
                  pure (Right FileOutcome { foText = doc0, foReport = rep0 })
                FixInPlace -> do
                  let fixRes = applySafeFixes doc0 (frDiagnostics rep0)
                      doc1   = frFixedText fixRes
                  if frAppliedCount fixRes > 0
                    then do
                      writeRes <- writeUtf8Checked fp doc1
                      case writeRes of
                        Left err -> pure (Left err)
                        Right () -> do
                          unless (cliQuiet cli) $
                            TIO.hPutStrLn stderr $
                              "fixed "
                                <> T.pack fp
                                <> ": applied "
                                <> T.pack (show (frAppliedCount fixRes))
                                <> " safe rewrite(s), skipped "
                                <> T.pack (show (frSkippedCount fixRes))
                                <> " manual diagnostic(s)"
                          let repFinal = analyzeDocument pipeCfg pcSymbols fp doc1
                          pure (Right FileOutcome { foText = doc1, foReport = repFinal })
                    else
                      pure (Right FileOutcome { foText = doc0, foReport = rep0 })

emitCheckOutputs :: RenderOptions -> Text -> [FileOutcome] -> IO ()
emitCheckOutputs opts toolVer outcomes =
  let reports = map foReport outcomes
  in case roFormat opts of
       FmtJson  -> TIO.putStr (renderReportsJson toolVer reports)
       FmtSarif -> TIO.putStr (renderReportsSarif toolVer reports)
       FmtText  ->
         mapM_
           (\FileOutcome { foText, foReport } ->
              TIO.putStr (renderDiagnostics opts foText (frDiagnostics foReport)))
           outcomes
       FmtCompact ->
         mapM_
           (\FileOutcome { foText, foReport } ->
              let out = renderDiagnostics opts foText (frDiagnostics foReport)
              in unless (T.null out) (TIO.putStr out))
           outcomes
       FmtGithub ->
         mapM_
           (\FileOutcome { foText, foReport } ->
              let out = renderDiagnostics opts foText (frDiagnostics foReport)
              in unless (T.null out) (TIO.putStr out))
           outcomes

renderHarvestText :: [SymbolEntry] -> Text
renderHarvestText entries =
  T.unlines $
    ("Harvested " <> T.pack (show (length entries)) <> " symbols into \\Gamma_ext:")
      : [ "  "
            <> unSymbolId (symId e)
            <> " :: "
            <> ontoSortName (symSort e)
            <> "  ("
            <> T.pack (show (symOrigin e))
            <> ")"
        | e <- entries
        ]

reportsExitCode :: [FileReport] -> ExitCode
reportsExitCode reports =
  let SeverityCounts { scErrors } = countSeverities (concatMap frDiagnostics reports)
  in if scErrors > 0
       then ExitFailure 1
       else ExitSuccess

isTextFormat :: OutputFormat -> Bool
isTextFormat = \case
  FmtText    -> True
  FmtCompact -> False
  FmtJson    -> False
  FmtSarif   -> False
  FmtGithub  -> False

notDryRun :: FixMode -> Bool
notDryRun = \case
  NoFix      -> True
  FixInPlace -> True
  FixDryRun  -> False

makePipelineConfig :: CLIArgs -> StrictConfig -> PipelineConfig
makePipelineConfig
  CLIArgs
    { cliParser
    , cliDiscourse
    , cliStructure
    , cliReportUnusedDirectives
    }
  cfg =
  PipelineConfig
    { pcParser                 = cliParser
    , pcDiscourse              = cliDiscourse
    , pcStructure              = cliStructure
    , pcMeasureRawCKY          = False
    , pcStrictConfig           = cfg
    , pcReportUnusedDirectives = cliReportUnusedDirectives
    }

requireFiles :: InputMode -> Either AppError (NonEmpty FilePath)
requireFiles = \case
  InputFiles [] ->
    Left (AppUsageError usageText)
  InputFiles (firstFile : restFiles) ->
    Right (firstFile :| restFiles)
  InputStdin stdinName ->
    Left
      ( AppUsageError
          ( "`--stdin` ("
              <> T.pack stdinName
              <> ") is only supported with `check`.\n\n"
              <> usageText
          )
      )

readUtf8Checked :: FilePath -> IO (Either AppError Text)
readUtf8Checked fp = do
  bytesRes <- try @IOException (BS.readFile fp)
  pure $ case bytesRes of
    Left ioErr ->
      Left (AppIoError fp (T.pack (displayException ioErr)))
    Right rawBytes -> case TE.decodeUtf8' rawBytes of
      Left decErr ->
        Left (AppIoError fp ("Invalid UTF-8 encoding: " <> T.pack (displayException decErr)))
      Right txt ->
        Right txt

readStdinChecked :: FilePath -> IO (Either AppError Text)
readStdinChecked stdinLabel = do
  bytesRes <- try @IOException BS.getContents
  pure $ case bytesRes of
    Left ioErr ->
      Left (AppIoError stdinLabel (T.pack (displayException ioErr)))
    Right rawBytes -> case TE.decodeUtf8' rawBytes of
      Left decErr ->
        Left (AppIoError stdinLabel ("Invalid UTF-8 encoding: " <> T.pack (displayException decErr)))
      Right txt ->
        Right txt

writeUtf8Checked :: FilePath -> Text -> IO (Either AppError ())
writeUtf8Checked fp content = do
  writeRes <- try @IOException (BS.writeFile fp (TE.encodeUtf8 content))
  pure $ case writeRes of
    Left ioErr -> Left (AppIoError fp (T.pack (displayException ioErr)))
    Right ()   -> Right ()

mapEitherM :: (a -> IO (Either e b)) -> [a] -> IO (Either e [b])
mapEitherM action = go []
  where
    go accRev = \case
      [] -> pure (Right (reverse accRev))
      (x : xs) -> do
        res <- action x
        case res of
          Left err -> pure (Left err)
          Right y  -> go (y : accRev) xs

mapEitherM_ :: (a -> IO (Either e ())) -> [a] -> IO (Either e ())
mapEitherM_ action = \case
  [] -> pure (Right ())
  (x : xs) -> do
    res <- action x
    case res of
      Left err -> pure (Left err)
      Right () -> mapEitherM_ action xs

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = \case
  Left e  -> Left (f e)
  Right x -> Right x
