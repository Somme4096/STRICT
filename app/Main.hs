module Main (main) where

import Control.Monad (forM, when)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Strict.Diagnostics.Render
import Strict.Env.Harvester
import Strict.Env.SymbolTable
import Strict.Pipeline
import Strict.Semantics.Sort (unSymbolId)
import Strict.Types.Span
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
  = CmdCheck
  | CmdCompare
  | CmdDumpTypes
  | CmdHarvest
  deriving stock (Eq, Show)

data CLIArgs = CLIArgs
  { cliCmd       :: !Command
  , cliFiles     :: ![FilePath]
  , cliRepoDir   :: !(Maybe FilePath)
  , cliConfig    :: !PipelineConfig
  , cliRender    :: !RenderOptions
  , cliShowTiming:: !Bool
  }
  deriving stock (Eq, Show)

defaultCLI :: CLIArgs
defaultCLI = CLIArgs
  { cliCmd        = CmdCheck
  , cliFiles      = []
  , cliRepoDir    = Nothing
  , cliConfig     = defaultPipelineConfig
  , cliRender     = defaultRenderOptions
  , cliShowTiming = True
  }

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  rawArgs <- getArgs
  case parseArgs defaultCLI rawArgs of
    Left helpOrErr -> do
      TIO.putStrLn helpOrErr
      if "Usage:" `T.isPrefixOf` helpOrErr then exitSuccess else exitFailure
    Right CLIArgs {..} -> do
      t0 <- getCurrentTime
      mExplicitTbl <- case cliRepoDir of
        Just dir -> Just <$> harvestRepository dir
        Nothing  -> pure Nothing

      let resolveTblForFile fp = case mExplicitTbl of
            Just tbl -> pure tbl
            Nothing  -> snd <$> discoverAndHarvestSignature fp

      case cliCmd of
        CmdHarvest -> do
          let target = maybe "." id cliRepoDir
          tbl <- harvestRepository target
          let entries = Map.elems (stByExact tbl)
          if null entries
            then do
              TIO.hPutStrLn stderr $
                "error[E000]: Empty exogenous signature \\Gamma_ext in '" <> T.pack target
                <> "' (no source declarations or strict.toml found)."
              exitFailure
            else do
              TIO.putStrLn $
                "Harvested " <> T.pack (show (length entries)) <> " symbols into \\Gamma_ext:"
              mapM_ (\e -> TIO.putStrLn $
                "  " <> unSymbolId (symId e) <> " :: " <> T.pack (show (symSort e))
                <> "  (" <> T.pack (show (symOrigin e)) <> ")") entries

        CmdDumpTypes -> do
          requireFiles cliFiles
          mapM_ (\fp -> do
            symTbl <- resolveTblForFile fp
            doc    <- readUtf8 fp
            TIO.putStrLn (renderTypeDump symTbl fp doc)) cliFiles

        CmdCompare -> do
          requireFiles cliFiles
          forM cliFiles (\fp -> do
            symTbl <- resolveTblForFile fp
            when (Map.null (stByExact symTbl)) $ do
              TIO.hPutStrLn stderr $
                "error[E000]: Cannot compare '" <> T.pack fp
                <> "' under empty exogenous signature \\Gamma_ext = \\emptyset."
              exitFailure
            doc <- readUtf8 fp
            let cmp = compareAlgorithmsOnDoc symTbl fp doc
            TIO.putStrLn (renderComparisonReport fp cmp)) >>= \_ -> pure ()
          t1 <- getCurrentTime
          when cliShowTiming $
            putStrLn $ "Completed comparative evaluation in " <> show (diffUTCTime t1 t0)

        CmdCheck -> do
          requireFiles cliFiles
          reports <- forM cliFiles $ \fp -> do
            symTbl <- resolveTblForFile fp
            doc    <- readUtf8 fp
            let rep = analyzeDocument cliConfig symTbl fp doc
            TIO.putStr (renderDiagnostics cliRender doc (frDiagnostics rep))
            pure rep
          t1 <- getCurrentTime
          when cliShowTiming $
            putStrLn $
              "Checked " <> show (length cliFiles) <> " file(s) against "
              <> show (sum (map frSymbolCount reports)) <> " scoped symbols in "
              <> show (diffUTCTime t1 t0) <> "."
          let totalErrors =
                length
                  [ d
                  | r <- reports
                  , d <- frDiagnostics r
                  , diagSeverity d == SevError
                  ]
          if totalErrors > 0 then exitFailure else exitSuccess

readUtf8 :: FilePath -> IO Text
readUtf8 fp = TE.decodeUtf8With lenientDecode <$> BS.readFile fp

requireFiles :: [FilePath] -> IO ()
requireFiles [] = do
  TIO.putStrLn usageText
  exitFailure
requireFiles _ = pure ()

parseArgs :: CLIArgs -> [String] -> Either Text CLIArgs
parseArgs acc = \case
  [] -> Right acc
  ("--help" : _) -> Left usageText
  ("-h" : _)     -> Left usageText
  ("check" : rest)      -> parseArgs (acc { cliCmd = CmdCheck }) rest
  ("lint" : rest)       -> parseArgs (acc { cliCmd = CmdCheck }) rest
  ("compare" : rest)    -> parseArgs (acc { cliCmd = CmdCompare }) rest
  ("dump-types" : rest) -> parseArgs (acc { cliCmd = CmdDumpTypes }) rest
  ("harvest" : rest)    -> parseArgs (acc { cliCmd = CmdHarvest }) rest
  ("--repo" : dir : rest) ->
    parseArgs (acc { cliRepoDir = Just dir }) rest
  ("--parser" : p : rest) ->
    case p of
      "chart-nf"  -> parseArgs (acc { cliConfig = (cliConfig acc) { pcParser = UseChartNF } }) rest
      "sr-greedy" -> parseArgs (acc { cliConfig = (cliConfig acc) { pcParser = UseShiftReduce 1 } }) rest
      "sr-beam"   -> parseArgs (acc { cliConfig = (cliConfig acc) { pcParser = UseShiftReduce 16 } }) rest
      _           -> Left ("Unknown --parser mode: " <> T.pack p <> " (expected chart-nf|sr-greedy|sr-beam)")
  ("--discourse" : d : rest) ->
    case d of
      "centering-qud" -> parseArgs (acc { cliConfig = (cliConfig acc) { pcDiscourse = UseCenteringQUD } }) rest
      "entity-grid"   -> parseArgs (acc { cliConfig = (cliConfig acc) { pcDiscourse = UseEntityGrid } }) rest
      "both"          -> parseArgs (acc { cliConfig = (cliConfig acc) { pcDiscourse = UseHybridDiscourse } }) rest
      _               -> Left ("Unknown --discourse mode: " <> T.pack d)
  ("--structure" : s : rest) ->
    case s of
      "jaccard-gini" -> parseArgs (acc { cliConfig = (cliConfig acc) { pcStructure = UseJaccardGini } }) rest
      "jsd"          -> parseArgs (acc { cliConfig = (cliConfig acc) { pcStructure = UseSortalJSD } }) rest
      "both"         -> parseArgs (acc { cliConfig = (cliConfig acc) { pcStructure = UseHybridStructure } }) rest
      _              -> Left ("Unknown --structure mode: " <> T.pack s)
  ("--no-color" : rest) ->
    parseArgs (acc { cliRender = (cliRender acc) { roUseColor = False } }) rest
  ("--brief" : rest) ->
    parseArgs (acc { cliRender = (cliRender acc) { roShowExplanations = False, roShowPatches = False } }) rest
  (flag : _)
    | "-" `T.isPrefixOf` T.pack flag ->
        Left ("Unrecognized flag: " <> T.pack flag <> "\n\n" <> usageText)
  (file : rest) ->
    parseArgs (acc { cliFiles = cliFiles acc <> [file] }) rest

usageText :: Text
usageText = T.unlines
  [ "Usage: strict [check|compare|dump-types|harvest] [options] <files...>"
  , ""
  , "STRICT — Syntactic Type-checker for Relational Inference, Collocation, and Terminology"
  , ""
  , "Commands:"
  , "  check <files...>       Type-check and lint technical Markdown/prose (default)"
  , "  compare <files...>     Run head-to-head algorithmic comparison & telemetry"
  , "  dump-types <files...>  Inspect CCG supertags, SemSig LFs, Centering/QUD, and Entity Grids"
  , "  harvest --repo <dir>   Inspect static symbol table \\Gamma harvested from a repository"
  , ""
  , "Options:"
  , "  --repo <dir>                           Harvest closed-world signature \\Gamma from repo"
  , "  --parser <chart-nf|sr-greedy|sr-beam>  Select categorial parser"
  , "  --discourse <centering-qud|entity-grid|both>"
  , "  --structure <jaccard-gini|jsd|both>"
  , "  --brief                                Compact single-line compiler diagnostics"
  , "  --no-color                             Disable ANSI escape sequences"
  ]
