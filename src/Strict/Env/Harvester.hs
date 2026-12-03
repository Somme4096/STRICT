{-# LANGUAGE NamedFieldPuns #-}

-- | Exogenous static signature (\Sigma / \Gamma_{ext}) harvester for repository
-- source declarations, polyglot project manifests, and `strict.toml` manifests.
--
-- Soundness invariant: prose documents and inline Markdown `code` spans NEVER
-- insert entries into \Gamma_{ext}. Every symbol in \Gamma_{ext} originates
-- strictly from an external declaration AST/header, build manifest, or `strict.toml`.
module Strict.Env.Harvester
  ( HarvesterError (..)
  , renderHarvesterError
  , ProjectContext (..)
  , SourceLanguage (..)
  , sourceLanguageFromExt
  , CommentLexState (..)
  , stripSourceComments
  , WalkPhase (..)
  , ManifestSectionState (..)
  , harvestRepository
  , harvestRepositoryChecked
  , harvestRepositoryWith
  , harvestRepositoryWithChecked
  , discoverAndHarvestSignature
  , discoverProjectContext
  , stripLineComment
  , extractDecls
  , parseGlossaryToml
  , glossaryEntriesFromConfig
  , parseCabalManifestTargets
  , parsePackageJsonTargets
  , parsePyprojectTargets
  , parseGoModTargets
  ) where

import Control.Exception (IOException, displayException, try)
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Strict.Config
import Strict.Env.SymbolTable
import Strict.Semantics.Sort
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (makeRelative, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)

-- | Explicit failure modes during repository discovery, config parsing, and harvesting.
data HarvesterError
  = ExplicitRepoNotFound !FilePath
  | ExplicitConfigNotFound !FilePath
  | HarvesterConfigError !ConfigParseError
  | HarvesterIOError !FilePath !Text
  deriving stock (Eq, Show)

-- | Render a 'HarvesterError' into human-readable text.
renderHarvesterError :: HarvesterError -> Text
renderHarvesterError = \case
  ExplicitRepoNotFound dir ->
    "Explicit --repo directory does not exist: " <> T.pack dir
  ExplicitConfigNotFound fp ->
    "Config file does not exist: " <> T.pack fp
  HarvesterConfigError cfgErr ->
    renderConfigParseError cfgErr
  HarvesterIOError fp msg ->
    "I/O error reading \"" <> T.pack fp <> "\": " <> msg

-- | Discovered repository context combining root path, parsed config, and \Gamma_{ext}.
data ProjectContext = ProjectContext
  { pcRoot    :: !(Maybe FilePath)
  , pcConfig  :: !StrictConfig
  , pcSymbols :: !SymbolTable
  }
  deriving stock (Eq, Show)

-- | Supported source-code languages for comment lexing and declaration extraction.
data SourceLanguage
  = LangHaskell
  | LangRust
  | LangZig
  | LangPython
  | LangGo
  | LangJsTs
  | LangCFamily
  deriving stock (Eq, Ord, Enum, Bounded, Show)

sourceLanguageMap :: Map String SourceLanguage
sourceLanguageMap = Map.fromList
  [ (".hs",  LangHaskell)
  , (".lhs", LangHaskell)
  , (".rs",  LangRust)
  , (".zig", LangZig)
  , (".py",  LangPython)
  , (".go",  LangGo)
  , (".ts",  LangJsTs)
  , (".tsx", LangJsTs)
  , (".js",  LangJsTs)
  , (".jsx", LangJsTs)
  , (".c",   LangCFamily)
  , (".h",   LangCFamily)
  , (".cpp", LangCFamily)
  , (".hpp", LangCFamily)
  , (".cc",  LangCFamily)
  ]

-- | Map a file extension (e.g. @".hs"@, @".rs"@, @".tsx"@) to its 'SourceLanguage'.
sourceLanguageFromExt :: String -> Maybe SourceLanguage
sourceLanguageFromExt ext = Map.lookup (map toLower ext) sourceLanguageMap

-- | Lexer state for comment stripping outside string and character literals.
data CommentLexState
  = LexCode
  | LexDoubleQuote !Bool
  | LexSingleQuote !Bool
  | LexBlockComment !Int
  deriving stock (Eq, Show)

-- | Directory walk depth state distinguishing root-level `include_dirs` gating
-- from bounded recursive traversal below the repository root.
data WalkPhase
  = WalkAtRoot
  | WalkBelowRoot !Int
  deriving stock (Eq, Show)

-- | Section tracking state when scanning TOML build manifests (`Cargo.toml`, `pyproject.toml`).
data ManifestSectionState
  = OutsideTargetSection
  | InsideTargetSection
  deriving stock (Eq, Show)

ignoredDirs :: [FilePath]
ignoredDirs =
  [ ".git"
  , "dist-newstyle"
  , ".stack-work"
  , "node_modules"
  , "target"
  , "__pycache__"
  , ".venv"
  , "build"
  , "zig-out"
  , ".zig-cache"
  ]

projectMarkers :: [FilePath]
projectMarkers =
  [ "strict.toml"
  , "Cargo.toml"
  , "package.json"
  , "go.mod"
  , "pyproject.toml"
  , "build.zig"
  ]

-- | Walk upward from a target path (up to 6 levels, stopping before `/home` or `/`)
-- to locate the nearest repository root, parse `strict.toml`, harvest `\Gamma_{ext}`
-- honoring `[harvest]` policies, and bind `[terms]` glossary symbols.
discoverProjectContext
  :: Maybe FilePath -- ^ Explicit `--repo` root
  -> Maybe FilePath -- ^ Explicit `--config` `strict.toml` path
  -> FilePath       -- ^ Target file or directory path
  -> IO (Either HarvesterError ProjectContext)
discoverProjectContext mExplicitRepo mExplicitConfig targetPath = do
  rootRes <- resolveRoot
  case rootRes of
    Left err -> pure (Left err)
    Right mRoot -> do
      cfgRes <- loadStrictConfig mRoot mExplicitConfig
      case cfgRes of
        Left err -> pure (Left err)
        Right cfg -> do
          tblRes <- case mRoot of
            Just root -> harvestRepositoryWithChecked (scHarvest cfg) root
            Nothing   -> pure (Right emptySymbolTable)
          case tblRes of
            Left err -> pure (Left err)
            Right tbl0 -> do
              let cfgFile = case scSourcePath cfg of
                    Just srcPath -> srcPath
                    Nothing      -> "strict.toml"
                  glossEntries = glossaryEntriesFromConfig cfgFile cfg
                  tblFinal     = foldr insertSymbol tbl0 glossEntries
              pure $ Right ProjectContext
                { pcRoot    = mRoot
                , pcConfig  = cfg
                , pcSymbols = tblFinal
                }
  where
    resolveRoot :: IO (Either HarvesterError (Maybe FilePath))
    resolveRoot = case mExplicitRepo of
      Just dir -> do
        exists <- doesDirectoryExist dir
        if not exists
          then pure (Left (ExplicitRepoNotFound dir))
          else do
            canonRes <- try @IOException (canonicalizePath dir)
            pure $ case canonRes of
              Left ioErr    -> Left (HarvesterIOError dir (T.pack (displayException ioErr)))
              Right canonDir -> Right (Just canonDir)
      Nothing -> do
        let probe = if targetPath == "-" then "." else targetPath
        isF <- doesFileExist probe
        isD <- doesDirectoryExist probe
        if not (isF || isD)
          then pure (Right Nothing)
          else do
            canonRes <- try @IOException (canonicalizePath probe)
            case canonRes of
              Left ioErr ->
                pure (Left (HarvesterIOError probe (T.pack (displayException ioErr))))
              Right canonTarget -> do
                isDir <- doesDirectoryExist canonTarget
                let startDir = if isDir then canonTarget else takeDirectory canonTarget
                climbRes <- climbForRoot 6 startDir
                pure $ case climbRes of
                  Left err    -> Left err
                  Right found -> Right $ Just $ case found of
                    Just rootDir -> rootDir
                    Nothing      -> startDir

    loadStrictConfig :: Maybe FilePath -> Maybe FilePath -> IO (Either HarvesterError StrictConfig)
    loadStrictConfig mRoot = \case
      Just explicitCfg -> do
        exists <- doesFileExist explicitCfg
        if not exists
          then pure (Left (ExplicitConfigNotFound explicitCfg))
          else parseConfigFile explicitCfg
      Nothing -> case mRoot of
        Just root -> do
          let candidate = root </> "strict.toml"
          exists <- doesFileExist candidate
          if exists
            then parseConfigFile candidate
            else pure (Right defaultStrictConfig)
        Nothing -> pure (Right defaultStrictConfig)

    parseConfigFile :: FilePath -> IO (Either HarvesterError StrictConfig)
    parseConfigFile cfgPath = do
      txtRes <- readUtf8LenientSafe cfgPath
      pure $ case txtRes of
        Left err  -> Left err
        Right txt -> either (Left . HarvesterConfigError) Right (parseStrictConfig cfgPath txt)

    climbForRoot :: Int -> FilePath -> IO (Either HarvesterError (Maybe FilePath))
    climbForRoot depth dir
      | depth <= 0 = pure (Right Nothing)
      | dir `elem` ["/", "/home", "/tmp", "/var"] = pure (Right Nothing)
      | otherwise = do
          hasStrictToml <- doesFileExist (dir </> "strict.toml")
          if hasStrictToml
            then pure (Right (Just dir))
            else do
              namesRes <- try @IOException (listDirectory dir)
              case namesRes of
                Left ioErr ->
                  pure (Left (HarvesterIOError dir (T.pack (displayException ioErr))))
                Right names ->
                  let hasMarker =
                        ".git" `elem` names
                        || any (`elem` names) projectMarkers
                        || any (\n -> takeExtension n == ".cabal") names
                  in if hasMarker
                       then pure (Right (Just dir))
                       else
                         let parent = takeDirectory dir
                         in if parent == dir
                              then pure (Right Nothing)
                              else climbForRoot (depth - 1) parent

-- | Repository signature discovery and harvesting returning explicit errors.
discoverAndHarvestSignature
  :: FilePath
  -> IO (Either HarvesterError (Maybe FilePath, SymbolTable))
discoverAndHarvestSignature targetFile = do
  res <- discoverProjectContext Nothing Nothing targetFile
  pure $ fmap (\ProjectContext { pcRoot, pcSymbols } -> (pcRoot, pcSymbols)) res

-- | Recursively walk a repository root using default harvest policies.
harvestRepository :: FilePath -> IO SymbolTable
harvestRepository = harvestRepositoryWith defaultHarvestPolicy

-- | Checked variant of 'harvestRepository' propagating I/O and config errors.
harvestRepositoryChecked :: FilePath -> IO (Either HarvesterError SymbolTable)
harvestRepositoryChecked = harvestRepositoryWithChecked defaultHarvestPolicy

-- | Checked repository harvester returning explicit 'HarvesterError' values.
harvestRepositoryWithChecked
  :: HarvestPolicy
  -> FilePath
  -> IO (Either HarvesterError SymbolTable)
harvestRepositoryWithChecked hp rootDir = do
  exists <- doesDirectoryExist rootDir
  if not exists
    then pure (Right emptySymbolTable)
    else do
      canonRes <- try @IOException (canonicalizePath rootDir)
      case canonRes of
        Left ioErr ->
          pure (Left (HarvesterIOError rootDir (T.pack (displayException ioErr))))
        Right canonRoot -> do
          filesRes <- walkFiles hp canonRoot (Set.singleton canonRoot) WalkAtRoot canonRoot
          case filesRes of
            Left err -> pure (Left err)
            Right files -> do
              entriesRes <- mapM harvestOneFile files
              pure $ case sequence entriesRes of
                Left err          -> Left err
                Right entriesList -> Right (assembleSymbolTable canonRoot (concat entriesList))

-- | Recursively walk a repository root honoring 'HarvestPolicy' to populate the
-- closed-world symbol table \Gamma_{ext} strictly from code declarations,
-- polyglot manifest names, and `strict.toml`. Reports per-file/per-directory
-- harvest errors to @stderr@ rather than swallowing them silently.
harvestRepositoryWith :: HarvestPolicy -> FilePath -> IO SymbolTable
harvestRepositoryWith hp rootDir = do
  exists <- doesDirectoryExist rootDir
  if not exists
    then pure emptySymbolTable
    else do
      canonRes <- try @IOException (canonicalizePath rootDir)
      case canonRes of
        Left ioErr -> do
          reportError (HarvesterIOError rootDir (T.pack (displayException ioErr)))
          pure emptySymbolTable
        Right canonRoot -> do
          filesRes <- walkFiles hp canonRoot (Set.singleton canonRoot) WalkAtRoot canonRoot
          case filesRes of
            Left err -> do
              reportError err
              pure emptySymbolTable
            Right files -> do
              entriesRes <- mapM harvestOneFile files
              let (errs, entryLists) = partitionEithers entriesRes
              mapM_ reportError errs
              pure (assembleSymbolTable canonRoot (concat entryLists))
  where
    reportError :: HarvesterError -> IO ()
    reportError err =
      hPutStrLn stderr ("strict harvest warning: " <> T.unpack (renderHarvesterError err))

assembleSymbolTable :: FilePath -> [SymbolEntry] -> SymbolTable
assembleSymbolTable canonRoot allDecls =
  let rootName = T.pack (takeFileName canonRoot)
      repoRootEntry =
        [ SymbolEntry
            { symId         = SymbolId rootName
            , symSort       = Component
            , symHeadTokens = splitIdentifierTokens rootName
            , symOrigin     = OriginSourceCode canonRoot
            }
        | not (null allDecls) && T.length rootName >= 2
        ]
  in foldr insertSymbol emptySymbolTable (repoRootEntry <> allDecls)

harvestOneFile :: FilePath -> IO (Either HarvesterError [SymbolEntry])
harvestOneFile fp =
  case takeFileName fp of
    "strict.toml"    -> parseGlossaryFile fp
    "Cargo.toml"     -> fmap Right (parseCargoManifestTargets fp)
    "package.json"   -> fmap Right (parsePackageJsonTargets fp)
    "pyproject.toml" -> fmap Right (parsePyprojectTargets fp)
    "go.mod"         -> fmap Right (parseGoModTargets fp)
    nm
      | takeExtension nm == ".cabal" -> fmap Right (parseCabalManifestTargets fp)
      | otherwise                    -> harvestSourceFileSafe fp

walkFiles
  :: HarvestPolicy
  -> FilePath
  -> Set FilePath
  -> WalkPhase
  -> FilePath
  -> IO (Either HarvesterError [FilePath])
walkFiles hp rootDir initVisited phase dir = do
  namesRes <- try @IOException (listDirectory dir)
  case namesRes of
    Left ioErr ->
      pure (Left (HarvesterIOError dir (T.pack (displayException ioErr))))
    Right names -> do
      let validNames = filter (`notElem` ignoredDirs) names
          paths      = map (dir </>) validNames
      walkRes <- walkEntries initVisited paths []
      pure (fmap snd walkRes)
  where
    walkEntries
      :: Set FilePath
      -> [FilePath]
      -> [FilePath]
      -> IO (Either HarvesterError (Set FilePath, [FilePath]))
    walkEntries visited remaining acc = case remaining of
      [] -> pure (Right (visited, acc))
      (p : rest) -> do
        isD <- doesDirectoryExist p
        if isD
          then
            let rel = makeRelative rootDir p
                nm  = takeFileName p
                isExcluded =
                  nm `elem` hpExcludeDirs hp
                  || any ((`matchGlob` rel) . T.pack) (hpExcludeDirs hp)
                isAllowedAtPhase = case phase of
                  WalkAtRoot ->
                    null (hpIncludeDirs hp)
                    || nm `elem` hpIncludeDirs hp
                    || any ((`matchGlob` rel) . T.pack) (hpIncludeDirs hp)
                  WalkBelowRoot {} -> True
            in if isExcluded || not isAllowedAtPhase
                 then walkEntries visited rest acc
                 else case stepWalkPhase phase of
                   Nothing -> walkEntries visited rest acc
                   Just nextPhase -> do
                     canonRes <- try @IOException (canonicalizePath p)
                     case canonRes of
                       Left ioErr ->
                         pure (Left (HarvesterIOError p (T.pack (displayException ioErr))))
                       Right canonSub ->
                         if Set.member canonSub visited
                           then walkEntries visited rest acc
                           else do
                             let visitedWithSub = Set.insert canonSub visited
                             subRes <- walkFiles hp rootDir visitedWithSub nextPhase p
                             case subRes of
                               Left err       -> pure (Left err)
                               Right subFiles -> walkEntries visitedWithSub rest (acc <> subFiles)
          else do
            isF <- doesFileExist p
            let acc' = if isF && isHarvestableFile p then p : acc else acc
            walkEntries visited rest acc'

    stepWalkPhase :: WalkPhase -> Maybe WalkPhase
    stepWalkPhase = \case
      WalkAtRoot -> Just (WalkBelowRoot 1)
      WalkBelowRoot lvl
        | lvl >= 5  -> Nothing
        | otherwise -> Just (WalkBelowRoot (lvl + 1))

    isHarvestableFile :: FilePath -> Bool
    isHarvestableFile f =
      let ext = takeExtension f
          nm  = takeFileName f
      in isJust (sourceLanguageFromExt ext)
         || ext == ".cabal"
         || nm `elem` ["strict.toml", "Cargo.toml", "package.json", "pyproject.toml", "go.mod"]

readUtf8Lenient :: FilePath -> IO Text
readUtf8Lenient fp = TE.decodeUtf8With lenientDecode <$> BS.readFile fp

readUtf8LenientSafe :: FilePath -> IO (Either HarvesterError Text)
readUtf8LenientSafe fp = do
  res <- try @IOException (readUtf8Lenient fp)
  pure $ case res of
    Left ioErr -> Left (HarvesterIOError fp (T.pack (displayException ioErr)))
    Right txt  -> Right txt

harvestSourceFileSafe :: FilePath -> IO (Either HarvesterError [SymbolEntry])
harvestSourceFileSafe fp = do
  txtRes <- readUtf8LenientSafe fp
  pure $ case txtRes of
    Left err -> Left err
    Right content ->
      let ext = takeExtension fp
          declIdents = case sourceLanguageFromExt ext of
            Nothing -> []
            Just lang ->
              let uncommented = stripSourceComments lang content
              in concatMap (extractDeclsClean lang) (T.lines uncommented)
      in Right
           [ SymbolEntry
               { symId         = SymbolId ident
               , symSort       = inferIdentifierSort ident
               , symHeadTokens = splitIdentifierTokens ident
               , symOrigin     = OriginSourceCode fp
               }
           | ident <- declIdents
           , T.length ident >= 2
           ]

-- | Strip line comments (`--`, `//`, `#`) and block comments (`{- ... -}`
-- nested for Haskell, `/* ... */` for C-family/Rust/Go/JS/TS) while preserving
-- string and character literals (so e.g. `"https://..."` is never truncated).
stripSourceComments :: SourceLanguage -> Text -> Text
stripSourceComments lang = T.pack . go LexCode . T.unpack
  where
    go :: CommentLexState -> String -> String
    go st chars = case chars of
      [] -> case st of
        LexCode           -> []
        LexDoubleQuote {} -> []
        LexSingleQuote {} -> []
        LexBlockComment {}-> []
      (c : cs) -> case st of
        LexDoubleQuote esc
          | esc       -> c : go (LexDoubleQuote False) cs
          | c == '\\' -> c : go (LexDoubleQuote True) cs
          | c == '"'  -> c : go LexCode cs
          | otherwise -> c : go (LexDoubleQuote False) cs
        LexSingleQuote esc
          | esc       -> c : go (LexSingleQuote False) cs
          | c == '\\' -> c : go (LexSingleQuote True) cs
          | c == '\'' -> c : go LexCode cs
          | otherwise -> c : go (LexSingleQuote False) cs
        LexBlockComment depth
          | c == '\n' -> '\n' : go (LexBlockComment depth) cs
          | otherwise -> stepBlockComment depth c cs
        LexCode -> stepCode c cs

    matchTwo :: Char -> Char -> Char -> String -> Maybe String
    matchTwo expected1 expected2 c cs
      | c == expected1 = case cs of
          [] -> Nothing
          (nextChar : rest)
            | nextChar == expected2 -> Just rest
            | otherwise             -> Nothing
      | otherwise = Nothing

    stepBlockComment :: Int -> Char -> String -> String
    stepBlockComment depth c cs = case lang of
      LangHaskell
        | Just rest <- matchTwo '{' '-' c cs ->
            go (LexBlockComment (depth + 1)) rest
        | Just rest <- matchTwo '-' '}' c cs ->
            if depth <= 1
              then ' ' : go LexCode rest
              else go (LexBlockComment (depth - 1)) rest
        | otherwise -> go (LexBlockComment depth) cs
      LangRust
        | Just rest <- matchTwo '/' '*' c cs ->
            go (LexBlockComment (depth + 1)) rest
        | Just rest <- matchTwo '*' '/' c cs ->
            if depth <= 1
              then ' ' : go LexCode rest
              else go (LexBlockComment (depth - 1)) rest
        | otherwise -> go (LexBlockComment depth) cs
      LangGo
        | Just rest <- matchTwo '*' '/' c cs -> ' ' : go LexCode rest
        | otherwise                          -> go (LexBlockComment depth) cs
      LangJsTs
        | Just rest <- matchTwo '*' '/' c cs -> ' ' : go LexCode rest
        | otherwise                          -> go (LexBlockComment depth) cs
      LangCFamily
        | Just rest <- matchTwo '*' '/' c cs -> ' ' : go LexCode rest
        | otherwise                          -> go (LexBlockComment depth) cs
      LangZig    -> go (LexBlockComment depth) cs
      LangPython -> go (LexBlockComment depth) cs

    stepCode :: Char -> String -> String
    stepCode c cs
      | c == '"' =
          '"' : go (LexDoubleQuote False) cs
      | c == '\'' = case lang of
          LangPython  -> '\'' : go (LexSingleQuote False) cs
          LangJsTs    -> '\'' : go (LexSingleQuote False) cs
          LangHaskell -> emitCharLitOrPrime cs
          LangRust    -> emitCharLitOrPrime cs
          LangZig     -> emitCharLitOrPrime cs
          LangGo      -> emitCharLitOrPrime cs
          LangCFamily -> emitCharLitOrPrime cs
      | isLineCommentStart c cs =
          skipToNewline cs
      | Just rest <- stripBlockStart c cs =
          go (LexBlockComment 1) rest
      | otherwise =
          c : go LexCode cs

    isLineCommentStart :: Char -> String -> Bool
    isLineCommentStart c cs = case lang of
      LangHaskell -> c == '-' && listToMaybe cs == Just '-'
      LangPython  -> c == '#'
      LangRust    -> c == '/' && listToMaybe cs == Just '/'
      LangZig     -> c == '/' && listToMaybe cs == Just '/'
      LangGo      -> c == '/' && listToMaybe cs == Just '/'
      LangJsTs    -> c == '/' && listToMaybe cs == Just '/'
      LangCFamily -> c == '/' && listToMaybe cs == Just '/'

    stripBlockStart :: Char -> String -> Maybe String
    stripBlockStart c cs = case lang of
      LangHaskell -> matchTwo '{' '-' c cs
      LangRust    -> matchTwo '/' '*' c cs
      LangGo      -> matchTwo '/' '*' c cs
      LangJsTs    -> matchTwo '/' '*' c cs
      LangCFamily -> matchTwo '/' '*' c cs
      LangZig     -> Nothing
      LangPython  -> Nothing

    skipToNewline :: String -> String
    skipToNewline chars = case chars of
      [] -> []
      (x : xs)
        | x == '\n' -> '\n' : go LexCode xs
        | otherwise -> skipToNewline xs

    -- Protect Haskell/C/Rust char literals like '"' or '\'' without mislexing
    -- Haskell identifier primes (`foo'`) or Rust lifetimes (`'a`).
    emitCharLitOrPrime :: String -> String
    emitCharLitOrPrime cs = case matchCharLit cs of
      Just (litChars, rest) -> '\'' : litChars <> go LexCode rest
      Nothing               -> '\'' : go LexCode cs

    matchCharLit :: String -> Maybe (String, String)
    matchCharLit chars = case chars of
      [] -> Nothing
      (firstCh : afterFirst)
        | firstCh == '\\' -> case afterFirst of
            [] -> Nothing
            (esc : restAfterEsc)
              | esc == '\n' -> Nothing
              | otherwise -> case restAfterEsc of
                  [] -> Nothing
                  (closeCh : rest)
                    | closeCh == '\'' -> Just (['\\', esc, '\''], rest)
                    | otherwise       -> scanShortEscape [esc, '\\'] 6 restAfterEsc
        | firstCh /= '\'' && firstCh /= '\n' -> case afterFirst of
            [] -> Nothing
            (closeCh : rest)
              | closeCh == '\'' -> Just ([firstCh, '\''], rest)
              | otherwise       -> Nothing
        | otherwise -> Nothing

    scanShortEscape :: String -> Int -> String -> Maybe (String, String)
    scanShortEscape acc remSteps chars
      | remSteps <= 0 = Nothing
      | otherwise = case chars of
          [] -> Nothing
          (x : xs)
            | x == '\'' -> Just (reverse ('\'' : acc), xs)
            | x == '\n' || isSpace x || x == '"' -> Nothing
            | otherwise -> scanShortEscape (x : acc) (remSteps - 1) xs

-- | Strip comments outside string literals for the language identified by extension.
stripLineComment :: String -> Text -> Text
stripLineComment ext =
  let lang = case sourceLanguageFromExt ext of
        Just foundLang -> foundLang
        Nothing        -> LangCFamily
  in stripSourceComments lang

-- | Extract strictly syntactic top-level declarations and HTTP route literals.
extractDecls :: String -> Text -> [Text]
extractDecls ext rawLine = case sourceLanguageFromExt ext of
  Nothing   -> []
  Just lang -> extractDeclsClean lang (stripSourceComments lang rawLine)

extractDeclsClean :: SourceLanguage -> Text -> [Text]
extractDeclsClean lang uncommented =
  let line = T.strip uncommented
      toks = T.words line
  in routeLiterals uncommented <> case lang of
       LangHaskell -> extractHaskell toks
       LangRust    -> extractRust line
       LangZig     -> extractZig toks
       LangPython  -> extractPython toks
       LangGo      -> extractGo line toks
       LangJsTs    -> extractJsTs toks
       LangCFamily -> extractCFamily toks
  where
    validIdentStart :: Text -> Bool
    validIdentStart t = case T.uncons t of
      Just pair -> let c = fst pair in isAlpha c || c == '_'
      Nothing   -> False

    cleanIdent :: Text -> Text
    cleanIdent = T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'')

    extractSecondIdent :: [Text] -> [Text]
    extractSecondIdent ts = case listToMaybe ts of
      Just name
        | validIdentStart name -> [cleanIdent name]
        | otherwise            -> []
      Nothing -> []

    extractHaskell :: [Text] -> [Text]
    extractHaskell toks = case toks of
      [] -> []
      (kw : rest)
        | kw `elem` ["data", "newtype", "type", "class"] -> case rest of
            [] -> []
            (name : afterName)
              | validIdentStart name -> cleanIdent name : extractHaskellCtors afterName
              | otherwise            -> []
        | otherwise -> case listToMaybe rest of
            Just colonTok
              | colonTok == "::" && validIdentStart kw -> [cleanIdent kw]
              | otherwise                              -> []
            Nothing -> []

    extractHaskellCtors :: [Text] -> [Text]
    extractHaskellCtors ts =
      case dropWhile (/= "=") ts of
        [] -> []
        (eqTok : afterEq)
          | eqTok == "=" -> case afterEq of
              [] -> []
              (ctor : rest)
                | validIdentStart ctor -> cleanIdent ctor : collectBarCtors rest
                | otherwise            -> collectBarCtors rest
          | otherwise -> []
      where
        collectBarCtors :: [Text] -> [Text]
        collectBarCtors toks = case toks of
          [] -> []
          (tok : rest)
            | tok == "|" -> case rest of
                [] -> []
                (c : afterC)
                  | validIdentStart c -> cleanIdent c : collectBarCtors afterC
                  | otherwise         -> collectBarCtors afterC
            | otherwise -> collectBarCtors rest

    extractRust :: Text -> [Text]
    extractRust line =
      let noPub    = stripRustPub line
          noAsync  = stripLeadingKw "async" noPub
          noUnsafe = stripLeadingKw "unsafe" noAsync
      in case T.words noUnsafe of
           [] -> []
           (kw : rest)
             | kw `elem` ["struct", "enum", "trait", "fn", "type", "mod", "const"] ->
                 extractSecondIdent rest
             | otherwise -> []
      where
        stripLeadingKw :: Text -> Text -> Text
        stripLeadingKw kw txt = case T.stripPrefix kw txt of
          Nothing -> txt
          Just afterKw ->
            let trimmed = T.stripStart afterKw
            in if trimmed /= afterKw then trimmed else txt

        stripRustPub :: Text -> Text
        stripRustPub txt = case T.stripPrefix "pub" txt of
          Nothing -> txt
          Just afterPub ->
            let trimmed = T.stripStart afterPub
            in case T.stripPrefix "(" trimmed of
                 Just insideParen ->
                   case T.stripPrefix ")" (snd (T.breakOn ")" insideParen)) of
                     Just restDecl -> T.stripStart restDecl
                     Nothing       -> txt
                 Nothing
                   | trimmed /= afterPub -> trimmed
                   | otherwise           -> txt

    extractZig :: [Text] -> [Text]
    extractZig toks = case toks of
      [] -> []
      (kw1 : rest1)
        | kw1 == "pub" -> case rest1 of
            [] -> []
            (kw2 : rest2)
              | kw2 == "fn" || kw2 == "const" -> extractSecondIdent rest2
              | otherwise                     -> []
        | otherwise -> []

    extractPython :: [Text] -> [Text]
    extractPython toks = case toks of
      [] -> []
      (kw : rest)
        | kw == "async" -> case rest of
            [] -> []
            (kw2 : rest2)
              | kw2 == "def" -> extractSecondIdent rest2
              | otherwise    -> []
        | kw == "def" || kw == "class" -> extractSecondIdent rest
        | otherwise                    -> []

    extractGo :: Text -> [Text] -> [Text]
    extractGo line toks = case T.stripPrefix "func" line of
      Just afterFunc
        | T.stripStart afterFunc /= afterFunc || "(" `T.isPrefixOf` afterFunc ->
            let trimmed = T.stripStart afterFunc
                afterReceiver = case T.stripPrefix "(" trimmed of
                  Just insideRecv ->
                    case T.stripPrefix ")" (snd (T.breakOn ")" insideRecv)) of
                      Just afterParen -> T.stripStart afterParen
                      Nothing         -> ""
                  Nothing -> trimmed
            in extractSecondIdent (T.words afterReceiver)
        | otherwise -> []
      Nothing -> case toks of
        [] -> []
        (kw : rest)
          | kw == "type" -> extractSecondIdent rest
          | otherwise    -> []

    extractJsTs :: [Text] -> [Text]
    extractJsTs toks = case toks of
      [] -> []
      (kw : rest)
        | kw == "export" -> case rest of
            [] -> []
            (kw2 : rest2)
              | kw2 == "default" -> case rest2 of
                  [] -> []
                  (kw3 : rest3) -> matchDecl kw3 rest3 ["interface", "class", "function", "enum"]
              | kw2 == "async" -> case rest2 of
                  [] -> []
                  (kw3 : rest3) -> matchDecl kw3 rest3 ["function"]
              | otherwise ->
                  matchDecl kw2 rest2 ["interface", "class", "type", "function", "const", "enum"]
        | kw == "async" -> case rest of
            [] -> []
            (kw2 : rest2) -> matchDecl kw2 rest2 ["function"]
        | otherwise ->
            matchDecl kw rest ["interface", "class", "function", "enum"]
      where
        matchDecl :: Text -> [Text] -> [Text] -> [Text]
        matchDecl kw rest kws
          | kw `elem` kws = extractSecondIdent rest
          | otherwise     = []

    extractCFamily :: [Text] -> [Text]
    extractCFamily toks = case toks of
      [] -> []
      (kw : rest)
        | kw `elem` ["struct", "enum", "class", "typedef"] -> extractSecondIdent rest
        | otherwise                                        -> []

    routeLiterals :: Text -> [Text]
    routeLiterals ln =
      [ lit
      | seg <- T.split (== '"') ln
      , "/v" `T.isPrefixOf` seg || "/api/" `T.isPrefixOf` seg || "/health" `T.isPrefixOf` seg
      , T.length seg <= 48
      , let lit = T.takeWhile (\c -> c /= ' ' && c /= '?') seg
      ]

-- | Extract explicit crate/binary target names (`name = "..."`) from `Cargo.toml`.
parseCargoManifestTargets :: FilePath -> IO [SymbolEntry]
parseCargoManifestTargets fp = do
  content <- readUtf8Lenient fp
  let names = extractTomlNames ["[package]", "[[bin]]", "[lib]"] content
  pure (mkManifestEntries fp names)

-- | Extract package name and executable stanzas from `*.cabal`.
parseCabalManifestTargets :: FilePath -> IO [SymbolEntry]
parseCabalManifestTargets fp = do
  content <- readUtf8Lenient fp
  let names = concatMap parseLine (T.lines content)
  pure (mkManifestEntries fp names)
  where
    parseLine :: Text -> [Text]
    parseLine rawLn =
      let ln  = T.strip (stripSourceComments LangHaskell rawLn)
          low = T.toCaseFold ln
      in if "name:" `T.isPrefixOf` low
           then [T.strip (T.drop 5 ln)]
           else case T.words ln of
             [] -> []
             (kw : restWords)
               | T.toCaseFold kw == "executable" -> case listToMaybe restWords of
                   Just nm -> [T.strip nm]
                   Nothing -> []
               | otherwise -> []

-- | Extract `"name"` and `"bin"` target names from `package.json`.
parsePackageJsonTargets :: FilePath -> IO [SymbolEntry]
parsePackageJsonTargets fp = do
  content <- readUtf8Lenient fp
  let names = concatMap parseLine (T.lines content)
  pure (mkManifestEntries fp names)
  where
    parseLine :: Text -> [Text]
    parseLine rawLn =
      let ln = T.strip rawLn
      in case extractJsonName ln of
           Just val ->
             let clean   = T.takeWhile (/= '"') val
                 tailPkg = snd (T.breakOnEnd "/" clean)
             in clean : [tailPkg | not (T.null tailPkg) && tailPkg /= clean]
           Nothing -> []

    extractJsonName :: Text -> Maybe Text
    extractJsonName ln =
      if "\"name\"" `T.isPrefixOf` ln
        then
          let afterColon = snd (T.breakOn ":" ln)
              afterQuote = T.drop 1 (T.dropWhile (/= '"') afterColon)
          in Just afterQuote
        else Nothing

-- | Extract package name and script names from `pyproject.toml`.
parsePyprojectTargets :: FilePath -> IO [SymbolEntry]
parsePyprojectTargets fp = do
  content <- readUtf8Lenient fp
  let pkgNames = extractTomlNames ["[project]", "[tool.poetry]"] content
      scripts  = extractTomlKeys ["[project.scripts]", "[tool.poetry.scripts]"] content
  pure (mkManifestEntries fp (pkgNames <> scripts))

-- | Extract Go module name and final path segment from `go.mod`.
parseGoModTargets :: FilePath -> IO [SymbolEntry]
parseGoModTargets fp = do
  content <- readUtf8Lenient fp
  let mods =
        [ lastSeg
        | rawLn <- T.lines content
        , let ln = T.strip (stripSourceComments LangGo rawLn)
        , Just afterModule <- [T.stripPrefix "module " ln]
        , let modPath = T.strip afterModule
              lastSeg = snd (T.breakOnEnd "/" modPath)
        , not (T.null lastSeg)
        ]
  pure (mkManifestEntries fp mods)

mkManifestEntries :: FilePath -> [Text] -> [SymbolEntry]
mkManifestEntries fp names =
  [ SymbolEntry
      { symId         = SymbolId nm
      , symSort       = Component
      , symHeadTokens = splitIdentifierTokens nm
      , symOrigin     = OriginSourceCode fp
      }
  | nm <- names
  , T.length nm >= 2
  , not (T.any isSpace nm)
  ]

extractTomlNames :: [Text] -> Text -> [Text]
extractTomlNames activeSections content = go OutsideTargetSection (T.lines content)
  where
    go :: ManifestSectionState -> [Text] -> [Text]
    go st linesLeft = case linesLeft of
      [] -> []
      (rawLn : rest) ->
        let ln = T.strip (stripCommentOutsideQuotes rawLn)
        in if "[" `T.isPrefixOf` ln
             then
               let st' = if ln `elem` activeSections
                           then InsideTargetSection
                           else OutsideTargetSection
               in go st' rest
             else case st of
               OutsideTargetSection -> go OutsideTargetSection rest
               InsideTargetSection ->
                 case T.breakOn "=" ln of
                   (rawKey, eqRest) -> case T.stripPrefix "=" eqRest of
                     Just afterEq
                       | T.strip rawKey == "name" ->
                           let val = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') afterEq
                           in if T.null val
                                then go InsideTargetSection rest
                                else val : go InsideTargetSection rest
                       | otherwise -> go InsideTargetSection rest
                     Nothing -> go InsideTargetSection rest

extractTomlKeys :: [Text] -> Text -> [Text]
extractTomlKeys activeSections content = go OutsideTargetSection (T.lines content)
  where
    go :: ManifestSectionState -> [Text] -> [Text]
    go st linesLeft = case linesLeft of
      [] -> []
      (rawLn : rest) ->
        let ln = T.strip (stripCommentOutsideQuotes rawLn)
        in if "[" `T.isPrefixOf` ln
             then
               let st' = if ln `elem` activeSections
                           then InsideTargetSection
                           else OutsideTargetSection
               in go st' rest
             else case st of
               OutsideTargetSection -> go OutsideTargetSection rest
               InsideTargetSection ->
                 case T.breakOn "=" ln of
                   (k, eqRest)
                     | not (T.null eqRest) ->
                         let k' = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') k
                         in if T.null k'
                              then go InsideTargetSection rest
                              else k' : go InsideTargetSection rest
                     | otherwise -> go InsideTargetSection rest

parseGlossaryFile :: FilePath -> IO (Either HarvesterError [SymbolEntry])
parseGlossaryFile fp = do
  txtRes <- readUtf8LenientSafe fp
  pure $ case txtRes of
    Left err -> Left err
    Right content ->
      either (Left . HarvesterConfigError) Right (parseGlossaryToml fp content)

-- | Parse `[terms]` bindings from `strict.toml` into 'SymbolEntry' values.
parseGlossaryToml :: FilePath -> Text -> Either ConfigParseError [SymbolEntry]
parseGlossaryToml fp content =
  glossaryEntriesFromConfig fp <$> parseStrictConfig fp content

-- | Convert validated `[terms]` bindings in 'StrictConfig' into 'SymbolEntry' values.
glossaryEntriesFromConfig :: FilePath -> StrictConfig -> [SymbolEntry]
glossaryEntriesFromConfig fp cfg =
  [ SymbolEntry
      { symId         = SymbolId key
      , symSort       = srt
      , symHeadTokens = splitIdentifierTokens key
      , symOrigin     = OriginGlossary fp
      }
  | (key, srt) <- scTerms cfg
  ]
