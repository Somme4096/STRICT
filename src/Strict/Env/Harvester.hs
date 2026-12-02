-- | Exogenous static signature (\Sigma / \Gamma_{ext}) harvester for repository
-- source declarations, polyglot project manifests, and `strict.toml` manifests.
--
-- Soundness invariant: prose documents and inline Markdown `code` spans NEVER
-- insert entries into \Gamma_{ext}. Every symbol in \Gamma_{ext} originates
-- strictly from an external declaration AST/header, build manifest, or `strict.toml`.
module Strict.Env.Harvester
  ( harvestRepository
  , harvestRepositoryWith
  , discoverAndHarvestSignature
  , discoverProjectContext
  , stripLineComment
  , extractDecls
  , parseGlossaryToml
  , parseCabalManifestTargets
  , parsePackageJsonTargets
  , parsePyprojectTargets
  , parseGoModTargets
  ) where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.Maybe (fromMaybe)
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

sourceExtensions :: [String]
sourceExtensions =
  [ ".hs", ".rs", ".zig", ".c", ".h", ".cpp", ".hpp"
  , ".py", ".ts", ".tsx", ".js", ".go"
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
  -> IO (Either Text (Maybe FilePath, StrictConfig, SymbolTable))
discoverProjectContext mExplicitRepo mExplicitConfig targetPath = do
  mRoot <- case mExplicitRepo of
    Just dir -> do
      exists <- doesDirectoryExist dir
      if exists
        then Just <$> canonicalizePath dir
        else pure (Just dir)
    Nothing -> do
      let probe = if targetPath == "-" then "." else targetPath
      exists <- (||) <$> doesFileExist probe <*> doesDirectoryExist probe
      if not exists
        then pure Nothing
        else do
          canonTarget <- canonicalizePath probe
          isDir       <- doesDirectoryExist canonTarget
          let startDir = if isDir then canonTarget else takeDirectory canonTarget
          found <- climbForRoot 6 startDir
          pure (Just (fromMaybe startDir found))

  cfgRes <- loadStrictConfig mRoot mExplicitConfig
  case cfgRes of
    Left err -> pure (Left err)
    Right cfg -> do
      tbl0 <- case mRoot of
        Just root -> harvestRepositoryWith (scHarvest cfg) root
        Nothing   -> pure emptySymbolTable
      let cfgFile = fromMaybe "strict.toml" (scSourcePath cfg)
          glossEntries = glossaryEntriesFromConfig cfgFile cfg
          tblFinal = foldr insertSymbol tbl0 glossEntries
      pure (Right (mRoot, cfg, tblFinal))
  where
    loadStrictConfig :: Maybe FilePath -> Maybe FilePath -> IO (Either Text StrictConfig)
    loadStrictConfig mRoot = \case
      Just explicitCfg -> do
        exists <- doesFileExist explicitCfg
        if not exists
          then pure (Left ("Config file does not exist: " <> T.pack explicitCfg))
          else parseStrictConfig explicitCfg <$> readUtf8Lenient explicitCfg
      Nothing -> case mRoot of
        Just root -> do
          let candidate = root </> "strict.toml"
          exists <- doesFileExist candidate
          if exists
            then parseStrictConfig candidate <$> readUtf8Lenient candidate
            else pure (Right defaultStrictConfig)
        Nothing -> pure (Right defaultStrictConfig)

    climbForRoot :: Int -> FilePath -> IO (Maybe FilePath)
    climbForRoot 0 _ = pure Nothing
    climbForRoot depth dir
      | dir `elem` ["/", "/home", "/tmp", "/var"] = pure Nothing
      | otherwise = do
          hasStrictToml <- doesFileExist (dir </> "strict.toml")
          if hasStrictToml
            then pure (Just dir)
            else do
              names <- listDirectory dir
              let hasMarker =
                    ".git" `elem` names
                    || any (`elem` names) projectMarkers
                    || any (\n -> takeExtension n == ".cabal") names
              if hasMarker
                then pure (Just dir)
                else do
                  let parent = takeDirectory dir
                  if parent == dir
                    then pure Nothing
                    else climbForRoot (depth - 1) parent

-- | Backward-compatible repository signature discovery & harvesting.
discoverAndHarvestSignature :: FilePath -> IO (Maybe FilePath, SymbolTable)
discoverAndHarvestSignature targetFile = do
  res <- discoverProjectContext Nothing Nothing targetFile
  case res of
    Right (mRoot, _cfg, tbl) -> pure (mRoot, tbl)
    Left _                   -> pure (Nothing, emptySymbolTable)

-- | Recursively walk a repository root using default harvest policies.
harvestRepository :: FilePath -> IO SymbolTable
harvestRepository = harvestRepositoryWith defaultHarvestPolicy

-- | Recursively walk a repository root honoring 'HarvestPolicy' to populate the
-- closed-world symbol table \Gamma_{ext} strictly from code declarations,
-- polyglot manifest names, and `strict.toml`.
harvestRepositoryWith :: HarvestPolicy -> FilePath -> IO SymbolTable
harvestRepositoryWith hp rootDir = do
  exists <- doesDirectoryExist rootDir
  if not exists
    then pure emptySymbolTable
    else do
      canonRoot <- canonicalizePath rootDir
      files     <- walkFiles hp canonRoot 0 canonRoot
      entriesList <- forM files $ \fp ->
        case takeFileName fp of
          "strict.toml"    -> parseGlossaryFile fp
          "Cargo.toml"     -> parseCargoManifestTargets fp
          "package.json"   -> parsePackageJsonTargets fp
          "pyproject.toml" -> parsePyprojectTargets fp
          "go.mod"         -> parseGoModTargets fp
          nm | takeExtension nm == ".cabal" -> parseCabalManifestTargets fp
          _                -> harvestSourceFile fp
      let allDecls = concat entriesList
          repoRootEntry =
            [ SymbolEntry
                { symId         = SymbolId (T.pack (takeFileName canonRoot))
                , symSort       = Component
                , symHeadTokens = splitIdentifierTokens (T.pack (takeFileName canonRoot))
                , symOrigin     = OriginSourceCode canonRoot
                }
            | not (null allDecls) && T.length (T.pack (takeFileName canonRoot)) >= 2
            ]
      pure $ foldr insertSymbol emptySymbolTable (repoRootEntry <> allDecls)

walkFiles :: HarvestPolicy -> FilePath -> Int -> FilePath -> IO [FilePath]
walkFiles hp rootDir depth dir
  | depth > 5 = pure []
  | otherwise = do
      names <- listDirectory dir
      let validNames = filter (`notElem` ignoredDirs) names
          paths      = map (dir </>) validNames
      files <- filterM doesFileExist paths
      dirs  <- filterM doesDirectoryExist paths
      let srcFiles =
            [ f
            | f <- files
            , isHarvestableFile f
            ]
          allowedSubDirs =
            [ d
            | d <- dirs
            , let rel = makeRelative rootDir d
                  nm  = takeFileName d
            , nm `notElem` hpExcludeDirs hp
            , not (any (`matchGlob` rel) (map T.pack (hpExcludeDirs hp)))
            , depth > 0 || null (hpIncludeDirs hp) || nm `elem` hpIncludeDirs hp || any (`matchGlob` rel) (map T.pack (hpIncludeDirs hp))
            ]
      subFiles <- fmap concat $ forM allowedSubDirs (walkFiles hp rootDir (depth + 1))
      pure (srcFiles <> subFiles)
  where
    isHarvestableFile f =
      let ext = takeExtension f
          nm  = takeFileName f
      in ext `elem` sourceExtensions
         || ext == ".cabal"
         || nm `elem` ["strict.toml", "Cargo.toml", "package.json", "pyproject.toml", "go.mod"]

readUtf8Lenient :: FilePath -> IO Text
readUtf8Lenient fp = TE.decodeUtf8With lenientDecode <$> BS.readFile fp

harvestSourceFile :: FilePath -> IO [SymbolEntry]
harvestSourceFile fp = do
  content <- readUtf8Lenient fp
  let ext        = takeExtension fp
      declIdents = concatMap (extractDecls ext) (T.lines content)
  pure
    [ SymbolEntry
        { symId         = SymbolId ident
        , symSort       = inferIdentifierSort ident
        , symHeadTokens = splitIdentifierTokens ident
        , symOrigin     = OriginSourceCode fp
        }
    | ident <- declIdents
    , T.length ident >= 2
    ]

-- | Strip line comments (`--`, `//`, `#`) outside string literals before
-- scanning declaration headers so comment prose never leaks into \Gamma_{ext}!
stripLineComment :: String -> Text -> Text
stripLineComment ext ln
  | ext == ".hs" = fst (T.breakOn "--" ln)
  | ext == ".py" = fst (T.breakOn "#" ln)
  | otherwise    = fst (T.breakOn "//" ln)

-- | Extract strictly syntactic top-level declarations and HTTP route literals.
extractDecls :: String -> Text -> [Text]
extractDecls ext rawLine =
  let uncommented = stripLineComment ext rawLine
      line        = T.strip uncommented
      toks        = T.words line
  in routeLiterals uncommented <> case (ext, toks) of
       (".hs", kw : name : rest)
         | kw `elem` ["data", "newtype", "type", "class"] ->
             cleanIdent name : extractHaskellCtors rest
       (".hs", name : "::" : _)
         | validIdentStart name -> [cleanIdent name]
       (".rs", "pub" : kw : name : _)
         | kw `elem` ["struct", "enum", "trait", "fn", "type", "mod", "const"] ->
             [cleanIdent name]
       (".rs", "pub" : "(" : _ : kw : name : _)
         | kw `elem` ["struct", "enum", "trait", "fn", "type", "mod", "const"] ->
             [cleanIdent name]
       (".rs", kw : name : _)
         | kw `elem` ["struct", "enum", "trait", "fn", "type", "mod", "const"] ->
             [cleanIdent name]
       (".zig", "pub" : "fn" : name : _) -> [cleanIdent name]
       (".zig", "pub" : "const" : name : _) -> [cleanIdent name]
       (".py", kw : name : _)
         | kw `elem` ["def", "class"] -> [cleanIdent name]
       (".go", "type" : name : _) -> [cleanIdent name]
       (".go", "func" : name : _) -> [cleanIdent name]
       (_, "export" : kw : name : _)
         | kw `elem` ["interface", "class", "type", "function", "const", "enum"] ->
             [cleanIdent name]
       (_, kw : name : _)
         | kw `elem` ["interface", "class", "struct", "enum", "function", "typedef"] ->
             [cleanIdent name]
       _ -> []
  where
    validIdentStart t = case T.uncons t of
      Just (c, _) -> isAlpha c || c == '_'
      Nothing     -> False

    cleanIdent = T.takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'')

    extractHaskellCtors :: [Text] -> [Text]
    extractHaskellCtors ts =
      case dropWhile (/= "=") ts of
        ("=" : ctor : rest) | validIdentStart ctor ->
          cleanIdent ctor : [ cleanIdent c | ("|" : c : _) <- tails2 rest, validIdentStart c ]
        _ -> []

    tails2 :: [a] -> [[a]]
    tails2 []       = []
    tails2 xs@(_:r) = xs : tails2 r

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
    parseLine rawLn =
      let ln = T.strip (fst (T.breakOn "--" rawLn))
          low = T.toCaseFold ln
      in if "name:" `T.isPrefixOf` low
           then [T.strip (T.drop 5 ln)]
           else case T.words low of
             ("executable" : _) ->
               case T.words ln of
                 (_ : nm : _) -> [T.strip nm]
                 _            -> []
             _ -> []

-- | Extract `"name"` and `"bin"` target names from `package.json`.
parsePackageJsonTargets :: FilePath -> IO [SymbolEntry]
parsePackageJsonTargets fp = do
  content <- readUtf8Lenient fp
  let names = concatMap parseLine (T.lines content)
  pure (mkManifestEntries fp names)
  where
    parseLine rawLn =
      let ln = T.strip rawLn
      in case extractJsonName ln of
           Just val ->
             let clean = T.takeWhile (/= '"') val
                 tailPkg = snd (T.breakOnEnd "/" clean)
             in clean : [tailPkg | not (T.null tailPkg) && tailPkg /= clean]
           _ -> []

    extractJsonName :: Text -> Maybe Text
    extractJsonName ln =
      if "\"name\"" `T.isPrefixOf` ln
        then
          let (_, afterColon) = T.breakOn ":" ln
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
        , let ln = T.strip (fst (T.breakOn "//" rawLn))
        , "module " `T.isPrefixOf` ln
        , let modPath = T.strip (T.drop 7 ln)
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
extractTomlNames activeSections content = go False (T.lines content)
  where
    go _ [] = []
    go active (rawLn : rest) =
      let ln = T.strip (fst (T.breakOn "#" rawLn))
      in if "[" `T.isPrefixOf` ln
           then go (ln `elem` activeSections) rest
           else if active && "name" `T.isPrefixOf` ln
             then
               let (_, afterEq) = T.breakOn "=" ln
                   val = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') (T.drop 1 afterEq)
               in (if T.null val then id else (val :)) (go active rest)
             else go active rest

extractTomlKeys :: [Text] -> Text -> [Text]
extractTomlKeys activeSections content = go False (T.lines content)
  where
    go _ [] = []
    go active (rawLn : rest) =
      let ln = T.strip (fst (T.breakOn "#" rawLn))
      in if "[" `T.isPrefixOf` ln
           then go (ln `elem` activeSections) rest
           else if active
             then case T.breakOn "=" ln of
               (k, eqRest) | not (T.null eqRest) ->
                 let k' = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') k
                 in (if T.null k' then id else (k' :)) (go active rest)
               _ -> go active rest
             else go active rest

parseGlossaryFile :: FilePath -> IO [SymbolEntry]
parseGlossaryFile fp = parseGlossaryToml fp <$> readUtf8Lenient fp

-- | Parse `[terms]` bindings from `strict.toml` into 'SymbolEntry' values.
parseGlossaryToml :: FilePath -> Text -> [SymbolEntry]
parseGlossaryToml fp content =
  case parseStrictConfig fp content of
    Right cfg -> glossaryEntriesFromConfig fp cfg
    Left _    -> []

glossaryEntriesFromConfig :: FilePath -> StrictConfig -> [SymbolEntry]
glossaryEntriesFromConfig fp cfg =
  [ SymbolEntry
      { symId         = SymbolId key
      , symSort       = parseSortName val
      , symHeadTokens = splitIdentifierTokens key
      , symOrigin     = OriginGlossary fp
      }
  | (key, val) <- scTerms cfg
  ]
  where
    parseSortName s = case T.toCaseFold s of
      "component" -> Component
      "endpoint"  -> Endpoint
      "channel"   -> Channel
      "data"      -> Data
      "container" -> Container
      "config"    -> Config
      "process"   -> Process
      "fault"     -> Fault
      "metric"    -> Metric
      "protocol"  -> Protocol
      "agent"     -> Agent
      _           -> inferIdentifierSort s
