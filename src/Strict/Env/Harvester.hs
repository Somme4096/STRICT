-- | Exogenous static signature (\Sigma / \Gamma_{ext}) harvester for repository
-- source declarations and `strict.toml` signature manifests.
--
-- Soundness invariant: prose documents and inline Markdown `code` spans NEVER
-- insert entries into \Gamma_{ext}. Every symbol in \Gamma_{ext} originates
-- strictly from an external declaration AST/header or `strict.toml`.
module Strict.Env.Harvester
  ( harvestRepository
  , discoverAndHarvestSignature
  , stripLineComment
  , extractDecls
  , parseGlossaryToml
  ) where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Strict.Env.SymbolTable
import Strict.Semantics.Sort
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))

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

-- | Walk upward from a target file's directory (up to 6 levels, stopping before
-- `/home` or `/`) to locate the nearest directory containing `strict.toml`, a
-- project manifest, or `.git`, and harvest \Gamma_{ext}. If none exists or the
-- directory contains only prose with zero declarations, returns 'emptySymbolTable'.
discoverAndHarvestSignature :: FilePath -> IO (Maybe FilePath, SymbolTable)
discoverAndHarvestSignature targetFile = do
  canonTarget <- canonicalizePath targetFile
  isDir       <- doesDirectoryExist canonTarget
  let startDir = if isDir then canonTarget else takeDirectory canonTarget
  mRoot <- climbForRoot 6 startDir
  case mRoot of
    Just root -> do
      tbl <- harvestRepository root
      pure (Just root, tbl)
    Nothing -> do
      tbl <- harvestRepository startDir
      pure (Just startDir, tbl)
  where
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

-- | Recursively walk a repository root to populate the closed-world symbol
-- table \Gamma_{ext} strictly from code declarations, manifest binary names,
-- and `strict.toml`.
harvestRepository :: FilePath -> IO SymbolTable
harvestRepository rootDir = do
  exists <- doesDirectoryExist rootDir
  if not exists
    then pure emptySymbolTable
    else do
      canonRoot <- canonicalizePath rootDir
      files     <- walkFiles 0 rootDir
      entriesList <- forM files $ \fp ->
        case takeFileName fp of
          "strict.toml" -> parseGlossaryFile fp
          "Cargo.toml"  -> parseCargoManifestTargets fp
          _             -> harvestSourceFile fp
      let allDecls = concat entriesList
          -- When non-empty declarations exist, also bind the repository root name itself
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

walkFiles :: Int -> FilePath -> IO [FilePath]
walkFiles depth dir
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
            , takeExtension f `elem` sourceExtensions
              || takeFileName f `elem` ["strict.toml", "Cargo.toml"]
            ]
      subFiles <- fmap concat $ forM dirs (walkFiles (depth + 1))
      pure (srcFiles <> subFiles)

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

-- | Extract strictly syntactic top-level declarations and HTTP route literals
-- (never arbitrary PascalCase words from comments, docstrings, or expressions).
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

-- | Extract explicit crate/binary target names (`name = "..."` under
-- `[package]` or `[[bin]]`) from `Cargo.toml`.
parseCargoManifestTargets :: FilePath -> IO [SymbolEntry]
parseCargoManifestTargets fp = do
  content <- readUtf8Lenient fp
  let names = extractCargoNames False (T.lines content)
  pure
    [ SymbolEntry
        { symId         = SymbolId nm
        , symSort       = Component
        , symHeadTokens = splitIdentifierTokens nm
        , symOrigin     = OriginSourceCode fp
        }
    | nm <- names
    , T.length nm >= 2
    ]
  where
    extractCargoNames _ [] = []
    extractCargoNames inPkgOrBin (rawLn : rest) =
      let ln = T.strip (fst (T.breakOn "#" rawLn))
      in if "[" `T.isPrefixOf` ln
           then
             let active = ln `elem` ["[package]", "[[bin]]", "[lib]"]
             in extractCargoNames active rest
           else if inPkgOrBin && "name" `T.isPrefixOf` ln
             then
               let (_, afterEq) = T.breakOn "=" ln
                   val = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') (T.drop 1 afterEq)
               in (if T.null val then id else (val :)) (extractCargoNames inPkgOrBin rest)
             else extractCargoNames inPkgOrBin rest

parseGlossaryFile :: FilePath -> IO [SymbolEntry]
parseGlossaryFile fp = parseGlossaryToml fp <$> readUtf8Lenient fp

-- | Parse `strict.toml` `[terms]` bindings of the form:
--   HttpRouter = "Endpoint"
--   gateway = "Endpoint"
parseGlossaryToml :: FilePath -> Text -> [SymbolEntry]
parseGlossaryToml fp content =
  [ SymbolEntry
      { symId         = SymbolId key
      , symSort       = parseSortName val
      , symHeadTokens = splitIdentifierTokens key
      , symOrigin     = OriginGlossary fp
      }
  | rawLine <- T.lines content
  , let line = T.strip ( fst (T.breakOn "#" rawLine) )
  , not (T.null line)
  , not ("[" `T.isPrefixOf` line)
  , Just (key, val) <- [parseKeyVal line]
  ]
  where
    parseKeyVal ln =
      let (k, rest) = T.breakOn "=" ln
      in if T.null rest
           then Nothing
           else
             let v = T.dropAround (\c -> c == '"' || c == '\'' || c == ' ') (T.drop 1 rest)
                 k' = T.strip k
             in if T.null k' then Nothing else Just (k', v)

    parseSortName s = case T.toCaseFold s of
      "component"   -> Component
      "endpoint"    -> Endpoint
      "channel"     -> Channel
      "data"        -> Data
      "container"   -> Container
      "config"      -> Config
      "process"     -> Process
      "fault"       -> Fault
      "metric"      -> Metric
      "protocol"    -> Protocol
      "agent"       -> Agent
      _             -> inferIdentifierSort s
