-- | Closed-world static signature \Sigma / \Gamma mapping domain identifiers,
-- head nouns, and project glossary entries to ontological sorts.
module Strict.Env.SymbolTable
  ( SymbolOrigin (..)
  , SymbolEntry (..)
  , SymbolTable (..)
  , emptySymbolTable
  , insertSymbol
  , lookupExactSymbol
  , lookupCaseExactSymbol
  , lookupByHeadNoun
  , suggestCompatibleSymbols
  , suggestCodeNearMatches
  , suggestEnglishHypernyms
  , inferIdentifierSort
  , splitIdentifierTokens
  ) where

import Data.Char (isAlphaNum, isLower, isUpper)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Semantics.Sort

data SymbolOrigin
  = OriginSourceCode !FilePath
  | OriginGlossary !FilePath
  deriving stock (Eq, Ord, Show)

data SymbolEntry = SymbolEntry
  { symId         :: !SymbolId
  , symSort       :: !OntoSort
  , symHeadTokens :: ![Text]
  , symOrigin     :: !SymbolOrigin
  }
  deriving stock (Eq, Ord, Show)

data SymbolTable = SymbolTable
  { stByExact  :: !(Map Text SymbolEntry)
    -- ^ Case-folded full symbol name -> entry
  , stByHead   :: !(Map Text [SymbolEntry])
    -- ^ Case-folded final/head morpheme (e.g. "router" from "HttpRouter") -> entries
  , stGlossary :: !(Set Text)
    -- ^ Explicitly sanctioned architectural terms in strict.toml
  }
  deriving stock (Eq, Show)

emptySymbolTable :: SymbolTable
emptySymbolTable = SymbolTable Map.empty Map.empty Set.empty

insertSymbol :: SymbolEntry -> SymbolTable -> SymbolTable
insertSymbol entry@SymbolEntry {..} SymbolTable {..} =
  let exactKey = T.toCaseFold (unSymbolId symId)
      stExact' = Map.insertWith (\new _old -> new) exactKey entry stByExact
      headToks = map T.toCaseFold symHeadTokens
      stHead'  = case reverse headToks of
        (lastTok : _) | T.length lastTok >= 3 ->
          Map.insertWith mergeUnique lastTok [entry] stByHead
        _ -> stByHead
      stGloss' = case symOrigin of
        OriginGlossary _ -> Set.insert exactKey stGlossary
        _                -> stGlossary
  in SymbolTable stExact' stHead' stGloss'
  where
    mergeUnique :: [SymbolEntry] -> [SymbolEntry] -> [SymbolEntry]
    mergeUnique xs ys =
      let seen = Set.fromList [sid | SymbolEntry { symId = sid } <- ys]
      in [x | x@SymbolEntry { symId = xid } <- xs, xid `Set.notMember` seen] <> ys

lookupExactSymbol :: Text -> SymbolTable -> Maybe SymbolEntry
lookupExactSymbol raw SymbolTable {..} =
  Map.lookup (T.toCaseFold raw) stByExact

-- | Case-sensitive symbol lookup for object-language quotation (`code` spans),
-- accepting either an exact orthographic match (`unSymbolId symId == raw`) or
-- an explicitly declared `strict.toml` glossary entry.
lookupCaseExactSymbol :: Text -> SymbolTable -> Maybe SymbolEntry
lookupCaseExactSymbol raw tbl =
  case lookupExactSymbol raw tbl of
    Just e
      | unSymbolId (symId e) == raw
        || (case symOrigin e of OriginGlossary _ -> True; _ -> False) ->
          Just e
    _ -> Nothing

lookupByHeadNoun :: Text -> SymbolTable -> [SymbolEntry]
lookupByHeadNoun noun SymbolTable {..} =
  let k = singularize (T.toCaseFold noun)
  in Map.findWithDefault [] k stByHead

-- | Rank grounded NOMINAL symbols in \Gamma_{ext} with verified morphemic
-- affinity (never lowercase helper functions and never zero-affinity guesses!).
suggestCompatibleSymbols :: OntoSort -> Text -> SymbolTable -> [SymbolEntry]
suggestCompatibleSymbols targetSort surfaceMetaphor SymbolTable {..} =
  let allEntries = Map.elems stByExact
      compatible =
        [ (scoreEntry hits e, e)
        | e <- allEntries
        , isNominalTypeOrRoute e
        , isCompatible (symSort e)
        , let hits = countAffinityHits e
        , targetSort == Fault || hits >= 1 || isGlossary e
        ]
  in map snd $ take 3 $ sortOn (Down . fst) compatible
  where
    metaHints = metaphorHeadAffinities (T.toCaseFold surfaceMetaphor)

    isGlossary SymbolEntry { symOrigin = OriginGlossary _ } = True
    isGlossary _ = False

    -- Exclude camelCase/snake_case verb functions (`routeRequest`, `parse_args`)
    -- from nominal NP replacement suggestions!
    isNominalTypeOrRoute SymbolEntry { symId = SymbolId s, symOrigin = orig } =
      case orig of
        OriginGlossary _ -> True
        OriginSourceCode _ ->
          "/" `T.isPrefixOf` s
          || (case T.uncons s of Just (c, _) -> isUpper c; Nothing -> False)

    isCompatible s =
      case checkSelection s targetSort of
        SortClash _ _ -> targetSort == TopSort
        _             -> True

    countAffinityHits SymbolEntry {..} =
      length [ () | tok <- map T.toCaseFold symHeadTokens, tok `elem` metaHints ]

    scoreEntry hits SymbolEntry {..} =
      let sortBonus :: Int
          sortBonus
            | symSort == targetSort          = 30
            | symSort `isSubsort` targetSort = 20
            | otherwise                      = 5
          originBonus = case symOrigin of
            OriginGlossary _   -> 15
            OriginSourceCode _ -> 10
      in sortBonus + 30 * hits + originBonus

-- | Metric similarity matcher for UnboundCode (`HttpRoutre` -> `HttpRouter`)
-- combining Character-Bigram Sorensen-Dice similarity and Morpheme Jaccard
-- with a strict abstention gate (\tau = 0.45) to eliminate out-of-place guesses.
suggestCodeNearMatches :: OntoSort -> Text -> SymbolTable -> [SymbolEntry]
suggestCodeNearMatches targetSort queryRaw SymbolTable {..} =
  let qLow   = T.toCaseFold queryRaw
      qBigs  = charBigrams qLow
      qMorph = Set.fromList (map T.toCaseFold (splitIdentifierTokens queryRaw))
      scored =
        [ (simScore, e)
        | e <- Map.elems stByExact
        , let sRaw   = unSymbolId (symId e)
              sLow   = T.toCaseFold sRaw
              minLen = min (T.length qLow) (T.length sLow)
              maxLen = max (T.length qLow) (T.length sLow)
              dice   = bigramDice qBigs (charBigrams sLow)
              mSet   = Set.fromList (map T.toCaseFold (symHeadTokens e))
              mJacc  = setJaccard qMorph mSet
              sortBoost = if symSort e == targetSort then 0.04 else 0.0
              simScore  = max dice (0.50 * dice + 0.50 * mJacc) + sortBoost
        , minLen * 3 >= maxLen * 2
        , dice >= 0.50 || mJacc >= 0.50
        , simScore >= 0.55
        ]
  in map snd $ take 2 $ sortOn (Down . fst) scored
  where
    charBigrams :: Text -> [Text]
    charBigrams t
      | T.length t < 2 = [t | not (T.null t)]
      | otherwise      = T.chunksOf 1 "" <> zipWith (\a b -> T.pack [a, b]) (T.unpack t) (drop 1 (T.unpack t))

    bigramDice :: [Text] -> [Text] -> Double
    bigramDice as bs
      | null as || null bs = 0.0
      | otherwise =
          let sA = Set.fromList as
              sB = Set.fromList bs
              inter = Set.size (Set.intersection sA sB)
          in (2.0 * fromIntegral inter) / fromIntegral (Set.size sA + Set.size sB)

    setJaccard :: Set Text -> Set Text -> Double
    setJaccard a b =
      let u = Set.size (Set.union a b)
      in if u == 0 then 0.0 else fromIntegral (Set.size (Set.intersection a b)) / fromIntegral u

-- | Register-preserving plain-English technical hypernyms (all closed-class
-- StdPrimitives!) conditioned on the metaphor and governing clause predicate.
suggestEnglishHypernyms :: Text -> Text -> OntoSort -> [Text]
suggestEnglishHypernyms metaRaw verbLemma _sort =
  let m = T.toCaseFold metaRaw
      v = T.toCaseFold verbLemma
  in case m of
       "gateway"
         | v `elem` ["route", "dispatch", "forward"] -> ["router", "endpoint"]
         | otherwise                                 -> ["endpoint", "router"]
       "portal"       -> ["endpoint", "server"]
       "boundary"
         | v `elem` ["validate", "verify", "parse", "check", "reject"] -> ["validator", "endpoint"]
         | otherwise                                                   -> ["endpoint", "module"]
       "layer"
         | v `elem` ["store", "cache", "read", "write"] -> ["store", "cache"]
         | otherwise                                    -> ["module", "component"]
       "orchestrator" -> ["worker", "service"]
       "conductor"    -> ["worker", "service"]
       "engine"
         | v `elem` ["parse", "decode"]       -> ["parser", "component"]
         | v `elem` ["validate", "check"]     -> ["validator", "checker"]
         | otherwise                          -> ["component", "module"]
       "machinery"    -> ["component", "module"]
       "pipeline"     -> ["process", "queue"]
       "fabric"       -> ["channel", "queue"]
       "mesh"         -> ["channel", "router"]
       "bus"          -> ["queue", "channel"]
       "bridge"       -> ["client", "channel"]
       "facade"       -> ["module", "endpoint"]
       "hub"          -> ["router", "server"]
       "sentinel"     -> ["validator", "checker"]
       _              -> ["component", "module"]

metaphorHeadAffinities :: Text -> [Text]
metaphorHeadAffinities = \case
  "gateway"      -> ["router", "endpoint", "handler", "ingress", "proxy", "server", "api"]
  "boundary"     -> ["validator", "handler", "schema", "parser", "interface", "port", "adapter"]
  "layer"        -> ["module", "service", "store", "cache", "middleware", "handler"]
  "orchestrator" -> ["scheduler", "runner", "coordinator", "dispatcher", "worker", "supervisor"]
  "engine"       -> ["evaluator", "checker", "parser", "compiler", "solver", "processor"]
  "pipeline"     -> ["pass", "stage", "stream", "queue", "worker", "runner"]
  "fabric"       -> ["bus", "channel", "network", "transport", "router"]
  "mesh"         -> ["router", "client", "pool", "transport", "channel"]
  "bridge"       -> ["adapter", "client", "connector", "codec", "ffi"]
  "bus"          -> ["queue", "channel", "broker", "dispatcher"]
  _              -> ["handler", "service", "router", "module"]

-- | Decompose PascalCase, camelCase, snake_case, kebab-case, and URI routes
-- into constituent lexical morphemes.
splitIdentifierTokens :: Text -> [Text]
splitIdentifierTokens raw =
  let cleaned = T.map (\c -> if isAlphaNum c then c else ' ') raw
      chunks  = T.words cleaned
  in concatMap splitCamel chunks
  where
    splitCamel :: Text -> [Text]
    splitCamel t
      | T.null t  = []
      | otherwise = go [] (T.unpack t)

    go acc [] = [T.pack (reverse acc) | not (null acc)]
    go [] (c : cs) = go [c] cs
    go (p : ps) (c : cs)
      | isLower p && isUpper c =
          T.pack (reverse (p : ps)) : go [c] cs
      | isUpper p && isUpper c && (case cs of (n : _) -> isLower n; [] -> False) =
          T.pack (reverse (p : ps)) : go [c] cs
      | otherwise = go (c : p : ps) cs

-- | Morpho-ontological sort inference over identifier head morphemes.
inferIdentifierSort :: Text -> OntoSort
inferIdentifierSort raw
  | "/" `T.isPrefixOf` raw = Endpoint
  | "Err" `T.isPrefixOf` raw || "Error" `T.isSuffixOf` raw || "Exception" `T.isSuffixOf` raw = Fault
  | otherwise =
      case reverse (map T.toCaseFold (splitIdentifierTokens raw)) of
        (hd : _) -> classifyHead hd
        []       -> Artifact
  where
    classifyHead h
      | h `elem` ["endpoint", "route", "router", "handler", "controller", "rpc", "ingress", "listener"] = Endpoint
      | h `elem` ["channel", "socket", "stream", "pipe", "queue", "topic", "bus"] = Channel
      | h `elem` ["map", "set", "table", "cache", "store", "buffer", "pool", "bucket", "tree", "list", "vec", "array", "chart", "grid"] = Container
      | h `elem` ["config", "option", "options", "setting", "settings", "flag", "flags", "env", "policy"] = Config
      | h `elem` ["err", "error", "fault", "panic", "violation", "clash", "failure", "mismatch", "diagnostic"] = Fault
      | h `elem` ["ms", "latency", "timeout", "limit", "quota", "rate", "count", "score", "metric", "size", "bound"] = Metric
      | h `elem` ["http", "grpc", "json", "protobuf", "tcp", "tls", "utf8", "sql", "toml", "yaml"] = Protocol
      | h `elem` ["parse", "check", "lint", "run", "sync", "flush", "dispatch", "validate", "compile", "harvest", "render"] = Process
      | h `elem` ["parser", "checker", "linter", "harvester", "tagger", "supertagger", "scheduler", "worker", "client", "server", "service", "daemon", "engine"] = Component
      | h `elem` ["token", "span", "ast", "payload", "record", "entry", "msg", "message", "request", "response", "key", "id", "symbol", "clause", "type"] = Data
      | otherwise = Component

singularize :: Text -> Text
singularize w
  | "ies" `T.isSuffixOf` w && T.length w > 4 = T.dropEnd 3 w <> "y"
  | "es"  `T.isSuffixOf` w && any (`T.isSuffixOf` w) ["ches", "shes", "xes", "sses"] = T.dropEnd 2 w
  | "s"   `T.isSuffixOf` w && not ("ss" `T.isSuffixOf` w) && T.length w > 3 = T.dropEnd 1 w
  | otherwise = w
