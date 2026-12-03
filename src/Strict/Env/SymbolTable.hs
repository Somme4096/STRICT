{-# LANGUAGE NamedFieldPuns #-}

-- | Closed-world static signature \Sigma / \Gamma mapping domain identifiers,
-- head nouns, and project glossary entries to ontological sorts.
module Strict.Env.SymbolTable
  ( SymbolOrigin (..)
  , SymbolEntry (..)
  , SymbolTable (..)
  , CaseLookupResult (..)
  , emptySymbolTable
  , insertSymbol
  , lookupExactSymbol
  , lookupCaseExactStatus
  , lookupCaseExactSymbol
  , lookupByHeadNoun
  , ArchitecturalMetaphor (..)
  , MetaphorProfile (..)
  , architecturalMetaphorName
  , allArchitecturalMetaphors
  , parseArchitecturalMetaphor
  , metaphorProfile
  , metaphorSort
  , suggestCompatibleSymbols
  , suggestCodeNearMatches
  , suggestEnglishHypernyms
  , metaphorHeadAffinities
  , inferIdentifierSort
  , IdentRunState (..)
  , splitIdentifierTokens
  ) where

import Data.Char (isAlphaNum, isDigit, isLower, isUpper)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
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

-- | Explicit outcome of case-sensitive symbol resolution in 'SymbolTable'.
data CaseLookupResult
  = CaseExactMatch !SymbolEntry
  | GlossaryMatch !SymbolEntry
  | CaseMismatch !SymbolEntry
  | SymbolAbsent
  deriving stock (Eq, Show)

emptySymbolTable :: SymbolTable
emptySymbolTable = SymbolTable Map.empty Map.empty Set.empty

insertSymbol :: SymbolEntry -> SymbolTable -> SymbolTable
insertSymbol entry@SymbolEntry { symId, symHeadTokens, symOrigin } SymbolTable { stByExact, stByHead, stGlossary } =
  let exactKey = T.toCaseFold (unSymbolId symId)
      stExact' = Map.insert exactKey entry stByExact
      headToks = map T.toCaseFold symHeadTokens
      stHead'  = case listToMaybe (reverse headToks) of
        Just lastTok
          | T.length lastTok >= 3 ->
              Map.insertWith mergeUniqueEntries lastTok [entry] stByHead
          | otherwise -> stByHead
        Nothing -> stByHead
      stGloss' = case symOrigin of
        OriginGlossary {}   -> Set.insert exactKey stGlossary
        OriginSourceCode {} -> stGlossary
  in SymbolTable stExact' stHead' stGloss'

mergeUniqueEntries :: [SymbolEntry] -> [SymbolEntry] -> [SymbolEntry]
mergeUniqueEntries xs ys =
  let seen = Set.fromList [symId y | y <- ys]
  in [x | x <- xs, symId x `Set.notMember` seen] <> ys

lookupExactSymbol :: Text -> SymbolTable -> Maybe SymbolEntry
lookupExactSymbol raw SymbolTable { stByExact } =
  Map.lookup (T.toCaseFold raw) stByExact

-- | Classify whether a query matches an exact orthographic entry, a sanctioned
-- glossary term, a case-mismatched source symbol, or is absent.
lookupCaseExactStatus :: Text -> SymbolTable -> CaseLookupResult
lookupCaseExactStatus raw tbl =
  case lookupExactSymbol raw tbl of
    Nothing -> SymbolAbsent
    Just e
      | unSymbolId (symId e) == raw -> CaseExactMatch e
      | otherwise -> case symOrigin e of
          OriginGlossary {}   -> GlossaryMatch e
          OriginSourceCode {} -> CaseMismatch e

-- | Case-sensitive symbol lookup for object-language quotation (`code` spans),
-- accepting either an exact orthographic match (`unSymbolId symId == raw`) or
-- an explicitly declared `strict.toml` glossary entry.
lookupCaseExactSymbol :: Text -> SymbolTable -> Maybe SymbolEntry
lookupCaseExactSymbol raw tbl = case lookupCaseExactStatus raw tbl of
  CaseExactMatch e -> Just e
  GlossaryMatch e  -> Just e
  CaseMismatch {}  -> Nothing
  SymbolAbsent     -> Nothing

lookupByHeadNoun :: Text -> SymbolTable -> [SymbolEntry]
lookupByHeadNoun noun SymbolTable { stByHead } =
  let k = singularize (T.toCaseFold noun)
  in Map.findWithDefault [] k stByHead

-- | Closed vocabulary of architectural metaphors recognized by STRICT.
data ArchitecturalMetaphor
  = MetaGateway
  | MetaBridge
  | MetaPipeline
  | MetaEngine
  | MetaOrchestrator
  | MetaFabric
  | MetaMesh
  | MetaLayer
  | MetaBus
  | MetaEcosystem
  | MetaParadigm
  | MetaSynergy
  | MetaLandscape
  | MetaBackbone
  | MetaPillar
  | MetaSubstratum
  | MetaPortal
  | MetaConductor
  | MetaMachinery
  | MetaFacade
  | MetaHub
  | MetaSentinel
  | MetaBoundary
  | MetaSubstrate
  | MetaCatalyst
  | MetaNexus
  | MetaVortex
  | MetaScaffold
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Sort, plain-English hypernyms, and code-head affinities for a metaphor.
data MetaphorProfile = MetaphorProfile
  { mpSort       :: !OntoSort
  , mpHypernyms  :: !(NonEmpty Text)
  , mpAffinities :: ![Text]
  }
  deriving stock (Eq, Show)

-- | Canonical surface lemma for an 'ArchitecturalMetaphor'.
architecturalMetaphorName :: ArchitecturalMetaphor -> Text
architecturalMetaphorName = \case
  MetaGateway      -> "gateway"
  MetaBridge       -> "bridge"
  MetaPipeline     -> "pipeline"
  MetaEngine       -> "engine"
  MetaOrchestrator -> "orchestrator"
  MetaFabric       -> "fabric"
  MetaMesh         -> "mesh"
  MetaLayer        -> "layer"
  MetaBus          -> "bus"
  MetaEcosystem    -> "ecosystem"
  MetaParadigm     -> "paradigm"
  MetaSynergy      -> "synergy"
  MetaLandscape    -> "landscape"
  MetaBackbone     -> "backbone"
  MetaPillar       -> "pillar"
  MetaSubstratum   -> "substratum"
  MetaPortal       -> "portal"
  MetaConductor    -> "conductor"
  MetaMachinery    -> "machinery"
  MetaFacade       -> "facade"
  MetaHub          -> "hub"
  MetaSentinel     -> "sentinel"
  MetaBoundary     -> "boundary"
  MetaSubstrate    -> "substrate"
  MetaCatalyst     -> "catalyst"
  MetaNexus        -> "nexus"
  MetaVortex       -> "vortex"
  MetaScaffold     -> "scaffold"

-- | Complete list of canonical architectural metaphor surface lemmas.
allArchitecturalMetaphors :: [Text]
allArchitecturalMetaphors =
  [ architecturalMetaphorName m
  | m <- [minBound .. maxBound]
  ]

metaphorByName :: Map Text ArchitecturalMetaphor
metaphorByName =
  Map.fromList
    [ (T.toCaseFold (architecturalMetaphorName m), m)
    | m <- [minBound .. maxBound]
    ]

-- | Case-insensitively resolve a surface noun to an 'ArchitecturalMetaphor'.
parseArchitecturalMetaphor :: Text -> Maybe ArchitecturalMetaphor
parseArchitecturalMetaphor raw =
  Map.lookup (T.toCaseFold (T.strip raw)) metaphorByName

-- | Ontological sort, register-preserving hypernyms, and head affinities for
-- every 'ArchitecturalMetaphor'.
metaphorProfile :: ArchitecturalMetaphor -> MetaphorProfile
metaphorProfile = \case
  MetaGateway -> MetaphorProfile
    { mpSort       = Endpoint
    , mpHypernyms  = "endpoint" :| ["router"]
    , mpAffinities = ["router", "endpoint", "handler", "ingress", "proxy", "server", "api"]
    }
  MetaBridge -> MetaphorProfile
    { mpSort       = Channel
    , mpHypernyms  = "client" :| ["channel"]
    , mpAffinities = ["adapter", "client", "connector", "codec", "ffi"]
    }
  MetaPipeline -> MetaphorProfile
    { mpSort       = Process
    , mpHypernyms  = "process" :| ["queue"]
    , mpAffinities = ["pass", "stage", "stream", "queue", "worker", "runner"]
    }
  MetaEngine -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["evaluator", "checker", "parser", "compiler", "solver", "processor"]
    }
  MetaOrchestrator -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "worker" :| ["service"]
    , mpAffinities = ["scheduler", "runner", "coordinator", "dispatcher", "worker", "supervisor"]
    }
  MetaFabric -> MetaphorProfile
    { mpSort       = Channel
    , mpHypernyms  = "channel" :| ["queue"]
    , mpAffinities = ["bus", "channel", "network", "transport", "router"]
    }
  MetaMesh -> MetaphorProfile
    { mpSort       = Channel
    , mpHypernyms  = "channel" :| ["router"]
    , mpAffinities = ["router", "client", "pool", "transport", "channel"]
    }
  MetaLayer -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "module" :| ["component"]
    , mpAffinities = ["module", "service", "store", "cache", "middleware", "handler"]
    }
  MetaBus -> MetaphorProfile
    { mpSort       = Channel
    , mpHypernyms  = "queue" :| ["channel"]
    , mpAffinities = ["queue", "channel", "broker", "dispatcher"]
    }
  MetaEcosystem -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaParadigm -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaSynergy -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaLandscape -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaBackbone -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["router", "channel", "service", "module"]
    }
  MetaPillar -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaSubstratum -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["store", "runtime", "service", "module"]
    }
  MetaPortal -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "endpoint" :| ["server"]
    , mpAffinities = ["endpoint", "server", "router", "handler", "ingress"]
    }
  MetaConductor -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "worker" :| ["service"]
    , mpAffinities = ["scheduler", "runner", "coordinator", "dispatcher", "worker"]
    }
  MetaMachinery -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaFacade -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "module" :| ["endpoint"]
    , mpAffinities = ["interface", "adapter", "handler", "module", "endpoint"]
    }
  MetaHub -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "router" :| ["server"]
    , mpAffinities = ["router", "server", "broker", "dispatcher", "handler"]
    }
  MetaSentinel -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "validator" :| ["checker"]
    , mpAffinities = ["validator", "checker", "guard", "handler"]
    }
  MetaBoundary -> MetaphorProfile
    { mpSort       = Endpoint
    , mpHypernyms  = "endpoint" :| ["module"]
    , mpAffinities = ["validator", "handler", "schema", "parser", "interface", "port", "adapter"]
    }
  MetaSubstrate -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["store", "runtime", "service", "module"]
    }
  MetaCatalyst -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["worker", "handler", "service", "module"]
    }
  MetaNexus -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "router" :| ["module"]
    , mpAffinities = ["router", "broker", "service", "module"]
    }
  MetaVortex -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = defaultMetaphorAffinities
    }
  MetaScaffold -> MetaphorProfile
    { mpSort       = Component
    , mpHypernyms  = "component" :| ["module"]
    , mpAffinities = ["module", "service", "handler"]
    }

defaultMetaphorAffinities :: [Text]
defaultMetaphorAffinities = ["handler", "service", "router", "module"]

-- | Infer the expected ontological sort for a surface metaphor lemma.
metaphorSort :: Text -> OntoSort
metaphorSort raw = case parseArchitecturalMetaphor raw of
  Just meta -> mpSort (metaphorProfile meta)
  Nothing   -> Component

-- | Rank grounded NOMINAL symbols in \Gamma_{ext} with verified morphemic
-- affinity (never lowercase helper functions and never zero-affinity guesses!).
suggestCompatibleSymbols :: OntoSort -> Text -> SymbolTable -> [SymbolEntry]
suggestCompatibleSymbols targetSort surfaceMetaphor SymbolTable { stByExact } =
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
    metaHints :: [Text]
    metaHints = metaphorHeadAffinities (T.toCaseFold surfaceMetaphor)

    isGlossary :: SymbolEntry -> Bool
    isGlossary SymbolEntry { symOrigin } = case symOrigin of
      OriginGlossary {}   -> True
      OriginSourceCode {} -> False

    -- Exclude camelCase/snake_case verb functions (`routeRequest`, `parse_args`)
    -- from nominal NP replacement suggestions!
    isNominalTypeOrRoute :: SymbolEntry -> Bool
    isNominalTypeOrRoute SymbolEntry { symId = SymbolId s, symOrigin } =
      case symOrigin of
        OriginGlossary {}   -> True
        OriginSourceCode {} ->
          "/" `T.isPrefixOf` s
          || case T.uncons s of
               Just pair -> isUpper (fst pair)
               Nothing   -> False

    isCompatible :: OntoSort -> Bool
    isCompatible s =
      case checkSelection s targetSort of
        Subsumed     -> True
        Coerced {}   -> True
        SortClash {} -> False

    countAffinityHits :: SymbolEntry -> Int
    countAffinityHits SymbolEntry { symHeadTokens } =
      length [ () | tok <- map T.toCaseFold symHeadTokens, tok `elem` metaHints ]

    scoreEntry :: Int -> SymbolEntry -> Int
    scoreEntry hits SymbolEntry { symSort, symOrigin } =
      let sortBonus :: Int
          sortBonus
            | symSort == targetSort          = 30
            | symSort `isSubsort` targetSort = 20
            | otherwise                      = 5
          originBonus = case symOrigin of
            OriginGlossary {}   -> 15
            OriginSourceCode {} -> 10
      in sortBonus + 30 * hits + originBonus

-- | Metric similarity matcher for UnboundCode (`HttpRoutre` -> `HttpRouter`)
-- combining Character-Bigram Sorensen-Dice similarity and Morpheme Jaccard
-- with a strict abstention gate (\tau = 0.45) to eliminate out-of-place guesses.
suggestCodeNearMatches :: OntoSort -> Text -> SymbolTable -> [SymbolEntry]
suggestCodeNearMatches targetSort queryRaw SymbolTable { stByExact } =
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
      | otherwise      = zipWith (\a b -> T.pack [a, b]) (T.unpack t) (drop 1 (T.unpack t))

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
-- StdPrimitives!) conditioned on the metaphor, governing clause predicate, and
-- ontological sort fallback.
suggestEnglishHypernyms :: Text -> Text -> OntoSort -> [Text]
suggestEnglishHypernyms metaRaw verbLemma oSort =
  let v = T.toCaseFold verbLemma
  in case parseArchitecturalMetaphor metaRaw of
       Nothing -> sortFallbackHypernyms oSort
       Just meta -> case meta of
         MetaGateway
           | v `elem` ["route", "dispatch", "forward"] -> ["router", "endpoint"]
           | otherwise                                 -> defaultHypernyms meta
         MetaBoundary
           | v `elem` ["validate", "verify", "parse", "check", "reject"] -> ["validator", "endpoint"]
           | otherwise                                                   -> defaultHypernyms meta
         MetaLayer
           | v `elem` ["store", "cache", "read", "write"] -> ["store", "cache"]
           | otherwise                                    -> defaultHypernyms meta
         MetaEngine
           | v `elem` ["parse", "decode"]   -> ["parser", "component"]
           | v `elem` ["validate", "check"] -> ["validator", "checker"]
           | otherwise                      -> defaultHypernyms meta
         MetaBridge       -> defaultHypernyms meta
         MetaPipeline     -> defaultHypernyms meta
         MetaOrchestrator -> defaultHypernyms meta
         MetaFabric       -> defaultHypernyms meta
         MetaMesh         -> defaultHypernyms meta
         MetaBus          -> defaultHypernyms meta
         MetaEcosystem    -> defaultHypernyms meta
         MetaParadigm     -> defaultHypernyms meta
         MetaSynergy      -> defaultHypernyms meta
         MetaLandscape    -> defaultHypernyms meta
         MetaBackbone     -> defaultHypernyms meta
         MetaPillar       -> defaultHypernyms meta
         MetaSubstratum   -> defaultHypernyms meta
         MetaPortal       -> defaultHypernyms meta
         MetaConductor    -> defaultHypernyms meta
         MetaMachinery    -> defaultHypernyms meta
         MetaFacade       -> defaultHypernyms meta
         MetaHub          -> defaultHypernyms meta
         MetaSentinel     -> defaultHypernyms meta
         MetaSubstrate    -> defaultHypernyms meta
         MetaCatalyst     -> defaultHypernyms meta
         MetaNexus        -> defaultHypernyms meta
         MetaVortex       -> defaultHypernyms meta
         MetaScaffold     -> defaultHypernyms meta
  where
    defaultHypernyms :: ArchitecturalMetaphor -> [Text]
    defaultHypernyms = NE.toList . mpHypernyms . metaphorProfile

    sortFallbackHypernyms :: OntoSort -> [Text]
    sortFallbackHypernyms = \case
      TopSort     -> ["component", "module"]
      Artifact    -> ["component", "module"]
      Component   -> ["component", "module"]
      Endpoint    -> ["endpoint", "router"]
      Channel     -> ["channel", "queue"]
      Data        -> ["payload", "record"]
      Container   -> ["buffer", "store"]
      Config      -> ["config", "policy"]
      Eventuality -> ["process", "operation"]
      Process     -> ["process", "operation"]
      Abstract    -> ["metric", "schema"]
      Fault       -> ["error", "fault"]
      Metric      -> ["metric", "bound"]
      Protocol    -> ["protocol", "schema"]
      Agent       -> ["caller", "operator"]
      BotSort     -> ["component", "module"]

-- | Morphemic head affinities for ranking compatible grounded repository symbols.
metaphorHeadAffinities :: Text -> [Text]
metaphorHeadAffinities raw = case parseArchitecturalMetaphor raw of
  Just meta -> mpAffinities (metaphorProfile meta)
  Nothing   -> defaultMetaphorAffinities

-- | Lexer state tracking character runs inside camelCase/PascalCase identifiers.
data IdentRunState
  = IdentEmpty
  | IdentLower !String
  | IdentUpper !String
  | IdentDigit !String
  deriving stock (Eq, Show)

-- | Decompose PascalCase, camelCase, snake_case, kebab-case, and URI routes
-- into constituent lexical morphemes.
splitIdentifierTokens :: Text -> [Text]
splitIdentifierTokens raw =
  let cleaned = T.map (\c -> if isAlphaNum c then c else ' ') raw
      chunks  = T.words cleaned
  in concatMap splitChunk chunks
  where
    flushState :: IdentRunState -> [Text]
    flushState = \case
      IdentEmpty     -> []
      IdentLower acc -> [T.pack (reverse acc)]
      IdentUpper acc -> [T.pack (reverse acc)]
      IdentDigit acc -> [T.pack (reverse acc)]

    splitChunk :: Text -> [Text]
    splitChunk = go IdentEmpty . T.unpack
      where
        go :: IdentRunState -> String -> [Text]
        go st [] = flushState st
        go st (c : cs)
          | isUpper c = case st of
              IdentEmpty     -> go (IdentUpper [c]) cs
              IdentUpper acc -> go (IdentUpper (c : acc)) cs
              IdentLower acc -> T.pack (reverse acc) : go (IdentUpper [c]) cs
              IdentDigit acc -> T.pack (reverse acc) : go (IdentUpper [c]) cs
          | isLower c = case st of
              IdentEmpty     -> go (IdentLower [c]) cs
              IdentLower acc -> go (IdentLower (c : acc)) cs
              IdentDigit acc -> go (IdentLower (c : acc)) cs
              IdentUpper acc -> case acc of
                []       -> go (IdentLower [c]) cs
                (u : ps)
                  | null ps   -> go (IdentLower [c, u]) cs
                  | otherwise -> T.pack (reverse ps) : go (IdentLower [c, u]) cs
          | isDigit c = case st of
              IdentEmpty     -> go (IdentDigit [c]) cs
              IdentLower acc -> go (IdentDigit (c : acc)) cs
              IdentUpper acc -> go (IdentDigit (c : acc)) cs
              IdentDigit acc -> go (IdentDigit (c : acc)) cs
          | otherwise =
              flushState st <> go IdentEmpty cs

-- | Morpho-ontological sort inference over identifier head morphemes.
inferIdentifierSort :: Text -> OntoSort
inferIdentifierSort raw
  | "/" `T.isPrefixOf` raw = Endpoint
  | "Err" `T.isPrefixOf` raw || "Error" `T.isSuffixOf` raw || "Exception" `T.isSuffixOf` raw = Fault
  | otherwise =
      case listToMaybe (reverse (map T.toCaseFold (splitIdentifierTokens raw))) of
        Just hd -> classifyHead hd
        Nothing -> Artifact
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
