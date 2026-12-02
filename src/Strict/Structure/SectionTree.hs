-- | Genre- and RST-typed algebraic rose-tree model of Markdown document
-- hierarchy (Mann & Thompson 1988; Swales 1990; Genette 1997) with:
--   * Dependent Document-Root Topic Projection (\Pi (x_doc : Topic). Record{...})
--   * Coalgebraic Lifecycle State-Transition & Platform-Fiber Typing
--   * Paratextual & Enumerative-Catalog Exemptions
--   * Neo-Davidsonian Eventuality Jaccard/Gini vs Degeneracy-Free Lexicalized JSD
module Strict.Structure.SectionTree
  ( LifecycleStage (..)
  , SectionRole (..)
  , renderSectionRole
  , RawSection (..)
  , SectionNode (..)
  , StructureAlgo (..)
  , SiblingRelation (..)
  , SiblingPairMetric (..)
  , StructureStats (..)
  , StructureResult (..)
  , classifyHeadingRole
  , parseMarkdownSections
  , buildSectionTree
  , analyzeStructureJaccardGini
  , analyzeStructureJaccardGiniWith
  , analyzeStructureJSD
  , analyzeStructureJSDWith
  ) where

import Data.Char (isAlphaNum)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (ThresholdConfig (..), defaultThresholdConfig)
import Strict.Markdown.CommonMark
  ( ParsedMarkdown (..)
  , ParsedSection (..)
  , ProseSegment
  , parseCommonMarkDocument
  )
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Operational / procedural lifecycle phases forming a coalgebraic state
-- interface over shared repository artifacts (Init -> Exec -> Config -> Mutate -> Teardown).
data LifecycleStage
  = StageInit      -- ^ Installation, Setup, Building, Prerequisites
  | StageExec      -- ^ Quick Start, Usage, Running, Getting Started
  | StageConfig    -- ^ Configuration, Settings, Environment, Options
  | StageMutate    -- ^ Update, Upgrade, Migration, Refresh
  | StageTeardown  -- ^ Uninstall, Removal, Cleanup, Restore
  deriving stock (Eq, Ord, Show)

-- | Discourse module sort (\Sigma_{sec}) assigned to each heading node under
-- Rhetorical Structure Theory (RST) and Swalesian Genre Move Analysis.
data SectionRole
  = RoleDocRoot
    -- ^ Unique top-level H1 document title (`# rustDSH`): acts as a dependent
    -- module binder \Pi (x_doc : Topic). Record{...} binding the global topic,
    -- NOT a taxonomic coproduct branch.
  | RoleParatext
    -- ^ Genette (1997) administrative/paratextual periphery (`License`, `Credits`,
    -- `Contributing`, `Changelog`, `Security`, `Support`, `See Also`). Exempt from
    -- coproduct orthogonality (E501) and propositional balance (E502).
  | RoleCatalog
    -- ^ Enumerative reference directory (`Plugins`, `Documentation`, `Commands`,
    -- `API`, `Modules`, `Packages`, `Limitations`). Scales O(N) with artifacts;
    -- exempt from Gini skew against narrative sections.
  | RoleLifecycle !LifecycleStage
    -- ^ Procedural lifecycle transition move. Distinct stages over the same
    -- binary/script are dual state operations, not redundant claims!
  | RolePlatformFiber !Text
    -- ^ Dependent product projection \Pi (target : Env). Spec(target) (`CLI`,
    -- `Desktop`, `Web`, `Mobile`, `Linux`, `macOS`, `Windows`, `Docker`).
  | RoleConceptual
    -- ^ Descriptive / architectural domain branch (`Request Handling`,
    -- `Packet Handling`, `Overview`, `Routing`). Homogeneous RoleConceptual
    -- siblings under a shared parent MUST form an orthogonal coproduct partition!
  deriving stock (Eq, Ord, Show)

renderSectionRole :: SectionRole -> Text
renderSectionRole = \case
  RoleDocRoot          -> "DocRoot(Pi-Binder)"
  RoleParatext         -> "Paratext"
  RoleCatalog          -> "CatalogIndex"
  RoleLifecycle st     -> "Lifecycle(" <> T.pack (show st) <> ")"
  RolePlatformFiber pf -> "PlatformFiber(" <> pf <> ")"
  RoleConceptual       -> "ConceptualCoproduct"

-- | Classify a heading's rhetorical module role from its level, sibling H1 count,
-- and normalized heading tokens.
classifyHeadingRole :: Int -> Int -> Text -> SectionRole
classifyHeadingRole numH1 lvl rawTitle
  | lvl == 0 = RoleDocRoot
  | lvl == 1 && numH1 == 1 = RoleDocRoot
  | any (`elem` paratextStems) toks || any (`T.isInfixOf` low) paratextPhrases =
      RoleParatext
  | any (`elem` catalogStems) toks || any (`T.isInfixOf` low) catalogPhrases =
      RoleCatalog
  | Just pf <- detectPlatformFiber low toks =
      RolePlatformFiber pf
  | Just st <- detectLifecycleStage low toks =
      RoleLifecycle st
  | otherwise =
      RoleConceptual
  where
    low  = T.toCaseFold (T.strip rawTitle)
    toks = T.words $ T.map (\c -> if isAlphaNum c then c else ' ') low

    paratextStems =
      [ "license", "licensing", "credits", "credit", "acknowledgments"
      , "acknowledgements", "authors", "author", "changelog", "contributing"
      , "contributors", "support", "security", "citation", "citing"
      , "references", "bibliography", "faq", "appendix", "notes", "status"
      ]
    paratextPhrases =
      [ "see also", "third-party", "release history", "code of conduct" ]

    catalogStems =
      [ "plugins", "plugin", "documentation", "docs", "commands", "subcommands"
      , "packages", "crates", "modules", "endpoints", "routes", "glossary"
      , "limitations", "non-goals", "constraints", "invariants"
      ]
    catalogPhrases =
      [ "api reference", "cli reference", "command reference", "feature matrix" ]

    detectPlatformFiber l ws
      | l `elem` ["cli", "command line", "terminal", "tui"] = Just "cli"
      | l `elem` ["desktop", "gui", "gpui", "electron"]     = Just "desktop"
      | l `elem` ["web", "browser", "web ui", "server"]     = Just "web"
      | l `elem` ["mobile", "ios", "android"]               = Just "mobile"
      | any (`elem` ["linux", "macos", "windows", "wsl", "docker", "nix", "homebrew", "cargo"]) ws
      , length ws <= 2 = Just l
      | otherwise = Nothing

    detectLifecycleStage l ws
      | any (`elem` ["uninstall", "uninstalling", "removal", "remove", "teardown", "cleanup", "clean", "restore"]) ws =
          Just StageTeardown
      | any (`elem` ["update", "updating", "upgrade", "upgrading", "migration", "migrate", "refresh"]) ws =
          Just StageMutate
      | any (`elem` ["install", "installation", "installing", "setup", "build", "building", "prerequisites", "requirements"]) ws =
          Just StageInit
      | any (`elem` ["usage", "running", "quickstart", "tutorial", "walkthrough"]) ws
        || "quick start" `T.isInfixOf` l
        || "getting started" `T.isInfixOf` l =
          Just StageExec
      | any (`elem` ["configuration", "config", "configure", "settings", "options", "environment", "flags"]) ws =
          Just StageConfig
      | otherwise = Nothing

data RawSection = RawSection
  { rsLevel     :: !Int            -- ^ Heading depth (1..6, 0 for preamble)
  , rsTitle     :: !Text
  , rsTitleSpan :: !Span
  , rsSegments  :: ![ProseSegment] -- ^ Span-exact CommonMark attentional segments
  }
  deriving stock (Eq, Show)

data SectionNode a = SectionNode
  { snLevel     :: !Int
  , snTitle     :: !Text
  , snRole      :: !SectionRole
  , snTitleSpan :: !Span
  , snPayload   :: !a
  , snChildren  :: ![SectionNode a]
  }
  deriving stock (Eq, Show, Functor)

data StructureAlgo
  = AlgoJaccardGini
  | AlgoSortalJSD
  deriving stock (Eq, Ord, Show)

-- | Algebraic relationship between two sibling sections under a parent node.
data SiblingRelation
  = RelCoproductPeers       -- ^ Conceptual co-peers: must partition claims orthogonally
  | RelSameLifecycleRedund  -- ^ Duplicate lifecycle stage (e.g. two Install sections)
  | RelDistinctLifecycle    -- ^ Dual state-machine transitions (e.g. Install vs Uninstall)
  | RelDistinctPlatform     -- ^ Dependent platform fibers (e.g. CLI vs Desktop)
  | RelHeterogeneousMoves   -- ^ Distinct Swalesian macro-moves / Catalog / Paratext
  deriving stock (Eq, Ord, Show)

data SiblingPairMetric = SiblingPairMetric
  { spmLeftTitle    :: !Text
  , spmRightTitle   :: !Text
  , spmRelation     :: !SiblingRelation
  , spmSharedCount  :: !Int
  , spmSharedSample :: ![Text]
  , spmJaccard      :: !Double -- ^ Neo-Davidsonian eventuality Jaccard \in [0, 1]
  , spmSimpson      :: !Double -- ^ Szymkiewicz-Simpson containment |A \cap B| / min(|A|,|B|)
  , spmJSD          :: !Double -- ^ Lexicalized Eventuality JSD \in [0, 1] bits
  }
  deriving stock (Eq, Show)

data StructureStats = StructureStats
  { ssNumSections          :: !Int
  , ssGlobalTopics         :: ![Text]
  , ssSectionRoles         :: ![(Text, SectionRole)]
  , ssMaxGiniImbalance     :: !Double
  , ssMinNormalizedEntropy :: !Double
  , ssMaxJaccardOverlap    :: !Double
  , ssMinSiblingJSD        :: !Double
  , ssPairMetrics          :: ![SiblingPairMetric]
  }
  deriving stock (Eq, Show)

data StructureResult = StructureResult
  { srDiagnostics :: ![Diagnostic]
  , srStats       :: !StructureStats
  }
  deriving stock (Eq, Show)

-- | Parse a CommonMark + GFM document into heading-delimited 'RawSection's
-- via the tagless-final CommonMark frontend (supporting ATX & Setext headings,
-- emphasis/strong focus, GFM pipe tables, alerts, task lists, math, and
-- strikethrough elision with zero coordinate remapping).
parseMarkdownSections :: FilePath -> Text -> [RawSection]
parseMarkdownSections fp doc =
  let pm = parseCommonMarkDocument fp doc
  in [ RawSection
         { rsLevel     = psecLevel ps
         , rsTitle     = psecTitle ps
         , rsTitleSpan = psecTitleSpan ps
         , rsSegments  = psecSegments ps
         }
     | ps <- pmSections pm
     ]

-- | Fold a flat list of heading-delimited sections into a genre-typed rose tree.
buildSectionTree :: FilePath -> [(RawSection, a)] -> SectionNode (Maybe a)
buildSectionTree fp items =
  let numH1 = length [() | (rs, _) <- items, rsLevel rs == 1]
  in SectionNode
       { snLevel     = 0
       , snTitle     = "(Document Root)"
       , snRole      = RoleDocRoot
       , snTitleSpan = dummySpan fp
       , snPayload   = Nothing
       , snChildren  = buildForest numH1 items
       }
  where
    buildForest :: Int -> [(RawSection, a)] -> [SectionNode (Maybe a)]
    buildForest _ [] = []
    buildForest numH1 ((rs, payload) : rest) =
      let lvl = rsLevel rs
          role = classifyHeadingRole numH1 lvl (rsTitle rs)
          (descendants, siblingsAndUp) =
            span (\(r, _) -> rsLevel r > lvl && lvl > 0) rest
          node = SectionNode
            { snLevel     = lvl
            , snTitle     = rsTitle rs
            , snRole      = role
            , snTitleSpan = rsTitleSpan rs
            , snPayload   = Just payload
            , snChildren  = buildForest numH1 descendants
            }
      in node : buildForest numH1 siblingsAndUp

-- | Extract the Global Document Topic set T_{global} bound by `RoleDocRoot`
-- headings and their immediate preamble definitions (e.g. `# rustDSH` ->
-- `{"rustdsh", "rdsh"}`), so bound references to the document's own subject
-- are projected out of child orthogonality calculations.
extractGlobalTopics :: SectionNode (Maybe ([SentenceLF], Int)) -> Set Text
extractGlobalTopics root =
  Set.fromList $ concatMap docRootTokens (root : snChildren root)
  where
    docRootTokens node
      | snRole node == RoleDocRoot =
          let rawWords = T.words (T.map (\c -> if isAlphaNum c || c == '-' || c == '_' then c else ' ') (snTitle node))
              -- Single-token or camelCase/identifier H1 titles bind project names (e.g. `# rustDSH`)
              titleToks =
                [ T.toCaseFold w
                | length rawWords <= 2
                , w <- rawWords
                , T.length w >= 2
                , T.toCaseFold w `notElem` genericHeaderNouns
                ]
              -- Definitional copula in H1 lead ("`rdsh` (`rustDSH`) is a Rust wrapper...")
              preambleSubjs = case snPayload node of
                Just (sents, _) ->
                  [ stripPrefixKey (entityCanonicalKey ag)
                  | s <- sents
                  , c <- sentenceClauses s
                  , clfPredLemma c == "be"
                  , Just ag <- [clfAgent c]
                  ]
                Nothing -> []
          in filter (\t -> not (T.null t) && t `notElem` ("caller" : "author" : genericHeaderNouns))
               (titleToks <> preambleSubjs)
      | otherwise = []

    genericHeaderNouns =
      [ "document", "root", "preamble", "architecture", "specification", "overview"
      , "guide", "manual", "reference", "request", "processing", "system", "design"
      , "introduction", "summary", "readme", "project", "english"
      ]

    stripPrefixKey k =
      let s = snd (T.breakOnEnd ":" k)
      in if T.null s then k else s

analyzeStructureJaccardGini
  :: SectionNode (Maybe ([SentenceLF], Int))
  -> StructureResult
analyzeStructureJaccardGini = analyzeStructureJaccardGiniWith defaultThresholdConfig

analyzeStructureJaccardGiniWith
  :: ThresholdConfig
  -> SectionNode (Maybe ([SentenceLF], Int))
  -> StructureResult
analyzeStructureJaccardGiniWith tc = analyzeStructureWith tc AlgoJaccardGini

analyzeStructureJSD
  :: SectionNode (Maybe ([SentenceLF], Int))
  -> StructureResult
analyzeStructureJSD = analyzeStructureJSDWith defaultThresholdConfig

analyzeStructureJSDWith
  :: ThresholdConfig
  -> SectionNode (Maybe ([SentenceLF], Int))
  -> StructureResult
analyzeStructureJSDWith tc = analyzeStructureWith tc AlgoSortalJSD

analyzeStructureWith
  :: ThresholdConfig
  -> StructureAlgo
  -> SectionNode (Maybe ([SentenceLF], Int))
  -> StructureResult
analyzeStructureWith thresh algo root =
  let globalTopics = extractGlobalTopics root
      (diags, giniVals, entVals, pairs) = walkNode globalTopics root
      rolesList = collectRoles root
      coproductPairs = [ pm | pm <- pairs, isEvaluatedRelation (spmRelation pm) ]
  in StructureResult
       { srDiagnostics = diags
       , srStats = StructureStats
           { ssNumSections          = length rolesList
           , ssGlobalTopics         = Set.toList globalTopics
           , ssSectionRoles         = rolesList
           , ssMaxGiniImbalance     = maximum (0.0 : giniVals)
           , ssMinNormalizedEntropy = minimum (1.0 : entVals)
           , ssMaxJaccardOverlap    = maximum (0.0 : map spmJaccard coproductPairs)
           , ssMinSiblingJSD        = minimum (1.0 : map spmJSD coproductPairs)
           , ssPairMetrics          = pairs
           }
       }
  where
    collectRoles node =
      [ (snTitle node, snRole node) | snLevel node > 0 ]
      <> concatMap collectRoles (snChildren node)

    walkNode
      :: Set Text
      -> SectionNode (Maybe ([SentenceLF], Int))
      -> ([Diagnostic], [Double], [Double], [SiblingPairMetric])
    walkNode gTopics node =
      let dilutionDiag = checkDilution thresh node
          (sibDiags, gList, hList, pairList) =
            checkSiblingPartition thresh gTopics algo (snChildren node)
          childRes = map (walkNode gTopics) (snChildren node)
      in ( dilutionDiag <> sibDiags <> concat [d | (d, _, _, _) <- childRes]
         , gList <> concat [g | (_, g, _, _) <- childRes]
         , hList <> concat [h | (_, _, h, _) <- childRes]
         , pairList <> concat [p | (_, _, _, p) <- childRes]
         )

isEvaluatedRelation :: SiblingRelation -> Bool
isEvaluatedRelation = \case
  RelCoproductPeers      -> True
  RelSameLifecycleRedund -> True
  _                      -> False

-- | Determine the algebraic relation between two sibling sections under RST /
-- Swalesian genre rules.
classifySiblingRelation :: SectionRole -> SectionRole -> SiblingRelation
classifySiblingRelation r1 r2 = case (r1, r2) of
  (RoleParatext, _) -> RelHeterogeneousMoves
  (_, RoleParatext) -> RelHeterogeneousMoves
  (RoleCatalog, _)  -> RelHeterogeneousMoves
  (_, RoleCatalog)  -> RelHeterogeneousMoves
  (RoleDocRoot, _)  -> RelHeterogeneousMoves
  (_, RoleDocRoot)  -> RelHeterogeneousMoves
  (RolePlatformFiber p1, RolePlatformFiber p2)
    | p1 /= p2      -> RelDistinctPlatform
    | otherwise     -> RelCoproductPeers
  (RolePlatformFiber _, RoleLifecycle _) -> RelDistinctLifecycle
  (RoleLifecycle _, RolePlatformFiber _) -> RelDistinctLifecycle
  (RoleLifecycle s1, RoleLifecycle s2)
    | s1 /= s2      -> RelDistinctLifecycle
    | otherwise     -> RelSameLifecycleRedund
  (RoleConceptual, RoleConceptual) -> RelCoproductPeers
  _ -> RelHeterogeneousMoves

checkDilution :: ThresholdConfig -> SectionNode (Maybe ([SentenceLF], Int)) -> [Diagnostic]
checkDilution ThresholdConfig {..} node
  | snRole node `elem` [RoleParatext, RoleCatalog, RoleDocRoot] = []
  | otherwise =
      case snPayload node of
        Just (sents, tokCount)
          | tokCount >= tcDilutionMinTokens ->
              let groundedProps = sum (map countGroundedAssertions sents)
                  ratio = fromIntegral groundedProps / fromIntegral (max 1 tokCount) :: Double
              in if groundedProps == 0 || ratio < tcDilutionMinRatio
                   then
                     [ Diagnostic
                         { diagCode = E503_PropositionalDilution
                         , diagSeverity = SevWarning
                         , diagSpan = snTitleSpan node
                         , diagHeadline =
                             "Low propositional density in section \"" <> snTitle node
                             <> "\" (" <> T.pack (show groundedProps) <> " grounded assertions across "
                             <> T.pack (show tokCount) <> " tokens)"
                         , diagExplanation =
                             "Gricean Quantity check (T-GriceQuantity) measures grounded neo-Davidsonian "
                             <> "eventualities per surface token; ratio " <> fmtDbl ratio
                             <> " falls below " <> fmtDbl tcDilutionMinRatio <> "."
                         , diagAlgorithm = "Propositional-to-Token Density (T-GriceQuantity)"
                         , diagPatches = []
                         }
                     ]
                   else []
        _ -> []

checkSiblingPartition
  :: ThresholdConfig
  -> Set Text
  -> StructureAlgo
  -> [SectionNode (Maybe ([SentenceLF], Int))]
  -> ([Diagnostic], [Double], [Double], [SiblingPairMetric])
checkSiblingPartition ThresholdConfig {..} gTopics algo siblings =
  let realSibs = [ s | s <- siblings, snLevel s > 0 ]
      -- Propositional balance (E502) ONLY applies across homogeneous RoleConceptual peers
      -- (never penalizing a 1-line `License` or a 50-item `Plugins` catalog!)
      conceptualSibs = [ s | s <- realSibs, snRole s == RoleConceptual ]
      propCounts     = map subtreePropositions conceptualSibs
      gini           = giniCoefficient (map fromIntegral propCounts)
      normH          = normalizedShannonEntropy (map fromIntegral propCounts)

      pairs =
        [ (s1, s2, computePairMetric gTopics s1 s2)
        | (idx, s1) <- zip [0 :: Int ..] realSibs
        , s2 <- drop (idx + 1) realSibs
        , subtreePropositions s1 >= 1 && subtreePropositions s2 >= 1
        ]

      overlapDiags =
        [ mkOverlapDiag algo s1 s2 pm
        | (s1, s2, pm) <- pairs
        , shouldFireOverlap algo pm
        ]

      imbalanceDiags =
        if length conceptualSibs >= 2 && sum propCounts >= 6
          then case algo of
                 AlgoJaccardGini | gini >= tcGiniImbalance ->
                   [ mkImbalanceDiag algo conceptualSibs propCounts gini normH ]
                 AlgoSortalJSD | normH <= tcShannonImbalance ->
                   [ mkImbalanceDiag algo conceptualSibs propCounts gini normH ]
                 _ -> []
          else []
  in ( overlapDiags <> imbalanceDiags
     , [gini | length conceptualSibs >= 2]
     , [normH | length conceptualSibs >= 2]
     , [pm | (_, _, pm) <- pairs]
     )
  where
    shouldFireOverlap :: StructureAlgo -> SiblingPairMetric -> Bool
    shouldFireOverlap a SiblingPairMetric {..} =
      case spmRelation of
        RelHeterogeneousMoves -> False
        -- Distinct lifecycle phases (e.g. CLI vs Update vs Uninstall) or distinct
        -- platform fibers (CLI vs Desktop) only fail if they duplicate high-overlap
        -- predicate-theme claims (>= 0.55 Jaccard with >= 3 shared tuples)!
        RelDistinctLifecycle  -> spmSharedCount >= 3 && spmJaccard >= 0.55
        RelDistinctPlatform   -> spmSharedCount >= 3 && spmJaccard >= 0.55
        -- Conceptual coproduct peers & duplicate lifecycle headings:
        RelCoproductPeers     -> checkPeerThreshold a spmSharedCount spmJaccard spmSimpson spmJSD
        RelSameLifecycleRedund-> checkPeerThreshold a spmSharedCount spmJaccard spmSimpson spmJSD

    checkPeerThreshold :: StructureAlgo -> Int -> Double -> Double -> Double -> Bool
    checkPeerThreshold AlgoJaccardGini shared jacc simpson _jsd =
      (shared >= 2 && jacc >= tcJaccardOverlap) || (shared >= 4 && simpson >= 0.70)
    checkPeerThreshold AlgoSortalJSD shared _jacc simpson jsd =
      (shared >= 2 && jsd <= tcJsdOverlap) || (shared >= 4 && simpson >= 0.70 && jsd <= tcJsdOverlap + 0.10)

subtreePropositions :: SectionNode (Maybe ([SentenceLF], Int)) -> Int
subtreePropositions node =
  let own = case snPayload node of
        Just (sents, _) -> sum (map countGroundedAssertions sents)
        Nothing         -> 0
  in own + sum (map subtreePropositions (snChildren node))

subtreeSentences :: SectionNode (Maybe ([SentenceLF], Int)) -> [SentenceLF]
subtreeSentences node =
  let own = maybe [] fst (snPayload node)
  in own <> concatMap subtreeSentences (snChildren node)

countGroundedAssertions :: SentenceLF -> Int
countGroundedAssertions sLF =
  length
    [ c
    | c <- sentenceClauses sLF
    , case clfInfo c of
        InfoGenericFault _ -> False
        _                  -> True
    ]

computePairMetric
  :: Set Text
  -> SectionNode (Maybe ([SentenceLF], Int))
  -> SectionNode (Maybe ([SentenceLF], Int))
  -> SiblingPairMetric
computePairMetric gTopics s1 s2 =
  let rel    = classifySiblingRelation (snRole s1) (snRole s2)
      sents1 = subtreeSentences s1
      sents2 = subtreeSentences s2
      feats1 = extractDomainFeatures gTopics sents1
      feats2 = extractDomainFeatures gTopics sents2
      sharedSet = Set.intersection feats1 feats2
      inter  = Set.size sharedSet
      uni    = Set.size (Set.union feats1 feats2)
      minSz  = min (Set.size feats1) (Set.size feats2)
      jacc   = if uni == 0 then 0.0 else fromIntegral inter / fromIntegral uni
      simp   = if minSz == 0 then 0.0 else fromIntegral inter / fromIntegral minSz
      dist1  = extractLexicalizedDist gTopics sents1
      dist2  = extractLexicalizedDist gTopics sents2
      jsd    = jensenShannonDivergence dist1 dist2
  in SiblingPairMetric
       { spmLeftTitle    = snTitle s1
       , spmRightTitle   = snTitle s2
       , spmRelation     = rel
       , spmSharedCount  = inter
       , spmSharedSample = take 4 (Set.toList sharedSet)
       , spmJaccard      = jacc
       , spmSimpson      = simp
       , spmJSD          = jsd
       }

-- | Extract non-global neo-Davidsonian predicate-argument & domain referent features,
-- projecting out globally bound H1 topic identifiers (T_{global}), discourse
-- participants, and unparsed fallback markers.
extractDomainFeatures :: Set Text -> [SentenceLF] -> Set Text
extractDomainFeatures gTopics sents =
  Set.fromList $ concat
    [ [ "pred:" <> p
      | let p = T.toCaseFold (clfPredLemma c)
      , p `notElem` ["fragment", "be", "do", "have", "use", "run", "see"]
      ]
      <> [ "ref:" <> rawName
         | e <- clauseEntities c
         , Just rawName <- [nonGlobalEntityName gTopics e]
         ]
      <> [ "claim:" <> T.toCaseFold (clfPredLemma c) <> "(" <> thName <> ")"
         | clfPredLemma c /= "fragment"
         , Just th <- [clfTheme c]
         , Just thName <- [nonGlobalEntityName gTopics th]
         ]
    | s <- sents
    , c <- sentenceClauses s
    ]

-- | Degeneracy-free categorical distribution over non-global domain referents
-- and synthetic eventuality predicates (excluding coarse OntoSort tags and
-- fallback "fragment" markers that previously compressed JSD!).
extractLexicalizedDist :: Set Text -> [SentenceLF] -> Map Text Double
extractLexicalizedDist gTopics sents =
  let keys = concat
        [ [ "pred:" <> p
          | let p = T.toCaseFold (clfPredLemma c)
          , p `notElem` ["fragment", "be", "do", "have"]
          ]
          <> [ "ref:" <> rawName
             | e <- clauseEntities c
             , Just rawName <- [nonGlobalEntityName gTopics e]
             ]
        | s <- sents
        , c <- sentenceClauses s
        ]
  in foldr (\k -> Map.insertWith (+) k 1.0) Map.empty keys

nonGlobalEntityName :: Set Text -> EntityRef -> Maybe Text
nonGlobalEntityName gTopics ent =
  case entStatus ent of
    Deictic _ -> Nothing
    _ ->
      let fullKey = entityCanonicalKey ent
          short   = T.toCaseFold $ snd (T.breakOnEnd ":" fullKey)
          name    = if T.null short then T.toCaseFold (entHeadLemma ent) else short
      in if T.length name < 2 || Set.member name gTopics || name `elem` ["caller", "author", "there"]
           then Nothing
           else Just name

-- | Symmetric Jensen-Shannon Divergence JSD(P || Q) in bits \in [0, 1] with
-- vocabulary-adaptive Jeffreys-scaled smoothing \alpha = min(0.01, 0.25 / |V|^2)
-- so large sibling vocabularies never shrink disjoint short sections toward 0!
jensenShannonDivergence :: Map Text Double -> Map Text Double -> Double
jensenShannonDivergence m1 m2
  | Map.null m1 || Map.null m2 = 1.0
  | otherwise =
      let vocab = Set.toList $ Set.union (Map.keysSet m1) (Map.keysSet m2)
          vSize = fromIntegral (max 1 (length vocab))
          alpha = min 0.01 (0.25 / (vSize * vSize))
          tot1  = sum (Map.elems m1) + alpha * vSize
          tot2  = sum (Map.elems m2) + alpha * vSize
          p k   = (Map.findWithDefault 0.0 k m1 + alpha) / tot1
          q k   = (Map.findWithDefault 0.0 k m2 + alpha) / tot2
          kl f g = sum
            [ let fk = f k
                  gk = g k
              in if fk <= 0 then 0 else fk * logBase 2 (fk / gk)
            | k <- vocab
            ]
          mid k = 0.5 * (p k + q k)
      in min 1.0 $ max 0.0 $ 0.5 * kl p mid + 0.5 * kl q mid

giniCoefficient :: [Double] -> Double
giniCoefficient xs
  | length xs < 2 = 0.0
  | total <= 0    = 0.0
  | otherwise =
      let sorted = sort xs
          n      = fromIntegral (length sorted)
          weightedSum = sum [ (2.0 * i - n - 1.0) * x | (i, x) <- zip [1.0 ..] sorted ]
      in max 0.0 (weightedSum / (n * total))
  where
    total = sum xs

normalizedShannonEntropy :: [Double] -> Double
normalizedShannonEntropy xs
  | k < 2      = 1.0
  | total <= 0 = 0.0
  | otherwise =
      let probs = [ (x + 0.1) / (total + 0.1 * fromIntegral k) | x <- xs ]
          h     = negate $ sum [ p * logBase 2 p | p <- probs, p > 0 ]
      in min 1.0 (h / logBase 2 (fromIntegral k))
  where
    k     = length xs
    total = sum xs

mkOverlapDiag
  :: StructureAlgo
  -> SectionNode a
  -> SectionNode a
  -> SiblingPairMetric
  -> Diagnostic
mkOverlapDiag algo _s1 s2 SiblingPairMetric {..} =
  let sharedDesc =
        if null spmSharedSample
          then ""
          else " Shared features: [" <> T.intercalate ", " spmSharedSample <> "]."
      (algoName, detail) = case algo of
        AlgoJaccardGini ->
          ( "Genre-Typed Neo-Davidsonian Jaccard/Simpson (T-DisjointSum)"
          , "Eventuality Jaccard = " <> fmtDbl spmJaccard
            <> ", Simpson containment = " <> fmtDbl spmSimpson
            <> " (JSD = " <> fmtDbl spmJSD <> " bits)." <> sharedDesc
          )
        AlgoSortalJSD ->
          ( "Genre-Typed Lexicalized JSD/Subsumption (T-DisjointSum)"
          , "Lexicalized JSD(P_1 || P_2) = " <> fmtDbl spmJSD
            <> " bits, Simpson containment = " <> fmtDbl spmSimpson
            <> " (Jaccard = " <> fmtDbl spmJaccard <> ")." <> sharedDesc
          )
  in Diagnostic
       { diagCode = E501_SiblingOverlap
       , diagSeverity = SevWarning
       , diagSpan = snTitleSpan s2
       , diagHeadline =
           "Overlapping conceptual co-peer sections: \"" <> spmLeftTitle
           <> "\" and \"" <> spmRightTitle <> "\""
       , diagExplanation =
           "Conceptual co-peer sections (" <> T.pack (show spmRelation)
           <> ", after projecting out global H1 topic) restate overlapping domain "
           <> "predications. " <> detail
       , diagAlgorithm = algoName
       , diagPatches =
           [ EditPatch
               { patchSummary =
                   "Merge overlapping claims from \"" <> spmRightTitle
                   <> "\" into \"" <> spmLeftTitle <> "\" or specialize headings by lifecycle/target"
               , patchTargetSpan = snTitleSpan s2
               , patchReplacement = ""
               , patchApplicability = PatchPlaceholder
               }
           ]
       }

mkImbalanceDiag
  :: StructureAlgo
  -> [SectionNode a]
  -> [Int]
  -> Double
  -> Double
  -> Diagnostic
mkImbalanceDiag algo sibs counts gini normH =
  let summaryPairs = T.intercalate ", "
        [ "\"" <> snTitle s <> "\": " <> T.pack (show c) <> " props"
        | (s, c) <- zip sibs counts
        ]
      algoName = case algo of
        AlgoJaccardGini -> "Conceptual-Peer Gini Skew (T-BalancedSum)"
        AlgoSortalJSD   -> "Conceptual-Peer Shannon Evenness (T-BalancedSum)"
  in Diagnostic
       { diagCode = E502_SiblingImbalance
       , diagSeverity = SevWarning
       , diagSpan = case sibs of (s : _) -> snTitleSpan s; [] -> dummySpan "<doc>"
       , diagHeadline =
           "Propositional imbalance across conceptual sibling sections (Gini = "
           <> fmtDbl gini <> ", H_norm = " <> fmtDbl normH <> ")"
       , diagExplanation =
           "Grounded assertion counts across conceptual co-peer branches skew sharply ("
           <> summaryPairs <> "), excluding paratext and reference catalogs."
       , diagAlgorithm = algoName
       , diagPatches = []
       }

fmtDbl :: Double -> Text
fmtDbl x =
  let n = round (x * 100) :: Int
  in T.pack (show (n `div` 100)) <> "."
     <> T.justifyRight 2 '0' (T.pack (show (abs n `mod` 100)))
