-- | Unified allowlist/denylist configuration, section-aware TOML manifest
-- parser (`strict.toml`), rule-policy resolution, glob matching, and
-- starter configuration scaffolding.
module Strict.Config
  ( LintLevel (..)
  , renderLintLevel
  , parseLintLevel
  , RuleProfile (..)
  , renderRuleProfile
  , parseRuleProfile
  , LintLevelOverride (..)
  , RulePolicy (..)
  , defaultRulePolicy
  , effectiveLintLevel
  , isRuleForbidden
  , applyRulePolicy
  , mergeRuleCLI
  , setRuleLevel
  , LexiconPolicy (..)
  , emptyLexiconPolicy
  , FilePolicy (..)
  , defaultFilePolicy
  , HarvestPolicy (..)
  , defaultHarvestPolicy
  , SectionPolicy (..)
  , emptySectionPolicy
  , ThresholdConfig (..)
  , defaultThresholdConfig
  , StrictConfig (..)
  , defaultStrictConfig
  , parseStrictConfig
  , matchGlob
  , discoverTargetFiles
  , scaffoldStrictToml
  ) where

import Control.Monad (forM)
import Data.Char (isAlphaNum, isSpace)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath (makeRelative, takeFileName, (</>))
import Text.Read (readMaybe)

-- | Enforcement level for a lint rule.
data LintLevel
  = LevelAllow  -- ^ Suppress rule unless overridden by a higher-precedence policy
  | LevelWarn   -- ^ Report as warning (exit 0 unless --deny-warnings)
  | LevelDeny   -- ^ Report as error (exit 1)
  | LevelForbid -- ^ Report as error and CANNOT be suppressed inline or weakened
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderLintLevel :: LintLevel -> Text
renderLintLevel = \case
  LevelAllow  -> "allow"
  LevelWarn   -> "warn"
  LevelDeny   -> "deny"
  LevelForbid -> "forbid"

parseLintLevel :: Text -> Either Text LintLevel
parseLintLevel raw = case T.toCaseFold (T.strip raw) of
  "allow"  -> Right LevelAllow
  "off"    -> Right LevelAllow
  "warn"   -> Right LevelWarn
  "deny"   -> Right LevelDeny
  "error"  -> Right LevelDeny
  "forbid" -> Right LevelForbid
  other    -> Left ("Unknown lint level: \"" <> other <> "\" (expected allow|warn|deny|forbid)")

-- | Baseline rule profile determining default enforcement across stability tiers.
data RuleProfile
  = ProfileStrict
  | ProfileStandard
  | ProfileRelaxed
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderRuleProfile :: RuleProfile -> Text
renderRuleProfile = \case
  ProfileStrict   -> "strict"
  ProfileStandard -> "standard"
  ProfileRelaxed  -> "relaxed"

parseRuleProfile :: Text -> Either Text RuleProfile
parseRuleProfile raw = case T.toCaseFold (T.strip raw) of
  "strict"   -> Right ProfileStrict
  "standard" -> Right ProfileStandard
  "relaxed"  -> Right ProfileRelaxed
  other      -> Left ("Unknown rule profile: \"" <> other <> "\" (expected strict|standard|relaxed)")

data LintLevelOverride = LintLevelOverride
  { lloSelector :: !Text
  , lloLevel    :: !LintLevel
  }
  deriving stock (Eq, Show)

-- | Rule-level allowlist/denylist policy.
data RulePolicy = RulePolicy
  { rpProfile      :: !RuleProfile
  , rpSelect       :: !(Maybe (Set LintCode))
    -- ^ Allowlist-only mode: if Just s, rules not in s become LevelAllow unless forbidden
  , rpLevels       :: !(Map LintCode LintLevel)
  , rpDenyWarnings :: !Bool
  }
  deriving stock (Eq, Show)

defaultRulePolicy :: RulePolicy
defaultRulePolicy = RulePolicy
  { rpProfile      = ProfileStandard
  , rpSelect       = Nothing
  , rpLevels       = Map.empty
  , rpDenyWarnings = False
  }

-- | Set a rule level while preserving 'LevelForbid' monotonicity (a forbidden
-- rule cannot be downgraded by a weaker subsequent level).
setRuleLevel :: LintCode -> LintLevel -> Map LintCode LintLevel -> Map LintCode LintLevel
setRuleLevel =
  Map.insertWith (\new old -> if old == LevelForbid then LevelForbid else new)

-- | Compute effective enforcement level for a rule under 'RulePolicy'.
effectiveLintLevel :: RulePolicy -> LintCode -> LintLevel
effectiveLintLevel RulePolicy {..} code
  | Map.lookup code rpLevels == Just LevelForbid = LevelForbid
  | Just sel <- rpSelect, code `Set.notMember` sel = LevelAllow
  | Just lvl <- Map.lookup code rpLevels =
      if rpDenyWarnings && lvl == LevelWarn then LevelDeny else lvl
  | otherwise =
      let base = case (rpProfile, lintStability code, lintDefaultSeverity code) of
            (ProfileRelaxed, StabilityHeuristic, _) -> LevelAllow
            (ProfileStrict,  StabilityStandard,  _) -> LevelDeny
            (_, _, SevError)                        -> LevelDeny
            (_, _, SevWarning)                      -> LevelWarn
            (_, _, SevInfo)                         -> LevelWarn
      in if rpDenyWarnings && base == LevelWarn then LevelDeny else base

isRuleForbidden :: RulePolicy -> LintCode -> Bool
isRuleForbidden rp code = effectiveLintLevel rp code == LevelForbid

-- | Apply rule severity filtering and promotion/demotion to diagnostics.
applyRulePolicy :: RulePolicy -> [Diagnostic] -> [Diagnostic]
applyRulePolicy rp diags =
  [ case effectiveLintLevel rp (diagCode d) of
      LevelWarn   -> d { diagSeverity = SevWarning }
      LevelDeny   -> d { diagSeverity = SevError }
      LevelForbid -> d { diagSeverity = SevError }
      LevelAllow  -> d
  | d <- diags
  , effectiveLintLevel rp (diagCode d) /= LevelAllow
  ]

-- | Merge ordered CLI rule overrides onto an existing 'RulePolicy'.
mergeRuleCLI :: [LintLevelOverride] -> RulePolicy -> Either Text RulePolicy
mergeRuleCLI [] rp = Right rp
mergeRuleCLI (LintLevelOverride sel lvl : rest) rp = do
  codes <- parseLintSelector sel
  let levels' = foldr (`setRuleLevel` lvl) (rpLevels rp) codes
  mergeRuleCLI rest (rp { rpLevels = levels' })

-- | Lexical allowlists and denylists customizing metaphors, modifiers, idioms,
-- object-language atoms, and anthropomorphic verbs.
data LexiconPolicy = LexiconPolicy
  { lpAllowMetaphors           :: !(Set Text)
  , lpDenyTerms                :: !(Set Text)
  , lpAllowModifiers           :: !(Set Text)
  , lpDenyEvaluatives          :: !(Set Text)
  , lpAllowIdioms              :: !(Set (Text, Text))
  , lpAllowCodeAtoms           :: !(Set Text)
  , lpDenyAnthropomorphicVerbs :: !(Set Text)
  }
  deriving stock (Eq, Show)

emptyLexiconPolicy :: LexiconPolicy
emptyLexiconPolicy = LexiconPolicy
  { lpAllowMetaphors           = Set.empty
  , lpDenyTerms                = Set.empty
  , lpAllowModifiers           = Set.empty
  , lpDenyEvaluatives          = Set.empty
  , lpAllowIdioms              = Set.empty
  , lpAllowCodeAtoms           = Set.empty
  , lpDenyAnthropomorphicVerbs = Set.empty
  }

-- | Path glob allowlist and denylist for Markdown discovery.
-- Denylist ('fpExclude') always takes precedence over allowlist ('fpInclude').
data FilePolicy = FilePolicy
  { fpInclude :: ![Text]
  , fpExclude :: ![Text]
  }
  deriving stock (Eq, Show)

defaultFilePolicy :: FilePolicy
defaultFilePolicy = FilePolicy
  { fpInclude = ["**/*.md", "**/*.markdown"]
  , fpExclude =
      [ ".git/**"
      , "node_modules/**"
      , "dist-newstyle/**"
      , "target/**"
      , ".stack-work/**"
      , "vendor/**"
      , "CHANGELOG.md"
      ]
  }

-- | Path filtering for the repository symbol harvester.
data HarvestPolicy = HarvestPolicy
  { hpIncludeDirs :: ![FilePath]
  , hpExcludeDirs :: ![FilePath]
  }
  deriving stock (Eq, Show)

defaultHarvestPolicy :: HarvestPolicy
defaultHarvestPolicy = HarvestPolicy
  { hpIncludeDirs = []
  , hpExcludeDirs = []
  }

-- | Section-level heading allowlist/denylist overrides.
data SectionPolicy = SectionPolicy
  { spIgnoreHeadings      :: !(Set Text)
  , spNegativeQudHeadings :: !(Set Text)
  }
  deriving stock (Eq, Show)

emptySectionPolicy :: SectionPolicy
emptySectionPolicy = SectionPolicy
  { spIgnoreHeadings      = Set.empty
  , spNegativeQudHeadings = Set.empty
  }

-- | Tunable numeric thresholds for heuristic structural and MLF checks.
data ThresholdConfig = ThresholdConfig
  { tcMlfMaxIslands      :: !Int
  , tcMlfMinCodePct      :: !Int
  , tcJaccardOverlap     :: !Double
  , tcJsdOverlap         :: !Double
  , tcGiniImbalance      :: !Double
  , tcShannonImbalance   :: !Double
  , tcDilutionMinTokens  :: !Int
  , tcDilutionMinRatio   :: !Double
  }
  deriving stock (Eq, Show)

defaultThresholdConfig :: ThresholdConfig
defaultThresholdConfig = ThresholdConfig
  { tcMlfMaxIslands     = 5
  , tcMlfMinCodePct     = 35
  , tcJaccardOverlap    = 0.42
  , tcJsdOverlap        = 0.25
  , tcGiniImbalance     = 0.50
  , tcShannonImbalance  = 0.58
  , tcDilutionMinTokens = 40
  , tcDilutionMinRatio  = 0.025
  }

-- | Complete project configuration parsed from `strict.toml` and overlaid by CLI flags.
data StrictConfig = StrictConfig
  { scTerms      :: ![(Text, Text)]
  , scRules      :: !RulePolicy
  , scLexicon    :: !LexiconPolicy
  , scFiles      :: !FilePolicy
  , scHarvest    :: !HarvestPolicy
  , scSections   :: !SectionPolicy
  , scThresholds :: !ThresholdConfig
  , scSourcePath :: !(Maybe FilePath)
  }
  deriving stock (Eq, Show)

defaultStrictConfig :: StrictConfig
defaultStrictConfig = StrictConfig
  { scTerms      = []
  , scRules      = defaultRulePolicy
  , scLexicon    = emptyLexiconPolicy
  , scFiles      = defaultFilePolicy
  , scHarvest    = defaultHarvestPolicy
  , scSections   = emptySectionPolicy
  , scThresholds = defaultThresholdConfig
  , scSourcePath = Nothing
  }

-- | Section-aware TOML parser supporting `[terms]`, `[rules]`, `[lexicon]`,
-- `[files]`, `[harvest]`, `[sections]`, and `[thresholds]`, quoted `#`, and
-- multi-line string arrays. Fails loudly on schema/type/selector typos.
parseStrictConfig :: FilePath -> Text -> Either Text StrictConfig
parseStrictConfig fp content = do
  let numbered = zip [1 :: Int ..] (T.lines content)
  stmts <- collectStatements numbered
  foldMStatements (defaultStrictConfig { scSourcePath = Just fp }) "terms" stmts
  where
    foldMStatements :: StrictConfig -> Text -> [(Int, Text)] -> Either Text StrictConfig
    foldMStatements cfg _ [] = Right cfg
    foldMStatements cfg curSec ((ln, stmt) : rest)
      | "[" `T.isPrefixOf` stmt =
          if "]" `T.isSuffixOf` stmt
            then
              let sec = T.toCaseFold (T.strip (T.drop 1 (T.dropEnd 1 stmt)))
              in if sec `elem` ["terms", "rules", "lexicon", "files", "harvest", "sections", "thresholds"]
                   then foldMStatements cfg sec rest
                   else Left (errAt ln ("Unknown [section] \"" <> sec <> "\""))
            else Left (errAt ln "Malformed section header (missing closing ']')")
      | otherwise = do
          (rawKey, rawVal) <- splitKeyVal ln stmt
          cfg' <- applyKeyVal ln curSec rawKey rawVal cfg
          foldMStatements cfg' curSec rest

    errAt :: Int -> Text -> Text
    errAt ln msg = T.pack fp <> ":" <> T.pack (show ln) <> ": " <> msg

    collectStatements :: [(Int, Text)] -> Either Text [(Int, Text)]
    collectStatements [] = Right []
    collectStatements ((ln, rawLine) : rest) =
      let line = T.strip (stripCommentOutsideQuotes rawLine)
      in if T.null line
           then collectStatements rest
           else if needsArrayContinuation line
             then gatherArray ln [line] rest
             else ((ln, line) :) <$> collectStatements rest

    gatherArray :: Int -> [Text] -> [(Int, Text)] -> Either Text [(Int, Text)]
    gatherArray startLn acc [] =
      Left (errAt startLn ("Unterminated array starting on line " <> T.pack (show startLn) <> ": " <> T.unwords (reverse acc)))
    gatherArray startLn acc ((_, rawLine) : rest) =
      let line  = T.strip (stripCommentOutsideQuotes rawLine)
          acc'  = if T.null line then acc else line : acc
          joined = T.unwords (reverse acc')
      in if arrayBalanced joined
           then ((startLn, joined) :) <$> collectStatements rest
           else gatherArray startLn acc' rest

    needsArrayContinuation :: Text -> Bool
    needsArrayContinuation s =
      case T.breakOn "=" s of
        (_, eqRest) | not (T.null eqRest) ->
          let rhs = T.strip (T.drop 1 eqRest)
          in "[" `T.isPrefixOf` rhs && not (arrayBalanced rhs)
        _ -> False

    arrayBalanced :: Text -> Bool
    arrayBalanced t = countBrackets False Nothing 0 (T.unpack t) == 0

    countBrackets :: Bool -> Maybe Char -> Int -> String -> Int
    countBrackets _ _ depth [] = depth
    countBrackets esc (Just q) depth (c : cs)
      | esc       = countBrackets False (Just q) depth cs
      | c == '\\' && q == '"' = countBrackets True (Just q) depth cs
      | c == q    = countBrackets False Nothing depth cs
      | otherwise = countBrackets False (Just q) depth cs
    countBrackets _ Nothing depth (c : cs)
      | c == '"' || c == '\'' = countBrackets False (Just c) depth cs
      | c == '['  = countBrackets False Nothing (depth + 1) cs
      | c == ']'  = countBrackets False Nothing (depth - 1) cs
      | otherwise = countBrackets False Nothing depth cs

    splitKeyVal :: Int -> Text -> Either Text (Text, Text)
    splitKeyVal ln stmt =
      case breakEqOutsideQuotes (T.unpack stmt) of
        Nothing -> Left (errAt ln ("Expected `key = value`, got: " <> stmt))
        Just (kRaw, vRaw) -> do
          k <- parseTomlKey ln (T.pack kRaw)
          let v = T.strip (T.pack vRaw)
          if T.null v
            then Left (errAt ln ("Empty value for key \"" <> k <> "\""))
            else Right (k, v)

    parseTomlKey :: Int -> Text -> Either Text Text
    parseTomlKey ln rawK =
      let k = T.strip rawK
      in if ("\"" `T.isPrefixOf` k && "\"" `T.isSuffixOf` k) || ("'" `T.isPrefixOf` k && "'" `T.isSuffixOf` k)
           then parseScalarString ln k
           else if T.null k
             then Left (errAt ln "Empty TOML key")
             else Right k

    applyKeyVal :: Int -> Text -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyKeyVal ln sec key val cfg = case sec of
      "terms" -> do
        sortVal <- parseScalarString ln val
        Right $ cfg { scTerms = scTerms cfg <> [(key, sortVal)] }

      "rules" -> applyRuleKV ln key val cfg
      "lexicon" -> applyLexiconKV ln key val cfg
      "files" -> applyFilesKV ln key val cfg
      "harvest" -> applyHarvestKV ln key val cfg
      "sections" -> applySectionsKV ln key val cfg
      "thresholds" -> applyThresholdsKV ln key val cfg
      other -> Left (errAt ln ("Unsupported section: " <> other))

    applyRuleKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyRuleKV ln key val cfg =
      let rp = scRules cfg
          kLow = T.toCaseFold key
          applyGroupLevel lvl = do
            xs <- parseStringArray ln val
            codes <- concat <$> mapM (prefixErr ln . parseLintSelector) xs
            let levels' = foldr (`setRuleLevel` lvl) (rpLevels rp) codes
            Right $ cfg { scRules = rp { rpLevels = levels' } }
      in case kLow of
           "profile" -> do
             s <- parseScalarString ln val
             p <- prefixErr ln (parseRuleProfile s)
             Right $ cfg { scRules = rp { rpProfile = p } }
           "deny_warnings" -> do
             b <- parseTomlBool ln val
             Right $ cfg { scRules = rp { rpDenyWarnings = b } }
           "select" -> do
             xs <- parseStringArray ln val
             codes <- concat <$> mapM (prefixErr ln . parseLintSelector) xs
             Right $ cfg { scRules = rp { rpSelect = Just (Set.fromList codes) } }
           "allow" -> applyGroupLevel LevelAllow
           "warn" -> applyGroupLevel LevelWarn
           "deny" -> applyGroupLevel LevelDeny
           "forbid" -> applyGroupLevel LevelForbid
           _ -> do
             lvlRaw <- parseScalarString ln val
             lvl    <- prefixErr ln (parseLintLevel lvlRaw)
             codes  <- prefixErr ln (parseLintSelector key)
             let levels' = foldr (`setRuleLevel` lvl) (rpLevels rp) codes
             Right $ cfg { scRules = rp { rpLevels = levels' } }

    applyLexiconKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyLexiconKV ln key val cfg =
      let lp = scLexicon cfg
          normSet = Set.fromList . map (T.toCaseFold . T.strip)
      in case T.toCaseFold key of
           "allow_metaphors" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpAllowMetaphors = lpAllowMetaphors lp <> normSet xs } }
           "deny_terms" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpDenyTerms = lpDenyTerms lp <> normSet xs } }
           "allow_modifiers" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpAllowModifiers = lpAllowModifiers lp <> normSet xs } }
           "deny_evaluatives" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpDenyEvaluatives = lpDenyEvaluatives lp <> normSet xs } }
           "allow_idioms" -> do
             xs <- parseStringArray ln val
             pairs <- mapM parseIdiomPair xs
             Right $ cfg { scLexicon = lp { lpAllowIdioms = lpAllowIdioms lp <> Set.fromList pairs } }
           "allow_code_atoms" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpAllowCodeAtoms = lpAllowCodeAtoms lp <> normSet xs } }
           "deny_anthropomorphic_verbs" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scLexicon = lp { lpDenyAnthropomorphicVerbs = lpDenyAnthropomorphicVerbs lp <> normSet xs } }
           other -> Left (errAt ln ("Unknown key in [lexicon]: \"" <> other <> "\""))
      where
        parseIdiomPair txt = case T.words (T.toCaseFold txt) of
          [m, h] -> Right (m, h)
          _ -> Left (errAt ln ("allow_idioms entries must be \"<modifier> <head>\", got: \"" <> txt <> "\""))

    applyFilesKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyFilesKV ln key val cfg =
      let fpPol = scFiles cfg
      in case T.toCaseFold key of
           "include" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scFiles = fpPol { fpInclude = xs } }
           "exclude" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scFiles = fpPol { fpExclude = xs } }
           other -> Left (errAt ln ("Unknown key in [files]: \"" <> other <> "\""))

    applyHarvestKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyHarvestKV ln key val cfg =
      let hp = scHarvest cfg
      in case T.toCaseFold key of
           "include_dirs" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scHarvest = hp { hpIncludeDirs = map T.unpack xs } }
           "exclude_dirs" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scHarvest = hp { hpExcludeDirs = map T.unpack xs } }
           other -> Left (errAt ln ("Unknown key in [harvest]: \"" <> other <> "\""))

    applySectionsKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applySectionsKV ln key val cfg =
      let spPol = scSections cfg
          normSet = Set.fromList . map (T.toCaseFold . T.strip)
      in case T.toCaseFold key of
           "ignore_headings" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scSections = spPol { spIgnoreHeadings = spIgnoreHeadings spPol <> normSet xs } }
           "negative_qud_headings" -> do
             xs <- parseStringArray ln val
             Right $ cfg { scSections = spPol { spNegativeQudHeadings = spNegativeQudHeadings spPol <> normSet xs } }
           other -> Left (errAt ln ("Unknown key in [sections]: \"" <> other <> "\""))

    applyThresholdsKV :: Int -> Text -> Text -> StrictConfig -> Either Text StrictConfig
    applyThresholdsKV ln key val cfg =
      let tc = scThresholds cfg
      in case T.toCaseFold key of
           "mlf_max_islands" -> do
             n <- parseTomlInt ln val
             if n >= 1
               then Right $ cfg { scThresholds = tc { tcMlfMaxIslands = n } }
               else Left (errAt ln "mlf_max_islands must be >= 1")
           "mlf_min_code_pct" -> do
             n <- parseTomlInt ln val
             if n >= 0 && n <= 100
               then Right $ cfg { scThresholds = tc { tcMlfMinCodePct = n } }
               else Left (errAt ln "mlf_min_code_pct must be between 0 and 100")
           "jaccard_overlap" -> do
             d <- parseUnitDouble ln "jaccard_overlap" val
             Right $ cfg { scThresholds = tc { tcJaccardOverlap = d } }
           "jsd_overlap" -> do
             d <- parseUnitDouble ln "jsd_overlap" val
             Right $ cfg { scThresholds = tc { tcJsdOverlap = d } }
           "gini_imbalance" -> do
             d <- parseUnitDouble ln "gini_imbalance" val
             Right $ cfg { scThresholds = tc { tcGiniImbalance = d } }
           "shannon_imbalance" -> do
             d <- parseUnitDouble ln "shannon_imbalance" val
             Right $ cfg { scThresholds = tc { tcShannonImbalance = d } }
           "dilution_min_tokens" -> do
             n <- parseTomlInt ln val
             if n >= 1
               then Right $ cfg { scThresholds = tc { tcDilutionMinTokens = n } }
               else Left (errAt ln "dilution_min_tokens must be >= 1")
           "dilution_min_ratio" -> do
             d <- parseUnitDouble ln "dilution_min_ratio" val
             Right $ cfg { scThresholds = tc { tcDilutionMinRatio = d } }
           other -> Left (errAt ln ("Unknown key in [thresholds]: \"" <> other <> "\""))

    prefixErr :: Int -> Either Text a -> Either Text a
    prefixErr ln = either (Left . errAt ln) Right

    parseUnitDouble :: Int -> Text -> Text -> Either Text Double
    parseUnitDouble ln nm raw = do
      d <- parseTomlDouble ln raw
      if d >= 0.0 && d <= 1.0
        then Right d
        else Left (errAt ln (nm <> " must be in [0.0, 1.0]"))

    parseTomlBool :: Int -> Text -> Either Text Bool
    parseTomlBool ln raw = case T.toCaseFold (T.strip raw) of
      "true"  -> Right True
      "false" -> Right False
      other   -> Left (errAt ln ("Expected boolean true/false, got: " <> other))

    parseTomlInt :: Int -> Text -> Either Text Int
    parseTomlInt ln raw = case readMaybe (T.unpack (T.strip raw)) of
      Just n  -> Right n
      Nothing -> Left (errAt ln ("Expected integer, got: " <> raw))

    parseTomlDouble :: Int -> Text -> Either Text Double
    parseTomlDouble ln raw = case readMaybe (T.unpack (T.strip raw)) of
      Just d  -> Right d
      Nothing -> Left (errAt ln ("Expected number, got: " <> raw))

    parseScalarString :: Int -> Text -> Either Text Text
    parseScalarString ln raw =
      let s = T.strip raw
      in case T.uncons s of
           Just ('"', _) | T.length s >= 2 && "\"" `T.isSuffixOf` s ->
             Right (unescapeDouble (T.drop 1 (T.dropEnd 1 s)))
           Just ('\'', _) | T.length s >= 2 && "'" `T.isSuffixOf` s ->
             Right (T.drop 1 (T.dropEnd 1 s))
           _ -> Left (errAt ln ("Expected quoted string, got: " <> raw))

    parseStringArray :: Int -> Text -> Either Text [Text]
    parseStringArray ln raw =
      let s = T.strip raw
      in if "[" `T.isPrefixOf` s && "]" `T.isSuffixOf` s
           then
             let inner = T.strip (T.drop 1 (T.dropEnd 1 s))
             in if T.null inner
                  then Right []
                  else mapM (parseScalarString ln) (splitArrayItems inner)
           else Left (errAt ln ("Expected array [...], got: " <> raw))

    splitArrayItems :: Text -> [Text]
    splitArrayItems t =
      filter (not . T.null . T.strip) $
        map T.pack (goSplit False Nothing "" (T.unpack t))
      where
        goSplit _ _ acc [] = [reverse acc]
        goSplit esc (Just q) acc (c : cs)
          | esc                  = goSplit False (Just q) (c : acc) cs
          | c == '\\' && q == '"'= goSplit True (Just q) (c : acc) cs
          | c == q               = goSplit False Nothing (c : acc) cs
          | otherwise            = goSplit False (Just q) (c : acc) cs
        goSplit _ Nothing acc (c : cs)
          | c == '"' || c == '\'' = goSplit False (Just c) (c : acc) cs
          | c == ','              = reverse acc : goSplit False Nothing "" cs
          | otherwise             = goSplit False Nothing (c : acc) cs

    unescapeDouble :: Text -> Text
    unescapeDouble = goUnesc . T.unpack
      where
        goUnesc [] = ""
        goUnesc ('\\' : 'n' : cs)  = T.cons '\n' (goUnesc cs)
        goUnesc ('\\' : 't' : cs)  = T.cons '\t' (goUnesc cs)
        goUnesc ('\\' : '"' : cs)  = T.cons '"' (goUnesc cs)
        goUnesc ('\\' : '\\' : cs) = T.cons '\\' (goUnesc cs)
        goUnesc (c : cs)           = T.cons c (goUnesc cs)

stripCommentOutsideQuotes :: Text -> Text
stripCommentOutsideQuotes = T.pack . go False Nothing . T.unpack
  where
    go _ _ [] = []
    go esc (Just q) (c : cs)
      | esc                  = c : go False (Just q) cs
      | c == '\\' && q == '"'= c : go True (Just q) cs
      | c == q               = c : go False Nothing cs
      | otherwise            = c : go False (Just q) cs
    go _ Nothing ('#' : _) = []
    go _ Nothing (c : cs)
      | c == '"' || c == '\'' = c : go False (Just c) cs
      | otherwise             = c : go False Nothing cs

breakEqOutsideQuotes :: String -> Maybe (String, String)
breakEqOutsideQuotes = go False Nothing ""
  where
    go _ _ _ [] = Nothing
    go esc (Just q) acc (c : cs)
      | esc                   = go False (Just q) (c : acc) cs
      | c == '\\' && q == '"' = go True (Just q) (c : acc) cs
      | c == q                = go False Nothing (c : acc) cs
      | otherwise             = go False (Just q) (c : acc) cs
    go _ Nothing acc ('=' : cs) = Just (reverse acc, cs)
    go _ Nothing acc (c : cs)
      | c == '"' || c == '\'' = go False (Just c) (c : acc) cs
      | otherwise             = go False Nothing (c : acc) cs

-- | Match a repository-relative path against a gitignore/glob pattern supporting
-- `*` (within segment), `**` (zero or more segments), and `?`.
matchGlob :: Text -> FilePath -> Bool
matchGlob rawPat rawPath =
  let patText  = T.replace "\\" "/" (dropLeadingDotSlash (T.strip rawPat))
      pathText = T.replace "\\" "/" (dropLeadingDotSlash (T.pack rawPath))
      patSegs  = filter (not . T.null) (T.splitOn "/" patText)
      pathSegs = filter (not . T.null) (T.splitOn "/" pathText)
      baseName = T.pack (takeFileName (T.unpack pathText))
  in case patSegs of
       [] -> False
       [singlePat]
         | not ("/" `T.isInfixOf` patText) ->
             matchSeg (T.unpack singlePat) (T.unpack baseName)
             || matchSegments patSegs pathSegs
       _ -> matchSegments patSegs pathSegs
  where
    dropLeadingDotSlash t
      | "./" `T.isPrefixOf` t = dropLeadingDotSlash (T.drop 2 t)
      | otherwise             = t

    matchSegments :: [Text] -> [Text] -> Bool
    matchSegments [] [] = True
    matchSegments ("**" : ps) ss =
      matchSegments ps ss || (not (null ss) && matchSegments ("**" : ps) (drop 1 ss))
    matchSegments (p : ps) (s : ss) =
      matchSeg (T.unpack p) (T.unpack s) && matchSegments ps ss
    matchSegments _ _ = False

    matchSeg :: String -> String -> Bool
    matchSeg [] [] = True
    matchSeg ('*' : ps) ss =
      matchSeg ps ss || (not (null ss) && matchSeg ('*' : ps) (drop 1 ss))
    matchSeg ('?' : ps) (_ : ss) = matchSeg ps ss
    matchSeg (p : ps) (s : ss)
      | p == s    = matchSeg ps ss
      | otherwise = False
    matchSeg _ _ = False

-- | Discover target Markdown files from CLI file and directory arguments,
-- applying '[files]' include allowlists and exclude denylists (with denylist
-- precedence when walking directories).
discoverTargetFiles
  :: FilePolicy
  -> Bool         -- ^ Bypass exclude denylist (`--no-ignore`)
  -> [FilePath]
  -> IO (Either Text [FilePath])
discoverTargetFiles FilePolicy {..} noIgnore inputs = do
  results <- forM inputs $ \target -> do
    isFile <- doesFileExist target
    if isFile
      then pure (Right [target])
      else do
        isDir <- doesDirectoryExist target
        if isDir
          then Right <$> walkTargetDir target target
          else pure (Left ("Path does not exist: " <> T.pack target))
  pure $ sort . concat <$> sequence results
  where
    walkTargetDir :: FilePath -> FilePath -> IO [FilePath]
    walkTargetDir root dir = do
      names <- listDirectory dir
      let paths = map (dir </>) names
      subResults <- forM paths $ \p -> do
        let rel = makeRelative root p
        isD <- doesDirectoryExist p
        if isD
          then
            if not noIgnore && isDirExcluded rel (takeFileName p)
              then pure []
              else walkTargetDir root p
          else
            let okInc = null fpInclude || any (`matchGlob` rel) fpInclude
                okExc = not noIgnore && any (`matchGlob` rel) fpExclude
            in pure [p | okInc && not okExc]
      pure (concat subResults)

    isDirExcluded :: FilePath -> FilePath -> Bool
    isDirExcluded rel name =
      name `elem` [".git", "dist-newstyle", ".stack-work", "node_modules", "target"]
      || any (`matchGlob` (rel <> "/dummy")) fpExclude
      || any (`matchGlob` rel) fpExclude

-- | Generate a starter `strict.toml` manifest seeded with discovered nominal
-- symbols from the target repository.
scaffoldStrictToml :: [(Text, Text)] -> Text
scaffoldStrictToml symbols =
  let nominalTerms = take 20
        [ (sym, srt)
        | (sym, srt) <- symbols
        , isCandidateTerm sym
        ]
      termLines =
        if null nominalTerms
          then [ "# MyComponent = \"Component\""
               , "# MyEndpoint = \"Endpoint\""
               ]
          else [ quoteIfNeeded sym <> " = \"" <> srt <> "\""
               | (sym, srt) <- nominalTerms
               ]
  in T.unlines $
       [ "# STRICT configuration manifest (`strict init`)"
       , "# Documentation: https://github.com/Somme4096/STRICT"
       , ""
       , "[terms]"
       , "# Exogenous architectural terms and repository symbols -> OntoSort"
       ]
       <> termLines
       <> [ ""
          , "[rules]"
          , "profile = \"standard\"   # strict | standard | relaxed"
          , "deny_warnings = false"
          , "# forbid = [\"E000\", \"E101\", \"E201\"]"
          , "# allow = [\"E502\"]"
          , ""
          , "[lexicon]"
          , "# allow_metaphors = [\"pipeline\"]"
          , "# deny_terms = [\"magic\", \"leverage\"]"
          , "# allow_modifiers = [\"fast\"]"
          , "# deny_evaluatives = [\"blazingly\"]"
          , "# allow_idioms = [\"lazy evaluation\", \"smart pointer\"]"
          , "# allow_code_atoms = []"
          , ""
          , "[files]"
          , "include = [\"**/*.md\", \"**/*.markdown\"]"
          , "exclude = [\".git/**\", \"node_modules/**\", \"dist-newstyle/**\", \"target/**\", \"CHANGELOG.md\"]"
          , ""
          , "[harvest]"
          , "# include_dirs = [\"src\", \"app\"]"
          , "# exclude_dirs = [\"test\", \"bench\"]"
          , ""
          , "[sections]"
          , "# ignore_headings = [\"Changelog\"]"
          , "# negative_qud_headings = [\"Caveats\"]"
          ]
  where
    isCandidateTerm s = case T.uncons s of
      Just (c, _) -> (isAlphaNum c || c == '/') && not (isSpace c)
      Nothing     -> False

    quoteIfNeeded k
      | T.all (\c -> isAlphaNum c || c == '_' || c == '-') k = k
      | otherwise = "\"" <> k <> "\""
