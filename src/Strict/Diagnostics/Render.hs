{-# LANGUAGE NamedFieldPuns #-}

-- | Compiler-grade diagnostic formatters supporting human-readable terminal
-- output, single-line compact diagnostics, structured RFC-8259 JSON,
-- OASIS SARIF 2.1.0, and GitHub Actions workflow annotations.
module Strict.Diagnostics.Render
  ( OutputFormat (..)
  , OutputFormatError (..)
  , renderOutputFormatError
  , parseOutputFormat
  , RenderOptions (..)
  , defaultRenderOptions
  , JsonValue (..)
  , encodeJsonValue
  , SnippetLayout (..)
  , buildSourceLineMap
  , SeverityCounts (..)
  , countSeverities
  , renderDiagnostics
  , renderDiagnosticOne
  , renderDiagnosticOneMap
  , renderCompactLine
  , renderGithubAnnotation
  , renderReportsJson
  , renderReportsSarif
  , reportsToJsonValue
  , reportsToSarifValue
  ) where

import Data.Char (ord)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sortOn)
import qualified Data.List as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)
import Strict.Pipeline (FileReport (..))
import Strict.Structure.SectionTree (StructureResult (..), StructureStats (..))
import Strict.Types.Span
  ( Diagnostic (..)
  , EditPatch (..)
  , LintCode
  , PatchApplicability (..)
  , Pos (..)
  , Severity (..)
  , Span (..)
  , allLintCodes
  , lintBand
  , lintCitation
  , lintCodeSlug
  , lintCodeTag
  , lintDefaultSeverity
  , lintFormalRule
  , lintPillar
  , lintStability
  , pillarName
  , stabilityName
  )

-- | Supported CLI diagnostic serialization formats.
data OutputFormat
  = FmtText
  | FmtCompact
  | FmtJson
  | FmtSarif
  | FmtGithub
  deriving stock (Eq, Ord, Show)

-- | Explicit failure returned when parsing an unrecognized @--format@ value.
newtype OutputFormatError
  = UnknownOutputFormat Text
  deriving stock (Eq, Show)

-- | Render an 'OutputFormatError' into human-readable CLI diagnostic text.
renderOutputFormatError :: OutputFormatError -> Text
renderOutputFormatError = \case
  UnknownOutputFormat rawFmt ->
    "Unknown --format \""
      <> rawFmt
      <> "\" (expected text|compact|json|sarif|github)"

outputFormatMap :: Map Text OutputFormat
outputFormatMap =
  Map.fromList
    [ ("text", FmtText)
    , ("compact", FmtCompact)
    , ("json", FmtJson)
    , ("sarif", FmtSarif)
    , ("github", FmtGithub)
    ]

-- | Parse a CLI @--format@ string case-insensitively into an 'OutputFormat'.
parseOutputFormat :: Text -> Either OutputFormatError OutputFormat
parseOutputFormat raw =
  let stripped = T.strip raw
      normalized = T.toCaseFold stripped
  in case Map.lookup normalized outputFormatMap of
       Just fmt -> Right fmt
       Nothing  -> Left (UnknownOutputFormat stripped)

-- | Configuration controlling human-readable and machine-readable output.
data RenderOptions = RenderOptions
  { roShowExplanations :: !Bool
  , roShowPatches      :: !Bool
  , roUseColor         :: !Bool
  , roFormat           :: !OutputFormat
  }
  deriving stock (Eq, Show)

-- | Default rendering configuration enabling explanations, patches, ANSI color,
-- and human-readable terminal formatting.
defaultRenderOptions :: RenderOptions
defaultRenderOptions = RenderOptions
  { roShowExplanations = True
  , roShowPatches      = True
  , roUseColor         = True
  , roFormat           = FmtText
  }

-- | Algebraic representation of RFC-8259 JSON values for total serialization.
data JsonValue
  = JNull
  | JBool !Bool
  | JInt !Int
  | JString !Text
  | JArray ![JsonValue]
  | JObject ![(Text, JsonValue)]
  deriving stock (Eq, Show)

-- | Serialize a 'JsonValue' into valid, pretty-printed RFC-8259 JSON text
-- with complete control-character escaping and zero trailing commas.
encodeJsonValue :: JsonValue -> Text
encodeJsonValue = encodeAt 0
  where
    indentUnit :: Int
    indentUnit = 2

    pad :: Int -> Text
    pad lvl = T.replicate (lvl * indentUnit) " "

    encodeAt :: Int -> JsonValue -> Text
    encodeAt lvl = \case
      JNull       -> "null"
      JBool True  -> "true"
      JBool False -> "false"
      JInt n      -> T.pack (show n)
      JString txt -> encodeJsonString txt
      JArray []   -> "[]"
      JArray (firstItem : restItems) ->
        let items = firstItem : restItems
            innerPad = pad (lvl + 1)
            outerPad = pad lvl
            rendered = map (\item -> innerPad <> encodeAt (lvl + 1) item) items
        in "[\n" <> T.intercalate ",\n" rendered <> "\n" <> outerPad <> "]"
      JObject [] -> "{}"
      JObject (firstKv : restKvs) ->
        let kvs = firstKv : restKvs
            innerPad = pad (lvl + 1)
            outerPad = pad lvl
            renderField (k, v) =
              innerPad <> encodeJsonString k <> ": " <> encodeAt (lvl + 1) v
            rendered = map renderField kvs
        in "{\n" <> T.intercalate ",\n" rendered <> "\n" <> outerPad <> "}"

encodeJsonString :: Text -> Text
encodeJsonString txt = "\"" <> T.concatMap escChar txt <> "\""
  where
    escChar :: Char -> Text
    escChar = \case
      '"'  -> "\\\""
      '\\' -> "\\\\"
      '\b' -> "\\b"
      '\f' -> "\\f"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      otherChar
        | ord otherChar < 0x20 ->
            let hex = T.pack (showHex (ord otherChar) "")
            in "\\u" <> T.justifyRight 4 '0' hex
        | otherwise -> T.singleton otherChar

-- | Explicit geometry classification for rendering a source snippet underline.
data SnippetLayout
  = OutOfBoundsSnippet
  | SingleLineSnippet !Text !Int !Int
  | MultiLineSnippet !Text !Int
  deriving stock (Eq, Show)

-- | Index a source document's lines into a 1-based 'IntMap' for total O(log n)
-- snippet lookup.
buildSourceLineMap :: Text -> IntMap Text
buildSourceLineMap sourceDoc =
  IntMap.fromList (zip [1 :: Int ..] (T.lines sourceDoc))

classifySnippetLayout :: IntMap Text -> Span -> SnippetLayout
classifySnippetLayout lineMap Span { spanStart, spanEnd } =
  let ln = posLine spanStart
      col = posCol spanStart
  in case IntMap.lookup ln lineMap of
       Nothing -> OutOfBoundsSnippet
       Just rawLn ->
         if posLine spanEnd == ln
           then SingleLineSnippet rawLn col (max (col + 1) (posCol spanEnd))
           else MultiLineSnippet rawLn col

renderSnippetLayout :: RenderOptions -> Int -> SnippetLayout -> [Text]
renderSnippetLayout opts ln = \case
  OutOfBoundsSnippet -> []
  SingleLineSnippet rawLn startCol endCol ->
    renderCarets rawLn startCol (max 1 (min 40 (endCol - startCol)))
  MultiLineSnippet rawLn startCol ->
    renderCarets rawLn startCol 6
  where
    renderCarets :: Text -> Int -> Int -> [Text]
    renderCarets rawLn startCol caretCount =
      let lnStr = T.pack (show ln)
          pad = T.replicate (T.length lnStr) " "
          carets =
            T.replicate (max 0 (startCol - 1)) " "
              <> cRed opts (T.replicate caretCount "^")
      in [ "  " <> pad   <> " |"
         , "  " <> lnStr <> " | " <> rawLn
         , "  " <> pad   <> " | " <> carets
         ]

-- | Strict per-severity tally across a collection of diagnostics.
data SeverityCounts = SeverityCounts
  { scErrors   :: !Int
  , scWarnings :: !Int
  , scInfos    :: !Int
  }
  deriving stock (Eq, Show)

-- | Count diagnostics per 'Severity' in a single strict pass.
countSeverities :: [Diagnostic] -> SeverityCounts
countSeverities = L.foldl' step (SeverityCounts 0 0 0)
  where
    step :: SeverityCounts -> Diagnostic -> SeverityCounts
    step SeverityCounts { scErrors, scWarnings, scInfos } Diagnostic { diagSeverity } =
      case diagSeverity of
        SevError   -> SeverityCounts { scErrors = scErrors + 1, scWarnings, scInfos }
        SevWarning -> SeverityCounts { scErrors, scWarnings = scWarnings + 1, scInfos }
        SevInfo    -> SeverityCounts { scErrors, scWarnings, scInfos = scInfos + 1 }

-- | Render a list of diagnostics for a single source document according to 'RenderOptions'.
renderDiagnostics :: RenderOptions -> Text -> [Diagnostic] -> Text
renderDiagnostics opts sourceDoc diags =
  let lineMap = buildSourceLineMap sourceDoc
      sorted = sortOn (\Diagnostic { diagCode, diagSpan = Span { spanStart } } -> (spanStart, diagCode)) diags
  in case roFormat opts of
       FmtCompact ->
         T.unlines (map renderCompactLine sorted)
       FmtGithub ->
         T.unlines (map renderGithubAnnotation sorted)
       FmtJson ->
         renderReportsJson "0.1.0.0" [FileReport "<input>" 0 [] emptyStruct sorted []]
       FmtSarif ->
         renderReportsSarif "0.1.0.0" [FileReport "<input>" 0 [] emptyStruct sorted []]
       FmtText ->
         case sorted of
           [] -> cGreen opts "OK" <> " -- 0 type/discourse errors detected.\n"
           (firstDiag : restDiags) ->
             let nonEmptySorted = firstDiag : restDiags
             in T.intercalate "\n" (map (renderDiagnosticOneMap opts lineMap) nonEmptySorted)
                  <> "\n" <> renderSummary opts nonEmptySorted
  where
    emptyStruct = StructureResult [] (StructureStats 0 [] [] 0.0 1.0 0.0 1.0 [])

-- | Render a single diagnostic against a line list (compatibility wrapper around
-- 'renderDiagnosticOneMap').
renderDiagnosticOne :: RenderOptions -> [Text] -> Diagnostic -> Text
renderDiagnosticOne opts srcLines =
  renderDiagnosticOneMap opts (IntMap.fromList (zip [1 :: Int ..] srcLines))

-- | Render a single diagnostic against a 1-indexed 'IntMap' of source lines.
renderDiagnosticOneMap :: RenderOptions -> IntMap Text -> Diagnostic -> Text
renderDiagnosticOneMap
  opts@RenderOptions { roShowExplanations, roShowPatches }
  lineMap
  Diagnostic
    { diagCode
    , diagSeverity
    , diagSpan
    , diagHeadline
    , diagExplanation
    , diagAlgorithm
    , diagPatches
    } =
  let Span { spanFile, spanStart } = diagSpan
      ln = posLine spanStart
      col = posCol spanStart
      codeAndSlug = lintCodeTag diagCode <> ": " <> lintCodeSlug diagCode
      sevBadge = case diagSeverity of
        SevError   -> cRed opts ("error[" <> codeAndSlug <> "]")
        SevWarning -> cYellow opts ("warning[" <> codeAndSlug <> "]")
        SevInfo    -> cCyan opts ("info[" <> codeAndSlug <> "]")
      locHeader =
        cBold opts (T.pack spanFile <> ":" <> T.pack (show ln) <> ":" <> T.pack (show col))
          <> ": " <> sevBadge <> " " <> cBold opts diagHeadline
      ruleLine =
        "  " <> cDim opts ("|- Rule: " <> lintFormalRule diagCode <> "  [" <> diagAlgorithm <> "]")
      snippetLines =
        renderSnippetLayout opts ln (classifySnippetLayout lineMap diagSpan)
      explLines =
        [ "  " <> cCyan opts "= note: " <> diagExplanation | roShowExplanations ]
      patchLines =
        if roShowPatches
          then map renderPatchLine (take 2 diagPatches)
          else []
  in T.unlines ([locHeader, ruleLine] <> snippetLines <> explLines <> patchLines)
  where
    renderPatchLine :: EditPatch -> Text
    renderPatchLine EditPatch { patchSummary, patchReplacement, patchApplicability } =
      let prefix = case patchApplicability of
            PatchSafe        -> cGreen opts "= fix:  "
            PatchPlaceholder -> cCyan opts "= hint: "
          repText =
            if T.null patchReplacement
              then " (delete span)"
              else "  =>  " <> patchReplacement
      in "  " <> prefix <> patchSummary <> repText

-- | Render a single diagnostic in compact single-line compiler format.
renderCompactLine :: Diagnostic -> Text
renderCompactLine
  Diagnostic
    { diagCode
    , diagSeverity
    , diagSpan
    , diagHeadline
    } =
  let Span { spanFile, spanStart } = diagSpan
      sev = renderSeverityTag diagSeverity
  in T.pack spanFile
       <> ":" <> T.pack (show (posLine spanStart))
       <> ":" <> T.pack (show (posCol spanStart))
       <> ": " <> sev <> "[" <> lintCodeTag diagCode <> "] ("
       <> lintCodeSlug diagCode <> ") " <> diagHeadline

-- | Render a single diagnostic as a GitHub Actions workflow annotation command.
renderGithubAnnotation :: Diagnostic -> Text
renderGithubAnnotation
  Diagnostic
    { diagCode
    , diagSeverity
    , diagSpan
    , diagHeadline
    } =
  let Span { spanFile, spanStart, spanEnd } = diagSpan
      cmd = case diagSeverity of
        SevError   -> "::error "
        SevWarning -> "::warning "
        SevInfo    -> "::notice "
      endLn = max (posLine spanStart) (posLine spanEnd)
      endCl = max (posCol spanStart + 1) (posCol spanEnd)
      title = "STRICT [" <> lintCodeTag diagCode <> " " <> lintCodeSlug diagCode <> "]"
      props =
        "file=" <> escProp (T.pack spanFile)
          <> ",line=" <> T.pack (show (posLine spanStart))
          <> ",col=" <> T.pack (show (posCol spanStart))
          <> ",endLine=" <> T.pack (show endLn)
          <> ",endColumn=" <> T.pack (show endCl)
          <> ",title=" <> escProp title
  in cmd <> props <> "::" <> escData (diagHeadline <> " [" <> lintFormalRule diagCode <> "]")
  where
    escProp :: Text -> Text
    escProp = T.concatMap $ \case
      '%'       -> "%25"
      '\r'      -> "%0D"
      '\n'      -> "%0A"
      ':'       -> "%3A"
      ','       -> "%2C"
      otherChar -> T.singleton otherChar

    escData :: Text -> Text
    escData = T.concatMap $ \case
      '%'       -> "%25"
      '\r'      -> "%0D"
      '\n'      -> "%0A"
      otherChar -> T.singleton otherChar

-- | Render multi-file analysis results as structured RFC-8259 JSON.
renderReportsJson :: Text -> [FileReport] -> Text
renderReportsJson toolVer reports =
  encodeJsonValue (reportsToJsonValue toolVer reports) <> "\n"

-- | Build the structured 'JsonValue' AST for multi-file analysis results.
reportsToJsonValue :: Text -> [FileReport] -> JsonValue
reportsToJsonValue toolVer reports =
  let allDiags = concatMap frDiagnostics reports
      SeverityCounts { scErrors, scWarnings, scInfos } = countSeverities allDiags
      total = scErrors + scWarnings + scInfos
      syms = sum (map frSymbolCount reports)
      summaryObj =
        JObject
          [ ("files", JInt (length reports))
          , ("symbols", JInt syms)
          , ("errors", JInt scErrors)
          , ("warnings", JInt scWarnings)
          , ("infos", JInt scInfos)
          , ("total", JInt total)
          ]
  in JObject
       [ ("tool", JString "strict")
       , ("version", JString toolVer)
       , ("summary", summaryObj)
       , ("diagnostics", JArray (map diagToJsonValue allDiags))
       ]
  where
    diagToJsonValue :: Diagnostic -> JsonValue
    diagToJsonValue
      Diagnostic
        { diagCode
        , diagSeverity
        , diagSpan
        , diagHeadline
        , diagExplanation
        , diagAlgorithm
        , diagPatches
        } =
      let Span { spanFile } = diagSpan
      in JObject
           [ ("file", JString (T.pack spanFile))
           , ("code", JString (lintCodeTag diagCode))
           , ("slug", JString (lintCodeSlug diagCode))
           , ("band", JString (lintBand diagCode))
           , ("pillar", JString (pillarName (lintPillar diagCode)))
           , ("stability", JString (stabilityName (lintStability diagCode)))
           , ("severity", JString (renderSeverityTag diagSeverity))
           , ("rule", JString (lintFormalRule diagCode))
           , ("algorithm", JString diagAlgorithm)
           , ("headline", JString diagHeadline)
           , ("explanation", JString diagExplanation)
           , ("span", spanToJsonValue diagSpan)
           , ("patches", JArray (map patchToJsonValue diagPatches))
           ]

    spanToJsonValue :: Span -> JsonValue
    spanToJsonValue Span { spanStart, spanEnd } =
      JObject
        [ ("start", posToJsonValue spanStart)
        , ("end", posToJsonValue spanEnd)
        ]

    posToJsonValue :: Pos -> JsonValue
    posToJsonValue Pos { posLine, posCol, posOffset } =
      JObject
        [ ("line", JInt posLine)
        , ("column", JInt posCol)
        , ("offset", JInt posOffset)
        ]

    patchToJsonValue :: EditPatch -> JsonValue
    patchToJsonValue
      EditPatch
        { patchSummary
        , patchTargetSpan
        , patchReplacement
        , patchApplicability
        } =
      JObject
        [ ("summary", JString patchSummary)
        , ("replacement", JString patchReplacement)
        , ("applicability", JString (renderPatchApplicability patchApplicability))
        , ("span", spanToJsonValue patchTargetSpan)
        ]

-- | Render multi-file analysis results in OASIS SARIF 2.1.0 format for IDE and
-- GitHub Code Scanning ingestion.
renderReportsSarif :: Text -> [FileReport] -> Text
renderReportsSarif toolVer reports =
  encodeJsonValue (reportsToSarifValue toolVer reports) <> "\n"

-- | Build the structured 'JsonValue' AST for OASIS SARIF 2.1.0 output.
reportsToSarifValue :: Text -> [FileReport] -> JsonValue
reportsToSarifValue toolVer reports =
  let allDiags = concatMap frDiagnostics reports
      driverObj =
        JObject
          [ ("name", JString "STRICT")
          , ("fullName", JString "Syntactic Type-checker for Relational Inference, Collocation, and Terminology")
          , ("version", JString toolVer)
          , ("informationUri", JString "https://github.com/Somme4096/STRICT")
          , ("rules", JArray (map sarifRuleJson allLintCodes))
          ]
      runObj =
        JObject
          [ ("tool", JObject [("driver", driverObj)])
          , ("results", JArray (map sarifResultJson allDiags))
          ]
  in JObject
       [ ("$schema", JString "https://raw.githubusercontent.com/oasis-tcs/sarif-spec/main/Schemata/sarif-schema-2.1.0.json")
       , ("version", JString "2.1.0")
       , ("runs", JArray [runObj])
       ]
  where
    sarifLevel :: Severity -> Text
    sarifLevel = \case
      SevError   -> "error"
      SevWarning -> "warning"
      SevInfo    -> "note"

    sarifRuleJson :: LintCode -> JsonValue
    sarifRuleJson code =
      let propsObj =
            JObject
              [ ("band", JString (lintBand code))
              , ("pillar", JString (pillarName (lintPillar code)))
              , ("stability", JString (stabilityName (lintStability code)))
              , ("citation", JString (lintCitation code))
              ]
          helpUri = "https://github.com/Somme4096/STRICT#" <> T.toLower (lintCodeTag code)
      in JObject
           [ ("id", JString (lintCodeTag code))
           , ("name", JString (lintCodeSlug code))
           , ("shortDescription", JObject [("text", JString (lintFormalRule code))])
           , ("helpUri", JString helpUri)
           , ("defaultConfiguration", JObject [("level", JString (sarifLevel (lintDefaultSeverity code)))])
           , ("properties", propsObj)
           ]

    sarifResultJson :: Diagnostic -> JsonValue
    sarifResultJson
      Diagnostic
        { diagCode
        , diagSeverity
        , diagSpan
        , diagHeadline
        , diagExplanation
        } =
      let Span { spanFile, spanStart, spanEnd } = diagSpan
          startLn = max 1 (posLine spanStart)
          startCl = max 1 (posCol spanStart)
          endLn = max startLn (posLine spanEnd)
          endCl =
            if endLn == startLn
              then max (startCl + 1) (posCol spanEnd)
              else max 1 (posCol spanEnd)
          regionObj =
            JObject
              [ ("startLine", JInt startLn)
              , ("startColumn", JInt startCl)
              , ("endLine", JInt endLn)
              , ("endColumn", JInt endCl)
              ]
          physLocObj =
            JObject
              [ ("artifactLocation", JObject [("uri", JString (T.pack spanFile))])
              , ("region", regionObj)
              ]
      in JObject
           [ ("ruleId", JString (lintCodeTag diagCode))
           , ("level", JString (sarifLevel diagSeverity))
           , ("message", JObject [("text", JString (diagHeadline <> "\n" <> diagExplanation))])
           , ("locations", JArray [JObject [("physicalLocation", physLocObj)]])
           ]

renderSeverityTag :: Severity -> Text
renderSeverityTag = \case
  SevError   -> "error"
  SevWarning -> "warning"
  SevInfo    -> "info"

renderPatchApplicability :: PatchApplicability -> Text
renderPatchApplicability = \case
  PatchSafe        -> "safe"
  PatchPlaceholder -> "placeholder"

renderSummary :: RenderOptions -> [Diagnostic] -> Text
renderSummary opts diags =
  let SeverityCounts { scErrors, scWarnings, scInfos } = countSeverities diags
      total = scErrors + scWarnings + scInfos
  in cBold opts "Summary: "
       <> cRed opts (T.pack (show scErrors) <> " error(s)")
       <> ", "
       <> cYellow opts (T.pack (show scWarnings) <> " warning(s)")
       <> ", "
       <> cCyan opts (T.pack (show scInfos) <> " info(s)")
       <> " across " <> T.pack (show total) <> " static-analysis violation(s).\n"

withAnsi :: Text -> RenderOptions -> Text -> Text
withAnsi code RenderOptions { roUseColor } txt =
  if roUseColor
    then "\ESC[" <> code <> "m" <> txt <> "\ESC[0m"
    else txt

cRed, cYellow, cGreen, cCyan, cBold, cDim :: RenderOptions -> Text -> Text
cRed    = withAnsi "31;1"
cYellow = withAnsi "33;1"
cGreen  = withAnsi "32;1"
cCyan   = withAnsi "36"
cBold   = withAnsi "1"
cDim    = withAnsi "2"
