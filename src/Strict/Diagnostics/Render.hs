-- | Compiler-grade diagnostic formatters supporting human-readable terminal
-- output, single-line compact diagnostics, structured JSON, SARIF 2.1.0, and
-- GitHub Actions workflow annotations.
module Strict.Diagnostics.Render
  ( OutputFormat (..)
  , parseOutputFormat
  , RenderOptions (..)
  , defaultRenderOptions
  , renderDiagnostics
  , renderDiagnosticOne
  , renderCompactLine
  , renderGithubAnnotation
  , renderReportsJson
  , renderReportsSarif
  ) where

import Data.Char (ord)
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)
import Strict.Pipeline (FileReport (..))
import Strict.Structure.SectionTree (StructureResult (..), StructureStats (..))
import Strict.Types.Span

data OutputFormat
  = FmtText
  | FmtCompact
  | FmtJson
  | FmtSarif
  | FmtGithub
  deriving stock (Eq, Ord, Show)

parseOutputFormat :: Text -> Either Text OutputFormat
parseOutputFormat raw = case T.toCaseFold (T.strip raw) of
  "text"    -> Right FmtText
  "compact" -> Right FmtCompact
  "json"    -> Right FmtJson
  "sarif"   -> Right FmtSarif
  "github"  -> Right FmtGithub
  other     -> Left ("Unknown --format \"" <> other <> "\" (expected text|compact|json|sarif|github)")

data RenderOptions = RenderOptions
  { roShowExplanations :: !Bool
  , roShowPatches      :: !Bool
  , roUseColor         :: !Bool
  , roFormat           :: !OutputFormat
  }
  deriving stock (Eq, Show)

defaultRenderOptions :: RenderOptions
defaultRenderOptions = RenderOptions
  { roShowExplanations = True
  , roShowPatches      = True
  , roUseColor         = True
  , roFormat           = FmtText
  }

renderDiagnostics :: RenderOptions -> Text -> [Diagnostic] -> Text
renderDiagnostics opts sourceDoc diags =
  let srcLines = T.lines sourceDoc
      sorted   = sortOn (\d -> (spanStart (diagSpan d), diagCode d)) diags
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
         if null sorted
           then cGreen opts "OK" <> " -- 0 type/discourse errors detected.\n"
           else
             T.intercalate "\n" (map (renderDiagnosticOne opts srcLines) sorted)
             <> "\n" <> renderSummary opts sorted
  where
    emptyStruct = StructureResult [] (StructureStats 0 [] [] 0.0 1.0 0.0 1.0 [])

renderDiagnosticOne :: RenderOptions -> [Text] -> Diagnostic -> Text
renderDiagnosticOne opts srcLines Diagnostic {..} =
  let Span {..} = diagSpan
      ln        = posLine spanStart
      col       = posCol spanStart
      endCol    = if posLine spanEnd == ln
                    then max (col + 1) (posCol spanEnd)
                    else col + 6
      codeAndSlug = lintCodeTag diagCode <> ": " <> lintCodeSlug diagCode
      sevBadge  = case diagSeverity of
        SevError   -> cRed opts   ("error[" <> codeAndSlug <> "]")
        SevWarning -> cYellow opts ("warning[" <> codeAndSlug <> "]")
        SevInfo    -> cCyan opts  ("info[" <> codeAndSlug <> "]")
      locHeader =
        cBold opts (T.pack spanFile <> ":" <> T.pack (show ln) <> ":" <> T.pack (show col))
        <> ": " <> sevBadge <> " " <> cBold opts diagHeadline
      ruleLine =
        "  " <> cDim opts ("|- Rule: " <> lintFormalRule diagCode <> "  [" <> diagAlgorithm <> "]")
      snippetLines =
        if ln >= 1 && ln <= length srcLines
          then
            let rawLn   = srcLines !! (ln - 1)
                lnStr   = T.pack (show ln)
                pad     = T.replicate (T.length lnStr) " "
                carets  = T.replicate (max 0 (col - 1)) " "
                          <> cRed opts (T.replicate (max 1 (min 40 (endCol - col))) "^")
            in [ "  " <> pad   <> " |"
               , "  " <> lnStr <> " | " <> rawLn
               , "  " <> pad   <> " | " <> carets
               ]
          else []
      explLines =
        [ "  " <> cCyan opts "= note: " <> diagExplanation | roShowExplanations opts ]
      patchLines =
        if roShowPatches opts && not (null diagPatches)
          then
            [ let prefix = case patchApplicability p of
                    PatchSafe        -> cGreen opts "= fix:  "
                    PatchPlaceholder -> cCyan opts  "= hint: "
                  repText =
                    if T.null (patchReplacement p)
                      then " (delete span)"
                      else "  =>  " <> patchReplacement p
              in "  " <> prefix <> patchSummary p <> repText
            | p <- take 2 diagPatches
            ]
          else []
  in T.unlines ([locHeader, ruleLine] <> snippetLines <> explLines <> patchLines)

renderCompactLine :: Diagnostic -> Text
renderCompactLine Diagnostic {..} =
  let Span {..} = diagSpan
      sev = case diagSeverity of
        SevError   -> "error"
        SevWarning -> "warning"
        SevInfo    -> "info"
  in T.pack spanFile
     <> ":" <> T.pack (show (posLine spanStart))
     <> ":" <> T.pack (show (posCol spanStart))
     <> ": " <> sev <> "[" <> lintCodeTag diagCode <> "] ("
     <> lintCodeSlug diagCode <> ") " <> diagHeadline

renderGithubAnnotation :: Diagnostic -> Text
renderGithubAnnotation Diagnostic {..} =
  let Span {..} = diagSpan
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
    escProp = T.concatMap $ \case
      '%'  -> "%25"
      '\r' -> "%0D"
      '\n' -> "%0A"
      ':'  -> "%3A"
      ','  -> "%2C"
      c    -> T.singleton c

    escData = T.concatMap $ \case
      '%'  -> "%25"
      '\r' -> "%0D"
      '\n' -> "%0A"
      c    -> T.singleton c

-- | Render multi-file analysis results as structured RFC-8259 JSON.
renderReportsJson :: Text -> [FileReport] -> Text
renderReportsJson toolVer reports =
  let allDiags = concatMap frDiagnostics reports
      errs     = length [() | d <- allDiags, diagSeverity d == SevError]
      warns    = length [() | d <- allDiags, diagSeverity d == SevWarning]
      total    = length allDiags
      syms     = sum (map frSymbolCount reports)
  in T.unlines
       [ "{"
       , "  \"tool\": \"strict\","
       , "  \"version\": " <> jsonStr toolVer <> ","
       , "  \"summary\": {"
       , "    \"files\": " <> T.pack (show (length reports)) <> ","
       , "    \"symbols\": " <> T.pack (show syms) <> ","
       , "    \"errors\": " <> T.pack (show errs) <> ","
       , "    \"warnings\": " <> T.pack (show warns) <> ","
       , "    \"total\": " <> T.pack (show total)
       , "  },"
       , "  \"diagnostics\": ["
         <> T.intercalate ",\n" (map (indent 4 . diagToJson) allDiags)
         <> (if null allDiags then "" else "\n  ")
         <> "]"
       , "}"
       ]
  where
    diagToJson Diagnostic {..} =
      let Span {..} = diagSpan
          sevStr = case diagSeverity of
            SevError   -> "error"
            SevWarning -> "warning"
            SevInfo    -> "info"
      in T.intercalate "\n"
           [ "{"
           , "  \"file\": " <> jsonStr (T.pack spanFile) <> ","
           , "  \"code\": " <> jsonStr (lintCodeTag diagCode) <> ","
           , "  \"slug\": " <> jsonStr (lintCodeSlug diagCode) <> ","
           , "  \"band\": " <> jsonStr (lintBand diagCode) <> ","
           , "  \"pillar\": " <> jsonStr (pillarName (lintPillar diagCode)) <> ","
           , "  \"stability\": " <> jsonStr (stabilityName (lintStability diagCode)) <> ","
           , "  \"severity\": " <> jsonStr sevStr <> ","
           , "  \"rule\": " <> jsonStr (lintFormalRule diagCode) <> ","
           , "  \"algorithm\": " <> jsonStr diagAlgorithm <> ","
           , "  \"headline\": " <> jsonStr diagHeadline <> ","
           , "  \"explanation\": " <> jsonStr diagExplanation <> ","
           , "  \"span\": " <> spanToJson diagSpan <> ","
           , "  \"patches\": [" <> T.intercalate ", " (map patchToJson diagPatches) <> "]"
           , "}"
           ]

    spanToJson Span {..} =
      "{\"start\": " <> posToJson spanStart <> ", \"end\": " <> posToJson spanEnd <> "}"

    posToJson Pos {..} =
      "{\"line\": " <> T.pack (show posLine)
      <> ", \"column\": " <> T.pack (show posCol)
      <> ", \"offset\": " <> T.pack (show posOffset) <> "}"

    patchToJson EditPatch {..} =
      let app = case patchApplicability of
            PatchSafe        -> "safe"
            PatchPlaceholder -> "placeholder"
      in "{\"summary\": " <> jsonStr patchSummary
         <> ", \"replacement\": " <> jsonStr patchReplacement
         <> ", \"applicability\": " <> jsonStr app
         <> ", \"span\": " <> spanToJson patchTargetSpan
         <> "}"

-- | Render multi-file analysis results in OASIS SARIF 2.1.0 format for IDE and
-- GitHub Code Scanning ingestion.
renderReportsSarif :: Text -> [FileReport] -> Text
renderReportsSarif toolVer reports =
  let allDiags = concatMap frDiagnostics reports
      ruleObjs = map (indent 10 . sarifRule) allLintCodes
      resObjs  = map (indent 6 . sarifResult) allDiags
  in T.unlines
       [ "{"
       , "  \"$schema\": \"https://raw.githubusercontent.com/oasis-tcs/sarif-spec/main/Schemata/sarif-schema-2.1.0.json\","
       , "  \"version\": \"2.1.0\","
       , "  \"runs\": ["
       , "    {"
       , "      \"tool\": {"
       , "        \"driver\": {"
       , "          \"name\": \"STRICT\","
       , "          \"fullName\": \"Syntactic Type-checker for Relational Inference, Collocation, and Terminology\","
       , "          \"version\": " <> jsonStr toolVer <> ","
       , "          \"informationUri\": \"https://github.com/Somme4096/STRICT\","
       , "          \"rules\": ["
       , T.intercalate ",\n" ruleObjs
       , "          ]"
       , "        }"
       , "      },"
       , "      \"results\": ["
       , T.intercalate ",\n" resObjs
       , "      ]"
       , "    }"
       , "  ]"
       , "}"
       ]
  where
    sarifLevel = \case
      SevError   -> "error"
      SevWarning -> "warning"
      SevInfo    -> "note"

    sarifRule c =
      T.intercalate "\n"
        [ "{"
        , "  \"id\": " <> jsonStr (lintCodeTag c) <> ","
        , "  \"name\": " <> jsonStr (lintCodeSlug c) <> ","
        , "  \"shortDescription\": { \"text\": " <> jsonStr (lintFormalRule c) <> " },"
        , "  \"helpUri\": " <> jsonStr ("https://github.com/Somme4096/STRICT#" <> T.toLower (lintCodeTag c)) <> ","
        , "  \"defaultConfiguration\": { \"level\": " <> jsonStr (sarifLevel (lintDefaultSeverity c)) <> " },"
        , "  \"properties\": {"
        , "    \"band\": " <> jsonStr (lintBand c) <> ","
        , "    \"pillar\": " <> jsonStr (pillarName (lintPillar c)) <> ","
        , "    \"stability\": " <> jsonStr (stabilityName (lintStability c)) <> ","
        , "    \"citation\": " <> jsonStr (lintCitation c)
        , "  }"
        , "}"
        ]

    sarifResult Diagnostic {..} =
      let Span {..} = diagSpan
          startLn = max 1 (posLine spanStart)
          startCl = max 1 (posCol spanStart)
          endLn   = max startLn (posLine spanEnd)
          endCl   = if endLn == startLn then max (startCl + 1) (posCol spanEnd) else max 1 (posCol spanEnd)
      in T.intercalate "\n"
           [ "{"
           , "  \"ruleId\": " <> jsonStr (lintCodeTag diagCode) <> ","
           , "  \"level\": " <> jsonStr (sarifLevel diagSeverity) <> ","
           , "  \"message\": { \"text\": " <> jsonStr (diagHeadline <> "\n" <> diagExplanation) <> " },"
           , "  \"locations\": ["
           , "    {"
           , "      \"physicalLocation\": {"
           , "        \"artifactLocation\": { \"uri\": " <> jsonStr (T.pack spanFile) <> " },"
           , "        \"region\": {"
           , "          \"startLine\": " <> T.pack (show startLn) <> ","
           , "          \"startColumn\": " <> T.pack (show startCl) <> ","
           , "          \"endLine\": " <> T.pack (show endLn) <> ","
           , "          \"endColumn\": " <> T.pack (show endCl)
           , "        }"
           , "      }"
           , "    }"
           , "  ]"
           , "}"
           ]

jsonStr :: Text -> Text
jsonStr t = "\"" <> T.concatMap escChar t <> "\""
  where
    escChar = \case
      '"'  -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      c
        | ord c < 0x20 ->
            let hex = T.pack (showHex (ord c) "")
            in "\\u" <> T.justifyRight 4 '0' hex
        | otherwise -> T.singleton c

indent :: Int -> Text -> Text
indent n txt =
  let pref = T.replicate n " "
  in T.intercalate "\n" [ pref <> l | l <- T.lines txt ]

renderSummary :: RenderOptions -> [Diagnostic] -> Text
renderSummary opts diags =
  let errs  = length [() | d <- diags, diagSeverity d == SevError]
      warns = length [() | d <- diags, diagSeverity d == SevWarning]
  in cBold opts "Summary: "
     <> cRed opts (T.pack (show errs) <> " error(s)")
     <> ", "
     <> cYellow opts (T.pack (show warns) <> " warning(s)")
     <> " across " <> T.pack (show (length diags)) <> " static-analysis violation(s).\n"

cRed, cYellow, cGreen, cCyan, cBold, cDim :: RenderOptions -> Text -> Text
cRed    o t = if roUseColor o then "\ESC[31;1m" <> t <> "\ESC[0m" else t
cYellow o t = if roUseColor o then "\ESC[33;1m" <> t <> "\ESC[0m" else t
cGreen  o t = if roUseColor o then "\ESC[32;1m" <> t <> "\ESC[0m" else t
cCyan   o t = if roUseColor o then "\ESC[36m"   <> t <> "\ESC[0m" else t
cBold   o t = if roUseColor o then "\ESC[1m"    <> t <> "\ESC[0m" else t
cDim    o t = if roUseColor o then "\ESC[2m"    <> t <> "\ESC[0m" else t
