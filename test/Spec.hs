module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Strict.Config
import Strict.Diagnostics.Explain
import Strict.Diagnostics.Fix
import Strict.Diagnostics.Render
import Strict.Env.Harvester
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Pipeline
import Strict.Semantics.Sort
import Strict.Structure.SectionTree
import Strict.Syntax.ChartNF
import Strict.Syntax.ShiftReduce
import Strict.Types.Span
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stdout, utf8)

mockRepoSymbols :: SymbolTable
mockRepoSymbols =
  foldr insertSymbol emptySymbolTable
    [ SymbolEntry (SymbolId "HttpRouter")   Endpoint  ["Http", "Router"]    (OriginSourceCode "src/Router.hs")
    , SymbolEntry (SymbolId "UserEndpoint") Endpoint  ["User", "Endpoint"]  (OriginSourceCode "src/Api.hs")
    , SymbolEntry (SymbolId "RingBuffer")   Container ["Ring", "Buffer"]    (OriginSourceCode "src/Buffer.hs")
    , SymbolEntry (SymbolId "ErrNotFound")  Fault     ["Err", "Not", "Found"] (OriginSourceCode "src/Error.hs")
    , SymbolEntry (SymbolId "PayloadCodec") Component ["Payload", "Codec"]  (OriginSourceCode "src/Codec.hs")
    ]

lintCodes :: Text -> [LintCode]
lintCodes doc =
  map diagCode $ frDiagnostics $
    analyzeDocument defaultPipelineConfig mockRepoSymbols "test.md" doc

lintWithConfig :: StrictConfig -> SymbolTable -> Text -> FileReport
lintWithConfig cfg tbl =
  analyzeDocument (defaultPipelineConfig { pcStrictConfig = cfg }) tbl "test.md"

assert :: String -> Bool -> IO ()
assert label cond = do
  if cond
    then putStrLn $ "  [PASS] " <> label
    else do
      putStrLn $ "  [FAIL] " <> label
      exitFailure

main :: IO ()
main = do
  hSetEncoding stdout utf8
  putStrLn "=== STRICT Formal Type & Discourse Test Suite ==="

  -- 1. Pillar 2: Closed-world Terminology & Dynamic Alias Binding
  let unboundDoc = "## Routing\nThe gateway receives incoming requests."
  assert "E201 fires on unbound architectural metaphor 'gateway'"
    (E201_UnboundMetaphor `elem` lintCodes unboundDoc)

  let groundedDoc = "## Routing\n`HttpRouter` receives incoming requests."
  assert "E201 absent when grounded identifier `HttpRouter` is used"
    (E201_UnboundMetaphor `notElem` lintCodes groundedDoc)

  let boundAliasDoc =
        "## Routing\n`HttpRouter`, hereafter the gateway, receives incoming requests. The gateway validates payloads."
  assert "Appositive binding frame licenses subsequent 'gateway' in \\Delta_def"
    (E201_UnboundMetaphor `notElem` lintCodes boundAliasDoc)

  -- 2. Pillar 3: Selectional Sorts, Coercion, and Evaluative Coeffects
  let clashDoc = "## Types\n`PayloadCodec` parses the asynchronous integer."
  assert "E301 fires on selectional sort clash 'asynchronous integer' (Data </: Eventuality)"
    (E301_SelectionalClash `elem` lintCodes clashDoc)

  let unwitnessedEvalDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests."
  assert "E303 fires on unwitnessed speaker-oriented evaluative 'gracefully'"
    (E303_UnwitnessedEvaluative `elem` lintCodes unwitnessedEvalDoc)

  let witnessedQuantDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests within 5ms."
  assert "Quantitative measure witness 'within 5ms' discharges evaluative obligation"
    (E303_UnwitnessedEvaluative `notElem` lintCodes witnessedQuantDoc)

  let witnessedMechDoc = "## Routing\n`HttpRouter` gracefully handles packets by retrying requests."
  assert "Mechanistic 'by retrying...' adjunct discharges evaluative obligation"
    (E303_UnwitnessedEvaluative `notElem` lintCodes witnessedMechDoc)

  -- 3. Spurious Categorial Ambiguity Compression vs Genuine Attachment Ambiguity
  let multiModSent = case tokenizeSentences "test.md" 1 "The fast stateless internal router validates incoming UTF-8 requests." of
        (s : _) -> s
        []      -> []
      nfOut = parseSentenceChartNF mockRepoSymbols True multiModSent
      st    = poStats nfOut
  putStrLn $
    "  [INFO] Multi-modifier sentence: raw CKY = " <> show (csRawCKYRootParses st)
    <> " trees -> Eisner NF = " <> show (csEisnerNFRootParses st)
    <> " tree(s), SemSig classes = " <> show (csSemanticClasses st)
  assert "Eisner (1996) NF strictly compresses Catalan composition blowup to 1 canonical tree"
    (csRawCKYRootParses st > csEisnerNFRootParses st && csEisnerNFRootParses st == 1 && csSemanticClasses st == 1)

  let ppAmbigDoc = "## Routing\n`HttpRouter` validates the request with the token."
  assert "E102 fires on genuine V-vs-N PP attachment ambiguity ('validates [the request] [with the token]')"
    (E102_StructuralAmbiguity `elem` lintCodes ppAmbigDoc)

  -- Compare Shift-Reduce vs CKY on standard sentences
  let srOut = parseSentenceShiftReduce mockRepoSymbols 16 multiModSent
  assert "Beam-16 Shift-Reduce agrees with CKY NF on canonical logical form"
    (sroPrimaryLF srOut == poPrimaryLF nfOut)

  -- 4. Pillar 4: Paratactic Antithesis, QUD Negation Licensing, Anaphora, Vacuous Conditionals
  let paratacticSlop = "## Overview\n`HttpRouter` accepts JSON.\nI do this. I don't do this."
  assert "E403 catches classic paratactic antithesis 'I do this. I don't do this.'"
    (E403_ParatacticAntithesis `elem` lintCodes paratacticSlop)

  let hypotacticClean = "## Overview\n`HttpRouter` accepts JSON, whereas `PayloadCodec` does not accept XML."
  assert "Hypotactic 'whereas' contrastive coordinator licenses polarity flip without E403"
    (E403_ParatacticAntithesis `notElem` lintCodes hypotacticClean)

  let unlicensedNeg = "## Overview\n`HttpRouter` routes incoming packets. `PayloadCodec` does not support XML."
  assert "E404 catches out-of-the-blue negation absent from active QUD"
    (E404_UnlicensedNegation `elem` lintCodes unlicensedNeg)

  let licensedNegHeading = "## Limitations\n`PayloadCodec` does not support XML."
  assert "Negative-specification heading '## Limitations' licenses negative assertions in QUD"
    (E404_UnlicensedNegation `notElem` lintCodes licensedNegHeading)

  let broadThisDoc = "## Routing\n`HttpRouter` sends the payload to `PayloadCodec`. This ensures validity."
  assert "E204 catches bare discourse-deictic 'This ensures...' over multi-entity frontier"
    (E204_BroadDemonstrative `elem` lintCodes broadThisDoc)

  let vacuousCondDoc = "## Validation\nIf you enter the nonexistent name, there will be an error."
  assert "E401 catches vacuous precondition conditional ('If you enter the nonexistent name, there will be an error')"
    (E401_VacuousConditional `elem` lintCodes vacuousCondDoc)

  let specificCondDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrNotFound`."
  assert "Concrete Fault symbol `ErrNotFound` upgrades consequent to SpecificFault (no E401)"
    (E401_VacuousConditional `notElem` lintCodes specificCondDoc)

  -- 5. Pillar 5: Sibling Section Overlap & Imbalance (JaccardGini vs Referent-Sort JSD)
  let overlappingSectionsDoc = T.unlines
        [ "# Architecture"
        , "## Request Routing"
        , "`HttpRouter` validates incoming JSON payloads. `HttpRouter` dispatches requests."
        , "## Packet Routing"
        , "`HttpRouter` validates incoming JSON requests. `HttpRouter` dispatches payloads."
        ]
      cmp = compareAlgorithmsOnDoc mockRepoSymbols "overlap.md" overlappingSectionsDoc
  assert "Both Neo-Davidsonian Jaccard and Referent-Sort JSD detect redundant sibling sections (E501)"
    (E501_SiblingOverlap `elem` map diagCode (srDiagnostics (cmpJaccardGiniResult cmp))
     && E501_SiblingOverlap `elem` map diagCode (srDiagnostics (cmpSortalJSDResult cmp)))

  -- Glossary TOML check
  let glossEntries = parseGlossaryToml "strict.toml" "[terms]\ngateway = \"Endpoint\"\n"
      tblWithGloss = foldr insertSymbol mockRepoSymbols glossEntries
      codesWithGloss = map diagCode $ frDiagnostics $
        analyzeDocument defaultPipelineConfig tblWithGloss "test.md" unboundDoc
  assert "Explicit declaration of `gateway` in `strict.toml` discharges E201"
    (E201_UnboundMetaphor `notElem` codesWithGloss)

  -- 6. RST / Swalesian Genre-Typed README Hierarchy
  let readmeGenreDoc = T.unlines
        [ "# HttpRouter"
        , "`HttpRouter` routes incoming HTTP requests."
        , "## Installation"
        , "### CLI"
        , "Run `./install.sh` to install `HttpRouter`."
        , "### Desktop"
        , "Build `HttpRouter` for desktop."
        , "### Update"
        , "Rerun `./install.sh` to update `HttpRouter`."
        , "### Uninstall"
        , "Run `./install.sh` to remove `HttpRouter`."
        , "## Quick start"
        , "Launch `HttpRouter` on `/v1/users`."
        , "## Plugins"
        , "- `PayloadCodec` encodes packets."
        , "- `UserEndpoint` validates tokens."
        , "- `RingBuffer` stores frames."
        , "- `ErrNotFound` signals missing keys."
        , "## License"
        , "MIT License."
        ]
      readmeCodes = lintCodes readmeGenreDoc
  assert "README H1 DocRoot + Lifecycle/Platform/Catalog/Paratext hierarchy emits zero false E501/E502"
    (E501_SiblingOverlap `notElem` readmeCodes && E502_SiblingImbalance `notElem` readmeCodes)

  -- 7. Tagless-Final CommonMark + GFM + Roothian Focus + Span Exactness
  let cmSpanDoc = "## Overview\nThe **robust** [gateway](https://example.com/a.b) receives requests."
      cmDiags   = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "cm.md" cmSpanDoc
      robustCols =
        [ (posLine (spanStart (diagSpan d)), posCol (spanStart (diagSpan d)), posCol (spanEnd (diagSpan d)))
        | d <- cmDiags
        , diagCode d == E303_UnwitnessedEvaluative
        ]
  assert "CommonMark innermost SourceRange latch pinpoints 'robust' inside '**robust**' at (2,7)-(2,13) with zero reverse mapping"
    (robustCols == [(2, 7, 13)])

  let cmStrikethroughDoc = "## Overview\n`HttpRouter` ~~seamlessly routes via the gateway~~ receives requests."
  assert "CommonMark strikethrough extension elides retracted `~~...~~` spans cleanly"
    (null (lintCodes cmStrikethroughDoc))

  let cmMathWitnessDoc = "## Overview\n`HttpRouter` *gracefully* rejects malformed requests within $< 5\\text{ms}$."
  assert "CommonMark TeX math extension (`$...$`) supplies quantitative witness discharging E303"
    (E303_UnwitnessedEvaluative `notElem` lintCodes cmMathWitnessDoc)

  let cmFocusBindDoc = "## Overview\n`HttpRouter`, the **gateway**, receives incoming requests. The gateway validates payloads."
  assert "Potts/Rooth [F]-marked appositive (`HttpRouter, the **gateway**,`) binds metaphor in \\Delta_def"
    (E201_UnboundMetaphor `notElem` lintCodes cmFocusBindDoc)

  let cmFocusNegDoc = "## Overview\n`HttpRouter` accepts JSON. `PayloadCodec` does not support *XML*."
  assert "Rooth (1992) contrastive focus (`*XML*`) licenses negation against sortal alternative JSON in C_f"
    (E404_UnlicensedNegation `notElem` lintCodes cmFocusNegDoc)

  let cmQuoteVsAlertDoc = T.unlines
        [ "## Overview"
        , "> The robust gateway fails."
        , ""
        , "> [!WARNING]"
        , "> The seamless orchestrator crashes."
        ]
      qaDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "qa.md" cmQuoteVsAlertDoc
      qaLines = [ posLine (spanStart (diagSpan d)) | d <- qaDiags ]
  assert "Plain `> blockQuote` is exempt as attributed speech while GFM `> [!WARNING]` alert is linted on line 5"
    (2 `notElem` qaLines && 5 `elem` qaLines)

  -- 8. Exogenous Signature (\Gamma_ext) Soundness & Anti-Smuggling Guards
  let emptySigCodes =
        map diagCode $ frDiagnostics $
          analyzeDocument defaultPipelineConfig emptySymbolTable "isolated.md"
            "## Overview\n`HttpRouter` routes requests."
  assert "E000_EmptySignature rejects isolated Markdown when \\Gamma_ext = \\emptyset"
    (emptySigCodes == [E000_EmptySignature])

  let autonymousCodeDoc = "## Routing\n`QuantumFluxCapacitor` routes incoming requests."
  assert "Well-formed object-language identifier `QuantumFluxCapacitor` is accepted as opaque Quinean AutonymousCode (no E201/E101)"
    (E201_UnboundMetaphor `notElem` lintCodes autonymousCodeDoc
     && E101_QuotationalAbuse `notElem` lintCodes autonymousCodeDoc)

  let fakeFaultWitnessDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrHallucinated`."
  assert "Ungrounded AutonymousCode `ErrHallucinated` still cannot forge WConcreteSymbol witness (E401 fires!)"
    (E401_VacuousConditional `elem` lintCodes fakeFaultWitnessDoc)

  let commentDecls =
        extractDecls ".hs" "-- data SecretGateway = SecretGateway"
        <> extractDecls ".rs" "// pub struct GhostOrchestrator;"
  assert "Source harvester strips comments so comment words never leak into \\Gamma_ext"
    (null commentDecls)

  let fakeMechDoc = "## Routing\n`HttpRouter` gracefully rejects payloads via magic."
  assert "Ungrounded OpenTerm ('via magic') cannot forge WMechanistic witness (E303 fires!)"
    (E303_UnwitnessedEvaluative `elem` lintCodes fakeMechDoc)

  -- 9. Asher (2011) Type Composition Logic (TCL) + Pustejovsky (1995) Generative Lexicon Animacy
  let dirHoldsDoc  = "## Storage\nA directory holds files."
      dirHoldsDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "anim.md" dirHoldsDoc
      dirPatches    = [ patchReplacement p | d <- dirHoldsDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E302 catches somatic 'A directory holds files' and projects Q_C(directory) => 'contains'"
    (E302_AnthropomorphicAnimacy `elem` map diagCode dirHoldsDiags
     && "contains" `elem` dirPatches)

  let varHoldsDoc   = "## Storage\nThe variable holds an integer."
      varHoldsDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "anim2.md" varHoldsDoc
      varPatches    = [ patchReplacement p | d <- varHoldsDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E302 projects Q_C(variable) => 'binds' on 'The variable holds an integer'"
    ("binds" `elem` varPatches)

  let lockHoldDoc = "## Concurrency\nThe thread holds the mutex."
  assert "GL/TCL lock-holding co-composition licenses 'The thread holds the mutex' without E302"
    (E302_AnthropomorphicAnimacy `notElem` lintCodes lockHoldDoc)

  let coCompLazyDoc = "## Execution\n`PayloadCodec` uses lazy evaluation."
  assert "GL/TCL lexicalized co-composition licenses 'lazy evaluation' without E302"
    (E302_AnthropomorphicAnimacy `notElem` lintCodes coCompLazyDoc)

  let badLazyDoc = "## Routing\nThe lazy router drops packets."
  assert "Uncoercible somatic modifier 'lazy router' fails TCL presupposition (E302)"
    (E302_AnthropomorphicAnimacy `elem` lintCodes badLazyDoc)

  let advPercolateDoc = "## Routing\n`HttpRouter` eagerly rejects malformed payloads."
  assert "TCL lambda-presupposition percolation catches psych adverb 'eagerly' against inanimate `HttpRouter` (E302)"
    (E302_AnthropomorphicAnimacy `elem` lintCodes advPercolateDoc)

  let sentientVerbDoc   = "## Routing\n`PayloadCodec` expects UTF-8 payloads."
      sentientVerbDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "psych.md" sentientVerbDoc
      sentientPatches   = [ patchReplacement p | d <- sentientVerbDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E302 catches mental/volitional verb 'expects' on `PayloadCodec` and repairs to 'requires'"
    (E302_AnthropomorphicAnimacy `elem` map diagCode sentientVerbDiags
     && "requires" `elem` sentientPatches)

  let passiveSubjActionDoc = "## Storage\nThe directory validates incoming payloads."
  assert "Passive InanimatePassive container ('directory') cannot satisfy TeleoAutomaton verb 'validates' (E302)"
    (E302_AnthropomorphicAnimacy `elem` lintCodes passiveSubjActionDoc)

  -- 10. Inline Code Micro-Syntax Stratification & Dual-Register / Abstaining Suggestions
  let exprAndEnvDoc = T.unlines
        [ "## Configuration"
        , "- Configure `XXX_XXXX` and `PORT` in `Cargo.toml`."
        , "- `HttpRouter` gracefully rejects payloads with `n=15`."
        ]
  assert "Expressions (`n=15`), env vars (`XXX_XXXX`, `PORT`), and filenames (`Cargo.toml`) emit zero false E201, and `n=15` witnesses E303"
    (E201_UnboundMetaphor `notElem` lintCodes exprAndEnvDoc
     && E303_UnwitnessedEvaluative `notElem` lintCodes exprAndEnvDoc)

  let proseMetaDoc   = "## Routing\nA gateway receives incoming requests."
      proseMetaDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "meta.md" proseMetaDoc
      prosePatches   = [ patchReplacement p | d <- proseMetaDiags, diagCode d == E201_UnboundMetaphor, p <- diagPatches d ]
  assert "Prose metaphor repair prioritizes plain-English hypernym ('An endpoint') with phonotactic article adjustment"
    (case prosePatches of ("An endpoint" : _) -> True; _ -> False)

  -- 11. Compositional Inline-Code Quotation & Code-Switching Calculus (E101 & E103)
  let poplackSuffixDoc   = "## Routing\n`HttpRouter`s validate incoming payloads."
      poplackDiags       = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "poplack.md" poplackSuffixDoc
      poplackPatches     = [ patchReplacement p | d <- poplackDiags, diagCode d == E101_QuotationalAbuse, p <- diagPatches d ]
  assert "Poplack (1980) Free-Morpheme Constraint catches sub-lexical `` `HttpRouter`s `` (E101) and suggests analytic plural"
    (E101_QuotationalAbuse `elem` map diagCode poplackDiags
     && "`HttpRouter` instances" `elem` poplackPatches)

  let poplackCliticDoc = "## Routing\n`PayloadCodec`'s buffer stores bytes."
  assert "Poplack (1980) Free-Morpheme Constraint catches genitive clitic `` `PayloadCodec`'s `` (E101)"
    (E101_QuotationalAbuse `elem` lintCodes poplackCliticDoc)

  let potts2DUnwrapDoc   = "## Storage\nA `directory` `holds` `files` `seamlessly`."
      potts2DCodes       = lintCodes potts2DUnwrapDoc
  assert "Potts (2007) 2D unwrapping flags abusive backticks (E101) AND composes underlying E302 ('holds') + E303 ('seamlessly')!"
    (E101_QuotationalAbuse `elem` potts2DCodes
     && E302_AnthropomorphicAnimacy `elem` potts2DCodes
     && E303_UnwitnessedEvaluative `elem` potts2DCodes)

  let longobardiDetDoc   = "## Routing\nThe `server` sends a `response` to the `user`."
      longobardiDiags    = [ d | d <- frDiagnostics (analyzeDocument defaultPipelineConfig mockRepoSymbols "det.md" longobardiDetDoc)
                           , diagCode d == E101_QuotationalAbuse ]
  assert "Longobardi (1994) D^0-selection catches all 3 vacuous common-noun code quotes (`server`, `response`, `user`)"
    (length longobardiDiags == 3)

  let metaphorLaunderDoc = "## Routing\nA `gateway` receives incoming requests."
      launderCodes       = lintCodes metaphorLaunderDoc
  assert "Metalinguistic metaphor laundering (`` A `gateway` ``) fires BOTH E101 (vacuous quote) and E201 (unbound metaphor)"
    (E101_QuotationalAbuse `elem` launderCodes
     && E201_UnboundMetaphor `elem` launderCodes)

  let legitPrenomDoc = "## Configuration\nThe `async` keyword and the `web` client configure `HttpRouter` on `desktop`."
  assert "Metalinguistic prenominals (the `async` keyword, the `web` client) and bare atoms (on `desktop`) emit zero E101"
    (E101_QuotationalAbuse `notElem` lintCodes legitPrenomDoc)

  let closeApposDoc = "## Credits\nExternal runtime `@deepseek-ai/dsh` supports `HttpRouter`."
  assert "Jackendoff (1984) N-E apposition (External runtime `@deepseek-ai/dsh`) preserves left head sort Component (no E301)"
    (E301_SelectionalClash `notElem` lintCodes closeApposDoc)

  let mlfSaturatedDoc =
        "## Architecture\n`HttpRouter` reads `MAX_CONNS` from `router.toml` via `--strict` into `RingBuffer` before calling `PayloadCodec` on `/v1/ingest`."
  assert "Myers-Scotton (1993) MLF saturation fires E103 when >= 5 disjoint code islands fragment a conceptual prose clause"
    (E103_CodeSwitchingSaturation `elem` lintCodes mlfSaturatedDoc)

  let mlfCoordinatedCleanDoc =
        "## Architecture\n`HttpRouter` supports `JSON`, `TOML`, `YAML`, `CSV`, `XML`, and `UTF8`."
  assert "Coordinated code enumeration in a single argument slot collapses into 1 EL archipelago (no false MLF E103)"
    (E103_CodeSwitchingSaturation `notElem` lintCodes mlfCoordinatedCleanDoc)

  -- =========================================================================
  -- 12. Label Order Monotonicity & Rule Selectors
  -- =========================================================================
  assert "LintCode enum & tags are strictly monotonic across bands E0xx < E1xx < E2xx < E3xx < E4xx < E5xx"
    (and $ zipWith (<) (map lintCodeTag allLintCodes) (drop 1 (map lintCodeTag allLintCodes)))

  assert "Pillars are strictly monotonic along allLintCodes"
    (and $ zipWith (<=) (map lintPillar allLintCodes) (drop 1 (map lintPillar allLintCodes)))

  assert "parseLintSelector resolves exact code, slug, band, pillar, and rejects bogus codes"
    (parseLintSelector "E201" == Right [E201_UnboundMetaphor]
     && parseLintSelector "unbound-metaphor" == Right [E201_UnboundMetaphor]
     && parseLintSelector "E1xx" == Right [E101_QuotationalAbuse, E102_StructuralAmbiguity, E103_CodeSwitchingSaturation]
     && parseLintSelector "structure" == Right [E501_SiblingOverlap, E502_SiblingImbalance, E503_PropositionalDilution]
     && case parseLintSelector "E999" of Left _ -> True; Right _ -> False)

  -- =========================================================================
  -- 13. Section-Aware TOML Parser & Allowlist/Denylist Policy Engine
  -- =========================================================================
  let fullToml = T.unlines
        [ "# Config with quoted # hash and multi-line arrays"
        , "[terms]"
        , "gateway = \"Endpoint\" # inline comment"
        , "\"@org/router#v2\" = \"Endpoint\""
        , ""
        , "[rules]"
        , "profile = \"strict\""
        , "deny_warnings = false"
        , "allow = [\"E405\"]"
        , "forbid = [\"E303\", \"E101\"]"
        , "E501 = \"allow\""
        , ""
        , "[lexicon]"
        , "allow_metaphors = [\"pipeline\"]"
        , "deny_terms = [\"leverage\", \"magic\"]"
        , "allow_modifiers = [\"fast\"]"
        , "deny_evaluatives = [\"blazingly\"]"
        , "allow_idioms = ["
        , "  \"smart router\","
        , "  \"lazy worker\""
        , "]"
        , "allow_code_atoms = [\"foobar\"]"
        , "deny_anthropomorphic_verbs = [\"dream\"]"
        , ""
        , "[files]"
        , "include = [\"**/*.md\"]"
        , "exclude = [\"docs/drafts/**\", \"CHANGELOG.md\"]"
        , ""
        , "[harvest]"
        , "include_dirs = [\"src\"]"
        , "exclude_dirs = [\"vendor\"]"
        , ""
        , "[sections]"
        , "ignore_headings = [\"Scratchpad\"]"
        , "negative_qud_headings = [\"Exceptions\"]"
        , ""
        , "[thresholds]"
        , "mlf_max_islands = 6"
        ]
      parsedCfg = case parseStrictConfig "strict.toml" fullToml of
        Right c -> c
        Left e  -> error (T.unpack e)

  assert "TOML parser preserves quoted # inside keys and strips inline comments"
    (("@org/router#v2", "Endpoint") `elem` scTerms parsedCfg)

  assert "TOML parser rejects unknown rule selectors loudly"
    (case parseStrictConfig "bad.toml" "[rules]\nE999 = \"allow\"" of Left _ -> True; Right _ -> False)

  assert "TOML parser rejects malformed idiom pairs"
    (case parseStrictConfig "bad2.toml" "[lexicon]\nallow_idioms = [\"singleword\"]" of Left _ -> True; Right _ -> False)

  -- Rule precedence: forbid cannot be weakened by CLI --allow or inline disable
  let rpWithForbid = scRules parsedCfg
      rpAttemptWeaken = mergeRuleCLI [LintLevelOverride "E303" LevelAllow] rpWithForbid
  assert "LevelForbid monotonicity prevents CLI --allow from weakening a forbidden rule"
    (case rpAttemptWeaken of
       Right rp' -> effectiveLintLevel rp' E303_UnwitnessedEvaluative == LevelForbid
       Left _    -> False)

  let relaxedCfg = defaultStrictConfig { scRules = defaultRulePolicy { rpProfile = ProfileRelaxed } }
  assert "ProfileRelaxed suppresses heuristic rules (E405, E501) while keeping core rules active"
    (effectiveLintLevel (scRules relaxedCfg) E405_RoughShift == LevelAllow
     && effectiveLintLevel (scRules relaxedCfg) E201_UnboundMetaphor == LevelDeny)

  let selectOnlyCfg = defaultStrictConfig { scRules = defaultRulePolicy { rpSelect = Just (Set.singleton E201_UnboundMetaphor) } }
  assert "--select allowlist mode suppresses unselected rules"
    (E303_UnwitnessedEvaluative `notElem` map diagCode (frDiagnostics (lintWithConfig selectOnlyCfg mockRepoSymbols unwitnessedEvalDoc)))

  -- Lexicon allowlist & denylist tests
  let lexCfg = parsedCfg { scRules = defaultRulePolicy }
  assert "Lexicon allow_metaphors exempts 'pipeline' from E201"
    (E201_UnboundMetaphor `notElem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` sends JSON into the pipeline.")))
  assert "Lexicon deny_terms flags banned term 'leverage' with E201"
    (E201_UnboundMetaphor `elem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe leverage parses JSON.")))
  assert "Lexicon allow_modifiers exempts 'fast' from E304"
    (E304_UnmeasuredGradable `notElem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe fast router parses JSON.")))
  assert "Lexicon deny_evaluatives flags custom evaluative 'blazingly' with E303"
    (E303_UnwitnessedEvaluative `elem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` blazingly parses JSON.")))
  assert "Lexicon allow_idioms licenses custom 'smart router' without E302"
    (E302_AnthropomorphicAnimacy `notElem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe smart router parses JSON.")))
  assert "Lexicon allow_code_atoms permits lowercase `foobar` without E101"
    (E101_QuotationalAbuse `notElem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` uses `foobar`.")))
  assert "Lexicon deny_anthropomorphic_verbs flags custom verb 'dreams' on inanimate subject with E302"
    (E302_AnthropomorphicAnimacy `elem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` dreams about packets.")))

  -- Section allowlist/denylist tests
  assert "Section ignore_headings skips excluded section completely"
    (null (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Scratchpad\nThe robust gateway seamlessly fails.")))
  assert "Section negative_qud_headings licenses negative assertions under configured heading"
    (E404_UnlicensedNegation `notElem` map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Exceptions\n`PayloadCodec` does not support XML.")))

  -- File glob matching (denylist precedence)
  assert "Glob matcher matches recursive ** patterns and nested basenames"
    (matchGlob "**/*.md" "docs/guide/intro.md"
     && matchGlob "docs/drafts/**" "docs/drafts/wip.md"
     && matchGlob "CHANGELOG.md" "packages/core/CHANGELOG.md"
     && not (matchGlob "docs/drafts/**" "docs/final/spec.md"))

  -- =========================================================================
  -- 14. Inline Suppression Directives (`<!-- strict-disable* -->`)
  -- =========================================================================
  let disableNextDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -- benchmarked externally -->"
        , "`HttpRouter` gracefully rejects malformed requests."
        ]
  assert "<!-- strict-disable-next-line E303 --> suppresses E303 on the next line"
    (E303_UnwitnessedEvaluative `notElem` lintCodes disableNextDoc)

  let forbidOverrideDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -->"
        , "`HttpRouter` gracefully rejects malformed requests."
        ]
      forbidDiags = frDiagnostics (lintWithConfig parsedCfg mockRepoSymbols forbidOverrideDoc)
  assert "`forbid` policy prevents inline suppression and records override note"
    (any (\d -> diagCode d == E303_UnwitnessedEvaluative && "forbid: inline suppression ignored" `T.isInfixOf` diagExplanation d) forbidDiags)

  let disableBlockDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable E303, E201 -->"
        , "The robust gateway receives requests."
        , "<!-- strict-enable E303, E201 -->"
        , "The robust gateway rejects requests."
        ]
      blockDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "blk.md" disableBlockDoc
      blockLines = [ posLine (spanStart (diagSpan d)) | d <- blockDiags ]
  assert "<!-- strict-disable --> / <!-- strict-enable --> scopes suppression strictly to lines 3..4"
    (3 `notElem` blockLines && 5 `elem` blockLines)

  let disableFileDoc = T.unlines
        [ "<!-- strict-disable-file unbound-metaphor -->"
        , "## Routing"
        , "The gateway receives incoming requests."
        ]
  assert "<!-- strict-disable-file unbound-metaphor --> suppresses E201 by slug across entire file"
    (E201_UnboundMetaphor `notElem` lintCodes disableFileDoc)

  let fencedCommentDoc = T.unlines
        [ "## Routing"
        , "```markdown"
        , "<!-- strict-disable-file E201 -->"
        , "```"
        , "The gateway receives incoming requests."
        ]
  assert "Suppression comments inside fenced code blocks are ignored (do not suppress prose)"
    (E201_UnboundMetaphor `elem` lintCodes fencedCommentDoc)

  let unusedDirDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -->"
        , "`HttpRouter` receives incoming requests."
        ]
      unusedRep = analyzeDocument (defaultPipelineConfig { pcReportUnusedDirectives = True }) mockRepoSymbols "u.md" unusedDirDoc
  assert "--report-unused-directives detects unmatched suppression comments"
    (length (frUnusedDirectives unusedRep) == 1
     && any (\d -> "Unused inline suppression" `T.isInfixOf` diagHeadline d) (frDiagnostics unusedRep))

  -- =========================================================================
  -- 15. Output Formatters, Explain Catalog & Deterministic Auto-Fix
  -- =========================================================================
  let sampleRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "sample.md" unwitnessedEvalDoc
      jsonTxt   = renderReportsJson "0.1.0.0" [sampleRep]
      sarifTxt  = renderReportsSarif "0.1.0.0" [sampleRep]
      ghTxt     = renderDiagnostics (defaultRenderOptions { roFormat = FmtGithub }) unwitnessedEvalDoc (frDiagnostics sampleRep)
      compTxt   = renderDiagnostics (defaultRenderOptions { roFormat = FmtCompact }) unwitnessedEvalDoc (frDiagnostics sampleRep)
  assert "JSON, SARIF 2.1.0, GitHub Actions, and Compact formatters emit expected structured schemas"
    ("\"code\": \"E303\"" `T.isInfixOf` jsonTxt
     && "\"version\": \"2.1.0\"" `T.isInfixOf` sarifTxt
     && "\"ruleId\": \"E303\"" `T.isInfixOf` sarifTxt
     && "::error " `T.isPrefixOf` ghTxt
     && "error[E303] (unwitnessed-evaluative)" `T.isInfixOf` compTxt)

  assert "rules table & explain catalog cover all 21 rules with literature citations"
    (all (\c -> lintCodeTag c `T.isInfixOf` renderRulesTable defaultRulePolicy) allLintCodes
     && case renderRuleExplanation "E302" of
          Right txt -> "Asher (2011)" `T.isInfixOf` txt && "Pustejovsky (1995)" `T.isInfixOf` txt
          Left _    -> False)

  let fixableDoc = "## Routing\nThe robust gateway holds `HttpRouter`s and `server`."
      fixInitRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "fix.md" fixableDoc
      fixResult  = applySafeFixes fixableDoc (frDiagnostics fixInitRep)
      fixAfter   = analyzeDocument defaultPipelineConfig mockRepoSymbols "fix.md" (frFixedText fixResult)
  assert "Auto-fix applies deterministic safe rewrites cleanly without leaving double spaces and eliminates fixed errors"
    (frAppliedCount fixResult >= 2
     && not ("  " `T.isInfixOf` frFixedText fixResult)
     && "`HttpRouter` instances" `T.isInfixOf` frFixedText fixResult
     && E303_UnwitnessedEvaluative `notElem` map diagCode (frDiagnostics fixAfter)
     && E101_QuotationalAbuse `notElem` map diagCode (frDiagnostics fixAfter))

  -- =========================================================================
  -- 16. Parser/Tokenizer/Segmenter Real-World Bug Fixes & Polyglot Harvesting
  -- =========================================================================
  let abbrevAndParenDoc =
        "## Architecture\n`HttpRouter` compares normal forms (Eisner 1996; Steedman 2000), vs. naive CKY, e.g. within 5ms."
      abbrevSents = tokenizeSentences "abbr.md" 1 abbrevAndParenDoc
  assert "Tokenizer keeps parenthetical semicolons and abbreviations (`vs.`, `e.g.`) in a single sentence"
    (length abbrevSents == 1)

  let emptySigProse = "## Storage\n`HttpRouter` rejects an empty signature with `ErrNotFound`."
  assert "Adjective 'empty' applies cleanly to Artifact nouns without false E301"
    (E301_SelectionalClash `notElem` lintCodes emptySigProse)

  let enterProse = "## Routing\nTokens enter `RingBuffer`."
  assert "Verb 'enter' accepts inanimate data subjects without false E302"
    (E302_AnthropomorphicAnimacy `notElem` lintCodes enterProse)

  let bulletGridDoc = T.unlines
        [ "## Features"
        , "- `HttpRouter` validates tokens."
        , "- `UserEndpoint` parses JSON."
        , "- `RingBuffer` stores frames."
        , "- `PayloadCodec` encodes responses."
        ]
  assert "Segmented Entity Grid avoids false E406 across distinct bullet list items"
    (E406_EntityGridIncoherence `notElem` lintCodes bulletGridDoc)

  -- Polyglot manifest harvest smoke test in temp directory
  let tmpTestDir = "dist-newstyle/tmp-polyglot-test"
  createDirectoryIfMissing True tmpTestDir
  TIO.writeFile (tmpTestDir </> "package.json") "{\n  \"name\": \"@acme/widget-cli\",\n  \"version\": \"1.0.0\"\n}\n"
  TIO.writeFile (tmpTestDir </> "pyproject.toml") "[project]\nname = \"py-strict-helper\"\n[project.scripts]\npy-strict = \"pkg:main\"\n"
  TIO.writeFile (tmpTestDir </> "go.mod") "module github.com/acme/gostrict\n"
  polyTbl <- harvestRepository tmpTestDir
  removeDirectoryRecursive tmpTestDir
  assert "Polyglot harvester extracts symbols from package.json, pyproject.toml, and go.mod"
    (case (lookupExactSymbol "widget-cli" polyTbl, lookupExactSymbol "py-strict-helper" polyTbl, lookupExactSymbol "gostrict" polyTbl) of
       (Just _, Just _, Just _) -> True
       _                        -> False)

  -- End-to-end project discovery + analysis integration test on examples/clean_spec.md
  ctxRes <- discoverProjectContext (Just "examples/mock_repo") (Just "examples/strict.toml") "examples/clean_spec.md"
  cleanTxt <- TE.decodeUtf8With lenientDecode <$> BS.readFile "examples/clean_spec.md"
  let cleanRep = case ctxRes of
        Right (_, cfg, tbl) ->
          analyzeDocument (defaultPipelineConfig { pcStrictConfig = cfg }) tbl "examples/clean_spec.md" cleanTxt
        Left err -> error (T.unpack err)
      cleanErrs = [ d | d <- frDiagnostics cleanRep, diagSeverity d == SevError ]
  unless (null cleanErrs) $ do
    putStrLn "  [DEBUG] examples/clean_spec.md errors:"
    TIO.putStrLn (renderDiagnostics (defaultRenderOptions { roUseColor = False }) cleanTxt cleanErrs)
  assert "End-to-end project context and analysis on examples/clean_spec.md yields 0 errors"
    (null cleanErrs && frSymbolCount cleanRep > 0 && not ("E000" `isInfixOf` show (map diagCode (frDiagnostics cleanRep))))

  putStrLn "All STRICT formal type-system and multi-algorithm assertions passed!"
  exitSuccess
