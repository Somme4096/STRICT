module Main (main) where

import Control.Monad (unless)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Env.Harvester
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Pipeline
import Strict.Semantics.Sort
import Strict.Structure.SectionTree
import Strict.Syntax.ChartNF
import Strict.Syntax.ShiftReduce
import Strict.Types.Span
import System.Exit (exitFailure, exitSuccess)

mockRepoSymbols :: SymbolTable
mockRepoSymbols =
  foldr insertSymbol emptySymbolTable
    [ SymbolEntry (SymbolId "HttpRouter")   Endpoint  ["Http", "Router"]   (OriginSourceCode "src/Router.hs")
    , SymbolEntry (SymbolId "UserEndpoint") Endpoint  ["User", "Endpoint"] (OriginSourceCode "src/Api.hs")
    , SymbolEntry (SymbolId "RingBuffer")   Container ["Ring", "Buffer"]   (OriginSourceCode "src/Buffer.hs")
    , SymbolEntry (SymbolId "ErrNotFound")  Fault     ["Err", "Not", "Found"] (OriginSourceCode "src/Error.hs")
    , SymbolEntry (SymbolId "PayloadCodec") Component ["Payload", "Codec"] (OriginSourceCode "src/Codec.hs")
    ]

lintCodes :: Text -> [LintCode]
lintCodes doc =
  map diagCode $ frDiagnostics $
    analyzeDocument defaultPipelineConfig mockRepoSymbols "test.md" doc

assert :: String -> Bool -> IO ()
assert label cond = do
  if cond
    then putStrLn $ "  [PASS] " <> label
    else do
      putStrLn $ "  [FAIL] " <> label
      exitFailure

main :: IO ()
main = do
  putStrLn "=== STRICT Formal Type & Discourse Test Suite ==="

  -- 1. Pillar 1: Closed-world Terminology & Dynamic Alias Binding
  let unboundDoc = "## Routing\nThe gateway receives incoming requests."
  assert "E001 fires on unbound architectural metaphor 'gateway'"
    (E001_UnboundMetaphor `elem` lintCodes unboundDoc)

  let groundedDoc = "## Routing\n`HttpRouter` receives incoming requests."
  assert "E001 absent when grounded identifier `HttpRouter` is used"
    (E001_UnboundMetaphor `notElem` lintCodes groundedDoc)

  let boundAliasDoc =
        "## Routing\n`HttpRouter`, hereafter the gateway, receives incoming requests. The gateway validates payloads."
  assert "Appositive binding frame licenses subsequent 'gateway' in \\Delta_def"
    (E001_UnboundMetaphor `notElem` lintCodes boundAliasDoc)

  -- 2. Pillar 2: Selectional Sorts, Coercion, and Evaluative Coeffects
  let clashDoc = "## Types\n`PayloadCodec` parses the asynchronous integer."
  assert "E003 fires on selectional sort clash 'asynchronous integer' (Data </: Eventuality)"
    (E003_SelectionalClash `elem` lintCodes clashDoc)

  let unwitnessedEvalDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests."
  assert "E004 fires on unwitnessed speaker-oriented evaluative 'gracefully'"
    (E004_UnwitnessedEvaluative `elem` lintCodes unwitnessedEvalDoc)

  let witnessedQuantDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests within 5ms."
  assert "Quantitative measure witness 'within 5ms' discharges evaluative obligation"
    (E004_UnwitnessedEvaluative `notElem` lintCodes witnessedQuantDoc)

  let witnessedMechDoc = "## Routing\n`HttpRouter` gracefully handles packets by retrying requests."
  assert "Mechanistic 'by retrying...' adjunct discharges evaluative obligation"
    (E004_UnwitnessedEvaluative `notElem` lintCodes witnessedMechDoc)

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
  assert "E014 fires on genuine V-vs-N PP attachment ambiguity ('validates [the request] [with the token]')"
    (E014_StructuralAmbiguity `elem` lintCodes ppAmbigDoc)

  -- Compare Shift-Reduce vs CKY on standard sentences
  let srOut = parseSentenceShiftReduce mockRepoSymbols 16 multiModSent
  assert "Beam-16 Shift-Reduce agrees with CKY NF on canonical logical form"
    (sroPrimaryLF srOut == poPrimaryLF nfOut)

  -- 4. Pillar 3: Paratactic Antithesis, QUD Negation Licensing, Anaphora, Vacuous Conditionals
  let paratacticSlop = "## Overview\n`HttpRouter` accepts JSON.\nI do this. I don't do this."
  assert "E009 catches classic paratactic antithesis 'I do this. I don't do this.'"
    (E009_ParatacticAntithesis `elem` lintCodes paratacticSlop)

  let hypotacticClean = "## Overview\n`HttpRouter` accepts JSON, whereas `PayloadCodec` does not accept XML."
  assert "Hypotactic 'whereas' contrastive coordinator licenses polarity flip without E009"
    (E009_ParatacticAntithesis `notElem` lintCodes hypotacticClean)

  let unlicensedNeg = "## Overview\n`HttpRouter` routes incoming packets. `PayloadCodec` does not support XML."
  assert "E008 catches out-of-the-blue negation absent from active QUD"
    (E008_UnlicensedNegation `elem` lintCodes unlicensedNeg)

  let licensedNegHeading = "## Limitations\n`PayloadCodec` does not support XML."
  assert "Negative-specification heading '## Limitations' licenses negative assertions in QUD"
    (E008_UnlicensedNegation `notElem` lintCodes licensedNegHeading)

  let broadThisDoc = "## Routing\n`HttpRouter` sends the payload to `PayloadCodec`. This ensures validity."
  assert "E006 catches bare discourse-deictic 'This ensures...' over multi-entity frontier"
    (E006_BroadDemonstrative `elem` lintCodes broadThisDoc)

  let vacuousCondDoc = "## Validation\nIf you enter the nonexistent name, there will be an error."
  assert "E012 catches vacuous precondition conditional ('If you enter the nonexistent name, there will be an error')"
    (E012_VacuousConditional `elem` lintCodes vacuousCondDoc)

  let specificCondDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrNotFound`."
  assert "Concrete Fault symbol `ErrNotFound` upgrades consequent to SpecificFault (no E012)"
    (E012_VacuousConditional `notElem` lintCodes specificCondDoc)

  -- 5. Pillar 4: Sibling Section Overlap & Imbalance (JaccardGini vs Referent-Sort JSD)
  let overlappingSectionsDoc = T.unlines
        [ "# Architecture"
        , "## Request Routing"
        , "`HttpRouter` validates incoming JSON payloads. `HttpRouter` dispatches requests."
        , "## Packet Routing"
        , "`HttpRouter` validates incoming JSON requests. `HttpRouter` dispatches payloads."
        ]
      cmp = compareAlgorithmsOnDoc mockRepoSymbols "overlap.md" overlappingSectionsDoc
  assert "Both Neo-Davidsonian Jaccard and Referent-Sort JSD detect redundant sibling sections (E015)"
    (E015_SiblingOverlap `elem` map diagCode (srDiagnostics (cmpJaccardGiniResult cmp))
     && E015_SiblingOverlap `elem` map diagCode (srDiagnostics (cmpSortalJSDResult cmp)))

  --Glossary TOML check
  let glossEntries = parseGlossaryToml "strict.toml" "[terms]\ngateway = \"Endpoint\"\n"
      tblWithGloss = foldr insertSymbol mockRepoSymbols glossEntries
      codesWithGloss = map diagCode $ frDiagnostics $
        analyzeDocument defaultPipelineConfig tblWithGloss "test.md" unboundDoc
  assert "Explicit declaration of `gateway` in `strict.toml` discharges E001"
    (not (E001_UnboundMetaphor `elem` codesWithGloss))

  -- 6. RST / Swalesian Genre-Typed README Hierarchy (H1 DocRoot + Lifecycle + Catalog + Paratext)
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
  assert "README H1 DocRoot + Lifecycle/Platform/Catalog/Paratext hierarchy emits zero false E015/E016"
    (E015_SiblingOverlap `notElem` readmeCodes && E016_SiblingImbalance `notElem` readmeCodes)

  -- 7. Tagless-Final CommonMark + GFM + Roothian Focus + Span Exactness
  let cmSpanDoc = "## Overview\nThe **robust** [gateway](https://example.com/a.b) receives requests."
      cmDiags   = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "cm.md" cmSpanDoc
      robustCols =
        [ (posLine (spanStart (diagSpan d)), posCol (spanStart (diagSpan d)), posCol (spanEnd (diagSpan d)))
        | d <- cmDiags
        , diagCode d == E004_UnwitnessedEvaluative
        ]
  assert "CommonMark innermost SourceRange latch pinpoints 'robust' inside '**robust**' at (2,7)-(2,13) with zero reverse mapping"
    (robustCols == [(2, 7, 13)])

  let cmStrikethroughDoc = "## Overview\n`HttpRouter` ~~seamlessly routes via the gateway~~ receives requests."
  assert "CommonMark strikethrough extension elides retracted `~~...~~` spans cleanly"
    (null (lintCodes cmStrikethroughDoc))

  let cmMathWitnessDoc = "## Overview\n`HttpRouter` *gracefully* rejects malformed requests within $< 5\\text{ms}$."
  assert "CommonMark TeX math extension (`$...$`) supplies quantitative witness discharging E004"
    (E004_UnwitnessedEvaluative `notElem` lintCodes cmMathWitnessDoc)

  let cmFocusBindDoc = "## Overview\n`HttpRouter`, the **gateway**, receives incoming requests. The gateway validates payloads."
  assert "Potts/Rooth [F]-marked appositive (`HttpRouter, the **gateway**,`) binds metaphor in \\Delta_def"
    (E001_UnboundMetaphor `notElem` lintCodes cmFocusBindDoc)

  let cmFocusNegDoc = "## Overview\n`HttpRouter` accepts JSON. `PayloadCodec` does not support *XML*."
  assert "Rooth (1992) contrastive focus (`*XML*`) licenses negation against sortal alternative JSON in C_f"
    (E008_UnlicensedNegation `notElem` lintCodes cmFocusNegDoc)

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
  assert "E000_EmptySignature rejects isolated Markdown when \\Gamma_ext = \\emptyset (no self-bootstrapping from `code`)"
    (emptySigCodes == [E000_EmptySignature])

  let autonymousCodeDoc = "## Routing\n`QuantumFluxCapacitor` routes incoming requests."
  assert "Well-formed object-language identifier `QuantumFluxCapacitor` is accepted as opaque Quinean AutonymousCode (no E001/E019)"
    (E001_UnboundMetaphor `notElem` lintCodes autonymousCodeDoc
     && E019_QuotationalAbuse `notElem` lintCodes autonymousCodeDoc)

  let fakeFaultWitnessDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrHallucinated`."
  assert "Ungrounded AutonymousCode `ErrHallucinated` still cannot forge WConcreteSymbol witness (E012 fires!)"
    (E012_VacuousConditional `elem` lintCodes fakeFaultWitnessDoc)

  let commentDecls =
        extractDecls ".hs" "-- data SecretGateway = SecretGateway"
        <> extractDecls ".rs" "// pub struct GhostOrchestrator;"
  assert "Source harvester strips comments so comment words never leak into \\Gamma_ext"
    (null commentDecls)

  let fakeMechDoc = "## Routing\n`HttpRouter` gracefully rejects payloads via magic."
  assert "Ungrounded OpenTerm ('via magic') cannot forge WMechanistic witness (E004 fires!)"
    (E004_UnwitnessedEvaluative `elem` lintCodes fakeMechDoc)

  -- 9. Asher (2011) Type Composition Logic (TCL) + Pustejovsky (1995) Generative Lexicon Animacy
  let dirHoldsDoc  = "## Storage\nA directory holds files."
      dirHoldsDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "anim.md" dirHoldsDoc
      dirPatches    = [ patchReplacement p | d <- dirHoldsDiags, diagCode d == E018_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E018 catches somatic 'A directory holds files' and projects Q_C(directory) => 'contains'"
    (E018_AnthropomorphicAnimacy `elem` map diagCode dirHoldsDiags
     && "contains" `elem` dirPatches)

  let varHoldsDoc   = "## Storage\nThe variable holds an integer."
      varHoldsDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "anim2.md" varHoldsDoc
      varPatches    = [ patchReplacement p | d <- varHoldsDiags, diagCode d == E018_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E018 projects Q_C(variable) => 'binds' on 'The variable holds an integer'"
    ("binds" `elem` varPatches)

  let lockHoldDoc = "## Concurrency\nThe thread holds the mutex."
  assert "GL/TCL lock-holding co-composition licenses 'The thread holds the mutex' without E018"
    (E018_AnthropomorphicAnimacy `notElem` lintCodes lockHoldDoc)

  let coCompLazyDoc = "## Execution\n`PayloadCodec` uses lazy evaluation."
  assert "GL/TCL lexicalized co-composition licenses 'lazy evaluation' without E018"
    (E018_AnthropomorphicAnimacy `notElem` lintCodes coCompLazyDoc)

  let badLazyDoc = "## Routing\nThe lazy router drops packets."
  assert "Uncoercible somatic modifier 'lazy router' fails TCL presupposition (E018)"
    (E018_AnthropomorphicAnimacy `elem` lintCodes badLazyDoc)

  let advPercolateDoc = "## Routing\n`HttpRouter` eagerly rejects malformed payloads."
  assert "TCL lambda-presupposition percolation catches psych adverb 'eagerly' against inanimate `HttpRouter` (E018)"
    (E018_AnthropomorphicAnimacy `elem` lintCodes advPercolateDoc)

  let sentientVerbDoc   = "## Routing\n`PayloadCodec` expects UTF-8 payloads."
      sentientVerbDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "psych.md" sentientVerbDoc
      sentientPatches   = [ patchReplacement p | d <- sentientVerbDiags, diagCode d == E018_AnthropomorphicAnimacy, p <- diagPatches d ]
  assert "E018 catches mental/volitional verb 'expects' on `PayloadCodec` and repairs to 'requires'"
    (E018_AnthropomorphicAnimacy `elem` map diagCode sentientVerbDiags
     && "requires" `elem` sentientPatches)

  let passiveSubjActionDoc = "## Storage\nThe directory validates incoming payloads."
  assert "Passive InanimatePassive container ('directory') cannot satisfy TeleoAutomaton verb 'validates' (E018)"
    (E018_AnthropomorphicAnimacy `elem` lintCodes passiveSubjActionDoc)

  -- 10. Inline Code Micro-Syntax Stratification & Dual-Register / Abstaining Suggestions
  let exprAndEnvDoc = T.unlines
        [ "## Configuration"
        , "- Configure `XXX_XXXX` and `PORT` in `Cargo.toml`."
        , "- `HttpRouter` gracefully rejects payloads with `n=15`."
        ]
  assert "Expressions (`n=15`), env vars (`XXX_XXXX`, `PORT`), and filenames (`Cargo.toml`) emit zero false E001, and `n=15` witnesses E004"
    (E001_UnboundMetaphor `notElem` lintCodes exprAndEnvDoc
     && E004_UnwitnessedEvaluative `notElem` lintCodes exprAndEnvDoc)

  let proseMetaDoc   = "## Routing\nA gateway receives incoming requests."
      proseMetaDiags = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "meta.md" proseMetaDoc
      prosePatches   = [ patchReplacement p | d <- proseMetaDiags, diagCode d == E001_UnboundMetaphor, p <- diagPatches d ]
  assert "Prose metaphor repair prioritizes plain-English hypernym ('An endpoint') with phonotactic article adjustment"
    (case prosePatches of ("An endpoint" : _) -> True; _ -> False)

  -- 11. Compositional Inline-Code Quotation & Code-Switching Calculus (E019: T-Quotation)
  let poplackSuffixDoc   = "## Routing\n`HttpRouter`s validate incoming payloads."
      poplackDiags       = frDiagnostics $ analyzeDocument defaultPipelineConfig mockRepoSymbols "poplack.md" poplackSuffixDoc
      poplackPatches     = [ patchReplacement p | d <- poplackDiags, diagCode d == E019_QuotationalAbuse, p <- diagPatches d ]
  assert "Poplack (1980) Free-Morpheme Constraint catches sub-lexical `` `HttpRouter`s `` (E019) and suggests analytic plural"
    (E019_QuotationalAbuse `elem` map diagCode poplackDiags
     && "`HttpRouter` instances" `elem` poplackPatches)

  let poplackCliticDoc = "## Routing\n`PayloadCodec`'s buffer stores bytes."
  assert "Poplack (1980) Free-Morpheme Constraint catches genitive clitic `` `PayloadCodec`'s `` (E019)"
    (E019_QuotationalAbuse `elem` lintCodes poplackCliticDoc)

  let potts2DUnwrapDoc   = "## Storage\nA `directory` `holds` `files` `seamlessly`."
      potts2DCodes       = lintCodes potts2DUnwrapDoc
  assert "Potts (2007) 2D unwrapping flags abusive backticks (E019) AND composes underlying E018 ('holds') + E004 ('seamlessly')!"
    (E019_QuotationalAbuse `elem` potts2DCodes
     && E018_AnthropomorphicAnimacy `elem` potts2DCodes
     && E004_UnwitnessedEvaluative `elem` potts2DCodes)

  let longobardiDetDoc   = "## Routing\nThe `server` sends a `response` to the `user`."
      longobardiDiags    = [ d | d <- frDiagnostics (analyzeDocument defaultPipelineConfig mockRepoSymbols "det.md" longobardiDetDoc)
                           , diagCode d == E019_QuotationalAbuse ]
  assert "Longobardi (1994) D^0-selection catches all 3 vacuous common-noun code quotes (`server`, `response`, `user`)"
    (length longobardiDiags == 3)

  let metaphorLaunderDoc = "## Routing\nA `gateway` receives incoming requests."
      launderCodes       = lintCodes metaphorLaunderDoc
  assert "Metalinguistic metaphor laundering (`` A `gateway` ``) fires BOTH E019 (vacuous quote) and E001 (unbound metaphor)"
    (E019_QuotationalAbuse `elem` launderCodes
     && E001_UnboundMetaphor `elem` launderCodes)

  let legitPrenomDoc = "## Configuration\nThe `async` keyword and the `web` client configure `HttpRouter` on `desktop`."
  assert "Metalinguistic prenominals (the `async` keyword, the `web` client) and bare atoms (on `desktop`) emit zero E019"
    (E019_QuotationalAbuse `notElem` lintCodes legitPrenomDoc)

  let closeApposDoc = "## Credits\nExternal runtime `@deepseek-ai/dsh` supports `HttpRouter`."
  assert "Jackendoff (1984) Close Apposition (External runtime `@deepseek-ai/dsh`) preserves left head sort Component (no E003)"
    (E003_SelectionalClash `notElem` lintCodes closeApposDoc)

  let mlfSaturatedDoc =
        "## Architecture\n`HttpRouter` reads `MAX_CONNS` from `router.toml` via `--strict` into `RingBuffer` before calling `PayloadCodec` on `/v1/ingest`."
  assert "Myers-Scotton (1993) MLF saturation warns when >= 5 disjoint code islands fragment a conceptual prose clause (E019)"
    (E019_QuotationalAbuse `elem` lintCodes mlfSaturatedDoc)

  let mlfCoordinatedCleanDoc =
        "## Architecture\n`HttpRouter` supports `JSON`, `TOML`, `YAML`, `CSV`, `XML`, and `UTF8`."
  assert "Coordinated code enumeration in a single argument slot collapses into 1 EL archipelago (no false MLF E019)"
    (E019_QuotationalAbuse `notElem` lintCodes mlfCoordinatedCleanDoc)

  unless True exitFailure
  putStrLn "All STRICT formal type-system and multi-algorithm assertions passed!"
  exitSuccess
