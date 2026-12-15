{-# LANGUAGE NamedFieldPuns #-}

-- | Rule catalog listing (`strict rules`) and detailed formal explanations
-- (`strict explain <CODE|SLUG>`).
module Strict.Diagnostics.Explain
  ( RuleDoc (..)
  , pillarBandInfo
  , ruleDetails
  , renderRulesTable
  , renderRuleExplanation
  ) where

import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (RulePolicy, effectiveLintLevel, renderLintLevel)
import Strict.Types.Span

-- | Structured documentation payload for a single lint rule.
data RuleDoc = RuleDoc
  { rdRationale      :: !Text
  , rdFailingExample :: !Text
  , rdPassingExample :: !Text
  }
  deriving stock (Eq, Show)

-- | Map each architectural 'Pillar' to its canonical band tag and section title.
pillarBandInfo :: Pillar -> (Text, Text)
pillarBandInfo = \case
  PillarEnvironment -> ("E0xx", "Environment & Signature Axioms")
  PillarSyntax      -> ("E1xx", "Surface Syntax, Quotation & CCG Parsing")
  PillarTerminology -> ("E2xx", "Closed-World Terminology & Reference")
  PillarCollocation -> ("E3xx", "Sort Lattice, TCL Animacy, Veridicality & Coeffects")
  PillarRelational  -> ("E4xx", "Clause Pragmatics & Local Discourse Coherence")
  PillarStructure   -> ("E5xx", "Document-Tree Macro-Structure & Metrics")

-- | Render a formatted table of all STRICT diagnostic rules ordered by
-- architectural immutability band (`E0xx`..`E5xx`) and active enforcement level.
renderRulesTable :: RulePolicy -> Text
renderRulesTable rp =
  T.unlines $
    [ "STRICT Diagnostic Rules (ordered from immutable axioms to statistical heuristics)"
    , ""
    , T.justifyLeft 6 ' ' "Code"
      <> T.justifyLeft 28 ' ' "Slug"
      <> T.justifyLeft 8 ' ' "Level"
      <> T.justifyLeft 11 ' ' "Stability"
      <> T.justifyLeft 13 ' ' "Pillar"
      <> "Formal Rule"
    , T.replicate 100 "-"
    ]
    <> concatMap renderBand [minBound .. maxBound :: Pillar]
  where
    renderBand :: Pillar -> [Text]
    renderBand pil =
      let (bandCode, bandTitle) = pillarBandInfo pil
          rules = [c | c <- allLintCodes, lintPillar c == pil]
      in [ ""
         , "# " <> bandCode <> " -- " <> bandTitle
         ]
         <> [ T.justifyLeft 6 ' ' (lintCodeTag c)
              <> T.justifyLeft 28 ' ' (lintCodeSlug c)
              <> T.justifyLeft 8 ' ' (renderLintLevel (effectiveLintLevel rp c))
              <> T.justifyLeft 11 ' ' (stabilityName (lintStability c))
              <> T.justifyLeft 13 ' ' (pillarName (lintPillar c))
              <> lintFormalRule c
            | c <- rules
            ]

-- | Render detailed formal documentation for a rule code, slug, or band.
renderRuleExplanation :: Text -> Either LintSelectorError Text
renderRuleExplanation query = do
  codes <- parseLintSelector query
  pure $
    T.intercalate
      ("\n" <> T.replicate 78 "=" <> "\n\n")
      (map renderOne (NE.toList codes))

renderOne :: LintCode -> Text
renderOne c =
  let RuleDoc { rdRationale, rdFailingExample, rdPassingExample } = ruleDetails c
      sevStr = case lintDefaultSeverity c of
        SevError   -> "error"
        SevWarning -> "warning"
        SevInfo    -> "info"
  in T.unlines
       [ lintCodeTag c <> " (" <> lintCodeSlug c <> ")"
       , "  Band      : " <> lintBand c <> " (" <> pillarName (lintPillar c) <> ")"
       , "  Stability : " <> stabilityName (lintStability c) <> "  |  Default level: " <> sevStr
       , "  Rule      : " <> lintFormalRule c
       , "  Literature: " <> lintCitation c
       , ""
       , "Rationale:"
       , "  " <> rdRationale
       , ""
       , "Failing example:"
       , "  " <> rdFailingExample
       , ""
       , "Passing example:"
       , "  " <> rdPassingExample
       , ""
       , "Configuration & Suppression:"
       , "  strict.toml : [rules] " <> lintCodeTag c <> " = \"allow\"   # or \"warn\" | \"deny\" | \"forbid\""
       , "  Inline      : <!-- strict-disable-next-line " <> lintCodeTag c <> " -- reason -->"
       ]

-- | Formal rationale and canonical examples for each STRICT 'LintCode'.
ruleDetails :: LintCode -> RuleDoc
ruleDetails = \case
  E000_EmptySignature ->
    RuleDoc
      { rdRationale =
          "STRICT refuses to type-check documentation without an exogenous symbol signature \\Gamma_ext harvested from source code, manifests, or `strict.toml`. Inline Markdown `code` spans can never self-declare valid repository symbols."
      , rdFailingExample =
          "strict check isolated.md   # when no source declarations or strict.toml exist"
      , rdPassingExample =
          "strict init && strict check --repo . docs/spec.md"
      }
  E101_QuotationalAbuse ->
    RuleDoc
      { rdRationale =
          "Enforces Quinean opacity, Poplack's Free-Morpheme Constraint (no suffixing English `-s`/`'s` onto backticked identifiers), Potts 2D mixed quotation (no wrapping matrix verbs/adverbs/adjectives in backticks), Longobardi D^0 selection (`the \\`server\\``), and Heim-Percus antipresupposition."
      , rdFailingExample =
          "The `server` `sends` `responses` to `HttpRouter`s."
      , rdPassingExample =
          "The server sends responses to `HttpRouter` instances."
      }
  E102_StructuralAmbiguity ->
    RuleDoc
      { rdRationale =
          "Fires after Eisner (1996) normal-form pruning and SemSig alpha-quotienting when multiple genuinely non-isomorphic syntactic attachment trees (such as V-vs-N PP attachment) survive selectional sort checking."
      , rdFailingExample =
          "`HttpRouter` validates the request with the token."
      , rdPassingExample =
          "Using the token, `HttpRouter` validates the request."
      }
  E103_CodeSwitchingSaturation ->
    RuleDoc
      { rdRationale =
          "Implements Myers-Scotton's (1993) Matrix-Language Frame constraint for conceptual prose: warns when >= 5 disjoint (uncoordinated) inline `code` islands exceed 35% of tokens and fragment the English clause."
      , rdFailingExample =
          "`HttpRouter` reads `MAX_CONNS` from `router.toml` via `--strict` into `RingBuffer` before calling `PayloadCodec`."
      , rdPassingExample =
          "Move dense configuration sequences into a fenced TOML/code block or table."
      }
  E104_OpaqueMacro ->
    RuleDoc
      { rdRationale =
          "Enforces closed-world LaTeX macro interpretation (T-MacroClosed): user macros and custom environments absent from built-in LaTeX primitives and undeclared under `[latex]` in `strict.toml` lack compositional semantics. STRICT treats an undeclared macro as an opaque nominal atom for CCG parsing and emits an info notice prompting explicit `[latex]` classification."
      , rdFailingExample =
          "\\sysname{} validates payloads.   # when `sysname` is absent from `[latex]` in strict.toml"
      , rdPassingExample =
          "[latex] nominal_macros = [\"sysname\"]   # or code_macros, focus_macros, prose_macros, ignore_macros"
      }
  E201_UnboundMetaphor ->
    RuleDoc
      { rdRationale =
          "Enforces closed-world terminology (T-Ground): architectural metaphors (`gateway`, `orchestrator`, `pipeline`) or `[lexicon] deny_terms` not grounded in \\Gamma_ext, `strict.toml`, or an appositive definition in \\Delta_def are rejected with plain-English hypernym repairs."
      , rdFailingExample =
          "The gateway receives incoming requests."
      , rdPassingExample =
          "`HttpRouter`, hereafter the gateway, receives incoming requests. (Or: The endpoint receives incoming requests.)"
      }
  E202_AliasCollision ->
    RuleDoc
      { rdRationale =
          "Enforces bijective referent lexicalization within a section: once a grounded symbol in \\Gamma_ext is lexicalized with one common noun, silently switching to a different unquoted synonym triggers drift warnings."
      , rdFailingExample =
          "`HttpRouter` routes requests. Later, the handler drops packets (both mapping to `HttpRouter`)."
      , rdPassingExample =
          "Refer to `HttpRouter` consistently by symbol or bound alias."
      }
  E203_DanglingAnaphor ->
    RuleDoc
      { rdRationale =
          "Requires every bare demonstrative (`This`, `That`) or pronoun (`it`, `they`) to find a non-empty accessible antecedent in the local Centering frontier C_f(U_{i-1})."
      , rdFailingExample =
          "## Routing\\nThis ensures validity."
      , rdPassingExample =
          "## Routing\\n`HttpRouter` validates payloads. This validation ensures schema compliance."
      }
  E204_BroadDemonstrative ->
    RuleDoc
      { rdRationale =
          "Follows King (2001): rejects bare discourse-deictic demonstratives (`This`, `That`) whenever C_f(U_{i-1}) exposes 2+ candidate referents plus the prior eventuality, requiring a sortally restricted complex demonstrative (`this router`)."
      , rdFailingExample =
          "`HttpRouter` sends the payload to `PayloadCodec`. This ensures validity."
      , rdPassingExample =
          "`HttpRouter` sends the payload to `PayloadCodec`. This codec ensures validity."
      }
  E301_SelectionalClash ->
    RuleDoc
      { rdRationale =
          "Verifies Pustejovsky-style ontological sort subsumption \\kappa_{arg} \\sqsubseteq \\kappa_{req} (and licensed qualia coercions) across modifiers and verb theta-roles."
      , rdFailingExample =
          "`PayloadCodec` parses the asynchronous integer."
      , rdPassingExample =
          "`PayloadCodec` parses the incoming integer."
      }
  E302_AnthropomorphicAnimacy ->
    RuleDoc
      { rdRationale =
          "Implements Asher's (2011) Type Composition Logic + Pustejovsky's (1995) Qualia Structure: stratifies animacy (`InanimatePassive < TeleoAutomaton < Somatic < Sentient`), catches psychological adverbs via lambda-percolation, licenses GL co-composition (`thread holds mutex`, `lazy evaluation`), and projects Q_C/Q_T repairs."
      , rdFailingExample =
          "A directory holds files. (`HttpRouter` eagerly rejects payloads.)"
      , rdPassingExample =
          "A directory contains files. (`HttpRouter` strictly rejects payloads.)"
      }
  E303_UnwitnessedEvaluative ->
    RuleDoc
      { rdRationale =
          "Treats speaker-oriented promotional modifiers (`robust`, `seamless`, `gracefully`) as multidimensional graded coeffects (Sassoon 2013) requiring a commensurable quantitative bound (Andrew Kennedy 1994, 1996), non-exponential asymptotic bound, or grounded mechanistic adjunct (`by retrying requests`, `via `RingBuffer``) scoped to the same target in the minimal governing S projection."
      , rdFailingExample =
          "`HttpRouter` gracefully rejects malformed requests within 12km."
      , rdPassingExample =
          "`HttpRouter` gracefully rejects malformed requests within 5ms."
      }
  E304_UnmeasuredGradable ->
    RuleDoc
      { rdRationale =
          "Follows Kennedy & McNally (2005), Kennedy (2007), Sassoon (2010, 2019), and Andrew Kennedy (1994, 1996) on relative gradable predicates (`fast`, `lightweight`, `compact`, `scalable`): rejects unmeasured claims as well as witnesses with the wrong dimension (`12km` or `64 bytes` for `fast`), nominal scale (`404`), inverted bound polarity (`> 10s` or `O(2^n)` for `fast`), or mismatched target entity."
      , rdFailingExample =
          "The 12km fast router processes packets."
      , rdPassingExample =
          "The fast router processes packets within 5ms (or in O(1) time)."
      }
  E305_UnlicensedVeridical ->
    RuleDoc
      { rdRationale =
          "Implements Austin's (1962) trouser-word principle, Partee (2010), Del Pinal's (2015) Dual Content Semantics, Asher's (2011) TCL, Pustejovsky's (1995) GL Co-Composition, and Romero & Han's (2004) epistemic VERUM operator. Rejects vacuous validity modifiers (`real`, `actual`, `genuine`, `authentic`, `legitimate`, `real-world`, `bona fide`) unless licensed by a GL co-composed technical sense (`real number`, `real time`, `actual parameter`) or an explicit privative contrast foil (`mock`, `stub`, `virtual`, `simulated`) in the sentence, and rejects pleonastic VERUM intensifiers (`really`, `actually`, `truly`, `literally`)."
      , rdFailingExample =
          "`HttpRouter` performs real checks on a real symbol in your actual repository."
      , rdPassingExample =
          "`HttpRouter` performs checks on a symbol in your repository. (Or: Unlike a mock token, `HttpRouter` accepts a real token.)"
      }
  E401_VacuousConditional ->
    RuleDoc
      { rdRationale =
          "Applies Stalnakerian informativeness (T-StalnakerInf): `If PrecondViolation, GenericFault_\\top` adds 0 bits over a partial function's default presupposition unless the consequent names a grounded `Fault` symbol, HTTP status, or recovery transition."
      , rdFailingExample =
          "If you enter the nonexistent name, there will be an error."
      , rdPassingExample =
          "If you enter a nonexistent name, `HttpRouter` raises `ErrNotFound`."
      }
  E402_PleonasticPredication ->
    RuleDoc
      { rdRationale =
          "Catches analytic cognate agent-verb tautologies (`The validator validates inputs`) lacking any synthetic oblique, quantitative, or grounded theme payload."
      , rdFailingExample =
          "The validator validates inputs."
      , rdPassingExample =
          "The validator checks inputs against JSON Schema within 2ms."
      }
  E403_ParatacticAntithesis ->
    RuleDoc
      { rdRationale =
          "Applies SDRT + Centering polarity sequencing: adjacent independent sentences sharing their subject center with flipped polarity (`P(x). not P(x).`) under covert parataxis must be fused with a hypotactic/contrastive connective (`whereas`, `but`, `except`)."
      , rdFailingExample =
          "I do this. I don't do this."
      , rdPassingExample =
          "`HttpRouter` accepts JSON, whereas `PayloadCodec` does not accept XML."
      }
  E404_UnlicensedNegation ->
    RuleDoc
      { rdRationale =
          "Enforces Horn (1989) / Roberts (1996/2012) asymmetricalist negation licensing: negative assertions \\neg P(x) require ?P or its theme in \\Delta_qud, Roothian contrastive focus (`*XML*`), a contrastive connective, or a negative-specification heading (`## Limitations`)."
      , rdFailingExample =
          "## Overview\\n`HttpRouter` routes incoming packets. `PayloadCodec` does not support XML."
      , rdPassingExample =
          "## Limitations\\n`PayloadCodec` does not support XML."
      }
  E405_RoughShift ->
    RuleDoc
      { rdRationale =
          "Grosz, Joshi & Weinstein (1995) Centering heuristic: warns when consecutive sentences within the same discourse segment share zero entities (`C_b = \\bot`) without an explicit rhetorical transition marker."
      , rdFailingExample =
          "`HttpRouter` validates payloads. `RingBuffer` allocates bytes."
      , rdPassingExample =
          "`HttpRouter` validates payloads before storing them in `RingBuffer`."
      }
  E406_EntityGridIncoherence ->
    RuleDoc
      { rdRationale =
          "Barzilay & Lapata (2008) Entity-Grid heuristic: warns within contiguous prose paragraphs of >= 3 sentences when local S/O/X transition continuity falls below 0.15 with > 75% ephemeral single-mention entities."
      , rdFailingExample =
          "Three unrelated consecutive sentences each introduce distinct one-off subjects."
      , rdPassingExample =
          "Maintain salient grammatical centers across contiguous sentences in a paragraph."
      }
  E501_SiblingOverlap ->
    RuleDoc
      { rdRationale =
          "Genre- & RST-typed sibling partition check: warns when homogeneous `RoleConceptual` co-peer headings duplicate domain eventualities (high Neo-Davidsonian Jaccard / low lexicalized JSD) after projecting out global H1 topics."
      , rdFailingExample =
          "## Request Handling ... \\n## Packet Handling ... (with identical predications)"
      , rdPassingExample =
          "Merge redundant conceptual sections or differentiate them as Lifecycle/Platform stages."
      }
  E502_SiblingImbalance ->
    RuleDoc
      { rdRationale =
          "Measures propositional Gini skew and normalized Shannon evenness across homogeneous `RoleConceptual` siblings (exempting paratext like `License` and catalogs like `Plugins`)."
      , rdFailingExample =
          "One conceptual subsection has 20 assertions while its conceptual sibling has 1."
      , rdPassingExample =
          "Balance conceptual sub-branches or demote minor notes into an existing section."
      }
  E503_PropositionalDilution ->
    RuleDoc
      { rdRationale =
          "Gricean Quantity density check: warns when a non-paratext, non-catalog section of >= 40 tokens has fewer than 0.025 grounded assertions per token."
      , rdFailingExample =
          "A long conceptual paragraph consisting solely of unparsed boilerplate filler."
      , rdPassingExample =
          "Write concise, predicate-grounded assertions referencing concrete symbols and bounds."
      }
