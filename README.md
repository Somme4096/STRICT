# STRICT

***S**yntactic **T**ype-checker for **R**elational **I**nference, **C**ollocation, and **T**erminology*

`STRICT` is a deterministic, zero-neural static type-and-coeffect analyzer and discourse linter for technical English prose, implemented in Haskell (GHC 9.10 / GHC2021). It treats technical documentation as a formal language checked against a repository's closed-world symbol signature $\Gamma$ and a threaded Discourse Representation Structure (DRS) $\Delta$.

## In a nutshell

`STRICT` is a linter for technical English documentation. `STRICT` performs non-grammatical checks based on formal linguistic models to identify errors that standard grammar checkers cannot detect. 

`STRICT` is primarily designed to counter semantic defects in LLM-generated text by requiring evidential witnesses for modifiers, enforcing animacy coherence and checking code-documentation consistency.

```console
$ strict check --repo examples/mock_repo examples/ai_slop_spec.md

examples/ai_slop_spec.md:16:1: error[E401: vacuous-conditional] Vacuous precondition-failure conditional (\Delta I = 0 bits over lexical presupposition)
  |- Rule: T-StalnakerInf (Non-Zero Presuppositional Gain)  [Stalnaker (1978) Informativeness & Fault Subsumption (T-StalnakerInf)]
     |
  16 | If you enter the nonexistent name, there will be an error.
     | ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  = note: Antecedent ("you enter the nonexistent name" : PrecondViolation) paired with unrefined consequent ("there will be an error" : GenericFault_\top) merely restates the default partial-function presupposition \neg Precond(x) \Rightarrow Fault_\top without specifying an error constructor in \Gamma, status code, or fallback state.
  = fix:  Elide zero-information conditional sentence (delete span)
  = fix:  Refine GenericFault_\top to grounded fault symbol  =>  If you enter the nonexistent name, returns `ErrInvalidSchema`

examples/ai_slop_spec.md:17:33: error[E201: unbound-metaphor] Unbound architectural metaphor "pipeline" not in signature \Gamma_ext or \Delta_def
  |- Rule: T-Ground (Closed-World Signature)  [Dual-Register Metaphor Repair & Closed-World Signature (T-Ground)]
     |
  17 | The asynchronous integer enters the seamless pipeline.
     |                                 ^^^^^^^^^^^^^^^^^^^^^
  = note: Closed-world typing rule T-Ground rejects architectural metaphor "pipeline" (inferred sort: Process) when absent from `strict.toml` or prior appositive binding in \Delta_def. Plain-English hypernyms: "process", "queue".
  = fix:  Replace metaphor "pipeline" with plain-English technical noun "process"  =>  the process
  = fix:  Replace metaphor "pipeline" with plain-English technical noun "queue"  =>  the queue

examples/ai_slop_spec.md:26:13: error[E302: anthropomorphic-animacy] Animacy clash: predicate "holds" presupposes Somatic[+anim,+corporal], got "directory" : InanimatePassive[-anim,-exec]
  |- Rule: T-TCL-Animacy (Asher TCL Presupposition & GL Qualia)  [Asher TCL + Pustejovsky Qualia Projection (T-TCL-Animacy)]
     |
  26 | A directory holds files.
     |             ^^^^^
  = note: In Asher's (2011) TCL + Pustejovsky's (1995) Generative Lexicon, "holds" imposes presupposition \pi(x : Somatic[+anim,+corporal]) and admits no coercive functor from Container. Nominal qualia of "directory": Q_C = `contain`, Q_T = `organize`.
  = fix:  Project Constitutive (Q_C) qualia of "directory": replace "holds" with "contains"  =>  contains

examples/ai_slop_spec.md:28:23: error[E305: unlicensed-veridical] Unlicensed veridical modifier "real" on "checks" adds zero extensional restriction
  |- Rule: T-TCL-Veridical (Austin Trouser-Word, TCL Co-Composition & VERUM)  [Austin Trouser-Word, TCL Presupposition & GL Co-Composition (T-TCL-Veridical)]
     |
  28 | `HttpRouter` performs real checks.
     |                       ^^^^
  = note: By Austin's (1962) trouser-word principle, Partee (2010), and Del Pinal's (2015) Dual Content Semantics in Asher's (2011) TCL, nominal "check" (Q_F = Artifact) already denotes bona fide instances via its formal and constitutive qualia. Without a Pustejovsky (1995) co-composed technical sense (such as "real number" or "actual parameter") or an explicit privative contrast foil (such as "mock", "stub", or "virtual") in the sentence, "real" is vacuous validity emphasis.
  = fix:  Elide vacuous veridical modifier "real" (delete span)
```

## Formal Architecture

Every constituent and clause is checked under a static repository signature $\Gamma$ and a dynamic discourse state $\Delta$, emitting a commutative monoid of witness obligations $\mathcal{O}$ and evidential witnesses $\mathcal{W}$:

$$\Gamma ; \Delta \vdash e : C[\rho, \kappa] \;\mathbf{!}\; (\mathcal{O}, \mathcal{W}) \dashv \Delta'$$

### 0. Span-Exact CommonMark + GFM and Modal LaTeX Frontends (`Strict.Markdown.CommonMark`, `Strict.LaTeX.Parser`)
- Zero-remapping CommonMark span algebra: instantiates John MacFarlane's `commonmark` and `commonmark-extensions` typeclasses (`IsInline`, `IsBlock`, `HasPipeTable`, `HasStrikethrough`, `HasMath`, `HasTaskList`, `HasAlerts`) directly over an innermost-latched `SourceRange` stream, with no intermediate string stripping and no inverse offset-mapping table.
- Zero-expansion modal `LaTeX` frontend (`.tex`, `.latex`): `Parser` scans verbatim commands (`\verb`, `\lstinline`, `\mintinline`), math regions, and `%` comments before brace balancing so source offsets remain exact for `--fix`. `Parser` also resolves section headings, grammatical citations (`\cite`, `\citet`), cross-references (`\ref`, `\cref`), out-of-band footnotes, inline suppression comments, and `[latex]` macro policies (`E104_OpaqueMacro`).
- Typographic pragmatics and compositional inline-code quotation (`Strict.Syntax.Quotation`, `E101_QuotationalAbuse`, `E103_CodeSwitchingSaturation`):
  - $\Gamma_{\text{ext}}$ is strictly exogenous, harvested exclusively from syntactic code declarations, polyglot build manifests such as `Cargo.toml`/`package.json`/`pyproject.toml`/`go.mod`/`*.cabal`, and `strict.toml`, rejecting empty signatures with `E000_EmptySignature`.
  - Well-formed object-language `` `code` `` mentions (identifiers, CLI flags, paths, expressions like `` `n=15` ``, and uppercase/underscored environment variables like `` `XXX_XXXX` ``) enter CCG as Quinean autonymous nominals ($\ulcorner s \urcorner : NP_\kappa \mid N_\kappa$), participating in Jackendoff (1984) Close Apposition (`External runtime \`@deepseek-ai/dsh\`` preserves left sortal head `runtime : Component`).
  - Syntactically or metalinguistically abusive inline `` `code` `` triggers `E101_QuotationalAbuse` (`T-Quotation`):
    1. Poplack (1980) Free-Morpheme Constraint: `Quotation` rejects code tokens attaching sub-lexical clitics or English suffixes across backtick delimiters (`` `HttpRouter`s ``, `` `PayloadCodec`'s ``).
    2. Quine (1940) Opacity and Potts (2007) Two-Dimensional Mixed Quotation: `Quotation` rejects backticked prose tokens (such as active Matrix-Language verbs, modals, adpositions, `-ly` adverbs, or evaluative and gradable modifiers in `` `directory` `holds` `files` `seamlessly` ``). `Quotation` emits their use-dimension $[\![ \alpha ]\!]^u$ into CCG so `E302` ("holds") and `E303` ("seamlessly") cannot be laundered via monospace.
    3. Longobardi (1994) $D^0$-Selection and Intra-Quotational Inflection: `Quotation` rejects determiner-bound plain-English code tokens (``"The `server` sends a `response`"``), intra-quotational English plural tokens (``"rejects `requests`"``), and backticked metaphor tokens (``"A `gateway`"``). `Quotation` accepts bare value atoms (``"on `web`"``) and metalinguistic prenominals (``"the `async` keyword"``).
    4. Myers-Scotton (1993) Matrix-Language Frame (MLF) Saturation (`E103_CodeSwitchingSaturation`, `T-Quote-MLF`): warns when $\ge 5$ disjoint (uncoordinated) Embedded-Language code islands and $\ge 35\%$ code-token density fragment a single conceptual or root prose clause of $\ge 8$ content tokens (thresholds configurable in `strict.toml`).
  - `*emph*` / `**strong**` project Rooth (1992) Focus ($F$-marking) (`[F]`), licensing contrastive negation against sortal alternatives in $C_f$ and Potts (2005) metalinguistic appositive alias binding (`` `HttpRouter`, the **gateway**, ``).
  - The parser accepts inline TeX `$math$` as quantitative and asymptotic witnesses for coeffect obligations. The parser also elides `~~strikethrough~~`, images, badges, and third-party `> blockQuote` attributions, while handling GitHub `> [!NOTE]`/`> [!WARNING]` alerts as authorial prose and `<!-- strict-disable* -->`/`<!-- strict-enable -->` HTML comments as inline suppression directives.

### 1. Sort-Refined Combinatory Categorial Grammar & Coercion (`Strict.Syntax.*`, `Strict.Semantics.Sort`)
- Directional categorial calculus: lexical supertags inhabit directional slash types $X /_\mu Y$ and $X \backslash_\mu Y$ (Steedman 2000) parameterized by Kamp-Partee / Kennedy modification modes $\mu \in \{\mathsf{Intersective}, \mathsf{SubsectiveGradable}, \mathsf{EvaluativeSpeaker}, \mathsf{EvidentialQuant}\}$ and ontological selectional restrictions $\kappa \in (\mathcal{K}, \sqsubseteq)$.
- Pustejovsky qualia subtyping and coercion: during argument application, the type-checker enforces lattice subsumption $\kappa_{\text{arg}} \sqsubseteq \kappa_{\text{req}}$. It admits licensed metonymic coercions ($\mathsf{Endpoint} \hookrightarrow \mathsf{Process}$, $\mathsf{Container} \hookrightarrow \mathsf{Component}$, $\mathsf{Protocol} \hookrightarrow \mathsf{Data}$, $\mathsf{Agent} \hookrightarrow \mathsf{Component}$) while rejecting ill-sorted clauses (`E301_SelectionalClash`).
- Asher (2011) Type Composition Logic (TCL) and Pustejovsky (1995) Qualia Repair (`Strict.Semantics.TCL`):
  - Stratifies animacy/effector grades into $\mathsf{InanimatePassive} < \mathsf{TeleoAutomaton} < \mathsf{Somatic} < \mathsf{Sentient}$, replacing naive global $\mathsf{Component} \hookrightarrow \mathsf{Agent}$ coercion with functor-local $\pi$-presupposition justification (`E302_AnthropomorphicAnimacy`).
  - Percolates subject-oriented psychological adverbial presuppositions ($\pi(\text{subj} : \mathsf{Sentient})$) up the $(S \backslash NP)/(S \backslash NP)$ spine, licenses established computational idioms via bidirectional GL Co-Composition (`lazy evaluation`, `thread holds mutex`), and synthesizes inflected repairs by projecting the subject's Constitutive ($Q_C$) and Telic ($Q_T$) qualia (e.g., `directory holds files` $\xrightarrow{Q_C}$ `directory contains files`, `variable holds int` $\xrightarrow{Q_C}$ `variable binds int`, `PayloadCodec expects UTF-8` $\to$ `PayloadCodec requires UTF-8`).
  - `STRICT` enforces veridicality rules (`E305_UnlicensedVeridical`, `T-TCL-Veridical`, Austin 1962, Partee 2010, Del Pinal 2015, Romero & Han 2004). `STRICT` rejects vacuous validity modifiers ("real", "actual", "genuine", "really", "actually") unless licensed by GL Co-Composition (`real number`, `real time`, `actual parameter`) or a privative foil ("mock", "stub", "virtual"). <!-- strict-disable-line E305 -- intentional quoted bad-prose examples -->
- Chierchia (1998) bare-argument type-shifting and imperative root closure: modified plural and mass nominal bars ($N_{\text{pl/mass}}$) undergo controlled non-lexical kind/existential type-lifting to argumental $NP$s without inducing unary cycles, while root-level base-form verb phrases ($S \backslash NP$) lift to imperative clauses $S$ with a covert addressee $\mathsf{pro}_{\text{caller}} : \mathsf{Agent}$ (`T-Imp`).
- Graded coeffect discharge: speaker-oriented evaluative modifiers ("robust", "seamless", "gracefully", Sassoon 2013) emit `NeedEvaluativeWitness` obligations discharged at the governing $S$ clause by a commensurable bound (`within 5ms`, `O(1)`) or grounded mechanism (`by retrying requests`, `via RingBuffer`), else failing with `E303_UnwitnessedEvaluative`. Relative gradable modifiers ("fast", "compact", "lightweight", Kennedy & McNally 2005, Kennedy 2007) require dimension- and polarity-typed witnesses (Kennedy 1994, 1996) for `NeedMeasureWitness` obligations, else failing with `E304_UnmeasuredGradable`.

### 2. Competing Syntactic Parsers (`ChartNF` vs `ShiftReduce`)
- `ChartNF` (`Strict.Syntax.ChartNF`, Eisner 1996 Normal-Form CKY Chart Parser) eliminates Catalan-number spurious categorial ambiguity by blocking left-nested forward composition chains (`RFC` on left daughters of `RFA`/`RFC`) and symmetric right-nested backward chains (`RBC` on right daughters of `RBA`/`RBC`), followed by $\alpha$-equivalence quotienting over neo-Davidsonian `SemSig` logical forms. `ChartNF` emits `E102_StructuralAmbiguity` exclusively when multiple non-isomorphic attachment readings survive selectional filtering. `ChartNF` also handles unparsed fragments via maximal-projection chunk recovery so coeffect and terminology analyzers still verify sub-constituent clauses.
- `ShiftReduce` (`Strict.Syntax.ShiftReduce`, Agenda-Driven Shift-Reduce Categorial Parser) provides an alternative parser to `ChartNF`, supporting deterministic greedy execution (`beam = 1`) and bounded beam search (`beam = 16`) with LR(1) lookahead scoring and shift-reduce / reduce-reduce conflict telemetry.

### 3. Competing Discourse & Pragmatic Models (`CenteringQUD` vs `EntityGrid`)
- `Strict.Discourse.CenteringQUD` (Dynamic DRT + Centering Theory + Roberts QUD Stack):
  - Enforces closed-world terminology and endophoric binding across sections, flagging unbound architectural metaphors (`E201_UnboundMetaphor`, with dual-register plain-English hypernym and $\Gamma_{\text{ext}}$ symbol repair), silent synonym drift (`E202_AliasCollision`), and dangling pronouns or bare demonstratives over empty frontiers (`E203_DanglingAnaphor`).
  - Tracks ranked Forward-Looking Centers $C_f(U_i)$ ($\mathsf{Subj} \prec \mathsf{Obj} \prec \mathsf{Oblique}$), Preferred Center $C_p(U_i)$, and Backward-Looking Center $C_b(U_i)$ across Grosz & Sidner (1986) discourse segments (`Continue`, `Retain`, `SmoothShift`, `RoughShift`, `NullCb` $\to$ `E405_RoughShift`).
  - Enforces King (2001) Complex vs. Bare Demonstrative Resolution, rejecting bare discourse-deictic `"this"`/`"that"` over multi-entity frontiers (`E204_BroadDemonstrative`) while permitting sortally restricted complex demonstratives (`"this router"`).
  - Enforces Horn (1989) / Roberts (1996) Asymmetrical QUD Negation Licensing: negative polarity clauses $\neg P(x)$ require $?P \in \Delta_{\text{qud}}$, Roothian focus against a same-sort alternative in $C_f$, a contrastive/exceptive SDRT relation, or a negative-specification section heading (`Limitations`, `Non-Goals`), flagging `E404_UnlicensedNegation` and paratactic polarity flips (`E403_ParatacticAntithesis`).
- `Strict.Discourse.EntityGrid` (Barzilay & Lapata 2008 Entity Grid): constructs the $m \times |\mathcal{E}|$ grammatical-role matrix over $\{\mathsf{S}, \mathsf{O}, \mathsf{X}, \mathsf{-}\}$, computing bigram role-transition probabilities and segment-local entity continuity $\Phi_{\text{EG}}$ (`E406_EntityGridIncoherence`).
- `Informativeness` (`Strict.Pragmatics.Informativeness`, Stalnakerian Informativeness) rejects zero-bit precondition-failure clauses $\mathsf{PrecondViolation} \Rightarrow \mathsf{GenericFault}_\top$ (`E401_VacuousConditional`) and analytic cognate agent-verb pleonastic predicates (`E402_PleonasticPredication`).

### 4. Genre- & RST-Typed Section Partitioning (`Strict.Structure.SectionTree`)
- `SectionTree` models typed discourse modules (Mann & Thompson 1988 RST, Swales 1990 Genre Moves, Genette 1997 Paratext):
  - `RoleDocRoot` (`H1` document title) acts as a dependent module header $\Pi (x_{\text{doc}} : \text{Topic}).\, \text{Record}\{\dots\}$ binding global document topics $T_{\text{global}}$. `SectionTree` projects those global topics out of descendant topical distributions rather than treating them as overlapping local claims.
  - `RoleLifecycle` and `RolePlatformFiber` handle coalgebraic state transitions (`StageInit`, `StageExec`, `StageConfig`, `StageMutate`, `StageTeardown`) and dependent target fibers (`CLI`, `Desktop`, `Web`, `Mobile`, OS/package-manager targets) parameterized over shared binaries and scripts. `RoleLifecycle` and `RolePlatformFiber` also support dual lifecycle operations (`Install` vs `Update` vs `Uninstall`) without strict peer overlap unless predicate-theme claims heavily duplicate.
  - `RoleCatalog` (`Plugins`, `Documentation`, `API`, `Commands`) and `RoleParatext` (`License`, `Credits`, `Contributing`, `Changelog`, `Security`) exempt enumerative directories and administrative paratext from coproduct orthogonality (`E501_SiblingOverlap`), propositional skew (`E502_SiblingImbalance`), and propositional dilution (`E503_PropositionalDilution`).
  - `RoleConceptual` enforces orthogonal coproduct partitioning across conceptual co-peer sections via two competing metrics, Neo-Davidsonian Eventuality Jaccard + Gini Skew (`jaccard-gini`) vs Jeffreys-Smoothed Lexicalized Eventuality JSD + Normalized Shannon Evenness (`jsd`). It also enforces Gricean propositional-to-token density rules (`E503_PropositionalDilution`) on non-exempt sections.

---

## Installation

```bash
# Install with mise
mise use -g github:Somme4096/STRICT

# or

# Install prebuilt binary (Linux x86_64 or macOS arm64)
curl -fsSL https://github.com/Somme4096/STRICT/releases/latest/download/strict-v0.9.17-x86_64-unknown-linux-gnu.tar.gz \
  | tar -xz -C ~/.local/bin strict

# or

# Build and install from source with Cabal (GHC >= 9.10)
cabal update
cabal install exe:strict --enable-optimization=2
```

## Usage

```bash
# Create strict.toml and check Markdown and LaTeX (.tex) files against the repository signature
strict init
strict check --repo . README.md docs/ paper.tex

# Emit single-line diagnostics without tooltips or source-snippet location marks
strict check --format compact docs/

# Omit note and fix tooltips while keeping source spans, or disable ANSI color
strict check --brief --no-color docs/

# Preview or apply safe deterministic AST rewrites
strict check --fix-dry-run docs/
strict check --fix docs/

# Customize rule enforcement levels, profiles, and selectors
strict check --profile strict --deny-warnings docs/
strict check --select E3xx --forbid E305 --allow E502 docs/

# Emit structured JSON, SARIF 2.1.0, or GitHub Actions annotations, or read stdin
strict check --format json docs/
strict check --format sarif docs/ > strict.sarif
strict check --format github docs/
cat spec.md | strict check --repo . --stdin --stdin-filename spec.md

# Inspect the rule catalog, formal literature explanations, and harvested symbols
strict rules
strict explain E305
strict harvest --repo .
```

## Development

```bash
# Install toolchain (ghcup, hk, hlint, fourmolu, cabal-gild) and git hooks
mise install
mise run install-hooks

# Build library, CLI executable, and test suite
mise run build

# Run HLint and the formal verification suite via hk
hk check --all

# Compare competing parsers, discourse trackers, and section metrics
cabal run strict -- compare --repo examples/mock_repo examples/ai_slop_spec.md

# Dump CCG supertags, SemSig logical forms, Centering/QUD traces, and Entity Grids
cabal run strict -- dump-types --repo examples/mock_repo examples/ai_slop_spec.md
```

## References

See [`bibliography.bib`](bibliography.bib).

## License

MIT
