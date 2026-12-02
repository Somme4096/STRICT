# STRICT

**Syntactic Type-checker for Relational Inference, Collocation, and Terminology**

`STRICT` is a deterministic, zero-neural static type-and-coeffect analyzer and discourse linter for technical English prose, implemented in Haskell (GHC 9.10 / GHC2021). It treats technical documentation as a formal language checked against a repository's closed-world symbol signature $\Gamma$ and a threaded Discourse Representation Structure (DRS) $\Delta$.

---

## Formal Architecture

Every constituent and clause is checked under a static repository signature $\Gamma$ and a dynamic discourse state $\Delta$, emitting a commutative monoid of witness obligations $\mathcal{O}$ and evidential witnesses $\mathcal{W}$:

$$\Gamma ; \Delta \vdash e : C[\rho, \kappa] \;\mathbf{!}\; (\mathcal{O}, \mathcal{W}) \dashv \Delta'$$

### 0. Tagless-Final CommonMark + GFM Frontend (`Strict.Markdown.CommonMark`)
- **Zero-Remapping Span Algebra**: Instantiates John MacFarlane's `commonmark` and `commonmark-extensions` typeclasses (`IsInline`, `IsBlock`, `HasPipeTable`, `HasStrikethrough`, `HasMath`, `HasTaskList`, `HasAlerts`) directly over an innermost-latched `SourceRange` stream—no intermediate string stripping and no inverse offset-mapping table.
- **Typographic Pragmatics & Compositional Inline-Code Quotation (`Strict.Syntax.Quotation`, `E019_QuotationalAbuse`)**:
  - $\Gamma_{\text{ext}}$ is strictly exogenous (harvested exclusively from syntactic code declarations and `strict.toml`, rejecting empty signatures with `E000_EmptySignature`).
  - Well-formed object-language `` `code` `` mentions (identifiers, CLI flags, paths, expressions like `` `n=15` ``, and $\Gamma_{\text{env}}$ runtime variables like `` `XXX_XXXX` ``) enter CCG as **Quinean autonymous nominals** ($\ulcorner s \urcorner : NP_\kappa \mid N_\kappa$), participating in **Jackendoff (1984) Close Apposition** (`External runtime \`@deepseek-ai/dsh\`` preserves left sortal head `runtime : Component`).
  - Syntactically or metalinguistically abusive inline `` `code` `` triggers **`E019_QuotationalAbuse`** (`T-Quotation`):
    1. **Poplack (1980) Free-Morpheme Constraint**: rejects sub-lexical cliticization/suffixation across quotation boundaries (`` `HttpRouter`s ``, `` `PayloadCodec`'s ``).
    2. **Quine (1940) Opacity & Potts (2007) Two-Dimensional Mixed Quotation**: rejects active Matrix-Language verbs, modals/adpositions, `-ly` adverbs, and evaluative/gradable prose adjectives inside backticks (`` `directory` `holds` `files` `seamlessly` ``), while projecting their **use-dimension** $\llbracket \alpha \rrbracket^u$ into CCG so `E018` (`holds`) and `E004` (`seamlessly`) cannot be laundered via monospace.
    3. **Longobardi (1994) $D^0$-Selection & Intra-Quotational Inflection**: rejects vacuous quotation of plain-English common nouns under determiners (`The \`server\` sends a \`response\``), intra-quotational English plural `Num[+pl]` (`rejects \`requests\``), and backtick-laundered architectural metaphors (`A \`gateway\``), while licensing bare value atoms (`on \`web\``) and metalinguistic prenominals (`the \`async\` keyword`).
    4. **Myers-Scotton (1993) Matrix-Language Frame (MLF) Saturation**: warns when $\ge 5$ disjoint (uncoordinated) Embedded-Language code islands fragment a single conceptual prose clause.
  - `*emph*` / `**strong**` project **Rooth (1992) Focus ($F$-marking)** (`[F]`), licensing contrastive negation against sortal alternatives in $C_f$ and **Potts (2005)** metalinguistic appositive alias binding (`` `HttpRouter`, the **gateway**, ``).
  - Inline TeX `$math$` supplies quantitative/asymptotic coeffect witnesses; `~~strikethrough~~`, images/badges, and third-party `> blockQuote` attributions are cleanly elided while GitHub `> [!NOTE]`/`> [!WARNING]` alerts are analyzed as authorial prose.

### 1. Sort-Refined Combinatory Categorial Grammar & Coercion (`Strict.Syntax.*`, `Strict.Semantics.Sort`)
- **Directional Categorial Calculus**: Lexical supertags inhabit directional slash types $X /_\mu Y$ and $X \backslash_\mu Y$ (Steedman 2000) parameterized by Kamp-Partee / Kennedy modification modes $\mu \in \{\mathsf{Intersective}, \mathsf{SubsectiveGradable}, \mathsf{EvaluativeSpeaker}, \mathsf{EvidentialQuant}\}$ and ontological selectional restrictions $\kappa \in (\mathcal{K}, \sqsubseteq)$.
- **Pustejovsky Qualia Subtyping & Coercion**: Argument application verifies lattice subsumption $\kappa_{\text{arg}} \sqsubseteq \kappa_{\text{req}}$, admitting licensed metonymic/telic coercions (e.g., $\mathsf{Component} \hookrightarrow \mathsf{Agent}$, $\mathsf{Protocol} \hookrightarrow \mathsf{Data}$) while rejecting ill-sorted predications (`E003_SelectionalClash`).
- **Asher (2011) Type Composition Logic (TCL) & Pustejovsky (1995) Qualia Repair (`Strict.Semantics.TCL`)**:
  - Stratifies animacy/effector grades into $\mathsf{InanimatePassive} < \mathsf{TeleoAutomaton} < \mathsf{Somatic} < \mathsf{Sentient}$, replacing naive global $\mathsf{Component} \hookrightarrow \mathsf{Agent}$ coercion with functor-local $\pi$-presupposition justification (`E018_AnthropomorphicAnimacy`).
  - Percolates subject-oriented psychological adverbial presuppositions ($\pi(\text{subj} : \mathsf{Sentient})$) up the $(S \backslash NP)/(S \backslash NP)$ spine, licenses established computational idioms via bidirectional **GL Co-Composition** (`lazy evaluation`, `thread holds mutex`), and synthesizes inflected repairs by projecting the subject's **Constitutive ($Q_C$)** and **Telic ($Q_T$)** qualia (e.g. `directory holds files` $\xrightarrow{Q_C}$ `contains`; `variable holds int` $\xrightarrow{Q_C}$ `binds`; `PayloadCodec expects UTF-8` $\to$ `requires`).
- **Chierchia (1998) Bare-Argument Nominal Type-Shifting**: Modified plural and mass nominal bars ($N_{\text{pl/mass}}$) undergo controlled non-lexical kind/existential type-lifting to argumental $NP$s without inducing unary cycles.
- **Graded Coeffect Discharge**: Speaker-oriented evaluative modifiers (`robust`, `seamless`, `gracefully`) emit `NeedEvaluativeWitness` obligations that must be discharged at the minimal governing $S$ projection by a quantitative bound (`within 5ms`, `O(1)`) or an instrumental mechanism adjunct (`by retrying requests`, `via RingBuffer`), else failing with `E004_UnwitnessedEvaluative`.

### 2. Competing Syntactic Parsers (`ChartNF` vs `ShiftReduce`)
- **Eisner (1996) Normal-Form CKY Chart Parser (`Strict.Syntax.ChartNF`)**: Eliminates Catalan-number spurious categorial ambiguity by blocking right-branching composition chains (`RFC` on left daughters of `RFA`/`RFC`; symmetric `RBC` blocking), followed by $\alpha$-equivalence quotienting over neo-Davidsonian `SemSig` logical forms. Fires `E014_StructuralAmbiguity` exclusively when multiple non-isomorphic attachment readings survive selectional filtering.
- **Agenda-Driven Shift-Reduce Categorial Parser (`Strict.Syntax.ShiftReduce`)**: Transition-based stack/buffer parser supporting both deterministic greedy execution (`beam = 1`) and bounded beam search (`beam = 16`) with shift-reduce and reduce-reduce conflict telemetry.

### 3. Competing Discourse & Pragmatic Models (`CenteringQUD` vs `EntityGrid`)
- **Dynamic DRT + Centering Theory + Roberts QUD Stack (`Strict.Discourse.CenteringQUD`)**:
  - Tracks ranked Forward-Looking Centers $C_f(U_i)$ ($\mathsf{Subj} \prec \mathsf{Obj} \prec \mathsf{Oblique}$), Preferred Center $C_p(U_i)$, and Backward-Looking Center $C_b(U_i)$ (`Continue`, `Retain`, `SmoothShift`, `RoughShift`, `NullCb` $\to$ `E010_RoughShift`).
  - Enforces **King (2001) Complex vs. Bare Demonstrative Resolution**: rejects bare discourse-deictic `"this"`/`"that"` over multi-entity frontiers (`E006_BroadDemonstrative`) while permitting sortally restricted complex demonstratives (`"this router"`).
  - Enforces **Horn (1989) / Roberts (1996) Asymmetrical QUD Negation Licensing**: negative polarity clauses $\neg P(x)$ require $?P \in \Delta_{\text{qud}}$, a contrastive/exceptive SDRT relation, or a negative-specification section heading (`Limitations`, `Non-Goals`), flagging `E008_UnlicensedNegation` and paratactic polarity flips (`E009_ParatacticAntithesis`).
- **Barzilay & Lapata (2008) Entity Grid (`Strict.Discourse.EntityGrid`)**: Constructs the $m \times |\mathcal{E}|$ grammatical-role matrix over $\{\mathsf{S}, \mathsf{O}, \mathsf{X}, \mathsf{-}\}$, computing bigram role-transition probabilities and salience-weighted entity continuity $\Phi_{\text{EG}}$.
- **Stalnakerian Informativeness (`Strict.Pragmatics.Informativeness`)**: Rejects zero-bit precondition-failure conditionals $\mathsf{PrecondViolation} \Rightarrow \mathsf{GenericFault}_\top$ (`E012_VacuousConditional`) and analytic cognate agent-verb pleonasms (`E013_PleonasticPredication`).

### 4. Genre- & RST-Typed Section Partitioning (`Strict.Structure.SectionTree`)
- **Typed Discourse Modules (Mann & Thompson 1988 RST; Swales 1990 Genre Moves; Genette 1997 Paratext)**:
  - `RoleDocRoot` (`H1` document title): Acts as a **Dependent Module Header** $\Pi (x_{\text{doc}} : \text{Topic}).\, \text{Record}\{\dots\}$ binding global document topics $T_{\text{global}}$, which are projected out of descendant topical distributions rather than treated as overlapping local claims.
  - `RoleLifecycle` (`StageInit`, `StageExec`, `StageConfig`, `StageMutate`, `StageTeardown`) & `RolePlatformFiber` (`CLI`, `Desktop`, `Web`, `Mobile`, OS targets): Model **Coalgebraic State Transitions** and **Dependent Target Fibers** parameterized over shared binaries/scripts, exempting dual lifecycle operations (e.g. `Install` vs `Update` vs `Uninstall`) from referent-sharing penalties unless full predicate-theme claims duplicate.
  - `RoleCatalog` (`Plugins`, `Documentation`, `API`, `Commands`) & `RoleParatext` (`License`, `Credits`, `Contributing`, `Changelog`, `Security`): Exempt enumerative directories and administrative paratext from coproduct orthogonality (`E015`) and Gini skew (`E016`).
  - `RoleConceptual`: Enforces orthogonal coproduct partitioning across conceptual co-peer sections via two competing metrics: **Neo-Davidsonian Eventuality Jaccard + Gini Skew (`jaccard-gini`)** vs **Jeffreys-Smoothed Lexicalized Eventuality JSD + Normalized Shannon Evenness (`jsd`)**.

---

## Usage

```bash
# Build library, CLI executable, and run formal verification suite
cabal build all
cabal test

# Lint documentation against a repository's closed-world symbol table \Gamma
cabal run strict -- check --repo examples/mock_repo examples/ai_slop_spec.md

# Verify clean specification passes with 0 errors
cabal run strict -- check --repo examples/mock_repo examples/clean_spec.md

# Run head-to-head algorithmic comparison & telemetry
cabal run strict -- compare --repo examples/mock_repo examples/ai_slop_spec.md

# Inspect CCG supertags, SemSig LFs, Centering/QUD traces, and Entity Grids
cabal run strict -- dump-types --repo examples/mock_repo examples/ai_slop_spec.md
```
