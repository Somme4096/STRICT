# Changelog

## v0.1.0 (2026-12-02)

### Added
- **Banded Diagnostic Taxonomy (`E000`, `E101`–`E103`, `E201`–`E204`, `E301`–`E304`, `E401`–`E406`, `E501`–`E503`)**: Rules ordered monotonically from immutable environment/syntax invariants to statistical document macro-structure, complete with kebab-case slugs and `core`/`standard`/`heuristic` stability tiers.
- **Allowlist & Denylist Policy Engine (`Strict.Config`)**: Section-aware `strict.toml` parser supporting `[terms]`, `[rules]`, `[lexicon]`, `[files]`, `[harvest]`, `[sections]`, and `[thresholds]`, plus CLI `--profile`, `--select`, `--allow`, `--warn`, `--deny`, `--forbid`, `--deny-warnings`, `--include`, `--exclude`, `--no-ignore`, and CommonMark-native inline suppression pragmas (`<!-- strict-disable* -->`).
- **Compiler Output Formats & Safe Auto-Fix**: `--format <text|compact|json|sarif|github>`, deterministic right-to-left `--fix` and `--fix-dry-run`, `strict rules`, `strict explain <CODE|SLUG|BAND>`, `strict init`, directory recursion, `--stdin`, `-V`/`--version`, and `0`/`1`/`2` exit codes.
- **Polyglot Manifest Harvesting**: Extracts repository symbols from `.cabal`, `Cargo.toml`, `package.json`, `pyproject.toml`, `go.mod`, and source AST headers.
- **Verified Literature Grounding (`BIBLIOGRAPHY.bib`)** and MIT open-source distribution with GitHub Actions CI/Release and `mise` (`github:Somme4096/STRICT`) binary releases.
