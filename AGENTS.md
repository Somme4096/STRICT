# Agent rules

- You should always use period and comma instead of semicolon. This applies to every user-facing and agent-facing instruction, including comments.
- You should commit after completing a task. 
- You should let `hk` run `cabal-test` and semantic commit message checks automatically on `git commit` instead of running tests manually after implementation. You may use `hk check` when you need to test before a commit.
- You should declare every unhappy path as an explicit constructor in an error ADT (`Either`/`ExceptT`). 
- You should NOT use `undefined`, `error`, or default-value fallbacks to silence invalid states.
- You should NOT use wildcard(_) in pattern matching. Instead, you should explicitly match every constructor.
