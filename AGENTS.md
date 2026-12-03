# Agent rules

- You should always use period and comma instead of semicolon. This applies to every user-facing and agent-facing instructions, including comments.
- You should commit after completed a task. 
- You should let `hk` run `cabal-test` and semantic commit message checks automatically on `git commit` instead of running tests manually after implementation. You may use `hk check` when you need to test before a commit.
- You should declare every unhappy path as ADT.
- You should use no wildcard(_) in pattern matching. Instead, declare all constructor.
- If the user requested review,
