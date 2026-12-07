# Changes from the 7 December 2026 configuration audit

The changes below are already committed on `master` and not published. This
document is the brief for an independent review of them. Review the commits
themselves (`git show HASH`) and the code as it stands at this document's
commit, not only this text. A finding is a defect when a commit fails its goal
below, breaks a rule of `docs/secret-guard.md`, or leaves a requirement
untested.

Classify commands through the test harness (`tests/guard_harness.py`,
`run_engine`). Never run a command to find out whether a guard refuses it.

## Commits and goals

1. `e678a889a`: the secret index never holds the path of an existing file. A
   clipboard mix-up had indexed the worktrees folder, so every command naming
   it was refused. Goal: no existing path is indexed or stored, and no real
   secret escapes the index because of the exemption.
2. `256df4922`: the Slack tests never read real credentials, and `xoxd-`
   cookies are masked by shape, also when cut short.
3. `cb09f04ae`: `bin/agent-skill` skips plugins built into Claude Code, which
   have no entry in the installed-plugin registry.
4. `4a9210059`: `item delete` and `document delete` through the 1Password
   brokers need `--archive`, and a broker named through a path with a variable
   is still treated as the broker.
5. `f60cdefb9`: the guard allows harmless forms it used to refuse. **This is
   the main subject of the review**, because it loosens a security check.
   - Variables assigned a literal before the first loop, condition, group or
     `||` (`claude/hooks/lib-untrusted-execution.py`).
   - Quoted variables as the value of `ps -p` and `pgrep -P`, and Python
     variables named `ps` (`claude/hooks/lib-process-output-policy.py`).
   - jq filters such as `.env`, for the check on file names only
     (`inert_text.py`, `policies/sensitive_read.py`).
   - Heredocs read by `py` or `uv run python` (`policies/secret_leak.py`).
   - File lists cut by one `find -name` or by `head`
     (`policies/emacs_tree_traversal.py`).
   - `commit-own` and `trash` before a push, and the `@forethought` account
     (`policies/github_write.py`, `shell_grammar.py`).

   Goal: each harmless form is allowed, and no command that the parent commit
   refused for a good reason is now allowed.
6. `f35137bd9`, `4a3c9e5cc`, `02adca7ab`: three edits to the global
   instructions, a limit on the `Latest session` map in `update-log`, and one
   list of questions in `build`.
7. `f528419b6`: corrections to outdated agent documentation and skills. Goal:
   each corrected statement matches the code or configuration it describes,
   and the Claude and Codex copies agree.

## Verification so far

- `bin/test-guards` passed in the main checkout with the guard changes applied:
  931 tests.
- `tests/agent_guard/test_guard_false_alarms.py` puts each allowed form next to
  the dangerous forms that must stay refused.
- `bin/ai-config-sync audit` and `bin/docs-audit audit` passed after the
  documentation changes.
- A Claude subagent tried to bypass an earlier version of commit 5. Its
  findings were fixed before the commit.

## Decisions (fixed)

Pablo approved these on 7 December 2026:

- **Narrow the false alarms** rather than leave them: refusals of harmless
  commands cost sessions time every day.
- **Archiving stays allowed**; only permanent deletion of 1Password items is
  refused.
- **Three summaries, each under 600 characters**, in every `Latest session`
  map; the logs hold the history.
- **One list of questions** in `build`, to match the global rule on decisions.
- **The global instructions change only in three places**: WhatsApp and
  Telegram, Elpaca's package clones, and process listings.
- **The `verify` skill keeps its name** for now.
- **Nothing is published** until the next publication of dotfiles.

Design choices of the author:

- **No exemptions for single places or sessions**: required by
  `docs/secret-guard.md`.
- **Unclear shapes stay refused**: text inside groups and loops is not judged
  harmless, even where it is.
- **The guard is a static check, not a sandbox**: it does not follow the
  contents of scripts or programs built at run time.
