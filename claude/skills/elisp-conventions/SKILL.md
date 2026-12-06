---
name: elisp-conventions
description: Apply local coding and verification rules when modifying or testing Emacs Lisp, or when explicitly reviewing code against these conventions. Use for dotfiles extras, standalone Elpaca packages, and other .el files; not for non-Elisp work or read-only bug, security, or design reviews where these conventions are not material.
user-invocable: false
---

# Emacs Lisp conventions

Use this skill before changing a `.el` file and keep it active through
verification. For an explicit read-only conventions review, apply only the
relevant style rules; do not turn the review into an edit or live-Emacs task.

Apply these rules to the requested change, not as permission to restyle unrelated
code, alter public interfaces, or operate on the active session. Preserve user
edits and inspect unsaved buffers before changing a visited source file.

Use `lint-elisp` in addition when the user asks for compiler, checkdoc, or lint
diagnostics. Use `document-elisp-package` when an Org manual must be created or
refreshed.

## Coding style

- Write atomic, focused functions. Prefer a small function with a clear name to
  a comment that explains a long implementation.
- Do not insert empty lines within a function.
- Put helper functions after the function that calls them.
- Document every argument in docstrings with its uppercase name.
- Fill docstrings to 80 characters. Start with a one-sentence summary.
- In a multiline docstring, continue the first paragraph on the next line
  without an empty line. Separate later paragraphs with one empty line.
- Do not end error messages with a period.
- Start every `.el` file with a `lexical-binding: t` cookie on its first line,
  including throwaway scripts loaded into a live Emacs. Emacs 31 warns each
  time it loads a file without one.
- A throwaway script loaded into a live Emacs must undo its own setup before
  it is removed. First cancel its timers with `cancel-timer`, and remove any
  hooks, advice and `add-function` wrappers it added. Only then run
  `fmakunbound` and `makunbound` on its symbols. To make the timers findable,
  keep every timer the script starts in one variable. Otherwise a pending
  timer fires later against unbound symbols and opens the debugger in Pablo's
  Emacs (`void-variable restore--current`, 2026-11-19).
- Add comments only when the code cannot make the reason clear.
- `json-serialize` returns a unibyte string of UTF-8 bytes. Never `insert` it
  into a multibyte buffer: the bytes become raw bytes that no coding system
  can write, and Emacs asks for one in the minibuffer. Never pass it to a bare
  `write-region` either, which encodes with the current buffer's coding
  system. Write it directly with `coding-system-for-write` bound to `binary`,
  or use `json-insert` and write the buffer as `utf-8-unix`
  (`ebib-extras--pdf-queue-write-json`, 2026-12-06).
- Keep the echo area for things the user must see. Code that runs without a
  command (hooks, timers, sentinels) logs routine progress and success to
  `*Messages*` only, with `inhibit-message` bound to t, and echoes only
  failures and requests the user must act on, such as an approval prompt,
  even when a desktop notification also shows them, since that notification
  can be hidden. A command the user invoked may report its progress normally.
- Never wait on the network on the main thread from code that runs without a
  command: timers, sentinels, filters and hooks. `url-retrieve`, a blocking
  `open-network-stream` and `websocket-open` resolve the host and negotiate TLS
  synchronously, with no timeout. Use an async `curl` subprocess with
  `--max-time`, as `agent-usage-http-get` does, and pass secrets on its stdin.
  On macOS even `:nowait` connections resolve the host on the main thread.
  Exception, only where the connection cannot leave Lisp (forge/ghub,
  emacs-slack's websocket): probe the host first with
  `simple-extras-call-when-reachable` or `simple-extras-probe-url`. This
  narrows the freeze window but does not close it, so record each use in the
  incident file's Open section. Background: `emacs/freeze-incidents.org`,
  2026-10-25.

## Choose the layout

Every edited `.el` file uses one of these paths:

1. **Dotfiles extra:** production source under
   `~/repos/dotfiles/emacs/extras/`. This is canonical source; the active
   Elpaca dotfiles checkout is a committed mirror. Use `dotfiles-context` for
   source routing.
2. **Standalone package:** identify the owning package from its metadata and
   project instructions. For an Elpaca-managed package, use `dotfiles-context`
   and `bin/elpaca-package-resolve` to obtain the actual registry ID, canonical
   source, repository, and evidence label; do not guess from profile-directory
   names. Unmanaged packages use their own documented checks and loading path.
   For an externally maintained package fix, also use `dotfiles-context`'s
   upstream contribution workflow, even if the user did not mention a PR.
3. **Non-package Elisp:** configuration and support files such as
   `.dir-locals.el` or `lockfile.el` use the owning project's checks. Location
   outside an Elpaca root does not by itself make a package non-package code.
   Do not force an Elpaca rebuild or package manual onto unrelated files.

Test-only files inside a package follow the package's batch and focused ERT
paths, but they do not need a rebuild, live package reload, or manual update
unless they also change production code or user documentation.

## Verification workflow

1. Edit the canonical source.
2. Establish clean batch evidence for the changed code:
   - For a dotfiles extra, run the absolute `batch-test.sh PACKAGE` command
     below. It must load the canonical extras source.
   - For managed standalone production source, run `batch-test.sh PACKAGE`
     using the resolver's evidence `.label` (the checkout label), not a guessed
     library name. The runner resolves the package ID internally. An unmanaged
     package uses its documented clean batch/compile/test workflow; do not
     register or install it just to satisfy this skill.
   - When the edit lives in a linked Git worktree of the checkout (for
     example `~/repos/.worktrees/<repo>/<name>`), add `--worktree DIR` before
     `PACKAGE` in `batch-test.sh` or `elisp-ert`, so the runner loads and
     records that worktree's files rather than the checkout's.
   - A load-only check proves loadability, not the changed behavior. Exercise
     the relevant assertion and required project checks as well.
   - For non-package Elisp, run the owning project's clean batch or compile
     check through `elisp-check-evidence file:RELATIVE-PATH -- PROJECT-CHECK`.
     One run may name several `file:` labels; it covers each of them.
     `PROJECT-CHECK` must be a tracked executable in that repository. Do not
     substitute an unrelated package check.
   - A deleted production file cannot be loaded. Use the same `file:RELATIVE-PATH`
     label with a project check that proves the repository is valid without it.
3. Run focused ERT when behavior needs it. Read
   [references/testing.md](references/testing.md) for command forms and
   stale-compiled-code safeguards.
4. Before any live Emacs check, read
   [references/live-verification.md](references/live-verification.md).
   - After the verified commit, use `elisp-live-verify PACKAGE -- EXPR` for a
     standalone package or dotfiles extra. It waits for the package rebuild,
     exercises the named live path, and records package/commit-bound evidence.
     Confirm the helper supports this package before using it. An isolated
     fixture does not establish that an existing live session has the change.
   - For a deleted package, use `elisp-live-verify deleted:PACKAGE -- EXPR`.
     The helper removes only that package's safe Elpaca build, unloads the
     feature, and requires a non-nil expression that verifies its absence.
     This destructive mode is only for an authorized whole-package removal,
     not a library/file rename within a surviving package.
   - Non-package Elisp uses its owning workflow; do not load it into the active
     session unless that workflow makes the operation safe.

```bash
~/repos/dotfiles/claude/bin/elpaca-rebuild-wait PACKAGE
~/repos/dotfiles/claude/bin/elisp-live-verify PACKAGE -- '(PACKAGE-CHECK)'
~/repos/dotfiles/claude/bin/batch-test.sh PACKAGE
~/repos/dotfiles/claude/bin/elisp-check-evidence file:RELATIVE-PATH [file:RELATIVE-PATH...] -- PROJECT-CHECK
~/repos/dotfiles/claude/bin/elisp-ert PACKAGE TEST-FILE [TEST-NAME]
```

Test evidence counts only when it identifies the repository, package, and
source revision or equivalent content identity that was tested. A generic
session marker or a clean test for another package is not evidence for the
current change. Live evidence must also identify the committed repository and
package and establish the intended runtime, profile, source checkout, and
successful rebuild token. A true return value is not sufficient unless the
expression directly checks the requested behavior. Treat any stale-load warning
as a failed verification.

These rules are enforced on content, not on command spelling, so pipes,
chained `git add && git commit`, `git -C`, and multi-line messages all work.
Each successful runner records which Elisp files, at which contents, it
covered. In agent sessions the global Git `pre-commit` hook
(`claude/git-hooks`) rejects a commit whose Elisp contents no run covered and
prints the runner command to use. The `post-commit` hook records a live check
as owed for a production package, and the Stop hook keeps the turn from
ending until `elisp-live-verify` covers that commit, a later one, or one
whose history carries the same patch (a fix split onto its own branch for an
upstream pull request). Nothing
blocks other commands in between, so a bug the live check finds can be fixed,
tested, and committed normally.

Never use `load-file`, `eval-buffer`, `eval-defun`, or manual
`byte-compile-file` to reload edited package code. Use the bounded rebuild helper
and the layout-specific sequence above.

## Documentation and commit gates

Update and stage the matching manual for changed documented behavior:

- Dotfiles extras use `emacs/extras/doc/<package>.org`.
- Standalone packages use their established manual, including a non-root Org
  manual. Use root `README.md` only when the project has no Org manual.
- A Texinfo manual's generated `.texi` is staged with its Org source, and the
  commit hook requires it to equal a fresh export. The after-edit hook
  regenerates it when the Org file changes through Edit or Write. After any
  other change to the Org file (a script, `sed`, a merge or rebase), or when
  the hook reports a stale `.texi`, run
  `~/repos/dotfiles/claude/bin/regenerate-manual MANUAL.org` and stage the
  result. Never edit a `.texi` by hand.

The current commit guard mechanically requires a selected manual for non-exempt
production `.el` changes when it finds a manual, unless the commit message
declares that no documented behavior changed (next paragraph); it does not
determine whether behavior changed or whether that manual belongs to the
package. Standard skill
`scripts/*.el` helpers instead require changed, selected `SKILL.md` or
`references/*.md` from each owning skill. Mixed package changes retain the
independent manual requirement.
Check the actual scoped commit paths. Never stage an unrelated manual or invent
a documentation change to appease the guard.

When a commit changes production Elisp but no documented behavior, say so in
its message with a line of its own (Pablo, 2026-12-05):

```
Docs-none: <reason>
```

The reason is required and says what the change is, e.g. `Docs-none: replaces
obsolete when-let with when-let*`. The guard then drops the manual requirement
for that commit, and only that requirement. Use it for an internal fix, a fix
restoring behavior the manual already describes, a warning cleanup, or a
refactor. Do not use it for anything a user of the package would notice that
the manual describes or should describe: a new or changed command, option,
key, default, prompt or output. Update the manual for those. The declaration
stays in `git log`, where it is audited. Read
[references/testing.md](references/testing.md) for what the guard accepts as a
reason and how amends behave.
If the guard still blocks a truthful commit, diagnose the policy conflict; do
not silently disable the guard.

When generated Texinfo/Info outputs change, validate and stage the destinations
actually declared by the manual, which need not share a basename.
Read declarations from the proposed commit's manual bytes, not unrelated
unstaged headers. For combined staging/commit syntax the guard cannot resolve,
stage the intended files separately and rerun the check without borrowing other
staged changes.

Manual updates are not required only because a commit changes a test file or a
generated/machine-owned file such as `lockfile.el`, `*-autoloads.el`, or
`*-pkg.el`, nor for a change that only replaces the contents of string literals
(a job title in a signature, say) when no manual quotes the replaced text; the
guard checks both. Read [references/testing.md](references/testing.md) before
using the branch-local documentation deferral for a deliberate multi-commit
refactor or for a branch carrying a fix meant for another author's package.
