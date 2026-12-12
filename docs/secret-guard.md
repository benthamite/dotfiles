# Secret guard: evidence and rules for changing it

Read this before changing any guard or output redactor. Since 2026-10-01
every PreToolUse guard of both runtimes is one Python engine,
`lib/python/agent_guard` (one module per policy in `policies/`), entered
through `{claude,codex}/hooks/agent-guard.sh`; the output side is
`{claude,codex}/hooks/redact-tool-output.py` and `redact-secrets.sh`. The
engine replaced the shell guards decision for decision, apart from recorded
intended differences:
[plans/2026-10-01-guard-engine.md](plans/2026-10-01-guard-engine.md). The
redesign behind it is
[plans/2026-09-30-secret-guard-redesign.md](plans/2026-09-30-secret-guard-redesign.md).

## Rules

1. **No per-site exemptions.** The opaque-token heuristic (a network command
   carrying a long mixed-class string) no longer denies: where it would have
   been the only reason, `agent_guard/url_heuristic.py` appends one line
   (time, runtime, tool, label; never the value or command) to
   `~/.local/state/agent-guard/heuristic.log`. Its 42-route exemption
   registry is deleted, and `tests/test_secret_guard_scope.py` fails if one
   comes back. 63 of 76 guard commits from 2026-08-01 to 2026-09-30 were
   exemptions of this kind; they fixed nothing and made the guard slower. If a
   public URL is blocked for another reason, fetch it with WebFetch or the
   browser instead of adding an allowance.
2. **Never loosen a check that maps to a real incident** (table below). The
   opaque-token heuristic mapped to none, which is why it only logs. If the
   log ever points at a real secret, restore the denial: revert the commit
   "Guards: the opaque-token heuristic only logs" (`git log --grep`), which
   brings back the denial, the route registry and their tests, then add the exposure to the table.
3. **Every new exposure is recorded here** (a row in the table, no values),
   with the path it took. Changes to the guard must say which rows they close.
   A row names the credential's kind, not its account, and never says where
   other copies live or that it is still valid or unrotated: this file is
   public, and those details make a target. Keep them in private notes.
4. **Tests must stay fast.** Guard tests call the engine in-process through
   `tests/guard_harness.py`; add end-to-end runs of `agent-guard.sh` only to
   prove wiring. Run `bin/test-guards` (every guard test, ~35 s) before
   committing a guard change, `bin/test-guards --fast` while iterating, and
   `bin/test-guards --differential` after changing `agent_guard/ere.py` (the
   grep/sed emulation, compared with the real tools).
5. **A check that cannot run must deny.** Any exception in a policy denies
   (`engine.main` exits 2), and `agent-guard.sh` turns every non-zero status
   of the interpreter, including a failed import, into exit 2. Before adding an
   `except`, check what the old behaviour was and fail closed unless it was a
   deliberate fallback. The one exception (2026-10-05): a crash on Claude's
   read-only tools (Read, Grep, Glob) allows the call with a warning to the
   user and the agent (`engine.crash_warning`, and `agent-guard.sh` when the
   engine cannot start), so a broken guard can still be read and diagnosed;
   their sensitive-read and walk-list checks do not run then. A denial by any
   other policy in the chain still stands (`engine.decide` runs the rest of
   the chain after a crash). `agent-guard.sh` reads the top-level `tool_name`
   with `JSON.parse` in `osascript -l JavaScript`, independent of the guard's
   Python; `plutil` is unsuitable because it also accepts old-style and XML
   property lists. A policy's `HookFailure`, an unparsable or non-JSON payload,
   a nested-only or non-string tool name, or a failing parser still deny.
   A hook that times out or cannot be started never reaches the wrapper, so
   the Claude registration in `~/.claude/settings.json` sets
   `"onFailure": "block"` (2026-11-17; Claude Code 2.1.295 or later): Claude
   Code then blocks the call, read-only tools included. Checked on 2.1.326
   with a throwaway hook that sleeps past its timeout: Bash and Read were
   blocked with the setting and ran without it. What Codex does when a hook
   times out is not documented and has not been checked.
6. **A commit that changes a guard says what it now lets through.** An agent
   commit touching the guard, a redactor, a rule file or a hook must carry a
   line `Exposure: none: <reason>` or `Exposure: <what can now reach what>`
   in its message (2026-12-12); the commit gate refuses it otherwise
   (`claude/README.org`, "Exposure gate"; the paths are in
   `claude/git-hooks/lib/exposure-paths`). Write `none` only when the change
   allows nothing that was denied before; a narrowed denial, a new allowance
   or a removed check is an exposure, and is named.

## Incident inventory (agent exposures)

Compiled 2026-09-30 from dotfiles history, hook READMEs and session logs
(Claude logs from 2026-07-07, Codex from 2026-03-29). Path: (a) command
output, (b) file read, (c) agent typed the literal, (d) browser page or
screenshot.

This table records how each leak happened, to guide guard design. Whether a
leaked secret has since been replaced is tracked in Pablo's private ledger
(rule in `claude/context/secrets.md`), not here.

| Date | Secret kind | Path | How |
|---|---|---|---|
| 05-16 | Asana tokens (Codex config) | b | a search printed the Codex config file |
| 07-21 | Slack app client/signing secrets | a | Slack create-app API response |
| 07-28 | Anthropic key | d | screenshot |
| 07-31 | Anthropic key | d | screenshot of key-reveal dialog |
| 08-09 | GitHub password, 2FA recovery codes | a | password-manager CLI read behind a partial filter |
| 08-12 | OpenAI admin key | d | console page data |
| 08-18 | Anthropic key | d | screenshot |
| 08-19 | Asana token (Codex config) | b | file read during diagnosis |
| 08-19 | 1Password account password | d | browser check of a filled sign-in field |
| 08-19 | 1Password Secret Key, setup code | b | Emergency Kit PDF rendered |
| 08-20 | GCP service-account key | a | `op item list` showed a URL field holding the key |
| 08-23 | Home Assistant SMB password | a | `defaults read` of a Finder plist |
| 09-01 | Google refresh token | a/b | helper error wrote it to a log; log read raw |
| 09-02 | Anthropic key | d | echoed by browser tools |
| 09-10 | Slack bot token | d | screenshot |
| 09-27 | Cloudflare token | d | Chrome `find` echoed the field |
| 09-27 | Mullvad account number | a | `op-desktop item list` titles |
| 09-30 | Slack bot and user tokens | d | Slack settings page |
| 09-30 | Google OAuth client secret, refresh token | a | `which` printed a function from `.zshenv-secrets`; rotated 09-30 (old secret deleted, old token revoked); path closed by the function-body policy, 02f475152 |
| 10-02 | Lever Postings API key | d | `get_page_text` on Lever's API-credentials settings page, which displays it in plain text |
| 10-02 | Cloudflare Access service-token secret (first 5 characters) | d | `javascript_tool` listed button labels on the token's one-time details page, which embed the header and value |
| 10-23 | Cloudflare R2 S3 access key ID and secret (new, bucket-scoped) | d | `get_page_text` on the R2 token success page: the page is listed, so its screenshot was stripped, but its text was not masked (bare hex, not yet in the index); the strip notice itself recommended page text. Token deleted minutes later. Closed by masking credential-like strings in browser text on listed pages (`credential_pages.mask_opaque`) and rewording the notice |
| 10-04 | Playwright MCP Bridge extension token (one Chrome profile) | d | Pablo's screenshot of the extension's connect page, which displays the token; regenerated 10-04 before it was stored |
| 10-05 | Playwright MCP Bridge connection URL token | d | Browser tab listing and snapshot repeated the extension connect-page URL with its token query parameter; subsequent outputs redacted that parameter before display; revocation not verified |
| 10-09 | Edesur website login password | d | Pablo's screenshot of the login form with the password revealed |
| 10-10 | Notion OAuth client ID and secret (Peter Hartree's Forethought integration) | a | Pablo pasted them into an unsaved Emacs buffer and pointed the agent at it; an `emacs-eval` read of the whole buffer printed them before they were stored (not yet in the secret index, so unmasked). The session is also exported to Peter. Stored afterwards with `op-clipboard-store`; rotation is Peter's call |

| 10-10 | Google account password for `pablo@forethought.org` (as first issued) | a | a read-only Slack sweep returned an old message carrying it in plain text; changed since |
| 10-16 | Slack bot token (Forethought "Sprint Watchdog" app) | d | screenshot of the app's OAuth & permissions page, which shows the token in plain text; the session is also exported to Peter; rotated 10-16 before it was stored |

| 10-10 | Fireflies webhook signing secret (Pablo, meeting-debrief Worker) | d | a screenshot of the Fireflies Webhooks V2 edit panel, which shows the signing secret in plain text; rotated 10-10 in 1Password and on the Worker, Fireflies updated by Pablo. The `agents/credential-pages.txt` list does not cover `app.fireflies.ai/integrations/api/webhook` |
| 10-18 | YubiKey OTP (one-time, 44-char modhex) | — | not an agent action: a YubiKey touch while the Claude Code prompt had focus sent the OTP as a chat message; it stays valid only until a newer OTP from that key is used |
| 10-19 | Cloudflare R2 S3 access key and secret (bucket-scoped token) | d | Claude in Chrome `find` returned the copy buttons with the key values in their descriptions; token to be deleted and recreated |
| 10-19 | Slack bot token | d | Claude in Chrome screenshot of a Slack app's OAuth & Permissions page, which shows the token in full |
| 10-20 | Website password | d | Claude in Chrome screenshot of a messaging chat opened by a misclick |
| 10-20 | Two Google Workspace passwords | d | Claude in Chrome page text of a messaging chat |
| 10-27 | Claude Code OAuth token (last 29 characters only) | a | AppleScript read of a Terminal window after `claude setup-token`; the mask caught only the first of the token's two wrapped lines |
| 11-01 | Guest Wi-Fi password | b | a subagent read a mailbox file while replaying messages through a design |
| 11-03 | Airtable PAT (regenerated before use) | d | screenshot of the token-created dialog |
| 11-13 | GitHub CLI OAuth token (base64 in a git auth header) | a | a script's `git clone` timed out and Python's `TimeoutExpired` traceback printed the argv holding the header; the script now passes it through `GIT_CONFIG_*` env vars; rotated 11-13 (grant revoked, new login) |
| 11-15 | Slack websocket reconnect parameter (`frt`) of an Emacs Slack connection (its `token` parameter was masked) | a | an `emacsclient` read of `process-list` names in Pablo's Emacs, during an org-linear diagnosis, printed the websocket URL; the output hook masked `token=` (by its `xoxc-` shape) but not `frt=`. Closed by masking credential-bearing URL parameters by name in `redact-secrets.sh`, both runtimes, 1d5d909c3 |
| 09-26 | Brave Search API key | a | a process listing printed the arguments of the Emacs `brave-search` MCP server, which held the key; found on 2026-11-17 by checking a sample of old transcripts against the secret index |
| 11-18 | Together AI API key (revoked within minutes, never used) | d | the browser `find` tool echoed the copy button's accessible name, which was the key itself, while locating the button to copy it |
| 11-21 | Home Wi-Fi WPA2 passphrase | a | a `uiautomator dump` of an Android app screen, printed for navigation, included the text of the Tuya app's prefilled Wi-Fi password field; the agent's screen-reader helper now masks EditText contents |
| 11-21 | Home Wi-Fi WPA2 passphrases (two superseded values) | a, d | the old passphrase appeared in a printed `uiautomator` dump of a prefilled field; an interim passphrase was encoded in a Wi-Fi provisioning QR code captured in a phone screenshot |
| 11-22 | Home Wi-Fi WPA2 passphrase | a | an agent screenshot of the Tuya app's Wi-Fi screen captured the unmasked password field; screenshots of Wi-Fi entry screens need the same care as dumps |
| 11-22 | Home Wi-Fi WPA2 passphrase | a | an ad-hoc `uiautomator dump | grep text=` bypassed the masking helper and printed a prefilled password field; use the masking helper for every screen read |
| 12-01 | Private key of a GitHub App | a | an ad-hoc Python script, given the key in an environment variable, printed the key's "first line" to tell PKCS#1 from PKCS#8; the stored PEM was on one line, so that line was the whole key. A script must test a secret's shape (`in`, `startswith`) and never print any part of it |
| 12-02 | Fireflies webhook signing secret (Pablo, old value; replaced the same day) | — | not an agent action: Pablo pasted a screenshot of the Fireflies webhook edit panel into the session to ask where a field was; the panel shows the secret in plain text. When asking the user to act on a page that shows a secret, say so and ask them not to screenshot it |
| 12-07 | Slack session cookies (two workspaces, about three quarters of each) | a | a supposedly offline test read the live Chrome-session cache and its failure message printed the cookies; `cut` had shortened them, so the index did not match, and the shape rule lacked `xoxd-`. The tests now stub that cache, and `redact-secrets.sh` masks `xoxd-` values of 20 characters or more |

Tally: page/screenshot 11, command output 15, file read 3, **typed literal 0**.

## Protection in place (2026-10-01)

- **Known values:** `bin/secret-index refresh` (Pablo, Touch ID) fingerprints
  every concealed 1Password field, `.zshenv-secrets` and known credential
  files; an account it cannot read keeps its earlier
  fingerprints. `op-clipboard-store` adds new secrets as it stores them. Neither
  accepts the path of an existing file or folder (2026-12-07: one was stored
  and every command naming it was denied); `secret-index prune` removes one. Commands and
  file writes carrying one are denied; tool output carrying one is masked.
- **Output, Claude:** every tool's result (Read, Grep, Bash, MCP, subagent tool
  calls...) is masked; fails closed.
- **Output, Codex:** shell and MCP results are masked via `decision: block`.
- **Screenshots:** dropped on pages in `agents/credential-pages.txt`, or when
  the page cannot be determined.
- **Credential stores (2026-11-17):** `policies/sensitive_read` treats the
  stores that programs open by themselves like the 1Password read cache and
  `.zshenv-secrets`: `auth.json` in every Codex home, the Slack
  browser-session cache (`~/.cache/slack-chrome`), `~/.config/gh/hosts.yml`,
  Chrome's cookie databases with their `-journal` files, and shell and REPL
  history files (`.zsh_history`, `.zsh_sessions`, `.bash_history`,
  `.python_history`, `.psql_history`, `.node_repl_history`). Reading one,
  searching its contents or naming it in a shell command is denied in both
  runtimes, for Claude's `Read` and `Grep` as well; metadata commands used
  alone (`ls`, `stat`, `wc`, `grep -c`) stay allowed, and programs that open a
  store themselves (`slack.py`, `bin/secret-index`, `gh auth status`) are
  unaffected, since the guard reads the agent's command. Preventive: it closes
  no row of the table. One command may scan history files, the security
  audit's: the Homebrew `gitleaks dir` over history files only, with
  `--redact` bare or `=100`, any report written to a regular file, and no
  `--verbose`, pipe, substitution or other path (`is_safe_history_scan`).
  gitleaks 8.30 then shows no secret on screen or in its json, csv, junit and
  sarif reports, checked on synthetic files; recheck that after a major
  gitleaks upgrade.
- **Security controls (2026-11-17):** `policies/security_controls` denies, in
  both runtimes and with no override an agent can type, the shell commands that
  change the Mac's own security controls: AppleScript or JXA that operates
  System Events, System Settings or LuLu, and any addressed to SecurityAgent;
  `tccutil`; writes to a privacy database named `TCC.db`; `fdesetup`, `spctl`
  and `socketfilterfw` state changes; stopping or reconfiguring LuLu;
  removing the quarantine attribute with `xattr`; and changing the anger
  lock's state under `~/.local/state/anger-lock`. The agent hands Pablo the
  exact command instead, except for the anger lock, which only its hook may
  clear. Read-only forms, inert mentions (an argument of a
  text tool, a commit message, a heredoc fed to a data sink) and helper
  scripts run by path stay allowed. An AppleScript may look but not touch: it
  passes when every statement is on the read-only allowlist of
  `agent_guard/applescript_reads.py`, so clicking, typing, setting a property
  and any unrecognized spelling are denied, as is JXA. It maps to no row of
  the table: the commands change what protects the secrets, they do not print
  one. Classes, allowlist and classifier: `claude/hooks/README.org`.

## Known gaps (2026-10-01)

- A background subagent's final report is not masked (no hook can rewrite
  it); its own tool calls are, so this needs a subagent that deliberately
  transforms a secret.
- Codex: chunks of still-running `exec_command` sessions and error results
  are masked only for credential-prone commands (`policies/codex_wrap`, the
  same rule as Claude's output wrapping); Codex's raw logs are not masked.
- Secrets that are new and not yet indexed, shorter than 12 characters, or
  stored somewhere the index does not read (the Keychain, browser storage)
  are recognised only by shape.
- A secret glued to the end of a word (`abcSECRET`) is not found.
- The security-controls policy (2026-11-17) reads shell commands only. A
  command built inside another interpreter's program
  (`python3 -c '...subprocess...'`), kept in a script file that a later call
  runs, or reached through a computed name is not recognised. That includes a
  shell script that a heredoc writes and the same command then runs by path.
- TODO (2026-11-15): redactors outside this repository do not yet mask
  credential URL parameters by name as `redact-secrets.sh` does (1d5d909c3):
  agent-log's `agent-log-redact` (rendered logs and its JSONL scrubber of
  session logs) and emacs-slack's `slack-ws--redact-url`, which masks only
  `token=`.
- Each guarded tool call costs ~85 ms CPU in the engine (the shell guards
  used ~800 ms). Under 50 ms would need a resident process, rejected because
  it would keep enforcing old rules after a guard edit until restarted.
- The 2026-09-30 one-off Codex allow under load is unexplained but belonged to
  the shell guards' pipelines (`echo | grep -q` races, see intended difference
  15); the engine has no such pipelines.
