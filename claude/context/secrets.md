# Secrets setup

- When reading secrets from 1Password or `.zshenv-secrets`, never echo or print them in the terminal or logs.
- **After any exposure** of a secret to an agent transcript, before the session ends: (1) add an entry to Pablo's private ledger, `~/repos/notes/leaked-credentials.org`, as a `TODO` heading that names the exact credential (service, whose account, 1Password item and vault) with the date and how it leaked, no values; (2) add a row (no values) to the incident inventory in `docs/secret-guard.md`, naming the path it took. The inventory records how leaks happen; the ledger records their state. **After replacing or checking a leaked secret**, close its ledger entry (`DONE`, with the date, what was done and how it was verified). The ledger is the only place that says whether a leaked secret is still live: an open entry means it is (Pablo, 2026-11-17). Read `docs/secret-guard.md` before changing any secret-protection hook.
- **Where secrets live (2026-09-25 onwards)**: four 1Password accounts, one per owner. (When inventorying items, run `op-desktop account list` first rather than relying on this list.) **Personal** (`my.1password.com`): `Private` for Pablo's own logins, `Shared` for family, `Automation` for secrets programs read unattended. **Tlon** (`tln-team.1password.com`): project vaults (`Core`, `Babel`, `EAN`, `RAE`, `LBDLH`, `Archive`) plus `Automation`. **Epoch** (`epoch-team.1password.com`): a former employer's account, kept until Pablo deletes his Epoch credentials (see "Epoch 1Password vaults" below). **Forethought** (`forethought.1password.eu`): `Employee` plus `Automation` (since 2026-11-19) and others. A program reads only from an `Automation` vault (Epoch: `Automations`) through `op-automations @personal|@tlon|@forethought|@epoch`, which needs the account named (2026-12-12; a bare call, once Epoch's, now refuses), and whose read-only service-account tokens live in the login Keychain as `op-service-account/ACCOUNT-automation`; everything else needs a person. Emacs reads them with `auth-source-extras-op-get` and the `1password-automation` auth-source backend. New secrets go in the owner's account; one a program needs goes in that account's `Automation` vault as its own item.
- **Second factors and passkeys** (Pablo, 2026-12-11): before setting up, moving or judging 2FA, passkeys, hardware keys or backup codes for any account of Pablo's (Watchtower's "no 2FA" and "no passkey" flags included), read the account rules in `~/repos/notes/mac-hardening/security-profile.md` (its definition of a root account and its three numbered rules) and record the result in its table. Accounts that Pablo shares with Peter at Forethought follow ph-ps's rule instead (`AGENTS.md`, "Conventions"). Origin: on 2026-12-11 an agent that nothing had pointed to the profile proposed a placement contrary to it.
- **Project and automation runtime secrets** (written for Epoch's projects, a former employer's; the workflow holds for every account): use `op://` references, checked-in or ignored `.env.op` templates, `op-automations @ACCOUNT run --env-file .env.op -- <program>`, and captured `op-automations @ACCOUNT read` calls. A `.env.op` holds `op://` references only, so the sensitive-read guard does not treat it as a secrets file (reading it, editing prose that names it and committing a message that mentions it all pass), and the secret-leak guard denies writing a literal secret into one. Tracked `.env.example`-style templates are exempt on the same grounds, and a quoted `git commit -m` message is inert text for the scan, so a commit message may name `.env` or `.env.local`. The secret-leak guard permits a closed list of broker command shapes whose stdout carries no credential and denies every other shape (see "1Password from an agent shell" below). If code or docs offer raw `op`, `.zshenv-secrets`, or ambient environment variables as a fallback for a runtime secret, treat that as suspect legacy wiring: diagnose and repair the broker path before using it.
- **Cached reads for programs on timers** (2026-09-30): the personal account (Individual/Families) allows about 1,000 service-account requests per 24 hours, failed ones included, and one LaunchAgent reading its credential every few minutes exhausted it on 2026-09-29. A job that runs more often than every hour or so reads with `op-automations @ACCOUNT cache read [--ttl DURATION] op://REF` (default TTL 24h; `DURATION` is seconds or `30m`/`12h`/`2d`) instead of `read`. It prints exactly what `read` would. A fresh entry is served from `${XDG_STATE_HOME:-~/.local/state}/op-automations/cache/` without touching 1Password or the Keychain; otherwise one fresh read replaces it atomically. A failed fresh read is never cached as a value and never falls back to an expired entry; it starts a 10-minute backoff for that reference in which `cache read` fails at once, so a job on a one-minute timer cannot keep spending the quota while it is exhausted. When a service rejects a cached credential (HTTP 401, `invalid_grant`), the caller runs `cache forget op://REF` (which clears the entry and its backoff) and reads again **once**; it must not loop. After rotating a cached value by hand, run `cache forget` for its reference (`update-gworkspace-refresh-token` does this itself). Current cached callers: `_gworkspace_auth.py` (so `gcalcli-epoch`, `gmail.py`, `sheets.py`), `gmail-maildir-sync`, `mbsync-parallel`/`mbsync-passcmd`, the launchd repo's Deco connectivity probe, time-tracker's Home Assistant source, and `slack.py`. Interactive tools and one-off scripts keep using `read`, unless an agent may run them in bulk: on 2026-10-12 an agent's Slack sweep called `slack.py` hundreds of times and exhausted the quota, so any tool an agent can loop over reads through the cache.
  - **Security trade-off**: the cache holds plaintext secret values at rest, readable by any process running as Pablo. That does not widen same-user exposure much, because the same process could already run the broker and the Keychain grants its token without a prompt. What it adds: values persist on disk after the process ends (up to the TTL, or until `cache forget`), and a stale value survives rotation until its TTL expires or the caller's rejection handling forgets it. Mitigations: the directory is 0700 and files 0600 (umask 077), file names are SHA-256 hashes of account and reference so a listing reveals nothing, the directory is excluded from Time Machine and lies outside the Drive sync root, and the sensitive-read guards deny agents reading, grepping or naming it. Pablo chose this over plaintext environment variables in LaunchAgent plists (normally mode 0644 in `~/Library/LaunchAgents`, and shown by `launchctl print`). Only cache items from an `Automation` vault that a program consumes unattended; never cache a person's login. One exception (Pablo, 2026-12-12): the Slack client sessions in `~/.cache/slack-chrome/`, which are his own login, kept under the same safeguards (directory 0700, files 0600, under `~/.cache`, which Time Machine excludes, outside Drive, agent reads denied). Moving them to the Keychain was considered and dropped: an item stored through the Keychain command-line tool is read back through it by any process running as Pablo without a prompt, and the same pair can be rebuilt from the Slack desktop app's store, so it would add only encryption at rest while the login keychain is locked.
- **Unattended programs renew their own sessions** (principle, 2026-10-09): a program that runs unattended obtains or renews its own session credentials. A recurring step where Pablo refreshes a cookie or token by hand is a defect to fix, not an operating procedure. Where a sign-in needs a code sent by email, the program fetches only that code through a narrowly scoped, separately tokened endpoint; never put whole-mailbox credentials in CI. Reference instance: The Hinge keeps its Substack session and signs in with the emailed code only when Substack refuses it (`~/repos/the-hinge/hinge/publish.py` `Substack`; session and code from the `hinge-substack-code` Worker, `signin/worker.js`). It signed in on every run until 2026-10-22, when Substack stopped sending codes ("Too many login emails"). Second instance (2026-10-24): the Slack client sessions read by `claude/bin/slack.py`, which were renewed by hand from the web client's token and `d` cookie many times (`slack-forethought` on 2026-10-16 and 2026-10-23; becas-aisar, baish and epoch on 2026-10-23). When Slack rejects the stored pair, `claude/bin/slack_chrome.py` reads the current `d` cookie from the Slack desktop app's cookie database (decrypting with the Slack Safe Storage key from the Keychain), derives the token from the workspace's `/ssb/redirect` page, verifies it and caches the pair in `~/.cache/slack-chrome/` (0600, plaintext at rest like the broker cache); the 1Password items are the fallback. Until 2026-12-11 it read Chrome's cookie database with the Chrome Safe Storage key, which can decrypt any Chrome cookie; the Slack Safe Storage key unlocks only the Slack app's cookies, and the Chrome Safe Storage grant is no longer used: Pablo revoked it on 2026-12-12 (the item had been open to all applications; it now asks before any application but Chrome reads it). Not yet compliant (TODO): the Google OAuth refresh tokens, regenerated by hand with `update-gworkspace-refresh-token` after `invalid_grant` (see `google-services.md`); other instances still to be swept.
- **Read credentials on use, not at load time** (principle, 2026-10-28): a long-running program (above all Emacs) reads a credential when it needs it, not once when it starts or loads a package. A read at load time that fails because 1Password or the network is unreachable leaves the value nil for the whole session, although `auth-source-extras-op-get` retries on the next call. In Emacs, pass a function wherever the package accepts one (gptel's `:key` and `gptel-api-key`, `fatebook-api-key-function`), e.g. `(lambda () (auth-source-extras-op-get ITEM FIELD 'tlon))`; where it accepts only a string, set the value when the feature is first used rather than in `:custom`. First instance: gptel's keys were read at load while the network was down on 2026-10-26, so Claude model discovery failed until the keys became functions (`9a1fbaab8`). A job that must read a credential at startup or on a long schedule (Claude model discovery runs at enable and then daily) retries a failed read within minutes, with backoff, rather than waiting for its next scheduled run: on 2026-11-08 the tlon reads timed out under host load at startup, and discovery would have stayed failed for 24 hours (gptel-extras now retries after 5, 15, then every 60 minutes). Not yet compliant (TODO): the other `auth-source-extras-op-get` calls in `emacs/config.org` evaluated at load (org-gcal, grip, gdocs, go-translate/DeepL, dall-e-shell, the movie/book APIs, annas-archive, signal, erc, slack teams, esi-dictate, spofy, mercado-libre).
- **Epoch 1Password bootstrap token** (Epoch is a former employer; this entry goes when Pablo deletes his Epoch credentials): the read-only Automations service-account token lives in the login Keychain as `op-service-account/epoch-automation`, where `op-automations @epoch` reads it. Do not generalize this to other Epoch runtime secrets. The sole sanctioned exception (Pablo, 2026-10-05) is the model-sync writer token, `op-service-account/epoch-model-sync`: a separate service account with read and write on Automations, read only by the `op-item` adapter in automations-dashboard's `scripts/sync_models.py` to set `*_model` text fields (pr-review's model IDs). It is deliberately not reachable through `op-automations`, so agent shells gain no promptless write path into Automations.
- **Forethought secrets** (Pablo, 2026-10-10): by default they go in the Forethought account (`forethought.1password.eu`), vault `Employee`, and are read interactively with `op-desktop read --account forethought.1password.eu "op://Employee/<item>/<field>"` (one Touch ID prompt per 10-minute idle window).
- **Item titles must be valid in `op://` references**: no parentheses.
- **A Forethought secret lives only in Forethought's 1Password** (Pablo, 2026-11-18, replacing the earlier exception that put unattended Forethought credentials in the personal `Automation` vault): one a program reads unattended goes in a Forethought `Automation` vault read by a Forethought service account, never in another account's vault. Programs read that vault with `op-automations @forethought` (Emacs: `auth-source-extras-op-get ITEM FIELD 'forethought`), through a read-only service account that sees only that vault and whose token the broker takes from the login Keychain entry `op-service-account/forethought-automation`. Writes go through `op-desktop --account forethought.1password.eu` (Touch ID). Where an item in `Automation` is a copy of one in `Employee`, a rotation updates both and runs `cache forget`.
- **BAISH/FIAS secrets** (2026-10-20): BAISH has no 1Password account of its own, so a BAISH credential a program reads unattended goes in the personal `Automation` vault as its own item named for BAISH.
- **Vault inventory**: the items the Forethought and BAISH vaults hold, with their fields, readers and copies, are listed in `secrets-vaults.md` in this directory, not here. That file is encrypted with git-crypt because this repository is public; read it for an item's name or for what a rotation touches, and never copy its contents into a tracked plaintext file, a commit message or a log.
- **Anna's Archive** (Pablo, 2026-11-28): Pablo's own membership, so the original is the `credential` field of the item `annas-archive` in the personal `Automation` vault; the item's notes list every reader and copy. Readers: `lib/python/paper_fetch.py` (behind `bin/paper-fetch`: the `download-paper` skill, the stafforini.com nightly PDF job and the Forethought corpus engine's `local.py`, which reads it on Pablo's Mac under a ph-ps exception) and `annas-archive.el` (via `auth-source-extras-op-get ... 'personal`); each reads it in-process, never prints it, and sends it only to `annas-archive.*` hosts. Copies in Epoch's account, which a rotation must update, are listed in `secrets-vaults.md`. Until 2026-11-28 the original was in the Tlon `Automation` vault (fields `password` and `credential`, both the key); that item is now in the Tlon account's Archive. Every reader shares one fast-download quota per 18 hours; paper-fetch's callers split it with budget groups in `~/.config/paper-fetch/budgets.json`, and media-mentions, which runs on GitHub's runners and cannot see that ledger, has its own cap. The fast-download API answering `Not a member` is an account state (lapsed paid membership), not a key problem.
- **Account-specific MCP secrets**: placement rules live in `context/mcp-servers.md`; treat resolved values as secrets and never print them.
- **Rotating the `gh` login deletes keys added through it** (2026-11-17): GitHub deletes every deploy key added with an OAuth app's token (such as `gh`'s "GitHub CLI" grant) or a personal access token when that grant or token is revoked. On 2026-11-13 revoking "GitHub CLI" to rotate the token deleted all eight Forethought deploy keys and broke the corpus updates and Will's session sharing for three days. Add deploy keys on the repository's web page (Settings → Deploy keys), never with `gh repo deploy-key add` or the API. Before revoking a `gh` or token grant, list the keys it added (the web page says "Added by GitHub CLI") and re-add them on the web page first.
- **Private GitHub file fetch**: `gh api contents` returns `download_url` with an inline `?token=...`, which the Bash secret hook rightly blocks for `curl`. Use the base64 content path instead: `gh api repos/OWNER/REPO/contents/PATH --jq .content | base64 -D > out`. For files >1 MB, use `gh api repos/OWNER/REPO/git/blobs/SHA --jq .content | base64 -D` or `gh api --paginate`.

## 1Password from an agent shell

Invoking 1Password through the brokers is the normal way to use a secret; what
the guard forbids is printing one. `claude/hooks/lib-op-policy.py` (which the
guard engine's `agent_guard.policies.secret_leak` loads for both Claude and
Codex) classifies every broker command and allows only these shapes, denying
everything else including shapes it cannot place:

- `op-automations run --env-file F -- <program>`: injected values are masked in
  the program's output; the program may not be a shell or an environment
  dumper (`env`, `printenv`, `set`, `export`, `declare`, `typeset`), and no
  `OP_*` variable may be set on the command (`OP_RUN_NO_MASKING` disables
  masking). Because `F` is usually a `.env.op`, the sensitive-file guard also
  inspects this shape: the only composition it accepts is an optional leading
  `cd DIR &&`, leading `VAR=value` assignments (quoted values allowed) and file
  redirects; a `;`, `||`, pipe or `$(…)` anywhere else denies.
- `X=$(op-automations read REF)` used by a non-printing command in the same
  call; `read REF > file`; `read REF | pbcopy` / `gh secret set` / `wrangler
  secret put` / `ssh-add -` / `docker login --password-stdin`. The GitHub
  write guard accepts the `gh secret set` pipe only as exactly
  `BROKER read REF | gh secret set NAME -R OWNER/REPO` with a literal,
  allowlisted repo and nothing else in the command.
- `op-automations` takes its account selector first (`@personal`,
  `@tlon`, `@forethought`, `@epoch`); the guard strips it and applies the same shapes, so
  `op-automations @personal read REF > file` passes and a bare
  `op-automations @personal read REF` is denied. Any other `@…` is denied.
- `op-automations @ACCOUNT cache read [--ttl D] REF` takes the same shapes
  as `read` (no `--out-file`); `cache forget REF` prints nothing and passes.
  The cache directory itself (`…/op-automations/cache`) is a sensitive path:
  reading, grepping or naming it in a command is denied.
- Clipboard → 1Password goes through the audited wrapper `op-clipboard-store` (pass `--token` for API tokens, so a terminal-wrapped copy with an inserted space is refused)
  (dotfiles `claude/bin`): shape check, `op-desktop item create|edit`, read-back,
  and only the `op://` reference on stdout. `pbpaste` itself stays denied in
  every agent-shell shape; a protected tool *name* is allowed only as a plain
  argument of a read-only text tool (`grep -rn pbpaste docs/`, `git log -S pbpaste`),
  see `claude/hooks/lib-inert-mentions.py`. A bare `read`,
  `read 2>/dev/null`, `read | cat`, `> /dev/stdout`, `>&2`, or `echo "$X"`
  afterwards is denied.
- `item get|list … | jq <filter>` where the filter names only metadata keys
  (`id`, `title`, `category`, `vault`, `fields`, `label`, `purpose`, `type`,
  `tags`, `state`, timestamps) and every output ends in one of them:
  `[.fields[] | {label, type}]` or `.[] | select(.title == "x") | .id`, never a
  whole field or item (`.fields`, `{title: .}`, a `select()` with nothing after
  it). The guard reads a small part of jq (`_JqFilter` in `lib-op-policy.py`) and
  refuses other functions, variables, `if`, and options such as `-f` and `-R`.
  `jq .`, `.fields[].value`, `to_entries` and `--fields`
  are denied, and so are `urls`/`href` (a URL field has held a key). The denial
  names what was rejected. Or redirect the JSON to a regular file.
- `SUBCOMMAND --help`, `command -v op-automations` (not `which` or `type`), and
  `account get … | jq` with only `.state`, `.type` or `.name`.
- `document get … --out-file F`, `inject … --out-file F`; `item create|edit`
  without `--format`; `item delete --archive`, `document create|edit`, `document delete --archive`, `vault
  create`; `whoami`, `vault|user|group list|get`, `vault user|group list`, `vault user grant|revoke`,
  `group user list`, `account list`, `service-account ratelimit`, `document list`, `item template
  list|get`, `--status`, `--stop`.
- `op-desktop item share … --emails ADDRESSES`: a link restricted to named
  recipients opens only after they confirm a code sent to their address, so
  printing it leaks nothing. This is the standard way to hand someone a
  secret; sending the link is still a separate step Pablo approves.

Denied by name: `--reveal` anywhere, `item share` without `--emails` (the
link opens for anyone holding it), `signin` (`--raw` prints a
session token), `environment read`, `service-account create`, `connect …`,
`events-api create`, brokers inside `bash -c '…'`/`eval`, a broker named
anywhere in an interpreter program (a `python3 -` or `node` heredoc,
`python3 -c`, `perl -e`…) unless it is a recognized pathlib document edit or
Python that provably runs nothing (`agent_guard/inert_python.py`), and raw `op`
started from such a program. The Keychain and clipboard tools follow the same
rule in heredocs and in inline code (`agent_guard/inline_code.py`). Also denied:
variable or
`command -v` indirection, process substitution, and raw `op` in any spelling
(Touch ID routing, next section). Reading a broker's *source* is fine: a
broker path handed to a read-only text tool (`cat bin/op-automations`,
`sed -n 1,50p ~/repos/dotfiles/bin/op-automations`) passes unless that
stage is piped into a shell or interpreter. The policy and its residual risks are in
`docs/plans/2026-09-02-secret-guard-op-output-policy.md`; the case
table is `tests/test_op_policy.py`.

## Minimizing 1Password biometric prompts

Desktop-gated `op` operations (any write, and reads outside the owner's automation vault: `Automation` in the personal, Tlön and Forethought accounts, `Automations` in Epoch's) cost the user one Touch ID approval **per shell invocation**. Treat each prompt as a real interruption of the user and design around it.

**Why this happens** (1Password's [app-integration security model](https://www.1password.dev/cli/biometric-security/), confirmed against the desktop app's own logs on 2026-07-28): on macOS an authorization is identified by the **controlling terminal — the tty plus its start time** — and survives 10 minutes of inactivity, 12 hours maximum, extending to every sub-shell in that terminal. It is revoked outright whenever the app locks, which `AutoLockMonitor` does on screen lock or sleep. Agent tool calls run each command in a shell with **no controlling terminal at all** (`tty` returns "not a tty"), so every invocation presents a new session identity and re-authorizes. Those repeat prompts are pure waste: the app log shows each one driving a system-unlock challenge that returns `NoNewAccountsUnlocked`, because the vault was already open.

- **Routing is automatic in zsh; scripts must still name a wrapper.** `shell/shims/op` routes each invocation by target — `op://Automations/…` and `--vault Automations` to `op-automations @epoch`, everything else to `op-desktop` — and `.zshenv` defines an `op` function that reaches it regardless of PATH. The function matters because the Claude Code and Codex Bash tools source a snapshot ending in a frozen `export PATH=…` that places `/opt/homebrew/bin` ahead of `shell/shims`; PATH order alone loses there, function definitions survive. **Child processes inherit neither**, so a script that shells out must name `op-desktop`/`op-automations` itself. A bare-CLI child process inherits the service-account context, which cannot read personal vaults, so a personal `--op-ref` from such a process produces a stray prompt and then a lookup failure. `tests/test_op_routing.py` fails on any bare-`op` caller or absolute-path invocation, so give a new caller the same routing property or have it call `op-desktop` or `op-automations` itself. Note an ambient `OP_SERVICE_ACCOUNT_TOKEN` is deliberately *not* honoured for personal-vault requests — passing it through converts a routable request into an authorization failure.
- **Use `op-desktop` for every desktop-gated operation.** It keeps one detached broker process that owns a real pty and runs each `op` command inside that session, so they all share a single authorization: one prompt per 10-minute idle window instead of one per command. It forwards protected stdin through its mode-0600 broker socket, so piped item templates are supported. It does not extend 1Password's limits, it just stops us discarding the session between commands. **Measured 2026-07-28:** five `op` commands across four separate agent shells produced *one* biometric challenge in the 1Password log, against five before.
- **Inventory first, then batch.** List every desktop-gated operation the task will need (non-printing reads of personal vaults, item creates/edits, share links) before starting. Use `op-desktop` for each in an allowed shape; the broker keeps them in the same authorization window.
- **Never `op signin --force`.** It discards any live session and forces re-auth. `op-desktop` reuses its broker session automatically. If the broker is unavailable, stop and repair it rather than bypassing it with raw `op`.
- **Prefer the promptless path when placing secrets.** Agents run read-only operations on an automation vault through `op-automations @ACCOUNT`, which injects that account's read-only service-account token without a Touch ID prompt; a deliberately biometric operation against another vault uses `op-desktop`. Raw `op`, Keychain, and clipboard commands are blocked in agent shells, and broker commands must take one of the non-printing shapes above. The shell shim refuses to fall through when the broker is missing. If an automation needs to consume a secret repeatedly, weigh placing it in its owner's automation vault at creation time; reserve `Employee`/other vaults for credentials only humans consume.
- **Warn before prompting.** Tell the user a Touch ID prompt is coming before running the command, so they're at the keyboard — a timed-out prompt means a retry, which is another prompt.
- **Steady state should be silent.** Prompt bursts are acceptable during one-time provisioning; if routine operation of an automation requires recurring biometric approval, that's a design smell — restructure so runtime reads come from the owner's automation vault.

## Epoch 1Password vaults

Epoch was Pablo's employer until November 2026. Its vault topology, what each
vault holds, ownership, and the "where does a new secret belong" rules were
Epoch project documentation, kept in the Epoch workspace (its `epoch-vaults` and
`store-secret` skills), not here. The `@epoch` broker selector, the Keychain
tokens above and the other Epoch entries in this file stay only until Pablo
deletes his Epoch credentials, and go with them.

They are deliberately not restated in this file. This repository is public, and
a description of a former employer's vault layout, its finance and vendor credential
locations, and who owns each vault is an operational map of someone else's
organization. The routing rules above are all an agent needs to pick the right
wrapper; the placement rules belong to the workspace that owns them.

## GitGuardian alerts on scraped third-party data

Raw data copied from public third-party sites (for example tangodb's
`backend/data/<source>/`) is never edited to remove strings that look like
secrets, such as share keys inside scraped URLs. Instead, each such repository
gets a GitGuardian filepath exclusion that covers only its scraped-data folder
and applies only to that repository (Settings > Secrets detection > Filepath
exclusions). Incidents already raised there are ignored with reason
`low_risk`, after checking that the matched string is third-party public
content and not ours. Real credentials never go in those folders. Current
exclusions: tangodb `backend/data/**` (owner, 3 Dec 2026).
