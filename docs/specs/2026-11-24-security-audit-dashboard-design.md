# security-audit dashboard

Spec for a local dashboard in the `security-audit` skill
(`macos/.claude/skills/security-audit/`, mirrored under `macos/.codex/`).

## Goal

One page lists every security recommendation the skill carries. From it the
owner can: see which are already in place, connect the access the checks
need, have the system scanned, tick the remaining ones they want, have the
agent implement those it can, and get click-by-click steps for the ones only
they can do.

## Decisions (fixed)

Approved by Pablo on 2026-11-24.

1. The page is served on `127.0.0.1` by a script in the skill, not published
   as a hosted artifact: it lists open weaknesses.
2. The buttons work only inside a skill run: the page signals the running
   agent session. No standalone page that launches a headless agent.
3. A ticked box is approval to make that change. A fixed manual-only list
   stays manual whatever is ticked (anything that can lock the owner out or
   cannot be undone).
4. Coverage is every item in the profile: the Essential items of the
   Personal Security Checklist plus the skill's own checks.
5. This spec is reviewed once (`request-review`) before building.
6. The skill is public. Nothing here assumes one person's setup: profile
   location and device list are configuration. Machine-specific state stays
   in the private profile, never in the skill.

Also approved by Pablo on 2026-11-24, after reading this spec's first draft:

- The profile gains an `ID` column and a row for every catalog item.
- Profile path and device list live in a private config file; `SKILL.md`
  names the config file, not a path.
- The command that opens the page is configuration (Pablo's opens a private
  browser window, where extensions do not run).
- The manual-only list under "Catalog" below.
- A third label, "I prepare, you run", for changes that need sudo or a
  typed password.
- An "I've done this" button on manual rows.
- Scan per domain as well as "Scan everything".
- Apply is tested end to end on a synthetic profile only; the real run
  verifies the page, connector status and a one-domain scan.

Author's design choices (each with its reason):

7. The Markdown profile stays the only record of state. No second state
   file: two records drift.
8. Standard-library Python only, one HTML response with inline CSS and
   JavaScript, no external resource. The skill installs nothing.
9. The page is rendered from the profile on each request and never written
   to disk: no copy of the weakness list outside the profile.
10. Events from the page carry only catalog IDs and a fixed set of action
    names, never free text: nothing typed or injected into the page can
    reach the agent as an instruction.
11. The agent, not the server, performs every scan read and every change.
    The server only renders, queues events and edits profile rows on the
    agent's command: the skill's safety boundaries keep applying unchanged.

## Parts

### Catalog (`references/catalog.json`, public)

The list of recommendations. One entry each:

- `id`: stable, dotted (`machine.filevault`, `accounts.root.2fa`).
- `domain`, `group`, `title`, `why` (one line).
- `checklist`: titles of the Personal Security Checklist items it carries
  (may be empty for the skill's own checks).
- `kind`: `check`, `hardening` or `interview`, as in
  `references/checklist-coverage.md`.
- `per`: absent, or the kind of thing the item repeats for (`account`,
  `device`, `messenger`). A repeated item has one profile row per instance.
- `read`: how its state is established: `script` (a read-only local command
  the scan script runs), `agent` (a read the session makes through a
  connector), or `ask` (only the owner's answer).
- `requires`: connector IDs the read needs (below).
- `fix`: who can make the change: `agent`; `prepared` (the agent prepares a
  script or opens the page, the owner launches it or types a password);
  `manual` (only the owner, with steps); `manual-only` (the fixed list of
  decision 3); `none` (interview items: nothing to implement).
- `ref`: the reference file and heading that explains the check and remedy.

The catalog holds no how-to: that stays in the references. A test asserts
that every Essential item in `checklist-coverage.md` appears in at least one
entry's `checklist`, that every `ref` resolves to an existing heading, and
that every section heading of the six domain references is the `ref` of at
least one entry or sits in the test's explicit list of non-check sections
(how-to, severity guidance, maintenance).

`manual-only` covers, at least: turning a second factor on or off, adding or
removing passkeys or security keys, recovery keys, contacts, emails and
phones, Advanced Data Protection, changing the password of a root account,
deleting or closing an account, FileVault on or off, erasing a device,
Lockdown Mode. The server refuses an Apply for such an ID.

### Configuration (private)

`~/.config/security-audit/config.json`, overridable by
`SECURITY_AUDIT_CONFIG`. Keys:

- `profile`: path of the profile file.
- `connectors`: list of `{id, kind, label, probe?, steps?}`. Kinds: `op`
  (password manager CLI), `browser` (an agent-driven signed-in browser
  profile), `adb` (an Android device), `web` (an admin page such as a router
  or NAS), `ssh` (a remote target). `probe` is an optional read-only command
  whose exit status says connected; `steps` overrides the default
  how-to-connect text.
- `devices`: list of `{id, label, connector}`: the phones, tablets and other
  machines the audit covers, each naming the connector that reaches it. A
  row of a `per: device` item must use a device `id` as its instance; its
  reads and changes go through that device's connector only.
- `browser_open`: the command that opens the dashboard URL.

Without a config file the script stops with a message telling the agent to
create one with the owner; it never guesses a path.

### Profile format (private)

The profile keeps its Markdown tables and prose. Each table gains a first
column `ID`: a catalog ID, with `:instance` appended for repeated items
(`accounts.money.2fa:paypal`). Every catalog item has at least one row;
items never established get a row with state `unknown`. Rows whose ID is
not in the catalog are shown under "Other" and never dropped.

A **row ID** is the catalog ID plus the optional instance
(`[a-z0-9-]+`). Events, `set`, `progress` and scan results all name row
IDs, so two instances of one item are handled independently.

Migration of an existing profile is done once by the agent and checked by
`check-profile`, which reports rows without an ID, IDs not in the catalog,
catalog items without a row, and `per: device` instances that are not
configured devices. `check-profile --against OLD` also confirms that every
row of the old file survives with all its cells unchanged apart from the
new column. "Other" must be empty after migration unless the owner keeps a
row there on purpose.

The script reads rows by ID and rewrites only the one row it is asked to
set, leaving the rest of the file byte-for-byte unchanged. A row it cannot
parse is reported on the page and in the scan result, never skipped
silently.

Profile state to page state:

| Profile | Page |
|---|---|
| in place | done |
| partly, not in place | to do, or needs you when `fix` is `manual`/`manual-only` |
| unknown | unknown |
| accepted, deferred | decided (collapsed; shown with the decision's date) |
| n/a | not applicable |

### Script (`scripts/dashboard.py`)

- `serve`: starts the server on `127.0.0.1`, random free port, prints the
  URL, opens it with `browser_open`. Run as a background task of the
  session. Exits on `stop`, when the session's process is gone, or after 12
  hours.
- `wait [--timeout N]`: blocks until the page sends an event, prints it as
  one JSON object and exits. The agent runs it with the host's waiting
  mechanism and, after handling the event, runs it again.
- `scan-local [--domain D]`: runs the `script` reads and prints one JSON
  observation per row (`id`, `state`, `note`, or `not-checked` with the
  reason). Read-only, no sudo, bounded waits, output filtered as the skill's
  safety boundaries require. Changes nothing, the profile included.
- `checked ROW --result ok|not-checked [--reason TEXT]`: records this run's
  scan coverage for a row. Coverage is run state, separate from the profile:
  a read that failed leaves the row's state, date and basis untouched, and
  the page shows the row as "not verified this run" with the reason. Only a
  successful read is followed by `set`.
- `flag ROW --note TEXT`: marks a decided row whose supporting fact changed,
  so the page shows it open for reconsideration (the skill's existing rule).
- `check-profile [--against OLD]`: see "Profile format".
- `set ID --state S --basis B [--note TEXT]`: rewrites that row with today's
  date. The one write path for the profile, used by the agent after any
  observation, answer or change.
- `connector ID --status connected|missing [--detail TEXT]`: records a
  connector's status for the page (for kinds only the agent can probe).
- `progress ID --status running|done|failed|skipped [--detail TEXT]`: shows
  per-item progress on the page during a scan or an apply.
- `stop`.

Run state (port, token, event queue, connector and progress status) lives in
a mode-0700 directory under the user's cache directory, removed on `stop`.

### Server safety

- Binds `127.0.0.1` only. Rejects any request whose `Host` is not
  `127.0.0.1:PORT` (DNS rebinding).
- A random token in the URL sets an `HttpOnly`, `SameSite=Strict` cookie and
  redirects to a token-free URL; every later request needs the cookie.
- `POST` needs a matching `Origin` and a JSON body that validates: action in
  `scan`, `apply`, `told-done`, `ask`, `recheck-connectors`; row IDs present
  in the profile with a catalog entry; `apply` rows not `manual-only` and
  not already done.
- No CORS headers; `Content-Security-Policy: default-src 'none'` plus the
  inline script and style by nonce; `Cache-Control: no-store`.
- Profile text is HTML-escaped; notes are never interpreted as markup.

### Page

- **Setup**: one line per configured connector: connected or not, the steps
  to connect it, and how many recommendations wait on it. "Recheck" button.
- **Recommendations**: grouped by domain and group. Each row: state, title,
  why, the profile note, as-of date and basis, and a label: "I can do this",
  "I prepare, you run", "only you can do this". Filters by state. Counts per
  state at the top.
- **Scan**: per domain, and "Scan everything". Sends `scan` with the domain.
- **Choose**: a checkbox on every row that is to do or unknown-but-fixable.
  Manual rows get "I've done this" instead (`told-done`). A decided row
  (accepted or deferred) has a "Reopen" checkbox: ticking it is the owner's
  request to act on it after all, and it then goes through Apply like any
  other row.
- **Questions**: rows read by `ask` that are still unknown are counted per
  domain with an "Ask me these" button (`ask`). The questions and answers
  happen in the conversation, never in the page.
- **Apply**: sends `apply` with the ticked IDs. The page then shows progress
  per item and, at the end, the remaining manual list with steps.
- The page polls the server every few seconds and re-renders when the
  profile or run state changed. Ticks are kept in the page across refreshes.
- Light and dark, usable at phone width, no framework.

### Skill flow (`SKILL.md`, new "Dashboard" section; selector `--dashboard`)

1. Update check and profile read, as in every run.
2. `serve` in the background; probe connectors (`probe` commands by the
   script, the rest by the agent) and report each with `connector`.
3. Loop on `wait`:
   - `scan`: run `scan-local`, then the `agent` reads for that domain per
     the references, for connected connectors only. `set` each result.
     Record `checked` for every row attempted. A row whose read failed or
     whose connector is missing keeps its profile entry as it was and is
     reported `not-checked` with the reason.
   - `apply`: state in the conversation which items were received. For each:
     read the reference (and `remediation.md` for accounts), make the change
     within the existing guard policy, verify by reading the state back,
     `set` it, report `progress`. A `prepared` item is carried to the
     owner's single action. A failed or unverified item is reported as
     failed, never set done.
   - `ask`: put the unknown `ask` rows of that domain to the owner in one
     numbered list in the conversation, as the habits reference prescribes,
     and `set` each answer with basis `told`.
   - `told-done`: `set` in place, basis `told`; when the item has a read the
     session can make, make it and record `seen` or report the mismatch.
   - `recheck-connectors`: probe again.
4. On the owner's "finish" (in the conversation) or `stop`: the skill's
   existing tracking rules apply (TODOs for what remains, profile commit).

The audit's existing rules are unchanged: reads stay within the guard's read
policy, changes that weaken a control are never in the catalog, and nothing
the profile records as accepted is raised unless the owner ticks "Reopen"
or a fact behind the decision changed (then the agent says which fact and
uses `flag`).

## Out of scope

- Running without an agent session; remote access to the page; multi-user.
- New checks: the catalog indexes the checks the references already carry.
- Automatic TODO creation from page actions beyond the skill's current rule.

## Verification

- Unit tests (`tests/test_security_audit_dashboard.py`), synthetic fixtures
  only: profile parse and single-row rewrite (file otherwise unchanged),
  state mapping, catalog/coverage/ref consistency, event validation
  (unknown ID, `manual-only` apply, bad Origin, bad Host, missing cookie),
  HTML escaping of notes, `wait` delivering a queued event, two instances
  of one item applied and set independently, two synthetic devices bound to
  different connectors, a failed read leaving state and date untouched while
  the page shows "not verified this run", an `ask` answer updating its row,
  "Reopen" and `flag` on a decided row, `check-profile --against` catching a
  changed cell.
- Migration of the real profile passes `check-profile --against` the
  pre-migration file.
- End to end with a synthetic profile and a fixture catalog whose one
  `agent` fix writes a file in a scratch directory: a real browser loads the
  page, Scan ticks an item, Apply runs the fix, the row turns done after the
  read-back, a `manual-only` tick is refused.
- A real skill run on the owner's profile: page opens, connectors show
  their true status, a scan of one domain updates rows, and the profile diff
  shows only those rows changed.
- Both skill copies stay identical apart from their existing differences;
  paired-config checks pass; `macos/README.org` documents the dashboard.

## Review

Reviewed once by a Codex session on 2026-11-24 (commit `c4f77960f`). Six
findings, all accepted as defects and folded in above: row IDs for repeated
items; an `ask` path for interview items; scan coverage kept apart from
profile state; migration and own-check coverage verified; "Reopen" and
`flag` for decided rows; a `devices` list in the configuration.

## As built

Differences from the text above, found while building (2026-11-24):

- An `apply` event carries two lists: `rows` (changes the agent makes; the
  server refuses a `manual` or `manual-only` row there) and `manual` (rows
  the owner wants steps for; nothing is changed). This lets the owner ask
  for steps on a manual-only row without weakening decision 3.
- `probe-connectors` runs the configured `probe` commands; a connector
  without one is reported `agent-must-probe`.
- `progress` has a fifth status, `needs-you`, whose detail holds the steps.
- `scan-local` adds `advice` to each observation (`record`, `refresh`,
  `keep-decision`, `regressed`), comparing it with the profile entry.
- `serve` does not find the session's process by itself; it stops on `stop`,
  after 12 hours, or when the process given with `--session-pid` is gone.
