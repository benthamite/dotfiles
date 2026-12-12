# Google services setup

Pablo uses multiple human Google accounts plus a bot account, and accesses each via different tools.

## Accounts

| Account                                  | Purpose                       |
|------------------------------------------|-------------------------------|
| `pablo@epoch.ai`                         | Epoch account (Pablo left Epoch) |
| `pablo.stafforini@gmail.com`             | Personal account              |
| `pablo@forethought.org`                  | Forethought work account      |
| `email-triage@epoch.ai`                  | Email-triage bot account      |
| `pablostafforini@baish.com.ar`           | BAISH/FIAS account            |

## Tooling by service

Use the local Google tools below; the paragraphs after the table say which of them each account can use. They replace the former general-purpose Google Workspace MCP path for Pablo-owned agent work and share auth via the `GOOGLE_WORKSPACE_*` env vars (see "Auth" below).

| Service  | Tool | Notes |
|----------|------|-------|
| Docs     | `gdoc` CLI | `gdoc cat/find/edit/insert/info/share`. Pass the document's account; see "`gdoc` account" below. |
| Drive    | `gdoc` CLI | `gdoc find --account ACCOUNT --title --plain '<query>'`. |
| Gmail    | `claude/bin/gmail.py` | Subcommands: `query`, `get`, `raw`, `attachment`, `archive`, `draft`, `send`, `reply`, `send-draft`; `send`, `draft`, and `reply` support `--attach`. |
| Sheets   | `claude/bin/sheets.py` | Subcommands: `read`, `write`, `append`, `clear`, `add-sheet`, `delete-sheet`, `create`, `info`. |
| Calendar | `gcalcli-epoch` CLI | `gcalcli-epoch agenda/search/add/edit/delete`, with `--calendar '<name>'` to scope. |
| Slides   | none | Rare enough to handle ad-hoc via curl + Sheets/Drive APIs if ever needed. |

### `gdoc` account

`gdoc` reads and writes as one account per command: `personal`, `forethought`,
`baish`, `epoch` or `claude` (`gdoc auth --list`; the last two are on Epoch's
client, see "Auth"). Name it with `--account NAME`, before or after
the subcommand (`gdoc cat DOC --account forethought`), or with `GDOC_ACCOUNT`.
Without either, a command run from `~/repos/forethought` or
`~/repos/forethought-notes` uses `forethought` (stderr says so) and a command
run anywhere else uses the default, `personal`. `gdoc new` and `gdoc cp` are
the exception: in those folders they refuse until `--account` is given.
"Document not found" usually
means the account cannot see the document: the error names the account tried
and the others to retry with.

For the **Epoch** account (`pablo@epoch.ai`): Pablo no longer works at Epoch, so nothing defaults to it by intent; its tools stay documented here while the account and its grants exist. Docs/Drive: `gdoc SUBCOMMAND --account epoch`; Gmail and Sheets: `gmail.py --account epoch`, `sheets.py --account epoch`; Calendar: `gcalcli-epoch`.

For the **personal** account (`pablo.stafforini@gmail.com`):
- Docs/Drive: `gdoc SUBCOMMAND --account personal` (own OAuth token under `~/.config/gdoc/accounts/personal/`).
- Gmail: `gmail.py --account personal` (same CLI, separate refresh token; see "Auth" below).
- Sheets: `sheets.py --account personal` (same CLI, same token as Gmail).
- Calendar: `gcalcli-epoch` (it reads the personal calendar through the Epoch grant, as a shared calendar; no per-account flag).

The Forethought calendar (`pablo@forethought.org`) is shared with `pablo@epoch.ai` with write access (10 October 2026), so `gcalcli-epoch --calendar 'pablo@forethought.org'` reads and edits it.

`gcalcli-epoch` validates the canonical Epoch OAuth grant from 1Password and
atomically refreshes `/Users/pablostafforini/Library/Application Support/gcalcli/oauth`
before invoking the installed `gcalcli`. It refuses mismatched account identity
and never falls back to an independently cached grant. Renew the canonical grant
with `update-gworkspace-refresh-token --account epoch` when it is revoked.

The personal-account OAuth grants are against Pablo's personal GCP project `banded-arcana-514516-q0`, not Epoch's (see "Auth").

For the **email-triage bot** account (`email-triage@epoch.ai`), use
`gmail.py --account email-triage`. This account is only for email-triage
automation maintenance, bot mailbox checks, and related debugging. Do not use it
for Pablo's Epoch inbox, Pablo's personal inbox, Mercury receipts, or one-off
human-account email work.

For the **Forethought** account (`pablo@forethought.org`), use the dedicated
Forethought Chrome profile (browser discovery label `forethought.org`) for
authorized browser work. Gmail and Calendar access were verified on 29 September
2026. Forethought Gmail is synced into mu4e by `bin/gmail-maildir-sync --account
forethought` (mail scope only, granted 10 October 2026; see "Auth" below).
Docs/Drive: `gdoc SUBCOMMAND --account forethought` (own token under
`~/.config/gdoc/accounts/forethought/`, Drive and Docs scopes, granted 10 October
2026; re-auth with `gdoc auth --account forethought --domain forethought.org`).
Calendar: `gcalcli-epoch --calendar 'pablo@forethought.org'` (shared calendar; see above).
The other mapped Google CLIs (`gmail.py`, `sheets.py`) have no
Forethought credentials; do not assume `--account forethought` works there or
route work through Epoch/personal credentials. Some older documents were shared with the personal account; use
that account only where the task explicitly calls for that access. Profile and
Notion-account distinctions are recorded in `service-access.md`.

Claude Code does not load the claude.ai Gmail, Calendar or other hosted
connectors (`disableClaudeAiConnectors`; see `mcp-servers.md`). Use the local
tools above.

For the **BAISH/FIAS** account (`pablostafforini@baish.com.ar`), use
`gdoc SUBCOMMAND --account baish` for Docs/Drive (own token under
`~/.config/gdoc/accounts/baish/`, Drive and Docs scopes, granted 18 October
2026; re-auth with `gdoc auth --account baish --domain baish.com.ar`). It reads
the BAISH Workspace and the FIAS folders Eitan shares inside `@baish.com.ar`,
including the FIAS legal folder and the legacy BAISH tree. Browser work uses the
`baish` Chrome profile (`baish.com.ar`), which also holds the `fias` Claude
account's extension. Gmail and Sheets: `gmail.py --account baish` and
`sheets.py --account baish` (scopes `gmail.modify` and `spreadsheets`, granted
20 October 2026). Calendar has no BAISH credentials.

## Google Docs browser body edits

Google Docs edits are externally visible. Do not use this protocol as approval
to edit a shared doc; it only describes how to perform browser body edits after
the normal approval boundary has already been satisfied.

For approved Google Docs browser body edits:

- Never use `Cmd+A` in the document body during browser automation.
- After opening find with `Cmd+F` and before typing, screenshot and verify that
  focus is in the intended find field or document body target.
- Click checkboxes or table cells only at coordinates confirmed in the
  immediately preceding screenshot.
- Select table or body text only with scoped gestures, such as triple-clicking
  inside a single table cell. Before applying formatting, verify by screenshot
  that the selection is contained in the intended cell or text range.
- If any unexpected text change occurs, press `Cmd+Z` immediately and stop
  instead of continuing the edit batch.

After browser body edits, verify content integrity at the revision level: export
the last pre-session revision and the current document as `text/plain`, then
byte-compare the exports. A plain-text compare catches body content damage, not
all formatting damage; when checkbox state, strikethrough, or similar formatting
matters, also check an export format that preserves it, such as Markdown or
HTML.

## Google Docs read-only inspection caveats

For read-only Google Docs inspection, treat Drive API exports as the reliable
source for document body state. `gdoc cat` and `gdoc info` can be convenient
orientation tools, but do not use their output alone for content-change claims.

- Use HTML export to locate inline comment anchors, including inline `[letter]`
  markers.
- Use Markdown export to preserve and check checkbox state (`- [ ]` / `- [x]`)
  and strikethrough (`~~`).
- For read-only inspection, resolved comments are absent from body exports, so
  the absence of a comment in an export does not prove that the comment was
  never present.
- Treat `gdoc` "edited by X" or since-last-interaction banners, and `gdoc info`
  word counts, as unreliable signals for content-change claims.
- Verify real content edits with Drive revisions plus per-revision export
  byte-compare.

Re-check each caveat above against the installed `gdoc` before relying on it
for a content-change claim (they were confirmed on an old release); the
export-and-byte-compare method above is version-independent and is the
reliable path regardless.

## Editing Google Docs

Pick the command by the kind of change (confirmed on gdoc 0.21.0, 11 Oct 2026):

- **Text within one paragraph:** `gdoc edit DOC OLD NEW`. It replaces plain
  text only: replacing a heading's text drops the heading style, it cannot
  match across paragraphs, and deleting a list item's text leaves an empty
  bullet.
- **Anything structural** (headings, deleting or moving bullets or sections):
  `gdoc pull DOC FILE.md`, edit the file, then `gdoc push FILE.md`. The pulled
  file carries `gdoc:` frontmatter that binds it to its doc, and headings,
  lists and italics survive the round trip. On a multi-tab doc, `push` and
  `write` without `--tab` would collapse the tabs into one and need
  `--force-collapse-tabs`; use `write --tab` or `insert` there instead.
- **Never rebuild a doc from `gdoc cat` output.** `cat` prints a status banner
  on stdout whose shape varies ("--- no changes ---" or a multi-line
  change summary), so stripping it by pattern can silently drop the body.
  It also appends the doc's comment threads, which are not part of the body:
  `write` and `push` refuse a file that carries them. Where a project's rules
  have you read a tab, edit it and write it back, read it with
  `cat --no-comments` (stdout then holds the body alone when redirected).
- `write` and `push` replace the whole doc (or tab). The local launcher
  refuses an empty source file, frontmatter aside; pass `--allow-empty` only to
  clear a doc deliberately. After any whole-doc upload, `pull` the doc again
  and diff it against the file you sent.
- **A whole-doc or tab upload inherits the style of the last paragraph** it
  replaces (gdoc 0.21.0, 23 Oct 2026): if the doc or tab ends with a list
  item, every uploaded paragraph, headings included, comes out as a bullet.
  Before such a write, check whether the target ends with a list item; if it
  does, use `edit`/`insert` instead, or first remove that item's bullet in the
  browser.
- **`gdoc edit` resets inline formatting across the whole paragraph** it
  touches (bold labels, italics), even far from the replaced text. The
  replacement accepts Markdown, so make the old text span every formatted run
  in the paragraph and restate them (`**Label.** … *term* …`) in one edit; a
  second edit to restore one run resets the others. Re-read the paragraph
  with `cat` afterwards.
- **Tables from Markdown** (`new --file`, `write`, `push`) get fixed column
  widths that minimise each table's height; the local extension does this
  after the upload (9 Nov 2026). For an older doc, or after editing a table's
  text, run `gdoc fit-tables DOC` (`--dry-run` to see the widths first; it
  leaves tables with hand-set widths alone unless given `--refit`).
- "doc changed since last read" means gdoc has no record of a read since the
  last change; re-read with `pull` or `cat`, check nobody else edited, and
  retry. Do not reach for `--force` to get past it.

## Reading comments and suggestions

"Process the comments on a doc" means every feedback thread in the doc's
comment panel: plain comments *and* suggestions, with their replies. Read them
through the Google APIs via `gdoc`, never by assuming one command covers both.

- `gdoc comments --all DOC` calls the Drive API (`comments.list`). It returns
  plain comments and their replies only. It does **not** return suggestion
  threads or replies posted on suggestions. On 2026-09-24 it returned 1 thread
  for a doc whose panel held 11; the rest were suggestions with replies.
- `gdoc structure --suggestions-view-mode suggestions_inline DOC` calls the
  Docs API (`documents.get`) and returns pending suggestions as
  `suggestedInsertionIds` / `suggestedDeletionIds` on the affected text. It
  does not return who made the suggestion or any replies.
- Suggestion threads with authors and replies come only from the Docs API's
  Developer Preview comments view: `documents.get` with
  `commentsViewMode=COMMENTS_VIEW_MODE_INCLUDED`, `includeTabsContent=true`
  and `suggestionsViewMode=SUGGESTIONS_INLINE`. It works only for an OAuth
  client whose Cloud project is enrolled in the Workspace Developer Preview.
  `gdoc`'s client project (`573541886075`) was not enrolled on 2026-09-24,
  so Google rejected the request with `Unknown name "comments_view_mode"`;
  Pablo applied for enrollment that day (access email `pablo@epoch.ai`).
  Once confirmed, the same request should return the threads. `gdoc` uses this field
  only as a probe before suggest-mode writes and has no read command for it.
- Until that project is enrolled, the full thread list is not available through
  any API. Fallback (explicitly labeled): read the doc's comment panel in
  Chrome ("Show all comments"; the list renders only as it is scrolled, so
  scroll through it, expanding "N more replies"). State in the result that the
  API path was unavailable.
- A suggestion survives as a thread even after its anchored text is deleted
  ("Original content deleted"), so a doc whose body is overwritten by
  automation keeps the threads but loses the text they were attached to.
  Summarize each thread's proposed change from the thread itself.

## Auth

**Two OAuth clients (2026-11-12).** The personal, Forethought and BAISH accounts use "Pablo Google tools desktop", a Desktop client in Pablo's personal GCP project "Pablo Google tools" (`banded-arcana-514516-q0`, owned by `pablo.stafforini@gmail.com`, External, In production, unverified). The Epoch account keeps Epoch's "Claude Code Gmail" client in `claude-code-gmail-490520`, because `pablo@epoch.ai` is enrolled in Advanced Protection, which blocks any app outside Epoch's own projects (`Error 400: policy_enforced`). The personal accounts left the Epoch project when Pablo left Epoch, so its owners hold nothing that reaches his personal data. `CLIENT_OP` in `_gworkspace_auth.py` and `update-gworkspace-refresh-token`, and the `epoch` branch of `gmail-maildir-sync`, encode which account uses which client.

`gmail.py`, `sheets.py`, `bin/gmail-maildir-sync`, and the shared `claude/bin/_gworkspace_auth.py` helper resolve credentials as described below. Each account has its own refresh token, minted against its account's client. These variables are not globally exported from `.zshenv-secrets`; the wrappers accept explicit env vars for one-off overrides, but normally resolve values from the stores below:

| Var | Account | Purpose |
|---|---|---|
| `GOOGLE_WORKSPACE_CLIENT_ID` | personal, forethought, baish | OAuth client ID of "Pablo Google tools desktop"; `password` field of `google-workspace-client-id` in the personal 1Password `Automation` vault |
| `GOOGLE_WORKSPACE_CLIENT_SECRET` | personal, forethought, baish | its secret; `password` field of `google-workspace-client-secret` in the personal 1Password `Automation` vault |
| `GOOGLE_WORKSPACE_CLIENT_ID` / `_SECRET` | epoch | Epoch's "Claude Code Gmail" client; fields `client_id` and `client_secret` of `op://Automations/Google Admin OAuth - Staff Data` |
| `GOOGLE_WORKSPACE_REFRESH_TOKEN` | epoch | refresh token authenticated as `pablo@epoch.ai`; stored in 1Password at `op://Automations/Google Workspace OAuth - Pablo Epoch/credential` |
| `GOOGLE_WORKSPACE_REFRESH_TOKEN_PERSONAL` | personal | refresh token authenticated as `pablo.stafforini@gmail.com`; `password` field of `google-workspace-refresh-token-personal` in the personal 1Password `Automation` vault, injected by the local wrappers |
| `GOOGLE_WORKSPACE_REFRESH_TOKEN_BAISH` | baish | refresh token authenticated as `pablostafforini@baish.com.ar`, scopes `gmail.modify` and `spreadsheets`; `password` field of `google-workspace-refresh-token-baish` in the personal 1Password `Automation` vault (exception in `secrets.md`), used by `gmail.py` and `sheets.py` |
| `GOOGLE_WORKSPACE_REFRESH_TOKEN_FORETHOUGHT` | forethought | refresh token authenticated as `pablo@forethought.org`, scope `https://mail.google.com/` only; `password` field of `google-workspace-refresh-token-forethought` in the Forethought 1Password `Automation` vault (`op-automations @forethought`), read only by `bin/gmail-maildir-sync --account forethought` |

Pick the account with `--account epoch`, `--account personal`,
`--account baish` or `--account email-triage` on `gmail.py`; `sheets.py` takes
the first three. Both tools still default to `epoch` in code, from when Pablo
worked there, so pass `--account` for any other account. The wrapper exchanges the refresh token for an access token and
caches per-account at `/tmp/gworkspace-access-token-<account>.json`.
`bin/gmail-maildir-sync --account <epoch|forethought>` (code default `epoch`) injects
that account's address (`GMAIL_SYNC_EMAIL`) and refresh token before running the
Python package used by mu4e; the package refuses (exit 4) when the credentials
authenticate as a different address. Mail lands in `~/Mail/<account>/`. The email-triage
bot account uses the existing local OAuth credential file at
`~/.gmail-mcp-epoch/credentials/email-triage@epoch.ai.json`.

`gdoc` keeps its own token per account under `~/.config/gdoc/accounts/<account>/token.json`; each token embeds the client it was minted with. `bin/gdoc` injects the personal client (`GDOC_CLIENT_ID`/`GDOC_CLIENT_SECRET`) for `gdoc auth`, so new grants for personal, Forethought and BAISH land on it (re-minted 2026-11-12). The `epoch` and `claude` gdoc tokens stay on Epoch's client; re-authorizing one of them needs Epoch's client, not the injected one. `~/.config/gdoc/credentials.json` still holds Epoch's client and is no longer read by `gdoc auth`.

**Other copies of Epoch's client secret.** The Epoch item `op://Automations/Google Admin OAuth - Staff Data` (fields `client_id`, `client_secret`) holds its own copy for the CI staff-data refresh, and the Epoch account's local tools read it from there. When the client secret is rotated, update that item in the same step and prove it with a token refresh, then retire the old secret in GCP. The 2026-09-30 rotation missed it, and the staff-data refresh failed with `invalid_client` from 2026-10-08, once the old secret stopped working.

If a token expires (`invalid_grant` errors), regenerate it with `claude/bin/update-gworkspace-refresh-token --account <epoch|personal|forethought|baish>`. The helper opens the OAuth browser flow (`--no-browser` prints the URL so it can be opened in the matching Chrome profile), refuses to store a token granted for a different address, updates the appropriate backing store (the Epoch `Automations` vault for the Epoch token, Forethought's own `Automation` vault for the Forethought token, the personal `Automation` vault for the personal and BAISH tokens, creating the item on first grant), and prints only status metadata, never token values. The manual recipe under "Generating a new refresh token" remains available for unusual recovery cases.

## Enabled APIs on both projects

These APIs must be enabled on `banded-arcana-514516-q0` and `claude-code-gmail-490520` for `gmail.py`, `sheets.py`, `gdoc`, and `gcalcli` to work:
- Gmail API
- Google Calendar API
- Google Drive API
- Google Docs API
- Google Sheets API

Enable at: Google Cloud Console > APIs & Services > Library, in the project of the account's client.

## Generating a new refresh token

Use the helper. It stores the token in the account's 1Password item (see "Auth" above) and never prints it. The manual recipe is for unusual recovery only: it prints the token, which you then store in that same 1Password item, never in a shell secrets file.

### Preferred helper

```bash
uv run --with google-auth-oauthlib --no-project claude/bin/update-gworkspace-refresh-token --account personal
```

`--account` takes `epoch`, `personal`, `forethought` or `baish`. When the browser opens, sign in as that account's address ("Accounts" above).

### Manual recipe

Pablo runs this recipe himself, in his own terminal. An agent never runs it: it prints the token, and `secrets.md` forbids printing a secret.

Choose your scopes by what the token will be used for:

- Epoch (full set): `mail.google.com`, `calendar`, `drive`, `documents`, `spreadsheets`.
- Personal: `gmail.modify`, `calendar.app.created`,
  `calendar.calendarlist.readonly`, `spreadsheets`. Calendar writes are limited
  to secondary calendars created by this OAuth application; calendar-list
  access is read-only and prevents duplicate managed calendars after local
  state loss. "This OAuth application" means the client ID: moving the
  personal account to another OAuth client orphans every calendar the old
  client created (the API returns 404 though the calendar is still listed).
  When changing the client, delete each such calendar in the Calendar web UI
  and let its job recreate it; today that is only "Birthdays (managed)"
  (`bin/sync-google-birthdays`, which also needs its state file's
  `calendar_id` removed). Origin: the 12 Nov 2026 client move broke that
  sync on 13 Nov.

```bash
# The Epoch full set. For any other account, use its entry in SCOPES in
# claude/bin/update-gworkspace-refresh-token: a token with other scopes breaks its tools.
SCOPES="https://mail.google.com/ https://www.googleapis.com/auth/spreadsheets https://www.googleapis.com/auth/calendar https://www.googleapis.com/auth/drive https://www.googleapis.com/auth/documents"

uv run --with google-auth-oauthlib --no-project python3 -c "
import os
from google_auth_oauthlib.flow import InstalledAppFlow
flow = InstalledAppFlow.from_client_config({'installed': {
    'client_id': os.environ['GOOGLE_WORKSPACE_CLIENT_ID'],
    'client_secret': os.environ['GOOGLE_WORKSPACE_CLIENT_SECRET'],
    'redirect_uris': ['http://localhost'],
    'auth_uri': 'https://accounts.google.com/o/oauth2/auth',
    'token_uri': 'https://oauth2.googleapis.com/token',
}}, os.environ['SCOPES'].split())
creds = flow.run_local_server(port=8080, open_browser=True)
print('REFRESH_TOKEN=' + creds.refresh_token)
"
```

When the browser opens, sign in as the account you want the token for: `pablo@epoch.ai` for `GOOGLE_WORKSPACE_REFRESH_TOKEN`, `pablo.stafforini@gmail.com` for `GOOGLE_WORKSPACE_REFRESH_TOKEN_PERSONAL`; the Forethought and BAISH variables and stores are in the table under "Auth". For comparison, the helper writes the Epoch token to 1Password at `op://Automations/Google Workspace OAuth - Pablo Epoch/credential` and the personal token to the `password` field of `google-workspace-refresh-token-personal` in the personal 1Password `Automation` vault.

After printing, update the corresponding backing store, then `rm /tmp/gworkspace-access-token-<account>.json` to flush the wrapper's token cache. For the personal account, update the `password` field of `google-workspace-refresh-token-personal` in the personal 1Password `Automation` vault (`op-desktop item edit`); for the Epoch account, update the `credential` field of `Google Workspace OAuth - Pablo Epoch` in the Automations 1Password vault; for Forethought and BAISH, the item in the table under "Auth".

Note: the OAuth flow's `port=8080` matches the redirect URI registered for `claude-code-gmail-490520`. `port=0` (random ephemeral) returns a Google 400 because the loopback redirect URI isn't auto-registered for this client.

### email-triage bot account (email-triage@epoch.ai)

The library's built-in OAuth flow is port-conflict-prone. Generate tokens manually using `InstalledAppFlow` on a different port and write to the credentials directory:

```bash
python3 -c "
from google_auth_oauthlib.flow import InstalledAppFlow
import json
flow = InstalledAppFlow.from_client_secrets_file(
    '$HOME/.gmail-mcp-epoch/gcp-oauth.keys.json',
    scopes=[
        'https://www.googleapis.com/auth/gmail.readonly',
        'https://www.googleapis.com/auth/gmail.compose',
        'https://www.googleapis.com/auth/gmail.modify',
        'https://www.googleapis.com/auth/gmail.labels',
        'https://www.googleapis.com/auth/gmail.settings.basic',
        'https://www.googleapis.com/auth/gmail.send',
        'https://www.googleapis.com/auth/userinfo.email',
        'https://www.googleapis.com/auth/userinfo.profile',
        'openid',
    ]
)
creds = flow.run_local_server(port=9090, open_browser=True)
token_data = {
    'token': creds.token,
    'refresh_token': creds.refresh_token,
    'token_uri': creds.token_uri,
    'client_id': creds.client_id,
    'client_secret': creds.client_secret,
    'scopes': list(creds.scopes),
}
with open('$HOME/.gmail-mcp-epoch/credentials/email-triage@epoch.ai.json', 'w') as f:
    json.dump(token_data, f, indent=2)
print('Credentials saved. Sign in as email-triage@epoch.ai in the browser.')
"
```

After running, clear `/tmp/gworkspace-access-token-email-triage.json` so the CLI refreshes from the new credentials.

## Troubleshooting

### `invalid_grant` from gmail.py / sheets.py

The cached access token expired or the refresh token was revoked. Try in order:

1. `rm /tmp/gworkspace-access-token-<account>.json` (`<account>` is the account you ran with: `epoch`, `personal`, `baish` or `email-triage`) and re-run the command. If a stale cache was the only problem, this fixes it.
2. If still failing, regenerate the refresh token (see "Generating a new refresh token" above), update the matching backing store (`op://Automations/Google Workspace OAuth - Pablo Epoch/credential` for epoch, `google-workspace-refresh-token-personal` in the personal 1Password `Automation` vault for personal, the item in the table under "Auth" for BAISH), then clear `/tmp/gworkspace-access-token-<account>.json`.

### `invalid_grant` from `gdoc --account personal`

The personal-account OAuth token was revoked or aged out. Re-auth:

```bash
gdoc auth --account personal
```

A browser opens; sign in as `pablo.stafforini@gmail.com`. Expect Google's
"unverified app" warning (Advanced → continue); that is normal for this client.

The personal client lives in GCP project `banded-arcana-514516-q0` ("Pablo Google
tools", owned by `pablo.stafforini@gmail.com`) and is published as "In
production", so refresh tokens do not expire on a 7-day schedule. Publishing
required a home page, privacy-policy link and authorized domain
(`stafforini.com`).

### gmail.py reports "ERROR: missing env var"

The wrapper could not resolve one of the backing stores. Check that `google-workspace-client-id` and `google-workspace-client-secret` in the personal 1Password `Automation` vault and the account-specific refresh-token item are readable, for example with `op-automations @personal item get google-workspace-client-id --vault Automation --format json | jq .id`.

### `gmail.py --account email-triage` reports missing or expired credentials

The credential file is missing or the refresh token is expired. Regenerate using the manual flow above, write to `~/.gmail-mcp-epoch/credentials/{email}.json`, and clear `/tmp/gworkspace-access-token-email-triage.json`.

### Other issues

- **403 "caller does not have permission"**: either the relevant API isn't enabled on the GCP project, or the document isn't shared with the account the token belongs to.
