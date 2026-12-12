---
name: slack-credentials
description: Diagnose or add the session credentials that claude/bin/slack.py uses for a Slack workspace. slack.py refreshes them from the Slack desktop app by itself; use this when it still reports not_authed, invalid_auth or token_revoked, when adding a workspace, or when Pablo asks about refreshing Slack tokens. Not for Slack's own OAuth apps or bot tokens.
---

# Slack session credentials

`claude/bin/slack.py` authenticates as Pablo with a client login: the
`xoxc-…` token and Slack's `d` cookie (`xoxd-…`). Slack invalidates that login
whenever the client session ends (sign-out, email change, forced re-login).

## Normal case: nothing to do

When Slack rejects the stored pair, slack.py calls `claude/bin/slack_chrome.py`,
which reads the current `d` cookie from the Slack desktop app's cookie
database (`~/Library/Application Support/Slack/Cookies`; decrypted with the
Slack Safe Storage key from the Keychain; one cookie covers every workspace
the app is signed in to), derives the token from the workspace's
`/ssb/redirect` page, verifies it with `auth.test` and caches the pair in
`~/.cache/slack-chrome/<domain>.json` (0600). It then retries the request. No
agent, browser tool or Pablo is involved. Never ask Pablo to copy a token or
cookie by hand: a recurring manual refresh is a defect
(`claude/context/secrets.md`).

The module read Chrome's cookies until 2026-12-11 (hence its name and the
cache directory's); its docstring gives the reasons for the move. A cache
entry without `"source": "Slack desktop app"` dates from then and is ignored.

## When it still fails

slack.py prints `could not read credentials from the Slack desktop app: …`.
The reasons, and what to do:

- **Keychain access to Slack Safe Storage was refused**: macOS asked and was
  denied. Ask Pablo to run the command once himself (`! python3
  claude/bin/slack.py -w WORKSPACE channels`) and click **Always Allow**.
- **The Slack desktop app is not installed or has never signed in**: ask
  Pablo to install the app and sign in to the workspace; then rerun.
- **The Slack desktop app is signed out** (it holds no session cookie): ask
  Pablo to sign in to the app; then rerun.
- **The Slack desktop app is not signed in to DOMAIN**: ask Pablo to add that
  workspace in the app; then rerun. These sign-ins are his only possible job.
- **Slack refused the token in auth.test**: the app yields a token for the
  workspace that Slack rejects. Rerun once; if it persists, diagnose
  `slack_chrome.py` (`_token_for`, `_verify`).
- **Unsupported cookie encryption**, **integrity check failed** or **the
  cookie database could not be read**: the app changed its format. Fix
  `slack_chrome.py`.

## Adding a workspace

Add an entry to `WORKSPACES` in `slack.py` with its `domain`
(`<subdomain>.slack.com`) and a 1Password fallback source (see
`claude/context/secrets.md`). With Pablo signed in to it in the Slack desktop
app, the first rejection, or `slack_chrome.refresh(DOMAIN)`, fills the cache.
Verify with `python3 claude/bin/slack.py -w WORKSPACE channels | head -3`.

## No manual fallback

If `slack_chrome.py` is broken, fix it. Do not copy a token or cookie out of
the browser: a Slack session started in desktop Chrome since 16 November 2026
is device-bound, so its `d` cookie is refused outside Chrome, and sending it
gets the browser signed out.
