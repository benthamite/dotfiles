# Plan: a Slack app token in place of the browser-cookie sign-in

Status: superseded (2026-12-11). Not built. The same day `slack_chrome.py` moved
from Chrome to the Slack desktop app's session, which is not device-bound, so
the sign-in no longer depends on Chrome; the module's docstring gives the
reasons. What this plan says about the `dbd` stopgap no longer holds.

## Answer

Most of `slack.py` can move to a user token (`xoxp-`) from a Slack app
installed in each workspace. Slack documents that such tokens do not expire
unless token rotation is turned on, and they do not depend on Chrome. Two
things cannot move:

- **`client.counts`** (the `unreads` command, and Protean's collector). It is
  undocumented and has no public equivalent.
- **Emacs Slack.** It connects with `rtm.connect` and `client.userBoot`.
  Slack says new apps may not use the RTM API, and `client.userBoot` is
  undocumented.

Both stay on the browser session. The Later list moves to Slack's new public
to-dos API (`todos.list` and `todos.update`, announced 2026-12-07), with one
gap: that API cannot delete a saved item.

## What the docs say (fetched 2026-12-11)

Sources: `docs.slack.dev/reference/methods/<method>`, plus the pages named.
Lines marked *unconfirmed* are not settled by the docs; the pilot settles them.

| `slack.py` command (and other callers) | Method | App user token? | User scope |
|---|---|---|---|
| `search` | `search.messages` | yes (marked legacy, still served) | `search:read` |
| `history`, `delete-notices` (read) | `conversations.history` | yes | `channels:history`, `groups:history`, `im:history`, `mpim:history` |
| `replies`, `read-link` | `conversations.replies` | yes | same four |
| `channels` | `conversations.list` | yes | `channels:read`, `groups:read`, `im:read`, `mpim:read` |
| `members` | `conversations.members`, `users.list`, `users.info` | yes | the `*:read` four, `users:read` |
| Protean (contacts import reads profile email) | `users.list`/`users.info` email field | yes | `users:read.email` |
| `users-search`, `user-info` | `users.list`, `users.info` | yes | `users:read` |
| `join`, channel-describer | `conversations.join` | yes | `channels:write` |
| `mark` | `conversations.mark` | yes | `channels:write`, `groups:write`, `im:write`, `mpim:write` |
| `react` | `reactions.add`/`remove` | yes | `reactions:write` |
| `send` | `chat.postMessage` | yes; posts as Pablo | `chat:write` |
| `edit` | `chat.update` | yes; own messages only | `chat:write` |
| `delete-notices`, channel-describer | `chat.delete` | yes; only what Pablo can delete in Slack | `chat:write` |
| channel-describer | `conversations.setTopic`/`setPurpose` | yes; scope to confirm when building | probably the `*:write` scopes |
| Protean | `chat.getPermalink`, `conversations.info`, `auth.test` | yes | none / `*:read` |
| `file` | GET `url_private` with Bearer token | yes | `files:read` |
| `saved-list` | `saved.list` (undocumented) → **`todos.list`** | yes | `todos:read` |
| `complete-todo` | `saved.update` → **`todos.update status=completed`** | yes | `todos:write` |
| `uncomplete-todo` | `saved.update` → **`todos.update status=pending`** | yes | `todos:write` |
| `unsave` | `saved.delete` → **no public equivalent** ("There's no method to delete a to-do") | no | — |
| `unreads`, Protean's collector | `client.counts` (404 in the docs) | no | — |
| Emacs Slack | `rtm.connect`, `client.userBoot` | no ("New Slack apps may not use any Real Time Messaging API method") | — |

Other points from the docs:

- **Rate limits.** Since 29 May 2025, apps that are not on the Marketplace get
  1 request a minute and 15 messages per call for `conversations.history` and
  `conversations.replies`. *Internal* apps are exempt (Tier 3, up to 999
  messages). An app counts as internal when it is installed in the workspace
  where it was created. So each workspace gets **its own app, created in that
  workspace**, and never one app distributed to several workspaces
  (`docs.slack.dev/app-management/distribution`).
- **Lifetime.** "OAuth tokens do not expire." A token is revoked when an owner
  uninstalls the app, when Pablo removes it, or when his account is
  deactivated. Token rotation (12-hour tokens) is opt-in and cannot be turned
  off once on. Leave it off. *Unconfirmed:* the docs never say whether
  signing out of the browser or changing the password revokes the token. The
  pilot tests the first.
- **Getting the token.** The docs describe user tokens coming from the OAuth
  flow (`user_scope`, returned as `authed_user.access_token`). *Unconfirmed:*
  whether "Install to Workspace" on the app's settings page shows a
  "User OAuth Token" without a redirect URL. If it doesn't, a one-time local
  OAuth redirect is needed (a ten-line local server on `localhost`).
- **Install approval.** By default members install apps without approval. If a
  workspace has turned on "Only allow pre-approved apps", Pablo can only
  *request* the app, and the request goes to Workspace Owners or appointed app
  managers (`slack.com/help/articles/222386767`). Whether each workspace has
  that setting is unknown until Pablo tries to install. Enterprise Grid
  workspaces route requests to Org Admins; none of the five is known to be on
  Grid.
- **Slack Connect.** User tokens see "the channels, conversations ... that
  they can see"; the docs do not name Slack Connect channels. *Unconfirmed*;
  the pilot reads one (Epoch's `ai-uplift-core`).
- **`dbd`.** Slack does not document it. Chrome documents Device Bound Session
  Credentials (`developer.chrome.com/docs/web-platform/device-bound-session-credentials`):
  the browser keeps a private key in secure hardware, the site issues
  short-lived cookies (10 minutes in the example), and when one expires Chrome
  proves possession of the key to the site's refresh URL, which answers a
  bare request with **403**. That matches what was seen on 11 December (403
  with an empty body, a cookie lasting about half an hour). It makes "only
  Chrome can renew `dbd`" very likely, though Slack has not said it is using
  DBSC. Chrome's page does not say whether a refresh needs an open tab.

## Design

### 1. One Slack app per workspace, starting with Forethought

- Created from a manifest, kept in the repo
  (`claude/slack-app/manifest.yaml`), with the user scopes in the table above
  and no bot scopes, no events and no token rotation. Name: "Pablo's agent"
  (or another name Pablo chooses; it is visible to workspace admins in the app
  list).
- Created *in* the workspace it serves, so it is internal and keeps Tier 3
  limits.
- Order: Forethought, then Epoch, BAISH, Becas AISAR. `altruismo-eficaz` has
  no domain configured and no Chrome session; it gets an app only if Pablo
  still uses it.

Who must approve each install (unknown until tried; the install page tells
Pablo whether it is a request):

| Workspace | If approval is required, it goes to |
|---|---|
| Forethought (`forethought-ea`) | Workspace Owners; the Primary Owner is Amrit |
| Epoch (`epochai`) | Epoch's Workspace Owners (Epoch already runs an internal bot app, "Epoch Notifier") |
| BAISH, Becas AISAR | their Owners; possibly Pablo himself |

A request to an owner is a message to another person, so Pablo decides
whether to send it and with what wording.

### 2. Where the token lives (`claude/context/secrets.md`)

Per the existing rule: one item per workspace in that owner's automation
vault, read through `op-automations ... cache read`.

| Workspace | Vault | Item, field |
|---|---|---|
| Forethought | Forethought `Automation` | `slack-forethought`, new field `user-token` |
| Epoch | Epoch `Automations` | new item `Slack - Epoch Pablo user token`, field `credential` |
| BAISH, Becas AISAR | personal `Automation` | `slack-baish` / `slack-becas-aisar`, new field `user-token` |

Placement: Pablo copies the token from the app's "OAuth & Permissions" page
(or the agent clicks Copy in his tab) and the agent stores it with
`op-clipboard-store --token --prefix xoxp-`. `secrets.md` gets one line
recording this, and the `slack-credentials` skill gets a section on app
tokens.

### 3. Which credential each call uses

`slack.py` picks the credential by method, not by fallback:

- A fixed set `BROWSER_ONLY_METHODS = {"client.counts", "saved.delete"}`
  (plus anything the pilot shows the token cannot do) uses the browser session
  exactly as today, `dbd` included.
- Every other method uses the app token, for a workspace whose registry entry
  has a `user_token` source.
- **No automatic fallback** in either direction. If the app token is rejected,
  the command fails with "the Slack app token for WORKSPACE was rejected (app
  uninstalled or token revoked); see slack-credentials", and never retries
  with browser cookies. A workspace without an app token keeps using the
  browser for everything until its app is installed. That is a registry
  setting, visible in the code, not a silent fallback.
- `file` sends only the Bearer token (no cookie) to `files.slack.com`.
 The presigned-redirect handling stays.

When a browser-only call finds Chrome's cookie lapsed: it fails as today
(`slack_chrome.bound_cookie` raises, telling Pablo to open Slack in the
named Chrome profile), and never sends `d` without `dbd`. For Protean, that
marks only the `client.counts` step unhealthy (see below).

### 4. Command changes

- `saved-list`, `complete-todo`, `uncomplete-todo` move to the to-dos API.
  `todos.list` gives `id`, `channel_id`, `message_ts`, `date_created`,
  `date_due` and `status`, so the existing "same mark" check
  (`date_created`) still works, now with `todo_id`.
  *Unconfirmed:* whether a plain "saved for later" item that is not a to-do
  appears in `todos.list`. The docs describe saved messages as to-dos and
  `todos.create` refuses an already saved message with `already_saved`,
  which suggests yes.
- `unsave` has no public method. Decision 4 below.
- `unreads` stays on the browser.

### 5. Protean

Protean imports `slack.py` and calls `call(method, ...)`, so most of it
changes with no edit: its methods (`conversations.*`, `users.*`,
`chat.getPermalink`, `auth.test`) move to the token. Two exceptions:

- `saved.list` (its Slack-marks sync, `list_marks`) must move to
  `todos.list`; its `_well_formed` check reads `todo_state`, `item_id`,
  `ts`, so it needs a field mapping. This is a Protean change, made in
  Protean's checkout and deployed by Protean's own route.
- `client.counts` gives the collector each conversation's newest message.
  Two ways (decision 5):
  - keep it on the browser, so the collector stops whenever Chrome's
    session lapses; or
  - replace it with `users.conversations` (metadata only, no `latest`) plus
    the `conversations.history` call the collector already makes per
    conversation for its thread scan, taking `latest` from that reply. This
    adds one listing call per poll and makes Protean independent of Chrome.
    Cost to check first: how many conversations each workspace has, against
    Tier 3 (about 50 calls a minute).

The ph-ps channel-describer (`projects/shared-tooling/channel-describer/describe.py`)
imports `slack.py` too. It uses `auth.test`, `conversations.join`,
`chat.delete`, `conversations.setTopic`/`setPurpose`, all token methods.
`auth.test` returns the same user with the token, so nothing there should
change; it goes in the pilot all the same.

### 6. Emacs Slack

It cannot use the app token (RTM). It reads `~/.cache/slack-chrome/` and sends
only `d`. For a bound session (Forethought now), that is exactly the request
that signed Chrome out on 11 December. So, before anything else:

- **Now, independent of the app:** `slack-extras-register-teams` must not
  register a bound workspace with `d` alone. Either it sends `d` and `dbd`
  (emacs-slack's `cookie` slot takes a raw cookie string) and re-reads the
  cache before `dbd` expires, or it skips bound workspaces with a message.
  The first means emacs-slack also needs the new cookie on reconnect, which I
  have not checked in its source. Recommend skipping first (safe at once),
  then deciding on the second. Decision 2.
- Whether Pablo still wants Emacs Slack for Forethought at all, given it now
  depends on Chrome's half-hour cookie, is his call (in the same decision).

### 7. Testing without risking the browser session

- **Rule enforced in code, not prose:** a test in `tests/` asserts that no
  code path builds a `Cookie` header with `d=` for a bound session unless
  it also carries `dbd`, and that token-routed requests carry no `Cookie`
  header at all. This is the class fix for the 11 December sign-outs.
- Unit tests stub HTTP, as the 174 existing Slack tests do.
- **Live pilot, Forethought only**, with the app token, no cookies sent:
  `auth.test`; `channels`; `history` and `replies` in a channel and a DM;
  `search`; `read-link`; `members --names`; `file` on one attachment;
  `todos.list` compared item by item with today's `saved-list`;
  `react` and `react --remove` on one of Pablo's own messages in a DM with
  himself; `send` to his own DM (self-DM), then `edit`; whether the message
  shows a "sent using" app label. Then Epoch: one Slack Connect channel read.
- **Session safety check during the pilot:** before and 15 minutes after,
  confirm Chrome is still signed in to Forethought (the agent opens
  `forethought-ea.slack.com` in its own tab in that profile and reads only
  whether the client loads). The token route touches no cookie, so this
  checks the claim rather than the risk.
- **Lifetime check:** after the pilot, Pablo signs out of Slack in one
  Chrome profile at a time when convenient (or the next time Slack signs him
  out), and the agent reruns `auth.test` with the token. Pass: still works.
- **Mutating tests** (`todos.update`, `complete-todo`/`uncomplete-todo`) run
  on a to-do made for the purpose with `todos.create` on Pablo's self-DM,
  then completed. The to-dos API cannot delete it; a completed to-do is the
  end state.

## Decisions for Pablo

1. **Approve creating and installing the Forethought app** ("Pablo's agent",
   user scopes listed above, no rotation), created from the manifest in your
   Chrome Forethought profile. If the install page says it needs an owner's
   approval, I stop and draft the request to Amrit for you. Recommend: do.
   Skipping it leaves the browser cookie as the only path, which breaks
   whenever Chrome's `dbd` lapses.
2. **Stop Emacs Slack from sending `d` without `dbd`:** for now, skip bound
   workspaces in `slack-extras-register-teams` with a message; later decide
   whether to teach it `dbd`. Recommend: do now. Skipping it means any Emacs
   Slack start that registers Forethought sends the request that signed
   Chrome out.
3. **Store the tokens as in the table in section 2** (Forethought vault for
   Forethought, Epoch's for Epoch, personal for BAISH and Becas AISAR).
   Recommend: do; it follows `secrets.md`.
4. **`unsave` with no public delete:** (a) mark the to-do completed instead
   (it leaves Later as Slack's own "complete" does, but stays in the completed
   list); (b) keep `unsave` on the browser path; (c) drop the command. Nothing
   in dotfiles or Protean calls it. Recommend: (a).
5. **Protean's `client.counts`:** replace it with `users.conversations` plus
   the history call it already makes, after measuring conversation counts;
   or keep it on the browser. Recommend: replace, so Protean stops depending
   on Chrome. This is a Protean change, deployed by its own route.
6. **`unreads` command:** keep on the browser path (no public method).
   Recommend: do; the alternative is to drop it.
7. **Then the other workspaces:** Epoch, BAISH, Becas AISAR, each after the
   Forethought pilot passes, each install approved by you when its turn
   comes (an owner's approval may be needed). `altruismo-eficaz`: skip
   unless you still use it. Recommend: do, in that order.
8. **Land the code on dotfiles master locally;** publishing dotfiles stays a
   separate decision. Recommend: land, don't publish.
9. **If an install is refused or the pilot finds the token cannot serve a
   command,** that command stays on the browser path and goes in
   `BROWSER_ONLY_METHODS`, and I report it. Recommend: do.

## Not covered

- Whether Chrome renews `dbd` without an open Slack tab. It matters only for
  the browser-only calls; the token path makes it mostly moot.
- Whether the baish and other workspaces will get bound sessions.
