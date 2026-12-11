#!/usr/bin/env python3
"""slack.py — thin Slack web-API wrapper using xoxc/xoxd browser-session tokens.

Replaces the slack-unofficial-epochai MCP server. Tokens are scraped from a
logged-in browser session and impersonate the user account, so
mark/unread/saved-message operations work as your account sees them (unlike a
bot OAuth token).

Programmatic callers may use call_notifier() for an explicitly authorized
Epoch Notifier private text message; it never changes the user CLI's sender.

Multiple workspaces are supported via the WORKSPACES registry and the global
`-w/--workspace` flag, or the SLACK_WORKSPACE env var, which importing scripts
get too. With neither, a command given a message permalink uses the workspace
that owns the link's domain, and any other command uses forethought (epoch
until 6 Dec 2026; Pablo left Epoch on 23 Nov):

  epoch       -> 1Password: op://Automations/Slack MCP - Epoch Unofficial
                 (.../xoxc_token -> Bearer token, .../xoxd_token -> 'd' cookie)
  altruismo-eficaz -> personal 1Password Automation vault: slack.com/altruismo-eficaz
                 (token: field -> Bearer token, cookie: field -> 'd' cookie)
  forethought -> Forethought 1Password Automation vault: slack-forethought
                 (same fields)
  becas-aisar, baish -> personal 1Password Automation vault: slack-becas-aisar,
                 slack-baish (same fields; see the BAISH exception in secrets.md)

Usage:
  slack.py [-w WORKSPACE] <subcommand> ...
  slack.py search '<query>' [--max=N] [--page=N] [--sort=score|timestamp]
      Fetch one search.messages page; max and page must each be 1..100.
      UI filters and collapsed nearby matches mean totals are not a full inventory.
  slack.py history <channel-id> [--limit=N] [--oldest=ts] [--latest=ts] [--cursor=...]
      Fetch a channel's recent messages (conversations.history).
  slack.py replies <channel-id> <thread-ts> [--limit=N] [--cursor=...] [--no-resolve-users]
      Fetch replies in a thread (conversations.replies), resolving user IDs by default.
  slack.py read-link <url> [--limit=N] [--cursor=...] [--no-resolve-users]
  slack.py permalink <url> ...   (the same command)
      Read the message at a Slack link: the exact target plus one context page
      (its thread), with explicit coverage.
      Workspace URLs are bound to the selected account; workspaces without a
      configured domain require an extra auth.test identity read.
  slack.py channels [<query>] [--types=public_channel,private_channel,im,mpim]
      List every non-archived conversation you can see (conversations.list,
      all pages; default types: public and private channels), one compact
      JSON line each. <query> keeps those whose name or purpose contains it,
      case-insensitively. stderr reports how many matched out of the total.
  slack.py members <channel> [--names] [--guests]
      List a conversation's members (conversations.members, all pages), one
      JSON line each; <channel> is an ID or a channel name. --names adds each
      member's names and guest status; --guests keeps only guests. Read-only.
  slack.py join <channel>... [--dry-run]
      Join public channels by name (#optional) or ID (conversations.join),
      printing one JSON line per channel. All names are resolved before any
      join; channels you are already in are reported, not rejoined.
  slack.py users-search <query> [--max=N]
      Find users by name/handle (users.list + client-side filter).
  slack.py user-info <user-id>
      Fetch a single user's profile (users.info).
  slack.py mark <channel-id> <ts>
      Mark a channel as read up to <ts> (conversations.mark).
  slack.py unreads
      Per-channel unread counts via the internal client.counts endpoint.
  slack.py saved-list [--limit=N]
      Fetch one response from the internal saved.list endpoint.
  slack.py unsave <channel-id> <ts>
      Remove that exact message from Later using internal saved.delete.
  slack.py complete-todo <channel-id> <ts> --mark=<date_created>
      Mark that message's to-do completed (internal saved.update, as Slack's
      web client does), only if it is still a to-do created at <date_created>.
      Prints {"status": completed|absent|not-todo|remarked}; exit 0 means
      settled, nonzero means retry.
  slack.py uncomplete-todo <channel-id> <ts>
      Make that message's completed to-do a to-do again (internal
      saved.update, mark=uncompleted and todo_state=to_do), unless the message is listed among
      the open saved items already. Prints {"status": restored|listed|
      not-todo}; exit 0 means settled, nonzero means retry.
  slack.py send (--permalink <url> | --channel <id> (--thread-ts <ts> | --top-level)) (--text <text> | --stdin) [--rich]
      Post a message Pablo approved, as him (chat.postMessage). --permalink
      replies in that message's thread; --channel posts at top level unless
      --thread-ts is given. Prints a receipt with the new message's permalink.
      Empties that conversation's Emacs composer if it still holds a draft
      copy-slack-draft staged there (receipt field "composer").
      Exit 3: no response from Slack, so the message may or may not have
      gone out; check `history` or `replies` before retrying.
      --rich sends the text as a rich_text block as well, so lines starting
      with "• " or "◦ " (or indented bullets) become real Slack lists whose
      wrapped lines stay indented (slack_rich_text.py).
  slack.py edit --permalink <url> (--text <text> | --stdin) [--rich]
      Replace the text of one of Pablo's own messages with text he approved
      (chat.update). Prints a receipt with the permalink and new text.
      Exit 3: no response from Slack, so the edit may or may not have been
      applied; check `history` or `replies` before retrying.

  slack.py delete-notices <channel-id> --user <user-id> [--subtype S ...] [--dry-run]
      Delete that user's (usually a bot's) membership and settings notices
      ("joined", "set the channel description", ...) from the channel's last
      200 messages, using Pablo's admin rights. Only notice subtypes
      (channel_join, channel_topic, channel_purpose and their group_ forms) can
      be named, never ordinary messages. Prints one JSON line per notice.

Output: raw JSON from Slack on stdout (channels and join print JSON lines;
send prints one receipt line). Non-zero exit on API error.
"""

import argparse
import http.client
import json
import os
import random
import re
import subprocess
import sys
import time
import urllib.error
import urllib.parse
import urllib.request

API = "https://slack.com/api"
REQUEST_TIMEOUT = 30
# Longest a search waits, in all, for Slack's rate limit to clear.
RATE_LIMIT_WAIT = 120
DEFAULT_RETRY_AFTER = 20
_METHOD_RE = re.compile(r"[a-z][A-Za-z0-9_]*(?:\.[a-z][A-Za-z0-9_]*)+")
# Slack error codes are bare identifiers; anything else is not echoed.
_API_ERROR_RE = re.compile(r"[a-z][a-z_]{0,63}")


class _NoResponse(SystemExit):
    """No usable response arrived, so Slack may still have acted on the request."""


class _RateLimited(_NoResponse):
    """Slack answered HTTP 429; `retry_after` is the wait it asked for, in seconds."""

    def __init__(self, code=1, retry_after=DEFAULT_RETRY_AFTER):
        super().__init__(code)
        self.retry_after = retry_after


class ApiError(SystemExit):
    """Slack answered ok=false for a reason other than the session credentials.

    `error` is Slack's error code, or "" when it was not a bare identifier.
    Callers that keep running (Protean's collector) use it to tell a bad request
    from a credential failure, which exits as a plain SystemExit.
    """

    def __init__(self, code=1, error=""):
        super().__init__(code)
        self.error = error


def _fail(message, code=1, kind=SystemExit):
    """Report caller-owned diagnostics; broker stderr only as one masked line."""
    sys.stderr.write(f"ERROR: {message}\n")
    raise kind(code)


class _NoCredentialRedirects(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


def _validate_credential_url(url, host):
    """Reject an untrusted origin before acquiring any account credentials."""
    if not isinstance(url, str) or url != url.strip() or "\\" in url:
        _fail("invalid Slack request URL", 2)
    if any(ord(character) < 32 or ord(character) == 127 for character in url):
        _fail("invalid Slack request URL", 2)
    try:
        parsed = urllib.parse.urlsplit(url)
        valid = (
            parsed.scheme == "https"
            and parsed.netloc in (host, f"{host}:443")
            and parsed.hostname == host
            and parsed.port in (None, 443)
            and parsed.username is None
            and parsed.password is None
            and not parsed.fragment
        )
    except ValueError:
        valid = False
    if not valid:
        _fail("refusing credentials for an untrusted Slack request URL", 2)


def _open_authenticated(request):
    """No redirects or retries: an uncertain write must be reconciled first."""
    try:
        opener = urllib.request.build_opener(_NoCredentialRedirects())
        return opener.open(request, timeout=REQUEST_TIMEOUT)
    except urllib.error.HTTPError as error:
        status = error.code
        retry_after = (error.headers.get("Retry-After") or "") if error.headers else ""
        error.close()
        if status == 429:
            sys.stderr.write("ERROR: Slack request failed with HTTP 429\n")
            seconds = int(retry_after) if re.fullmatch(r"[0-9]{1,6}", retry_after) else DEFAULT_RETRY_AFTER
            raise _RateLimited(1, seconds)
        _fail(f"Slack request failed with HTTP {status}", kind=_NoResponse)
    except (OSError, ValueError, http.client.HTTPException):
        _fail("Slack request failed before a response was received", kind=_NoResponse)

# Workspace registry. Each entry describes where this workspace's xoxc/xoxd
# session tokens come from. Two source kinds:
#   "op"         -> 1Password: read <op_path>/xoxc_token and <op_path>/xoxd_token.
#   "automation" -> item <item> of an `Automation` vault, with fields
#                   <token_field> (xoxc) and <cookie_field> (xoxd); <account>
#                   is the op-automations account selector ("personal" when
#                   omitted, "forethought" for Forethought's own vault).
# Credentials are read through the broker's 24h cache (`cache read`): a bulk
# job runs this script hundreds of times, and uncached reads exhausted the
# personal account's ~1,000-requests-per-day quota on 2026-10-12 (secrets.md,
# "Cached reads"). Exception: an item whose title contains "/" has no valid
# op:// reference, so it is read uncached until it is referenced by ID
# ("cached": False).
WORKSPACES = {
    "epoch": {
        "domain": "epochai.slack.com",
        "source": "op",
        "op_path": "op://Automations/Slack MCP - Epoch Unofficial",
    },
    "altruismo-eficaz": {
        "source": "automation",
        "item": "slack.com/altruismo-eficaz",
        "token_field": "token",
        "cookie_field": "cookie",
        "cached": False,
    },
    "forethought": {
        "domain": "forethought-ea.slack.com",
        "source": "automation",
        "account": "forethought",
        "item": "slack-forethought",
        "token_field": "token",
        "cookie_field": "cookie",
    },
    "becas-aisar": {
        "domain": "becasaisar.slack.com",
        "source": "automation",
        "item": "slack-becas-aisar",
        "token_field": "token",
        "cookie_field": "cookie",
    },
    "baish": {
        "domain": "baish.slack.com",
        "source": "automation",
        "item": "slack-baish",
        "token_field": "token",
        "cookie_field": "cookie",
    },
}
DEFAULT_WORKSPACE = "forethought"

# Selected workspace key. A script that imports this module gets
# SLACK_WORKSPACE too; main() sets it again from --workspace or a permalink.
_workspace = os.environ.get("SLACK_WORKSPACE") or DEFAULT_WORKSPACE


def _permalink_owner(url):
    """Key of the registered workspace whose domain URL is on, or None."""
    host = urllib.parse.urlsplit(url).netloc if isinstance(url, str) else ""
    return next((key for key, ws in WORKSPACES.items() if host and ws.get("domain") == host), None)


def _select_workspace(args, environ=None):
    """The workspace a command line means: --workspace, then SLACK_WORKSPACE,
    then, for read-link only, the owner of the permalink, then the default.

    A named workspace is never overridden, so a link from another workspace
    is still refused by parse_permalink.
    """
    environ = os.environ if environ is None else environ
    named = getattr(args, "workspace", None) or environ.get("SLACK_WORKSPACE")
    if named:
        return named
    # Only the read command infers; a write (send, edit, react) to another
    # workspace still has to name it.
    if getattr(args, "func", None) is cmd_permalink:
        return _permalink_owner(getattr(args, "url", None)) or DEFAULT_WORKSPACE
    return DEFAULT_WORKSPACE


def _broker_hint(stderr):
    """One line of broker stderr with token-shaped runs masked.

    `op read` errors name the reference and the fault ("does not have a field
    'token'", "could not connect"), never the value; the mask covers the
    unexpected case anyway. Without this, the 2026-09-10 failure — one cold
    lookup that a retry cleared — left nothing to diagnose.
    """
    for line in (stderr or "").splitlines():
        line = line.strip()
        if line:
            return re.sub(r"[A-Za-z0-9_+/=-]{20,}", "…", line)[:200]
    return "no diagnostic output"


def _op_read(path, cached=False):
    if not path.startswith("op://Automations/"):
        _fail("Slack browser-session credentials must use the Automations broker", 2)
    verb = ["cache", "read"] if cached else ["read"]
    try:
        out = subprocess.run(
            ["op-automations", *verb, path], check=False, capture_output=True,
            text=True, timeout=REQUEST_TIMEOUT,
        )
    except subprocess.TimeoutExpired:
        _fail(f"Slack credential broker lookup timed out after {REQUEST_TIMEOUT}s")
    except (OSError, UnicodeError) as exc:
        _fail(f"Slack credential broker could not run: {type(exc).__name__}")
    if out.returncode != 0:
        _fail(
            f"Slack credential broker lookup failed (exit {out.returncode}): "
            f"{_broker_hint(out.stderr)}"
        )
    value = out.stdout.strip()
    if not value or any(character.isspace() for character in value):
        _fail("Slack credential broker returned an invalid credential")
    return value


def _automation_ref(item, field):
    return f"op://Automation/{item}/{field}"


def _automation_field(item, field, cached=True, account="personal"):
    """Return FIELD of ITEM in ACCOUNT's 1Password Automation vault.

    With CACHED, read through the broker's 24h cache; otherwise use an uncached
    `item get`, for items that have no valid op:// reference.
    """
    if cached:
        command = ["op-automations", f"@{account}", "cache", "read",
                   _automation_ref(item, field)]
    else:
        command = ["op-automations", f"@{account}", "item", "get", item, "--vault",
                   "Automation", "--fields", f"label={field}", "--reveal"]
    try:
        out = subprocess.run(
            command, check=False, capture_output=True, text=True, timeout=REQUEST_TIMEOUT,
        )
    except (OSError, UnicodeError, subprocess.TimeoutExpired):
        _fail(f"{account} Slack credential lookup failed")
    if out.returncode != 0:
        _fail(f"{account} Slack credential lookup failed: {_broker_hint(out.stderr)}")
    value = out.stdout.strip()
    if not value:
        sys.stderr.write(f"ERROR: Automation item {item} has no '{field}' field\n")
        sys.exit(1)
    return value


_xoxc = None
_xoxd = None
_token_workspace = None


def _chrome():
    """The sibling module that reads current credentials from Chrome."""
    sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
    try:
        import slack_chrome
    finally:
        sys.path.pop(0)
    return slack_chrome


def _tokens():
    global _xoxc, _xoxd, _token_workspace
    if _xoxc is None or _token_workspace != _workspace:
        ws = WORKSPACES.get(_workspace)
        if ws is None:
            valid = ", ".join(sorted(WORKSPACES))
            sys.stderr.write(
                f"ERROR: unknown workspace '{_workspace}'. Valid: {valid}\n"
            )
            sys.exit(2)
        # Credentials read from Chrome after the stored ones were rejected
        # (slack_chrome.py) take precedence; 1Password is the fallback.
        fresh = _chrome().cached(ws["domain"]) if ws.get("domain") else None
        if fresh:
            _xoxc, _xoxd = fresh
            _token_workspace = _workspace
            _user_cache.clear()
            return _xoxc, _xoxd
        if ws["source"] == "op":
            xoxc = _op_read(f"{ws['op_path']}/xoxc_token", cached=True)
            xoxd = _op_read(f"{ws['op_path']}/xoxd_token", cached=True)
        elif ws["source"] == "automation":
            cached = ws.get("cached", True)
            account = ws.get("account", "personal")
            xoxc = _automation_field(ws["item"], ws["token_field"], cached, account)
            xoxd = _automation_field(ws["item"], ws["cookie_field"], cached, account)
        else:
            sys.stderr.write(
                f"ERROR: workspace '{_workspace}' has invalid source '{ws['source']}'\n"
            )
            sys.exit(2)
        if any(not value or any(c.isspace() for c in value) for value in (xoxc, xoxd)):
            _fail("Slack credential source returned an invalid credential")
        _xoxc, _xoxd = xoxc, xoxd
        _token_workspace = _workspace
        _user_cache.clear()
    return _xoxc, _xoxd


def _forget_tokens():
    """Drop this workspace's cached credentials; return whether any were cached."""
    global _xoxc, _xoxd, _token_workspace
    cached = _cached_refs(WORKSPACES[_workspace])
    _xoxc = _xoxd = _token_workspace = None
    if cached is None:
        return False
    selector, refs = cached
    for ref in refs:
        try:
            subprocess.run(
                ["op-automations", *selector, "cache", "forget", ref], check=False,
                capture_output=True, text=True, timeout=REQUEST_TIMEOUT,
            )
        except (OSError, UnicodeError, subprocess.TimeoutExpired):
            _fail("Slack credential cache could not be cleared")
    return True


def _cached_refs(ws):
    """Return the account selector and references of WS's cached credentials."""
    if ws["source"] == "op":
        return [], [f"{ws['op_path']}/xoxc_token", f"{ws['op_path']}/xoxd_token"]
    if ws["source"] == "automation" and ws.get("cached", True):
        return [f"@{ws.get('account', 'personal')}"], [_automation_ref(ws["item"], ws["token_field"]),
                               _automation_ref(ws["item"], ws["cookie_field"])]
    return None


def _api_url(method):
    """Validate the exact API destination before acquiring credentials."""
    if not isinstance(method, str) or not _METHOD_RE.fullmatch(method):
        _fail("invalid Slack API method", 2)
    url = f"{API}/{method}"
    _validate_credential_url(url, "slack.com")
    if urllib.parse.urlsplit(url).path != f"/api/{method}" or urllib.parse.urlsplit(url).query:
        _fail("invalid Slack API base URL", 2)
    return url


class _AuthRejected(Exception):
    """Slack rejected the session credentials themselves."""


_AUTH_ERRORS = frozenset({"not_authed", "invalid_auth", "token_revoked"})
# Reached only when the automatic refresh from Chrome also failed; the skill
# lists the causes (usually: Pablo is signed out of Slack in Chrome).
_REFRESH_HINT = ("Reading fresh credentials from Chrome failed too; see the "
                 "slack-credentials skill (claude/skills/slack-credentials/SKILL.md)")


def _post_form(url, params, headers, raise_on_auth=False):
    """Make one authenticated request and return only a successful JSON object.

    With RAISE_ON_AUTH, a credential rejection raises `_AuthRejected` instead of
    exiting, so the caller can refresh cached credentials once.
    """
    body = urllib.parse.urlencode({k: v for k, v in params.items() if v is not None}).encode()
    req = urllib.request.Request(
        url,
        data=body,
        method="POST",
        headers={
            **headers,
            "Content-Type": "application/x-www-form-urlencoded; charset=utf-8",
        },
    )
    try:
        with _open_authenticated(req) as response:
            data = json.loads(response.read())
    except (OSError, ValueError, http.client.HTTPException):
        _fail("Slack returned an unreadable JSON response", kind=_NoResponse)
    if not isinstance(data, dict):
        _fail("Slack returned an invalid response object", kind=_NoResponse)
    if data.get("ok") is not True:
        error = data.get("error")
        if raise_on_auth and error in _AUTH_ERRORS:
            raise _AuthRejected(error)
        safe = error if isinstance(error, str) and _API_ERROR_RE.fullmatch(error) else ""
        suffix = f": {safe}" if safe else ""
        if error in _AUTH_ERRORS:
            _fail(f"Slack API rejected the request{suffix}. {_REFRESH_HINT}")
        sys.stderr.write(f"ERROR: Slack API rejected the request{suffix}\n")
        raise ApiError(1, safe)
    return data


def call(method, **params):
    """POST to slack.com/api/<method> using the selected browser-session user."""
    url = _api_url(method)
    try:
        return _post_form(url, params, _session_headers(), raise_on_auth=True)
    except _AuthRejected as rejected:
        # The browser session ended (sign-out, email change, forced re-login):
        # read the current credentials from Chrome and retry once.
        if _refresh_from_chrome():
            return _post_form(url, params, _session_headers())
        # Otherwise a rotated session may have left the broker cache stale.
        if not _forget_tokens():
            _fail(f"Slack API rejected the request: {rejected}. {_REFRESH_HINT}")
        return _post_form(url, params, _session_headers())


def _refresh_from_chrome():
    """Replace this workspace's credentials with Chrome's; return success."""
    global _xoxc, _xoxd, _token_workspace
    domain = WORKSPACES[_workspace].get("domain")
    if not domain:
        return False
    chrome = _chrome()
    try:
        _xoxc, _xoxd = chrome.refresh(domain)
    except chrome.Unavailable as exc:
        sys.stderr.write(f"slack.py: could not read credentials from Chrome: {exc}\n")
        return False
    _token_workspace = _workspace
    _user_cache.clear()
    return True


def _bound_suffix():
    """`; dbd=…` when this workspace's Chrome session needs that cookie, else ''.

    Sessions Slack started since about December 2026 are refused (HTTP 403)
    without the short-lived `dbd` cookie; slack_chrome.py explains.
    """
    domain = WORKSPACES[_workspace].get("domain")
    if not domain:
        return ""
    chrome = _chrome()
    try:
        dbd = chrome.bound_cookie(domain)
    except chrome.Unavailable as exc:
        _fail(str(exc))
    return f"; dbd={urllib.parse.quote(dbd, safe='%')}" if dbd else ""


def _session_headers():
    xoxc, xoxd = _tokens()
    return {"Authorization": f"Bearer {xoxc}", "Cookie": f"d={xoxd}{_bound_suffix()}"}


def call_notifier(method, **params):
    """Authenticate Epoch Notifier or send one authorized private text message.

    The caller must verify bot identity and returned channel/ts/text. A transport
    failure can mean delivery is uncertain; reconcile it before retrying. This
    function never retries or falls back to another credential or sender.
    """
    if method not in ("auth.test", "chat.postMessage"):
        _fail("Epoch Notifier method is not allowed", 2)
    url = _api_url(method)
    if method == "auth.test":
        if params:
            _fail("Epoch Notifier auth.test accepts no parameters", 2)
    else:
        allowed = {
            "channel", "text", "unfurl_links", "unfurl_media", "mrkdwn",
            "parse", "link_names", "client_msg_id",
        }
        if set(params) - allowed:
            _fail("Epoch Notifier message has unsupported parameters", 2)
        recipient = params.get("channel")
        if not isinstance(recipient, str) or not re.fullmatch(r"[UW][A-Z0-9]+", recipient):
            _fail("Epoch Notifier requires one exact Slack user ID", 2)
        text = params.get("text")
        if not isinstance(text, str) or not text.strip():
            _fail("Epoch Notifier requires nonblank message text", 2)
    encoded_params = {
        key: str(value).lower() if isinstance(value, bool) else value
        for key, value in params.items()
    }
    token = _op_read("op://Automations/Slack - Epoch Notifier/credential")
    return _post_form(url, encoded_params, {"Authorization": f"Bearer {token}"})


def _permalink_ts_to_ts(permalink_ts):
    if not re.fullmatch(r"[0-9]{7,}", permalink_ts):
        raise ValueError("invalid Slack permalink timestamp")
    return f"{permalink_ts[:-6]}.{permalink_ts[-6:]}"


def parse_permalink(url):
    """Parse a canonical URL; bind configured domains without accessing services."""
    if not isinstance(url, str) or any(ord(c) <= 32 or ord(c) == 127 for c in url) or "\\" in url or "#" in url:
        raise ValueError("invalid Slack permalink URL")
    parsed = urllib.parse.urlsplit(url)
    if parsed.scheme != "https" or not re.fullmatch(r"[a-z0-9](?:[a-z0-9-]*[a-z0-9])?\.slack\.com", parsed.netloc):
        raise ValueError("Slack permalink requires a canonical HTTPS workspace URL")
    workspace = WORKSPACES.get(_workspace)
    if workspace is None:
        raise ValueError("unknown selected Slack workspace")
    if workspace.get("domain") and parsed.netloc != workspace["domain"]:
        raise ValueError("Slack permalink belongs to a different workspace")
    match = re.fullmatch(r"/archives/([CGD][A-Z0-9]{8,})/p([0-9]{7,})", parsed.path)
    if not match:
        raise ValueError("invalid Slack message permalink path")
    channel, timestamp = match.groups()
    message_ts = _permalink_ts_to_ts(timestamp)
    try:
        query = urllib.parse.parse_qs(parsed.query, keep_blank_values=True, strict_parsing=True)
    except ValueError:
        raise ValueError("malformed Slack permalink query") from None
    if set(query) - {"thread_ts", "cid"} or any(len(values) != 1 for values in query.values()):
        raise ValueError("invalid or duplicate Slack permalink query parameter")
    thread_ts = (query.get("thread_ts") or [None])[0]
    cid = (query.get("cid") or [None])[0]
    if thread_ts is not None and not re.fullmatch(r"[0-9]+\.[0-9]{6}", thread_ts):
        raise ValueError("invalid Slack thread timestamp")
    if cid is not None and cid != channel:
        raise ValueError("Slack permalink channel query does not match its path")

    return {
        "url": url,
        "team_domain": parsed.netloc.removesuffix(".slack.com"),
        "channel": channel,
        "message_ts": message_ts,
        "thread_ts": thread_ts,
    }


def _verify_permalink_workspace(info):
    """Resolve an unconfigured domain through the selected account, never another."""
    if WORKSPACES[_workspace].get("domain"):
        return
    identity = call("auth.test")
    url = identity.get("url")
    if not isinstance(url, str):
        _fail("Slack account did not return a workspace URL")
    if not re.fullmatch(r"https://[a-z0-9](?:[a-z0-9-]*[a-z0-9])?\.slack\.com/?", url):
        _fail("Slack account returned an invalid workspace URL")
    if urllib.parse.urlsplit(url).netloc != info["team_domain"] + ".slack.com":
        _fail("Slack permalink belongs to a different selected workspace", 2)


def _has_replies(message):
    try:
        return int(message.get("reply_count") or 0) > 0
    except (TypeError, ValueError):
        return False


def full_text(message):
    """Return everything a reader of MESSAGE sees, as plain text.

    A forwarded ("shared") message, a link unfurl or a file leaves the
    message's own `text` empty or partial; their content sits in
    `attachments` and `files`. On 2026-10-28 an agent took a forwarded
    message with someone's bank details for an empty one and asked for them
    again.
    """
    parts = [message.get("text") or ""]
    for att in message.get("attachments") or []:
        body = att.get("text") or att.get("fallback") or ""
        if not body:
            continue
        who = att.get("author_name") or att.get("author_subname") or ""
        label = "Forwarded message" if att.get("is_share") or att.get("is_msg_unfurl") else "Attachment"
        parts.append(f"[{label}{' from ' + who if who else ''}]\n{body}")
    for f in message.get("files") or []:
        parts.append(f"[File: {f.get('name') or f.get('title') or f.get('id')}]")
    return "\n".join(p for p in parts if p).strip()


def _add_permalinks(out, channel):
    """Give each message its permalink, so callers copy links instead of guessing the domain."""
    import slack_rich_text
    for message in out.get("messages") or []:
        message["full_text"] = full_text(message)
        # Slack flattens `text` (newlines become spaces) when a message has
        # rich text; its lines and bullets survive only in the blocks.
        mrkdwn = slack_rich_text.from_blocks(message.get("blocks"))
        if mrkdwn is not None:
            message["mrkdwn"] = mrkdwn
    domain = WORKSPACES[_workspace].get("domain")
    if not domain:
        return
    for message in out.get("messages") or []:
        ts = message.get("ts")
        if not isinstance(ts, str) or not re.fullmatch(r"[0-9]+\.[0-9]{6}", ts):
            continue
        link = f"https://{domain}/archives/{channel}/p{ts.replace('.', '')}"
        thread_ts = message.get("thread_ts")
        if isinstance(thread_ts, str) and thread_ts != ts:
            link += f"?thread_ts={thread_ts}&cid={channel}"
        message["permalink"] = link


def _message_rows(out):
    messages = out.get("messages")
    if not isinstance(messages, list) or any(not isinstance(item, dict) for item in messages):
        _fail("Slack returned an invalid message collection")
    if any(not isinstance(item.get("ts"), str) or not re.fullmatch(r"[0-9]+\.[0-9]{6}", item["ts"]) for item in messages):
        _fail("Slack returned an invalid message timestamp")
    return messages


def _exact_message(out, timestamp):
    matches = [item for item in _message_rows(out) if item.get("ts") == timestamp]
    if len(matches) != 1:
        _fail("Requested Slack message was not found exactly; use a verified thread permalink for a reply")
    return matches[0]


def _require_thread_membership(message, thread_ts):
    if message.get("ts") == thread_ts:
        if message.get("thread_ts", thread_ts) != thread_ts:
            _fail("Slack message does not belong to the requested thread")
    elif message.get("thread_ts") != thread_ts:
        _fail("Slack message does not belong to the requested thread")


def _page_coverage(out, cursor):
    metadata = out.get("response_metadata", {})
    if not isinstance(metadata, dict):
        _fail("Slack returned invalid pagination metadata")
    next_cursor = metadata.get("next_cursor", "")
    if not isinstance(next_cursor, str):
        _fail("Slack returned an invalid pagination cursor")
    has_more = out.get("has_more", False)
    if type(has_more) is not bool:
        _fail("Slack returned an invalid pagination status")
    limited = out.get("is_limited", False)
    if type(limited) is not bool:
        _fail("Slack returned an invalid history limit status")
    more = has_more or bool(next_cursor)
    return {
        "starts_at_beginning": not bool(cursor),
        "has_more": more,
        "next_cursor": next_cursor,
        "is_limited": limited,
        "complete": not cursor and not more and not limited,
    }


_user_cache = {}
_USER_ID_RE = re.compile(r"^[UW][A-Z0-9]{8,}$")


def _user_display(user):
    profile = user.get("profile") or {}
    return (
        profile.get("display_name")
        or profile.get("real_name")
        or user.get("real_name")
        or user.get("name")
        or user.get("id")
    )


def _resolve_user(user_id):
    if not user_id or user_id in _user_cache:
        return _user_cache.get(user_id)
    out = call("users.info", user=user_id)
    user = out.get("user") or {}
    info = {
        "id": user.get("id") or user_id,
        "name": user.get("name"),
        "real_name": user.get("real_name"),
        "display_name": _user_display(user),
    }
    _user_cache[user_id] = info
    return info


def _collect_user_ids(value):
    ids = set()
    if isinstance(value, dict):
        user_id = value.get("user")
        if isinstance(user_id, str) and _USER_ID_RE.match(user_id):
            ids.add(user_id)
        for key in ("reply_users", "reactions"):
            nested = value.get(key)
            if isinstance(nested, list):
                for item in nested:
                    ids.update(_collect_user_ids(item))
        for nested in value.values():
            if isinstance(nested, (dict, list)):
                ids.update(_collect_user_ids(nested))
    elif isinstance(value, list):
        for item in value:
            ids.update(_collect_user_ids(item))
    elif isinstance(value, str) and _USER_ID_RE.match(value):
        ids.add(value)
    return ids


def _annotate_message_users(message, users_by_id):
    user_id = message.get("user")
    if user_id in users_by_id:
        message["user_profile_resolved"] = users_by_id[user_id]

    reply_users = message.get("reply_users")
    if isinstance(reply_users, list):
        message["reply_users_resolved"] = [
            users_by_id[user_id]
            for user_id in reply_users
            if user_id in users_by_id
        ]

    for reaction in message.get("reactions") or []:
        reaction_users = reaction.get("users")
        if isinstance(reaction_users, list):
            reaction["users_resolved"] = [
                users_by_id[user_id]
                for user_id in reaction_users
                if user_id in users_by_id
            ]


def resolve_users_in_response(out):
    user_ids = _collect_user_ids(out.get("messages") or [])
    if not user_ids:
        out["users_resolved"] = {}
        return out

    users_by_id = {}
    for user_id in sorted(user_ids):
        info = _resolve_user(user_id)
        if info:
            users_by_id[user_id] = info

    for message in out.get("messages") or []:
        _annotate_message_users(message, users_by_id)
    out["users_resolved"] = users_by_id
    return out


def _call_when_allowed(method, **params):
    """Make a read-only `call`, waiting out Slack's rate limit.

    Several searches at once (a closeout checking its sources) reach the limit
    within seconds. Only for reads: a write is never repeated.
    """
    waited = 0
    while True:
        try:
            return call(method, **params)
        except _RateLimited as limited:
            # The extra seconds keep parallel searches from returning together.
            delay = max(1, limited.retry_after) + random.uniform(0, 3)
            if waited + delay > RATE_LIMIT_WAIT:
                raise
            sys.stderr.write(f"slack.py: rate limited; trying again in {delay:.0f} s\n")
            time.sleep(delay)
            waited += delay


def cmd_search(args):
    for name in ("max", "page"):
        value = getattr(args, name)
        if type(value) is not int or not 1 <= value <= 100:
            _fail(f"Search --{name} must be an integer from 1 to 100")
    out = _call_when_allowed("search.messages", query=args.query, count=str(args.max),
                             page=str(args.page), sort=args.sort)
    print(json.dumps(out, indent=2))


def cmd_history(args):
    out = call(
        "conversations.history",
        channel=args.channel,
        limit=str(args.limit),
        oldest=args.oldest,
        latest=args.latest,
        cursor=args.cursor,
    )
    _add_permalinks(out, args.channel)
    print(json.dumps(out, indent=2))


def cmd_replies(args):
    if type(args.limit) is not int or args.limit <= 0:
        _fail("Slack page limit must be a positive integer", 2)
    if not re.fullmatch(r"[CGD][A-Z0-9]{8,}", args.channel) or not re.fullmatch(r"[0-9]+\.[0-9]{6}", args.thread_ts):
        _fail("Invalid Slack thread channel or timestamp", 2)
    out = call(
        "conversations.replies",
        channel=args.channel,
        ts=args.thread_ts,
        limit=str(args.limit),
        cursor=args.cursor,
    )
    for message in _message_rows(out):
        _require_thread_membership(message, args.thread_ts)
    if not args.cursor:
        _exact_message(out, args.thread_ts)
    out["coverage"] = _page_coverage(out, args.cursor)
    _add_permalinks(out, args.channel)
    if args.resolve_users:
        resolve_users_in_response(out)
    print(json.dumps(out, indent=2))


def cmd_permalink(args):
    if type(args.limit) is not int or args.limit <= 0:
        _fail("Slack page limit must be a positive integer", 2)
    try:
        info = parse_permalink(args.url)
    except ValueError as e:
        sys.stderr.write(f"ERROR: {e}\n")
        sys.exit(2)

    _verify_permalink_workspace(info)
    thread_ts = info["thread_ts"]
    if thread_ts:
        target_result = call(
            "conversations.replies",
            channel=info["channel"],
            ts=thread_ts,
            oldest=info["message_ts"],
            latest=info["message_ts"],
            inclusive="true",
            limit="1",
        )
        target = _exact_message(target_result, info["message_ts"])
        _require_thread_membership(target, thread_ts)
    else:
        target_result = call(
            "conversations.history",
            channel=info["channel"],
            oldest=info["message_ts"],
            latest=info["message_ts"],
            inclusive="true",
            limit="1",
        )
        target = _exact_message(target_result, info["message_ts"])
        thread_ts = target.get("thread_ts") or (target["ts"] if _has_replies(target) else None)

    target_coverage = _page_coverage(target_result, None)
    if thread_ts:
        if not isinstance(thread_ts, str) or not re.fullmatch(r"[0-9]+\.[0-9]{6}", thread_ts):
            _fail("Slack returned an invalid thread timestamp")
        _require_thread_membership(target, thread_ts)
        info["thread_ts"] = thread_ts
        out = call(
            "conversations.replies", channel=info["channel"], ts=thread_ts,
            limit=str(args.limit), cursor=args.cursor,
        )
        for message in _message_rows(out):
            _require_thread_membership(message, thread_ts)
        if not args.cursor and not any(message["ts"] == thread_ts for message in out["messages"]):
            _fail("Slack thread context is missing its parent message")
        out["source"] = "conversations.replies"
        out["coverage"] = _page_coverage(out, args.cursor)
    else:
        if args.cursor:
            _fail("A standalone Slack message has no thread cursor")
        out = {"ok": True, "messages": [target], "source": "conversations.history"}
        out["coverage"] = _page_coverage(out, None)

    if target_coverage["is_limited"]:
        out["coverage"]["is_limited"] = True
        out["coverage"]["complete"] = False

    out["permalink"] = info
    if args.resolve_users:
        resolve_users_in_response(out)
        resolve_users_in_response({"messages": [target]})
    out["target_message"] = target
    print(json.dumps(out, indent=2))


MAX_LIST_PAGES = 100


def _conversations(types):
    """Every non-archived conversation of TYPES, across all pages.

    Pages are sparse (one can hold a handful of channels and a cursor), so a
    single page is never the whole list. Fails rather than return a partial one.
    """
    conversations, cursor = [], None
    for _ in range(MAX_LIST_PAGES):
        out = call("conversations.list", types=types,
                   exclude_archived="true", limit="1000", cursor=cursor)
        conversations.extend(out.get("channels", []) or [])
        cursor = (out.get("response_metadata") or {}).get("next_cursor")
        if not cursor:
            return conversations
    _fail(f"conversations.list still had more pages after {MAX_LIST_PAGES}")


def _conversation_row(ch):
    if ch.get("is_im"):
        kind = "im"
    elif ch.get("is_mpim"):
        kind = "mpim"
    else:
        kind = "private" if ch.get("is_private") else "public"
    row = {"id": ch.get("id"), "name": ch.get("name"), "type": kind,
           "is_member": ch.get("is_member"), "num_members": ch.get("num_members"),
           "purpose": (ch.get("purpose") or {}).get("value") or None}
    if kind == "im":
        row["user"] = ch.get("user")
    return {k: v for k, v in row.items() if v is not None}


def cmd_channels(args):
    conversations = _conversations(args.types)
    needle = (args.query or "").lower().lstrip("#")
    rows = [_conversation_row(ch) for ch in conversations]
    if needle:
        rows = [r for r in rows
                if needle in (r.get("name") or "").lower() or needle in (r.get("purpose") or "").lower()]
    rows.sort(key=lambda r: (r.get("name") or "", r["id"]))
    for row in rows:
        print(json.dumps(row, ensure_ascii=False))
    scope = f"match {args.query!r}" if needle else "listed"
    sys.stderr.write(f"{len(rows)} of {len(conversations)} conversations {scope} ({args.types})\n")


MEMBER_LOOKUP_LIMIT = 30  # above this, one users.list sweep replaces per-member users.info


def _channel_id(channel):
    """CHANNEL if it is a conversation ID, else the ID of the channel so named."""
    if re.fullmatch(r"[CGD][A-Z0-9]{8,}", channel):
        return channel
    name = channel.lstrip("#")
    found = [ch["id"] for ch in _conversations("public_channel,private_channel") if ch.get("name") == name]
    if len(found) != 1:
        _fail(f"No single channel named {name}; pass its ID (see `channels {name}`)", 2)
    return found[0]


def _member_ids(channel):
    ids, cursor = [], None
    for _ in range(MAX_LIST_PAGES):
        out = call("conversations.members", channel=channel, limit="1000", cursor=cursor)
        ids.extend(out.get("members", []) or [])
        cursor = (out.get("response_metadata") or {}).get("next_cursor")
        if not cursor:
            return ids
    _fail(f"conversations.members still had more pages after {MAX_LIST_PAGES}")


def _users(ids):
    """Slack user objects for IDS, keyed by ID."""
    users = {}
    if len(ids) > MEMBER_LOOKUP_LIMIT:
        cursor = None
        for _ in range(MAX_LIST_PAGES):
            out = call("users.list", limit="200", cursor=cursor)
            users.update((u["id"], u) for u in out.get("members", []) or [] if u.get("id"))
            cursor = (out.get("response_metadata") or {}).get("next_cursor")
            if not cursor:
                break
        else:
            _fail(f"users.list still had more pages after {MAX_LIST_PAGES}")
    for user_id in ids:     # users.list omits people from other organizations
        if user_id not in users:
            users[user_id] = call("users.info", user=user_id).get("user") or {"id": user_id}
    return users


def _member_row(user):
    guest = ("single-channel" if user.get("is_ultra_restricted")
             else "multi-channel" if user.get("is_restricted") else None)
    row = {"id": user.get("id"), "name": user.get("name"), "real_name": user.get("real_name"),
           "display_name": _user_display(user), "guest": guest,
           "bot": True if user.get("is_bot") else None,
           "deactivated": True if user.get("deleted") else None}
    return {k: v for k, v in row.items() if v is not None}


def cmd_members(args):
    channel = _channel_id(args.channel)
    ids = _member_ids(channel)
    if args.names or args.guests:
        users = _users(ids)
        rows = [_member_row(users[user_id]) for user_id in ids]
        if args.guests:
            rows = [row for row in rows if row.get("guest")]
        rows.sort(key=lambda row: ((row.get("real_name") or row.get("name") or "").lower(), row["id"]))
    else:
        rows = [{"id": user_id} for user_id in ids]
    for row in rows:
        print(json.dumps(row, ensure_ascii=False))
    what = "guests" if args.guests else "members"
    sys.stderr.write(f"{len(rows)} {what} listed of {len(ids)} members in {channel}\n")


JOIN_INTERVAL = 1.2  # seconds; conversations.join is Tier 3 and calls are not retried


def _public_channels():
    """All non-archived public channels, keyed by name and by ID."""
    channels = {}
    for ch in _conversations("public_channel"):
        channels[ch["name"]] = channels[ch["id"]] = ch
    return channels


def cmd_join(args):
    channels = _public_channels()
    targets = [channels.get(c.lstrip("#")) for c in args.channels]
    missing = [c for c, ch in zip(args.channels, targets) if ch is None]
    if missing:
        _fail("No such public channel: " + ", ".join(missing))
    joined_any = False
    for ch in targets:
        if ch.get("is_member"):
            status = "already"
        elif args.dry_run:
            status = "would-join"
        else:
            if joined_any:
                time.sleep(JOIN_INTERVAL)
            call("conversations.join", channel=ch["id"])
            ch["is_member"] = joined_any = True
            status = "joined"
        print(json.dumps({"channel": ch["name"], "id": ch["id"], "status": status}), flush=True)


def cmd_users_search(args):
    """users.list + client-side filter. Slack doesn't expose a server-side users.search."""
    cursor = None
    matches = []
    needle = args.query.lower().lstrip("@")
    while True:
        out = call("users.list", limit="200", cursor=cursor)
        for u in out.get("members", []) or []:
            name = (u.get("name") or "").lower()
            real = (u.get("real_name") or "").lower()
            display = ((u.get("profile") or {}).get("display_name") or "").lower()
            if needle in name or needle in real or needle in display:
                matches.append(u)
                if len(matches) >= args.max:
                    break
        if len(matches) >= args.max:
            break
        cursor = (out.get("response_metadata") or {}).get("next_cursor")
        if not cursor:
            break
    print(json.dumps({"ok": True, "members": matches}, indent=2))


def cmd_user_info(args):
    out = call("users.info", user=args.user_id)
    print(json.dumps(out, indent=2))


def cmd_mark(args):
    out = call("conversations.mark", channel=args.channel, ts=args.ts)
    print(json.dumps(out, indent=2))


def cmd_react(args):
    """Add or remove one of Pablo's emoji reactions on the message at a permalink.

    Already in the state asked for (Slack's `already_reacted` or `no_reaction`)
    counts as done, so a repeated call is harmless."""
    name = args.emoji.strip(":")
    if not re.fullmatch(r"[a-z0-9_+'-]{1,100}", name):
        _fail("emoji must be a Slack emoji name, such as done or agent-working-on-it", 2)
    try:
        info = parse_permalink(args.url)
    except ValueError as e:
        _fail(str(e), 2)
    _verify_permalink_workspace(info)
    method, settled = ("reactions.remove", "no_reaction") if args.remove else ("reactions.add", "already_reacted")
    status = "removed" if args.remove else "added"
    try:
        call(method, channel=info["channel"], timestamp=info["message_ts"], name=name)
    except ApiError as e:
        if e.error != settled:
            raise
        status = "unchanged"
    print(json.dumps({"status": status, "emoji": name, "channel": info["channel"], "ts": info["message_ts"]}))


def cmd_unreads(args):
    """Internal client.counts endpoint — returns per-channel unread state.
    The unofficial slack-mcp-server's conversations_unreads tool wraps this."""
    out = call("client.counts")
    print(json.dumps(out, indent=2))


def cmd_saved_list(args):
    """List "Save for later" items (internal saved.list endpoint; stars.list
    is the legacy API and returns nothing for Later items)."""
    out = call("saved.list", limit=args.limit)
    print(json.dumps(out, indent=2))


def _saved_items():
    """Every uncompleted saved item, from a complete paged saved.list."""
    items, cursor, seen = [], "", set()
    while True:
        params = {"limit": 50}
        if cursor:
            params["cursor"] = cursor
        out = call("saved.list", **params)
        page = out.get("saved_items")
        if not isinstance(page, list):
            _fail("saved.list returned no saved_items list")
        items.extend(page)
        cursor = (out.get("response_metadata") or {}).get("next_cursor") or ""
        if not cursor:
            return items
        if cursor in seen:
            _fail("saved.list repeated a cursor")
        seen.add(cursor)


def cmd_complete_todo(args):
    """Complete a message's to-do if it is still the same mark.
    The mark is Slack's date_created for the item, so a message marked again
    after completion is a different mark and is left alone."""
    if not re.fullmatch(r"[CGD][A-Z0-9]{8,}", args.channel):
        _fail("complete-todo requires an exact channel ID")
    if not re.fullmatch(r"[0-9]+\.[0-9]{6}", args.ts):
        _fail("complete-todo requires an exact message timestamp")
    match = [i for i in _saved_items()
             if i.get("item_type") == "message" and i.get("item_id") == args.channel
             and i.get("ts") == args.ts]
    if not match:
        status = "absent"
    elif match[0].get("todo_state") != "to_do":
        status = "not-todo"
    elif str(match[0].get("date_created")) != str(args.mark):
        status = "remarked"
    else:
        call("saved.update", item_type="message", item_id=args.channel,
             ts=args.ts, mark="completed")
        status = "completed"
    print(json.dumps({"status": status, "channel": args.channel, "ts": args.ts}))


def cmd_uncomplete_todo(args):
    """Make a message's completed to-do a to-do again.
    saved.list holds only open items, so a message listed there is left as
    it is: a to-do already (listed), or saved for later by the user
    (not-todo). Otherwise the write is the one Slack's web client makes to
    undo a completion, with the item's kind stated: uncompleted alone
    brought the item back as a to-do that Slack turned into a plain saved
    item two minutes later (20 Nov 2026), while with `todo_state` it stayed
    a to-do and kept its reminder."""
    if not re.fullmatch(r"[CGD][A-Z0-9]{8,}", args.channel):
        _fail("uncomplete-todo requires an exact channel ID")
    if not re.fullmatch(r"[0-9]+\.[0-9]{6}", args.ts):
        _fail("uncomplete-todo requires an exact message timestamp")
    match = [i for i in _saved_items()
             if i.get("item_type") == "message" and i.get("item_id") == args.channel
             and i.get("ts") == args.ts]
    if match:
        status = "listed" if match[0].get("todo_state") == "to_do" else "not-todo"
    else:
        call("saved.update", item_type="message", item_id=args.channel,
             ts=args.ts, mark="uncompleted", todo_state="to_do")
        status = "restored"
    print(json.dumps({"status": status, "channel": args.channel, "ts": args.ts}))


def cmd_unsave(args):
    """Remove a "Save for later" item (internal saved.delete endpoint).
    For message items, item_id is the CHANNEL id and ts the message ts."""
    if not re.fullmatch(r"[CGD][A-Z0-9]{8,}", args.channel):
        _fail("Unsave requires an exact channel ID")
    if not re.fullmatch(r"[0-9]+\.[0-9]{6}", args.ts):
        _fail("Unsave requires an exact message timestamp")
    out = call("saved.delete", item_id=args.channel, item_type="message", ts=args.ts)
    print(json.dumps(out, indent=2))


# A reply posted at the top of a channel instead of in its thread reads as a new, unrelated
# message (a DM on 2026-11-02, #ops-fias on 2026-12-01). The rule that a reply goes where the
# message was written was prose in service-access.md and did not hold, so the place is now a
# choice the caller has to make: `send --channel` with neither a thread nor --top-level sends
# nothing.
TOP_LEVEL_REFUSAL = (
    "Not sent: --channel alone would start a new top-level message. A reply goes where the "
    "message it answers was written: pass that message's --permalink, or --thread-ts with its "
    "thread (`slack.py replies CHANNEL TS` shows a message's thread_ts). Pass --top-level only "
    "for a message meant to start a new conversation.")


def cmd_send(args):
    """Post a message Pablo approved, as him, and print its receipt.

    Never retried: a request that got no response may have posted, so the
    caller reconciles with `history` or `replies` (exit 3) before sending again.
    """
    text = sys.stdin.read().removesuffix("\n") if args.stdin else args.text
    if not isinstance(text, str) or not text.strip():
        _fail("Nothing to send", 2)
    import agent_prefix
    text = agent_prefix.apply(text, args.reviewed, "slack.py send", args.programmatic,
                              forethought=_workspace == "forethought")
    if args.permalink:
        if args.thread_ts:
            _fail("--thread-ts goes with --channel; a permalink already names its thread", 2)
        if args.top_level:
            _fail("--top-level goes with --channel; a permalink replies in its message's thread", 2)
        try:
            info = parse_permalink(args.permalink)
        except ValueError as error:
            _fail(str(error), 2)
        _verify_permalink_workspace(info)
        channel, thread_ts = info["channel"], info["thread_ts"] or info["message_ts"]
    else:
        channel, thread_ts = args.channel, args.thread_ts
        if not re.fullmatch(r"[CGD][A-Z0-9]{8,}", channel):
            _fail("Send requires an exact channel ID", 2)
        if thread_ts is not None and not re.fullmatch(r"[0-9]+\.[0-9]{6}", thread_ts):
            _fail("Invalid Slack thread timestamp", 2)
        if thread_ts is not None and args.top_level:
            _fail("--top-level and --thread-ts contradict each other", 2)
        if thread_ts is None and not args.top_level:
            _fail(TOP_LEVEL_REFUSAL, 2)
    try:
        out = call("chat.postMessage", channel=channel, text=text, thread_ts=thread_ts,
                   **_rich_params(text, args.rich))
    except _NoResponse:
        _fail("No response from Slack: the message may or may not have been sent. "
              "Check `history` or `replies` before retrying.", 3)
    message = dict(out.get("message") or {}, ts=out.get("ts"))
    _add_permalinks({"messages": [message]}, channel)
    print(json.dumps({"status": "sent", "workspace": _workspace, "channel": out.get("channel", channel),
                      "ts": out.get("ts"), "thread_ts": thread_ts,
                      "permalink": message.get("permalink"), "text": text,
                      "composer": _clear_staged_draft(channel, thread_ts)}))


def cmd_edit(args):
    """Replace the text of one of Pablo's own messages with approved text.

    Never retried: on no response (exit 3) the caller checks the message
    with `history` or `replies` before editing again.
    """
    text = sys.stdin.read().removesuffix("\n") if args.stdin else args.text
    if not isinstance(text, str) or not text.strip():
        _fail("Nothing to write", 2)
    import agent_prefix
    text = agent_prefix.apply(text, args.reviewed, "slack.py edit", args.programmatic,
                              forethought=_workspace == "forethought")
    try:
        info = parse_permalink(args.permalink)
    except ValueError as error:
        _fail(str(error), 2)
    _verify_permalink_workspace(info)
    channel, ts = info["channel"], info["message_ts"]
    try:
        out = call("chat.update", channel=channel, ts=ts, text=text,
                   **_rich_params(text, args.rich))
    except _NoResponse:
        _fail("No response from Slack: the edit may or may not have been applied. "
              "Check `history` or `replies` before retrying.", 3)
    print(json.dumps({"status": "edited", "workspace": _workspace, "channel": out.get("channel", channel),
                      "ts": out.get("ts", ts), "permalink": args.permalink, "text": text}))


NOTICE_SUBTYPES = ("channel_join", "channel_topic", "channel_purpose", "group_join", "group_topic", "group_purpose")


def cmd_delete_notices(args):
    """Delete one user's membership and settings notices in a channel (never ordinary messages)."""
    subtypes = set(args.subtype or NOTICE_SUBTYPES)
    history = call("conversations.history", channel=args.channel, limit=200)
    for msg in history.get("messages", []):
        if msg.get("subtype") in subtypes and msg.get("user") == args.user:
            if not args.dry_run:
                call("chat.delete", channel=args.channel, ts=msg["ts"])
            print(json.dumps({"status": "would delete" if args.dry_run else "deleted", "channel": args.channel,
                              "ts": msg["ts"], "subtype": msg["subtype"], "text": msg.get("text", "")[:120]}))


def _rich_params(text, rich):
    """Return the `blocks` parameter that renders TEXT as the composer would.

    With RICH, bullet lines become real Slack lists (slack_rich_text.py);
    TEXT stays as the notification and fallback text.
    """
    if not rich:
        return {}
    import slack_rich_text
    return {"blocks": json.dumps(slack_rich_text.to_blocks(text), ensure_ascii=False)}


def _clear_staged_draft(channel, thread_ts):
    """Empty a copy of the draft that copy-slack-draft staged in this conversation's composer.

    Otherwise Pablo could send it a second time from Emacs. Returns that helper's
    outcome ("nothing-staged", "cleared", "absent" or "kept", when the composer
    holds his own text), or "uncertain"; the message is sent either way.
    """
    if thread_ts:
        domain = WORKSPACES[_workspace].get("domain")
        if not domain:
            return "uncertain"
        target = ["--permalink", f"https://{domain}/archives/{channel}/p{thread_ts.replace('.', '')}"]
    else:
        target = ["--channel", channel, "--workspace", _workspace]
    helper = os.path.join(os.path.dirname(os.path.realpath(__file__)), "copy-slack-draft")
    try:
        done = subprocess.run([sys.executable, "-B", helper, "--clear", *target],
                              capture_output=True, text=True, timeout=90)
        return json.loads(done.stdout.strip().splitlines()[-1]).get("clear") or "uncertain"
    except (OSError, ValueError, IndexError, AttributeError, subprocess.SubprocessError):
        return "uncertain"


def cmd_file(args):
    """Download a Slack-hosted file (files.slack.com url_private*) to a local path."""
    _validate_credential_url(args.url, "files.slack.com")
    xoxc, xoxd = _tokens()
    req = urllib.request.Request(
        args.url,
        headers={"Authorization": f"Bearer {xoxc}", "Cookie": f"d={xoxd}{_bound_suffix()}"},
    )
    try:
        data, ctype = _read_file_response(req)
    except (OSError, ValueError, http.client.HTTPException):
        _fail("Slack file response could not be read")
    if ctype.startswith("text/html"):
        sys.stderr.write("ERROR: got an HTML page instead of the file (auth or access problem)\n")
        sys.exit(1)
    with open(args.output, "wb") as fh:
        fh.write(data)
    print(json.dumps({"ok": True, "path": args.output, "bytes": len(data), "content_type": ctype}))


def _read_file_response(request):
    """Return (bytes, content type) for an authenticated files.slack.com request.

    Some workspaces (baish, 2026-10-26) answer with a 302 to a pre-signed
    slack-files.com URL. That URL is fetched without credentials, so they
    still never leave files.slack.com."""
    opener = urllib.request.build_opener(_NoCredentialRedirects())
    try:
        response = opener.open(request, timeout=REQUEST_TIMEOUT)
    except urllib.error.HTTPError as error:
        location = error.headers.get("Location", "") if error.code in (301, 302, 303, 307, 308) else ""
        status = error.code
        error.close()
        if not _is_presigned_file_url(location):
            _fail(f"Slack request failed with HTTP {status}")
        response = opener.open(location, timeout=REQUEST_TIMEOUT)
    with response:
        return response.read(), response.headers.get("Content-Type", "")


def _is_presigned_file_url(url):
    """Return whether URL is an https slack-files.com download link."""
    try:
        parsed = urllib.parse.urlsplit(url)
        return (parsed.scheme == "https" and parsed.hostname == "slack-files.com"
                and parsed.port in (None, 443) and parsed.username is None
                and parsed.path.startswith("/files-pri"))
    except ValueError:
        return False


# Forethought's shared rule (ph-ps AGENTS.md, "Conventions"): an agent that starts work on a request someone made in
# Slack reacts to that message first, so the requester sees someone is on it and Peter or Pablo knows the other has
# it. Agents missed the rule when a message reached them for another purpose, so every read of Forethought messages
# ends with this reminder, on stderr to keep stdout's JSON clean (Pablo, 27 Nov 2026).
REACT_REMINDER = (
    "REMINDER: if you are about to act on a request made in one of these messages (a feature, a fix, a question), "
    "react to that message first, before any other step: `slack.py -w forethought react PERMALINK agent-working-on-it`. "
    "When the work is done: `react PERMALINK agent-working-on-it --remove`, then `react PERMALINK done`. "
    "React only on the messages you are handling.\n"
)


def _remind_to_react(func):
    if _workspace == "forethought" and func in (cmd_search, cmd_history, cmd_replies, cmd_permalink, cmd_unreads):
        sys.stderr.write(REACT_REMINDER)


def main():
    p = argparse.ArgumentParser(description="Slack web-API wrapper (xoxc/xoxd auth)")
    p.add_argument(
        "-w",
        "--workspace",
        help=(
            "Workspace key (or set SLACK_WORKSPACE). Without either: the workspace "
            f"that owns the permalink given, else {DEFAULT_WORKSPACE}. "
            f"Valid: {', '.join(sorted(WORKSPACES))}."
        ),
    )
    sub = p.add_subparsers(dest="cmd", required=True)

    s = sub.add_parser("search", help="search messages (one page of search.messages)")
    s.add_argument("query")
    s.add_argument("--max", type=int, default=20, help="Results per page (1..100)")
    s.add_argument("--page", type=int, default=1, help="Explicit result page (1..100); no automatic sweep")
    s.add_argument("--sort", choices=["score", "timestamp"], default="timestamp")
    s.set_defaults(func=cmd_search)

    h = sub.add_parser("history", help="read a channel's recent messages")
    h.add_argument("channel")
    h.add_argument("--limit", type=int, default=50)
    h.add_argument("--oldest")
    h.add_argument("--latest")
    h.add_argument("--cursor")
    h.set_defaults(func=cmd_history)

    r = sub.add_parser("replies", help="read a thread, given its channel ID and thread timestamp")
    r.add_argument("channel")
    r.add_argument("thread_ts")
    r.add_argument("--limit", type=int, default=200)
    r.add_argument("--cursor")
    r.add_argument(
        "--no-resolve-users",
        action="store_false",
        dest="resolve_users",
        help="Do not enrich message user IDs with Slack profile names.",
    )
    r.set_defaults(resolve_users=True)
    r.set_defaults(func=cmd_replies)

    pl = sub.add_parser("read-link", aliases=["permalink"],
                        help="read the message at a Slack link, with its thread")
    pl.add_argument("url")
    pl.add_argument("--limit", type=int, default=200)
    pl.add_argument("--cursor")
    pl.add_argument(
        "--no-resolve-users",
        action="store_false",
        dest="resolve_users",
        help="Do not enrich message user IDs with Slack profile names.",
    )
    pl.set_defaults(resolve_users=True)
    pl.set_defaults(func=cmd_permalink)

    c = sub.add_parser("channels", help="list every visible conversation, optionally filtered")
    c.add_argument("query", nargs="?")
    c.add_argument("--types", default="public_channel,private_channel")
    c.set_defaults(func=cmd_channels)

    mb = sub.add_parser("members", help="list a conversation's members (read-only)")
    mb.add_argument("channel", help="conversation ID, or a channel name")
    mb.add_argument("--names", action="store_true", help="add each member's names and guest status")
    mb.add_argument("--guests", action="store_true", help="list only guests (single- or multi-channel)")
    mb.set_defaults(func=cmd_members)

    j = sub.add_parser("join", help="join public channels by name or ID")
    j.add_argument("channels", nargs="+")
    j.add_argument("--dry-run", action="store_true")
    j.set_defaults(func=cmd_join)

    us = sub.add_parser("users-search", help="find users by name or handle")
    us.add_argument("query")
    us.add_argument("--max", type=int, default=20)
    us.set_defaults(func=cmd_users_search)

    ui = sub.add_parser("user-info", help="show one user's profile, given the user ID")
    ui.add_argument("user_id")
    ui.set_defaults(func=cmd_user_info)

    m = sub.add_parser("mark", help="mark a channel as read up to a timestamp")
    m.add_argument("channel")
    m.add_argument("ts")
    m.set_defaults(func=cmd_mark)

    re_ = sub.add_parser("react", help="add (or --remove) Pablo's emoji reaction on the message at a permalink")
    re_.add_argument("url", help="the message's permalink")
    re_.add_argument("emoji", help="emoji name, with or without colons")
    re_.add_argument("--remove", action="store_true")
    re_.set_defaults(func=cmd_react)

    sl = sub.add_parser("saved-list", help="list messages saved for Later")
    sl.add_argument("--limit", type=int, default=50)
    sl.set_defaults(func=cmd_saved_list)

    un = sub.add_parser("unsave", help="remove a message from Later")
    un.add_argument("channel")
    un.add_argument("ts")
    un.set_defaults(func=cmd_unsave)

    ct = sub.add_parser("complete-todo", help="mark a saved message's to-do completed")
    ct.add_argument("channel")
    ct.add_argument("ts")
    ct.add_argument("--mark", required=True)
    ct.set_defaults(func=cmd_complete_todo)

    ut = sub.add_parser("uncomplete-todo", help="make a completed to-do a to-do again")
    ut.add_argument("channel")
    ut.add_argument("ts")
    ut.set_defaults(func=cmd_uncomplete_todo)

    se = sub.add_parser("send", help="post a message Pablo approved, as him")
    target = se.add_mutually_exclusive_group(required=True)
    target.add_argument("--permalink", help="reply in the thread of the message at this URL")
    target.add_argument("--channel", help="channel ID; needs --thread-ts or --top-level")
    se.add_argument("--thread-ts", help="with --channel: reply in this thread")
    se.add_argument("--top-level", action="store_true",
                    help="with --channel: start a new top-level message instead of replying in a thread")
    body = se.add_mutually_exclusive_group(required=True)
    body.add_argument("--text")
    body.add_argument("--stdin", action="store_true", help="read the text from stdin")
    se.add_argument("--reviewed", metavar="FILE",
                    help="Pablo approved this exact text in review FILE: send it without the [agent] prefix")
    se.add_argument("--programmatic", action="store_true",
                    help='a step of a skill or other programmatic path is sending this: no [agent] prefix (agent_prefix.py)')
    se.add_argument("--rich", action="store_true",
                    help="send as rich text, so bullet lines (•, ◦ or indented) become real Slack lists")
    se.set_defaults(func=cmd_send)

    ed = sub.add_parser("edit", help="replace the text of one of Pablo's own messages with approved text")
    ed.add_argument("--permalink", required=True, help="the message to edit")
    ebody = ed.add_mutually_exclusive_group(required=True)
    ebody.add_argument("--text")
    ebody.add_argument("--stdin", action="store_true", help="read the text from stdin")
    ed.add_argument("--reviewed", metavar="FILE",
                    help="Pablo approved this exact text in review FILE: no [agent] prefix")
    ed.add_argument("--programmatic", action="store_true",
                    help="a step of a skill or other programmatic path is editing: no [agent] prefix")
    ed.add_argument("--rich", action="store_true",
                    help="send as rich text, so bullet lines (•, ◦ or indented) become real Slack lists")
    ed.set_defaults(func=cmd_edit)

    dn = sub.add_parser("delete-notices", help="delete one user's join/topic/description notices in a channel")
    dn.add_argument("channel")
    dn.add_argument("--user", required=True, help="whose notices (e.g. a bot's user ID)")
    dn.add_argument("--subtype", action="append", choices=NOTICE_SUBTYPES)
    dn.add_argument("--dry-run", action="store_true")
    dn.set_defaults(func=cmd_delete_notices)

    u = sub.add_parser("unreads", help="show per-channel unread counts")
    u.set_defaults(func=cmd_unreads)

    f = sub.add_parser("file", help="download a files.slack.com url_private to OUTPUT")
    f.add_argument("url")
    f.add_argument("output")
    f.set_defaults(func=cmd_file)

    args = p.parse_args()
    global _workspace
    _workspace = _select_workspace(args)
    args.func(args)
    _remind_to_react(args.func)


if __name__ == "__main__":
    main()
