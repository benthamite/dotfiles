"""Fresh Slack session credentials, read from the Slack desktop app.

slack.py and Emacs Slack act as Pablo with a client login (the `xoxc-` token
and the `d` cookie), which Slack invalidates whenever that client session
ends. Copying them by hand after each reset was the recurring chore this
module removes: when Slack rejects the stored credentials, it reads the
current ones.

- The `d` cookie comes from the Slack desktop app's cookie database
  (`~/Library/Application Support/Slack/Cookies`), read from a private copy so
  the app's files are untouched. The app encrypts it with AES-128-CBC under a
  key derived (PBKDF2-SHA1, salt "saltysalt", 1003 rounds) from the "Slack
  Safe Storage" Keychain item. The first read makes macOS ask Pablo to allow
  Keychain access; "Always Allow" makes later reads unattended. One cookie
  covers every workspace the app is signed in to.
- The `xoxc-` token follows from the cookie: the workspace's `/ssb/redirect`
  page, fetched with that cookie, embeds it (`"api_token":"xoxc-…"`).
- The pair is checked with `auth.test` (the team's domain must match) and
  cached in ~/.cache/slack-chrome/<domain>.json (0600), so the Keychain and
  the app's store are read only when Slack rejects the cached pair.

Why the desktop app and not Chrome, which this module read from 2026-10-24 to
2026-12-11 (hence its name and the cache directory's, kept because the agent
guard's sensitive-read rules and Emacs name them): a Slack session started in
desktop Chrome since 16 November 2026 is device-bound. It carries `dbd`, a
cookie that lasts half an hour and that only Chrome can renew, and Slack
refuses the `d` cookie without it (HTTP 403), then signs the browser out. The
desktop app's session has no such cookie. emacs-slack's maintainer made the
same move (emacs-slack/emacs-slack 4ff5742b, 2026-12-08). Reading Chrome also
needed the "Chrome Safe Storage" key, which unlocks every Chrome cookie; this
module no longer asks for it (Pablo, 2026-12-11).

Values are never printed.
"""

import hashlib
import json
import os
import re
import shutil
import sqlite3
import subprocess
import tempfile
import urllib.parse
import urllib.request
from pathlib import Path

DESKTOP = Path.home() / "Library/Application Support/Slack"
SOURCE = "Slack desktop app"
STORAGE = "Slack Safe Storage"
CACHE = Path.home() / ".cache/slack-chrome"
TIMEOUT = 20
_key = None


class Unavailable(Exception):
    """The Slack desktop app yields no working credentials for the workspace."""


def _safe_storage_key() -> bytes:
    global _key
    if _key is None:
        out = subprocess.run(
            ["/usr/bin/security", "find-generic-password", "-w", "-s", STORAGE],
            capture_output=True, text=True, timeout=120)
        if out.returncode != 0 or not out.stdout.strip():
            raise Unavailable(f"Keychain access to {STORAGE} was refused")
        _key = hashlib.pbkdf2_hmac("sha1", out.stdout.strip().encode(), b"saltysalt",
                                   1003, 16)
    return _key


def _decrypt(encrypted: bytes, host: str, db_version: int) -> str:
    from cryptography.hazmat.primitives.ciphers import Cipher, algorithms, modes
    if not encrypted.startswith(b"v10"):
        raise Unavailable("unsupported cookie encryption in the Slack desktop app")
    dec = Cipher(algorithms.AES(_safe_storage_key()), modes.CBC(b" " * 16)).decryptor()
    plain = dec.update(encrypted[3:]) + dec.finalize()
    plain = plain[:-plain[-1]]  # PKCS#7 padding
    if db_version >= 24:  # Chromium prefixes SHA-256(host_key) since DB version 24
        if plain[:32] != hashlib.sha256(host.encode()).digest():
            raise Unavailable("the Slack desktop app's cookie failed its integrity check")
        plain = plain[32:]
    return plain.decode()


def _cookie_rows() -> tuple[int, list[tuple[str, bytes]]]:
    """Return the cookie database's version and its (host, encrypted `d`) rows.

    The database is read from a private copy that includes its write-ahead
    log, where a cookie set since the app's last checkpoint still lives.
    """
    source = DESKTOP / "Cookies"
    if not source.exists():
        raise Unavailable("the Slack desktop app is not installed or has never signed in")
    with tempfile.TemporaryDirectory(prefix="slack-session-") as tmp:
        copy = Path(tmp) / "Cookies"
        try:
            shutil.copy2(source, copy)
            for side in ("-wal", "-shm"):
                if Path(f"{source}{side}").exists():
                    shutil.copy2(f"{source}{side}", f"{copy}{side}")
            db = sqlite3.connect(copy)
            version = int((db.execute("SELECT value FROM meta WHERE key='version'")
                           .fetchone() or [0])[0])
            rows = db.execute("SELECT host_key, encrypted_value FROM cookies "
                              "WHERE name='d' AND host_key LIKE '%slack.com'").fetchall()
            db.close()
        except (OSError, sqlite3.Error) as exc:
            raise Unavailable(f"the Slack desktop app's cookie database could not be "
                              f"read ({type(exc).__name__})") from exc
    return version, rows


def _desktop_cookie() -> str:
    """Return the Slack desktop app's `d` cookie."""
    version, rows = _cookie_rows()
    for host, enc in rows:
        try:
            value = _decrypt(enc, host, version)
        except (ValueError, UnicodeDecodeError):
            continue
        if value.startswith("xoxd-"):
            return value
    raise Unavailable("the Slack desktop app is signed out: it holds no session cookie")


def _request(url, cookie, data=None, token=None):
    headers = {"Cookie": f"d={urllib.parse.quote(cookie, safe='%')}",
               "User-Agent": "Mozilla/5.0 (Macintosh) slack.py"}
    if token:
        headers["Authorization"] = f"Bearer {token}"
    body = urllib.parse.urlencode(data).encode() if data is not None else None
    req = urllib.request.Request(url, data=body, headers=headers)
    with urllib.request.urlopen(req, timeout=TIMEOUT) as resp:
        return resp.read().decode("utf-8", "replace")


def _token_for(domain: str, cookie: str) -> str | None:
    try:
        # The workspace root no longer embeds it (2026-10-24); /ssb/redirect,
        # Slack's desktop-app handoff page, does.
        page = _request(f"https://{domain}/ssb/redirect", cookie)
    except OSError:
        return None
    match = re.search(r'"api_token":"(xoxc-[0-9A-Za-z-]+)"', page)
    return match.group(1) if match else None


def _verify(domain: str, token: str, cookie: str) -> bool:
    try:
        out = json.loads(_request("https://slack.com/api/auth.test", cookie, {}, token))
    except (OSError, ValueError):
        return False
    return out.get("ok") is True and out.get("url", "").rstrip("/").endswith(domain)


def _cache_path(domain: str) -> Path:
    return CACHE / f"{domain}.json"


def _cache(domain: str) -> dict:
    """Return DOMAIN's cache entry if the desktop app is its source, else {}.

    A pair cached from Chrome (before 2026-12-11) is never used: sent without
    Chrome's `dbd` cookie it gets the browser signed out.
    """
    try:
        data = json.loads(_cache_path(domain).read_text())
    except (OSError, ValueError):
        return {}
    if data.get("source") != SOURCE or "token" not in data or "cookie" not in data:
        return {}
    return data


def cached(domain: str) -> tuple[str, str] | None:
    data = _cache(domain)
    return (data["token"], data["cookie"]) if data else None


def _write_cache(domain: str, data: dict) -> None:
    CACHE.mkdir(parents=True, exist_ok=True, mode=0o700)
    path = _cache_path(domain)
    tmp = path.with_suffix(".tmp")
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w") as fh:
        json.dump(data, fh)
    os.replace(tmp, path)


def refresh(domain: str) -> tuple[str, str]:
    """Read current credentials for DOMAIN from the desktop app, verify, cache, return them."""
    cookie = _desktop_cookie()
    token = _token_for(domain, cookie)
    if not token:
        raise Unavailable(f"the Slack desktop app is not signed in to {domain}; add that "
                          "workspace in the app and run the command again")
    if not _verify(domain, token, cookie):
        raise Unavailable(f"the Slack desktop app yields a token for {domain}, but Slack "
                          "refused it in auth.test")
    _write_cache(domain, {"token": token, "cookie": cookie, "source": SOURCE})
    return token, cookie


def ensure(domain: str) -> None:
    """Leave a verified pair for DOMAIN in the cache, refreshing it if needed."""
    pair = cached(domain)
    if pair and _verify(domain, *pair):
        return
    refresh(domain)


def main(argv=None) -> int:
    """`slack_chrome.py ensure DOMAIN`: for Emacs Slack, which then reads the cache.

    Prints nothing on success and only a reason on failure; never a value.
    """
    import sys
    args = sys.argv[1:] if argv is None else argv
    if len(args) != 2 or args[0] != "ensure":
        sys.stderr.write("usage: slack_chrome.py ensure DOMAIN\n")
        return 2
    try:
        ensure(args[1])
    except Unavailable as exc:
        sys.stderr.write(f"slack_chrome: {exc}\n")
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
