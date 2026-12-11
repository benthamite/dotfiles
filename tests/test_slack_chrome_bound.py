"""slack_chrome's handling of sessions that need the short-lived `dbd` cookie."""

import importlib.util
import json
import time
from pathlib import Path

import pytest

SPEC = importlib.util.spec_from_file_location(
    "slack_chrome", Path(__file__).resolve().parents[1] / "claude/bin/slack_chrome.py")
sc = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(sc)

DOMAIN = "example.slack.com"


@pytest.fixture
def cache(tmp_path, monkeypatch):
    monkeypatch.setattr(sc, "CACHE", tmp_path)

    def write(**data):
        (tmp_path / f"{DOMAIN}.json").write_text(json.dumps(data))

    return write


def test_no_cache_needs_no_bound_cookie(cache):
    assert sc.bound_cookie(DOMAIN) is None


def test_unbound_session_needs_no_bound_cookie(cache):
    cache(token="t", cookie="c", profile="P")
    assert sc.bound_cookie(DOMAIN) is None


def test_unexpired_cached_bound_cookie_is_used_without_reading_chrome(cache, monkeypatch):
    cache(token="t", cookie="c", profile="P", bound=True, dbd="cached",
          dbd_expires=time.time() + 600)
    monkeypatch.setattr(sc, "_bound", lambda profile: pytest.fail("Chrome was read"))
    assert sc.bound_cookie(DOMAIN) == "cached"


def test_expired_bound_cookie_is_read_again_from_the_same_profile(cache, monkeypatch, tmp_path):
    cache(token="t", cookie="c", profile="P", bound=True, dbd="old",
          dbd_expires=time.time() - 1)
    expires = time.time() + 900
    seen = []
    monkeypatch.setattr(sc, "_bound", lambda profile: seen.append(profile) or ("new", expires))
    assert sc.bound_cookie(DOMAIN) == "new"
    assert seen == ["P"]
    stored = json.loads((tmp_path / f"{DOMAIN}.json").read_text())
    assert (stored["dbd"], stored["dbd_expires"], stored["token"]) == ("new", expires, "t")


def test_bound_session_without_a_valid_cookie_in_chrome_is_unavailable(cache, monkeypatch):
    cache(token="t", cookie="c", profile="P", bound=True, dbd="old",
          dbd_expires=time.time() - 1)
    monkeypatch.setattr(sc, "_bound", lambda profile: None)
    with pytest.raises(sc.Unavailable, match="dbd"):
        sc.bound_cookie(DOMAIN)


def test_refresh_sends_the_bound_cookie_with_every_request_and_caches_it(cache, monkeypatch, tmp_path):
    expires = time.time() + 900
    calls = []
    monkeypatch.setattr(sc, "_profile_cookies", lambda: [("P", "xoxd-c")])
    monkeypatch.setattr(sc, "_bound", lambda profile: ("bound", expires))

    def request(url, cookie, data=None, token=None, dbd=None):
        calls.append((url.rsplit("/", 1)[-1], dbd))
        if url.endswith("/ssb/redirect"):
            return '"api_token":"xoxc-1"'
        return json.dumps({"ok": True, "url": f"https://{DOMAIN}/"})

    monkeypatch.setattr(sc, "_request", request)
    assert sc.refresh(DOMAIN) == ("xoxc-1", "xoxd-c")
    assert calls == [("redirect", "bound"), ("auth.test", "bound")]
    stored = json.loads((tmp_path / f"{DOMAIN}.json").read_text())
    assert stored["bound"] is True and stored["dbd"] == "bound"


def test_refresh_says_slack_refused_when_a_token_fails_verification(cache, monkeypatch):
    monkeypatch.setattr(sc, "_profile_cookies", lambda: [("P", "xoxd-c")])
    monkeypatch.setattr(sc, "_bound", lambda profile: None)
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie, dbd=None: "xoxc-1")
    monkeypatch.setattr(sc, "_verify", lambda *a: False)
    with pytest.raises(sc.Unavailable, match="Slack refused"):
        sc.refresh(DOMAIN)
