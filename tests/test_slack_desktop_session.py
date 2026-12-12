"""slack_chrome reads Slack session credentials from the desktop app only."""

import importlib.util
import json
from pathlib import Path

import pytest

SPEC = importlib.util.spec_from_file_location(
    "slack_chrome", Path(__file__).resolve().parents[1] / "claude/bin/slack_chrome.py")
sc = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(sc)

DOMAIN = "example.slack.com"


@pytest.fixture(autouse=True)
def no_real_stores(monkeypatch, tmp_path):
    """No test reads the real Keychain, desktop app store, cache or network."""
    monkeypatch.setattr(sc, "CACHE", tmp_path)
    monkeypatch.setattr(sc, "DESKTOP", tmp_path / "no-app")
    monkeypatch.setattr(sc, "_safe_storage_key", lambda: pytest.fail("the Keychain was read"))
    monkeypatch.setattr(sc, "_request", lambda *a, **k: pytest.fail("the network was used"))


def stored(tmp_path):
    return json.loads((tmp_path / f"{DOMAIN}.json").read_text())


def test_refresh_caches_the_desktop_apps_pair(monkeypatch, tmp_path):
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: "xoxd-desktop")
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie: "xoxc-t")
    monkeypatch.setattr(sc, "_verify", lambda domain, token, cookie: True)
    assert sc.refresh(DOMAIN) == ("xoxc-t", "xoxd-desktop")
    assert stored(tmp_path) == {"token": "xoxc-t", "cookie": "xoxd-desktop",
                                "source": sc.SOURCE}
    assert sc.cached(DOMAIN) == ("xoxc-t", "xoxd-desktop")


def test_refresh_names_a_workspace_the_app_is_not_signed_in_to(monkeypatch):
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: "xoxd-desktop")
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie: None)
    with pytest.raises(sc.Unavailable, match=f"not signed in to {DOMAIN}"):
        sc.refresh(DOMAIN)


def test_refresh_reports_a_token_slack_refuses(monkeypatch, tmp_path):
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: "xoxd-desktop")
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie: "xoxc-t")
    monkeypatch.setattr(sc, "_verify", lambda domain, token, cookie: False)
    with pytest.raises(sc.Unavailable, match="refused it in auth.test"):
        sc.refresh(DOMAIN)
    assert not (tmp_path / f"{DOMAIN}.json").exists()


def test_missing_app_is_unavailable():
    with pytest.raises(sc.Unavailable, match="not installed"):
        sc.refresh(DOMAIN)


def test_a_pair_cached_from_chrome_is_never_used(monkeypatch, tmp_path):
    """Sent without Chrome's `dbd` cookie, such a pair gets the browser signed out."""
    (tmp_path / f"{DOMAIN}.json").write_text(json.dumps(
        {"token": "xoxc-old", "cookie": "xoxd-chrome", "profile": "Profile 10",
         "bound": True, "dbd": "x", "dbd_expires": 0}))
    assert sc.cached(DOMAIN) is None
    monkeypatch.setattr(sc, "_verify", lambda domain, token, cookie:
                        cookie != "xoxd-chrome" or pytest.fail("the Chrome pair was sent"))
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: "xoxd-desktop")
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie: "xoxc-t")
    sc.ensure(DOMAIN)
    assert stored(tmp_path)["cookie"] == "xoxd-desktop"


def test_ensure_keeps_a_cached_pair_slack_accepts(monkeypatch, tmp_path):
    (tmp_path / f"{DOMAIN}.json").write_text(json.dumps(
        {"token": "xoxc-t", "cookie": "xoxd-desktop", "source": sc.SOURCE}))
    monkeypatch.setattr(sc, "_verify", lambda domain, token, cookie: True)
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: pytest.fail("the app was read"))
    sc.ensure(DOMAIN)


def test_ensure_refreshes_a_cached_pair_slack_rejects(monkeypatch, tmp_path):
    (tmp_path / f"{DOMAIN}.json").write_text(json.dumps(
        {"token": "xoxc-old", "cookie": "xoxd-old", "source": sc.SOURCE}))
    monkeypatch.setattr(sc, "_verify", lambda domain, token, cookie: token == "xoxc-new")
    monkeypatch.setattr(sc, "_desktop_cookie", lambda: "xoxd-new")
    monkeypatch.setattr(sc, "_token_for", lambda domain, cookie: "xoxc-new")
    sc.ensure(DOMAIN)
    assert stored(tmp_path)["token"] == "xoxc-new"
