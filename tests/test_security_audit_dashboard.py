"""Tests for the security-audit dashboard. Synthetic fixtures only."""

import http.client
import importlib.machinery
import importlib.util
import io
import json
import os
import pathlib
import re
import subprocess
import sys
import tempfile
import threading
import unittest
from contextlib import redirect_stdout
from unittest import mock


ROOT = pathlib.Path(__file__).resolve().parents[1]
SKILLS = [ROOT / "macos" / tool / "skills" / "security-audit" for tool in (".claude", ".codex")]
SCRIPT = SKILLS[0] / "scripts" / "dashboard.py"
REFERENCES = SKILLS[0] / "references"
DOMAIN_REFERENCES = ("agents.md", "secrets.md", "supply-chain.md", "machine.md", "accounts.md", "habits.md")
# Headings of the domain references that describe no check of their own.
NON_CHECK_HEADINGS = {
    "Reference maintenance", "Severity guidance", "How to ask", "Reporting", "Account tiers",
}

CATALOG = {"version": 1, "items": [
    {"id": "machine.disk", "domain": "machine", "group": "Platform", "title": "Encrypt the disk",
     "why": "A stolen Mac is unreadable.", "checklist": [], "kind": "check", "read": "script",
     "requires": [], "fix": "manual-only", "ref": "machine.md#Platform controls"},
    {"id": "machine.guest", "domain": "machine", "group": "Platform", "title": "Turn off the guest account",
     "why": "Nobody signs in without a password.", "checklist": [], "kind": "check", "read": "script",
     "requires": [], "fix": "prepared", "ref": "machine.md#Platform controls"},
    {"id": "machine.cleanup", "domain": "machine", "group": "Apps", "title": "Remove stale launch items",
     "why": "Less code runs at login.", "checklist": [], "kind": "check", "read": "agent",
     "requires": [], "fix": "agent", "ref": "machine.md#Privileged applications and persistence"},
    {"id": "accounts.money.2fa", "domain": "accounts", "group": "Money", "per": "account",
     "title": "Use a second factor on money accounts", "why": "A leaked password is not enough.",
     "checklist": [], "kind": "check", "read": "agent", "requires": ["browser"], "fix": "manual-only",
     "ref": "accounts.md#Money, identity and communication accounts"},
    {"id": "accounts.phone.lock", "domain": "accounts", "group": "Phone", "per": "device",
     "title": "Hide lock-screen notification content", "why": "Codes stay hidden on a locked phone.",
     "checklist": [], "kind": "check", "read": "agent", "requires": ["adb"], "fix": "agent",
     "ref": "accounts.md#The second-factor phone"},
    {"id": "habits.calls", "domain": "habits", "group": "Calls", "title": "Give callers no codes",
     "why": "A caller cannot prove who they are.", "checklist": [], "kind": "interview", "read": "ask",
     "requires": [], "fix": "none", "ref": "habits.md#Calls"},
]}

PROFILE = """# Security profile

Prose that must survive untouched.

## Decisions that stand

| Decision | Date | Note |
|---|---|---|
| Something kept | 2026-01-01 | his own |

## Accounts

| ID | Item | State | As of | Basis | Note |
|---|---|---|---|---|---|
| accounts.money.2fa:bank-a | Bank A: second factor | not in place | 2026-01-02 | seen | none set |
| accounts.money.2fa:bank-b | Bank B: second factor | in place | 2026-01-02 | seen | passkey |
| accounts.phone.lock:phone | Phone lock screen | not in place | 2026-01-02 | seen | shows content |
| accounts.phone.lock:tablet | Tablet lock screen | unknown | | | |

## Machine

| ID | Item | State | As of | Basis | Note |
|---|---|---|---|---|---|
| machine.disk | Disk encryption | in place | 2026-01-03 | seen | on |
| machine.guest | Guest account | accepted | 2026-01-03 | seen | he uses it \\| rarely |
| machine.cleanup | Stale launch items | not in place | 2026-01-03 | seen | <b>about 20</b> |

## Practices

| ID | Item | State | As of | Basis | Note |
|---|---|---|---|---|---|
| habits.calls | Calls | unknown | | | |
"""

CONFIG = {
    "connectors": [
        {"id": "phone-adb", "kind": "adb", "label": "Phone", "probe": ["true"]},
        {"id": "tablet-adb", "kind": "adb", "label": "Tablet", "probe": ["false"]},
        {"id": "chrome", "kind": "browser", "label": "Signed-in browser"},
    ],
    "devices": [
        {"id": "phone", "label": "Phone", "connector": "phone-adb"},
        {"id": "tablet", "label": "Tablet", "connector": "tablet-adb"},
    ],
}


def load_module():
    loader = importlib.machinery.SourceFileLoader("security_audit_dashboard", str(SCRIPT))
    spec = importlib.util.spec_from_loader("security_audit_dashboard", loader)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class Fixture(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.directory = tempfile.TemporaryDirectory()
        self.base = pathlib.Path(self.directory.name)
        self.profile = self.base / "profile.md"
        self.profile.write_text(PROFILE)
        (self.base / "catalog.json").write_text(json.dumps(CATALOG))
        self.config = dict(CONFIG, profile=str(self.profile))
        (self.base / "config.json").write_text(json.dumps(self.config))
        self.run = self.base / "run"
        patcher = mock.patch.dict(os.environ, {
            "SECURITY_AUDIT_CONFIG": str(self.base / "config.json"),
            "SECURITY_AUDIT_CATALOG": str(self.base / "catalog.json"),
            "SECURITY_AUDIT_RUN_DIR": str(self.run),
        })
        patcher.start()
        self.addCleanup(patcher.stop)
        self.addCleanup(self.directory.cleanup)

    def cli(self, *argv):
        output = io.StringIO()
        with redirect_stdout(output):
            code = self.mod.main(list(argv))
        return code, output.getvalue()

    def state(self):
        return self.mod.build_state(self.mod.load_config(), self.mod.run_dir())

    def row(self, row_id):
        return next(row for row in self.state()["rows"] if row["id"] == row_id)


class ProfileTest(Fixture):
    def test_set_rewrites_one_row_and_nothing_else(self):
        before = PROFILE.split("\n")
        code, _ = self.cli("set", "machine.cleanup", "--state", "in place", "--basis", "seen", "--note", "none left")
        self.assertEqual(code, 0)
        after = self.profile.read_text().split("\n")
        changed = [index for index, (old, new) in enumerate(zip(before, after)) if old != new]
        self.assertEqual(len(before), len(after))
        self.assertEqual(len(changed), 1)
        self.assertRegex(after[changed[0]],
                         r"^\| machine\.cleanup \| Stale launch items \| in place \| \d{4}-\d\d-\d\d \| seen \| none left \|$")

    def test_two_instances_are_set_independently(self):
        self.cli("set", "accounts.money.2fa:bank-a", "--state", "in place", "--basis", "told")
        self.assertEqual(self.row("accounts.money.2fa:bank-a")["state"], "in place")
        self.assertEqual(self.row("accounts.money.2fa:bank-b")["asof"], "2026-01-02")

    def test_set_without_note_keeps_the_note_and_escaped_pipe(self):
        self.cli("set", "machine.guest", "--state", "in place", "--basis", "seen")
        self.assertIn("he uses it \\| rarely", self.profile.read_text())

    def test_set_adds_a_new_instance_after_its_siblings(self):
        code, _ = self.cli("set", "accounts.money.2fa:bank-c", "--state", "unknown", "--basis", "told",
                           "--item", "Bank C: second factor")
        self.assertEqual(code, 0)
        lines = self.profile.read_text().split("\n")
        index = next(i for i, line in enumerate(lines) if "bank-c" in line)
        self.assertIn("bank-b", lines[index - 1])

    def test_set_refuses_unknown_catalog_id_and_missing_row(self):
        self.assertEqual(self.cli("set", "machine.nope", "--state", "in place", "--basis", "seen")[0], 2)
        self.assertEqual(self.cli("set", "machine.disk:x", "--state", "in place", "--basis", "seen")[0], 2)
        self.assertEqual(self.profile.read_text(), PROFILE)

    def test_state_mapping(self):
        mapping = self.mod.page_state
        self.assertEqual(mapping("in place", "agent"), "done")
        self.assertEqual(mapping("partly", "agent"), "todo")
        self.assertEqual(mapping("not in place", "manual-only"), "needs-you")
        self.assertEqual(mapping("accepted", "agent"), "decided")
        self.assertEqual(mapping("deferred", "manual"), "decided")
        self.assertEqual(mapping("n/a", "agent"), "na")
        self.assertEqual(mapping("unknown", "agent"), "unknown")

    def test_check_profile_passes_and_catches_problems(self):
        code, output = self.cli("check-profile")
        self.assertEqual(code, 0, output)
        self.profile.write_text(PROFILE.replace("| machine.disk |", "| |")
                                .replace("accounts.phone.lock:tablet", "accounts.phone.lock:watch")
                                .replace("| habits.calls | Calls | unknown | | | |", "| habits.calls | Calls |"))
        code, output = self.cli("check-profile")
        report = json.loads(output)
        self.assertEqual(code, 1)
        self.assertEqual(report["rows_without_id"], ["Disk encryption"])
        self.assertEqual(report["bad_device_instances"], ["accounts.phone.lock:watch"])
        self.assertIn("machine.disk", report["missing_items"])
        self.assertEqual(len(report["unparsed"]), 1)

    def test_check_profile_against_catches_a_changed_cell(self):
        old = self.base / "old.md"
        old.write_text(PROFILE.replace("| ID | ", "| ").replace("|---|---|---|---|---|---|", "|---|---|---|---|---|")
                       .replace("| machine.disk | ", "| ").replace("| machine.guest | ", "| ")
                       .replace("| machine.cleanup | ", "| "))
        code, output = self.cli("check-profile", "--against", str(old))
        self.assertEqual(code, 0, output)
        self.profile.write_text(PROFILE.replace("<b>about 20</b>", "about 2"))
        code, output = self.cli("check-profile", "--against", str(old))
        self.assertEqual(code, 1)
        self.assertEqual(json.loads(output)["against"]["rows_changed_or_lost"], ["Stale launch items"])


class RunStateTest(Fixture):
    def test_failed_read_leaves_state_and_date_and_shows_not_verified(self):
        self.cli("checked", "machine.disk", "--result", "not-checked", "--reason", "tool missing")
        row = self.row("machine.disk")
        self.assertEqual((row["state"], row["asof"]), ("in place", "2026-01-03"))
        self.assertEqual(row["checked"], {"result": "not-checked", "reason": "tool missing"})
        self.assertEqual(self.profile.read_text(), PROFILE)

    def test_devices_bind_to_their_own_connectors(self):
        code, output = self.cli("probe-connectors")
        self.assertEqual(code, 0)
        statuses = {entry["id"]: entry["status"] for entry in map(json.loads, output.splitlines())}
        self.assertEqual(statuses, {"phone-adb": "connected", "tablet-adb": "missing", "chrome": "agent-must-probe"})
        self.assertEqual(self.row("accounts.phone.lock:phone")["waiting"], [])
        self.assertEqual(self.row("accounts.phone.lock:tablet")["waiting"], ["Tablet"])
        self.assertEqual(self.row("accounts.money.2fa:bank-a")["waiting"], ["Signed-in browser"])
        self.cli("connector", "chrome", "--status", "connected")
        self.assertEqual(self.row("accounts.money.2fa:bank-a")["waiting"], [])

    def test_flag_and_progress_show_on_the_row(self):
        self.cli("flag", "machine.guest", "--note", "a visitor now uses the Mac")
        self.cli("progress", "machine.cleanup", "--status", "running")
        self.assertEqual(self.row("machine.guest")["flags"]["note"], "a visitor now uses the Mac")
        self.assertEqual(self.row("machine.guest")["page"], "decided")
        self.assertEqual(self.row("machine.cleanup")["progress"]["status"], "running")

    def test_ask_answer_updates_its_row(self):
        self.cli("set", "habits.calls", "--state", "in place", "--basis", "told", "--note", "hangs up and calls back")
        row = self.row("habits.calls")
        self.assertEqual((row["page"], row["basis"]), ("done", "told"))


class EventTest(Fixture):
    def validate(self, body):
        return self.mod.validate_event(body, self.mod.load_config())

    def test_valid_events(self):
        self.assertEqual(self.validate({"action": "scan", "domain": "machine", "extra": "x"}),
                         {"action": "scan", "domain": "machine"})
        self.assertEqual(self.validate({"action": "ask", "domain": "habits"}), {"action": "ask", "domain": "habits"})
        event = self.validate({"action": "apply", "rows": ["machine.cleanup", "accounts.phone.lock:phone"],
                               "manual": ["accounts.money.2fa:bank-a"]})
        self.assertEqual(event["rows"], ["machine.cleanup", "accounts.phone.lock:phone"])
        self.assertEqual(event["manual"], ["accounts.money.2fa:bank-a"])
        self.assertEqual(self.validate({"action": "told-done", "rows": ["accounts.money.2fa:bank-a"]})["rows"],
                         ["accounts.money.2fa:bank-a"])

    def test_decided_row_can_be_reopened(self):
        self.assertEqual(self.validate({"action": "apply", "rows": ["machine.guest"]})["rows"], ["machine.guest"])

    def test_refusals(self):
        for body in (
            {"action": "run", "rows": []},
            {"action": "scan", "domain": "everything"},
            {"action": "apply", "rows": ["machine.nope"]},
            {"action": "apply", "rows": ["accounts.money.2fa:bank-a"]},      # manual-only as a change
            {"action": "apply", "rows": ["accounts.money.2fa"]},             # instance lost
            {"action": "apply", "rows": [], "manual": ["machine.cleanup"]},  # not a manual row
            {"action": "apply", "rows": [], "manual": []},
            {"action": "apply", "rows": "machine.cleanup"},
            {"action": "told-done", "rows": ["machine.disk", "machine.guest"]},
            "apply",
        ):
            with self.assertRaises(ValueError, msg=body):
                self.validate(body)

    def test_done_row_cannot_be_applied(self):
        self.cli("set", "machine.cleanup", "--state", "in place", "--basis", "seen")
        with self.assertRaises(ValueError):
            self.validate({"action": "apply", "rows": ["machine.cleanup"]})


class ServerTest(Fixture):
    def setUp(self):
        super().setUp()
        self.directory_run = self.mod.run_dir()
        self.server, self.url = self.mod.start_server(self.mod.load_config(), self.directory_run)
        self.port = self.server.server_address[1]
        (self.directory_run / "server.json").write_text(json.dumps({"pid": os.getpid(), "port": self.port}))
        thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        thread.start()
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.server.shutdown)
        self.cookie = self.request("GET", "/?" + self.url.split("?")[1])[1].get("Set-Cookie").split(";")[0]

    def request(self, method, path, body=None, headers=None, host=None):
        connection = http.client.HTTPConnection("127.0.0.1", self.port, timeout=5)
        connection.putrequest(method, path, skip_host=True)
        connection.putheader("Host", host or f"127.0.0.1:{self.port}")
        payload = json.dumps(body).encode() if body is not None else b""
        for name, value in (headers or {}).items():
            connection.putheader(name, value)
        if body is not None:
            connection.putheader("Content-Length", str(len(payload)))
        connection.endheaders(payload)
        response = connection.getresponse()
        result = (response.status, response.headers, response.read().decode())
        connection.close()
        return result

    def post(self, body, **overrides):
        headers = {"Cookie": self.cookie, "Origin": f"http://127.0.0.1:{self.port}",
                   "Content-Type": "application/json"}
        headers.update(overrides)
        headers = {name: value for name, value in headers.items() if value is not None}
        return self.request("POST", "/api/event", body, headers)

    def test_token_sets_cookie_and_page_needs_it(self):
        self.assertIn("HttpOnly", self.request("GET", "/?" + self.url.split("?")[1])[1]["Set-Cookie"])
        self.assertEqual(self.request("GET", "/?t=wrong")[0], 403)
        self.assertEqual(self.request("GET", "/")[0], 403)
        self.assertEqual(self.request("GET", "/api/state")[0], 403)
        status, headers, body = self.request("GET", "/", headers={"Cookie": self.cookie})
        self.assertEqual(status, 200)
        self.assertIn("default-src 'none'", headers["Content-Security-Policy"])
        self.assertEqual(headers["Cache-Control"], "no-store")
        self.assertNotIn("Access-Control-Allow-Origin", headers)

    def test_page_holds_no_profile_text_and_state_is_json(self):
        _, _, page = self.request("GET", "/", headers={"Cookie": self.cookie})
        self.assertNotIn("about 20", page)
        self.assertNotIn("innerHTML", page)
        status, headers, body = self.request("GET", "/api/state", headers={"Cookie": self.cookie})
        self.assertEqual((status, headers["Content-Type"]), (200, "application/json"))
        note = next(row for row in json.loads(body)["rows"] if row["id"] == "machine.cleanup")["note"]
        self.assertEqual(note, "<b>about 20</b>")

    def test_bad_host_origin_cookie_and_type_are_refused(self):
        event = {"action": "scan", "domain": "machine"}
        self.assertEqual(self.request("GET", "/api/state", headers={"Cookie": self.cookie},
                                      host=f"evil.example:{self.port}")[0], 403)
        self.assertEqual(self.post(event, Origin="http://evil.example")[0], 403)
        self.assertEqual(self.post(event, Origin=None)[0], 403)
        self.assertEqual(self.post(event, Cookie="sa=wrong")[0], 403)
        self.assertEqual(self.post(event, **{"Content-Type": "text/plain"})[0], 415)
        self.assertEqual(self.post({"action": "apply", "rows": ["accounts.money.2fa:bank-a"]})[0], 400)
        self.assertFalse(list((self.directory_run / "events").glob("*.json"))
                         if (self.directory_run / "events").exists() else [])

    def test_wait_delivers_queued_events_in_order(self):
        self.assertEqual(self.post({"action": "scan", "domain": "machine"})[0], 200)
        self.assertEqual(self.post({"action": "apply", "rows": ["machine.cleanup"]})[0], 200)
        first = json.loads(self.cli("wait", "--timeout", "5")[1])
        self.assertEqual(first, {"action": "scan", "domain": "machine"})
        self.assertEqual(self.state()["busy"]["action"], "scan")
        second = json.loads(self.cli("wait", "--timeout", "5")[1])
        self.assertEqual(second, {"action": "apply", "rows": ["machine.cleanup"], "manual": []})
        self.assertEqual(json.loads(self.cli("wait", "--timeout", "0.6")[1]), {"action": "timeout"})
        self.assertIsNone(self.state()["busy"])


class ScanLocalTest(Fixture):
    def test_results_advice_and_not_checked(self):
        def failing():
            raise self.mod.NotChecked("tool missing")

        reads = {"machine.disk": lambda: ("not in place", "off"),
                 "machine.guest": lambda: ("not in place", "guest account enabled"),
                 "machine.cleanup": failing, "machine.absent": lambda: ("in place", "")}
        catalog = self.mod.load_catalog()
        recorded = {"machine.disk": "in place", "machine.guest": "accepted"}
        results = {entry["id"]: entry for entry in self.mod.scan_local(catalog, recorded, "machine", reads)}
        self.assertEqual(results["machine.disk"]["advice"], "regressed")
        self.assertEqual(results["machine.guest"]["advice"], "keep-decision")
        self.assertEqual(results["machine.cleanup"], {"id": "machine.cleanup", "result": "not-checked",
                                                      "reason": "tool missing"})
        self.assertNotIn("machine.absent", results)
        self.assertEqual(self.mod.scan_local(catalog, recorded, "habits", reads), [])
        self.assertEqual(self.profile.read_text(), PROFILE)

    def test_auto_login_reads_the_exit_status_not_the_wording(self):
        with mock.patch.object(self.mod, "command_result", return_value=(1, "could not find key")):
            self.assertEqual(self.mod.read_auto_login()[0], "in place")
        with mock.patch.object(self.mod, "command_result", return_value=(0, "someone\n")):
            self.assertEqual(self.mod.read_auto_login()[0], "not in place")

    def test_launchd_service_states(self):
        listing = '\t"com.openssh.sshd" => enabled\n\t"com.apple.smbd" => disabled\n'
        with mock.patch.object(self.mod, "command_result", return_value=(0, listing)):
            self.assertEqual(self.mod.read_remote_login()[0], "not in place")
            self.assertEqual(self.mod.read_file_sharing()[0], "in place")
            self.assertEqual(self.mod.read_screen_sharing()[0], "in place")
        with mock.patch.object(self.mod, "command_result", return_value=(1, "denied")):
            with self.assertRaises(self.mod.NotChecked):
                self.mod.read_remote_login()

    def test_missing_config_stops_with_a_message(self):
        with mock.patch.dict(os.environ, {"SECURITY_AUDIT_CONFIG": str(self.base / "absent.json")}):
            code, output = self.cli("scan-local")
        self.assertEqual(code, 2)
        self.assertIn("no configuration", json.loads(output)["reason"])


class FirstRunTest(Fixture):
    """A machine with no configuration and no profile."""

    def setUp(self):
        super().setUp()
        self.home = self.base / "fresh"
        self.new_config = self.home / "config" / "config.json"
        self.new_profile = self.home / "notes" / "profile.md"
        catalog = dict(CATALOG, connector_kinds={
            "browser": {"label": "Signed-in browser", "unlocks": "Reads account pages.",
                        "ask": "A browser?", "steps": "Sign in."},
            "adb": {"label": "Android device", "unlocks": "Reads the phone.",
                    "ask": "A phone?", "steps": "Turn on debugging."},
        })
        (self.base / "catalog.json").write_text(json.dumps(catalog))
        patcher = mock.patch.dict(os.environ, {"SECURITY_AUDIT_CONFIG": str(self.new_config)})
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_setup_status_needs_no_configuration_and_names_each_access(self):
        code, output = self.cli("setup-status")
        self.assertEqual(code, 0)
        report = json.loads(output)
        self.assertTrue(report["first_run"])
        self.assertFalse(report["config_exists"])
        access = {entry["kind"]: entry for entry in report["access"]}
        self.assertEqual(access["browser"]["recommendations"], 1)
        self.assertEqual(access["adb"]["recommendations"], 1)
        self.assertEqual(access["adb"]["configured"], [])
        self.assertEqual(access["browser"]["ask"], "A browser?")
        self.assertFalse(self.new_config.exists())

    def test_init_creates_both_files_privately_and_the_profile_passes_the_check(self):
        code, output = self.cli("init", "--profile", str(self.new_profile))
        self.assertEqual((code, json.loads(output)["created"]), (0, ["config", "profile"]))
        for path in (self.new_config, self.new_profile):
            self.assertEqual(path.stat().st_mode & 0o777, 0o600)
        code, output = self.cli("check-profile")
        self.assertEqual(code, 0, output)
        states = {row["id"]: row["state"] for row in self.state()["rows"]}
        self.assertEqual(set(states), {item["id"] for item in CATALOG["items"]})
        self.assertEqual(set(states.values()), {"unknown"})

    def test_init_overwrites_nothing(self):
        self.cli("init", "--profile", str(self.new_profile))
        self.cli("set", "machine.disk", "--state", "in place", "--basis", "seen")
        before = self.new_profile.read_text()
        code, output = self.cli("init", "--profile", str(self.new_profile))
        self.assertEqual((code, json.loads(output)["created"]), (0, []))
        self.assertEqual(self.new_profile.read_text(), before)
        code, _ = self.cli("init", "--profile", str(self.home / "other.md"))
        self.assertEqual(code, 2)

    def test_page_names_access_that_is_not_set_up_until_a_connector_is_added(self):
        self.cli("init", "--profile", str(self.new_profile))
        state = self.state()
        self.assertEqual({entry["kind"]: entry["waiting"] for entry in state["unconfigured"]},
                         {"browser": 1, "adb": 1})
        self.assertEqual(self.row("accounts.money.2fa")["waiting"], ["Signed-in browser (not set up)"])
        self.assertEqual(self.row("machine.disk")["waiting"], [])
        code, _ = self.cli("add-connector", "browser", "chrome")
        self.assertEqual(code, 0)
        state = self.state()
        self.assertEqual([entry["kind"] for entry in state["unconfigured"]], ["adb"])
        self.assertEqual(state["connectors"][0]["steps"], "Sign in.")
        self.assertEqual(self.row("accounts.money.2fa")["waiting"], ["Signed-in browser"])

    def test_add_connector_binds_a_device_and_refuses_a_duplicate(self):
        self.cli("init", "--profile", str(self.new_profile))
        code, _ = self.cli("add-connector", "adb", "phone-adb", "--label", "Phone", "--device", "phone:Phone")
        self.assertEqual(code, 0)
        config = json.loads(self.new_config.read_text())
        self.assertEqual(config["devices"], [{"id": "phone", "label": "Phone", "connector": "phone-adb"}])
        self.assertEqual(self.new_config.stat().st_mode & 0o777, 0o600)
        code, _ = self.cli("add-connector", "adb", "phone-adb")
        self.assertEqual(code, 2)

    def test_commands_before_init_point_to_the_first_run(self):
        code, output = self.cli("serve", "--no-open")
        self.assertEqual(code, 2)
        self.assertIn("First run", json.loads(output)["reason"])


class DiscoverTest(unittest.TestCase):
    """Discovery parses what other devices advertise as inert text. Synthetic output only."""

    BROWSE = (
        "Browsing for _ipp._tcp.local.\n"
        "DATE: ---Mon 01 Jan 2026---\n"
        "12:00:00.000  ...STARTING...\n"
        "Timestamp     A/R    Flags  if Domain               Service Type         Instance Name\n"
        "12:00:00.001  Add        2  14 local.               _ipp._tcp.           Office Printer [AB12]\n"
        "12:00:00.002  Rmv        0  14 local.               _ipp._tcp.           Gone Printer\n"
        "12:00:00.003  Add        2  14 local.               _ipp._tcp.           Office Printer [AB12]\n"
    )

    def setUp(self):
        self.mod = load_module()

    def test_parse_keeps_added_names_once(self):
        self.assertEqual(self.mod.parse_browse(self.BROWSE), ["Office Printer [AB12]"])

    def test_names_are_made_inert(self):
        line = "12:00:00.001  Add  2  14 local.  _http._tcp.  AABBCCDDEEFF@Bad\\032Name\x1b[31m" + "x" * 200
        (name,) = self.mod.parse_browse(line)
        self.assertTrue(name.startswith("Bad Name[31m"))
        self.assertLessEqual(len(name), 80)

    def test_devices_are_grouped_and_given_a_connector_kind(self):
        devices = {entry["name"]: entry for entry in self.mod.group_devices({
            "_ipp._tcp": ["Office Printer"], "_http._tcp": ["Office Printer", "box"],
            "_googlecast._tcp": ["Speaker"], "_smb._tcp": ["My Mac"], "_home-assistant._tcp": ["Home"],
        }, {"my mac"})}
        self.assertEqual(devices["Office Printer"]["looks_like"], ["printer"])
        self.assertEqual(devices["Office Printer"]["connector_kind"], "web")
        self.assertEqual(devices["box"]["looks_like"], ["device with an admin page"])
        self.assertIsNone(devices["Speaker"]["connector_kind"])
        self.assertEqual(devices["Home"]["looks_like"], ["smart-home hub"])
        self.assertTrue(devices["My Mac"]["this_computer"])
        self.assertIsNone(devices["My Mac"]["connector_kind"])

    def test_discover_reports_a_network_it_could_not_read(self):
        with mock.patch.object(self.mod, "browse_network", return_value=None), \
                mock.patch.object(self.mod, "_output", return_value=None), \
                mock.patch.object(self.mod.shutil, "which", return_value=None):
            report = self.mod.discover()
        self.assertEqual(report["network"]["checked"], False)
        self.assertIn("reason", report["network"])
        self.assertFalse(report["adb"]["installed"])
        self.assertTrue(report["not_covered"])


class CatalogTest(unittest.TestCase):
    """The published catalog agrees with the references it indexes."""

    @classmethod
    def setUpClass(cls):
        cls.mod = load_module()
        cls.items = json.loads((REFERENCES / "catalog.json").read_text())["items"]

    def headings(self, name):
        return {match.group(1).strip() for match in
                re.finditer(r"^#{2,3} (.+)$", (REFERENCES / name).read_text(), re.MULTILINE)}

    def test_entries_are_well_formed(self):
        ids = [item["id"] for item in self.items]
        self.assertEqual(len(ids), len(set(ids)))
        for item in self.items:
            self.assertRegex(item["id"], r"^[a-z0-9.-]+$")
            self.assertIn(item["domain"], self.mod.DOMAINS)
            self.assertTrue(item["id"].startswith(item["domain"] + "."), item["id"])
            self.assertIn(item["kind"], ("check", "hardening", "interview"))
            self.assertIn(item["read"], ("script", "agent", "ask"))
            self.assertIn(item["fix"], self.mod.FIXES)
            self.assertIn(item.get("per"), (None, "account", "device", "messenger", "browser"))
            self.assertLessEqual(set(item["requires"]), set(self.mod.CONNECTOR_KINDS))
            self.assertTrue(item["title"] and item["why"] and item["group"])

    def test_script_reads_match_the_local_scan(self):
        scripted = {item["id"] for item in self.items if item["read"] == "script"}
        self.assertEqual(scripted, set(self.mod.LOCAL_READS))

    def test_every_essential_checklist_item_is_carried(self):
        coverage = (REFERENCES / "checklist-coverage.md").read_text().split("## Narrowed items")[0]
        titles = set()
        for line in coverage.splitlines():
            cells = [cell.strip() for cell in line.strip().strip("|").split("|")]
            if line.startswith("|") and len(cells) == 3 and cells[0] not in ("Item", "---") and set(cells[0]) != {"-"}:
                titles.add(cells[0])
        self.assertGreaterEqual(len(titles), 90)
        carried = {title for item in self.items for title in item["checklist"]}
        self.assertEqual(titles - carried, set())
        self.assertEqual(carried - titles, set())

    def test_refs_resolve_and_every_check_section_is_indexed(self):
        used = {}
        for item in self.items:
            name, _, heading = item["ref"].partition("#")
            self.assertIn(name, DOMAIN_REFERENCES, item["id"])
            self.assertIn(heading, self.headings(name), item["id"])
            used.setdefault(name, set()).add(heading)
        for name in DOMAIN_REFERENCES:
            unindexed = self.headings(name) - used.get(name, set()) - NON_CHECK_HEADINGS
            self.assertEqual(unindexed, set(), name)

    def test_manual_only_list_is_never_agent_fixable(self):
        risky = re.compile(r"second factor|2-step|two-step|passkey|security key|recovery (key|contact|code)|"
                           r"advanced data protection|lockdown mode|filevault", re.IGNORECASE)
        for item in self.items:
            if risky.search(item["title"]):
                self.assertNotIn(item["fix"], ("agent", "prepared"), item["id"])

    def test_every_required_access_is_described(self):
        kinds = json.loads((REFERENCES / "catalog.json").read_text())["connector_kinds"]
        self.assertEqual(set(kinds), set(self.mod.CONNECTOR_KINDS))
        for kind, described in kinds.items():
            for key in ("label", "unlocks", "ask", "steps"):
                self.assertTrue(described[key], (kind, key))
            self.assertNotRegex(" ".join(described.values()), r"Pablo|stafforini", kind)

    def test_catalog_names_nobody(self):
        for item in self.items:
            shown = " ".join([item["id"], item["group"], item["title"], item["why"]])
            self.assertNotRegex(shown, r"Pablo|stafforini", item["id"])


class VaultInventoryTest(unittest.TestCase):
    """The reader prints metadata and never a value the tool printed."""

    INVENTORY = SKILLS[0] / "scripts" / "vault-inventory.py"
    PLANTED = "PLANTED-VALUE-7731"
    FAKES = {
        "bw": {
            "status": {"status": "locked", "userEmail": "someone@example.org"},
            "list items": [
                {"type": 1, "name": "Example Bank", "notes": PLANTED, "revisionDate": "2026-01-02T03:04:05Z",
                 "login": {"username": "User@Example.org", "password": PLANTED, "totp": PLANTED,
                           "uris": [{"uri": "https://bank.example.org/login?token=" + PLANTED}],
                           "fido2Credentials": []}},
                {"type": 1, "name": "Forum\x1b[31m", "login": {"username": "user@example.org", "password": PLANTED,
                                                              "totp": None, "uris": []}},
                {"type": 2, "name": "A note", "notes": PLANTED},
            ],
            "report password-health --no-check-exposed": [
                {"name": "Example Bank", "passwordStrength": 1, "reuseCount": 2, "exposed": False},
                {"name": "Forum", "passwordStrength": 4, "reuseCount": 1, "exposed": False},
            ],
        },
        "dcli": {"password -o json": [{"title": "Shop", "login": "buyer", "url": "shop.example.org/cart",
                                       "password": PLANTED, "otpSecret": PLANTED, "note": PLANTED}]},
        "pass-cli": {"item list --output json": {"items": [{"id": "1", "title": "Mail", "content": PLANTED}],
                                                 "folders": []}},
        "op": {"item list --format json": [
            {"id": "x", "title": "Registrar", "category": "LOGIN", "additional_information": "owner@example.org",
             "urls": [{"href": "https://registrar.example.org/"}], "vault": {"name": "Private"},
             "updated_at": "2026-03-04T00:00:00Z"}]},
    }

    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.bin = pathlib.Path(self.directory.name)
        for tool, answers in self.FAKES.items():
            self.fake(tool, "import json, sys\nanswers = " + repr(answers) + "\nkey = ' '.join(sys.argv[1:])\n"
                      "sys.stderr.write(" + repr(self.PLANTED) + ")\n"
                      "sys.exit(3) if key not in answers else print(json.dumps(answers[key]))\n")
        self.fake("keepassxc-cli", "import sys\nprint('Internet/\\nInternet/Example Bank\\nRouter\\n"
                                   "Recycle Bin/\\nRecycle Bin/Old\\n')\n")

    def fake(self, name, body):
        path = self.bin / name
        path.write_text(f"#!{sys.executable}\n{body}")
        path.chmod(0o700)

    def run_inventory(self, *arguments):
        environment = dict(os.environ, PATH=f"{self.bin}{os.pathsep}/usr/bin:/bin")
        result = subprocess.run([sys.executable, str(self.INVENTORY), *arguments], capture_output=True, text=True,
                                check=False, env=environment, stdin=subprocess.DEVNULL)
        self.assertNotIn(self.PLANTED, result.stdout + result.stderr)
        return result.returncode, json.loads(result.stdout)

    def test_bitwarden_status_and_metadata_only_listing(self):
        self.assertEqual(self.run_inventory("status", "--manager", "bitwarden")[1]["status"], "locked")
        code, report = self.run_inventory("list", "--manager", "bitwarden")
        self.assertEqual(code, 0)
        self.assertEqual(report["items"], 3)
        self.assertEqual(report["sign_in_names"], {"user@example.org": 2})
        bank = report["entries"][0]
        self.assertEqual((bank["title"], bank["hosts"], bank["one_time_code"], bank["passkey"]),
                         ("Example Bank", ["bank.example.org"], True, False))
        self.assertEqual(report["entries"][1]["title"], "Forum[31m")
        self.assertEqual(set(bank), {"title", "username", "hosts", "vault", "kind", "one_time_code", "passkey",
                                     "changed"})

    def test_counts_only_names_nothing(self):
        _code, report = self.run_inventory("list", "--manager", "bitwarden", "--counts-only")
        self.assertNotIn("entries", report)
        self.assertNotIn("sign_in_names", report)
        self.assertEqual(report["items_with_a_one_time_code"], 1)

    def test_bitwarden_health_lists_titles(self):
        _code, report = self.run_inventory("health", "--manager", "bitwarden")
        self.assertEqual((report["weak"], report["reused"], report["exposed"]),
                         (["Example Bank"], ["Example Bank"], None))

    def test_other_managers(self):
        self.assertEqual(self.run_inventory("list", "--manager", "dashlane")[1]["entries"][0]["hosts"],
                         ["shop.example.org"])
        self.assertEqual(self.run_inventory("list", "--manager", "proton-pass")[1]["entries"][0]["title"], "Mail")
        self.assertEqual(self.run_inventory("list", "--manager", "1password")[1]["entries"][0]["username"],
                         "owner@example.org")
        database = self.bin / "vault.kdbx"
        database.write_text("")
        _code, report = self.run_inventory("list", "--manager", "keepassxc", "--database", str(database))
        self.assertEqual([entry["title"] for entry in report["entries"]], ["Example Bank", "Router"])

    def test_a_refused_read_reports_no_tool_output(self):
        code, report = self.run_inventory("status", "--manager", "dashlane")
        self.assertEqual(code, 1)
        self.assertIn("locked, signed out or refused", report["error"])
        code, report = self.run_inventory("health", "--manager", "dashlane")
        self.assertEqual(code, 1)

    def test_out_file_is_private(self):
        target = self.bin / "inventory.json"
        code, report = self.run_inventory("list", "--manager", "bitwarden", "--out", str(target))
        self.assertEqual((code, report["mode"]), (0, "0600"))
        self.assertEqual(target.stat().st_mode & 0o777, 0o600)
        self.assertNotIn(self.PLANTED, target.read_text())

    def test_every_discovered_manager_with_a_tool_has_a_reader(self):
        dashboard = load_module()
        listed = {entry["manager"]: entry for entry in self.run_inventory("managers")[1]}
        for name, spec in dashboard.PASSWORD_MANAGERS.items():
            if spec["cli"]:
                self.assertEqual(listed[spec["inventory"]]["program"], spec["cli"], name)
                self.assertEqual(listed[spec["inventory"]]["run_by"], spec["read"], name)

    def test_add_connector_records_the_manager(self):
        dashboard = load_module()
        config = self.bin / "config.json"
        profile = self.bin / "profile.md"
        environment = {"SECURITY_AUDIT_CONFIG": str(config)}
        with mock.patch.dict(os.environ, environment), redirect_stdout(io.StringIO()):
            self.assertEqual(dashboard.main(["init", "--profile", str(profile)]), 0)
            self.assertEqual(dashboard.main(["add-connector", "password-manager", "vault", "--manager",
                                             "Bitwarden"]), 0)
        (connector,) = json.loads(config.read_text())["connectors"]
        self.assertEqual((connector["kind"], connector["manager"]), ("password-manager", "Bitwarden"))


class CopiesTest(unittest.TestCase):
    def test_both_skill_copies_carry_the_same_dashboard_files(self):
        for relative in ("scripts/dashboard.py", "references/catalog.json", "scripts/vault-inventory.py",
                         "references/password-managers.md"):
            self.assertEqual((SKILLS[0] / relative).read_bytes(), (SKILLS[1] / relative).read_bytes(), relative)

    def test_script_help_runs(self):
        result = subprocess.run([sys.executable, str(SCRIPT), "--help"], capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode, 0)


if __name__ == "__main__":
    unittest.main()
