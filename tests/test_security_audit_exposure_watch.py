"""Tests for the security-audit skill's exposure watch. Synthetic inputs only.

No test runs a real collector command: collectors get a stub runner, the
watch gets stub collectors, a stub alert function and a stub profile writer.
The few tests that write profile rows use the skill's own dashboard on a
profile in a temporary directory.
"""

import datetime
import importlib.machinery
import importlib.util
import io
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import threading
import unittest
from contextlib import redirect_stdout
from unittest import mock


ROOT = pathlib.Path(__file__).resolve().parents[1]
SKILLS = [ROOT / "macos" / tool / "skills" / "security-audit" for tool in (".claude", ".codex")]
SCRIPT = SKILLS[0] / "scripts" / "exposure-watch.py"


def load_module():
    loader = importlib.machinery.SourceFileLoader("exposure_watch", str(SCRIPT))
    spec = importlib.util.spec_from_loader("exposure_watch", loader)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


MOD = load_module()
A, B = "demo:a", "demo:b"


def grant(name, width="narrow", source=A, obj=None):
    return MOD.reach(f"demo:{name}", obj or f"demo:{name}", width, source, f"{name} is reachable")


def guard(name, strength=1, source=A):
    return MOD.protection(f"demo:{name}", source, f"{name} is on", strength)


class Harness(unittest.TestCase):
    """A watch over one synthetic surface, `demo`, with two sources."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.base = pathlib.Path(directory.name)
        self.paths = MOD.Paths(self.base / "notes" / "exposure", self.base / "state")
        self.day = datetime.date(2026, 12, 1)
        self.facts = []
        self.sources = {A: "read", B: "read"}
        self.collector_error = None
        self.sent = []          # (kind, text) of every delivery attempted
        self.refuse = set()     # kinds whose delivery fails
        self.rows = []          # (row, state, note, item) of every profile write
        self.row_error = ""
        self.watch = self.new_watch()

    def new_watch(self):
        return MOD.Watch(
            self.paths,
            surfaces={"demo": {"collect": self.collect, "catalog": "machine.exposure-demo",
                               "title": "Demo surface"}},
            deliver=self.deliver, set_row=self.set_row,
            clock=lambda: datetime.datetime.combine(self.day, datetime.time(9, 15)))

    def collect(self):
        if self.collector_error:
            raise self.collector_error
        return {"surface": "demo",
                "sources": [MOD.source(key, status, "" if status == "read" else "because")
                            for key, status in self.sources.items()],
                "facts": [fact for fact in self.facts if self.sources.get(fact["source"]) == "read"]}

    def deliver(self, kind, text=""):
        self.sent.append((kind, text))
        return (False, "refused") if kind in self.refuse else (True, "")

    def set_row(self, row, state, note, item=None):
        if self.row_error:
            return False, self.row_error
        self.rows.append((row, state, note, item))
        return True, ""

    def start(self, facts, state="active"):
        """Accept FACTS as the surface's first output and enable it."""
        self.facts = list(facts)
        self.watch.accept_first_output("demo")
        self.watch.set_state("demo", state, force=True)
        self.sent.clear()
        self.rows.clear()

    def run_day(self, advance=1):
        self.day += datetime.timedelta(days=advance)
        self.sent.clear()
        return self.watch.run()

    def kinds(self):
        return [kind for kind, _ in self.sent]

    def open(self):
        return self.watch.pending()

    def baseline_ids(self):
        return {fact["id"] for fact in self.watch.baseline("demo")["facts"]}

    def history(self, event):
        lines = self.paths.history.read_text().splitlines() if self.paths.history.exists() else []
        return [entry for entry in map(json.loads, lines) if entry["event"] == event]


class DifferenceTest(Harness):
    def test_an_unchanged_surface_reports_nothing_and_sends_the_heartbeat(self):
        self.start([grant("one"), guard("lock")])
        status, report = self.run_day()
        self.assertEqual((status, self.kinds()), (0, ["heartbeat"]))
        self.assertEqual((report["notice"], report["heartbeat"], self.open()), ("none", "sent", []))

    def test_a_new_reach_fact_is_a_widening_and_only_that(self):
        self.start([grant("one")])
        self.facts.append(grant("two"))
        status, report = self.run_day()
        self.assertEqual(status, 0)
        [entry] = self.open()
        self.assertEqual((entry["kind"], entry["fact"]["id"], entry["wide"]), ("new", "demo:two", False))
        self.assertEqual(self.baseline_ids(), {"demo:one"})
        self.assertEqual((report["surfaces"]["demo"]["new"], report["surfaces"]["demo"]["narrowings"]), (1, 0))

    def test_wide_marks_general_programs_and_everyone(self):
        self.start([])
        self.facts = [grant("narrow"), grant("shell", "general"), grant("everyone", "all")]
        self.run_day()
        self.assertEqual({entry["fact"]["id"]: entry["wide"] for entry in self.open()},
                         {"demo:narrow": False, "demo:shell": True, "demo:everyone": True})
        [(_, text)] = [sent for sent in self.sent if sent[0] == "notice"]
        self.assertEqual(text.count("WIDE: "), 2)

    def test_acceptance_then_removal_is_a_narrowing_and_its_row_is_marked_gone(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        [entry] = self.open()
        accepted = self.watch.accept([entry["id"]], note="needed by a script")
        [(row, state, note, item)] = self.rows
        self.assertEqual(accepted["accepted"], [{"id": entry["id"], "row": row}])
        self.assertRegex(row, r"^machine\.exposure-demo:[a-z0-9-]+$")
        self.assertEqual((state, item), ("accepted", "two is reachable"))
        self.assertIn("needed by a script", note)
        self.assertEqual((self.baseline_ids(), self.open()), ({"demo:two"}, []))
        self.rows.clear()
        self.facts = []
        status, report = self.run_day()
        self.assertEqual((status, self.baseline_ids(), self.open()), (0, set(), []))
        self.assertEqual(report["surfaces"]["demo"]["narrowings"], 1)
        [(gone_row, gone_state, gone_note, _)] = self.rows
        self.assertEqual((gone_row, gone_state), (row, "n/a"))
        self.assertTrue(gone_note.startswith("gone 2026-12-03"))
        [narrowing] = self.history("narrowing")
        self.assertEqual((narrowing["fact"], narrowing["kind"], narrowing["row"]), ("demo:two", "gone", row))
        self.assertEqual(self.kinds(), ["heartbeat"])     # a narrowing never asks

    def test_a_row_that_cannot_be_marked_gone_keeps_its_fact_for_the_next_run(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        self.watch.accept([self.open()[0]["id"]])
        self.facts = []
        self.row_error = "the profile is locked"
        status, report = self.run_day()
        self.assertEqual((status, self.baseline_ids(), self.kinds()), (1, {"demo:two"}, []))
        self.assertIn("could not be marked gone", report["failures"][0])
        self.row_error = ""
        self.assertEqual(self.run_day()[0], 0)
        self.assertEqual(self.baseline_ids(), set())

    def test_a_reversed_widening_closes_as_gone_and_its_return_is_a_new_entry(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        [first] = self.open()
        self.facts = []
        self.run_day()
        self.assertEqual(self.open(), [])
        [closed] = self.watch.pending(everything=True)
        self.assertEqual((closed["id"], closed["status"], closed["closed"]), (first["id"], "gone", "2026-12-03"))
        self.assertEqual(self.history("narrowing"), [])       # it was never accepted
        self.facts = [grant("two")]
        self.run_day()
        [again] = self.open()
        self.assertNotEqual(again["id"], first["id"])
        self.assertEqual(len(self.watch.pending(everything=True)), 2)
        self.assertEqual(self.kinds(), ["notice", "heartbeat"])

    def test_a_protection_that_disappears_is_a_widening(self):
        self.start([guard("lock")])
        self.facts = []
        self.run_day()
        [entry] = self.open()
        self.assertEqual((entry["kind"], entry["text"]), ("protection-gone", "No longer in force: lock is on"))
        self.assertEqual(self.baseline_ids(), {"demo:lock"})     # until decided
        self.facts = [guard("lock")]
        self.run_day()
        self.assertEqual(self.open(), [])                        # it came back: closed as gone

    def test_an_accepted_missing_protection_that_returns_is_a_narrowing(self):
        self.start([guard("lock")])
        self.facts = []
        self.run_day()
        self.watch.accept([self.open()[0]["id"]])
        [(row, _, _, item)] = self.rows
        self.assertEqual(item, "No longer in force: lock is on")
        self.assertEqual(self.baseline_ids(), set())
        self.assertEqual(self.run_day()[0], 0)
        self.assertEqual(self.open(), [])
        self.rows.clear()
        self.facts = [guard("lock")]
        self.run_day()
        self.assertEqual((self.baseline_ids(), self.open()), ({"demo:lock"}, []))
        self.assertEqual([(gone[0], gone[1]) for gone in self.rows], [(row, "n/a")])
        self.assertEqual(self.watch.baseline("demo")["absent"], [])

    def test_a_weakened_protection_is_a_widening_and_a_stronger_one_a_narrowing(self):
        self.start([guard("lock", strength=2)])
        self.facts = [guard("lock", strength=1)]
        self.run_day()
        self.assertEqual([entry["kind"] for entry in self.open()], ["protection-weaker"])
        self.facts = [guard("lock", strength=3)]
        self.run_day()
        self.assertEqual(self.open(), [])
        self.assertEqual(self.watch.baseline("demo")["facts"][0]["strength"], 3)
        self.assertEqual([entry["kind"] for entry in self.history("narrowing")], ["protection-stronger"])

    def test_a_wide_grant_replaced_by_a_narrow_one_is_a_narrowing(self):
        self.start([grant("item:*", "all", obj="demo:item")])
        self.facts = [grant("item:app", obj="demo:item")]
        status, report = self.run_day()
        self.assertEqual((status, self.open(), self.kinds()), (0, [], ["heartbeat"]))
        self.assertEqual(self.baseline_ids(), {"demo:item:app"})
        self.assertEqual((report["surfaces"]["demo"]["narrowings"], report["surfaces"]["demo"]["adopted"]), (1, 1))

    def test_a_narrow_grant_replaced_by_a_wide_one_is_a_wide_widening_and_reverses_cleanly(self):
        self.start([grant("item:app", obj="demo:item")])
        self.facts = [grant("item:*", "all", obj="demo:item")]
        self.run_day()
        [entry] = self.open()
        self.assertEqual((entry["fact"]["id"], entry["wide"]), ("demo:item:*", True))
        self.assertEqual(self.baseline_ids(), {"demo:item:app"})   # kept while undecided
        self.assertEqual(self.history("narrowing"), [])
        self.facts = [grant("item:app", obj="demo:item")]
        self.run_day()
        self.assertEqual((self.open(), self.baseline_ids()), ([], {"demo:item:app"}))
        self.assertEqual(self.kinds(), ["heartbeat"])

    def test_the_same_fact_grown_wider_is_a_widening_and_shrunk_a_narrowing(self):
        self.start([grant("one", "narrow")])
        self.facts = [grant("one", "all")]
        self.run_day()
        [entry] = self.open()
        self.assertEqual((entry["kind"], entry["wide"]), ("wider", True))
        self.watch.accept([entry["id"]])
        self.assertEqual(self.watch.baseline("demo")["facts"][0]["width"], "all")
        self.facts = [grant("one", "narrow")]
        self.run_day()
        self.assertEqual(self.open(), [])
        self.assertEqual(self.watch.baseline("demo")["facts"][0]["width"], "narrow")
        self.assertEqual([entry["kind"] for entry in self.history("narrowing")], ["narrower"])

    def test_close_refuses_a_widening_that_still_stands(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        [entry] = self.open()
        with self.assertRaisesRegex(MOD.WatchError, "still stands"):
            self.watch.close([entry["id"]])
        self.sources[A] = "failed"
        with self.assertRaisesRegex(MOD.WatchError, "was not read"):
            self.watch.close([entry["id"]])
        self.sources[A] = "read"
        self.facts = []
        self.assertEqual(self.watch.close([entry["id"]], note="grant removed"), {"reversed": [entry["id"]]})
        [closed] = self.watch.pending(everything=True)
        self.assertEqual((closed["status"], closed["note"]), ("reversed", "grant removed"))
        with self.assertRaisesRegex(MOD.WatchError, "not pending"):
            self.watch.accept([entry["id"]])


class UnreadTest(Harness):
    def start_two(self):
        self.start([grant("a1", source=A), guard("a-lock", source=A),
                    grant("b1", source=B), guard("b-lock", source=B)])

    def test_one_unread_source_keeps_its_facts_and_withholds_the_heartbeat(self):
        self.start_two()
        self.facts = [grant("a1", source=A), guard("a-lock", source=A), grant("b2", source=B)]
        self.sources[B] = "failed"
        before = self.paths.baseline("demo").read_text()
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), self.open()), (1, [], []))
        self.assertEqual(self.paths.baseline("demo").read_text(), before)
        self.assertIn("demo:b could not be read", report["failures"][0])
        self.assertEqual(self.history("narrowing"), [])
        self.assertFalse(self.watch.status()["last_run"]["complete"])
        # The next good run sees what really changed in B, and recovers.
        self.sources[B] = "read"
        status, report = self.run_day()
        self.assertEqual((status, self.kinds()), (0, ["notice", "heartbeat"]))
        self.assertEqual(sorted(entry["kind"] for entry in self.open()), ["new", "protection-gone"])
        self.assertEqual(self.baseline_ids(), {"demo:a1", "demo:a-lock", "demo:b-lock"})

    def test_every_source_unread_changes_nothing_and_recovers(self):
        self.start_two()
        before = self.paths.baseline("demo").read_text()
        for failure in ("sources", "collector"):
            if failure == "sources":
                self.sources = {A: "failed", B: "failed"}
            else:
                self.collector_error = RuntimeError("the tool is gone")
            status, report = self.run_day()
            self.assertEqual((status, self.kinds(), self.open()), (1, [], []), failure)
            self.assertEqual(self.paths.baseline("demo").read_text(), before, failure)
            self.assertTrue(report["failures"], failure)
        self.sources = {A: "read", B: "read"}
        self.collector_error = None
        self.assertEqual((self.run_day()[0], self.kinds(), self.open()), (0, ["heartbeat"], []))

    def test_a_pending_widening_whose_source_goes_unread_is_not_closed_as_gone(self):
        self.start_two()
        self.facts.append(grant("b2", source=B))
        self.run_day()
        [entry] = self.open()
        self.sources[B] = "failed"
        self.run_day()
        self.assertEqual([waiting["id"] for waiting in self.open()], [entry["id"]])

    def test_an_expected_unread_source_is_reported_and_is_not_a_failure(self):
        self.start_two()
        self.sources[B] = "expected-unread"
        before = self.paths.baseline("demo").read_text()
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), self.open()), (0, ["heartbeat"], []))
        self.assertEqual(self.paths.baseline("demo").read_text(), before)
        self.assertEqual(report["surfaces"]["demo"]["expected_unread"], [B])
        self.assertEqual(self.watch.status()["surfaces"]["demo"]["expected_unread"], [B])

    def test_a_source_the_collector_stops_reporting_is_a_failure(self):
        self.start_two()
        del self.sources[B]
        status, report = self.run_day()
        self.assertEqual((status, self.kinds()), (1, []))
        self.assertIn("did not report this source", report["failures"][0])
        self.assertEqual(self.baseline_ids(), {"demo:a1", "demo:a-lock", "demo:b1", "demo:b-lock"})

    def test_a_source_first_read_later_waits_for_its_own_first_output(self):
        self.sources[B] = "expected-unread"
        self.start([grant("a1", source=A), grant("b1", source=B)])
        self.assertEqual(self.watch.baseline("demo")["sources"].keys(), {A})
        self.sources[B] = "read"
        status, report = self.run_day()
        self.assertEqual((status, self.open()), (0, []))
        self.assertEqual(report["surfaces"]["demo"]["unbaselined"], [B])
        self.assertEqual(self.watch.status()["surfaces"]["demo"]["awaiting_first_baseline"], [B])
        accepted = self.watch.accept_first_output("demo")
        self.assertEqual((accepted["accepted_sources"], accepted["facts"]), ([B], 1))
        self.assertEqual(self.baseline_ids(), {"demo:a1", "demo:b1"})
        with self.assertRaisesRegex(MOD.WatchError, "no source without a baseline"):
            self.watch.accept_first_output("demo")

    def test_a_missing_or_broken_baseline_is_never_read_as_empty(self):
        self.start([grant("one")])
        self.paths.baseline("demo").rename(self.base / "moved.json")
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), self.open()), (1, [], []))
        self.assertIn("no accepted baseline", report["failures"][0])
        self.paths.baseline("demo").write_text("{not json")
        with self.assertRaisesRegex(MOD.WatchError, "never treated as empty"):
            self.run_day()
        self.assertEqual(self.kinds(), [])

    def test_a_malformed_collector_result_is_a_failed_surface(self):
        self.start([grant("one")])
        self.watch.surfaces["demo"]["collect"] = lambda: {
            "sources": [MOD.source(A, "read")], "facts": [grant("stray", source="demo:elsewhere")]}
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), self.baseline_ids()), (1, [], {"demo:one"}))
        self.assertIn("was not read", report["failures"][0])


class NoticeTest(Harness):
    def test_a_pending_widening_is_notified_once_across_several_runs(self):
        self.start([])
        self.facts = [grant("two")]
        sent = []
        for _ in range(5):
            self.run_day()
            sent += self.kinds()
        self.assertEqual(sent.count("notice"), 1)
        self.assertEqual(sent.count("heartbeat"), 5)
        self.assertEqual(len(self.open()), 1)

    def test_no_notice_on_a_day_without_new_widenings(self):
        self.start([grant("one")])
        self.assertEqual((self.run_day()[1]["notice"], self.kinds()), ("none", ["heartbeat"]))

    def test_the_notice_lists_only_the_new_widenings(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        self.facts.append(grant("three", "all"))
        self.run_day()
        [(_, text)] = [sent for sent in self.sent if sent[0] == "notice"]
        self.assertIn("three is reachable", text)
        self.assertNotIn("two is reachable", text)
        self.assertIn("review exposure changes", text)

    def test_a_failed_delivery_is_retried_at_the_next_run_and_then_never_again(self):
        self.start([])
        self.facts = [grant("two")]
        self.refuse = {"notice"}
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), report["notice"]), (1, ["notice"], "failed"))
        self.assertIsNone(self.open()[0]["notified"])
        self.refuse = set()
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), report["notice"]), (0, ["notice", "heartbeat"], "sent"))
        self.assertEqual(self.open()[0]["notified"], "2026-12-03")
        self.assertEqual((self.run_day()[0], self.kinds()), (0, ["heartbeat"]))

    def test_a_failed_delivery_does_not_report_what_has_since_gone(self):
        self.start([])
        self.facts = [grant("two")]
        self.refuse = {"notice"}
        self.run_day()
        self.refuse = set()
        self.facts = []
        self.assertEqual((self.run_day()[0], self.kinds()), (0, ["heartbeat"]))

    def test_at_most_one_notice_a_day(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        self.facts.append(grant("three"))
        status, report = self.run_day(advance=0)
        self.assertEqual((status, report["notice"], self.kinds()), (0, "held: one notice a day", ["heartbeat"]))
        self.run_day()
        [(_, text)] = [sent for sent in self.sent if sent[0] == "notice"]
        self.assertIn("three is reachable", text)
        self.assertNotIn("two is reachable", text)

    def test_the_weekly_reminder_fires_once_a_week(self):
        self.start([])
        self.facts = [grant("two")]
        notices = {}
        for _ in range(16):
            self.run_day()
            for kind, text in self.sent:
                if kind == "notice":
                    notices[self.day.isoformat()] = text
        self.assertEqual(sorted(notices), ["2026-12-02", "2026-12-09", "2026-12-16"])
        self.assertIn("New:", notices["2026-12-02"])
        self.assertIn("Still undecided after a week or more:", notices["2026-12-09"])
        self.assertIn("first seen 2026-12-02", notices["2026-12-09"])
        self.assertNotIn("New:", notices["2026-12-09"])

    def test_a_reminder_rides_in_the_same_notice_as_a_new_widening(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        self.facts.append(grant("three"))
        self.run_day(advance=7)
        [(_, text)] = [sent for sent in self.sent if sent[0] == "notice"]
        self.assertIn("New:", text)
        self.assertIn("Still undecided", text)
        self.assertEqual(self.kinds().count("notice"), 1)

    def test_a_decided_widening_is_never_reminded(self):
        self.start([])
        self.facts = [grant("two")]
        self.run_day()
        self.watch.accept([self.open()[0]["id"]])
        self.assertEqual((self.run_day(advance=8)[0], self.kinds()), (0, ["heartbeat"]))

    def test_a_heartbeat_that_cannot_be_sent_fails_the_run(self):
        self.start([grant("one")])
        self.refuse = {"heartbeat"}
        status, report = self.run_day()
        self.assertEqual((status, report["heartbeat"]), (1, "failed"))
        self.assertFalse(self.watch.status()["last_run"]["complete"])

    def test_overlapping_runs_produce_one_notice(self):
        self.start([])
        self.facts = [grant("two")]
        entered, release = threading.Event(), threading.Event()
        collect = self.collect

        def slow_collect():
            entered.set()
            release.wait(10)
            return collect()

        self.watch.surfaces["demo"]["collect"] = slow_collect
        self.day += datetime.timedelta(days=1)
        results = []
        first = threading.Thread(target=lambda: results.append(self.watch.run()))
        first.start()
        self.assertTrue(entered.wait(10))
        with self.assertRaises(MOD.Busy):
            self.new_watch().run()
        with self.assertRaises(MOD.Busy):
            self.new_watch().accept(["w1"])
        self.assertEqual(self.sent, [])
        release.set()
        first.join(10)
        self.assertEqual(results[0][0], 0)
        self.assertEqual(self.kinds(), ["notice", "heartbeat"])
        self.assertEqual(len(self.open()), 1)
        self.assertEqual((self.run_day(advance=0)[0], self.kinds()), (0, ["heartbeat"]))


class ActivationTest(Harness):
    def test_a_surface_that_is_off_is_not_collected_and_nothing_is_sent(self):
        self.facts = [grant("one")]
        self.watch.accept_first_output("demo")
        self.collector_error = AssertionError("an off surface must not be collected")
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), report["surfaces"]), (0, [], {}))
        self.assertIn("no surface is enabled", report["heartbeat"])

    def test_a_surface_cannot_be_enabled_without_a_baseline(self):
        with self.assertRaisesRegex(MOD.WatchError, "no accepted baseline"):
            self.watch.set_state("demo", "silent")

    def test_a_silent_surface_records_and_sends_no_notice(self):
        self.start([], state="silent")
        self.facts = [grant("two", "all")]
        status, report = self.run_day()
        self.assertEqual((status, self.kinds(), report["notice"]), (0, ["heartbeat"], "none"))
        self.assertEqual(len(self.open()), 1)
        self.assertEqual(self.watch.status()["surfaces"]["demo"]["silent"],
                         {"days_read": 1, "of": 7, "differences": 1})

    def test_silent_days_count_only_days_on_which_the_surface_was_read(self):
        self.start([grant("one")], state="silent")
        plan = ["read", "failed", "read", "collector", "expected", "read"]
        for step in plan:
            self.sources = {A: "read", B: "read"}
            self.collector_error = None
            if step == "failed":
                self.sources[A] = "failed"
            elif step == "collector":
                self.collector_error = RuntimeError("broken")
            elif step == "expected":
                self.sources = {A: "expected-unread", B: "expected-unread"}
            self.run_day()
        self.run_day(advance=0)                           # a second run on a counted day
        silent = self.watch.status()["surfaces"]["demo"]["silent"]
        self.assertEqual((silent["days_read"], silent["differences"]), (3, 0))

    def test_notices_turn_on_only_after_seven_read_days_unless_forced(self):
        self.start([], state="silent")
        self.facts = [grant("two")]
        for _ in range(6):
            self.run_day()
        with self.assertRaisesRegex(MOD.WatchError, "6 silent days, not 7"):
            self.watch.set_state("demo", "active")
        self.run_day()
        self.assertEqual(self.watch.set_state("demo", "active")["was"], "silent")
        status, report = self.run_day()
        self.assertEqual((status, report["notice"], self.kinds()), (0, "sent", ["notice", "heartbeat"]))
        self.assertNotIn("silent", self.watch.status()["surfaces"]["demo"])

    def test_status_names_no_fact(self):
        self.start([grant("secret-name")])
        self.facts.append(grant("other-name"))
        self.sources[B] = "failed"
        report = json.dumps(self.run_day()[1])            # what the job's log keeps
        self.assertNotIn("secret-name", report)
        self.assertNotIn("other-name", report)
        status = json.dumps(self.watch.status())
        self.assertNotIn("secret-name", status)
        self.assertNotIn("other-name", status)
        self.assertEqual(self.watch.status()["surfaces"]["demo"]["pending"], 1)


class ManualComparisonTest(Harness):
    def test_compare_sends_nothing_and_counts_no_day(self):
        self.start([grant("one")], state="silent")
        self.facts.append(grant("two"))
        status, report = self.watch.compare("demo")
        self.assertEqual((status, report["new"], self.sent), (0, 1, []))
        self.assertEqual(self.watch.status()["surfaces"]["demo"]["silent"]["days_read"], 0)

    def test_compare_from_a_file_reads_one_source_and_leaves_the_rest(self):
        self.sources[B] = "expected-unread"
        self.start([grant("a1", source=A)])
        told = {"surface": "demo", "sources": [MOD.source(B, "read")], "facts": [grant("b1", source=B)]}
        self.assertEqual(self.watch.accept_first_output("demo", provided=told)["accepted_sources"], [B])
        told["facts"] = [grant("b1", source=B), grant("b2", "general", source=B)]
        status, report = self.watch.compare("demo", provided=told)
        self.assertEqual((status, report["new"], report["narrowings"], self.sent), (0, 1, 0, []))
        self.assertEqual(self.baseline_ids(), {"demo:a1", "demo:b1"})
        [entry] = self.open()
        self.assertEqual((entry["fact"]["id"], entry["wide"]), ("demo:b2", True))
        # The daily run cannot read B: its pending widening and its facts stay.
        self.assertEqual((self.run_day()[0], len(self.open())), (0, 1))
        with self.assertRaisesRegex(MOD.WatchError, "cannot be used"):
            self.watch.compare("demo", provided={"sources": "nonsense"})


class StateTest(Harness):
    def test_state_is_refused_inside_the_repository(self):
        for exposure, state in ((ROOT / "exposure", self.base / "state"),
                                (self.base / "exposure", ROOT / "macos" / "state")):
            with self.assertRaisesRegex(MOD.WatchError, "inside the repository"):
                MOD.Paths(exposure, state)

    def test_files_are_private_and_the_baseline_lives_beside_the_profile(self):
        self.start([grant("one")])
        self.run_day()
        self.assertEqual(self.paths.baseline("demo"), self.base / "notes/exposure/baseline/demo.json")
        self.assertTrue(self.paths.activation.is_file())
        for path in (self.paths.pending, self.paths.record, self.paths.history, self.paths.lock,
                     self.paths.baseline("demo")):
            self.assertEqual(path.stat().st_mode & 0o077, 0, path)
        self.assertEqual({path.name for path in self.paths.state.iterdir()},
                         {"pending.json", "state.json", "history.jsonl", "lock"})

    def test_an_unchanged_baseline_is_not_rewritten(self):
        self.start([grant("one")])
        before = self.paths.baseline("demo").stat().st_mtime_ns
        self.run_day()
        self.assertEqual(self.paths.baseline("demo").stat().st_mtime_ns, before)

    def test_unknown_names_are_refused(self):
        with self.assertRaisesRegex(MOD.WatchError, "unknown surface"):
            self.watch.compare("nowhere")
        with self.assertRaisesRegex(MOD.WatchError, "no widening w9"):
            self.watch.accept(["w9"])


# ------------------------------------------------------------------ collectors

KEYCHAIN_DUMP = '''keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 512
class: "genp"
attributes:
    0x00000007 <blob>="Example Safe Storage"
    0x00000008 <blob>=<NULL>
    "acct"<blob>="Example"
    "cdat"<timedate>=0x32303236303130313030303030305A00  "20260101000000Z\\000"
    "mdat"<timedate>=0x32303236303130323030303030305A00  "20260102000000Z\\000"
    "svce"<blob>="Example Safe Storage"
access: 4 entries
    entry 0:
        authorizations (1): encrypt
        don't-require-password
        description: Example Safe Storage
        applications: <null>
    entry 1:
        authorizations (6): decrypt derive export_clear export_wrapped mac sign
        don't-require-password
        description: Example Safe Storage
        applications (3):
            0: /Applications/Example.app (OK)
                requirement: identifier "org.example.app" and anchor apple generic
            1: /usr/bin/security (OK)
                requirement: identifier "com.apple.security" and anchor apple
            2: /opt/homebrew/Cellar/tool/1.2.3/bin/tool (status -67068)
                requirement: cdhash H"0123456789abcdef0123456789abcdef01234567"
    entry 2:
        authorizations (1): partition_id
        don't-require-password
        description: 3c3f786d6c
        applications: <null>
    entry 3:
        authorizations (1): change_acl
        don't-require-password
        description: Example Safe Storage
        applications (0):
keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 512
class: "genp"
attributes:
    0x00000007 <blob>="open-token"
    "acct"<blob>=0x6AC3B873C3A900  "j\\303\\270s\\303\\251\\000"
    "svce"<blob>="open-token"
access: 2 entries
    entry 0:
        authorizations (6): decrypt derive export_clear export_wrapped mac sign
        don't-require-password
        description: open-token
        applications: <null>
    entry 1:
        authorizations (1): change_acl
        don't-require-password
        description: open-token
        applications (0):
keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 512
class: "inet"
attributes:
    0x00000007 <blob>="mail.example.org"
    "acct"<blob>="someone"
    "srvr"<blob>="mail.example.org"
access: 1 entries
    entry 0:
        authorizations (6): decrypt derive export_clear export_wrapped mac sign
        don't-require-password
        description: mail.example.org
        applications (1):
            0: 0x67726F75703A2F2F4578616D706C6500  "group://Example\\000"
keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 512
class: 0x0000000F
attributes:
    0x00000001 <blob>="A public key"
    0x00000007 <blob>=<NULL>
access: 1 entries
    entry 0:
        authorizations (1): any
        don't-require-password
        description: A public key
        applications: <null>
keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 512
class: 0x00000010
attributes:
    0x00000001 <blob>="A private key"
    0x00000007 <blob>=<NULL>
access: 1 entries
    entry 0:
        authorizations (1): any
        don't-require-password
        description: A private key
        applications (1):
            0: /bin/zsh (OK)
keychain: "/Users/someone/Library/Keychains/login.keychain-db"
version: 256
class: 0x80001000
attributes:
    "labl"<blob>="A certificate"
no access control for this item
'''


def runner_for(answers, calls=None):
    """A command runner that answers from ANSWERS, keyed by the command's program name."""
    def runner(argv, timeout=60):
        if calls is not None:
            calls.append(list(argv))
        answer = answers[os.path.basename(argv[1] if argv[0] == sys.executable else argv[0])]
        if callable(answer):
            answer = answer(argv)
        if isinstance(answer, Exception):
            raise answer
        return answer if isinstance(answer, tuple) else (0, answer, "")
    return runner


class KeychainCollectorTest(unittest.TestCase):
    def collect(self, output=KEYCHAIN_DUMP, status=0, calls=None):
        return MOD.collect_keychain(runner_for({"security": (status, output, "")}, calls),
                                    keychain=pathlib.Path("/nonexistent/login.keychain-db"))

    def test_facts_come_from_the_decrypt_entry_only(self):
        result = self.collect()
        self.assertEqual(result["sources"], [{"id": "keychain:login", "status": "read"}])
        facts = {fact["id"]: fact for fact in result["facts"]}
        item = "keychain:genp:Example Safe Storage:Example"
        self.assertEqual(
            {key: fact["width"] for key, fact in facts.items()},
            {f"{item}:/Applications/Example.app": "narrow",
             f"{item}:/usr/bin/security": "general",
             f"{item}:/opt/homebrew/Cellar/tool/*/bin/tool": "narrow",
             "keychain:genp:open-token:j\\303\\270s\\303\\251:*": "all",
             "keychain:inet:mail.example.org:someone:group%3A//Example": "narrow",
             "keychain:0x00000010:A private key::/bin/zsh": "general"})
        self.assertTrue(all(fact["polarity"] == "reach" and fact["object"].startswith("keychain:")
                            for fact in facts.values()))
        self.assertEqual(facts[f"{item}:/usr/bin/security"]["text"],
                         'Keychain generic password "Example Safe Storage" (account "Example") '
                         "admits /usr/bin/security")
        self.assertEqual(facts["keychain:genp:open-token:j\\303\\270s\\303\\251:*"]["object"],
                         "keychain:genp:open-token:j\\303\\270s\\303\\251")
        self.assertEqual(sum(1 for fact in facts.values() if MOD.is_wide(fact)), 3)

    def test_facts_hold_no_date_version_or_requirement(self):
        text = json.dumps(self.collect())
        for noise in ("2026", "1.2.3", "cdhash", "anchor", "67068", "3c3f"):
            self.assertNotIn(noise, text)

    def test_the_listing_is_asked_for_without_item_data(self):
        calls = []
        self.collect(calls=calls)
        self.assertEqual(calls, [["/usr/bin/security", "dump-keychain", "-a", "/nonexistent/login.keychain-db"]])

    def test_a_listing_that_holds_item_data_is_refused(self):
        result = self.collect(KEYCHAIN_DUMP + 'data:\n"PLANTED-VALUE-7731"\n')
        self.assertEqual((result["sources"][0]["status"], result["facts"]), ("failed", []))
        self.assertNotIn("PLANTED", json.dumps(result))

    def test_a_failed_or_empty_listing_is_unread_not_empty(self):
        for result in (self.collect(status=1), self.collect(output=""),
                       MOD.collect_keychain(runner_for({"security": MOD.Unread("security timed out")}))):
            self.assertEqual((result["sources"][0]["status"], result["facts"]), ("failed", []))
            self.assertTrue(result["sources"][0]["reason"])

    def test_the_generic_executor_list_is_the_privacy_grant_helpers(self):
        helper = MOD.load_sibling("tcc-grants.py")
        for program in ("/bin/zsh", "/usr/bin/osascript", "/opt/homebrew/bin/python3.14"):
            self.assertTrue(helper.is_generic_executor(program, 1))
            self.assertTrue(MOD.general_purpose(program), program)
        self.assertTrue(MOD.general_purpose("/usr/bin/security"))
        self.assertFalse(MOD.general_purpose("/Applications/Example.app"))
        self.assertFalse(MOD.general_purpose("group://sh"))

    def test_paths_lose_what_an_update_changes(self):
        for path, stable in (
                ("/opt/homebrew/Cellar/python@3.14/3.14.2_1/bin/python3.14", "/opt/homebrew/Cellar/python@3.14/*/bin/python3.14"),
                ("/Applications/A.app/Contents/Frameworks/F.framework/Versions/135.0.7049.96/Helpers/h",
                 "/Applications/A.app/Contents/Frameworks/F.framework/Versions/*/Helpers/h"),
                ("/Library/SystemExtensions/F69AA51D-CFBA-4445-BD7D-DA61B5F35A3D/x.systemextension",
                 "/Library/SystemExtensions/*/x.systemextension"),
                ("/Library/Frameworks/Python.framework/Versions/A/Python", "/Library/Frameworks/Python.framework/Versions/A/Python"),
                ("/Applications/Example.app", "/Applications/Example.app"),
                ("com.example.bundle", "com.example.bundle")):
            self.assertEqual(MOD.stable_path(path), stable)


def tcc_report(system, user):
    return json.dumps({"databases": [system, user]})


READ_SYSTEM = {"path": "/Library/Application Support/com.apple.TCC/TCC.db", "status": "read", "grants": [
    {"service": "Accessibility", "client": "/usr/bin/osascript", "generic_executor": True,
     "granted": "2026-01-02", "stale": False},
    {"service": "Full Disk Access", "client": "org.example.backup", "generic_executor": False,
     "granted": "2026-03-04"},
    {"service": "Automation", "client": "org.example.app", "generic_executor": False,
     "granted": "2026-03-05", "target": "com.apple.systemevents"},
]}
UNREADABLE_USER = {"path": "/private/var/containers/x/TCC.db", "status": "unreadable",
                   "reason": "unable to open database file", "grants": [],
                   "location": "protected system container (macOS 27+)"}


class PrivacyGrantCollectorTest(unittest.TestCase):
    def collect(self, output, status=0, calls=None):
        return MOD.collect_privacy_grants(runner_for({"tcc-grants.py": (status, output, "")}, calls))

    def test_grants_are_translated_and_the_unreadable_user_database_is_expected(self):
        calls = []
        result = self.collect(tcc_report(READ_SYSTEM, UNREADABLE_USER), calls=calls)
        self.assertEqual(calls, [[sys.executable, str(SCRIPT.with_name("tcc-grants.py"))]])
        self.assertEqual([(entry["id"], entry["status"]) for entry in result["sources"]],
                         [("privacy-grants:system", "read"), ("privacy-grants:user", "expected-unread")])
        self.assertIn("System Settings", result["sources"][1]["reason"])
        self.assertEqual(
            {fact["id"]: (fact["width"], fact["text"]) for fact in result["facts"]},
            {"privacy-grants:Accessibility:/usr/bin/osascript": ("general", "/usr/bin/osascript holds Accessibility"),
             "privacy-grants:Full Disk Access:org.example.backup": ("narrow", "org.example.backup holds Full Disk Access"),
             "privacy-grants:Automation:org.example.app:com.apple.systemevents":
                 ("narrow", "org.example.app holds Automation of com.apple.systemevents")})
        self.assertNotIn("2026", json.dumps(result["facts"]))
        self.assertTrue(all(fact["source"] == "privacy-grants:system" for fact in result["facts"]))

    def test_each_database_status_maps_to_read_expected_or_failed(self):
        def statuses(system, user):
            result = self.collect(tcc_report(system, user))
            return [entry["status"] for entry in result["sources"]]

        denied = {"status": "unreadable", "reason": "authorization denied", "grants": []}
        unknown = {"status": "location-unknown", "reason": "no tccd process for this user", "grants": []}
        corrupt = {"status": "unreadable", "reason": "database disk image is malformed", "grants": []}
        missing = {"status": "missing", "grants": []}
        self.assertEqual(statuses(denied, UNREADABLE_USER), ["expected-unread", "expected-unread"])
        self.assertEqual(statuses(denied, unknown), ["expected-unread", "expected-unread"])
        self.assertEqual(statuses(corrupt, corrupt), ["failed", "failed"])
        self.assertEqual(statuses(missing, missing), ["failed", "failed"])
        self.assertEqual(statuses(unknown, READ_SYSTEM), ["failed", "read"])

    def test_a_helper_that_fails_leaves_both_databases_failed(self):
        for result in (self.collect("", status=1), self.collect("not json"),
                       self.collect(json.dumps({"databases": []}))):
            self.assertEqual([entry["status"] for entry in result["sources"]], ["failed", "failed"])
            self.assertEqual(result["facts"], [])


LSOF = "\n".join([
    "p101", "cdevserver", "Lsomeone", "f12", "n127.0.0.1:51234", "f13", "n[::1]:51234",
    "p102", "cdevserver", "Lsomeone", "f9", "n127.0.0.1:60001",
    "p201", "cShare Daemon", "Lsomeone", "f5", "n*:7000", "f6", "n*:53211",
    "p301", "cbridge", "Lsomeone", "f4", "n192.168.1.20:8443", "f5", "n[fe80::1%en0]:8443",
    "p401", "cboth", "Lsomeone", "f4", "n127.0.0.1:9000", "f5", "n*:9001",
]) + "\n"


class ListeningPortCollectorTest(unittest.TestCase):
    def collect(self, output=LSOF, status=0, calls=None):
        return MOD.collect_listening_ports(runner_for({"lsof": (status, output, "a warning")}, calls))

    def test_loopback_and_beyond_are_told_apart(self):
        calls = []
        result = self.collect(calls=calls)
        self.assertEqual(calls[0][:4], ["/usr/sbin/lsof", "-nP", "-iTCP", "-sTCP:LISTEN"])
        self.assertEqual(result["sources"], [{"id": "listening-ports:lsof", "status": "read"}])
        self.assertEqual(
            {fact["id"]: (fact["width"], fact["object"]) for fact in result["facts"]},
            {"listening-ports:devserver:loopback": ("narrow", "listening-ports:devserver"),
             "listening-ports:Share Daemon:beyond:7000": ("all", "listening-ports:Share Daemon"),
             "listening-ports:Share Daemon:beyond:dynamic": ("all", "listening-ports:Share Daemon"),
             "listening-ports:bridge:beyond:8443": ("all", "listening-ports:bridge"),
             "listening-ports:both:loopback": ("narrow", "listening-ports:both"),
             "listening-ports:both:beyond:9001": ("all", "listening-ports:both")})
        self.assertEqual(sum(1 for fact in result["facts"] if MOD.is_wide(fact)), 4)

    def test_a_new_loopback_port_at_each_start_makes_no_difference(self):
        again = LSOF.replace("51234", "58888").replace("60001", "49999").replace("p101", "p9101")
        self.assertEqual(self.collect()["facts"], self.collect(again)["facts"])

    def test_a_failed_or_empty_listing_is_unread_not_empty(self):
        for result in (self.collect(status=1), self.collect(output=""),
                       MOD.collect_listening_ports(runner_for({"lsof": MOD.Unread("lsof timed out")}))):
            self.assertEqual((result["sources"][0]["status"], result["facts"]), ("failed", []))


SYSTEM_ANSWERS = {
    "fdesetup": "FileVault is On.\n",
    "spctl": "assessments enabled\n",
    "csrutil": "System Integrity Protection status: enabled.\n",
    "socketfilterfw": lambda argv: ("Firewall is enabled. (State = 1)\n" if "--getglobalstate" in argv
                                    else "Firewall stealth mode is on\n"),
    "launchctl": '\tdisabled services = {\n\t\t"com.openssh.sshd" => enabled\n'
                 '\t\t"com.apple.smbd" => disabled\n\t}\n',
    "ps": "/sbin/launchd\n/Library/SystemExtensions/F69AA51D-CFBA-4445-BD7D-DA61B5F35A3D/"
          "com.objective-see.lulu.extension.systemextension/Contents/MacOS/com.objective-see.lulu.extension\n",
}


class SystemProtectionCollectorTest(unittest.TestCase):
    def collect(self, calls=None, **changes):
        return MOD.collect_system_protections(runner_for({**SYSTEM_ANSWERS, **changes}, calls))

    def facts(self, result):
        return {fact["id"].split(":", 1)[1]: fact for fact in result["facts"]}

    def test_protections_in_force_and_services_that_are_on(self):
        calls = []
        result = self.collect(calls=calls)
        self.assertEqual({entry["status"] for entry in result["sources"]}, {"read"})
        self.assertEqual([entry["id"].split(":")[1] for entry in result["sources"]],
                         ["filevault", "gatekeeper", "sip", "firewall", "remote-login", "screen-sharing",
                          "file-sharing", "lulu"])
        facts = self.facts(result)
        self.assertEqual({name: fact["polarity"] for name, fact in facts.items()},
                         {"filevault": "protection", "gatekeeper": "protection", "sip": "protection",
                          "firewall": "protection", "lulu": "protection", "remote-login": "reach"})
        self.assertTrue(MOD.is_wide(facts["remote-login"]))
        self.assertEqual(facts["remote-login"]["text"], "Remote Login is on")
        for fact in facts.values():
            self.assertEqual(fact["source"], "system-protections:" + fact["id"].split(":", 1)[1])
        self.assertFalse(any(word in command for command in calls for word in ("sudo", "-w", "--setglobalstate")))
        self.assertNotIn("F69AA51D", json.dumps(result))

    def test_a_protection_that_is_off_is_absent_not_unread(self):
        result = self.collect(fdesetup="FileVault is Off.\n", spctl="assessments disabled\n",
                              socketfilterfw="Firewall is disabled. (State = 0)\n", ps="/sbin/launchd\n")
        self.assertEqual({entry["status"] for entry in result["sources"]}, {"read"})
        self.assertEqual(set(self.facts(result)), {"sip", "remote-login"})

    def test_one_query_that_fails_leaves_the_others_read(self):
        result = self.collect(csrutil="something unexpected\n", ps=MOD.Unread("ps timed out"))
        statuses = {entry["id"].split(":")[1]: entry["status"] for entry in result["sources"]}
        self.assertEqual({name for name, status in statuses.items() if status == "failed"}, {"sip", "lulu"})
        self.assertEqual(set(self.facts(result)), {"filevault", "gatekeeper", "firewall", "remote-login"})

    def test_losing_a_protection_is_a_widening_and_an_unread_one_is_not(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        base = pathlib.Path(directory.name)
        answers = dict(SYSTEM_ANSWERS)
        watch = MOD.Watch(MOD.Paths(base / "exposure", base / "state"),
                          surfaces={"system-protections": {
                              "collect": lambda: MOD.collect_system_protections(runner_for(answers)),
                              "catalog": "machine.exposure-system-protections", "title": "System"}},
                          deliver=lambda kind, text="": (True, ""), set_row=lambda *row: (True, ""))
        watch.accept_first_output("system-protections")
        watch.set_state("system-protections", "active", force=True)
        answers["spctl"] = MOD.Unread("spctl timed out")
        self.assertEqual((watch.run()[0], watch.pending()), (1, []))
        answers["spctl"] = "assessments disabled\n"
        self.assertEqual(watch.run()[0], 0)
        self.assertEqual([entry["text"] for entry in watch.pending()], ["No longer in force: Gatekeeper is on"])


# ------------------------------------------------------- the skill around it


class DeliveryTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.base = pathlib.Path(directory.name)
        self.client = self.base / "client"
        self.client.write_text(
            f"#!{sys.executable}\nimport json, sys\n"
            f"open({str(self.base / 'calls')!r}, 'a').write(json.dumps([sys.argv[1:], sys.stdin.read()]) + '\\n')\n"
            "sys.exit(3 if sys.argv[1] == 'notice' and 'refuse' in sys.argv[2] else 0)\n")
        self.client.chmod(0o700)

    def test_the_client_is_called_as_the_alert_service_documents(self):
        deliver = MOD.client_delivery(str(self.client), "exposure-watch")
        self.assertEqual(deliver("heartbeat"), (True, ""))
        self.assertEqual(deliver("notice", "two changes"), (True, ""))
        calls = [json.loads(line) for line in (self.base / "calls").read_text().splitlines()]
        self.assertEqual(calls, [[["send", "exposure-watch"], ""], [["notice", "exposure-watch"], "two changes"]])

    def test_a_client_that_fails_or_is_missing_is_a_failed_delivery(self):
        delivered, reason = MOD.client_delivery(str(self.client), "refuse-me")("notice", "text")
        self.assertEqual((delivered, "exited 3" in reason), (False, True))
        self.assertFalse(MOD.client_delivery(str(self.base / "absent"))("heartbeat")[0])
        delivered, reason = MOD.client_delivery(None)("heartbeat")
        self.assertEqual((delivered, "no alert client is configured" in reason), (False, True))


class ProfileRowTest(unittest.TestCase):
    """Accepting and narrowing through the skill's own dashboard and catalog."""

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.base = pathlib.Path(directory.name)
        self.profile = self.base / "notes" / "security-profile.md"
        environment = mock.patch.dict(os.environ, {
            "SECURITY_AUDIT_CONFIG": str(self.base / "config.json"),
            "EXPOSURE_WATCH_STATE_DIR": str(self.base / "state")})
        environment.start()
        self.addCleanup(environment.stop)
        self.dashboard("init", "--profile", str(self.profile))
        self.facts = [MOD.reach("listening-ports:one:loopback", "listening-ports:one", "narrow",
                                "listening-ports:lsof", "one listens on this machine only")]

    def dashboard(self, *arguments):
        result = subprocess.run([sys.executable, str(SCRIPT.with_name("dashboard.py")), *arguments],
                                capture_output=True, text=True, check=False, stdin=subprocess.DEVNULL)
        return result.returncode, json.loads(result.stdout)

    def watch(self):
        paths, _settings = MOD.configured()
        surfaces = MOD.default_surfaces()
        surfaces["listening-ports"]["collect"] = lambda: {
            "sources": [MOD.source("listening-ports:lsof", "read")], "facts": list(self.facts)}
        return MOD.Watch(paths, surfaces={"listening-ports": surfaces["listening-ports"]},
                         deliver=lambda kind, text="": (True, ""))

    def rows(self):
        return {line.split("|")[1].strip(): [cell.strip() for cell in line.split("|")[2:-1]]
                for line in self.profile.read_text().splitlines()
                if line.startswith("| machine.exposure-")}

    def test_state_is_placed_from_the_skills_configuration(self):
        paths, settings = MOD.configured()
        self.assertEqual((paths.exposure, paths.state, settings),
                         (self.profile.parent / "exposure", self.base / "state", {}))

    def test_accepting_writes_rows_the_profile_check_passes_and_removal_marks_them_gone(self):
        watch = self.watch()
        watch.accept_first_output("listening-ports", note="reviewed")
        surface_row = self.rows()["machine.exposure-listening-ports"]
        self.assertEqual(surface_row[1], "accepted")
        self.assertIn("1 facts from listening-ports:lsof; reviewed", surface_row[4])
        watch.set_state("listening-ports", "active", force=True)
        self.facts.append(MOD.reach("listening-ports:two:beyond:8080", "listening-ports:two", "all",
                                    "listening-ports:lsof", "two listens beyond this machine on port 8080"))
        self.assertEqual(watch.run()[0], 0)
        [entry] = watch.pending()
        row = watch.accept([entry["id"]], note="made by commit abc1234")["accepted"][0]["row"]
        cells = self.rows()[row]
        self.assertEqual(cells[:2], ["two listens beyond this machine on port 8080", "accepted"])
        self.assertIn("made by commit abc1234", cells[4])
        self.assertEqual(self.dashboard("check-profile")[0], 0)
        self.facts.pop()
        self.assertEqual(watch.run()[0], 0)
        cells = self.rows()[row]
        self.assertEqual(cells[1], "n/a")
        self.assertTrue(cells[4].startswith("gone "))
        code, report = self.dashboard("check-profile")
        self.assertEqual((code, report["ok"]), (0, True))

    def test_the_command_line_reports_errors_in_one_line(self):
        output = io.StringIO()
        with redirect_stdout(output):
            status = MOD.main(["accept", "w1"])
        self.assertEqual((status, json.loads(output.getvalue())["reason"]), (2, "no widening w1"))
        output = io.StringIO()
        with redirect_stdout(output):
            status = MOD.main(["status"])
        report = json.loads(output.getvalue())
        self.assertEqual((status, set(report["surfaces"])), (0, set(MOD.default_surfaces())))
        self.assertTrue(all(surface["state"] == "off" for surface in report["surfaces"].values()))


class SkillTest(unittest.TestCase):
    def test_every_surface_has_a_catalog_entry(self):
        catalog = {item["id"]: item for item in
                   json.loads((SKILLS[0] / "references" / "catalog.json").read_text())["items"]}
        for name, surface in MOD.default_surfaces().items():
            self.assertIn(surface["catalog"], catalog, name)
            self.assertEqual(surface["catalog"], f"machine.exposure-{name}")

    def test_the_skill_carries_the_review_procedure(self):
        skill = (SKILLS[0] / "SKILL.md").read_text()
        reference = (SKILLS[0] / "references" / "exposure-watch.md").read_text()
        self.assertIn("references/exposure-watch.md", skill)
        self.assertIn("## Reviewing exposure changes", reference)
        for step in ("exposure-watch.py pending", "Exposure:", "accept", "close", "check-profile",
                     "expected-unread", "find-past-session"):
            self.assertIn(step, reference, step)

    def test_both_skill_copies_carry_the_same_files(self):
        for relative in ("scripts/exposure-watch.py", "references/exposure-watch.md",
                         "references/catalog.json", "references/machine.md"):
            self.assertEqual((SKILLS[0] / relative).read_bytes(), (SKILLS[1] / relative).read_bytes(), relative)

    def test_script_help_runs(self):
        result = subprocess.run([sys.executable, str(SCRIPT), "--help"], capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode, 0)
        self.assertIn("set-state", result.stdout)


if __name__ == "__main__":
    unittest.main()
