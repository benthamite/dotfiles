"""Tests for bin/pomodoro-break-lock: when the screen locks and what unlocks it."""

import http.client
import importlib.machinery
import importlib.util
import io
import json
import queue
import subprocess
import sys
import unittest
import urllib.error
from datetime import datetime, timedelta, timezone
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "pomodoro-break-lock"


def load_script():
    loader = importlib.machinery.SourceFileLoader("pomodoro_break_lock", str(SCRIPT))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


lock = load_script()
STARTED = datetime(2026, 12, 6, 20, 0, tzinfo=timezone.utc)
BEFORE = STARTED - timedelta(seconds=1)
AFTER = STARTED + timedelta(seconds=1)


class GateTests(unittest.TestCase):
    def setUp(self):
        self.gate = lock.Gate(0, STARTED, warning=30, postpone=300, grace=30)

    def lock_screen(self):
        self.gate.answered(29, BEFORE)
        self.gate.tick(30)
        self.assertEqual(self.gate.phase, lock.LOCKED)

    def test_warns_for_thirty_seconds_then_locks(self):
        self.gate.answered(29, None)
        self.gate.tick(29.9)
        self.assertEqual(self.gate.phase, lock.WARNING)
        self.gate.tick(30)
        self.assertEqual(self.gate.phase, lock.LOCKED)

    def test_only_a_tap_after_the_start_unlocks(self):
        self.lock_screen()
        self.gate.answered(31, BEFORE)
        self.assertEqual(self.gate.phase, lock.LOCKED)
        self.gate.answered(32, AFTER)
        self.assertEqual(self.gate.outcome, "tapped")

    def test_tap_during_the_warning_prevents_the_lock(self):
        self.gate.answered(5, AFTER)
        self.assertEqual(self.gate.outcome, "tapped")

    def test_postpones_once_for_five_minutes(self):
        self.gate.postpone(10)
        self.gate.tick(309)
        self.assertEqual(self.gate.phase, lock.POSTPONED)
        self.gate.tick(310)
        self.assertEqual(self.gate.phase, lock.WARNING)
        self.gate.postpone(311)
        self.assertEqual(self.gate.phase, lock.WARNING)
        self.gate.answered(339, BEFORE)
        self.gate.tick(340)
        self.assertEqual(self.gate.phase, lock.LOCKED)

    def test_cannot_postpone_once_locked(self):
        self.lock_screen()
        self.gate.postpone(31)
        self.assertEqual(self.gate.phase, lock.LOCKED)

    def test_unlocks_after_thirty_seconds_without_an_answer(self):
        self.lock_screen()
        self.gate.failed("down")
        self.gate.tick(58.9)
        self.assertEqual(self.gate.phase, lock.LOCKED)
        self.gate.tick(59)
        self.assertEqual(self.gate.outcome, "unreachable")

    def test_an_answer_restarts_the_outage_clock(self):
        self.lock_screen()
        self.gate.failed("down")
        self.gate.answered(50, BEFORE)
        self.gate.tick(79)
        self.assertEqual(self.gate.phase, lock.LOCKED)

    def test_outage_during_the_postponement_does_not_cancel_the_lock(self):
        self.gate.answered(5, BEFORE)
        self.gate.postpone(10)
        self.gate.failed("down")
        self.gate.tick(200)
        self.assertEqual(self.gate.phase, lock.POSTPONED)

    def test_never_locks_if_unreachable_throughout_the_warning(self):
        self.gate.failed("down")
        self.gate.tick(30)
        self.assertEqual(self.gate.outcome, "unreachable")

    def test_whole_passage_unlocks_and_part_of_it_does_not(self):
        self.lock_screen()
        self.gate.typed(lock.PASSAGE[:-1])
        self.assertEqual(self.gate.phase, lock.LOCKED)
        self.gate.typed(lock.PASSAGE)
        self.assertEqual(self.gate.outcome, "emergency")


class PassageTests(unittest.TestCase):
    def test_is_about_two_hundred_plain_characters(self):
        self.assertTrue(190 <= len(lock.PASSAGE) <= 210, len(lock.PASSAGE))
        self.assertTrue(lock.PASSAGE.isascii())

    def test_counts_characters_up_to_the_first_mistake(self):
        self.assertEqual(lock.correct_prefix(""), 0)
        self.assertEqual(lock.correct_prefix(lock.PASSAGE[:7]), 7)
        self.assertEqual(lock.correct_prefix(lock.PASSAGE[:7] + "#x"), 7)
        self.assertEqual(lock.correct_prefix(lock.PASSAGE + "x"), len(lock.PASSAGE))


class FakeOpener:
    """Answer each request with the next of ANSWERS: a state or an exception."""

    def __init__(self, *answers):
        self.answers = list(answers)
        self.requests = []

    def open(self, request, timeout):
        self.requests.append(request)
        answer = self.answers.pop(0)
        if isinstance(answer, Exception):
            raise answer
        return io.BytesIO(json.dumps({"state": answer}).encode())


def http_error(code):
    return urllib.error.HTTPError("http://ha", code, "error", {}, io.BytesIO())


class TagReaderTests(unittest.TestCase):
    def reader(self, *answers, run=None):
        self.actions = []

        def broker(command, **_kwargs):
            self.actions.append(command[3])
            return subprocess.CompletedProcess(command, 0, stdout="placeholder\n")

        self.opener = FakeOpener(*answers)
        return lock.TagReader("tag.x", "http://ha", run=run or broker, opener=self.opener)

    def test_reads_the_last_tap(self):
        reader = self.reader("2026-12-06T20:08:35.933+00:00")
        self.assertEqual(
            reader.last_tap(),
            datetime(2026, 12, 6, 20, 8, 35, 933000, tzinfo=timezone.utc),
        )
        self.assertEqual(self.opener.requests[0].full_url, "http://ha/api/states/tag.x")

    def test_never_tapped(self):
        self.assertIsNone(self.reader("unknown").last_tap())

    def test_reads_the_token_once(self):
        reader = self.reader("unknown", "unknown")
        reader.last_tap()
        reader.last_tap()
        self.assertEqual(self.actions, ["read"])

    def test_rejected_token_is_replaced_once(self):
        self.assertIsNone(self.reader(http_error(401), "unknown").last_tap())
        self.assertEqual(self.actions, ["read", "forget", "read"])

    def test_token_rejected_twice_is_unusable(self):
        with self.assertRaises(lock.Unusable):
            self.reader(http_error(401), http_error(401)).last_tap()

    def test_outages_and_odd_answers_are_unusable(self):
        for answer in (http_error(404), urllib.error.URLError("down"), TimeoutError(), http.client.IncompleteRead(b""), "unavailable"):
            with self.subTest(answer=answer), self.assertRaises(lock.Unusable):
                self.reader(answer).last_tap()

    def test_broker_failure_is_unusable_and_hides_its_output(self):
        def failing(command, **_kwargs):
            raise subprocess.CalledProcessError(1, command, output="placeholder")

        with self.assertRaises(lock.Unusable) as caught:
            self.reader(run=failing).last_tap()
        self.assertNotIn("placeholder", str(caught.exception))


class DrainTests(unittest.TestCase):
    def test_passes_answers_and_problems_to_the_gate(self):
        gate = lock.Gate(0, STARTED)
        answers = queue.Queue()
        answers.put((1, None, "down"))
        lock.drain(gate, answers)
        self.assertEqual(gate.problem, "down")
        answers.put((2, AFTER, None))
        lock.drain(gate, answers)
        self.assertEqual(gate.outcome, "tapped")



class ProgramTests(unittest.TestCase):
    def test_reports_the_outcome_when_the_event_loop_ends(self):
        """Run the real event loop; a tap is already waiting, so nothing is shown."""
        program = f"""
import sys
from datetime import datetime, timedelta, timezone
sys.path.insert(0, {str(SCRIPT.parents[1])!r})
from tests.test_pomodoro_break_lock import lock
tap = datetime.now(timezone.utc) + timedelta(hours=1)
lock.TagReader.last_tap = lambda self: tap
sys.exit(lock.main([]))
"""
        result = subprocess.run(
            [sys.executable, "-c", program], capture_output=True, text=True, timeout=60
        )
        self.assertEqual((result.returncode, result.stdout), (0, "tapped\n"), result.stderr)


if __name__ == "__main__":
    unittest.main()
