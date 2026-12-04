import datetime as dt
import json
import sys
import tempfile
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "lib/python"))

from agent_guard.core import CLAUDE, CODEX, Call  # noqa: E402
from agent_guard import engine  # noqa: E402
from agent_guard.policies import time_machine  # noqa: E402

NOW = dt.datetime(2026, 12, 4, 14, 0, tzinfo=dt.timezone.utc)


class TimeMachineGateTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.home = self.tmp.name

    def gate(self, is_open, computed=NOW):
        path = Path(self.home) / time_machine.GATE_FILE
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps({"last_stall": "2026-12-04T13:27:01+00:00", "gate": {
            "open": is_open, "stall_free_days": 7 if is_open else 0, "required_days": 7,
            "computed_at": computed.isoformat()}}))

    def denied(self, command):
        return time_machine.denial(command, self.home, NOW)

    def test_widening_commands_are_denied_while_the_gate_is_closed(self):
        self.gate(False)
        for command in (
            "tmutil removeexclusion ~/My\\ Drive",
            "tmutil removeexclusion -p '/Users/x/My Drive'",
            "sudo tmutil setdestination -a smb://u@nas/TM",
            "sudo -u root /usr/bin/tmutil inheritbackup /Volumes/x",
            "env FOO=1 tmutil associatedisk -a / /Volumes/b",
            "cd /tmp && tmutil removeexclusion x; echo ok",
            "bash -c 'tmutil removeexclusion x'",
            "echo $(tmutil removeexclusion x)",
            "sudo defaults write /Library/Preferences/com.apple.TimeMachine SkipPaths -array",
            "defaults delete com.apple.TimeMachine SkipPaths",
        ):
            with self.subTest(command=command):
                reason = self.denied(command)
                self.assertTrue(reason.startswith("BLOCKED:"), reason)
                self.assertIn("0 of 7 stall-free days", reason)

    def test_reads_mentions_and_narrowing_are_allowed(self):
        self.gate(False)
        for command in (
            "tmutil status",
            "tmutil addexclusion ~/My\\ Drive",
            "tmutil isexcluded ~/My\\ Drive",
            "tmutil destinationinfo",
            "tmutil startbackup",
            "grep -n 'tmutil removeexclusion' notes.md",
            "git commit -m 'never run tmutil removeexclusion'",
            "defaults export /Library/Preferences/com.apple.TimeMachine -",
            "defaults read com.apple.TimeMachine",
            "echo hello",
        ):
            with self.subTest(command=command):
                self.assertEqual(self.denied(command), "")

    def test_open_fresh_gate_allows(self):
        self.gate(True)
        self.assertEqual(self.denied("tmutil removeexclusion x"), "")

    def test_missing_unreadable_or_stale_gate_denies(self):
        self.assertIn("does not exist", self.denied("tmutil removeexclusion x"))
        path = Path(self.home) / time_machine.GATE_FILE
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("{not json")
        self.assertIn("could not be read", self.denied("tmutil removeexclusion x"))
        self.gate(True, computed=NOW - dt.timedelta(hours=4))
        self.assertIn("stale", self.denied("tmutil removeexclusion x"))

    def test_override_for_an_approved_command(self):
        self.gate(False)
        self.assertEqual(self.denied("ALLOW_TM_WIDEN=1 tmutil removeexclusion x"), "")

    def test_registered_for_both_runtimes(self):
        self.assertIn(time_machine, list(engine.policies_for(CLAUDE, "Bash")))
        self.assertIn(time_machine, list(engine.policies_for(CODEX, "exec_command")))
        result = time_machine.decide(Call.from_payload(
            CLAUDE, {"tool_name": "Bash", "tool_input": {"command": "tmutil removeexclusion x"}},
            env={"HOME": self.home}))
        self.assertEqual(result.decision, "deny")


if __name__ == "__main__":
    unittest.main()
