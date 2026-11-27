"""Reading Forethought messages ends with the reminder to react to a request before acting on it."""

import importlib.util
import io
from pathlib import Path
import unittest
from unittest import mock


SOURCE = Path(__file__).resolve().parents[1] / "claude/bin/slack.py"
MESSAGES = [{"ts": "1792159116.143729", "thread_ts": "1792159116.143729", "text": "root"}]


class ReactReminderTests(unittest.TestCase):
    def setUp(self):
        spec = importlib.util.spec_from_file_location("slack_react_reminder_test", SOURCE)
        self.mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.mod)
        self.enterContext(mock.patch.object(
            self.mod, "call", side_effect=lambda method, **params: {"ok": True, "messages": [dict(m) for m in MESSAGES]}))
        self.enterContext(mock.patch.object(self.mod, "_tokens", side_effect=AssertionError("No credentials")))
        self.stdout = self.enterContext(mock.patch("sys.stdout", new_callable=io.StringIO))
        self.stderr = self.enterContext(mock.patch("sys.stderr", new_callable=io.StringIO))

    def run_history(self, workspace):
        with mock.patch("sys.argv", ["slack.py", "-w", workspace, "history", "C0C8BCAN4N5"]):
            self.mod.main()

    def test_forethought_read_reminds_on_stderr_only(self):
        self.run_history("forethought")
        self.assertIn("agent-working-on-it", self.stderr.getvalue())
        self.assertNotIn("REMINDER", self.stdout.getvalue())

    def test_other_workspaces_get_no_reminder(self):
        self.run_history("epoch")
        self.assertNotIn("REMINDER", self.stderr.getvalue())


if __name__ == "__main__":
    unittest.main()
