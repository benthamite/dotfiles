"""A Slack search waits out HTTP 429; nothing else is repeated."""
import contextlib
import email.message
import importlib.util
import io
import json
import types
import unittest
import urllib.error
from pathlib import Path
from unittest import mock

SOURCE = Path(__file__).resolve().parents[1] / "claude/bin/slack.py"
spec = importlib.util.spec_from_file_location("slack_rate_limit_fixture", SOURCE)
SLACK = importlib.util.module_from_spec(spec)
spec.loader.exec_module(SLACK)
ARGS = types.SimpleNamespace(query="q", max=100, page=1, sort="timestamp")


def http_error(code, retry_after=None):
    headers = email.message.Message()
    if retry_after is not None:
        headers["Retry-After"] = retry_after
    return urllib.error.HTTPError("https://slack.com/api/x", code, "", headers, io.BytesIO())


class RateLimitTests(unittest.TestCase):
    def run_with(self, answers, action):
        """Run ACTION with the opener giving ANSWERS; return (requests, sleeps, stdout)."""
        opener, out = mock.Mock(), io.StringIO()
        opener.open.side_effect = answers
        with mock.patch.object(SLACK.urllib.request, "build_opener", return_value=opener), \
                mock.patch.object(SLACK, "_session_headers", return_value={}), \
                mock.patch.object(SLACK.random, "uniform", return_value=0), \
                mock.patch.object(SLACK.time, "sleep") as sleep, \
                contextlib.redirect_stdout(out), contextlib.redirect_stderr(io.StringIO()):
            try:
                action()
            except SystemExit as error:
                self.exit = error
            else:
                self.exit = None
        return opener.open.call_count, [c.args[0] for c in sleep.call_args_list], out.getvalue()

    def test_search_waits_as_long_as_slack_asks(self):
        count, sleeps, out = self.run_with(
            [http_error(429, "7"), http_error(429), io.BytesIO(b'{"ok": true, "messages": {}}')],
            lambda: SLACK.cmd_search(ARGS))
        self.assertIsNone(self.exit)
        self.assertEqual((count, sleeps), (3, [7, SLACK.DEFAULT_RETRY_AFTER]))
        self.assertTrue(json.loads(out)["ok"])

    def test_search_gives_up_at_the_limit(self):
        _, sleeps, out = self.run_with(lambda *a, **k: (_ for _ in ()).throw(http_error(429, "50")),
                                       lambda: SLACK.cmd_search(ARGS))
        self.assertEqual(self.exit.code, 1)
        self.assertEqual((sleeps, out), ([50, 50], ""))

    def test_search_does_not_repeat_other_failures(self):
        count, sleeps, _ = self.run_with([http_error(500)], lambda: SLACK.cmd_search(ARGS))
        self.assertIsInstance(self.exit, SLACK._NoResponse)
        self.assertEqual((count, sleeps), (1, []))

    def test_a_write_is_never_repeated(self):
        count, sleeps, _ = self.run_with([http_error(429, "1")],
                                         lambda: SLACK.call("chat.postMessage", channel="C", text="t"))
        self.assertIsInstance(self.exit, SLACK._NoResponse)
        self.assertEqual((count, sleeps), (1, []))


if __name__ == "__main__":
    unittest.main()
