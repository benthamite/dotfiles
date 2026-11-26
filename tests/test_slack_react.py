"""Offline regression coverage for adding and removing emoji reactions."""

import importlib.util
import io
import json
from pathlib import Path
from types import SimpleNamespace
import unittest
from unittest import mock


SOURCE = Path(__file__).resolve().parents[1] / "claude/bin/slack.py"
URL = "https://forethought-ea.slack.com/archives/D0C8CR24NQZ/p1795656897932989"


class ReactTests(unittest.TestCase):
    def setUp(self):
        spec = importlib.util.spec_from_file_location("slack_react_test", SOURCE)
        self.mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.mod)
        self.mod._workspace = "forethought"
        self.error = None
        self.call = self.enterContext(mock.patch.object(self.mod, "call", side_effect=self.fake_call))
        self.enterContext(mock.patch.object(self.mod, "_tokens", side_effect=AssertionError("No credentials")))
        self.output = self.enterContext(mock.patch("sys.stdout", new_callable=io.StringIO))
        self.enterContext(mock.patch("sys.stderr", new_callable=io.StringIO))

    def fake_call(self, method, **params):
        if self.error:
            raise self.mod.ApiError(1, self.error)
        return {"ok": True}

    def react(self, emoji, remove=False, url=URL):
        self.mod.cmd_react(SimpleNamespace(url=url, emoji=emoji, remove=remove))
        return json.loads(self.output.getvalue())

    def test_adds_a_reaction_to_the_permalinked_message(self):
        self.assertEqual(self.react(":agent-working-on-it:")["status"], "added")
        self.call.assert_called_once_with("reactions.add", channel="D0C8CR24NQZ", timestamp="1795656897.932989",
                                          name="agent-working-on-it")

    def test_removes_a_reaction(self):
        self.assertEqual(self.react("done", remove=True)["status"], "removed")
        self.assertEqual(self.call.call_args.args[0], "reactions.remove")

    def test_a_reaction_already_in_the_state_asked_for_is_unchanged(self):
        self.error = "already_reacted"
        self.assertEqual(self.react("done")["status"], "unchanged")
        self.output.truncate(0), self.output.seek(0)
        self.error = "no_reaction"
        self.assertEqual(self.react("done", remove=True)["status"], "unchanged")

    def test_other_errors_and_bad_input_fail(self):
        self.error = "channel_not_found"
        with self.assertRaises(SystemExit):
            self.react("done")
        self.error = None
        for emoji, url in (("not an emoji", URL), ("done", "https://evil.example/archives/D0C8CR24NQZ/p1795656897932989")):
            with self.assertRaises(SystemExit):
                self.react(emoji, url=url)
        self.assertEqual(self.call.call_count, 1)


if __name__ == "__main__":
    unittest.main()
