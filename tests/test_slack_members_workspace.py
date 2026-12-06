"""Offline coverage for `members`, `read-link` and workspace selection in slack.py."""

import importlib.util
import io
import json
import os
from pathlib import Path
from types import SimpleNamespace
import unittest
from unittest import mock


SOURCE = Path(__file__).resolve().parents[1] / "claude/bin/slack.py"
FORETHOUGHT_LINK = "https://forethought-ea.slack.com/archives/C12345678/p1710000000000100"
BAISH_LINK = "https://baish.slack.com/archives/C12345678/p1710000000000100"

USERS = {
    "U00000001": {"id": "U00000001", "name": "ann", "real_name": "Ann A", "profile": {"display_name": "ann"}},
    "U00000002": {"id": "U00000002", "name": "bo", "real_name": "Bo B", "profile": {},
                  "is_restricted": True},
    "U00000003": {"id": "U00000003", "name": "cy", "real_name": "Cy C", "profile": {},
                  "is_restricted": True, "is_ultra_restricted": True},
    "U00000004": {"id": "U00000004", "name": "robot", "real_name": "Robot", "profile": {}, "is_bot": True},
}
WRITES = {"conversations.join", "conversations.invite", "conversations.kick", "chat.postMessage",
          "chat.update", "reactions.add", "conversations.mark"}


def load(environ=None):
    with mock.patch.dict(os.environ, environ or {}, clear=False):
        if environ is None:
            os.environ.pop("SLACK_WORKSPACE", None)
        spec = importlib.util.spec_from_file_location("slack_members_test", SOURCE)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    return module


class MembersTests(unittest.TestCase):
    def setUp(self):
        self.mod = load()
        self.members = ["U00000002", "U00000001", "U00000003", "U00000004"]
        self.call = self.enterContext(mock.patch.object(self.mod, "call", side_effect=self.fake_call))
        self.enterContext(mock.patch.object(self.mod, "_tokens", side_effect=AssertionError("No credentials")))
        self.output = self.enterContext(mock.patch("sys.stdout", new_callable=io.StringIO))
        self.errors = self.enterContext(mock.patch("sys.stderr", new_callable=io.StringIO))

    def fake_call(self, method, **params):
        self.assertNotIn(method, WRITES)
        if method == "conversations.members":
            self.assertEqual(params["channel"], "C12345678")
            if params.get("cursor") is None:
                return {"ok": True, "members": self.members[:2], "response_metadata": {"next_cursor": "more"}}
            return {"ok": True, "members": self.members[2:], "response_metadata": {"next_cursor": ""}}
        if method == "users.info":
            return {"ok": True, "user": USERS[params["user"]]}
        if method == "users.list":
            return {"ok": True, "members": [USERS["U00000001"], USERS["U00000002"]]}
        if method == "conversations.list":
            return {"ok": True, "channels": [{"id": "C12345678", "name": "outreach"}]}
        raise AssertionError(method)

    def run_members(self, channel="C12345678", names=False, guests=False):
        self.mod.cmd_members(SimpleNamespace(channel=channel, names=names, guests=guests))
        return [json.loads(line) for line in self.output.getvalue().splitlines()]

    def methods(self):
        return [c.args[0] for c in self.call.call_args_list]

    def test_lists_ids_from_every_page_without_user_lookups(self):
        self.assertEqual(self.run_members(), [{"id": user_id} for user_id in self.members])
        self.assertEqual(self.methods(), ["conversations.members"] * 2)
        self.assertIn("4 members listed of 4", self.errors.getvalue())

    def test_names_adds_names_and_guest_status(self):
        rows = {row["id"]: row for row in self.run_members(names=True)}
        self.assertEqual(rows["U00000001"], {"id": "U00000001", "name": "ann", "real_name": "Ann A",
                                             "display_name": "ann"})
        self.assertEqual(rows["U00000002"]["guest"], "multi-channel")
        self.assertEqual(rows["U00000003"]["guest"], "single-channel")
        self.assertIs(rows["U00000004"]["bot"], True)

    def test_guests_keeps_only_guests(self):
        self.assertEqual([row["id"] for row in self.run_members(guests=True)], ["U00000002", "U00000003"])
        self.assertIn("2 guests listed of 4", self.errors.getvalue())

    def test_large_channels_use_one_user_list_and_look_up_the_rest(self):
        with mock.patch.object(self.mod, "MEMBER_LOOKUP_LIMIT", 3):
            rows = self.run_members(names=True)
        self.assertEqual(len(rows), 4)
        self.assertEqual(self.methods().count("users.list"), 1)
        self.assertEqual(sorted(c.kwargs["user"] for c in self.call.call_args_list if c.args[0] == "users.info"),
                         ["U00000003", "U00000004"])

    def test_channel_name_is_resolved_and_unknown_name_fails(self):
        self.assertEqual(len(self.run_members(channel="#outreach")), 4)
        with self.assertRaises(SystemExit):
            self.run_members(channel="nope")

    def test_cli_wiring(self):
        with mock.patch("sys.argv", ["slack.py", "members", "C12345678", "--guests"]), \
                mock.patch.dict(os.environ):
            os.environ.pop("SLACK_WORKSPACE", None)
            self.mod.main()
        self.assertEqual(self.mod._workspace, "forethought")
        self.assertEqual(len(self.output.getvalue().splitlines()), 2)


class WorkspaceSelectionTests(unittest.TestCase):
    def select(self, mod, environ=None, **fields):
        return mod._select_workspace(SimpleNamespace(workspace=None, **fields), environ or {})

    def test_default_is_forethought_and_import_honours_the_environment(self):
        self.assertEqual(load()._workspace, "forethought")
        self.assertEqual(load({"SLACK_WORKSPACE": "baish"})._workspace, "baish")

    def test_permalink_domain_selects_the_workspace_when_none_is_named(self):
        mod = load()
        read = mod.cmd_permalink
        self.assertEqual(self.select(mod, func=read, url=BAISH_LINK), "baish")
        self.assertEqual(self.select(mod, func=read, url=FORETHOUGHT_LINK), "forethought")
        self.assertEqual(self.select(mod, func=read,
                                     url="https://unknown.slack.com/archives/C12345678/p1710000000000100"),
                         "forethought")
        self.assertEqual(self.select(mod), "forethought")

    def test_writes_never_infer_the_workspace_from_a_link(self):
        mod = load()
        for field in ("url", "permalink"):
            self.assertEqual(self.select(mod, func=mod.cmd_send, **{field: BAISH_LINK}), "forethought")

    def test_a_named_workspace_is_never_overridden_by_the_link(self):
        mod = load()
        self.assertEqual(self.select(mod, {"SLACK_WORKSPACE": "epoch"}, url=BAISH_LINK), "epoch")
        args = SimpleNamespace(workspace="forethought", url=BAISH_LINK)
        self.assertEqual(mod._select_workspace(args, {"SLACK_WORKSPACE": "epoch"}), "forethought")
        mod._workspace = "forethought"
        with self.assertRaisesRegex(ValueError, "different workspace"):
            mod.parse_permalink(BAISH_LINK)

    def test_read_link_is_permalink_and_reads_the_links_workspace(self):
        mod = load()
        seen = []
        for command in ("read-link", "permalink"):
            with mock.patch.object(mod, "cmd_permalink", side_effect=lambda args: seen.append(mod._workspace)), \
                    mock.patch("sys.argv", ["slack.py", command, BAISH_LINK]), mock.patch.dict(os.environ):
                os.environ.pop("SLACK_WORKSPACE", None)
                mod.main()
        self.assertEqual(seen, ["baish", "baish"])

    def test_every_subcommand_has_help_text(self):
        mod = load()
        with mock.patch("sys.argv", ["slack.py", "--help"]), \
                mock.patch("sys.stdout", new_callable=io.StringIO) as out, self.assertRaises(SystemExit):
            mod.main()
        text = out.getvalue()
        listed = text.split("positional arguments:")[1].split("options:")[0]
        names = listed.split("{")[1].split("}")[0].split(",")
        described = " ".join(listed.split("}", 1)[1].split())
        for name in names:
            if name in ("read-link", "permalink"):     # listed together, as command and alias
                self.assertIn("read-link (permalink) read", described)
                continue
            self.assertRegex(described, rf"(^| ){name} [a-z]", name)


if __name__ == "__main__":
    unittest.main()
