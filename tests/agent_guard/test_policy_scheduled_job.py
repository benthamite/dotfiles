import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "lib/python"))

from agent_guard import engine  # noqa: E402
from agent_guard.core import CLAUDE, CODEX, Call  # noqa: E402
from agent_guard.policies import scheduled_job  # noqa: E402

ENV = {"HOME": "/h"}
NOTES = scheduled_job.NOTES

PLIST = """<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0"><dict>
  <key>Label</key><string>com.example.job</string>
  <key>StartInterval</key><integer>300</integer>
</dict></plist>
"""
INFO_PLIST = """<plist version="1.0"><dict>
  <key>CFBundleIdentifier</key><string>com.example.app</string>
</dict></plist>
"""
WORKFLOW = """name: nightly
on:
  schedule:
    - cron: "0 3 * * *"
jobs:
  build:
    runs-on: ubuntu-latest
"""
PUSH_WORKFLOW = """name: ci
on:
  push:
    branches: [main]
# schedule:
#   - cron: "0 3 * * *"
"""
WRANGLER_TOML = 'name = "worker"\n\n[triggers]\ncrons = ["*/5 * * * *"]\n'
WRANGLER_JSON = '{\n  "name": "worker",\n  // every hour\n  "triggers": {"crons": ["0 * * * *"]}\n}\n'


def call(runtime, tool, tool_input, cwd="/nonexistent"):
    return Call.from_payload(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": cwd}, env=ENV)


def write(path, content, runtime=CLAUDE):
    return scheduled_job.decide(call(runtime, "Write", {"file_path": path, "content": content}))


def patch(body):
    return scheduled_job.decide(call(CODEX, "apply_patch", {"patch": f"*** Begin Patch\n{body}\n*** End Patch"}))


def added(path, content):
    return f"*** Add File: {path}\n" + "\n".join("+" + line for line in content.splitlines())


class ReminderTextTests(unittest.TestCase):
    def test_names_the_four_notes_by_absolute_path(self):
        advice = write("/r/launchd/agents/com.example.job.plist", PLIST).advice
        for note in ("repair.md", "alerting.md", "scheduling.md", "hosting.md"):
            self.assertIn(f"{NOTES}/{note}", advice)
        self.assertTrue(NOTES.startswith("/") and NOTES.endswith("/repos/dotfiles/claude/context"))
        self.assertIn("/r/launchd/agents/com.example.job.plist", advice)
        self.assertIn("watchdog", advice)
        self.assertIn("dated opt-out", advice)

    def test_the_notes_exist(self):
        for note in ("repair.md", "alerting.md", "scheduling.md", "hosting.md"):
            self.assertTrue((ROOT / "claude/context" / note).is_file(), note)


class TriggerTests(unittest.TestCase):
    def assert_fires(self, result, kind):
        self.assertEqual((result.decision, result.reason, result.context, result.updated_input), ("allow", "", "", None))
        self.assertIn(f"defines {kind}.", result.advice)

    def test_plist_by_directory(self):
        self.assert_fires(write("/h/Library/LaunchAgents/x.plist", ""), "a launchd job")
        self.assert_fires(write("/r/launchd/agents/x.plist", INFO_PLIST), "a launchd job")
        self.assert_fires(write("agents/x.plist", ""), "a launchd job")

    def test_plist_by_content(self):
        self.assert_fires(write("/tmp/scratch/x.plist", PLIST), "a launchd job")
        for key in ("StartCalendarInterval", "KeepAlive", "RunAtLoad"):
            self.assert_fires(write("/tmp/x.plist", PLIST.replace("StartInterval", key)), "a launchd job")

    def test_scheduled_workflow(self):
        self.assert_fires(write("/r/p/.github/workflows/nightly.yml", WORKFLOW), "a scheduled GitHub workflow")
        self.assert_fires(write(".github/workflows/nightly.yaml", WORKFLOW), "a scheduled GitHub workflow")

    def test_wrangler_crons(self):
        self.assert_fires(write("/r/w/wrangler.toml", WRANGLER_TOML), "a Cloudflare Worker cron trigger")
        self.assert_fires(write("/r/w/wrangler.jsonc", WRANGLER_JSON), "a Cloudflare Worker cron trigger")
        self.assert_fires(write("wrangler.json", WRANGLER_JSON), "a Cloudflare Worker cron trigger")
        multiline = '[triggers]\ncrons = [\n  "0 4 * * *",\n]\n'
        self.assert_fires(write("/r/w/wrangler.toml", multiline), "a Cloudflare Worker cron trigger")

    def test_edit_of_an_existing_job_file_reads_it_from_disk(self):
        with tempfile.TemporaryDirectory() as tmp:
            workflow = Path(tmp, ".github/workflows/nightly.yml")
            workflow.parent.mkdir(parents=True)
            workflow.write_text(WORKFLOW)
            edit = {"file_path": str(workflow), "old_string": "ubuntu-latest", "new_string": "macos-latest"}
            self.assert_fires(scheduled_job.decide(call(CLAUDE, "Edit", edit)), "a scheduled GitHub workflow")
            relative = dict(edit, file_path=".github/workflows/nightly.yml")
            self.assert_fires(scheduled_job.decide(call(CLAUDE, "Edit", relative, cwd=tmp)),
                              "a scheduled GitHub workflow")
            plain = Path(tmp, ".github/workflows/ci.yml")
            plain.write_text(PUSH_WORKFLOW)
            edit = {"file_path": str(plain), "old_string": "main", "new_string": "master"}
            self.assertEqual(scheduled_job.decide(call(CLAUDE, "Edit", edit)).advice, "")

    def test_edit_that_adds_the_schedule(self):
        edit = {"file_path": "/r/p/.github/workflows/ci.yml", "old_string": "on:\n",
                "new_string": "on:\n  schedule:\n    - cron: '0 3 * * *'\n"}
        self.assert_fires(scheduled_job.decide(call(CLAUDE, "Edit", edit)), "a scheduled GitHub workflow")


class CodexTests(unittest.TestCase):
    def test_apply_patch_add_file(self):
        for path, content, kind in (("/r/launchd/agents/x.plist", PLIST, "a launchd job"),
                                    ("/tmp/x.plist", PLIST, "a launchd job"),
                                    (".github/workflows/n.yml", WORKFLOW, "a scheduled GitHub workflow"),
                                    ("worker/wrangler.toml", WRANGLER_TOML, "a Cloudflare Worker cron trigger")):
            result = patch(added(path, content))
            self.assertEqual(result.decision, "allow")
            self.assertIn(f"{path} defines {kind}.", result.advice)

    def test_patch_given_as_a_string_tool_input(self):
        text = f"*** Begin Patch\n{added('/tmp/x.plist', PLIST)}\n*** End Patch"
        result = scheduled_job.decide(call(CODEX, "apply_patch", text))
        self.assertIn("/tmp/x.plist defines a launchd job.", result.advice)

    def test_update_keeps_context_and_added_lines_but_not_removed_ones(self):
        update = ("*** Update File: .github/workflows/n.yml\n@@\n on:\n   schedule:\n"
                  "-    - cron: '0 3 * * *'\n+    - cron: '0 4 * * *'")
        self.assertIn("a scheduled GitHub workflow", patch(update).advice)
        removal = "*** Update File: .github/workflows/n.yml\n@@\n on:\n-  schedule:\n-    - cron: '0 3 * * *'\n+  push:"
        self.assertEqual(patch(removal).advice, "")

    def test_move_is_judged_by_its_destination(self):
        move = "*** Update File: /tmp/x.xml\n*** Move to: /r/launchd/agents/x.plist\n@@\n+<string>a</string>"
        self.assertIn("/r/launchd/agents/x.plist defines a launchd job.", patch(move).advice)

    def test_delete_and_several_files(self):
        self.assertEqual(patch("*** Delete File: /r/launchd/agents/x.plist").advice, "")
        both = added("/r/launchd/agents/x.plist", PLIST) + "\n" + added("README.md", "KeepAlive") + "\n" + added(
            "wrangler.toml", WRANGLER_TOML)
        advice = patch(both).advice
        self.assertEqual(advice.count("REMINDER"), 2)
        self.assertNotIn("README.md", advice)

    def test_direct_edit_and_write(self):
        result = scheduled_job.decide(call(CODEX, "Write", {"path": "/tmp/x.plist", "content": PLIST}))
        self.assertIn("a launchd job", result.advice)
        result = scheduled_job.decide(call(CODEX, "Edit", {"file_path": "wrangler.toml", "new_string": WRANGLER_TOML}))
        self.assertIn("a Cloudflare Worker cron trigger", result.advice)


class NonTriggerTests(unittest.TestCase):
    def assert_silent(self, result):
        self.assertEqual((result.decision, result.advice, result.context), ("allow", "", ""))

    def test_prose_and_fixtures_that_mention_the_words(self):
        prose = PLIST + WORKFLOW + WRANGLER_TOML + WRANGLER_JSON
        for path in ("/r/notes/launchd.md", "/r/notes/launchd.org", "/r/p/tests/test_jobs.py", "/r/p/README",
                     "/r/launchd/agents/README.org", "/r/p/.github/workflows/README.md", "/r/p/docs/wrangler.toml.md",
                     "/r/p/.github/dependabot.yml", "/r/p/workflows/nightly.yml"):
            self.assert_silent(write(path, prose))
            self.assert_silent(write(path, prose, runtime=CODEX))
            self.assert_silent(patch(added(path, prose)))

    def test_plist_without_schedule_keys(self):
        self.assert_silent(write("/r/app/Info.plist", INFO_PLIST))
        self.assert_silent(write("/r/app/Info.plist", "<key>Label</key><string>x</string>"))
        self.assert_silent(write("/r/app/Info.plist", "<key>RunAtLoad</key><true/>"))
        self.assert_silent(patch(added("/r/app/Info.plist", INFO_PLIST)))

    def test_workflow_without_schedule(self):
        self.assert_silent(write("/r/p/.github/workflows/ci.yml", PUSH_WORKFLOW))
        self.assert_silent(write("/r/p/.github/workflows/ci.yml", "on:\n  schedule:\n"))
        self.assert_silent(patch(added(".github/workflows/ci.yml", PUSH_WORKFLOW)))

    def test_wrangler_without_crons(self):
        self.assert_silent(write("/r/w/wrangler.toml", 'name = "worker"\n# crons = ["0 * * * *"]\n'))
        self.assert_silent(write("/r/w/wrangler.toml", "[triggers]\ncrons = []\n"))
        self.assert_silent(write("/r/w/wrangler.jsonc", '{\n  // "triggers": {"crons": ["0 * * * *"]}\n}\n'))
        self.assert_silent(write("/r/w/wrangler.json", '{"triggers": {"crons": []}}'))

    def test_other_tools_and_shapes(self):
        self.assert_silent(scheduled_job.decide(call(CLAUDE, "NotebookEdit", {"notebook_path": "/tmp/x.plist"})))
        self.assert_silent(scheduled_job.decide(call(CLAUDE, "Write", {"file_path": None, "content": PLIST})))
        self.assert_silent(scheduled_job.decide(call(CODEX, "apply_patch", {"patch": "not a patch"})))


class NeverBlocksTests(unittest.TestCase):
    def test_no_input_is_denied(self):
        inputs = [{}, {"file_path": 7}, {"file_path": ["a.plist"], "content": {"a": 1}}, {"file_path": "/tmp/x.plist"},
                  {"file_path": "/tmp/x.plist", "content": None, "new_string": 3}, {"patch": 5}, {"patch": None},
                  {"file_path": "/h/Library/LaunchAgents/x.plist", "content": PLIST}]
        for runtime, tools in ((CLAUDE, ("Edit", "Write", "NotebookEdit")), (CODEX, ("apply_patch", "Edit", "Write"))):
            for tool in tools:
                for tool_input in inputs:
                    self.assertEqual(scheduled_job.decide(call(runtime, tool, tool_input)).decision, "allow")

    def test_a_crash_allows_without_the_reminder(self):
        with mock.patch.object(scheduled_job, "job_kind", side_effect=RuntimeError("boom")):
            result = write("/r/launchd/agents/x.plist", PLIST)
        self.assertEqual((result.decision, result.advice), ("allow", ""))

    def test_unreadable_existing_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp, "wrangler.toml")
            target.mkdir()
            result = scheduled_job.decide(call(CLAUDE, "Edit", {"file_path": str(target), "new_string": "x"}))
            self.assertEqual((result.decision, result.advice), ("allow", ""))


class EngineTests(unittest.TestCase):
    """The reminder as the hook prints it, through the registered chains."""

    def response(self, runtime, tool, tool_input):
        return engine.render(runtime, engine.decide(call(runtime, tool, tool_input)))

    def test_registered_for_both_runtimes(self):
        for runtime, tools in ((CLAUDE, ("Edit", "Write", "NotebookEdit")), (CODEX, ("apply_patch", "Edit", "Write"))):
            for tool in tools:
                self.assertIn(scheduled_job, list(engine.policies_for(runtime, tool)))

    def test_context_without_a_permission_decision(self):
        text = f"*** Begin Patch\n{added('/r/launchd/agents/x.plist', PLIST)}\n*** End Patch"
        for runtime, tool, tool_input in ((CLAUDE, "Write", {"file_path": "/r/launchd/agents/x.plist", "content": PLIST}),
                                          (CODEX, "apply_patch", {"patch": text})):
            out = self.response(runtime, tool, tool_input)["hookSpecificOutput"]
            self.assertEqual(sorted(out), ["additionalContext", "hookEventName"])
            self.assertEqual(out["hookEventName"], "PreToolUse")
            self.assertIn(f"{NOTES}/repair.md", out["additionalContext"])

    def test_silent_when_nothing_is_scheduled(self):
        self.assertIsNone(self.response(CLAUDE, "Write", {"file_path": "/r/app/Info.plist", "content": INFO_PLIST}))
        self.assertIsNone(self.response(CODEX, "Write", {"file_path": "/r/notes/a.md", "content": PLIST}))

    def test_launchagent_denial_stands_alone(self):
        text = f"*** Begin Patch\n{added('/h/Library/LaunchAgents/x.plist', PLIST)}\n*** End Patch"
        for runtime, tool, tool_input in (
                (CLAUDE, "Write", {"file_path": "/h/Library/LaunchAgents/x.plist", "content": PLIST}),
                (CODEX, "apply_patch", {"patch": text})):
            out = self.response(runtime, tool, tool_input)["hookSpecificOutput"]
            self.assertEqual(out["permissionDecision"], "deny")
            self.assertTrue(out["permissionDecisionReason"].startswith("BLOCKED: writing a plist directly"))
            self.assertNotIn("REMINDER", out["permissionDecisionReason"])
            self.assertNotIn("additionalContext", out)

    def test_render_keeps_the_explicit_allow_for_context(self):
        from agent_guard.core import Result  # noqa: PLC0415

        out = engine.render(CLAUDE, Result(context="c", advice="a"))["hookSpecificOutput"]
        self.assertEqual((out["permissionDecision"], out["additionalContext"]), ("allow", "c\n\na"))
        self.assertEqual(engine.render(CLAUDE, Result(context="c")),
                         {"hookSpecificOutput": {"hookEventName": "PreToolUse", "permissionDecision": "allow",
                                                 "additionalContext": "c"}})
        self.assertEqual(engine.render(CLAUDE, Result(updated_input={"command": "x"})),
                         {"hookSpecificOutput": {"hookEventName": "PreToolUse", "updatedInput": {"command": "x"}}})
        self.assertIsNone(engine.render(CODEX, Result()))


if __name__ == "__main__":
    unittest.main()
