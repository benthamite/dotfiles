"""Gaps and false alarms found by the 12 December 2026 audit of the guard.

Each gap is tested next to the nearby commands that must stay allowed, and
each false alarm next to the dangerous forms that must stay denied. Every case
runs the whole engine, as production does.
"""

import json
import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))
sys.path.insert(0, str(ROOT / "lib/python"))

from guard_harness import run_engine  # noqa: E402

SHELL_TOOLS = (("claude", "Bash"), ("claude", "Monitor"), ("codex", "exec_command"), ("codex", "functions.exec"))


def decision(test, runtime, tool, tool_input, cwd=ROOT, env=None) -> dict:
    """The engine's hookSpecificOutput for one call ({} for a silent allow)."""
    result = run_engine(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": str(cwd)}, cwd=cwd, env=env)
    test.assertEqual(result.returncode, 0, result.stderr[-300:])
    return result.decision() or {}


def reason(test, runtime, tool, command, cwd=ROOT, env=None) -> str:
    """The denial of COMMAND, or "". A guard that fails denies too, so it must not pass for one."""
    tool_input = {"command": command}
    if tool == "functions.exec":
        tool_input = {"input": f"await tools.exec_command({json.dumps({'cmd': command})})"}
    fields = decision(test, runtime, tool, tool_input, cwd, env)
    found = fields.get("permissionDecisionReason", "") if fields.get("permissionDecision") == "deny" else ""
    test.assertNotIn("hook failed", found)
    return found


class AuditCase(unittest.TestCase):
    def check(self, because, allowed=(), denied=(), cwd=ROOT, env=None, tools=SHELL_TOOLS):
        """Each of DENIED must be refused by the rule whose message matches BECAUSE."""
        for runtime, tool in tools:
            for command in allowed:
                with self.subTest(tool=tool, allowed=command):
                    self.assertEqual(reason(self, runtime, tool, command, cwd, env)[:300], "")
            for command in denied:
                with self.subTest(tool=tool, denied=command):
                    self.assertRegex(reason(self, runtime, tool, command, cwd, env)[:600], because)


class MonitorTests(AuditCase):
    """A Monitor call runs a shell command, so it gets the Bash chain."""

    def test_monitor_command_is_judged_like_bash(self):
        for command in ("ps aux", "git -c core.hooksPath=/dev/null status", "security find-generic-password -w -s x"):
            with self.subTest(command=command):
                bash = reason(self, "claude", "Bash", command)
                self.assertTrue(bash)
                self.assertEqual(reason(self, "claude", "Monitor", command), bash)
        self.assertEqual(reason(self, "claude", "Monitor", "tail -f build.log | grep --line-buffered ERROR"), "")

    def test_monitor_output_is_redacted_and_its_other_fields_kept(self):
        fields = decision(self, "claude", "Monitor", {"command": "env", "description": "d", "timeout_ms": 1000})
        self.assertIn("redact-secrets.sh", fields["updatedInput"]["command"])
        self.assertEqual((fields["updatedInput"]["description"], fields["updatedInput"]["timeout_ms"]), ("d", 1000))

    def test_monitor_on_a_websocket_has_no_command_to_judge(self):
        self.assertEqual(decision(self, "claude", "Monitor", {"ws": {"url": "wss://example.com/x"}, "description": "d"}), {})


if __name__ == "__main__":
    unittest.main()
