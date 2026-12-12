import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "lib/python"))

from agent_guard import engine  # noqa: E402
from agent_guard.core import CLAUDE, CODEX, Call  # noqa: E402
from agent_guard.policies import elisp_skill  # noqa: E402


def decision(file_path, session):
    payload = {"tool_name": "Edit", "tool_input": {"file_path": file_path}, "session_id": session}
    return elisp_skill.decide(Call.from_payload(CLAUDE, payload)).decision


class ElispSkillTests(unittest.TestCase):
    def setUp(self):
        # The marker lives at a fixed /tmp path; a unique session id keeps it private to this test.
        handle, self.marker = tempfile.mkstemp(prefix="claude-elisp-skill-", dir="/tmp")
        os.close(handle)
        self.session = self.marker[len("/tmp/claude-elisp-skill-"):]

    def tearDown(self):
        os.remove(self.marker)

    def test_marker_allows(self):
        self.assertEqual(decision("/x/a.el", self.session), "allow")
        self.assertEqual(decision("/x/a.el", self.session + "-other"), "deny")

    def test_only_el_files(self):
        for path in ("/x/a.elc", "/x/a.el.org", "/x/a.org", ""):
            self.assertEqual(decision(path, "no-marker-session"), "allow", path)

    def test_reason(self):
        call = Call.from_payload(CLAUDE, {"tool_name": "Write", "tool_input": {"file_path": "a.el"}})
        self.assertEqual(elisp_skill.decide(call).reason, elisp_skill.REASON)


TRACKER = ROOT / "lib/python/elisp_skill_marker.py"
PATCH = "*** Begin Patch\n*** Update File: /x/{}\n@@\n-a\n+b\n*** End Patch\n"


def codex_patch(name, session):
    payload = {"tool_name": "apply_patch", "tool_input": {"command": PATCH.format(name)}, "session_id": session}
    return elisp_skill.decide(Call.from_payload(CODEX, payload))


def run_tracker(payload):
    return subprocess.run([sys.executable, str(TRACKER)], input=json.dumps(payload), capture_output=True,
                          text=True, check=True)


class CodexElispSkillTests(unittest.TestCase):
    """Codex parity (2026-12-12): reading SKILL.md sets the marker the policy checks."""

    def setUp(self):
        self.session = f"test-{os.getpid()}-{id(self)}"
        self.marker = Path(elisp_skill.marker(CODEX, self.session))

    def tearDown(self):
        self.marker.unlink(missing_ok=True)

    def test_policy_is_in_the_codex_edit_chain(self):
        for tool in ("apply_patch", "Edit", "Write"):
            self.assertIn(elisp_skill, list(engine.policies_for(CODEX, tool)), tool)

    def test_patch_to_el_needs_the_marker(self):
        result = codex_patch("a.el", self.session)
        self.assertEqual(result.decision, "deny")
        self.assertEqual(result.reason, elisp_skill.CODEX_REASON)
        self.assertEqual(codex_patch("a.org", self.session).decision, "allow")
        self.marker.touch()
        self.assertEqual(codex_patch("a.el", self.session).decision, "allow")
        # A Claude marker for the same id does not count for Codex, nor the reverse.
        self.assertFalse(Path(elisp_skill.marker(CLAUDE, self.session)).exists())

    def test_tracker_marks_only_a_skill_read(self):
        other = {"tool_name": "exec_command", "tool_input": {"cmd": "cat README.org"}, "session_id": self.session}
        result = run_tracker(other)
        self.assertEqual((result.stdout, result.returncode), ("", 0))
        self.assertFalse(self.marker.exists())
        read = {"tool_name": "exec_command", "session_id": self.session,
                "tool_input": {"cmd": "cat ~/.codex/skills/elisp-conventions/SKILL.md"}}
        self.assertEqual(run_tracker(read).stdout, "")
        self.assertTrue(self.marker.exists())
        self.assertEqual(codex_patch("a.el", self.session).decision, "allow")

    def test_tracker_never_fails(self):
        for stdin in ("not json", json.dumps({"tool_name": "exec_command", "session_id": "../x",
                                               "tool_input": {"cmd": "cat elisp-conventions/SKILL.md"}})):
            result = subprocess.run([sys.executable, str(TRACKER)], input=stdin, capture_output=True, text=True)
            self.assertEqual((result.returncode, result.stdout), (0, ""), stdin)
        self.assertFalse(Path("/tmp/codex-elisp-skill-../x").exists())


if __name__ == "__main__":
    unittest.main()
