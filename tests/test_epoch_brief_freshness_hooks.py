"""epoch-brief-freshness.sh was retired on 2026-12-12.

The Claude hook is gone. The Codex file stays registered as a no-op, because
Codex trusts hooks by their position in codex/hooks.json (see its header).
"""
from __future__ import annotations

import json
import subprocess
import unittest
from pathlib import Path

DOTFILES = Path(__file__).resolve().parents[1]
CODEX_HOOK = DOTFILES / "codex/hooks/epoch-brief-freshness.sh"


class RetiredBriefFreshnessHookTests(unittest.TestCase):
    def test_claude_hook_is_gone_and_codex_hook_does_nothing(self):
        self.assertFalse((DOTFILES / "claude/hooks/epoch-brief-freshness.sh").exists())
        payload = {"tool_name": "Bash", "tool_input": {"command": "cat projects/x/x.org"}}
        result = subprocess.run(["bash", str(CODEX_HOOK)], input=json.dumps(payload), text=True,
                                capture_output=True, check=False, timeout=10)
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, "", ""))

    def test_codex_registration_keeps_its_position(self):
        # Between the other retired hook and the output redactor, whose trust depends on its position.
        group = json.loads((DOTFILES / "codex/hooks.json").read_text())["hooks"]["PostToolUse"][0]
        commands = [hook["command"].rsplit("/", 1)[-1] for hook in group["hooks"]]
        self.assertEqual(commands, ["load-elisp-after-edit.sh", "epoch-brief-freshness.sh", "redact-tool-output.py"])


if __name__ == "__main__":
    unittest.main()
