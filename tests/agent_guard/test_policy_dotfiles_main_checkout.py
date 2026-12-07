"""Agent edits to the main dotfiles checkout are refused; worktrees and runtime state are not.

Each test builds a fake HOME holding repos/dotfiles (a real git repository
with a .gitignore), a linked worktree under repos/.worktrees/dotfiles, and
home-directory links into the checkout, and passes that HOME to the policy.
"""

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
from agent_guard.policies import dotfiles_main_checkout  # noqa: E402


def git(directory, *args):
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1")
    subprocess.run(["git", "-C", str(directory), "-c", "user.name=T", "-c", "user.email=t@example.com",
                    "-c", "core.hooksPath=/dev/null", *args], check=True, env=env,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


class DotfilesMainCheckoutTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp = tempfile.TemporaryDirectory()
        home = Path(cls.temp.name).resolve()
        cls.home = home
        main = cls.main = home / "repos" / "dotfiles"
        for relative, text in {
            ".gitignore": "/logs/\n/CLAUDE.md\n*.pyc\n",
            "claude/CLAUDE.md": "rules\n",
            "claude/context/repair.md": "x\n",
            "emacs/freeze-incidents.org": "* incidents\n",
            "agents/github-operation-authorizations.json": "{}\n",
            "claude/skills/reorder-supplies/SKILL.md": "registry\n",
        }.items():
            (main / relative).parent.mkdir(parents=True, exist_ok=True)
            (main / relative).write_text(text)
        git(main, "init", "-q", "-b", "master")
        git(main, "add", "-A")
        git(main, "commit", "-q", "-m", "init")
        (main / "logs").mkdir()
        (main / "CLAUDE.md").write_text("map\n")
        cls.worktree = home / "repos" / ".worktrees" / "dotfiles" / "task"
        git(main, "worktree", "add", "-q", "-b", "task", str(cls.worktree))
        (home / ".claude").mkdir()
        (home / ".claude" / "CLAUDE.md").symlink_to(main / "claude" / "CLAUDE.md")
        (home / ".claude" / "context").symlink_to(main / "claude" / "context")
        (home / "repos" / "other").mkdir()

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def decide(self, runtime, tool, tool_input, cwd=None):
        payload = {"tool_name": tool, "tool_input": tool_input, "cwd": str(cwd or self.home)}
        return dotfiles_main_checkout.decide(Call.from_payload(runtime, payload, env={"HOME": str(self.home)}))

    def assert_denied(self, result, relative):
        self.assertEqual(result.decision, "deny")
        self.assertIn(f"BLOCKED: {relative} is in the main dotfiles checkout", result.reason)
        self.assertIn("~/repos/dotfiles/bin/dotfiles-worktree start NAME", result.reason)
        self.assertIn(f"WORKTREE/{relative}", result.reason)

    def test_tracked_and_new_files_in_the_main_checkout_are_refused(self):
        self.assert_denied(self.decide(CLAUDE, "Edit", {"file_path": str(self.main / "claude/context/repair.md")}),
                           "claude/context/repair.md")
        self.assert_denied(self.decide(CLAUDE, "Write", {"file_path": str(self.main / "bin/new-script")}),
                           "bin/new-script")
        self.assert_denied(self.decide(CLAUDE, "NotebookEdit", {"notebook_path": str(self.main / "n.ipynb")}),
                           "n.ipynb")

    def test_links_into_the_checkout_are_followed(self):
        self.assert_denied(self.decide(CLAUDE, "Edit", {"file_path": str(self.home / ".claude/CLAUDE.md")}),
                           "claude/CLAUDE.md")
        self.assert_denied(self.decide(CLAUDE, "Write", {"file_path": str(self.home / ".claude/context/new.md")}),
                           "claude/context/new.md")

    def test_relative_and_home_paths(self):
        self.assert_denied(self.decide(CLAUDE, "Edit", {"file_path": "claude/CLAUDE.md"}, cwd=self.main),
                           "claude/CLAUDE.md")
        self.assert_denied(self.decide(CLAUDE, "Edit", {"file_path": "~/repos/dotfiles/claude/CLAUDE.md"}),
                           "claude/CLAUDE.md")

    def test_the_worktree_and_other_places_are_allowed(self):
        for path in (self.worktree / "claude/CLAUDE.md", self.worktree / "bin/new-script",
                     self.home / "repos/other/file", self.home / "repos/dotfiles-other/x", Path("/tmp/x")):
            self.assertEqual(self.decide(CLAUDE, "Edit", {"file_path": str(path)}).decision, "allow", path)

    def test_ignored_paths_and_runtime_state_are_allowed(self):
        for relative in ("logs/2026-12-07.md", "CLAUDE.md", "lib/x.pyc", ".git/info/exclude",
                         "emacs/freeze-incidents.org", "agents/github-operation-authorizations.json",
                         "claude/skills/reorder-supplies/SKILL.md"):
            result = self.decide(CLAUDE, "Edit", {"file_path": str(self.main / relative)})
            self.assertEqual(result.decision, "allow", relative)

    def test_every_runtime_state_entry_is_explained(self):
        for pattern, why in dotfiles_main_checkout.RUNTIME_STATE.items():
            self.assertTrue(why.strip(), pattern)

    def test_codex_patch_paths(self):
        patch = ("*** Begin Patch\n*** Update File: claude/context/repair.md\n@@\n-x\n+y\n"
                 "*** End Patch")
        self.assert_denied(self.decide(CODEX, "apply_patch", {"patch": patch}, cwd=self.main),
                           "claude/context/repair.md")
        self.assertEqual(self.decide(CODEX, "apply_patch", {"patch": patch}, cwd=self.worktree).decision, "allow")
        moved = ("*** Begin Patch\n*** Update File: " + str(self.worktree / "a") + "\n*** Move to: "
                 + str(self.main / "a") + "\n*** End Patch")
        self.assert_denied(self.decide(CODEX, "apply_patch", {"patch": moved}), "a")
        self.assert_denied(self.decide(CODEX, "Write", {"path": str(self.main / "b")}), "b")

    def test_registered_for_edit_tools_in_both_runtimes_and_not_for_reads(self):
        self.assertIn(dotfiles_main_checkout, list(engine.policies_for(CLAUDE, "Edit")))
        self.assertIn(dotfiles_main_checkout, list(engine.policies_for(CLAUDE, "Write")))
        self.assertIn(dotfiles_main_checkout, list(engine.policies_for(CLAUDE, "NotebookEdit")))
        self.assertIn(dotfiles_main_checkout, list(engine.policies_for(CODEX, "apply_patch")))
        for runtime, tool in ((CLAUDE, "Read"), (CLAUDE, "Grep"), (CLAUDE, "Bash"), (CODEX, "exec_command")):
            self.assertNotIn(dotfiles_main_checkout, list(engine.policies_for(runtime, tool)))


if __name__ == "__main__":
    unittest.main()
