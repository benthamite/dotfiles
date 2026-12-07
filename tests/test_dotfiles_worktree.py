"""bin/dotfiles-worktree: start a worktree, land it on master, refuse what is unsafe.

Every test works on a throwaway repository standing in for ~/repos/dotfiles,
with the production global hook directory (claude/git-hooks), so the main
checkout's own post-merge hook runs through the same dispatch as in real use.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
HELPER = ROOT / "bin" / "dotfiles-worktree"
HOOKS = ROOT / "claude" / "git-hooks"


class DotfilesWorktreeTest(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        base = Path(self.temp.name).resolve()
        self.main = base / "repos" / "dotfiles"
        self.root = base / "repos" / ".worktrees" / "dotfiles"
        self.marker = base / "post-merge-ran"
        (base / "gitconfig").write_text(
            f"[core]\n\thooksPath = {HOOKS}\n[user]\n\tname = T\n\temail = t@example.com\n")
        self.env = {k: v for k, v in os.environ.items()
                    if not k.startswith("GIT_") and k not in ("CLAUDE_CODE_SESSION_ID", "CODEX_THREAD_ID")}
        self.env.update(GIT_CONFIG_GLOBAL=str(base / "gitconfig"), GIT_CONFIG_NOSYSTEM="1",
                        DOTFILES_WORKTREE_MAIN=str(self.main), DOTFILES_WORKTREE_ROOT=str(self.root))
        self.main.mkdir(parents=True)
        self.git(self.main, "init", "-q", "-b", "master")
        for name in ("a.txt", "b.txt", "c.txt"):
            (self.main / name).write_text(f"{name}\n")
        self.git(self.main, "add", ".")
        self.git(self.main, "commit", "-q", "-m", "init")
        hook = self.main / ".git" / "hooks" / "post-merge"
        hook.write_text(f"#!/bin/sh\ngit rev-parse HEAD >> '{self.marker}'\n")
        hook.chmod(0o755)

    def tearDown(self) -> None:
        self.temp.cleanup()

    def git(self, directory: Path, *args: str) -> str:
        result = subprocess.run(["git", "-C", str(directory), *args], env=self.env, text=True, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result.stdout.strip()

    def helper(self, *args: str) -> subprocess.CompletedProcess:
        return subprocess.run([str(HELPER), *args], env=self.env, text=True, capture_output=True)

    def start(self, name: str = "task") -> Path:
        result = self.helper("start", name)
        self.assertEqual(result.returncode, 0, result.stderr)
        path = Path(result.stdout.strip().splitlines()[-1])
        self.assertEqual(path, self.root / name)
        return path

    def commit(self, directory: Path, name: str, text: str) -> str:
        (directory / name).write_text(text)
        self.git(directory, "add", name)
        self.git(directory, "commit", "-q", "-m", f"change {name}")
        return self.git(directory, "rev-parse", "HEAD")

    def test_start_creates_a_worktree_from_master_and_reuses_it(self) -> None:
        path = self.start()
        self.assertEqual(self.git(path, "symbolic-ref", "--short", "HEAD"), "task")
        self.assertEqual(self.git(path, "rev-parse", "HEAD"), self.git(self.main, "rev-parse", "master"))
        self.assertTrue((path / "a.txt").is_file())
        self.assertEqual(self.start(), path)

    def test_start_links_the_git_crypt_key_directory(self) -> None:
        (self.main / ".git" / "git-crypt" / "keys").mkdir(parents=True)
        path = self.start()
        link = Path(self.git(path, "rev-parse", "--absolute-git-dir")) / "git-crypt"
        self.assertEqual(os.readlink(link), "../../git-crypt")
        self.assertTrue((link / "keys").is_dir())

    def test_finish_lands_on_master_runs_the_hook_and_cleans_up(self) -> None:
        path = self.start()
        head = self.commit(path, "a.txt", "new a\n")
        (self.main / "b.txt").write_text("another session's edit\n")     # untouched by the branch
        (self.main / "untracked.txt").write_text("theirs\n")
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master"), head)
        self.assertEqual((self.main / "a.txt").read_text(), "new a\n")
        self.assertEqual((self.main / "b.txt").read_text(), "another session's edit\n")
        self.assertEqual((self.main / "untracked.txt").read_text(), "theirs\n")
        self.assertEqual(self.marker.read_text().split(), [head])
        self.assertFalse(path.exists())
        self.assertEqual(self.git(self.main, "branch", "--list", "task"), "")

    def test_finish_rebases_onto_a_master_that_moved(self) -> None:
        path = self.start()
        self.commit(path, "a.txt", "new a\n")
        moved = self.commit(self.main, "c.txt", "new c\n")
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master~1"), moved)
        self.assertEqual((self.main / "a.txt").read_text(), "new a\n")
        self.assertEqual(self.git(self.main, "rev-list", "--merges", "--count", "master"), "0")

    def test_finish_refuses_when_landing_would_touch_uncommitted_main_files(self) -> None:
        path = self.start()
        head = self.commit(path, "a.txt", "new a\n")
        before = self.git(self.main, "rev-parse", "master")
        (self.main / "a.txt").write_text("another session's edit\n")
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 1)
        self.assertIn("a.txt", result.stderr)
        self.assertIn("uncommitted changes in the main checkout", result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master"), before)
        self.assertEqual((self.main / "a.txt").read_text(), "another session's edit\n")
        self.assertEqual(self.git(path, "rev-parse", "HEAD"), head)
        self.assertFalse(self.marker.exists())

    def test_finish_refuses_on_conflict_and_aborts_the_rebase(self) -> None:
        path = self.start()
        head = self.commit(path, "a.txt", "mine\n")
        before = self.commit(self.main, "a.txt", "theirs\n")
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 1)
        self.assertIn("conflicts", result.stderr)
        self.assertIn("a.txt", result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master"), before)
        self.assertEqual(self.git(path, "rev-parse", "HEAD"), head)
        self.assertEqual(self.git(path, "status", "--porcelain"), "")
        self.assertTrue(path.exists())

    def test_finish_refuses_a_worktree_with_uncommitted_changes(self) -> None:
        path = self.start()
        self.commit(path, "a.txt", "new a\n")
        (path / "b.txt").write_text("not committed\n")
        before = self.git(self.main, "rev-parse", "master")
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 1)
        self.assertIn("uncommitted changes", result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master"), before)
        self.assertTrue(path.exists())

    def test_finish_with_nothing_to_land_just_cleans_up(self) -> None:
        path = self.start()
        result = self.helper("finish", "task")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("nothing", result.stderr)
        self.assertFalse(path.exists())

    def test_finish_without_a_worktree_and_bad_names(self) -> None:
        self.assertEqual(self.helper("finish", "absent").returncode, 1)
        for name in ("../x", "-x", "master", "a b", "x.lock"):
            self.assertEqual(self.helper("start", name).returncode, 2, name)
        self.assertEqual(self.helper("land", "x").returncode, 2)

    def test_start_refuses_a_foreign_directory(self) -> None:
        (self.root / "task").mkdir(parents=True)
        result = self.helper("start", "task")
        self.assertEqual(result.returncode, 1)
        self.assertIn("not a git worktree", result.stderr)


if __name__ == "__main__":
    unittest.main()
