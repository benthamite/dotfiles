"""agent_guard.policies.shared_checkout_git: whole-tree git commands are refused
in shared checkouts only, by what a command runs."""

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard.engine import CHAINS  # noqa: E402
from agent_guard.policies import shared_checkout_git  # noqa: E402


class SharedCheckoutGitTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        cls.home = os.path.realpath(cls.tmp.name)
        cls.shared, cls.scratch = f"{cls.home}/repos/proj", f"{cls.home}/scratch"
        cls.nested, cls.worktree = f"{cls.home}/repos/org/tool", f"{cls.home}/repos/.worktrees/proj/task"
        cls.env = {name: value for name, value in os.environ.items() if not name.startswith("GIT_")} | {"HOME": cls.home}
        for path in (cls.shared, cls.nested, cls.scratch):
            os.makedirs(path + "/sub dir")
            subprocess.run(["git", "init", "-q", path], check=True, env=cls.env)
        git = ["git", "-C", cls.shared, "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false"]
        subprocess.run([*git, "commit", "-q", "--allow-empty", "-m", "x"], check=True, env=cls.env)
        subprocess.run([*git, "worktree", "add", "-q", "-b", "task", cls.worktree], check=True, env=cls.env,
                       stderr=subprocess.DEVNULL)

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def forms(self, command, cwd=None):
        return [form for form, _ in shared_checkout_git.findings(command, cwd or self.shared, self.env, self.home)]

    def test_refused_forms(self):
        for command, form in {
            "git commit -a -m x": "git commit -a", "git commit -am 'x'": "git commit -a", "git commit --all -m x": "git commit --all",
            "git commit -qam x": "git commit -a", "git commit -m x -a": "git commit -a", "git commit --amend -a --no-edit": "git commit -a",
            "git add -A": "git add -A", "git add --all": "git add --all", "git add -u": "git add -u", "git add .": "git add .",
            "git add -vA": "git add -A", "git add -- .": "git add .", "git add -A .": "git add .", "git add :/": "git add :/",
            "git stash": "git stash", "git stash -u": "git stash", "git stash push -m x": "git stash push",
            "git stash push -- f": "git stash push", "git stash save x": "git stash save", "git stash pop": "git stash pop",
            "git stash apply": "git stash apply", "git stash drop": "git stash drop", "git stash clear": "git stash clear",
            "git pull --rebase --autostash": "git pull --autostash", "git rebase --autostash origin/master": "git rebase --autostash",
            "git -c rebase.autoStash=true pull --rebase": "git -c rebase.autoStash pull",
        }.items():
            with self.subTest(command=command):
                self.assertEqual(self.forms(command), [form])

    def test_allowed_forms(self):
        for command in (
            "git commit -m 'a'", "git commit -m -a", "git commit -F all.txt", "git commit -m x -- a.py", "git commit --amend",
            "git commit --author 'a <a@b>' -m x", "git commit -uall -m x", "git commit -Skey -m x", "git commit -C a",
            "git commit -a --dry-run", "git add a.py", "git add a.py docs/", "git add -A docs/a.md", "git add -u -- a.py",
            "git add -p a.py", "git add -n .", "git add -N a", "git add .gitignore", "git stash list", "git stash show -p",
            "git pull --rebase", "git rebase --no-autostash x", "git status", "git log --all", "git branch -a",
            "GIT_INDEX_FILE=/tmp/i git add -A", "git diff -- . > /tmp/x",
        ):
            with self.subTest(command=command):
                self.assertEqual(self.forms(command), [])

    def test_only_shared_checkouts(self):
        for cwd, refused in ((self.shared, True), (self.shared + "/sub dir", True), (self.nested, True),
                             (self.worktree, False), (self.scratch, False), (self.home, False), (self.home + "/repos", False)):
            with self.subTest(cwd=cwd):
                self.assertEqual(bool(self.forms("git add -A", cwd)), refused)

    def test_directory_of_the_command(self):
        for command in (f"cd {self.shared} && git add -A", "cd ~/repos/proj && git add -A", f"git -C {self.shared} add -A",
                        'cd "$HOME/repos/proj" && git stash', f"R={self.shared}; git -C \"$R\" stash", "git -C ~/repos/proj stash",
                        f"cd '{self.shared}/sub dir' && git add .", f"cd {self.shared}; true; git commit -am x"):
            with self.subTest(command=command):
                self.assertTrue(self.forms(command, self.scratch))
        for command in (f"cd {self.scratch} && git add -A", f"git -C {self.scratch} stash", f"D={self.scratch}; cd $D && git add .",
                        "D=$(mktemp -d); cd $D && git init && git add -A", "cd $UNKNOWN_VARIABLE && git add -A",
                        "mkdir ~/repos/new && cd ~/repos/new && git init && git add -A", f"cd {self.worktree} && git add -A"):
            with self.subTest(command=command):
                self.assertEqual(self.forms(command), [])
        self.assertTrue(self.forms('cd "$(git rev-parse --show-toplevel)" && git add -A'))

    def test_a_subshell_keeps_its_directory_change(self):
        self.assertTrue(self.forms(f"(cd {self.scratch} && git init); git add -A"))
        self.assertEqual(self.forms(f"(cd {self.scratch} && git add -A); git status"), [])
        self.assertEqual(self.forms(f"(cd {self.scratch} && (git stash; cd /) && git add -A)"), [])

    def test_judged_by_what_runs(self):
        for command in ("sh -c 'git add -A'", 'eval "git stash"', "true && (git add -A)", "if true; then git stash; fi",
                        "for f in a; do git add -A; done", "echo $(git stash)", "git status; git add -A && git commit -m x",
                        "command git stash", "git add -A 2>/dev/null | cat", "bash <<'EOF'\ngit stash\nEOF",
                        "git commit -am \"$(cat <<'EOF'\nmessage\nEOF\n)\"", "timeout 5 git stash"):
            with self.subTest(command=command):
                self.assertTrue(self.forms(command))
        for command in ("echo 'git add -A'", "grep -rn 'git stash' docs", "git commit -m 'Deny git add -A and git stash'",
                        "cat > notes.md <<'EOF'\ngit add -A\ngit stash\nEOF", "# git stash\nls", "rg 'git commit -a' .",
                        "git commit -F - <<'EOF'\ngit add -A\nEOF", "printf 'git stash' | kill-ring-put", "git help stash",
                        "git log --grep 'git add .'"):
            with self.subTest(command=command):
                self.assertEqual(self.forms(command), [])

    def test_both_runtimes(self):
        nested = 'const r = await tools.exec_command({cmd: "git add -A", workdir: "%s"}); text(r.output);'
        for runtime, tool, tool_input, refused in (
            ("claude", "Bash", {"command": "git add -A"}, True), ("claude", "Bash", {"command": "git add a.py"}, False),
            ("codex", "exec_command", {"cmd": "git stash"}, True),
            ("codex", "exec_command", {"cmd": "git stash", "workdir": self.scratch}, False),
            ("codex", "functions.exec", {"input": nested % self.shared}, True),
            ("codex", "functions.exec", {"input": nested % self.scratch}, False),
        ):
            with self.subTest(runtime=runtime, tool_input=tool_input):
                result = run_engine(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": self.shared},
                                    cwd=self.shared, env=self.env)
                self.assertEqual(result.returncode, 0, result.stderr)
                reason = (result.decision() or {}).get("permissionDecisionReason", "")
                self.assertEqual("acts on every session's uncommitted changes" in reason, refused, reason)
                if refused:
                    self.assertIn("bin/commit-own", reason)

    def test_registered_for_both_shells(self):
        for runtime, chain in CHAINS.items():
            self.assertIn(shared_checkout_git, chain[0][1], runtime)


if __name__ == "__main__":
    unittest.main()
