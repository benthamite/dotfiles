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


class NoVerifyTests(AuditCase):
    """`git commit --no-verify` skips the commit gates, in any repository."""

    def test_commit_that_skips_the_hooks(self):
        self.check(r"skips the commit gates", cwd="/",
            allowed=["git commit -m x", "git commit -m 'explain -n and --no-verify'", 'git commit -m "x -n y" a.py',
                     "git commit -m -n", "git commit -mn", "git commit --message --no-verify", "git commit -F -n",
                     "git commit --no-verify --dry-run", "git commit --no-verify --verify -m x", "git commit -m x -- -n",
                     # -n means something else to other subcommands, and other programs.
                     "git log -n 5", "git log --grep commit -n 5", "git add -n a.py", "git show -n 1 commit",
                     "git push --no-verify --dry-run", "echo git commit --no-verify", "grep -n 'git commit -n' notes.txt"],
            denied=["git commit --no-verify -m x", "git commit -n -m x", "git commit -nm x", "git commit -m x -n",
                    "git commit -qn -m x", "git commit --no-verif -m x", "git commit --amend --no-edit -n",
                    "git -C /private/tmp commit -n -m x", "git -c user.name=x commit --no-verify -m x",
                    "cd /private/tmp && git commit -m 'x' --no-verify", "true; git commit -n -m x 2>&1 | tail -3",
                    "sh -c 'git commit -n -m x'"])


class WholeTreeDiscardTests(AuditCase):
    """`git restore .` and `git checkout .` discard every session's edits, as `git checkout -- .` does."""

    def test_whole_tree_restore_and_checkout(self):
        self.check(r"git (restore|checkout) (-- )?(\.|\./|:/) detected", cwd="/",
            allowed=["git restore a.py", "git restore --source=HEAD --worktree -- a.py", "git restore --staged .",
                     "git restore -S :/", "git restore ./a.py", "git restore .gitignore", "git checkout -- a.py",
                     "git checkout -- .gitignore", "git checkout HEAD -- docs/a.md", "git checkout main",
                     "git checkout -b fix", "git checkout ./a.py", "git diff -- .", "git status .",
                     "git commit -m 'never run git restore .'"],
            denied=["git restore .", "git restore :/", "git restore ./", "git restore --worktree .", "git restore -W .",
                    "git restore --source=HEAD --worktree .", "git restore --source=HEAD --staged --worktree .",
                    "git restore -SW .", "git restore -s HEAD~1 -- .", "git checkout .", "git checkout HEAD -- .",
                    "git checkout -- .", "git checkout -f :/", "git -C /private/tmp restore .", "(git checkout .)",
                    "git add a.py && git restore . 2>&1 | tail -2"])


class NestedCodexCommandTests(AuditCase):
    """Found while testing the rule below: a Codex functions.exec program quotes
    its commands, so the destructive rules, which blank quoted text, saw none."""

    def test_destructive_rules_read_commands_nested_in_functions_exec(self):
        self.check(r"^BLOCKED: .* detected\.", cwd="/", tools=(("codex", "functions.exec"),),
            allowed=["git status", "git commit -m 'never git reset --hard'"],
            denied=["git reset --hard", "git clean -fd", "git branch -D x", "git checkout -- .",
                    "rm -" + "rf build"])


def heredoc(body: str, before: str = "") -> str:
    return f"{before}python3 - <<'E'\n{body}\nE"


class InterpreterAndDiscoveryTests(AuditCase):
    """Text that only names a guarded program, in Python heredocs and `command -v`."""

    def test_command_v_takes_several_names(self):
        self.check(r"1Password", cwd="/",
            allowed=["command -v op-automations op-desktop", "command -v jq op-automations",
                     "command -v op-automations op-desktop >/dev/null && echo ok",
                     "for c in a b; do command -v $c; done"],
            # `which` and `type` print the body of a shell function, so they stay refused.
            denied=["which op-automations", "type op-desktop", "command -v op-automations | xargs -I{} {} read op://a/b/c",
                    "$(command -v op-automations) read op://a/b/c", "command -v $X op-automations",
                    "command -v jq; op-automations read op://a/b/c"])

    def test_python_heredoc_may_read_the_brokers_source(self):
        read = "from pathlib import Path\nprint(len(Path('bin/op-automations').read_text()))"
        self.check(r"1Password",
            allowed=[heredoc(read), heredoc(read, "cd /private/tmp && ")],
            # Its cache directory holds secrets, and a program that can start a process may run the broker.
            denied=[heredoc("from pathlib import Path\nprint(Path('/HOME/.local/state/op-automations/cache/x').read_text())"
                            "  # op-automations"),
                    heredoc("import subprocess\nprint(subprocess.run(['op-automations', 'read', 'op://a/b/c']))"),
                    # Code is edited with the Edit tool; only documents may be written.
                    heredoc("from pathlib import Path\np = Path('bin/op-automations')\np.write_text(p.read_text())")])

    def test_shapes_the_audit_reported_that_already_pass(self):
        """Denied in older transcripts; allowed since the 7 December changes. Kept so they stay allowed."""
        self.check(r"BLOCKED", cwd="/private/tmp",
            allowed=[heredoc("ps=[]\nd={}\nfor k,(fr,ps) in d.items():\n    print(k, fr, ps)"),
                     heredoc("import re\nprint(re.findall(r'git push[^\\n]*', open('log.txt').read()))"),
                     heredoc("print(1)", "cd /private/tmp && "),
                     "cd $S && ls && git status"],
            denied=[heredoc("import subprocess\nprint(subprocess.run(['ps', 'aux']))"),
                    "bash <<'E'\ngit push https://github.com/someone/else HEAD\nE",
                    "pbpaste | head -c 20", "security find-generic-password -w -s x"])


class ProcessListingTests(AuditCase):
    """`ps` with safe columns may take its process IDs from a plain pgrep."""

    def test_ps_of_the_processes_a_pgrep_finds(self):
        self.check(r"Process arguments and environments can contain credentials", cwd="/",
            allowed=["ps -o pid,comm -p $(pgrep -x Emacs)", 'ps -o pid=,ppid= -p "$(pgrep -f \'[w]orker.py\')"',
                     "ps -o pid,etime -p $(pgrep -n -x Emacs)", 'ps -o pid=,ppid= -p "$q"', "ps -o pid=,ppid= -p 123"],
            denied=["ps aux", "ps -ef", "ps -o command", "ps -axo pid,command", "ps -o pid,args= -p 1", "pgrep -fl emacs",
                    "pgrep -a emacs",
                    # The substitution must be one pgrep that prints process IDs and nothing else.
                    "ps -o pid,comm -p $(pgrep -l Emacs)", "ps -o pid,comm -p $(pgrep -d ' -o command ' Emacs)",
                    "ps -o pid,comm -p $(pgrep -x Emacs; echo -o command)", "ps -o pid,comm -p $(cat pids.txt)",
                    'ps -o pid,comm -p $(pgrep -x "$NAME")', "ps -o pid,comm $(pgrep -x Emacs)",
                    "ps -o pid,args -p $(pgrep -x Emacs)", "ps -p $(pgrep -x Emacs)",
                    # Unquoted, a variable could split into further options (decided 7 December).
                    "ps -o pid=,ppid= -p $q"])


if __name__ == "__main__":
    unittest.main()
