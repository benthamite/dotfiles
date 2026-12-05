"""Tests for the documentation commit gates run from the global Git pre-commit
and commit-msg hooks."""

from __future__ import annotations

import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
HOOKS = ROOT / "claude" / "git-hooks"
EVIDENCE = ROOT / "claude" / "bin" / "elisp-evidence"


class AgentCommitGatesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        base = Path(self.temp.name).resolve()
        (base / "gitconfig").write_text(
            f"[core]\n\thooksPath = {HOOKS}\n[user]\n\tname = T\n\temail = t@example.com\n"
        )
        self.env = {k: v for k, v in os.environ.items()
                    if k not in ("CLAUDE_CODE_SESSION_ID", "CODEX_THREAD_ID") and not k.startswith("GIT_")}
        self.env.update(GIT_CONFIG_GLOBAL=str(base / "gitconfig"), GIT_CONFIG_NOSYSTEM="1",
                        AGENT_ELISP_EVIDENCE_DIR=str(base / "state"), CLAUDE_CODE_SESSION_ID="s",
                        AGENT_ELISP_EVIDENCE_CHECK_TEMP="1")
        self.repo = base / "repo"
        self.repo.mkdir()
        self.shell("git init -q && mkdir -p claude/hooks && echo a > claude/hooks/x.sh "
                   "&& echo a > claude/README.org && git add -A "
                   "&& CLAUDE_CODE_SESSION_ID= git commit -q -m init")

    def tearDown(self) -> None:
        self.temp.cleanup()

    def shell(self, command: str) -> subprocess.CompletedProcess:
        return subprocess.run(["bash", "-c", command], cwd=self.repo, env=self.env,
                              capture_output=True, text=True)

    def test_hook_change_without_readme_is_blocked(self) -> None:
        result = self.shell("echo b > claude/hooks/x.sh && git add -A && git commit -q -m change")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("claude/README.org", result.stderr)

    def test_chained_add_and_commit_with_readme_passes(self) -> None:
        result = self.shell("echo b > claude/hooks/x.sh && echo b > claude/README.org "
                            "&& git add claude && git commit -q -m 'change\n\nbody' && git log --oneline -1")
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_amend_is_judged_against_the_parent(self) -> None:
        first = self.shell("echo b > claude/hooks/x.sh && echo b > claude/README.org "
                           "&& git add -A && git commit -q -m change")
        self.assertEqual(first.returncode, 0, first.stderr)
        amend = self.shell("echo c > claude/hooks/x.sh && git commit -q -a --amend --no-edit")
        self.assertEqual(amend.returncode, 0, amend.stderr)

    def test_non_agent_commits_are_not_gated(self) -> None:
        result = self.shell("echo b > claude/hooks/x.sh && CLAUDE_CODE_SESSION_ID= git commit -q -am x")
        self.assertEqual(result.returncode, 0, result.stderr)


class DocDeclarationTest(unittest.TestCase):
    """A commit staging production Elisp without its manual passes only when
    its message declares `Docs-none: <reason>` with a real reason."""

    GOOD = "Docs-none: replaces obsolete when-let with when-let*"

    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.base = Path(self.temp.name).resolve()
        (self.base / "gitconfig").write_text(
            f"[core]\n\thooksPath = {HOOKS}\n[user]\n\tname = T\n\temail = t@example.com\n"
            "[init]\n\tdefaultBranch = master\n"
        )
        self.env = {k: v for k, v in os.environ.items()
                    if k not in ("CLAUDE_CODE_SESSION_ID", "CODEX_THREAD_ID") and not k.startswith("GIT_")}
        self.env.update(GIT_CONFIG_GLOBAL=str(self.base / "gitconfig"), GIT_CONFIG_NOSYSTEM="1",
                        AGENT_ELISP_EVIDENCE_DIR=str(self.base / "state"), CLAUDE_CODE_SESSION_ID="s",
                        AGENT_ELISP_EVIDENCE_CHECK_TEMP="1")
        self.repo = self.base / "repo"
        self.repo.mkdir()
        self.ok("git init -q && printf '#+title: Manual\\n' > README.org "
                "&& printf '(defun example () 1)\\n' > example.el && git add -A "
                "&& CLAUDE_CODE_SESSION_ID= git commit -q -m init")

    def tearDown(self) -> None:
        self.temp.cleanup()

    def shell(self, command: str, cwd: Path | None = None) -> subprocess.CompletedProcess:
        return subprocess.run(["bash", "-c", command], cwd=cwd or self.repo, env=self.env,
                              capture_output=True, text=True)

    def ok(self, command: str, cwd: Path | None = None) -> subprocess.CompletedProcess:
        result = self.shell(command, cwd)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return result

    def change(self, body: str = "(defun example () 2)\n", path: str = "example.el",
               cwd: Path | None = None) -> None:
        """Write and stage PATH, and record the test evidence its commit needs."""
        cwd = cwd or self.repo
        (cwd / path).parent.mkdir(parents=True, exist_ok=True)
        (cwd / path).write_text(body)
        self.ok(f"git add -- {path}", cwd)
        self.record_evidence(cwd, path)

    def record_evidence(self, cwd: Path, *paths: str) -> None:
        digest = self.ok(f"{EVIDENCE} snapshot --index .", cwd).stdout.strip()
        labels = " ".join(f"file:{path}" for path in paths)
        self.ok(f"{EVIDENCE} record-test --index . {labels} {digest}", cwd)

    def assert_blocked(self, result: subprocess.CompletedProcess, *fragments: str) -> None:
        self.assertNotEqual(result.returncode, 0, result.stdout)
        for fragment in fragments:
            self.assertIn(fragment, result.stderr)
        self.assertEqual(self.ok("git log --format=%s -1").stdout.strip(), "init")

    def test_no_declaration_blocks_with_both_options(self) -> None:
        self.change()
        self.assert_blocked(self.shell("git commit -q -m change"),
                            "the manual (README.org) is not", "update README.org",
                            "Docs-none: <reason>", "Never invent a documentation change")

    def test_good_reason_passes_and_is_in_the_log(self) -> None:
        self.change()
        self.ok(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertIn(self.GOOD, self.ok("git log --format=%B -1").stdout)

    def test_unacceptable_reasons_block(self) -> None:
        self.change()
        cases = {
            "Docs-none:": "it is empty",
            "Docs-none:   ": "it is empty",
            "Docs-none: <reason>": "it holds a placeholder",
            "Docs-none: ...": "it holds a placeholder",
            "Docs-none: TBD": "it is too short",
            "Docs-none: n/a": "it is too short",
            "Docs-none: refactor only": "it is too short",
            "Docs-none: no documented behaviour changed": "it only restates",
            "Docs-none: no doc update needed here": "it only restates",
            "Docs-none: none none none none none": "it only restates",
        }
        for line, problem in cases.items():
            with self.subTest(line=line):
                self.assert_blocked(self.shell(f"git commit -q -m change -m '{line}'"),
                                    "no acceptable", problem, "at least 3 words")

    def test_declaration_must_be_a_line_of_the_message(self) -> None:
        self.change()
        for body in (f"see {self.GOOD}", f"# {self.GOOD}", "Docs: none"):
            with self.subTest(body=body):
                self.assert_blocked(self.shell(f"git commit -q -m change -m '{body}'"),
                                    "Docs-none: <reason>")

    def test_message_from_file_and_heredoc(self) -> None:
        self.change()
        (self.base / "msg").write_text(f"change\n\nBody.\n\n{self.GOOD}\n")
        self.ok(f"git commit -q -F {self.base / 'msg'}")
        self.change("(defun example () 3)\n")
        self.ok(f"git commit -q -F - <<'EOF'\nchange again\n\n{self.GOOD}\nEOF")
        self.change("(defun example () 4)\n")
        self.ok(f"git commit -q -m \"$(cat <<'EOF'\nthird\n\n{self.GOOD}\nEOF\n)\"")
        self.assertEqual(self.ok("git rev-list --count HEAD").stdout.strip(), "4")

    def test_amend_keeps_or_needs_the_declaration(self) -> None:
        self.change()
        self.ok(f"git commit -q -m change -m '{self.GOOD}'")
        self.change("(defun example () 3)\n")
        self.ok("git commit -q --amend --no-edit")
        self.assertIn("() 3", self.ok("git show HEAD:example.el").stdout)
        # Rewording the declaration away is refused: the amended commit
        # still changes production Elisp without its manual.
        result = self.shell("git commit -q --amend -m reworded")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Docs-none: <reason>", result.stderr)
        self.assertIn(self.GOOD, self.ok("git log --format=%B -1").stdout)

    def test_amend_adding_elisp_to_an_undeclared_commit_blocks(self) -> None:
        self.ok("echo note > notes.txt && git add notes.txt && git commit -q -m notes")
        self.change()
        result = self.shell("git commit -q --amend --no-edit")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Docs-none: <reason>", result.stderr)

    def test_linked_worktree_and_dash_c(self) -> None:
        tree = self.base / "tree"
        self.ok(f"git worktree add -q {tree} -b topic")
        self.change(cwd=tree)
        blocked = self.shell("git commit -q -m change", tree)
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("Docs-none: <reason>", blocked.stderr)
        self.ok(f"git commit -q -m change -m '{self.GOOD}'", tree)
        self.change("(defun example () 5)\n")
        blocked = self.shell(f"git -C {self.repo} commit -q -m change", self.base)
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("Docs-none: <reason>", blocked.stderr)
        self.ok(f"git -C {self.repo} commit -q -m change -m '{self.GOOD}'", self.base)

    def test_explicit_path_commit_is_judged_by_its_own_files(self) -> None:
        self.change()
        self.ok("echo more >> README.org")
        self.assert_blocked(self.shell("git commit -q -m change example.el"), "Docs-none: <reason>")
        self.ok(f"git commit -q -m change -m '{self.GOOD}' example.el")

    def test_staged_manual_needs_no_declaration(self) -> None:
        self.change()
        self.ok("echo more >> README.org && git add README.org && git commit -q -m change")

    def test_declaration_does_not_waive_stale_texinfo(self) -> None:
        self.ok("printf '#+title: Manual\\n#+texinfo_filename: example.info\\n' > README.org "
                "&& echo one > README.texi && git add -A "
                "&& CLAUDE_CODE_SESSION_ID= git commit -q -m manual")
        self.change()
        self.ok("echo more >> README.org && git add README.org && echo two > README.texi")
        result = self.shell(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("generated Texinfo files have unstaged changes", result.stderr)

    def test_declaration_does_not_waive_skill_helper_documentation(self) -> None:
        helper = "claude/skills/demo/scripts/helper.el"
        self.change("(message \"helper\")\n", helper)
        result = self.shell(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("skill helper changes require", result.stderr)

    def test_other_gate_denials_mention_the_pending_manual_requirement(self) -> None:
        self.ok("mkdir -p claude/hooks && echo a > claude/hooks/x.sh && echo a > claude/README.org "
                "&& git add claude && CLAUDE_CODE_SESSION_ID= git commit -q -m config "
                "&& echo b > claude/hooks/x.sh && git add claude")
        self.change()
        result = self.shell(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("claude/README.org", result.stderr)
        self.assertIn("Also, unless the commit message already declares it", result.stderr)

    def test_abandoned_attempt_does_not_block_a_later_merge(self) -> None:
        self.change()
        self.assert_blocked(self.shell("git commit -q -m change"), "Docs-none: <reason>")
        # A record a dead git process left behind must not gate other commits.
        record = self.repo / ".git" / "agent-doc-declaration-pending.json"
        record.write_text('{"pid": "1", "started": "never", "reasons": ["stale"]}')
        self.ok("git stash -q && git checkout -q -b side && echo s > s.txt && git add s.txt "
                "&& git commit -q -m side && git checkout -q master && echo m > m.txt "
                "&& git add m.txt && git commit -q -m main && git merge -q --no-edit side")
        self.assertFalse(record.exists())

    def test_merge_and_cherry_pick_of_elisp_stay_ungated(self) -> None:
        self.ok("git checkout -q -b side")
        self.change()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m side && git checkout -q master "
                "&& echo m > m.txt && git add m.txt && git commit -q -m main")
        self.ok("git merge -q --no-edit side")
        self.ok("git checkout -q -b pick HEAD~1 && git cherry-pick side")
        self.assertNotIn("Docs-none", self.ok("git log --format=%B -1").stdout)

    def test_non_agent_commit_is_not_gated(self) -> None:
        self.change()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m change")

    def test_codex_session_is_gated_too(self) -> None:
        self.change()
        blocked = self.shell("CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change")
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("Docs-none: <reason>", blocked.stderr)
        self.ok(f"CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change -m '{self.GOOD}'")

    def test_unreadable_record_blocks(self) -> None:
        """A hook error must block rather than let the commit through."""
        result = self.shell("AGENT_GIT_PID= " + str(ROOT / "claude/bin/agent-commit-gates")
                            + " commit-msg /dev/null")
        self.assertEqual(result.returncode, 0)  # no record: nothing held
        (self.repo / ".git" / "agent-doc-declaration-pending.json").write_text("not json")
        result = self.shell(str(ROOT / "claude/bin/agent-commit-gates") + " commit-msg /dev/null")
        self.assertNotEqual(result.returncode, 0)


if __name__ == "__main__":
    unittest.main()
