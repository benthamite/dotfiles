"""Tests for the documentation and exposure commit gates run from the global
Git pre-commit and commit-msg hooks."""

from __future__ import annotations

from importlib.machinery import SourceFileLoader
from importlib.util import module_from_spec, spec_from_loader
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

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


class GateFixture(unittest.TestCase):
    """A repository under the production global hook directory, committed to
    from an agent session, with one production Elisp file and its manual."""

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


class DocDeclarationTest(GateFixture):
    """A commit staging production Elisp without its manual passes only when
    its message declares `Docs-none: <reason>` with a real reason."""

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

    RECORD = "agent-doc-declaration-pending.json"
    GATES = str(ROOT / "claude/bin/agent-commit-gates")

    def commit_msg_alone(self, message: str = "change\n") -> subprocess.CompletedProcess:
        """Run the commit-msg check as git would, without a pre-commit before it."""
        (self.base / "msg").write_text(message)
        return self.shell(f"{self.GATES} commit-msg {self.base / 'msg'}")

    def test_missing_record_blocks_an_ordinary_commit(self) -> None:
        """Without pre-commit's record, "nothing held" cannot be told from
        "the held denial was lost", so the commit is refused."""
        self.change()
        result = self.commit_msg_alone(f"change\n\n{self.GOOD}\n")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("record for this commit attempt is missing", result.stderr)
        self.assertIn("Run the same commit again", result.stderr)

    def test_unreadable_record_blocks(self) -> None:
        for content in ("not json", "[]", '{"attempt": "x"}', '{"attempt": "x", "reasons": "no"}'):
            with self.subTest(content=content):
                (self.repo / ".git" / self.RECORD).write_text(content)
                result = self.commit_msg_alone()
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("is unreadable", result.stderr)
                self.assertFalse((self.repo / ".git" / self.RECORD).exists())

    def test_record_of_a_different_attempt_does_not_apply(self) -> None:
        """A record saying "nothing held" for other content must not clear this commit."""
        self.ok("echo note > notes.txt && git add notes.txt")
        self.ok(f"{self.GATES}")  # pre-commit: nothing held for this index
        record = self.repo / ".git" / self.RECORD
        self.assertEqual(json.loads(record.read_text())["reasons"], [])
        self.change()  # the index now holds production Elisp too
        result = self.commit_msg_alone()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("belongs to a different attempt", result.stderr)
        # Nor does a record for the same index on another HEAD.
        self.ok(f"{self.GATES}")
        held = json.loads(record.read_text())
        self.assertEqual(len(held["reasons"]), 1)
        record.write_text(json.dumps({**held, "attempt": held["attempt"].split(":")[0] + ":0000"}))
        self.assertIn("belongs to a different attempt", self.commit_msg_alone().stderr)

    def test_record_is_consumed_by_its_commit(self) -> None:
        self.change()
        self.ok(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertFalse((self.repo / ".git" / self.RECORD).exists())

    def test_record_of_an_aborted_commit_does_not_touch_later_commits(self) -> None:
        """An attempt the evidence check aborts after the gates ran leaves a
        record; it must neither block a later merge nor waive a later commit."""
        self.ok("git checkout -q -b side && echo s > s.txt && git add s.txt && git commit -q -m side "
                "&& git checkout -q master && echo m > m.txt && git add m.txt && git commit -q -m main")
        (self.repo / "example.el").write_text("(defun example () 2)\n")
        self.ok("git add example.el")
        aborted = self.shell(f"git commit -q -m change -m '{self.GOOD}'")
        self.assertNotEqual(aborted.returncode, 0)
        self.assertIn("Elisp evidence", aborted.stderr)
        record = self.repo / ".git" / self.RECORD
        self.assertEqual(len(json.loads(record.read_text())["reasons"]), 1)
        self.ok("git stash -q && git merge -q --no-edit side")
        self.assertEqual(self.ok("git rev-list --count --merges HEAD").stdout.strip(), "1")
        self.assertFalse(record.exists())
        record.write_text('{"attempt": "stale:stale", "reasons": []}')
        self.change()
        blocked = self.shell("git commit -q -m change")
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("Docs-none: <reason>", blocked.stderr)

    def test_merge_cherry_pick_rebase_and_revert_of_elisp_stay_ungated(self) -> None:
        self.ok("git checkout -q -b side")
        self.change()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m side && git checkout -q master "
                "&& echo m > m.txt && git add m.txt && git commit -q -m main")
        self.ok("git merge -q --no-edit side")
        self.ok("git checkout -q -b pick HEAD~1 && git cherry-pick side")
        self.assertNotIn("Docs-none", self.ok("git log --format=%B -1").stdout)
        self.ok("git revert --no-edit HEAD")
        self.assertIn("() 1", self.ok("git show HEAD:example.el").stdout)
        self.ok("git checkout -q side && git rebase -q master~1")
        self.assertIn("() 2", self.ok("git show HEAD:example.el").stdout)
        # A reword runs pre-commit and commit-msg inside the rebase.
        self.ok("GIT_SEQUENCE_EDITOR=\"sed -i.bak 's/^pick/reword/'\" GIT_EDITOR=true "
                "git rebase -q -i HEAD~1")
        self.assertEqual(self.ok("git status --porcelain --untracked-files=no").stdout, "")

    def test_merge_without_any_record_passes(self) -> None:
        self.ok("git checkout -q -b side && echo s > s.txt && git add s.txt && git commit -q -m side "
                "&& git checkout -q master && echo m > m.txt && git add m.txt && git commit -q -m main")
        self.assertFalse((self.repo / ".git" / self.RECORD).exists())
        self.ok("git merge -q --no-edit side")
        self.assertEqual(self.ok("git rev-list --count --merges HEAD").stdout.strip(), "1")

    def test_non_agent_commit_is_not_gated(self) -> None:
        self.change()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m change")

    def test_codex_session_is_gated_too(self) -> None:
        self.change()
        blocked = self.shell("CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change")
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("Docs-none: <reason>", blocked.stderr)
        self.ok(f"CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change -m '{self.GOOD}'")


class ExposureGateTest(GateFixture):
    """In the dotfiles repository, an agent commit that changes an
    exposure-bearing path passes only when its message carries an `Exposure:`
    line in one of the two accepted forms.  The fixture repository stands in
    for dotfiles through AGENT_EXPOSURE_GATE_ALSO, which can only add one."""

    NONE = "Exposure: none: rewords a denial message, no rule changes"
    REAL = "Exposure: the mail job can now read the calendar token"
    FORMS = ("Exposure: none: <reason>", "Exposure: <what can now reach what>")
    COMMIT_OWN = str(ROOT / "bin" / "commit-own")
    GATES = str(ROOT / "claude/bin/agent-commit-gates")
    RECORD = "agent-doc-declaration-pending.json"

    def setUp(self) -> None:
        super().setUp()
        self.env["AGENT_EXPOSURE_GATE_ALSO"] = str(self.repo)
        self.seed(self.repo)

    def seed(self, repo: Path) -> None:
        """Commit a gated startup file, a gated rule file and three ungated
        files, one of them an ordinary command."""
        self.ok("mkdir -p bin shell codex/rules docs && echo a > shell/.zshenv "
                "&& echo a > codex/rules/default.rules && echo a > bin/tool "
                "&& echo a > docs/plan.md && echo a > notes.txt && git add -A "
                "&& CLAUDE_CODE_SESSION_ID= git commit -q -m init", repo)

    def edit(self, path: str = "shell/.zshenv", body: str = "b\n", cwd: Path | None = None) -> None:
        """Write and stage PATH."""
        cwd = cwd or self.repo
        (cwd / path).parent.mkdir(parents=True, exist_ok=True)
        (cwd / path).write_text(body)
        self.ok(f"git add -- {path}", cwd)

    def commits(self, cwd: Path | None = None) -> int:
        return int(self.ok("git rev-list --count HEAD", cwd).stdout)

    def test_gated_path_without_the_line_blocks_and_says_what_is_wanted(self) -> None:
        self.edit()
        self.assert_blocked(
            self.shell("git commit -q -m change"),
            "changes exposure-bearing paths of the dotfiles repository (shell/.zshenv)",
            "it has no 'Exposure:' line", "Nothing was committed", *self.FORMS,
            "Example: 'Exposure: none: rewords a denial message, no rule changes'",
            "Example: 'Exposure: every application can now read the Keychain item",
            "The line is a statement, not a formality",
            "what a program, an agent, a background job, another machine or a reader",
            "A real exposure also needs a row in the security profile, written in this session",
            "~/repos/notes/mac-hardening/security-profile.md", "this gate does not check it",
            "claude/git-hooks/lib/exposure-paths")

    def test_both_forms_pass_and_stay_in_the_log(self) -> None:
        for body, line in enumerate((self.NONE, self.REAL)):
            with self.subTest(line=line):
                self.edit(body=f"{body}\n")
                self.ok(f"git commit -q -m change -m '{line}'")
                self.assertIn(line, self.ok("git log --format=%B -1").stdout)
        self.assertEqual(self.commits(), 4)

    def test_malformed_lines_block(self) -> None:
        self.edit()
        cases = {
            "Exposure:": "it is empty",
            "Exposure:   ": "it is empty",
            "Exposure: none": "it says 'none' without a colon and a reason",
            "Exposure: none - renames a local variable": "it says 'none' without a colon and a reason",
            "Exposure: none:": "the reason after 'none:' is not acceptable: it is empty",
            "Exposure: none: <reason>": "the reason after 'none:' is not acceptable: it holds a placeholder",
            "Exposure: none: n/a": "the reason after 'none:' is not acceptable: it is too short",
            "Exposure: none: refactor only": "the reason after 'none:' is not acceptable: it is too short",
            "Exposure: none: nothing new is reachable": "it only restates that nothing new can be reached",
            "Exposure: none: no exposure changes here": "it only restates that nothing new can be reached",
            "Exposure: <what can now reach what>": "it holds a placeholder",
            "Exposure: ...": "it holds a placeholder",
            "Exposure: TBD": "it is too short to say what can reach what",
            "Exposure: the job": "it is too short to say what can reach what",
        }
        for line, problem in cases.items():
            with self.subTest(line=line):
                self.assert_blocked(self.shell(f"git commit -q -m change -m \"{line}\""),
                                    "'Exposure:' line is not acceptable", problem,
                                    "Nothing was committed", *self.FORMS, "security-profile.md")

    def test_line_must_be_a_line_of_the_message(self) -> None:
        self.edit()
        for body in (f"see {self.NONE}", f"# {self.NONE}", "Exposures: none: rewords a message"):
            with self.subTest(body=body):
                self.assert_blocked(self.shell(f"git commit -q -m change -m '{body}'"),
                                    "it has no 'Exposure:' line")

    def test_several_lines_must_all_be_well_formed_and_agree(self) -> None:
        self.edit()
        second = "Exposure: the mail job can now also send as the work account"
        self.assert_blocked(self.shell(f"git commit -q -m change -m '{self.REAL}' -m 'Exposure: none'"),
                            "it says 'none' without a colon and a reason")
        self.assert_blocked(self.shell(f"git commit -q -m change -m '{self.NONE}' -m '{self.REAL}'"),
                            "one line says 'none' and another names an exposure")
        self.ok(f"git commit -q -m change -m '{self.REAL}' -m '{second}'")

    def test_message_from_a_file(self) -> None:
        self.edit()
        (self.base / "msg").write_text(f"change\n\nBody.\n\n{self.NONE}\n")
        self.ok(f"git commit -q -F {self.base / 'msg'}")
        self.assertEqual(self.commits(), 3)

    def test_amend_keeps_or_needs_the_line(self) -> None:
        self.edit()
        self.ok(f"git commit -q -m change -m '{self.NONE}'")
        self.edit(body="c\n")
        self.ok("git commit -q --amend --no-edit")
        self.assertEqual(self.ok("git show HEAD:shell/.zshenv").stdout, "c\n")
        # Rewording the line away is refused: the amended commit as a whole
        # still changes a gated path.
        result = self.shell("git commit -q --amend -m reworded")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("it has no 'Exposure:' line", result.stderr)
        self.assertIn(self.NONE, self.ok("git log --format=%B -1").stdout)
        # So is an amendment that touches only an ungated file.
        self.edit("notes.txt")
        result = self.shell("git commit -q --amend -m reworded")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("(shell/.zshenv)", result.stderr)
        self.ok(f"git commit -q --amend -m reworded -m '{self.REAL}'")
        self.assertEqual(self.commits(), 3)

    def test_amend_adding_a_gated_path_to_an_undeclared_commit_blocks(self) -> None:
        self.edit("notes.txt")
        self.ok("git commit -q -m notes")
        self.edit()
        result = self.shell("git commit -q --amend --no-edit")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("it has no 'Exposure:' line", result.stderr)
        self.assertNotIn("shell/.zshenv", self.ok("git show --name-only --format= HEAD").stdout)
        self.ok(f"git commit -q --amend -m notes -m '{self.NONE}'")

    def test_amend_is_judged_against_its_own_parent_only(self) -> None:
        """A gated change in the commit below the amended one asks nothing of it."""
        self.edit()
        self.ok(f"git commit -q -m change -m '{self.NONE}'")
        self.edit("notes.txt")
        self.ok("git commit -q -m notes")
        self.edit("notes.txt", "c\n")
        self.ok("git commit -q --amend --no-edit")
        self.assertEqual(self.commits(), 4)

    def test_linked_worktree_and_dash_c(self) -> None:
        tree = self.base / "tree"
        self.ok(f"git worktree add -q {tree} -b topic")
        self.edit(cwd=tree)
        blocked = self.shell("git commit -q -m change", tree)
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("it has no 'Exposure:' line", blocked.stderr)
        self.assertEqual(self.commits(tree), 2)
        self.ok(f"git commit -q -m change -m '{self.NONE}'", tree)
        self.edit(cwd=tree, path="notes.txt")
        self.ok("git commit -q -m notes", tree)
        self.edit("codex/rules/default.rules")
        blocked = self.shell(f"git -C {self.repo} commit -q -m change", self.base)
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("(codex/rules/default.rules)", blocked.stderr)
        self.ok(f"git -C {self.repo} commit -q -m change -m '{self.REAL}'", self.base)

    def test_commit_own(self) -> None:
        (self.repo / "shell/.zshenv").write_text("b\n")
        blocked = self.shell(f"{self.COMMIT_OWN} commit -m change shell/.zshenv")
        self.assertNotEqual(blocked.returncode, 0, blocked.stdout)
        self.assertIn("it has no 'Exposure:' line", blocked.stderr)
        self.assertIn("(shell/.zshenv)", blocked.stderr)
        self.assertEqual(self.commits(), 2)
        malformed = self.shell(f"{self.COMMIT_OWN} commit -m change -m 'Exposure: none' shell/.zshenv")
        self.assertNotEqual(malformed.returncode, 0, malformed.stdout)
        self.assertIn("it says 'none' without a colon and a reason", malformed.stderr)
        self.ok(f"{self.COMMIT_OWN} commit -m change -m '{self.NONE}' shell/.zshenv")
        self.assertIn(self.NONE, self.ok("git log --format=%B -1").stdout)
        # An amend is judged as the whole amended commit, here too.
        (self.repo / "notes.txt").write_text("b\n")
        blocked = self.shell(f"{self.COMMIT_OWN} commit --amend -m change notes.txt")
        self.assertNotEqual(blocked.returncode, 0, blocked.stdout)
        self.assertIn("(shell/.zshenv)", blocked.stderr)
        self.ok(f"{self.COMMIT_OWN} commit --amend -m change -m '{self.REAL}' notes.txt")
        self.assertEqual(self.commits(), 3)
        # Another session's staged gated file is not part of this commit.
        self.edit("codex/rules/default.rules")
        (self.repo / "notes.txt").write_text("c\n")
        self.ok(f"{self.COMMIT_OWN} commit -m notes notes.txt")
        self.assertEqual(self.ok("git show --name-only --format= HEAD").stdout.strip(), "notes.txt")

    def test_another_repository_is_not_gated(self) -> None:
        other = self.base / "other"
        other.mkdir()
        self.ok("git init -q", other)
        self.seed(other)
        self.edit(cwd=other)
        self.ok("git commit -q -m change", other)
        self.assertEqual(self.commits(other), 2)
        # The same change in the gated repository is refused.
        self.edit()
        self.assert_blocked(self.shell("git commit -q -m change"), "it has no 'Exposure:' line")

    def test_only_dotfiles_is_gated_without_the_test_variable(self) -> None:
        del self.env["AGENT_EXPOSURE_GATE_ALSO"]
        self.edit()
        self.ok("git commit -q -m change")

    def test_non_agent_commit_is_not_gated(self) -> None:
        self.edit()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m change")

    def test_codex_session_is_gated_too(self) -> None:
        self.edit()
        blocked = self.shell("CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change")
        self.assertNotEqual(blocked.returncode, 0)
        self.assertIn("it has no 'Exposure:' line", blocked.stderr)
        self.ok(f"CLAUDE_CODE_SESSION_ID= CODEX_THREAD_ID=t git commit -q -m change -m '{self.NONE}'")

    def test_commit_touching_only_ungated_paths_needs_no_line(self) -> None:
        for path in ("notes.txt", "docs/plan.md", "bin/tool", "shell/README.org", "tests/test_tool.py"):
            self.edit(path)
        self.ok("git commit -q -m change")
        self.assertEqual(self.ok("git status --porcelain").stdout, "")

    def test_moving_deleting_or_making_executable_is_a_change(self) -> None:
        for command in ("git mv shell/.zshenv notes-moved", "git rm -q shell/.zshenv",
                        "git update-index --chmod=+x shell/.zshenv"):
            with self.subTest(command=command):
                self.ok(command)
                self.assert_blocked(self.shell("git commit -q -m change"), "(shell/.zshenv)")
                self.ok("git reset -q --hard")

    def test_both_message_requirements_are_reported_together(self) -> None:
        self.edit()
        self.change()
        self.assert_blocked(self.shell("git commit -q -m change"),
                            "Docs-none: <reason>", "it has no 'Exposure:' line")
        result = self.shell(f"git commit -q -m change -m '{self.GOOD}'")
        self.assert_blocked(result, "it has no 'Exposure:' line")
        self.assertNotIn("Docs-none: <reason>", result.stderr)
        result = self.shell(f"git commit -q -m change -m '{self.NONE}'")
        self.assert_blocked(result, "Docs-none: <reason>")
        self.assertNotIn("Exposure:", result.stderr)
        self.ok(f"git commit -q -m change -m '{self.GOOD}' -m '{self.NONE}'")

    def test_other_gate_denials_mention_the_pending_line(self) -> None:
        self.ok("mkdir -p claude/hooks && echo a > claude/hooks/x.sh && echo a > claude/README.org "
                "&& git add claude && CLAUDE_CODE_SESSION_ID= git commit -q -m init")
        self.edit("claude/hooks/x.sh")
        self.assert_blocked(self.shell(f"git commit -q -m change -m '{self.NONE}'"),
                            "without updating claude/README.org",
                            "Also, unless the commit message already carries it",
                            "(claude/hooks/x.sh)", *self.FORMS)
        self.edit("claude/README.org")
        self.ok(f"git commit -q -m change -m '{self.NONE}'")

    def test_record_lists_the_gated_paths_and_must_hold_them(self) -> None:
        self.edit()
        self.edit("codex/rules/default.rules")
        self.edit("notes.txt")
        self.ok(self.GATES)  # pre-commit
        record = self.repo / ".git" / self.RECORD
        held = json.loads(record.read_text())
        self.assertEqual(held["exposure"], ["codex/rules/default.rules", "shell/.zshenv"])
        # A record without the list is unreadable, not "nothing gated".
        for exposure in ({}, {"exposure": "shell/.zshenv"}, {"exposure": [1]}):
            with self.subTest(exposure=exposure):
                record.write_text(json.dumps({"attempt": held["attempt"], "reasons": [], **exposure}))
                (self.base / "msg").write_text("change\n")
                result = self.shell(f"{self.GATES} commit-msg {self.base / 'msg'}")
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("is unreadable", result.stderr)

    def test_merge_cherry_pick_and_rebase_of_a_gated_change_stay_ungated(self) -> None:
        """Their commits were written, and judged, when they were made."""
        self.ok("git checkout -q -b side")
        self.edit()
        self.ok("CLAUDE_CODE_SESSION_ID= git commit -q -m side && git checkout -q master "
                "&& echo m > m.txt && git add m.txt && git commit -q -m main")
        self.ok("git merge -q --no-edit side")
        self.assertEqual(self.ok("git rev-list --count --merges HEAD").stdout.strip(), "1")
        self.ok("git checkout -q -b pick HEAD~1 && git cherry-pick side")
        self.assertNotIn("Exposure", self.ok("git log --format=%B -1").stdout)
        self.ok("git checkout -q side && git rebase -q master~1")
        self.ok("GIT_SEQUENCE_EDITOR=\"sed -i.bak 's/^pick/reword/'\" GIT_EDITOR=true "
                "git rebase -q -i HEAD~1")
        self.assertEqual(self.ok("git show HEAD:shell/.zshenv").stdout, "b\n")


def load_gates():
    """Import claude/bin/agent-commit-gates, which has no .py suffix."""
    path = ROOT / "claude/bin/agent-commit-gates"
    loader = SourceFileLoader("agent_commit_gates", str(path))
    spec = spec_from_loader(loader.name, loader)
    module = module_from_spec(spec)
    previous, sys.dont_write_bytecode = sys.dont_write_bytecode, True
    try:
        loader.exec_module(module)
    finally:
        sys.dont_write_bytecode = previous
    return module


class ExposurePathListTest(unittest.TestCase):
    """The one list of exposure-bearing paths, claude/git-hooks/lib/exposure-paths,
    read as the gate reads it and matched by git itself."""

    LIST = ROOT / "claude/git-hooks/lib/exposure-paths"
    # Sample paths, grouped as the list is; add one when adding a pattern.  UNGATED
    # holds what the list leaves to the daily watch, so a pattern that grows to
    # take one of them in fails here.
    GATED = (
        # The agent guard and what it reads.
        "lib/python/agent_guard/policies/secret_leak.py",
        "lib/python/agent_guard/core.py",
        "lib/python/retired_secrets_cli.py",
        "lib/python/credential_pages.py",
        "lib/python/redact_numeric_credentials.py",
        "agents/credential-pages.txt",
        "agents/epoch-writer-missing.txt",
        "agents/github-write-allowlist.txt",
        "agents/github-operation-authorizations.json",
        # Permission and rule files.
        "codex/rules/default.rules",
        "codex/config.toml",
        "claude/auto-mode.json",
        "emacs/agent-accounts.json",
        "aider/.aider.conf.yml",
        ".aider.conf.yml",
        # Hooks.
        "claude/hooks/agent-guard.sh",
        "claude/hooks/lib-op-policy.py",
        "codex/hooks/redact-tool-output.py",
        "codex/hooks.json",
        "claude/git-hooks/pre-commit",
        "claude/git-hooks/lib/dispatch.sh",
        "claude/git-hooks/lib/exposure-paths",
        "claude/bin/agent-commit-gates",
        # Job definitions.
        "macos/LaunchAgents/com.stafforini.personal-updates.scan.plist",
        "macos/personal-updates/hold.txt",
        ".github/workflows/test-extras.yml",
        # What the public repository publishes.
        ".gitignore",
        ".gitleaks.toml",
        ".gitattributes",
        "shell/.gitattributes",
        # Connectors.
        "claude/chrome-extension-profiles.json",
        "claude/bin/sync-mcp-servers.sh",
        "bin/playwright-mcp-launch",
        # Credential brokers, by name.
        "bin/op-automations",
        "bin/op-desktop",
        "bin/op_automations_sandbox.py",
        "claude/bin/op-clipboard-store",
        "claude/bin/store-secret-from-clipboard",
        "claude/bin/ai-provider-key",
        "claude/bin/ai-provider-key-from-clipboard",
        "claude/bin/cloudflare-deploy-token",
        "claude/bin/_gworkspace_auth.py",
        "claude/bin/update-gworkspace-refresh-token",
        "bin/gcalcli-epoch",
        "bin/gcalcli-personal",
        "bin/mbsync-passcmd",
        "bin/pinentry-labeled",
        "claude/bin/slack_chrome.py",
        "bin/secret-index",
        "lib/python/secret_index.py",
        "emacs/extras/auth-source-extras.el",
        # Boundary and control commands, by name.
        "bin/dotfiles-publish",
        "bin/dotfiles-pre-push",
        "bin/git-remote-dotfiles-blocked",
        "bin/untrusted-run",
        "bin/untrusted-run-seccomp.json",
        "claude/bin/apply-auto-mode",
        "codex/bin/trust-epoch-workspace",
        "bin/github-operation-authorization",
        "bin/commit-own",
        # Shell startup files and shims.
        "shell/.zshenv",
        "shell/.zshrc",
        "shell/shims/op",
        "shell/zsh-history-security.zsh",
    )
    UNGATED = (
        # Callers of a broker and ordinary commands.
        "bin/gdoc",
        "bin/gmail-maildir-sync",
        "bin/personal-updates",
        "bin/dotfiles-worktree",
        "bin/dotfiles-pre-commit",
        "bin/untrusted-run-seccomp.LICENSE",
        "bin/patches/gcalcli-4.5.1-edit-duration.patch",
        "claude/bin/slack.py",
        "claude/bin/gmail.py",
        "claude/bin/elisp-evidence",
        "codex/bin/install-skills.sh",
        "lib/python/paper_fetch.py",
        "lib/python/anger_lock.py",
        "lib/python/agent_accounts.py",
        "lib/python/paper-fetch-requirements.txt",
        "emacs/extras/gptel-extras.el",
        # Instruction prose.
        "CLAUDE.md",
        "claude/CLAUDE.md",
        "codex/AGENTS.md",
        "claude/templates/reasoning-tasks/AGENTS.md",
        "aider/global_conventions.md",
        "claude/context/secrets.md",
        "agents/instruction-placement.org",
        "agents/bibliography-policy.md",
        "agents/skill-inventory.org",
        "claude/skills/elisp-conventions/SKILL.md",
        "claude/skills/chrome-permission-audit/rules.json",
        "codex/skills/proofread/scripts/run.sh",
        "claude/programmatic-skills/walk-list/walk.py",
        ".claude/skills/release-dotfiles/SKILL.md",
        "macos/.claude/skills/security-audit/scripts/dashboard.py",
        # Package and application configuration, and Emacs startup.
        "emacs/config.org",
        "emacs/.dir-locals.el",
        "emacs/lockfile.el",
        "emacs/elpaca-cooldown/exempt-owners.txt",
        "emacs/patches/emacs/process-filter-nonlocal-exit.patch",
        "skills-lock.json",
        "skills-disabled.json",
        "claude/skills/proofread/package.json",
        "emacs/extras/scripts/eww-extras-renderer/package-lock.json",
        "requirements.txt",
        "tools/pyproject.toml",
        "karabiner/Brewfile",
        "macos/defaults.org",
        "macos/macos",
        "macos/epoch-doc-handler/Info.plist",
        "mbsync/.mbsyncrc",
        "pantalaimon/pantalaimon.conf",
        "colima/colima.yaml",
        "ai-marketplace-monitor/config.toml",
        "ai-config-sync.json",
        # Documentation, tests and records.
        "README.org",
        "notes.txt",
        "docs/plans/2026-12-12-exposure-watch.md",
        "docs/secret-guard.md",
        "logs/2026-12-12.md",
        "archive/claude/hooks/old-guard.sh",
        "tests/test_agent_commit_gates.py",
        "tests/agent_guard/test_policy_secret_leak.py",
        "lib/python/agent_guard/tests/test_core.py",
        "claude/hooks/README.org",
        "codex/hooks/README.org",
        "codex/rules/README.org",
        "shell/README.org",
        "macos/personal-updates/README.md",
        "bin/README.org",
        "bin/.gitignore",
        "claude/skills/proofread/.gitignore",
        "emacs/extras/test/auth-source-extras-test.el",
        "emacs/extras/doc/auth-source-extras.org",
        "macos/backblaze-exclusions.txt",
        "karabiner/karabiner.edn",
    )

    @classmethod
    def setUpClass(cls) -> None:
        cls.gates = load_gates()

    def test_gated_and_ungated_paths(self) -> None:
        with tempfile.TemporaryDirectory() as temp:
            repo = Path(temp)
            for path in self.GATED + self.UNGATED:
                (repo / path).parent.mkdir(parents=True, exist_ok=True)
                (repo / path).write_text("x\n")
            env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
            env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")

            def git(*args: str) -> str:
                return subprocess.run(["git", *args], cwd=repo, env=env, capture_output=True,
                                      text=True, check=True).stdout

            git("init", "-q")
            git("add", "-A", "-f")
            matched = git("diff", "--cached", "--name-only", "--no-renames", "-z", "--",
                          *self.gates.exposure_pathspecs()).split("\0")
        self.assertEqual(sorted(filter(None, matched)), sorted(self.GATED))

    def test_every_pattern_matches_a_tracked_file(self) -> None:
        """A pattern that matches nothing is a typo or outlived its file: fix
        or remove it."""
        patterns = [line.strip() for line in self.LIST.read_text().splitlines()
                    if line.strip() and not line.lstrip().startswith(("#", "!"))]
        self.assertGreater(len(patterns), 20)
        self.assertEqual(len(patterns), len(set(patterns)), "a pattern is listed twice")
        for pattern in patterns:
            with self.subTest(pattern=pattern):
                tracked = subprocess.run(["git", "ls-files", "--", f":(top,glob){pattern}"], cwd=ROOT,
                                         capture_output=True, text=True, check=True).stdout
                self.assertTrue(tracked.strip())

    def test_list_that_names_no_path_is_an_error(self) -> None:
        """Git reads exclusions alone as "everything else", and an empty list
        as "everything": neither may stand for "nothing is gated"."""
        with tempfile.TemporaryDirectory() as temp:
            for content in ("", "# only a comment\n", "!docs/**\n"):
                with self.subTest(content=content):
                    (Path(temp) / "list").write_text(content)
                    with mock.patch.object(self.gates, "EXPOSURE_PATHS", Path(temp) / "list"):
                        with self.assertRaises(ValueError):
                            self.gates.exposure_pathspecs()
            with mock.patch.object(self.gates, "EXPOSURE_PATHS", Path(temp) / "missing"):
                with self.assertRaises(OSError):
                    self.gates.exposure_pathspecs()

    def test_line_forms(self) -> None:
        problem = self.gates.exposure_problem
        for line in ("none: rewords a denial message, no rule changes",
                     "None: fixes a typo in a comment",
                     "none : updates the copyright year in a header",
                     "the mail job can now read the calendar token",
                     "nonexistent hosts can no longer be named in the allowlist"):
            with self.subTest(line=line):
                self.assertIsNone(problem(line))
        for line in ("", "none", "none.", "None, as far as I can tell", "none:", "none: tbd",
                     "none: no new exposure", "<what can now reach what>", "to be decided…"):
            with self.subTest(line=line):
                self.assertIsNotNone(problem(line))


if __name__ == "__main__":
    unittest.main()
