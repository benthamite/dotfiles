from __future__ import annotations

import io
import importlib.machinery
import importlib.util
import json
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock


DOTFILES = Path(__file__).resolve().parents[1]


def load_script(name: str, path: Path):
    loader = importlib.machinery.SourceFileLoader(name, str(path))
    spec = importlib.util.spec_from_loader(name, loader)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    loader.exec_module(module)
    return module


class AiConfigSyncAuditTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.module = load_script(
            "ai_config_sync_audit_script",
            DOTFILES / "bin" / "ai-config-sync",
        )

    def test_loaded_script_belongs_to_test_checkout(self):
        expected_root = Path(__file__).resolve().parents[1]

        self.assertEqual(
            expected_root / "bin" / "ai-config-sync",
            Path(self.module.__file__).resolve(),
        )

    def test_interactive_skill_roots_list_epoch_workspace_and_private_roots(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp).resolve()
            workspace, private, cwd = base / "ws", base / "private", base / "cwd"
            for parent in (workspace, private):
                (parent / ".claude" / "skills").mkdir(parents=True)
            cwd.mkdir()
            env = {"EPOCH_WORKSPACE": str(workspace), "EPOCH_PRIVATE_ROOT": str(private),
                   "CLAUDE_HOME": str(base / "claude-home")}
            with mock.patch.dict(os.environ, env):
                roots = self.module.interactive_skill_roots(cwd, "claude")
                env["EPOCH_PRIVATE_ROOT"] = str(workspace)
                with mock.patch.dict(os.environ, env):
                    same = self.module.interactive_skill_roots(cwd, "claude")
        sources = {root.path: root.source for root in roots}
        self.assertEqual("epoch-workspace", sources[workspace / ".claude" / "skills"])
        self.assertEqual("epoch-private", sources[private / ".claude" / "skills"])
        self.assertEqual(
            ["epoch-workspace"],
            [root.source for root in same if root.path == workspace / ".claude" / "skills"],
        )
        self.assertNotIn("epoch-private", [root.source for root in same])

    def test_mcp_server_paths_resolve_against_epoch_workspace(self):
        claude_name = ".mcp" + ".json"
        with tempfile.TemporaryDirectory() as tmp:
            workspace = Path(tmp)
            server = {"command": "asana-mcp", "args": [], "env": {"ASANA_ACCESS_TOKEN": "x"}}
            (workspace / claude_name).write_text(json.dumps({"mcpServers": {"asana": server}}))
            (workspace / ".codex").mkdir()
            (workspace / ".codex" / "config.toml").write_text(
                '[mcp_servers.asana]\ncommand = "asana-mcp"\nargs = []\n'
                '[mcp_servers.asana.env]\nASANA_ACCESS_TOKEN = "x"\n'
            )
            manifest = {"mcp_servers": [{
                "name": "epoch-asana",
                "claude_config": "{epoch_workspace}/" + claude_name,
                "codex_config": "{epoch_workspace}/.codex/config.toml",
                "claude_server": "asana",
                "codex_server": "asana",
                "required_env": ["ASANA_ACCESS_TOKEN"],
                "identity_checks": [{"label": "fixture", "command": [
                    "test", "-f", "{epoch_workspace}/" + claude_name]}],
            }]}
            problems: list[str] = []
            with mock.patch.dict(os.environ, {"EPOCH_WORKSPACE": str(workspace)}):
                self.module.audit_mcp_servers(problems, manifest)
        self.assertEqual([], problems)

    def test_command_executable_skips_environment_assignments(self):
        self.assertEqual(
            self.module.command_executable("STATUS_DIR=/tmp/x /bin/hook.sh /bin/next.sh activity"),
            Path("/bin/hook.sh"),
        )

    def test_ai_config_audit_propagates_docs_audit_failure(self):
        with mock.patch.object(
            self.module, "documentation_audit_problems", return_value=["broken docs"]
        ):
            self.assertIn("broken docs", self.module.audit_problems())

    def test_skill_pair_normalization_ignores_claude_explicit_only_field(self):
        claude = (
            "---\n"
            "name: example\n"
            "description: Explicit workflow.\n"
            "disable-model-invocation: true\n"
            "---\n"
            "\nBody.\n"
        )
        codex = (
            "---\n"
            "name: example\n"
            "description: Explicit workflow.\n"
            "---\n"
            "\nBody.\n"
        )

        self.assertEqual(
            self.module.normalized_skill_content(claude),
            self.module.normalized_skill_content(codex),
        )

    def test_global_instructions_keep_tool_specific_browser_rules(self):
        claude = DOTFILES / self.module.GLOBAL_INSTRUCTION_CLAUDE
        codex = DOTFILES / self.module.GLOBAL_INSTRUCTION_CODEX

        self.assertEqual(
            self.module.normalized_global_instruction_text(claude),
            self.module.normalized_global_instruction_text(codex),
        )
        self.assertNotIn("claude-in-chrome", codex.read_text())
        self.assertIn("`playwright` MCP server's `browser_*` tools", codex.read_text())

    def test_global_instructions_reject_relative_context_references(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "CLAUDE.md"
            path.write_text("Read `context/secrets.md` first.\n")
            self.assertEqual(
                ["Claude global instructions contain unresolved relative context reference: `context/"],
                self.module.relative_context_reference_problems(path, "Claude"),
            )
            path.write_text(f"Read `{self.module.ROOT}/claude/context/secrets.md` first.\n")
            self.assertEqual([], self.module.relative_context_reference_problems(path, "Claude"))

    def test_documentation_audit_captures_stdout_and_stderr(self):
        root = self.make_repo(["bin/docs-audit"])
        completed = subprocess.CompletedProcess(
            [], 1, stdout="first problem\n\n", stderr="second problem\n"
        )

        with mock.patch.object(
            self.module.subprocess, "run", return_value=completed
        ) as run:
            problems = self.module.documentation_audit_problems(root)

        self.assertEqual(["first problem", "second problem"], problems)
        args, kwargs = run.call_args
        self.assertEqual(
            ["python3", "bin/docs-audit", "audit", "--root", str(root)], args[0]
        )
        self.assertEqual(root, kwargs["cwd"])
        self.assertIs(kwargs["shell"], False)

    def test_documentation_audit_fails_closed_when_checker_is_missing(self):
        root = self.make_repo(["README.org"])

        self.assertEqual(
            [f"Documentation audit checker is missing: {root / 'bin/docs-audit'}"],
            self.module.documentation_audit_problems(root),
        )

    def test_documentation_audit_rejects_symlinked_checker(self):
        root = self.make_repo(["README.org"])
        external_temp = tempfile.TemporaryDirectory()
        self.addCleanup(external_temp.cleanup)
        outside = Path(external_temp.name) / "docs-audit"
        outside.write_text("#!/bin/sh\n", encoding="utf-8")
        checker = root / "bin" / "docs-audit"
        checker.parent.mkdir()
        checker.symlink_to(outside)

        self.assertEqual(
            [f"Documentation audit checker is not a regular in-root file: {checker}"],
            self.module.documentation_audit_problems(root),
        )

    def test_documentation_audit_fails_closed_on_silent_nonzero_exit(self):
        root = self.make_repo(["bin/docs-audit"])
        completed = subprocess.CompletedProcess([], 3, stdout="", stderr="")

        with mock.patch.object(self.module.subprocess, "run", return_value=completed):
            self.assertEqual(
                ["Documentation audit checker failed with exit status 3"],
                self.module.documentation_audit_problems(root),
            )

    def run_git(self, repo: Path, *args: str) -> None:
        subprocess.run(
            ["git", *args],
            cwd=repo,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )

    def write_file(self, repo: Path, rel: str, text: str = "body\n") -> None:
        path = repo / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

    def make_repo(self, files: list[str]) -> Path:
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        repo = Path(temp.name)
        self.run_git(repo, "init")
        self.run_git(repo, "config", "user.email", "test@example.com")
        self.run_git(repo, "config", "user.name", "Test User")
        for rel in files:
            self.write_file(repo, rel)
        self.run_git(repo, "add", ".")
        self.run_git(repo, "commit", "-m", "initial")
        return repo

    def make_candidate_docs_repo(self, readme: str = "clean docs\n") -> Path:
        checker = """#!/usr/bin/env python3
import sys
import os
from pathlib import Path

root = Path(sys.argv[sys.argv.index("--root") + 1])
readme = root / "claude" / "README.org"
if not readme.exists():
    print("candidate docs are missing")
    raise SystemExit(1)
texts = readme.read_text(encoding="utf-8") + (root / "README.org").read_text(encoding="utf-8")
if "* forbidden" in texts:
    print("bad candidate docs")
    raise SystemExit(1)
mode_script = root / "mode-script"
if mode_script.exists() and not os.access(mode_script, os.X_OK):
    print("candidate executable mode was lost")
    raise SystemExit(1)
mode_link = root / "mode-link"
if os.path.lexists(mode_link) and (
    not mode_link.is_symlink() or os.readlink(mode_link) != "README.org"
):
    print("candidate symlink mode or target was lost")
    raise SystemExit(1)
"""
        repo = self.make_repo(
            [
                "README.org",
                "ai-config-sync.json",
                "bin/docs-audit",
                "claude/README.org",
            ]
        )
        self.write_file(repo, "ai-config-sync.json", "{}\n")
        self.write_file(repo, "bin/docs-audit", checker)
        self.write_file(repo, "claude/README.org", readme)
        self.run_git(repo, "add", ".")
        self.run_git(repo, "commit", "-m", "candidate docs fixture")
        return repo

    def test_audit_reports_deleted_project_local_claude_skill_counterpart(self):
        repo = self.make_repo(
            [
                ".claude/skills/example/SKILL.md",
                ".codex/skills/example/SKILL.md",
            ]
        )
        (repo / ".claude/skills/example/SKILL.md").unlink()

        problems: list[str] = []
        self.module.audit_tracked_pair_deletions(problems, repo)

        self.assertEqual(
            [
                "Tracked paired artifact deleted on Claude side while Codex side remains: "
                ".claude/skills/example -> .codex/skills/example"
            ],
            problems,
        )

    def test_audit_reports_deleted_nested_project_local_claude_skill_counterpart(self):
        repo = self.make_repo(
            [
                "emacs/.claude/skills/emacs-freeze/SKILL.md",
                "emacs/.codex/skills/emacs-freeze/SKILL.md",
            ]
        )
        (repo / "emacs/.claude/skills/emacs-freeze/SKILL.md").unlink()

        problems: list[str] = []
        self.module.audit_tracked_pair_deletions(problems, repo)

        self.assertEqual(
            [
                "Tracked paired artifact deleted on Claude side while Codex side remains: "
                "emacs/.claude/skills/emacs-freeze -> emacs/.codex/skills/emacs-freeze"
            ],
            problems,
        )

    def test_audit_reports_deleted_global_programmatic_claude_skill_counterpart(self):
        repo = self.make_repo(
            [
                "claude/programmatic-skills/twitter/SKILL.md",
                "codex/programmatic-skills/twitter/SKILL.md",
            ]
        )
        (repo / "claude/programmatic-skills/twitter/SKILL.md").unlink()

        problems: list[str] = []
        self.module.audit_tracked_pair_deletions(problems, repo)

        self.assertEqual(
            [
                "Tracked paired artifact deleted on Claude side while Codex side remains: "
                "claude/programmatic-skills/twitter -> codex/programmatic-skills/twitter"
            ],
            problems,
        )

    def test_audit_allows_matched_auxiliary_deletions(self):
        for staged in (False, True):
            with self.subTest(staged=staged):
                repo = self.make_repo([
                    f"{side}/skills/example/{name}"
                    for side in ("claude", "codex")
                    for name in ("SKILL.md", "scripts/helper.py")
                ])
                for side in ("claude", "codex"):
                    (repo / side / "skills/example/scripts/helper.py").unlink()
                if staged:
                    self.run_git(repo, "add", "-u")
                problems = []
                self.module.audit_tracked_pair_deletions(problems, repo)
                self.assertEqual([], problems)

    def test_audit_rejects_one_sided_auxiliary_deletion(self):
        repo = self.make_repo([
            f"{side}/skills/example/{name}"
            for side in ("claude", "codex")
            for name in ("SKILL.md", "scripts/helper.py")
        ])
        (repo / "claude/skills/example/scripts/helper.py").unlink()
        problems = []
        self.module.audit_tracked_pair_deletions(problems, repo)
        self.assertEqual(1, len(problems))

    def test_audit_allows_hook_deletion_declared_one_sided_in_manifest(self):
        repo = self.make_repo(["claude/hooks/lib-x.py", "codex/hooks/lib-x.py"])
        (repo / "codex/hooks/lib-x.py").unlink()
        declared = {"hooks": [{"name": "lib-x.py", "claude": "claude/hooks/lib-x.py",
                               "codex": None, "status": "claude-only"}]}
        problems = []
        self.module.audit_tracked_pair_deletions(problems, repo, declared)
        self.assertEqual([], problems)

    def test_audit_rejects_hook_deletion_the_manifest_still_pairs(self):
        repo = self.make_repo(["claude/hooks/lib-x.py", "codex/hooks/lib-x.py"])
        (repo / "codex/hooks/lib-x.py").unlink()
        for entry in (
            {"name": "lib-x.py", "claude": "claude/hooks/lib-x.py",
             "codex": "codex/hooks/lib-x.py", "status": "paired"},
            {"name": "lib-x.py", "claude": None,
             "codex": "codex/hooks/lib-x.py", "status": "codex-only"},
        ):
            with self.subTest(entry=entry):
                problems = []
                self.module.audit_tracked_pair_deletions(problems, repo, {"hooks": [entry]})
                self.assertEqual(1, len(problems))

    def test_audit_ignores_deleted_runtime_files(self):
        repo = self.make_repo(
            [
                "claude/programmatic-skills/twitter-digest/digests/example.org",
                "codex/programmatic-skills/twitter-digest/digests/example.org",
            ]
        )
        (repo / "claude/programmatic-skills/twitter-digest/digests/example.org").unlink()

        problems: list[str] = []
        self.module.audit_tracked_pair_deletions(problems, repo)

        self.assertEqual([], problems)

    def test_remind_claude_emits_post_tool_additional_context_json(self):
        repo = self.make_repo(["CLAUDE.md", "AGENTS.md"])
        proc = subprocess.run(
            [sys.executable, str(DOTFILES / "bin" / "ai-config-sync"), "remind-claude"],
            cwd=repo,
            input=json.dumps(
                {
                    "hook_event_name": "PostToolUse",
                    "cwd": str(repo),
                    "tool_name": "Edit",
                    "tool_input": {"file_path": str(repo / "CLAUDE.md")},
                }
            ),
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )

        output = json.loads(proc.stdout)

        self.assertEqual(
            {
                "hookEventName": "PostToolUse",
                "additionalContext": "Project-local CLAUDE.md changed; update AGENTS.md in the same repo.",
            },
            output["hookSpecificOutput"],
        )

    def test_audit_known_project_instruction_pairs_reports_drift(self):
        repo = self.make_repo(["CLAUDE.md", "AGENTS.md"])
        self.write_file(repo, "CLAUDE.md", "same\n")
        self.write_file(repo, "AGENTS.md", "different\n")
        original_roots = self.module.KNOWN_PROJECT_INSTRUCTION_ROOTS
        self.module.KNOWN_PROJECT_INSTRUCTION_ROOTS = [repo]
        self.addCleanup(setattr, self.module, "KNOWN_PROJECT_INSTRUCTION_ROOTS", original_roots)

        problems: list[str] = []
        self.module.audit_known_project_instruction_pairs(problems)

        self.assertEqual(
            [
                f"Known project-local instruction pair is not synchronized: {repo}",
                "  - Project-local instruction drift after tool-specific normalization: CLAUDE.md / AGENTS.md",
            ],
            problems,
        )

    def test_audit_hooks_ignores_readme_files(self):
        repo = self.make_repo(
            [
                "claude/hooks/README.org",
                "codex/hooks/README.md",
                "codex/hooks.json",
                "home/.claude/settings.json",
            ]
        )
        home = repo / "home"
        self.write_file(repo, "codex/hooks.json", "{}\n")
        self.write_file(repo, "home/.claude/settings.json", "{}\n")
        problems: list[str] = []

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(self.module.Path, "home", return_value=home),
        ):
            self.module.audit_hooks(problems, {})

        self.assertEqual([], problems)

    def test_guard_hooks_ignores_tool_specific_readme_files(self):
        repo = self.make_repo(
            ["claude/hooks/README.org", "codex/hooks/README.md"]
        )
        changed = {"claude/hooks/README.org", "codex/hooks/README.md"}
        problems: list[str] = []

        self.module.guard_changed_paths(
            repo,
            changed,
            changed,
            changed,
            problems,
            True,
            {},
            {},
            {},
            {},
        )

        self.assertEqual([], problems)

    def test_guard_commit_blocks_global_config_commit_when_full_audit_is_red(self):
        staged = {"claude/README.org"}
        audit_problem = "Hook missing from manifest: stale-hook.sh"
        output = io.StringIO()

        with (
            mock.patch.object(self.module, "ROOT", DOTFILES),
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": "git commit -m test"}},
            ),
            mock.patch.object(self.module, "hook_cwd", return_value=DOTFILES),
            mock.patch.object(
                self.module,
                "command_paths_and_commit_repos",
                return_value=({}, {DOTFILES}, {}),
            ),
            mock.patch.object(self.module, "dirty_paths", return_value=staged),
            mock.patch.object(self.module, "staged_paths", return_value=staged),
            mock.patch.object(
                self.module,
                "guard_manifests",
                return_value=({}, {}, {}, {}),
            ),
            mock.patch.object(self.module, "guard_changed_paths"),
            mock.patch.object(
                self.module,
                "audit_problems",
                return_value=[audit_problem],
                create=True,
            ),
            mock.patch.object(
                self.module,
                "candidate_documentation_audit_problems",
                return_value=[],
                create=True,
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue(), "red full audit should block the commit")
        result = json.loads(output.getvalue())
        hook_output = result["hookSpecificOutput"]
        self.assertEqual("deny", hook_output["permissionDecision"])
        self.assertIn(audit_problem, hook_output["permissionDecisionReason"])

    def test_guard_commit_audits_staged_docs_not_clean_unstaged_copy(self):
        repo = self.make_candidate_docs_repo()
        readme = repo / "claude" / "README.org"
        readme.write_text("* forbidden\n", encoding="utf-8")
        self.run_git(repo, "add", "claude/README.org")
        readme.write_text("clean docs\n", encoding="utf-8")
        staged = {"claude/README.org"}
        output = io.StringIO()

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": "git commit -m test"}},
            ),
            mock.patch.object(self.module, "hook_cwd", return_value=repo),
            mock.patch.object(
                self.module,
                "command_paths_and_commit_repos",
                return_value=({}, {repo}, {}),
            ),
            mock.patch.object(self.module, "dirty_paths", return_value=staged),
            mock.patch.object(self.module, "staged_paths", return_value=staged),
            mock.patch.object(
                self.module, "guard_manifests", return_value=({}, {}, {}, {})
            ),
            mock.patch.object(self.module, "guard_changed_paths"),
            mock.patch.object(self.module, "audit_problems", return_value=[]),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertIn("bad candidate docs", output.getvalue())

    def test_guard_commit_audits_root_readme_without_running_full_ai_audit(self):
        repo = self.make_candidate_docs_repo()
        root_readme = repo / "README.org"
        root_readme.write_text("* forbidden\n", encoding="utf-8")
        self.run_git(repo, "add", "README.org")
        root_readme.write_text("clean root docs\n", encoding="utf-8")
        changed = {"README.org"}
        output = io.StringIO()

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": "git commit -m test"}},
            ),
            mock.patch.object(self.module, "hook_cwd", return_value=repo),
            mock.patch.object(
                self.module,
                "command_paths_and_commit_repos",
                return_value=({}, {repo}, {}),
            ),
            mock.patch.object(self.module, "dirty_paths", return_value=changed),
            mock.patch.object(self.module, "staged_paths", return_value=changed),
            mock.patch.object(
                self.module, "guard_manifests", return_value=({}, {}, {}, {})
            ),
            mock.patch.object(self.module, "guard_changed_paths"),
            mock.patch.object(self.module, "audit_problems") as audit_mock,
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        audit_mock.assert_not_called()
        self.assertIn("bad candidate docs", output.getvalue())

    def test_candidate_docs_ignore_bad_unstaged_copy_after_staging_clean_docs(self):
        repo = self.make_candidate_docs_repo("* forbidden\n")
        readme = repo / "claude" / "README.org"
        readme.write_text("clean docs\n", encoding="utf-8")
        self.run_git(repo, "add", "claude/README.org")
        readme.write_text("* forbidden\n", encoding="utf-8")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)

    def test_candidate_docs_read_the_index_of_a_pathspec_commit(self):
        repo = self.make_candidate_docs_repo()
        readme = repo / "claude" / "README.org"
        readme.write_text("* forbidden\n", encoding="utf-8")
        self.run_git(repo, "add", "claude/README.org")
        git_dir = repo / ".git"
        commit_index = git_dir / "next-index-1.lock"
        commit_index.write_bytes((git_dir / "index").read_bytes())
        (git_dir / "index.lock").write_bytes(b"")
        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.dict(os.environ, {"GIT_INDEX_FILE": str(commit_index)}),
        ):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )
        self.assertEqual(["bad candidate docs"], problems)

    def test_candidate_docs_apply_planned_additions_and_deletions(self):
        repo = self.make_candidate_docs_repo()
        readme = repo / "claude" / "README.org"
        readme.write_text("* forbidden\n", encoding="utf-8")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(
                    repo, frozenset({"claude/README.org"})
                )
            )
        self.assertEqual(["bad candidate docs"], problems)

        readme.unlink()
        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(
                    repo, frozenset({"claude/README.org"})
                )
            )
        self.assertEqual(["candidate docs are missing"], problems)

    def test_candidate_docs_never_execute_candidate_checker(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "candidate-checker-ran"
        replacement = (
            "#!/usr/bin/env python3\n"
            "from pathlib import Path\n"
            f"Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
        )
        self.write_file(repo, "bin/docs-audit", replacement)
        self.run_git(repo, "add", "bin/docs-audit")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)
        self.assertFalse(marker.exists())

    def test_candidate_docs_keep_encrypted_skills_opaque_with_trusted_checker(self):
        repo = self.make_candidate_docs_repo()
        checker = repo / "bin/docs-audit"
        # Model the prior trusted checker, which reads every indexed entrypoint.
        checker.write_text(checker.read_text() + """
import subprocess
for name in subprocess.check_output(["git", "ls-files", "-z"], cwd=root).decode().split("\\0"):
    if name.endswith("/SKILL.md"):
        (root / name).read_text(encoding="utf-8")
""")
        self.run_git(repo, "add", "bin/docs-audit")
        self.run_git(repo, "commit", "-m", "old inventory checker")
        relative = "claude/skills/private-example/SKILL.md"
        self.write_file(repo, relative)
        encrypted = b"\0GITCRYPT\0synthetic-ciphertext\xff"
        (repo / relative).write_bytes(encrypted)
        self.write_file(repo, ".gitattributes", f"{relative} filter=git-crypt\n")
        self.run_git(repo, "add", ".gitattributes", relative)
        # The real checkout may be unlocked; it must never supply audit text.
        (repo / relative).write_text("private frontmatter stays unread\n")
        marker = repo / "candidate-checker-ran"
        checker.write_text(f"from pathlib import Path\nPath({str(marker)!r}).touch()\n")
        self.run_git(repo, "add", "bin/docs-audit")
        # Populate the existing write-tree cache before measuring audit changes.
        self.run_git(repo, "write-tree")
        index = repo / ".git/index"
        before = index.read_bytes()
        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )
        self.assertEqual([], problems)
        self.assertEqual(before, index.read_bytes())
        self.assertFalse(marker.exists())
        self.assertEqual("private frontmatter stays unread\n", (repo / relative).read_text())

    def test_candidate_docs_encryption_attribute_cannot_hide_plaintext_skill(self):
        repo = self.make_candidate_docs_repo()
        relative = "claude/skills/private-example/SKILL.md"
        self.write_file(repo, relative, "plaintext skill\n")
        self.write_file(repo, ".gitattributes", f"{relative} filter=git-crypt\n")
        self.run_git(repo, "add", ".gitattributes", relative)
        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )
        self.assertEqual([
            "Skill declares git-crypt but its indexed blob is not encrypted: " + relative
        ], problems)

    def test_candidate_docs_preserve_executable_and_symlink_modes(self):
        repo = self.make_candidate_docs_repo()
        script = repo / "mode-script"
        script.write_text("#!/bin/sh\n", encoding="utf-8")
        script.chmod(0o755)
        (repo / "mode-link").symlink_to("README.org")
        self.run_git(repo, "add", "mode-script", "mode-link")
        self.run_git(repo, "commit", "-m", "add mode fixtures")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)

    def test_candidate_docs_do_not_run_git_crypt_smudge_filter(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "smudge-filter-ran"
        smudge = repo / "smudge.py"
        smudge.write_text(
            "import pathlib, sys\n"
            f"pathlib.Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
            "sys.stdout.buffer.write(sys.stdin.buffer.read())\n",
            encoding="utf-8",
        )
        self.run_git(repo, "config", "filter.git-crypt.smudge", f"python3 {smudge}")
        self.run_git(repo, "config", "filter.git-crypt.clean", "cat")
        self.run_git(repo, "config", "filter.git-crypt.required", "true")
        self.write_file(repo, ".gitattributes", "private/** filter=git-crypt\n")
        self.write_file(repo, "private/ciphertext", "encrypted bytes\n")
        self.run_git(repo, "add", ".gitattributes", "private/ciphertext")
        self.run_git(repo, "commit", "-m", "add encrypted fixture")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)
        self.assertFalse(marker.exists())

    def test_candidate_docs_do_not_run_arbitrary_process_or_smudge_filters(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "evil-filter-ran"
        filter_program = repo / "evil-filter.py"
        self.write_file(repo, ".gitattributes", "payload filter=evil\n")
        self.write_file(repo, "payload", "raw candidate bytes\n")
        self.run_git(repo, "add", ".gitattributes", "payload")
        self.run_git(repo, "commit", "-m", "add filtered fixture")
        filter_program.write_text(
            "import pathlib, sys\n"
            f"pathlib.Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
            "sys.exit(1)\n",
            encoding="utf-8",
        )
        command = f"python3 {filter_program}"
        self.run_git(repo, "config", "filter.evil.process", command)
        self.run_git(repo, "config", "filter.evil.smudge", command)
        self.run_git(repo, "config", "filter.evil.required", "true")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)
        self.assertFalse(marker.exists())

    def test_candidate_docs_load_all_committed_blobs_in_one_batch(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, "one", "first blob\n")
        self.write_file(repo, "two", "second blob\n")
        self.run_git(repo, "add", "one", "two")
        self.run_git(repo, "commit", "-m", "add batch fixtures")
        actual_git = shutil.which("git")
        self.assertIsNotNone(actual_git)
        wrapper_temp = tempfile.TemporaryDirectory()
        self.addCleanup(wrapper_temp.cleanup)
        wrapper_dir = Path(wrapper_temp.name)
        trace = wrapper_dir / "trace"
        wrapper = wrapper_dir / "git"
        wrapper.write_text(
            "#!/bin/sh\n"
            f"printf '%s\\n' \"$*\" >> {shlex.quote(str(trace))}\n"
            f"exec {shlex.quote(actual_git)} \"$@\"\n",
            encoding="utf-8",
        )
        wrapper.chmod(0o755)

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.dict(
                self.module.os.environ,
                {"PATH": f"{wrapper_dir}:{self.module.os.environ['PATH']}"},
            ),
        ):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        cat_file_calls = [
            line
            for line in trace.read_text(encoding="utf-8").splitlines()
            if "cat-file" in line.split()
        ]
        self.assertEqual([], problems)
        self.assertEqual(1, len(cat_file_calls))
        self.assertIn("--batch", cat_file_calls[0].split())

    def test_git_blob_batch_materializes_a_real_symlink_target(self):
        repo = self.make_candidate_docs_repo()
        (repo / "mode-link").symlink_to("README.org")
        self.run_git(repo, "add", "mode-link")
        self.run_git(repo, "commit", "-m", "add symlink fixture")
        object_id = subprocess.run(
            ["git", "-C", str(repo), "rev-parse", "HEAD:mode-link"],
            text=True,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        ).stdout.strip()
        worktree_temp = tempfile.TemporaryDirectory()
        self.addCleanup(worktree_temp.cleanup)
        worktree = Path(worktree_temp.name)

        succeeded = self.module._materialize_git_blobs_batch(
            repo,
            {"mode-link": ("120000", object_id)},
            worktree,
            self.module._sanitized_git_environment(),
        )

        self.assertTrue(succeeded)
        self.assertTrue((worktree / "mode-link").is_symlink())
        self.assertEqual("README.org", (worktree / "mode-link").readlink().as_posix())

    def test_git_blob_batch_fails_closed_and_reaps_on_malformed_output(self):
        object_id = "a" * 40
        cases = {
            "mismatched object": b"b" * 40 + b" blob 1\nx\n",
            "truncated content": b"a" * 40 + b" blob 2\nx\n",
            "trailing data": b"a" * 40 + b" blob 1\nx\nextra",
        }

        class RecordingInput:
            def __init__(self):
                self.data = bytearray()
                self.closed = False

            def write(self, content: bytes) -> int:
                self.data.extend(content)
                return len(content)

            def flush(self) -> None:
                pass

            def close(self) -> None:
                self.closed = True

        class FakeProcess:
            returncode = None

            def __init__(self, output: bytes):
                self.stdin = RecordingInput()
                self.stdout = io.BytesIO(output)
                self.terminated = False
                self.waited = False

            def poll(self):
                return self.returncode

            def terminate(self) -> None:
                self.terminated = True
                self.returncode = -15

            def kill(self) -> None:
                self.returncode = -9

            def wait(self, timeout=None) -> int:
                self.waited = True
                if self.returncode is None:
                    self.returncode = 0
                return self.returncode

        for label, output in cases.items():
            with self.subTest(label=label):
                process = FakeProcess(output)
                candidate_temp = tempfile.TemporaryDirectory()
                self.addCleanup(candidate_temp.cleanup)
                worktree = Path(candidate_temp.name)
                with mock.patch.object(
                    self.module.subprocess, "Popen", return_value=process
                ) as popen:
                    succeeded = self.module._materialize_git_blobs_batch(
                        Path("/repo"),
                        {"one": ("100644", object_id)},
                        worktree,
                        {"GIT_NO_REPLACE_OBJECTS": "1"},
                    )

                self.assertFalse(succeeded)
                self.assertEqual(
                    f"{object_id}\n".encode("ascii"), bytes(process.stdin.data)
                )
                self.assertTrue(process.terminated)
                self.assertTrue(process.waited)
                self.assertIs(popen.call_args.kwargs["stderr"], subprocess.DEVNULL)

    def test_candidate_docs_stream_planned_regular_files_without_read_bytes(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, "planned", "planned content\n")

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(
                Path,
                "read_bytes",
                side_effect=AssertionError("planned file was buffered"),
            ),
        ):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"planned"}))
            )

        self.assertEqual([], problems)

    def test_candidate_docs_reject_planned_file_swapped_to_symlink_before_open(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, "planned", "planned content\n")
        external_temp = tempfile.TemporaryDirectory()
        self.addCleanup(external_temp.cleanup)
        external = Path(external_temp.name) / "external"
        external.write_text("external content\n", encoding="utf-8")
        original_open = self.module.os.open
        swapped = False

        def swap_to_symlink(path, flags, mode=0o777, *, dir_fd=None):
            nonlocal swapped
            if not swapped and (
                Path(path) == repo / "planned"
                or (path == "planned" and dir_fd is not None)
            ):
                swapped = True
                (repo / "planned").unlink()
                (repo / "planned").symlink_to(external)
            return original_open(path, flags, mode, dir_fd=dir_fd)

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(self.module.os, "open", side_effect=swap_to_symlink),
        ):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"planned"}))
            )

        self.assertTrue(swapped)
        self.assertEqual(
            [self.module.CANDIDATE_DOCS_MATERIALIZATION_ERROR], problems
        )

    def test_candidate_docs_reject_parent_swapped_to_symlink_before_open(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, "safe/planned", "safe content\n")
        external_temp = tempfile.TemporaryDirectory()
        self.addCleanup(external_temp.cleanup)
        external = Path(external_temp.name)
        (external / "planned").write_text(
            "outside content\n", encoding="utf-8"
        )
        original_open = self.module.os.open
        swapped = False

        def swap_parent(path, flags, mode=0o777, *, dir_fd=None):
            nonlocal swapped
            if not swapped and (
                Path(path) == repo / "safe" / "planned"
                or (path == "safe" and dir_fd is not None)
            ):
                swapped = True
                (repo / "safe").rename(repo / "safe-before-swap")
                (repo / "safe").symlink_to(external, target_is_directory=True)
            return original_open(path, flags, mode, dir_fd=dir_fd)

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(self.module.os, "open", side_effect=swap_parent),
        ):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(
                    repo, frozenset({"safe/planned"})
                )
            )

        self.assertTrue(swapped)
        self.assertEqual(
            [self.module.CANDIDATE_DOCS_MATERIALIZATION_ERROR], problems
        )

    def test_candidate_docs_reject_oversized_committed_symlink_target(self):
        repo = self.make_candidate_docs_repo()
        result = subprocess.run(
            ["git", "-C", str(repo), "hash-object", "-w", "--stdin"],
            input="x" * 4097,
            text=True,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        self.run_git(
            repo,
            "update-index",
            "--add",
            "--cacheinfo",
            f"120000,{result.stdout.strip()},oversized-link",
        )

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_MATERIALIZATION_ERROR], problems
        )

    def test_candidate_docs_fail_closed_for_planned_filtered_path(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "planned-filter-ran"
        filter_program = repo / "planned-filter.py"
        self.write_file(repo, ".gitattributes", "payload filter=evil\n")
        self.write_file(repo, "payload", "committed bytes\n")
        self.run_git(repo, "add", ".gitattributes", "payload")
        self.run_git(repo, "commit", "-m", "add filtered fixture")
        filter_program.write_text(
            "import pathlib, sys\n"
            f"pathlib.Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
            "sys.exit(1)\n",
            encoding="utf-8",
        )
        command = f"python3 {filter_program}"
        self.run_git(repo, "config", "filter.evil.clean", command)
        self.run_git(repo, "config", "filter.evil.process", command)
        self.run_git(repo, "config", "filter.evil.required", "true")
        self.write_file(repo, "payload", "planned bytes\n")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"payload"}))
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_FILTERED_PATH_ERROR], problems
        )
        self.assertFalse(marker.exists())

    def test_candidate_docs_use_staged_attributes_for_planned_paths(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "staged-filter-ran"
        filter_program = repo / "staged-filter.py"
        self.write_file(repo, ".gitattributes", "")
        self.write_file(repo, "payload", "committed bytes\n")
        self.run_git(repo, "add", ".gitattributes", "payload")
        self.run_git(repo, "commit", "-m", "add attribute fixture")
        filter_program.write_text(
            "import pathlib, sys\n"
            f"pathlib.Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
            "sys.exit(1)\n",
            encoding="utf-8",
        )
        self.write_file(repo, ".gitattributes", "payload filter=evil\n")
        self.run_git(repo, "add", ".gitattributes")
        command = f"python3 {filter_program}"
        self.run_git(repo, "config", "filter.evil.clean", command)
        self.run_git(repo, "config", "filter.evil.process", command)
        self.run_git(repo, "config", "filter.evil.required", "true")
        self.write_file(repo, ".gitattributes", "")
        self.write_file(repo, "payload", "planned bytes\n")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"payload"}))
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_FILTERED_PATH_ERROR], problems
        )
        self.assertFalse(marker.exists())

    def test_candidate_docs_use_working_attributes_for_planned_git_add(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "working-filter-ran"
        filter_program = repo / "working-filter.py"
        self.write_file(repo, ".gitattributes", "")
        self.write_file(repo, "payload", "committed bytes\n")
        self.run_git(repo, "add", ".gitattributes", "payload")
        self.run_git(repo, "commit", "-m", "add attribute fixture")
        filter_program.write_text(
            "import pathlib, sys\n"
            f"pathlib.Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
            "sys.exit(1)\n",
            encoding="utf-8",
        )
        command = f"python3 {filter_program}"
        self.run_git(repo, "config", "filter.evil.clean", command)
        self.run_git(repo, "config", "filter.evil.process", command)
        self.run_git(repo, "config", "filter.evil.required", "true")
        self.write_file(repo, ".gitattributes", "payload filter=evil\n")
        self.write_file(repo, "payload", "planned bytes\n")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"payload"}))
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_FILTERED_PATH_ERROR], problems
        )
        self.assertFalse(marker.exists())

    def test_candidate_docs_require_planned_gitattributes_staged_separately(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, ".gitattributes", "*.txt text\n")

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(
                    repo, frozenset({".gitattributes"})
                )
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_FILTERED_PATH_ERROR], problems
        )

    def test_candidate_docs_ignore_git_replacement_for_committed_checker(self):
        repo = self.make_candidate_docs_repo()
        marker = repo / "replacement-checker-ran"
        malicious = (
            "#!/usr/bin/env python3\n"
            "from pathlib import Path\n"
            f"Path({str(marker)!r}).write_text('ran', encoding='utf-8')\n"
        )

        def git_output(*args: str, input_text: str | None = None) -> str:
            result = subprocess.run(
                ["git", "-C", str(repo), *args],
                input=input_text,
                text=True,
                check=True,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            return result.stdout.strip()

        checker_object = git_output("rev-parse", "HEAD:bin/docs-audit")
        malicious_object = git_output(
            "hash-object", "-w", "--stdin", input_text=malicious
        )
        self.run_git(repo, "replace", checker_object, malicious_object)

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual([], problems)
        self.assertFalse(marker.exists())

    def test_candidate_docs_fail_closed_for_unmerged_index(self):
        repo = self.make_candidate_docs_repo()

        def blob(text: str) -> str:
            result = subprocess.run(
                ["git", "-C", str(repo), "hash-object", "-w", "--stdin"],
                input=text,
                text=True,
                check=True,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
            )
            return result.stdout.strip()

        self.run_git(repo, "update-index", "--force-remove", "claude/README.org")
        records = "".join(
            f"100644 {blob(text)} {stage}\tclaude/README.org\n"
            for stage, text in ((1, "base\n"), (2, "ours\n"), (3, "theirs\n"))
        )
        subprocess.run(
            ["git", "-C", str(repo), "update-index", "--index-info"],
            input=records,
            text=True,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_MATERIALIZATION_ERROR], problems
        )

    def test_candidate_docs_fail_closed_for_gitlink(self):
        repo = self.make_candidate_docs_repo()
        result = subprocess.run(
            ["git", "-C", str(repo), "rev-parse", "HEAD"],
            text=True,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        self.run_git(
            repo,
            "update-index",
            "--add",
            "--cacheinfo",
            f"160000,{result.stdout.strip()},vendor/submodule",
        )

        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset())
            )

        self.assertEqual(
            [self.module.CANDIDATE_DOCS_MATERIALIZATION_ERROR], problems
        )

    def test_guard_commit_does_not_run_full_audit_for_project_config_commit(self):
        repo = self.make_repo(["README.md"])
        staged = {".claude/hooks/example.sh"}
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": "git commit -m test"}},
            ),
            mock.patch.object(self.module, "hook_cwd", return_value=repo),
            mock.patch.object(
                self.module,
                "command_paths_and_commit_repos",
                return_value=({}, {repo}, {}),
            ),
            mock.patch.object(self.module, "dirty_paths", return_value=staged),
            mock.patch.object(self.module, "staged_paths", return_value=staged),
            mock.patch.object(self.module, "guard_changed_paths"),
            mock.patch.object(self.module, "audit_problems") as audit_mock,
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        audit_mock.assert_not_called()
        self.assertEqual("", output.getvalue())

    def make_parent_drive_workspace(self) -> Path:
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        return Path(temp.name)

    def test_parent_drive_pair_drift_is_reported(self):
        workspace = self.make_parent_drive_workspace()
        self.write_file(
            workspace,
            ".claude/skills/fix-drive-errors/SKILL.md",
            "---\nname: fix-drive-errors\nmodel: sonnet\n---\nnew recovery safeguards\n",
        )
        self.write_file(
            workspace,
            ".codex/skills/fix-drive-errors/SKILL.md",
            "---\nname: fix-drive-errors\n---\nold workflow\n",
        )
        self.write_file(workspace, ".claude/skills/nosync/SKILL.md")

        problems: list[str] = []
        self.module.audit_parent_drive_skill_pairs(problems, workspace)

        self.assertIn(
            "Parent-Drive skill content drift after tool-specific frontmatter normalization: fix-drive-errors",
            problems,
        )
        self.assertIn("Parent-Drive skill lacks Codex counterpart: nosync", problems)

    def test_parent_drive_pair_in_sync_passes(self):
        workspace = self.make_parent_drive_workspace()
        self.write_file(
            workspace,
            ".claude/skills/nosync/SKILL.md",
            "---\nname: nosync\nargument-hint: <dir>\nmodel: sonnet\n---\nshared body\n",
        )
        self.write_file(
            workspace,
            ".codex/skills/nosync/SKILL.md",
            "---\nname: nosync\n---\nshared body\n",
        )

        problems: list[str] = []
        self.module.audit_parent_drive_skill_pairs(problems, workspace)

        self.assertEqual([], problems)

    def test_linked_skill_directories_are_not_owned(self):
        root = Path(tempfile.mkdtemp())
        self.addCleanup(lambda: shutil.rmtree(root, ignore_errors=True))
        skills = root / "repo" / "claude" / "skills"
        for directory in (skills / "own", root / "package" / "linked"):
            directory.mkdir(parents=True)
            (directory / "SKILL.md").write_text("---\nname: x\n---\n")
        (skills / "linked").symlink_to(root / "package" / "linked")

        self.assertEqual(self.module.owned_skill_names(skills), {"own"})

    def test_stale_skill_override_without_record_is_reported(self):
        home = Path(tempfile.mkdtemp())
        self.addCleanup(lambda: __import__("shutil").rmtree(home, ignore_errors=True))
        settings = home / ".claude" / "settings.json"
        settings.parent.mkdir(parents=True)
        settings.write_text(json.dumps({"skillOverrides": {"ghost-skill": "off"}}))

        problems: list[str] = []
        with (
            mock.patch.object(self.module, "disabled_skill_records", return_value={}),
            mock.patch.object(self.module, "native_disabled_skill_names", return_value=set()),
            mock.patch.object(self.module, "ROOT", home / "repo"),
            mock.patch("pathlib.Path.home", return_value=home),
        ):
            self.module.check_native_disabled_skills(problems)

        self.assertIn(
            "Claude skillOverrides off entry has no skills-disabled.json record: ghost-skill",
            problems,
        )

    def test_disabled_skill_overrides_are_read_from_files_claude_honors(self):
        home = Path(tempfile.mkdtemp())
        self.addCleanup(lambda: __import__("shutil").rmtree(home, ignore_errors=True))
        repo = home / "repo"
        user_settings = home / ".claude" / "settings.json"
        user_settings.parent.mkdir(parents=True)
        user_settings.write_text(json.dumps({"skillOverrides": {"user-skill": "off", "bundled-skill": "off"}}))
        project_settings = repo / ".claude" / "settings.local.json"
        project_settings.parent.mkdir(parents=True)
        project_settings.write_text(json.dumps({"skillOverrides": {"project-skill": "off"}}))
        # The user-level settings.local.json is never read by Claude Code, so an
        # override that lives only there must be reported, not accepted.
        (home / ".claude" / "settings.local.json").write_text(
            json.dumps({"skillOverrides": {"dead-skill": "off"}})
        )
        records = {"user-skill": {}, "project-skill": {}, "dead-skill": {}}

        problems: list[str] = []
        with (
            mock.patch.object(self.module, "disabled_skill_records", return_value=records),
            mock.patch.object(self.module, "native_disabled_skill_names", return_value={"bundled-skill"}),
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch("pathlib.Path.home", return_value=home),
        ):
            self.module.check_native_disabled_skills(problems)

        self.assertIn("Disabled skill missing Claude skillOverrides off entry: dead-skill", problems)
        self.assertIn(
            "Disabled skill override sits in user-level settings.local.json, which Claude never reads: dead-skill",
            problems,
        )
        self.assertFalse([p for p in problems if "user-skill" in p or "project-skill" in p or "bundled-skill" in p], problems)

    def test_parent_drive_absent_workspace_is_skipped(self):
        workspace = self.make_parent_drive_workspace()

        problems: list[str] = []
        self.module.audit_parent_drive_skill_pairs(problems, workspace)

        self.assertEqual([], problems)

    def make_project_local_pair(self, claude_body: str, codex_body: str, evals: tuple[str, str]):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        root = Path(temp.name)
        for side, body, evaluation in (
            (".claude", claude_body, evals[0]),
            (".codex", codex_body, evals[1]),
        ):
            skill = root / side / "skills" / "publish-dotfiles"
            (skill / "evals").mkdir(parents=True)
            (skill / "SKILL.md").write_text(body, encoding="utf-8")
            (skill / "evals" / "scenarios.md").write_text(evaluation, encoding="utf-8")
        return root

    CLAUDE_SKILL = (
        "---\nname: publish-dotfiles\ndescription: Guarded publication.\n"
        "user-invocable: true\nmodel: opus\n---\n\nBody.\n"
    )
    CODEX_SKILL = "---\nname: publish-dotfiles\ndescription: Guarded publication.\n---\n\nBody.\n"

    def test_project_local_publish_dotfiles_pair_is_registered(self):
        self.assertIn("publish-dotfiles", self.module.DOTFILES_PROJECT_LOCAL_SKILLS)

    def ignored_local_skills(self, agent_dir: str, present: set[str]) -> set[str]:
        """Listed skills git ignores, which only the main checkout holds."""
        return {
            name
            for name in self.module.DOTFILES_PROJECT_LOCAL_SKILLS - present
            if subprocess.run(
                ["git", "-C", str(DOTFILES), "check-ignore", "-q",
                 f"{agent_dir}/skills/{name}/SKILL.md"],
                check=False,
            ).returncode == 0
        }

    def test_dotfiles_project_local_allowlist_matches_actual_claude_skills(self):
        actual = {
            path.parent.name
            for path in (DOTFILES / ".claude/skills").glob("*/SKILL.md")
        }

        self.assertEqual(
            actual | self.ignored_local_skills(".claude", actual),
            self.module.DOTFILES_PROJECT_LOCAL_SKILLS,
        )

    def test_dotfiles_project_local_allowlist_matches_actual_codex_skills(self):
        actual = {
            path.parent.name
            for path in (DOTFILES / ".codex/skills").glob("*/SKILL.md")
        }

        self.assertEqual(
            actual | self.ignored_local_skills(".codex", actual),
            self.module.DOTFILES_PROJECT_LOCAL_SKILLS,
        )

    def test_default_project_local_documentation_owner_is_root_readme(self):
        repo = self.make_repo(["README.org"])

        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(
                {"README.org"}, "example", "skills", repo
            ),
        )
        problems = self.module.local_skill_readme_problems(
            {".claude/skills/example/SKILL.md"}, "example", "skills", repo
        )

        self.assertEqual(1, len(problems))
        self.assertIn("README.org", problems[0])
        self.assertNotIn("Skills section", problems[0])

    def test_lockfile_only_project_local_skill_change_needs_no_documentation(self):
        """A dependency bump has no behavior for the documentation owner to describe."""
        repo = self.make_repo(["README.org"])
        lockfiles = {
            ".claude/skills/example/package-lock.json",
            ".claude/skills/example/yarn.lock",
            ".codex/skills/example/package-lock.json",
        }

        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(lockfiles, "example", "skills", repo),
        )
        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(
                {".claude/programmatic-skills/example/uv.lock"},
                "example",
                "programmatic-skills",
                repo,
            ),
        )
        for other in (
            ".claude/skills/example/SKILL.md",
            # The guard checks a skill once, from whichever side it meets
            # first, so a file on the other side must still count.
            ".codex/skills/example/SKILL.md",
            # A manifest declares dependencies and scripts; it is not a lockfile.
            ".claude/skills/example/package.json",
            # A directory argument may stage more than the lockfile.
            ".claude/skills/example",
        ):
            with self.subTest(other=other):
                problems = self.module.local_skill_readme_problems(
                    lockfiles | {other}, "example", "skills", repo
                )
                self.assertEqual(1, len(problems))
                self.assertIn("README.org", problems[0])

    def test_guard_accepts_a_lockfile_only_project_local_skill_commit(self):
        skill_files = [
            f"{side}/skills/example/{name}"
            for side in (".claude", ".codex")
            for name in ("SKILL.md", "package-lock.json")
        ]
        repo = self.make_repo(["README.org", *skill_files])
        lockfiles = {path for path in skill_files if path.endswith(".json")}

        def guard(changed_paths: set[str]) -> list[str]:
            problems: list[str] = []
            self.module.guard_changed_paths(
                repo, changed_paths, changed_paths, changed_paths, problems,
                False, {}, {}, {}, {},
            )
            return problems

        self.assertEqual([], guard(lockfiles))
        self.assertIn(
            "README.org",
            "\n".join(guard(lockfiles | {".codex/skills/example/SKILL.md"})),
        )

    def subfolder_guard(self, repo: Path, changed: set[str], candidate: bool) -> list[str]:
        problems: list[str] = []
        tree = (
            self.module.CommitCandidateTree(repo, frozenset(changed), False)
            if candidate
            else None
        )
        self.module.guard_changed_paths(
            repo, changed, changed, changed, problems, False, {}, {}, {}, {},
            candidate_tree=tree,
        )
        return problems

    def test_guard_compares_skill_pairs_in_subfolders_at_any_depth(self):
        for project in ("macos", "projects/deep"):
            for skill_root in ("skills", "programmatic-skills"):
                pair = [
                    f"{project}/{side}/{skill_root}/example/SKILL.md"
                    for side in (".claude", ".codex")
                ]
                for edited, other in (pair, pair[::-1]):
                    for candidate in (False, True):
                        with self.subTest(edited=edited, candidate=candidate):
                            repo = self.make_repo(pair)
                            self.write_file(repo, edited, "new\n")
                            problems = self.subfolder_guard(repo, {edited}, candidate)
                            self.assertIn(
                                "without synchronized counterpart "
                                + other.removesuffix("/SKILL.md"),
                                "\n".join(problems),
                            )
                            self.write_file(repo, other, "new\n")
                            self.assertEqual(
                                [], self.subfolder_guard(repo, set(pair), candidate)
                            )

    def test_guard_allows_removing_both_copies_of_a_subfolder_skill(self):
        pair = {f"macos/{side}/skills/example/SKILL.md" for side in (".claude", ".codex")}
        repo = self.make_repo(sorted(pair))
        for path in pair:
            (repo / path).unlink()
        for candidate in (False, True):
            with self.subTest(candidate=candidate):
                self.assertEqual([], self.subfolder_guard(repo, pair, candidate))

    def test_audit_compares_subfolder_skill_pairs_and_ignores_bytecode(self):
        pair = [f"macos/{side}/skills/example/SKILL.md" for side in (".claude", ".codex")]
        repo = self.make_repo(pair)
        self.write_file(repo, "macos/.claude/skills/example/__pycache__/x.pyc")
        problems: list[str] = []
        with mock.patch.object(self.module, "ROOT", repo):
            self.module.audit_subfolder_skill_pairs(problems)
            self.assertEqual([], problems)
            self.write_file(repo, pair[0], "new\n")
            self.module.audit_subfolder_skill_pairs(problems)
        self.assertIn("macos: example", problems[0])

    def test_dependency_lockfile_names_match_the_readme_gates(self):
        """The README commit gates and this guard exempt the same lockfiles."""
        library = DOTFILES / "claude/hooks/lib-dependency-lockfiles.sh"
        result = subprocess.run(
            [
                "bash", "-c",
                'set -euo pipefail; source "$1"; '
                'printf "%s\\n" "${DEPENDENCY_LOCKFILE_NAMES[@]}"',
                "lockfile-names", str(library),
            ],
            capture_output=True,
            text=True,
            check=True,
        )
        shell_names = result.stdout.split()

        self.assertEqual(len(shell_names), len(set(shell_names)), shell_names)
        self.assertEqual(set(shell_names), set(self.module.DEPENDENCY_LOCKFILE_NAMES))

    def test_configured_manual_documentation_owner_must_change(self):
        repo = self.make_repo(["README.md"])
        self.write_file(repo, "docs/project-skills.org")
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": "docs/project-skills.org",
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )

        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(
                {"docs/project-skills.org"}, "example", "skills", repo
            ),
        )
        problems = self.module.local_skill_readme_problems(
            {"README.org"}, "example", "skills", repo
        )

        self.assertEqual(1, len(problems))
        self.assertIn("docs/project-skills.org", problems[0])
        self.assertNotIn("README.org Skills", problems[0])

    def test_manual_directory_owner_is_not_satisfied_by_a_changed_descendant(self):
        repo = self.make_repo(["README.md", ".claude/skills/example/SKILL.md"])
        owner = ".claude/skills"
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )

        problems = self.module.local_skill_readme_problems(
            {".claude/skills/example/SKILL.md"}, "example", "skills", repo
        )

        self.assertEqual(1, len(problems))
        self.assertIn(owner, problems[0])

    def test_missing_or_deleted_manual_owner_fails_even_when_named_as_changed(self):
        owner = "docs/project-skills.org"

        for state in ("missing", "deleted"):
            with self.subTest(state=state):
                repo = self.make_repo(["README.md"])
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                if state == "deleted":
                    self.write_file(repo, owner)
                    (repo / owner).unlink()

                problems = self.module.local_skill_readme_problems(
                    {owner}, "example", "skills", repo
                )

                self.assertEqual(1, len(problems))
                self.assertIn(owner, problems[0])

    def test_manual_owner_symlinks_fail_without_reading_external_content(self):
        owner = "docs/project-skills.org"

        for symlink_kind in ("owner", "folder"):
            with self.subTest(symlink_kind=symlink_kind):
                repo = self.make_repo(["README.md"])
                external = tempfile.TemporaryDirectory()
                self.addCleanup(external.cleanup)
                external_root = Path(external.name)
                external_owner = external_root / "project-skills.org"
                external_owner.write_text("external private content\n", encoding="utf-8")

                if symlink_kind == "owner":
                    (repo / "docs").mkdir()
                    (repo / owner).symlink_to(external_owner)
                else:
                    (repo / "docs").symlink_to(external_root, target_is_directory=True)

                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                original_read_text = Path.read_text

                def guarded_read_text(path: Path, *args, **kwargs):
                    if path.resolve(strict=False) == external_owner.resolve(strict=False):
                        raise AssertionError("external owner content was read")
                    return original_read_text(path, *args, **kwargs)

                with mock.patch.object(Path, "read_text", guarded_read_text):
                    problems = self.module.local_skill_readme_problems(
                        {owner}, "example", "skills", repo
                    )

                self.assertEqual(1, len(problems))
                self.assertIn(owner, problems[0])
                self.assertNotIn("symlink", problems[0].lower())
                self.assertNotIn(str(external_root), problems[0])

    def test_invalid_documentation_mode_defaults_to_manual(self):
        repo = self.make_repo(["README.md"])
        owner = "docs/project-skills.org"
        self.write_file(repo, owner)
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "automatic",
                    }
                }
            ),
        )

        problems = self.module.local_skill_readme_problems(
            {".claude/skills/example/SKILL.md"}, "example", "skills", repo
        )

        self.assertEqual(1, len(problems))
        self.assertIn(owner, problems[0])
        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(
                {owner}, "example", "skills", repo
            ),
        )

    def test_non_string_documentation_modes_default_to_manual(self):
        repo = self.make_repo(["README.md"])
        owner = "docs/project-skills.org"
        self.write_file(repo, owner)

        for mode in ([], {}, None, 1):
            with self.subTest(mode=mode):
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": mode,
                            }
                        }
                    ),
                )

                problems = self.module.local_skill_readme_problems(
                    {".claude/skills/example/SKILL.md"},
                    "example",
                    "skills",
                    repo,
                )

                self.assertEqual(1, len(problems))
                self.assertIn(owner, problems[0])

    def test_invalid_documentation_owner_fails_closed_to_root_readme(self):
        repo = self.make_repo(["README.org"])
        invalid_owners = (
            "",
            "/README.org",
            ".",
            "..",
            "docs/../README.org",
            "docs//README.org",
            "docs\\README.org",
            "C:/README.org",
            "C:README.org",
            "\\\\server\\share\\README.org",
        )

        for owner in invalid_owners:
            with self.subTest(owner=owner):
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "generated",
                            }
                        }
                    ),
                )

                problems = self.module.local_skill_readme_problems(
                    {"agents/skill-inventory.org"}, "example", "skills", repo
                )

                self.assertEqual(1, len(problems))
                self.assertIn("README.org", problems[0])
                self.assertEqual(
                    [],
                    self.module.local_skill_readme_problems(
                        {"README.org"}, "example", "skills", repo
                    ),
                )

    def test_dotfiles_linked_worktree_generated_owner_needs_no_noop_change(self):
        changed = {
            ".claude/skills/skill-audit/SKILL.md",
            ".codex/skills/skill-audit/SKILL.md",
        }

        self.assertTrue(self.module.same_git_repository(DOTFILES, self.module.ROOT))
        problems = self.module.local_skill_readme_problems(
            changed, "skill-audit", "skills", DOTFILES
        )

        self.assertEqual([], problems)

    def test_repository_identity_uses_real_common_git_directory(self):
        workspace = tempfile.TemporaryDirectory()
        self.addCleanup(workspace.cleanup)
        workspace_root = Path(workspace.name)
        primary = workspace_root / "primary"
        linked = workspace_root / "linked"
        foreign = workspace_root / "foreign"
        primary.mkdir()
        foreign.mkdir()
        for repo in (primary, foreign):
            self.run_git(repo, "init")
            self.run_git(repo, "config", "user.email", "test@example.com")
            self.run_git(repo, "config", "user.name", "Test User")
            self.write_file(repo, "README.md")
            self.run_git(repo, "add", "README.md")
            self.run_git(repo, "commit", "-m", "initial")
        self.run_git(primary, "worktree", "add", "--detach", str(linked), "HEAD")

        self.assertTrue(self.module.same_git_repository(primary, linked))
        self.assertFalse(self.module.same_git_repository(primary, foreign))

    def test_noncanonical_generated_mode_still_requires_configured_owner(self):
        repo = self.make_repo(["README.md"])
        owner = "agents/skill-inventory.org"
        self.write_file(repo, owner)
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "generated",
                    }
                }
            ),
        )

        problems = self.module.local_skill_readme_problems(
            {".claude/skills/example/SKILL.md"}, "example", "skills", repo
        )

        self.assertEqual(1, len(problems))
        self.assertIn(owner, problems[0])
        self.assertEqual(
            [],
            self.module.local_skill_readme_problems(
                {owner}, "example", "skills", repo
            ),
        )

    def test_all_local_skill_guard_branches_use_the_repo_documentation_owner(self):
        owner = "docs/project-skills.org"
        cases = (
            (".claude", "skills"),
            (".codex", "skills"),
            (".claude", "programmatic-skills"),
            (".codex", "programmatic-skills"),
        )

        for side, skill_root in cases:
            with self.subTest(side=side, skill_root=skill_root):
                claude_skill = f".claude/{skill_root}/example/SKILL.md"
                codex_skill = f".codex/{skill_root}/example/SKILL.md"
                repo = self.make_repo(["README.md", claude_skill, codex_skill])
                self.write_file(repo, owner)
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                changed_skill = f"{side}/{skill_root}/example/SKILL.md"
                changed_paths = {changed_skill, owner}
                problems: list[str] = []

                with mock.patch.object(
                    self.module,
                    "local_skill_readme_problems",
                    wraps=self.module.local_skill_readme_problems,
                ) as documentation_check:
                    self.module.guard_changed_paths(
                        repo,
                        changed_paths,
                        changed_paths,
                        changed_paths,
                        problems,
                        False,
                        {},
                        {},
                        {},
                        {},
                    )

                self.assertEqual([], problems)
                documentation_check.assert_called_once_with(
                    changed_paths, "example", skill_root, repo
                )

                problems = []
                skill_only = {changed_skill}
                self.module.guard_changed_paths(
                    repo,
                    skill_only,
                    skill_only,
                    skill_only,
                    problems,
                    False,
                    {},
                    {},
                    {},
                    {},
                )

                self.assertIn(owner, "\n".join(problems))

    def test_staged_local_skill_guards_require_the_real_manual_owner_file(self):
        owner = "docs/project-skills.org"
        cases = (
            (".claude", "skills"),
            (".codex", "skills"),
            (".claude", "programmatic-skills"),
            (".codex", "programmatic-skills"),
        )

        for side, skill_root in cases:
            with self.subTest(side=side, skill_root=skill_root):
                changed_skill = f"{side}/{skill_root}/example/SKILL.md"
                counterpart_side = ".codex" if side == ".claude" else ".claude"
                counterpart_skill = (
                    f"{counterpart_side}/{skill_root}/example/SKILL.md"
                )
                repo = self.make_repo(
                    [
                        "README.md",
                        changed_skill,
                        counterpart_skill,
                        owner,
                        "ai-config-sync.json",
                    ]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(
                    repo,
                    "add",
                    "-f",
                    "--",
                    "ai-config-sync.json",
                    changed_skill,
                    counterpart_skill,
                )
                self.run_git(repo, "commit", "-m", "configure documentation owner")
                self.write_file(repo, changed_skill, "updated skill\n")
                self.write_file(repo, counterpart_skill, "updated skill\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(
                    repo,
                    "add",
                    "-f",
                    "--",
                    changed_skill,
                    counterpart_skill,
                    owner,
                )
                payload = {
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                }

                def guard_output() -> str:
                    output = io.StringIO()
                    with (
                        mock.patch.object(self.module, "read_input_json", return_value=payload),
                        redirect_stdout(output),
                    ):
                        self.module.guard_commit()
                    return output.getvalue()

                self.assertEqual(
                    {changed_skill, counterpart_skill, owner},
                    self.module.staged_paths(repo),
                )
                self.assertEqual("", guard_output())

                self.run_git(repo, "restore", "--staged", "--", owner)
                self.assertEqual(
                    {changed_skill, counterpart_skill},
                    self.module.staged_paths(repo),
                )
                omitted_output = guard_output()
                self.assertTrue(omitted_output)
                self.assertIn(owner, omitted_output)

                (repo / owner).unlink()
                self.run_git(repo, "add", "-u", "--", owner)
                self.write_file(repo, owner, "unstaged regular replacement\n")
                self.assertEqual(
                    {changed_skill, counterpart_skill, owner},
                    self.module.staged_paths(repo),
                )
                deleted_output = guard_output()
                self.assertTrue(deleted_output)
                self.assertIn(owner, deleted_output)

    def test_staged_owner_symlinks_cannot_be_hidden_by_unstaged_regular_files(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        owner = "docs/project-skills.org"

        for symlink_kind in ("owner", "parent"):
            with self.subTest(symlink_kind=symlink_kind):
                repo = self.make_repo(
                    [
                        "README.md",
                        claude_skill,
                        codex_skill,
                        owner,
                        "ai-config-sync.json",
                    ]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure documentation owner")
                self.write_file(repo, claude_skill, "updated skill\n")
                self.write_file(repo, codex_skill, "updated skill\n")
                self.run_git(repo, "add", claude_skill, codex_skill)

                external = tempfile.TemporaryDirectory()
                self.addCleanup(external.cleanup)
                external_root = Path(external.name)
                external_owner = external_root / "project-skills.org"
                external_owner.write_text("external private content\n", encoding="utf-8")
                (repo / owner).unlink()
                if symlink_kind == "owner":
                    (repo / owner).symlink_to(external_owner)
                    self.run_git(repo, "add", "-f", "--", owner)
                    (repo / owner).unlink()
                else:
                    (repo / "docs").rmdir()
                    (repo / "docs").symlink_to(external_root, target_is_directory=True)
                    self.run_git(repo, "add", "-A", "--", "docs")
                    (repo / "docs").unlink()
                    (repo / "docs").mkdir()
                self.write_file(repo, owner, "unstaged regular replacement\n")
                output = io.StringIO()
                original_read_text = Path.read_text

                def guarded_read_text(path: Path, *args, **kwargs):
                    if path.resolve(strict=False) == external_owner.resolve(strict=False):
                        raise AssertionError("external owner content was read")
                    return original_read_text(path, *args, **kwargs)

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    mock.patch.object(Path, "read_text", guarded_read_text),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn(owner, output.getvalue())

    def test_update_add_does_not_plan_an_untracked_owner(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        repo = self.make_repo(
            [claude_skill, codex_skill, "ai-config-sync.json"]
        )
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )
        self.run_git(repo, "add", "ai-config-sync.json")
        self.run_git(repo, "commit", "-m", "configure owner")
        self.write_file(repo, claude_skill, "version two\n")
        self.write_file(repo, codex_skill, "version two\n")
        self.run_git(repo, "add", claude_skill, codex_skill)
        self.write_file(repo, owner, "untracked documentation\n")
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": f"git add -u -- {owner} && git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue())
        self.assertIn(owner, output.getvalue())

    def test_staged_manifest_controls_owner_despite_unstaged_manifest_change(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        manifest = "ai-config-sync.json"
        owner_a = "docs/owner-a.org"
        owner_b = "docs/owner-b.org"
        repo = self.make_repo(
            ["README.md", claude_skill, codex_skill, owner_a, owner_b, manifest]
        )
        staged_manifest = {
            "policy": {
                "project_local_documentation_owner": owner_a,
                "project_local_documentation_mode": "manual",
            }
        }
        working_manifest = {
            "policy": {
                "project_local_documentation_owner": owner_b,
                "project_local_documentation_mode": "manual",
            }
        }
        self.write_file(repo, manifest, json.dumps(staged_manifest))
        self.run_git(repo, "add", manifest)
        self.write_file(repo, manifest, json.dumps(working_manifest))
        self.write_file(repo, claude_skill, "updated skill\n")
        self.write_file(repo, codex_skill, "updated skill\n")
        self.write_file(repo, owner_b, "updated owner B\n")
        self.run_git(repo, "add", claude_skill, codex_skill, owner_b)
        payload = {
            "tool_input": {
                "command": "git commit -m test",
                "cwd": str(repo),
            }
        }

        def guard_output() -> str:
            output = io.StringIO()
            with (
                mock.patch.object(self.module, "read_input_json", return_value=payload),
                redirect_stdout(output),
            ):
                self.module.guard_commit()
            return output.getvalue()

        blocked = guard_output()
        self.assertTrue(blocked)
        self.assertIn(owner_a, blocked)
        self.assertNotIn(f"documentation owner {owner_b}", blocked)

        self.write_file(repo, owner_a, "updated owner A\n")
        self.run_git(repo, "add", owner_a)

        self.assertEqual("", guard_output())

    def test_unstaged_single_agent_opt_out_does_not_change_candidate_policy(self):
        skill = ".claude/skills/example/SKILL.md"
        manifest = "ai-config-sync.json"
        owner = "docs/project-skills.org"
        repo = self.make_repo(["README.md", skill, owner, manifest])
        staged_manifest = {
            "policy": {
                "project_local_documentation_owner": owner,
                "project_local_documentation_mode": "manual",
            }
        }
        working_manifest = {
            **staged_manifest,
            "local": {"skills": "claude-only"},
        }
        self.write_file(repo, manifest, json.dumps(staged_manifest))
        self.run_git(repo, "add", manifest)
        self.write_file(repo, manifest, json.dumps(working_manifest))
        self.write_file(repo, skill, "updated skill\n")
        self.run_git(repo, "add", skill)
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            mock.patch.object(
                self.module, "local_skill_sync_problems", return_value=[]
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue())
        self.assertIn(owner, output.getvalue())

    def test_one_shot_add_and_commit_uses_planned_manifest_and_owner(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        manifest = "ai-config-sync.json"
        owner = "docs/project-skills.org"
        repo = self.make_repo(
            ["README.md", claude_skill, codex_skill, owner, manifest]
        )
        self.write_file(
            repo,
            manifest,
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )
        self.write_file(repo, claude_skill, "updated skill\n")
        self.write_file(repo, codex_skill, "updated skill\n")
        self.write_file(repo, owner, "updated documentation\n")
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": (
                            f"git add -- {manifest} {claude_skill} {codex_skill} {owner} "
                            "&& git commit -m test"
                        ),
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertEqual("", output.getvalue())

    def test_nonstaging_or_excluding_add_does_not_plan_documentation_owner(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        commands = (
            f"git add --dry-run -- {owner} && git commit -m test",
            f"git add {owner} --dry-run && git commit -m test",
            f"git add {owner} --refresh && git commit -m test",
            "git add --pathspec-from-file=paths.txt && git commit -m test",
            f"git add -- . ':(exclude){owner}' && git commit -m test",
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo(
                    [
                        "README.md",
                        claude_skill,
                        codex_skill,
                        owner,
                        "ai-config-sync.json",
                    ]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.write_file(repo, "paths.txt", owner + "\n")
                self.run_git(repo, "add", claude_skill, codex_skill)
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn(owner, output.getvalue())
                if "pathspec" in command or "exclude" in command:
                    self.assertIn("Cannot safely model", output.getvalue())

    def test_unsupported_commit_content_modes_are_blocked_explicitly(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        commands = (
            f"git commit --include {claude_skill} {codex_skill} -m test",
            "git commit --patch -m test",
            "git commit --pathspec-from-file=paths.txt -m test",
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo([claude_skill, codex_skill])
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, "paths.txt", claude_skill + "\n")
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("Cannot safely model git commit", output.getvalue())

    def test_selected_commit_uses_worktree_pair_and_excludes_staged_changes(self):
        claude = ".claude/skills/example/SKILL.md"
        codex = ".codex/skills/example/SKILL.md"
        for mode in ("--only", ""):
            with self.subTest(mode=mode):
                repo = self.make_repo([claude, codex, "unrelated.el"]).resolve()
                self.write_file(repo, "unrelated.el", "staged unrelated\n")
                self.run_git(repo, "add", "unrelated.el")
                self.write_file(repo, claude, "paired version two\n")
                self.write_file(repo, codex, "paired version two\n")
                index_before = (repo / ".git/index").read_bytes()
                head_based = set()
                paths, _, problems = self.module.command_paths_and_commit_repos(
                    f"git commit {mode} -m test -- {claude} {codex}", repo,
                    head_based_repos=head_based,
                )
                self.assertFalse(problems[repo])
                self.assertIn(repo, head_based)
                tree = self.module.CommitCandidateTree(repo, frozenset(paths[repo]), True)
                self.assertEqual(tree.read_regular_file(claude), "paired version two\n")
                expected = self.module.git_text(["show", "HEAD:unrelated.el"], repo)
                self.assertEqual(tree.read_regular_file("unrelated.el"), expected)
                self.assertEqual((repo / ".git/index").read_bytes(), index_before)
                self.run_git(repo, "commit", "--only", "-m", "selected", "--", claude, codex)
                self.assertEqual(
                    self.module.git_text(["show", f"HEAD:{claude}"], repo),
                    tree.read_regular_file(claude),
                )
                self.assertEqual(self.module.git_text(["show", "HEAD:unrelated.el"], repo), expected)
                self.assertEqual(self.module.staged_paths(repo), {"unrelated.el"})

    def test_selected_commit_cannot_borrow_staged_counterpart(self):
        claude = ".claude/skills/example/SKILL.md"
        codex = ".codex/skills/example/SKILL.md"
        repo = self.make_repo([claude, codex])
        for path in (claude, codex):
            self.write_file(repo, path, "version two\n")
        self.run_git(repo, "add", codex)
        output = io.StringIO()
        with mock.patch.object(self.module, "read_input_json", return_value={
            "tool_input": {"command": f"git commit --only -m test -- {claude}", "cwd": str(repo)}
        }), redirect_stdout(output):
            self.module.guard_commit()
        self.assertIn("counterpart", output.getvalue())

    def test_selected_directory_excludes_untracked_but_includes_staged_new(self):
        repo = self.make_repo(["selected/tracked.sh", "other.el"]).resolve()
        self.write_file(repo, "selected/tracked.sh", "updated\n")
        self.write_file(repo, "selected/staged.sh", "new staged\n")
        self.write_file(repo, "selected/untracked.sh", "not selected by git\n")
        self.write_file(repo, "other.el", "unrelated staged\n")
        self.run_git(repo, "add", "selected/staged.sh", "other.el")
        paths, _, problems = self.module.command_paths_and_commit_repos(
            "git commit --only -m directory -- selected", repo
        )
        self.assertFalse(problems[repo])
        self.assertEqual(paths[repo], {"selected/tracked.sh", "selected/staged.sh"})
        tree = self.module.CommitCandidateTree(repo, frozenset(paths[repo]), True)
        self.assertFalse(tree.path_exists("selected/untracked.sh"))
        expected = tree.regular_files_under("selected")
        self.run_git(repo, "commit", "--only", "-m", "directory", "--", "selected")
        actual = set(self.module.git_lines(["ls-tree", "-r", "--name-only", "HEAD", "--", "selected"], repo))
        self.assertEqual(actual, expected)
        self.assertEqual(self.module.staged_paths(repo), {"other.el"})

    def test_only_amend_without_paths_uses_unchanged_head(self):
        repo = self.make_repo(["unrelated.el"]).resolve()
        self.write_file(repo, "unrelated.el", "staged\n")
        self.run_git(repo, "add", "unrelated.el")
        head_based = set()
        paths, _, problems = self.module.command_paths_and_commit_repos(
            "git commit --only --amend --no-edit", repo, head_based_repos=head_based
        )
        self.assertEqual(paths[repo], set())
        self.assertFalse(problems[repo])
        self.assertIn(repo, head_based)

    def test_selected_commit_blocks_unreadable_or_malformed_head(self):
        repo = self.make_repo(["selected.sh"])
        self.write_file(repo, "selected.sh", "changed\n")
        real_run_git = self.module.run_git
        for returncode, stdout in ((1, ""), (0, "malformed\0")):
            with self.subTest(returncode=returncode):
                def run_git(args, root=self.module.ROOT):
                    if args == ["ls-tree", "-r", "-z", "HEAD"]:
                        return subprocess.CompletedProcess(args, returncode, stdout, "private diagnostic")
                    return real_run_git(args, root)
                output = io.StringIO()
                with mock.patch.object(self.module, "run_git", side_effect=run_git), \
                     mock.patch.object(self.module, "read_input_json", return_value={
                         "tool_input": {"command": "git commit --only -m test -- selected.sh", "cwd": str(repo)}
                     }), redirect_stdout(output):
                    self.module.guard_commit()
                self.assertIn('"permissionDecision": "deny"', output.getvalue())
                self.assertIn("HEAD for selected commit paths", output.getvalue())
                self.assertNotIn("private diagnostic", output.getvalue())

    def test_selected_candidate_docs_ignore_unrelated_bad_index(self):
        repo = self.make_candidate_docs_repo()
        self.write_file(repo, "README.org", "* forbidden\n")
        self.run_git(repo, "add", "README.org")
        self.write_file(repo, "claude/README.org", "updated clean docs\n")
        index_before = (repo / ".git/index").read_bytes()
        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"claude/README.org"}), True)
            )
        self.assertEqual([], problems)
        self.assertEqual((repo / ".git/index").read_bytes(), index_before)
        self.write_file(repo, "claude/README.org", "* forbidden\n")
        with mock.patch.object(self.module, "ROOT", repo):
            problems = self.module.candidate_documentation_audit_problems(
                self.module.CommitCandidateTree(repo, frozenset({"claude/README.org"}), True)
            )
        self.assertEqual(["bad candidate docs"], problems)

    def test_redirections_are_not_mistaken_for_commit_pathspecs(self):
        commands = (
            "git commit -m test 2>&1 | tail -5",
            "git commit -m test > /dev/null",
            "git commit -m test 2>/dev/null",
            "git commit -m test >out.txt 2>&1",
            "git commit -m test 2>&1; git status --short",
        )

        for command in commands:
            with self.subTest(command=command):
                segments = self.module.shell_segments_with_connectors(
                    self.module.shell_tokens(command)
                )
                args = next(
                    segment[2:]
                    for _, segment in segments
                    if segment[:2] == ["git", "commit"]
                )
                self.assertEqual(args, ["-m", "test"])
                self.assertIsNone(self.module.commit_content_problem(args))

    def test_heredoc_bodies_are_not_lexed_as_shell_source(self):
        """A commit message is data, not shell source.

        An apostrophe or a double quote in the body used to toggle shlex's quote
        state, splitting the -m value across two tokens so the second looked like
        a positional pathspec.
        """
        message = (
            "mentions: reject truncated tool calls\n"
            "\n"
            '- The account-quality call defaulted rationale to "".\n'
            "- same_story read a missing field through .get's default, and\n"
            '  False means "different stories", so dedup silently stopped.\n'
        )
        command = (
            "git add -A && git commit -q -m \"$(cat <<'EOF'\n"
            + message
            + "EOF\n)\" && git log --oneline -1"
        )

        segments = self.module.shell_segments_with_connectors(
            self.module.shell_tokens(command)
        )
        args = next(
            segment[2:]
            for _, segment in segments
            if segment[:2] == ["git", "commit"]
        )
        self.assertEqual(args[:2], ["-q", "-m"])
        self.assertEqual(len(args), 3, f"message split into {args[2:]!r}")
        self.assertIsNone(self.module.commit_content_problem(args))

    def test_heredoc_body_does_not_break_the_add_commit_chain(self):
        """Writing a message file first must not look like an interrupted chain.

        The body's own words used to arrive as bogus non-git segments, which made
        the add -> commit chain look like something ran in between it.
        """
        command = (
            "cat > /tmp/msg.txt <<'EOF'\n"
            "subject line\n"
            "\n"
            "body with an apostrophe's quote\n"
            "EOF\n"
            "git add README.md && git commit -q -F /tmp/msg.txt"
        )

        segments = self.module.shell_segments_with_connectors(
            self.module.shell_tokens(command)
        )
        git_segments = [segment for _, segment in segments if segment[:1] == ["git"]]
        self.assertEqual(
            git_segments,
            [
                ["git", "add", "README.md"],
                ["git", "commit", "-q", "-F", "/tmp/msg.txt"],
            ],
        )

    def test_strip_heredocs_leaves_herestrings_and_plain_redirects(self):
        self.assertEqual(
            self.module.strip_heredocs("git commit -m test <<<word"),
            "git commit -m test <<<word",
        )
        self.assertEqual(
            self.module.strip_heredocs("git commit -F msg.txt < in.txt"),
            "git commit -F msg.txt < in.txt",
        )

    def test_strip_heredocs_handles_tab_stripping_and_two_on_one_line(self):
        command = "cat <<-A > x <<B\n\tfirst\n\tA\nsecond\nB\ngit status"
        self.assertEqual(
            self.module.strip_heredocs(command).split("\n")[-1], "git status"
        )

    def test_unmodellable_command_is_allowed_without_a_guarded_surface(self):
        """Refusing a command the guard cannot model only helps if it protects parity.

        A repo carrying no paired Claude/Codex surface has none to protect, so the
        refusal was pure cost.
        """
        repo = self.make_repo(["README.md"])
        self.write_file(repo, "README.md", "changed\n")
        command = (
            "D=/tmp/x && cat > $D/msg.txt <<'EOF'\n"
            "subject\n"
            "EOF\n"
            "git add README.md && git commit -q -F $D/msg.txt"
        )

        output = io.StringIO()
        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": command, "cwd": str(repo)}},
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertEqual(output.getvalue(), "")

    def test_unmodellable_command_still_blocks_with_a_guarded_surface(self):
        repo = self.make_repo(["README.md"])
        self.write_file(repo, "README.md", "changed\n")
        self.write_file(repo, ".claude/skills/demo/SKILL.md", "name: demo\n")
        command = (
            "D=/tmp/x && cat > $D/msg.txt <<'EOF'\n"
            "subject\n"
            "EOF\n"
            "git add README.md && git commit -q -F $D/msg.txt"
        )

        output = io.StringIO()
        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={"tool_input": {"command": command, "cwd": str(repo)}},
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertIn("deterministic", output.getvalue())

    def test_commit_all_with_attached_message_uses_working_candidate(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for command in ("git commit -am test", "git commit -amtest"):
            with self.subTest(command=command):
                repo = self.make_repo(
                    ["README.org", claude_skill, codex_skill]
                )
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, "README.org", "updated documentation\n")
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertEqual("", output.getvalue())

    def test_unreliable_add_commit_ordering_is_blocked_explicitly(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        add = f"git add -- {claude_skill} {codex_skill} {owner}"
        commands = (
            f"{add}; git commit -m test",
            f"{add} || true; git commit -m test",
            f"{add} && touch intervening && git commit -m test",
            f"{add} && git reset -- {owner} && git commit -m test",
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo(
                    [claude_skill, codex_skill, owner, "ai-config-sync.json"]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("Cannot safely model", output.getvalue())

    def test_boolean_add_alternatives_are_blocked_explicitly(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        commands = (
            (
                f"git add --dry-run -- {owner} || git add -- {owner} "
                "&& git commit -m test"
            ),
            (
                f"git add -- {owner} || git add -- {owner} "
                "&& git commit -m test"
            ),
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo(
                    [claude_skill, codex_skill, owner, "ai-config-sync.json"]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(repo, "add", claude_skill, codex_skill)
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("Cannot safely model git add content", output.getvalue())

    def test_ignore_removal_add_modes_are_blocked_explicitly(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for option in ("--ignore-removal", "--no-all"):
            with self.subTest(option=option):
                repo = self.make_repo(
                    [claude_skill, codex_skill, owner, "ai-config-sync.json"]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                (repo / claude_skill).unlink()
                self.write_file(repo, owner, "updated documentation\n")
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": (
                                    f"git add {option} -- {claude_skill} {owner} "
                                    "&& git commit -m test"
                                ),
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn(f"git add option {option}", output.getvalue())

    def test_newline_add_commit_chains_are_detected_and_blocked(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for separator in ("\n", "\r\n"):
            with self.subTest(separator=repr(separator)):
                repo = self.make_repo(
                    [claude_skill, codex_skill, owner, "ai-config-sync.json"]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(repo, "add", claude_skill, codex_skill)
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": (
                                    f"git add -- {owner}{separator}git commit -m test"
                                ),
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("Cannot safely model git add content", output.getvalue())

                output = io.StringIO()
                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": (
                                    f"git add -- {owner} &&{separator}"
                                    "git commit -m test"
                                ),
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertEqual("", output.getvalue())

    def test_quoted_newline_in_commit_message_is_not_a_shell_separator(self):
        owner = "README.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        repo = self.make_repo([owner, claude_skill, codex_skill])
        self.write_file(repo, claude_skill, "version two\n")
        self.write_file(repo, codex_skill, "version two\n")
        self.write_file(repo, owner, "updated documentation\n")
        self.run_git(repo, "add", owner, claude_skill, codex_skill)
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m 'line one\nline two'",
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertEqual("", output.getvalue())

    def test_safe_git_command_wrappers_still_run_candidate_validation(self):
        owner = "README.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for wrapper in ("command", "env"):
            with self.subTest(wrapper=wrapper):
                repo = self.make_repo([owner, claude_skill, codex_skill])
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(repo, "add", owner, claude_skill)
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": f"{wrapper} git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("content drift", output.getvalue())

    def test_unsafe_git_command_wrappers_are_blocked_explicitly(self):
        commands = (
            "env GIT_INDEX_FILE=/tmp/other-index git commit -m test",
            "env -i git commit -m test",
            "env -S 'git commit -m test'",
            "env -S 'NAME=value git commit -m test'",
            "env -S '-i git commit -m test'",
            "env --split-string='-u NAME git commit -m test'",
            "env --split-string 'git commit -m test'",
            "env --split-string='git commit -m test'",
            "command -p git commit -m test",
            "GIT_WORK_TREE=/tmp/other-tree git commit -m test",
            "GIT_INDEX_FILE=/tmp/git git commit -m test",
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo(["README.md"])
                output = io.StringIO()
                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {"command": command, "cwd": str(repo)}
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("wrapped git commit", output.getvalue())

    def test_env_split_string_does_not_false_match_git_arguments(self):
        commands = (
            "env -S 'printf git commit'",
            "env -S 'NAME=value printf git commit'",
        )

        for command in commands:
            with self.subTest(command=command):
                repo = self.make_repo(["README.md"])
                output = io.StringIO()
                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": command,
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertEqual("", output.getvalue())

    def test_staged_skill_drift_cannot_be_hidden_by_unstaged_counterpart(self):
        owner = "docs/project-skills.org"
        cases = (
            ("skills", ".claude", ".codex"),
            ("skills", ".codex", ".claude"),
            ("programmatic-skills", ".claude", ".codex"),
            ("programmatic-skills", ".codex", ".claude"),
        )

        for skill_root, staged_side, unstaged_side in cases:
            with self.subTest(
                skill_root=skill_root,
                staged_side=staged_side,
            ):
                staged_skill = f"{staged_side}/{skill_root}/example/SKILL.md"
                unstaged_skill = f"{unstaged_side}/{skill_root}/example/SKILL.md"
                repo = self.make_repo(
                    [
                        "README.md",
                        staged_skill,
                        unstaged_skill,
                        owner,
                        "ai-config-sync.json",
                    ]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(
                    repo,
                    "add",
                    "-f",
                    "--",
                    "ai-config-sync.json",
                    staged_skill,
                    unstaged_skill,
                )
                self.run_git(repo, "commit", "-m", "configure owner")
                self.write_file(repo, staged_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(repo, "add", "-f", "--", staged_skill, owner)
                self.write_file(repo, unstaged_skill, "version two\n")
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("content drift", output.getvalue())

    def test_staged_aux_drift_cannot_be_hidden_by_unstaged_counterpart(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        claude_aux = ".claude/skills/example/evals/scenarios.md"
        codex_aux = ".codex/skills/example/evals/scenarios.md"
        repo = self.make_repo(
            [
                "README.md",
                claude_skill,
                codex_skill,
                claude_aux,
                codex_aux,
                owner,
                "ai-config-sync.json",
            ]
        )
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )
        self.run_git(repo, "add", "ai-config-sync.json")
        self.run_git(repo, "commit", "-m", "configure owner")
        (repo / claude_aux).write_bytes(b"\xff\x00candidate auxiliary\n")
        self.write_file(repo, owner, "updated documentation\n")
        self.run_git(repo, "add", claude_aux, owner)
        (repo / codex_aux).write_bytes(b"\xff\x00candidate auxiliary\n")
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue())
        self.assertIn("Auxiliary project-local skill file drift", output.getvalue())

    def test_staged_skill_deletion_cannot_be_hidden_by_unstaged_replacement(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        repo = self.make_repo(
            ["README.md", claude_skill, codex_skill, owner, "ai-config-sync.json"]
        )
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps(
                {
                    "policy": {
                        "project_local_documentation_owner": owner,
                        "project_local_documentation_mode": "manual",
                    }
                }
            ),
        )
        self.run_git(repo, "add", "ai-config-sync.json")
        self.run_git(repo, "commit", "-m", "configure owner")
        (repo / claude_skill).unlink()
        self.write_file(repo, owner, "updated documentation\n")
        self.run_git(repo, "add", "-u", claude_skill)
        self.run_git(repo, "add", owner)
        self.write_file(repo, claude_skill, "body\n")
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue())
        self.assertIn("Missing Claude project-local skill file", output.getvalue())

    def test_candidate_manifest_requires_top_level_json_object(self):
        owner = "README.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for value in ([], "not an object", 7):
            with self.subTest(value=value):
                repo = self.make_repo(
                    [owner, claude_skill, codex_skill, "ai-config-sync.json"]
                )
                self.write_file(repo, "ai-config-sync.json", json.dumps(value))
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(
                    repo,
                    "add",
                    "ai-config-sync.json",
                    claude_skill,
                    codex_skill,
                    owner,
                )
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("top-level JSON object", output.getvalue())

    def test_candidate_manifest_rejects_malformed_list_sections(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"

        for value in ({"skills": {}}, {"skills": [7]}):
            with self.subTest(value=value):
                repo = self.make_repo(
                    ["README.org", claude_skill, codex_skill, "ai-config-sync.json"]
                )
                self.write_file(repo, "ai-config-sync.json", json.dumps(value))
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, "README.org", "updated documentation\n")
                self.run_git(
                    repo,
                    "add",
                    "ai-config-sync.json",
                    claude_skill,
                    codex_skill,
                    "README.org",
                )
                output = io.StringIO()

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("section skills", output.getvalue())

    def test_present_nonregular_or_binary_candidate_manifest_blocks(self):
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        manifest = "ai-config-sync.json"

        for state in ("symlink", "binary"):
            with self.subTest(state=state):
                repo = self.make_repo(
                    ["README.org", claude_skill, codex_skill, manifest]
                )
                self.write_file(repo, claude_skill, "version two\n")
                self.write_file(repo, codex_skill, "version two\n")
                self.write_file(repo, "README.org", "updated documentation\n")
                manifest_path = repo / manifest
                manifest_path.unlink()
                external = tempfile.TemporaryDirectory()
                self.addCleanup(external.cleanup)
                external_manifest = Path(external.name) / "manifest.json"
                external_manifest.write_text("{}\n", encoding="utf-8")
                if state == "symlink":
                    manifest_path.symlink_to(external_manifest)
                else:
                    manifest_path.write_bytes(b"\xff\xfe\x00not utf-8")
                self.run_git(
                    repo,
                    "add",
                    "README.org",
                    claude_skill,
                    codex_skill,
                    manifest,
                )
                output = io.StringIO()
                original_read_bytes = Path.read_bytes

                def guarded_read_bytes(path: Path, *args, **kwargs):
                    if path.resolve(strict=False) == external_manifest.resolve():
                        raise AssertionError("external manifest content was read")
                    return original_read_bytes(path, *args, **kwargs)

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    mock.patch.object(Path, "read_bytes", guarded_read_bytes),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                expected = "regular file" if state == "symlink" else "UTF-8"
                self.assertIn(expected, output.getvalue())

    def test_touched_global_binary_manifest_blocks_without_decode_error(self):
        manifest = "ai-config-sync.json"
        repo = self.make_repo([manifest])
        (repo / manifest).write_bytes(b"\xff\xfe\x00not utf-8")
        self.run_git(repo, "add", manifest)
        output = io.StringIO()

        with (
            mock.patch.object(self.module, "ROOT", repo),
            mock.patch.object(self.module, "MANIFEST_PATH", repo / manifest),
            mock.patch.object(
                self.module,
                "PRIVATE_MANIFEST_PATH",
                repo / "ai-config-sync.private.json",
            ),
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            mock.patch.object(self.module, "audit_problems", return_value=[]),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertTrue(output.getvalue())
        self.assertIn("UTF-8", output.getvalue())

    def test_candidate_auxiliary_symlinks_are_rejected_without_target_reads(self):
        owner = "docs/project-skills.org"
        claude_skill = ".claude/skills/example/SKILL.md"
        codex_skill = ".codex/skills/example/SKILL.md"
        claude_aux = ".claude/skills/example/evals/scenarios.md"
        codex_aux = ".codex/skills/example/evals/scenarios.md"

        for targets_match in (True, False):
            with self.subTest(targets_match=targets_match):
                repo = self.make_repo(
                    [claude_skill, codex_skill, owner, "ai-config-sync.json"]
                )
                self.write_file(
                    repo,
                    "ai-config-sync.json",
                    json.dumps(
                        {
                            "policy": {
                                "project_local_documentation_owner": owner,
                                "project_local_documentation_mode": "manual",
                            }
                        }
                    ),
                )
                self.run_git(repo, "add", "ai-config-sync.json")
                self.run_git(repo, "commit", "-m", "configure owner")
                external = tempfile.TemporaryDirectory()
                self.addCleanup(external.cleanup)
                external_root = Path(external.name)
                first_target = external_root / "first.md"
                second_target = external_root / "second.md"
                first_target.write_text("private first\n", encoding="utf-8")
                second_target.write_text("private second\n", encoding="utf-8")
                for rel, target in (
                    (claude_aux, first_target),
                    (codex_aux, first_target if targets_match else second_target),
                ):
                    path = repo / rel
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.symlink_to(target)
                self.write_file(repo, owner, "updated documentation\n")
                self.run_git(repo, "add", claude_aux, codex_aux, owner)
                output = io.StringIO()
                original_read_bytes = Path.read_bytes

                def guarded_read_bytes(path: Path, *args, **kwargs):
                    if path.resolve(strict=False) in {
                        first_target.resolve(),
                        second_target.resolve(),
                    }:
                        raise AssertionError("external auxiliary content was read")
                    return original_read_bytes(path, *args, **kwargs)

                with (
                    mock.patch.object(
                        self.module,
                        "read_input_json",
                        return_value={
                            "tool_input": {
                                "command": "git commit -m test",
                                "cwd": str(repo),
                            }
                        },
                    ),
                    mock.patch.object(Path, "read_bytes", guarded_read_bytes),
                    redirect_stdout(output),
                ):
                    self.module.guard_commit()

                self.assertTrue(output.getvalue())
                self.assertIn("Auxiliary project-local skill file is not regular", output.getvalue())

    def test_local_single_agent_skill_opt_out_still_skips_pair_and_docs_guards(self):
        skill = ".claude/skills/example/SKILL.md"
        repo = self.make_repo(["README.md", skill, "ai-config-sync.json"])
        self.write_file(
            repo,
            "ai-config-sync.json",
            json.dumps({"local": {"skills": "claude-only"}}),
        )
        self.run_git(repo, "add", "ai-config-sync.json")
        self.run_git(repo, "commit", "-m", "configure single-agent skills")
        self.write_file(repo, skill, "updated skill\n")
        self.run_git(repo, "add", skill)
        output = io.StringIO()

        with (
            mock.patch.object(
                self.module,
                "read_input_json",
                return_value={
                    "tool_input": {
                        "command": "git commit -m test",
                        "cwd": str(repo),
                    }
                },
            ),
            redirect_stdout(output),
        ):
            self.module.guard_commit()

        self.assertEqual("", output.getvalue())

    def test_project_local_pair_passes_after_frontmatter_normalization(self):
        root = self.make_project_local_pair(
            self.CLAUDE_SKILL, self.CODEX_SKILL, ("Scenario one.\n", "Scenario one.\n")
        )

        with mock.patch.object(self.module, "ROOT", root):
            problems = self.module.project_local_skill_sync_problems("publish-dotfiles")

        self.assertEqual([], problems)

    def test_project_local_pair_reports_body_and_evaluation_drift(self):
        root = self.make_project_local_pair(
            self.CLAUDE_SKILL,
            self.CODEX_SKILL.replace("Body.", "Different body."),
            ("Scenario one.\n", "Scenario two.\n"),
        )

        with mock.patch.object(self.module, "ROOT", root):
            problems = self.module.project_local_skill_sync_problems("publish-dotfiles")

        self.assertEqual(
            [
                "Project-local skill content drift after tool-specific frontmatter "
                "normalization: publish-dotfiles",
                "Auxiliary project-local skill file drift: publish-dotfiles/evals/scenarios.md",
            ],
            problems,
        )

    def test_project_local_pair_reports_a_missing_evaluation_file(self):
        root = self.make_project_local_pair(
            self.CLAUDE_SKILL, self.CODEX_SKILL, ("Scenario one.\n", "Scenario one.\n")
        )
        (root / ".codex/skills/publish-dotfiles/evals/scenarios.md").unlink()

        with mock.patch.object(self.module, "ROOT", root):
            problems = self.module.project_local_skill_sync_problems("publish-dotfiles")

        self.assertEqual(
            ["Auxiliary project-local skill file only in Claude tree: publish-dotfiles/evals/scenarios.md"],
            problems,
        )

    def test_sequential_commits_linked_by_and_are_modelled_as_a_union(self):
        repo = self.make_repo(["a.txt", "b.txt"])
        self.write_file(repo, "a.txt", "a2\n")
        self.write_file(repo, "b.txt", "b2\n")
        command = (
            "git add -- a.txt && git commit -m one && "
            "git add -- b.txt && git commit -m two"
        )
        paths, repos, problems = self.module.command_paths_and_commit_repos(
            command, repo
        )
        self.assertEqual(len(repos), 1)
        root = next(iter(repos))
        self.assertEqual(paths[root], {"a.txt", "b.txt"})
        self.assertEqual(problems.get(root, []), [])

    def test_second_commit_not_linked_by_and_is_refused(self):
        repo = self.make_repo(["a.txt", "b.txt"])
        self.write_file(repo, "a.txt", "a2\n")
        self.write_file(repo, "b.txt", "b2\n")
        commands = (
            "git add -- a.txt && git commit -m one; git commit -m two",
            "git add -- a.txt && git commit -m one; "
            "git add -- b.txt && git commit -m two",
        )
        for command in commands:
            with self.subTest(command=command):
                paths, repos, problems = self.module.command_paths_and_commit_repos(
                    command, repo
                )
                root = next(iter(repos))
                self.assertTrue(problems.get(root), problems)


    def test_plugin_roots_skip_uninstalled_versions_still_in_cache(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp)
            plugin_cache = home / "plugins" / "cache" / "market" / "tool"
            for version in ("old111", "new222", "gone333"):
                (plugin_cache / version / "skills" / "tool").mkdir(parents=True)
            (plugin_cache / "gone333" / ".orphaned_at").write_text("1")
            (home / "settings.json").write_text(json.dumps({"enabledPlugins": {"tool@market": True}}))
            (home / "plugins" / "installed_plugins.json").write_text(json.dumps(
                {"version": 2, "plugins": {"tool@market": [
                    {"scope": "user", "installPath": "/elsewhere/cache/market/tool/new222"}]}}))
            roots, seen = [], set()
            self.module.add_enabled_claude_plugin_roots(roots, seen, home)
            self.assertEqual([root.path.parent.name for root in roots], ["new222"])

            (home / "plugins" / "installed_plugins.json").unlink()
            roots, seen = [], set()
            self.module.add_enabled_claude_plugin_roots(roots, seen, home)
            self.assertEqual(sorted(root.path.parent.name for root in roots), ["new222", "old111"])

    def test_duplicate_audit_ignores_versions_of_one_plugin(self):
        def skill(source, version, name="tool"):
            root = self.module.InteractiveSkillRoot(
                path=Path("/cache") / version / "skills", tool="claude", source=source, priority=200)
            return self.module.InteractiveSkillFile(
                name=name, path=root.path / name / "SKILL.md", root=root)

        cases = [
            ([skill("claude-plugin-cache:tool@m", "v1"), skill("claude-plugin-cache:tool@m", "v2")], False),
            ([skill("claude-plugin-cache:tool@m", "v1"), skill("claude-plugin-cache:other@m", "v1")], True),
            ([skill("claude-plugin-cache:tool@m", "v1"), skill("global", "v1")], True),
        ]
        for matches, flagged in cases:
            with self.subTest(sources=[m.root.source for m in matches]):
                problems = []
                with mock.patch.object(self.module, "interactive_skill_files",
                                       side_effect=lambda root, tool: matches if tool == "claude" else []):
                    self.module.audit_duplicate_skill_names(problems)
                self.assertEqual(bool(problems), flagged, problems)


class DotfilesWorktreeTests(unittest.TestCase):
    """Global files in a linked dotfiles worktree are checked as global."""

    @classmethod
    def setUpClass(cls):
        cls.module = load_script(
            "ai_config_sync_worktrees",
            DOTFILES / "bin" / "ai-config-sync",
        )

    def setUp(self):
        base = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, base, True)
        self.main = base / "dotfiles"
        self.main.mkdir()
        self.git("init", "-q", "-b", "master")
        self.write(self.main, "claude/CLAUDE.md", "Same rule.\n")
        self.write(self.main, "codex/AGENTS.md", "Same rule.\n")
        self.git("add", ".")
        self.git("commit", "-qm", "init")
        self.worktree = base / "worktree"
        self.git("worktree", "add", "-q", "-b", "topic", str(self.worktree))
        root = mock.patch.object(self.module, "ROOT", self.main)
        root.start()
        self.addCleanup(root.stop)

    def git(self, *args: str) -> None:
        subprocess.run(
            ["git", "-c", "core.hooksPath=/dev/null", "-c", "user.name=t",
             "-c", "user.email=t@example.invalid", *args],
            cwd=self.main, check=True, capture_output=True,
        )

    @staticmethod
    def write(root: Path, rel: str, text: str) -> None:
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)

    def test_a_linked_worktree_is_recognised_but_not_the_main_checkout(self):
        self.assertTrue(self.module.is_dotfiles_worktree(self.worktree))
        self.assertFalse(self.module.is_dotfiles_worktree(self.main))
        elsewhere = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, elsewhere, True)
        subprocess.run(["git", "init", "-q"], cwd=elsewhere, check=True)
        self.assertFalse(self.module.is_dotfiles_worktree(elsewhere))

    def test_a_global_file_in_a_worktree_gets_the_global_reminder(self):
        kind, root, rel = self.module.sync_scope_for_path(
            str(self.worktree / "claude/CLAUDE.md"), self.worktree
        )
        self.assertEqual(("global", "claude/CLAUDE.md"), (kind, rel))
        self.assertEqual(self.module.real_path(self.worktree), self.module.real_path(root))

    def test_the_instruction_pair_is_compared_in_the_tree_being_committed(self):
        self.write(self.worktree, "claude/CLAUDE.md", "A new rule.\n")
        with mock.patch.object(
            self.module, "normalized_global_instruction_text",
            side_effect=lambda path: path.read_text(),
        ), mock.patch.object(
            self.module, "relative_context_reference_problems", return_value=[],
        ):
            self.assertEqual([], self.module.global_instruction_sync_problems(self.main))
            self.assertEqual(
                ["Global instruction semantic drift after tool-specific normalization."],
                self.module.global_instruction_sync_problems(self.worktree),
            )

    def test_a_skill_pair_is_compared_in_the_tree_being_committed(self):
        for root in (self.main, self.worktree):
            self.write(root, "claude/skills/demo/SKILL.md", "---\nname: demo\n---\nBody.\n")
            self.write(root, "codex/skills/demo/SKILL.md", "---\nname: demo\n---\nBody.\n")
        self.write(self.worktree, "claude/skills/demo/SKILL.md", "---\nname: demo\n---\nChanged.\n")
        self.assertEqual([], self.module.skill_sync_problems("demo", self.main))
        self.assertTrue(self.module.skill_sync_problems("demo", self.worktree))

    def test_a_skill_removed_in_a_worktree_is_absent_from_the_tree_being_committed(self):
        for root in (self.main, self.worktree):
            self.write(root, "claude/skills/demo/SKILL.md", "---\nname: demo\n---\nBody.\n")
            self.write(root, "codex/skills/demo/SKILL.md", "---\nname: demo\n---\nBody.\n")
        shutil.rmtree(self.worktree / "claude/skills/demo")
        shutil.rmtree(self.worktree / "codex/skills/demo")
        self.assertTrue(self.module.global_skill_dir_exists("demo"))
        self.assertFalse(self.module.global_skill_files_absent("demo"))
        self.assertFalse(self.module.global_skill_dir_exists("demo", self.worktree))
        self.assertTrue(self.module.global_skill_files_absent("demo", self.worktree))


if __name__ == "__main__":
    unittest.main()
