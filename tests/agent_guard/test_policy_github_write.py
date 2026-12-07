import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "lib/python"))

from agent_guard import shell_grammar  # noqa: E402
from agent_guard.core import CLAUDE, CODEX, Call, HookFailure  # noqa: E402
from agent_guard.policies import github_write  # noqa: E402

GIT_ENV = {"GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t", "GIT_COMMITTER_NAME": "t",
           "GIT_COMMITTER_EMAIL": "t@t", "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_NOSYSTEM": "1"}
FOREIGN = "no-such-owner-zz/repo"


def call(runtime, command, cwd, tool=None, **fields):
    key = "command" if runtime == CLAUDE else "cmd"
    payload = {"tool_name": tool or ("Bash" if runtime == CLAUDE else "exec_command"),
               "tool_input": {key: command, **fields}, "cwd": cwd}
    return Call.from_payload(runtime, payload, env=dict(os.environ, **GIT_ENV, PWD=cwd))


class PureHelperTests(unittest.TestCase):
    def test_normalize_repo(self):
        self.assertEqual(github_write.normalize_repo("https://github.com/Foo/Bar.git"), "foo/bar")
        self.assertEqual(github_write.normalize_repo("git@github.com:a/b/"), "a/b")
        self.assertEqual(github_write.normalize_repo("a/b.git.git"), "a/b.git")

    def test_repo_from_urlish(self):
        self.assertEqual(github_write.repo_from_urlish("push ssh://git@github.com/O/R.git x"), "o/r")
        self.assertEqual(github_write.repo_from_urlish("gitlab.com/o/r"), "")

    def test_compound(self):
        compound = github_write.compound_shell_command
        self.assertTrue(compound("gh pr create && echo"))
        self.assertTrue(compound("git push\nls"))
        self.assertTrue(compound("git push | sed x"))
        self.assertFalse(compound("gh pr create 2>&1 | tail -1"))
        self.assertFalse(compound("echo 'a; b' \"c | d\""))
        self.assertFalse(compound("git push >&2"))
        self.assertFalse(compound("git push\rls"))

    def test_broker_pipeline(self):
        repo = github_write.broker_secret_pipeline_repo
        self.assertEqual(repo("op-desktop read op://v/i/f | gh secret set NAME -R Foo/Bar"), "foo/bar")
        self.assertEqual(repo("op-automations @epoch read -n op://v/i/f | gh secret set N --repo=a/b"), "a/b")
        self.assertEqual(repo("op-automations read --account x op://v/i/f | gh secret set N -R a/b"), "")
        self.assertEqual(repo("op-desktop read op://v/i/f | gh secret set N -R a/b --env x"), "")
        self.assertEqual(repo("op-desktop read op://v/i/f | gh secret set N M -R a/b"), "")
        self.assertEqual(repo("op-desktop read op://v/i/f; gh secret set N -R a/b"), "")


class DecideTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        base = Path(cls.tmp.name).resolve()
        cls.foreign = str(base / "foreign")
        cls.bare = str(base / "bare")
        cls.plain = str(base / "plain")
        os.makedirs(cls.plain)
        for path, remote in ((cls.foreign, f"https://github.com/{FOREIGN}.git"), (cls.bare, None)):
            subprocess.run(["git", "init", "-q", path], check=True, env=dict(os.environ, **GIT_ENV))
            if remote:
                subprocess.run(["git", "-C", path, "remote", "add", "origin", remote], check=True)

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def decide(self, runtime, command, cwd=None, **kwargs):
        cwd = cwd or self.plain
        previous = os.getcwd()
        os.chdir(cwd)
        try:
            return github_write.decide(call(runtime, command, cwd, **kwargs))
        finally:
            os.chdir(previous)

    def assertDenied(self, result, label):
        self.assertEqual(result.decision, "deny")
        self.assertTrue(result.reason.startswith(f"BLOCKED: {label}.\n\n"), result.reason)
        self.assertIn("agents/github-operation-authorizations.md", result.reason)

    def test_reads_and_non_shell_tools_allowed(self):
        for runtime in (CLAUDE, CODEX):
            for command in ("gh pr list", "git status", "gh api user", "echo 'gh pr create'",
                            "gh api graphql -f query='query{viewer{login}}'", "git commit -m 'git push'"):
                self.assertEqual(self.decide(runtime, command, self.foreign).decision, "allow", command)
            self.assertEqual(self.decide(runtime, "git push", self.foreign, tool="Read").decision, "allow")

    def test_push_to_foreign_remote_denied(self):
        for runtime in (CLAUDE, CODEX):
            result = self.decide(runtime, "git push", self.foreign)
            self.assertDenied(result, f"git push targets non-allowlisted repo {FOREIGN}")
            self.assertDenied(self.decide(runtime, f"git -C {self.foreign} push"),
                              f"git push targets non-allowlisted repo {FOREIGN}")
            self.assertDenied(self.decide(runtime, f"sh -c ' cd {self.foreign} && /usr/bin/git push'"),
                              f"git push targets non-allowlisted repo {FOREIGN}")
            self.assertDenied(self.decide(runtime, "sh -c 'git push'", self.foreign),
                              f"git push targets non-allowlisted repo {FOREIGN}")

    def test_dry_run_allowed_unless_compound(self):
        self.assertEqual(self.decide(CLAUDE, "git push --dry-run", self.foreign).decision, "allow")
        # Each element of a compound command is judged alone (CompoundCommandTests).
        self.assertDenied(self.decide(CLAUDE, "git push --dry-run && git push", self.foreign),
                          f"git push targets non-allowlisted repo {FOREIGN}")

    def test_unresolvable_directory_change(self):
        # A quoted `sh -c` body is not compound to the guard, so its `cd` is resolved.
        self.assertDenied(self.decide(CODEX, "sh -c ' cd a; cd b; git push'"), "git push target directory cannot be resolved")
        self.assertDenied(self.decide(CODEX, "sh -c ' cd $(pwd) && git push'"), "git push target directory cannot be resolved")
        self.assertDenied(self.decide(CODEX, "cd a && git push"), "GitHub write target directory cannot be resolved")

    def test_ambiguous_target_wording_differs_by_runtime(self):
        claude = self.decide(CLAUDE, "gh pr comment 1", self.bare)
        codex = self.decide(CODEX, "gh pr comment 1", self.bare)
        self.assertDenied(claude, "gh pr write operation has no unambiguous repository target")
        self.assertIn("only if Pablo personally created it", claude.reason)
        self.assertIn("only after Pablo explicitly authorizes", codex.reason)

    def test_explicit_targets(self):
        label = f"gh issue write operation targets non-allowlisted repo {FOREIGN}"
        self.assertDenied(self.decide(CLAUDE, f"gh issue close 3 -R {FOREIGN}"), label)
        self.assertDenied(self.decide(CLAUDE, f'GH_REPO="{FOREIGN}" gh issue close 3'), label)
        self.assertDenied(self.decide(CLAUDE, f"gh api repos/{FOREIGN}/issues -f title=x"),
                          f"gh api write operation targets non-allowlisted repo {FOREIGN}")
        self.assertEqual(self.decide(CLAUDE, f"gh api repos/{FOREIGN} --method GET -f x=1").decision, "allow")

    def test_operations_no_allowlist_can_authorize(self):
        self.assertDenied(self.decide(CLAUDE, "gh gist create f"), "gh gist write operation")
        self.assertDenied(self.decide(CLAUDE, "gh repo fork a/b"), "non-repository-scoped gh write operation")
        self.assertDenied(self.decide(CLAUDE, "gh secret set X --org o"),
                          "organization/environment/app GitHub secret or variable mutation")
        self.assertDenied(self.decide(CLAUDE, "gh repo create", self.foreign),
                          "gh repo create without an explicit OWNER/REPO target")

    def test_set_e_exits_keep_their_status(self):
        # `[ -n "$repo" ] || repo=$(target_repo_for_gh)` with no target; Codex's EXIT trap made it 2.
        for runtime, status in ((CLAUDE, 1), (CODEX, 2)):
            with self.assertRaises(HookFailure) as raised:
                self.decide(runtime, "gh repo edit", self.plain)
            self.assertEqual(raised.exception.status, status)

    def test_unset_home_fails_with_the_shell_status(self):
        for runtime, status in ((CLAUDE, 1), (CODEX, 2)):
            env = {key: value for key, value in os.environ.items() if key != "HOME"}
            with self.assertRaises(HookFailure) as raised:
                github_write.decide(Call.from_payload(runtime, {"tool_name": "Bash" if runtime == CLAUDE else "exec_command",
                                                                "tool_input": {"command": "gh pr comment 1", "cmd": "gh pr comment 1"},
                                                                "cwd": self.plain}, env=env))
            self.assertEqual(raised.exception.status, status)
        # An empty command exits before $HOME is read.
        env = {key: value for key, value in os.environ.items() if key != "HOME"}
        payload = {"tool_name": "Bash", "tool_input": {"command": ""}, "cwd": self.plain}
        self.assertEqual(github_write.decide(Call.from_payload(CLAUDE, payload, env=env)).decision, "allow")

    def test_functions_exec_nested_calls(self):
        def exec_call(code, cwd=self.plain):
            payload = {"tool_name": "functions.exec", "tool_input": {"input": code}, "cwd": cwd}
            return github_write.decide(Call.from_payload(CODEX, payload, env=dict(os.environ, **GIT_ENV, PWD=cwd)))

        before = os.getcwd()
        self.assertDenied(exec_call(f'await tools.exec_command({{cmd: "git push", workdir: {json.dumps(self.foreign)}}})'),
                          f"git push targets non-allowlisted repo {FOREIGN}")
        self.assertEqual(os.getcwd(), before)
        self.assertDenied(exec_call('const c = "x"; await tools.exec_command({cmd: c})'),
                          "functions.exec contains an ambiguous nested exec_command")
        self.assertDenied(exec_call('await tools.exec_command({cmd: "ls", workdir: "/nonexistent/zz"})'),
                          "functions.exec nested workdir cannot be resolved")
        self.assertEqual(exec_call('await tools.exec_command({cmd: "git status"})').decision, "allow")


class RepositoryFixtures(unittest.TestCase):
    """Repositories whose origin is allowlisted (benthamite/* is in the
    committed allowlist), another allowlisted one, and a foreign one."""

    ALLOWED, OTHER = "benthamite/guard-test-scratch", "benthamite/guard-test-other"

    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        base = Path(cls.tmp.name).resolve()
        cls.plain = str(base / "plain")
        os.makedirs(cls.plain)
        cls.allowed = str(base / "allowed")
        cls.spaced = str(base / "dir with spaces")
        cls.other = str(base / "other")
        cls.foreign = str(base / "foreign")
        for path, remote in ((cls.allowed, cls.ALLOWED), (cls.spaced, cls.ALLOWED), (cls.other, cls.OTHER),
                             (cls.foreign, FOREIGN)):
            subprocess.run(["git", "init", "-q", path], check=True, env=dict(os.environ, **GIT_ENV))
            subprocess.run(["git", "-C", path, "remote", "add", "origin", f"https://github.com/{remote}.git"], check=True)

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def decide(self, command, cwd=None, runtime=CLAUDE):
        cwd = cwd or self.plain
        previous = os.getcwd()
        os.chdir(cwd)
        try:
            return github_write.decide(call(runtime, command, cwd))
        finally:
            os.chdir(previous)

    def assertAllowed(self, command, cwd=None):
        for runtime in (CLAUDE, CODEX):
            with self.subTest(command=command, runtime=runtime):
                result = self.decide(command, cwd, runtime)
                self.assertEqual(result.decision, "allow", result.reason)

    def assertDenied(self, command, label, cwd=None):
        for runtime in (CLAUDE, CODEX):
            with self.subTest(command=command, runtime=runtime):
                result = self.decide(command, cwd, runtime)
                self.assertEqual(result.decision, "deny", command)
                self.assertTrue(result.reason.startswith(f"BLOCKED: {label}.\n\n"), result.reason)

    UNRESOLVED = "GitHub write target directory cannot be resolved"
    WHOLE = "compound GitHub command has no segment-local repository target"


class CompoundCommandTests(RepositoryFixtures):
    """A write in a compound command is bound to the nearest preceding literal
    `cd DIR` of its `&&` chain (2026-10-05). Before, `cd REPO && git push` and
    even `printf '… git push' | kill-ring-put` were denied as having no
    segment-local target."""

    def test_cd_and_push_binds_to_the_cd_target(self):
        self.assertAllowed(f"cd {self.allowed} && git fetch -q && git push")
        self.assertAllowed(f"cd {self.allowed} && git push 2>&1 | tail -3")
        self.assertDenied(f"cd {self.foreign} && git fetch -q && git push",
                          f"git push targets non-allowlisted repo {FOREIGN}")
        # The cd target decides, not the directory the command starts in.
        self.assertDenied(f"cd {self.foreign} && git push", f"git push targets non-allowlisted repo {FOREIGN}",
                          cwd=self.allowed)
        self.assertDenied(f"cd {self.foreign} && gh pr create --title T --body B",
                          f"gh pr write operation targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)
        # Relative to the starting directory, and through an unquoted ~.
        self.assertAllowed("cd ../allowed && git push", cwd=self.foreign)
        base = str(Path(self.allowed).parent)
        with mock.patch.dict(os.environ, HOME=base):
            self.assertAllowed("cd ~/allowed && git push")
            # A quoted ~ is a literal directory name, not HOME.
            self.assertDenied("cd '~/allowed' && git push", self.UNRESOLVED)

    def test_quoted_directory_with_spaces(self):
        self.assertAllowed(f'cd "{self.spaced}" && git push')
        self.assertAllowed(f"cd '{self.spaced}' && git push")
        self.assertAllowed("cd " + self.spaced.replace(" ", "\\ ") + " && git push")

    def test_successive_cds_bind_to_the_last(self):
        self.assertDenied(f"cd {self.allowed} && cd {self.foreign} && git push",
                          f"git push targets non-allowlisted repo {FOREIGN}")
        self.assertAllowed(f"cd {self.foreign} && cd {self.allowed} && git push")
        self.assertAllowed(f"cd {self.foreign} && cd ../allowed && git push")
        # An unresolvable later cd leaves the directory unknown.
        self.assertDenied(f"cd {self.allowed} && cd $X && git push", self.UNRESOLVED)
        self.assertDenied(f"cd {self.allowed} && cd /nonexistent/zz && git push", self.UNRESOLVED)
        self.assertDenied(f"cd {self.allowed} && cd - && git push", self.UNRESOLVED)
        self.assertDenied(f"cd {self.allowed} && CDPATH=/x cd sub && git push", self.UNRESOLVED)

    def test_scope_ends_outside_the_and_chain(self):
        for connector in (";", "\n", " || ", " & "):
            command = f"cd {self.allowed}{connector}git push"
            self.assertDenied(command, self.UNRESOLVED)
        self.assertDenied(f"cd {self.allowed} && git fetch; git push", self.UNRESOLVED)
        # A command that may change directory (here a shell function) ends it too.
        self.assertDenied(f"cd {self.allowed} && z foreign && git push", self.UNRESOLVED)
        # Without any cd, the command's own directory stays known across `;`.
        self.assertAllowed("git fetch; git push", cwd=self.allowed)

    def test_subshells_and_stateful_commands_keep_the_whole_command_rule(self):
        self.assertDenied(f"(cd {self.allowed} && git push)", self.WHOLE)
        self.assertDenied(f"(cd {self.allowed}) && git push", self.WHOLE, cwd=self.foreign)
        self.assertDenied(f"{{ cd {self.allowed} && git push; }}", self.WHOLE)
        self.assertDenied(f"cd {self.allowed} && export GIT_DIR={self.foreign}/.git && git push", self.WHOLE)
        self.assertDenied(f"pushd {self.allowed} && git push", self.WHOLE)
        self.assertDenied(f"cd {self.allowed} | git push", self.WHOLE, cwd=self.foreign)

    def test_writes_to_different_repositories_are_denied(self):
        label = "compound GitHub command writes to more than one repository"
        self.assertDenied(f"cd {self.allowed} && git push && cd {self.other} && git push", label)
        self.assertDenied(f"cd {self.allowed} && git push && gh pr create -R {self.OTHER} --title T --body B", label)
        self.assertAllowed(f"cd {self.allowed} && git push && gh pr create -R {self.ALLOWED} --title T --body B")

    def test_explicit_targets_stay_authoritative(self):
        self.assertDenied(f"cd {self.allowed} && git -C {self.foreign} push",
                          f"git push targets non-allowlisted repo {FOREIGN}")
        self.assertAllowed(f"cd {self.foreign} && git -C {self.allowed} push")
        self.assertAllowed(f"cd {self.foreign} && git -C ../allowed push")
        self.assertDenied(f"cd {self.allowed} && gh pr create -R {FOREIGN} --title T --body B",
                          f"gh pr write operation targets non-allowlisted repo {FOREIGN}")
        self.assertDenied(f"cd {self.allowed} && git push https://github.com/{FOREIGN}.git HEAD:x",
                          f"git push targets non-allowlisted repo {FOREIGN}")

    def test_text_only_stages(self):
        # A quoted mention of a write, piped to the kill ring, runs nothing.
        self.assertAllowed(f"printf '%s\\n' 'cd {self.foreign} && git push' | kill-ring-put", cwd=self.foreign)
        self.assertAllowed('echo "gh pr create --repo no-such-owner-zz/repo" | pbcopy && echo done', cwd=self.foreign)
        self.assertAllowed(f"cd {self.allowed} && git push && printf 'pushed\\n'")
        # A substitution, an interpreter downstream, or a file written is not
        # text-only (HiddenCommandTests covers writes with no space before them).
        self.assertDenied("printf '%s' \"$( git push)\" | kill-ring-put", self.WHOLE, cwd=self.foreign)
        self.assertDenied("printf '%s' \"$(git push)\" | kill-ring-put", self.WHOLE, cwd=self.allowed)
        self.assertDenied("printf '%s' $( git push) | kill-ring-put", self.WHOLE, cwd=self.foreign)
        self.assertDenied("printf '%s' ` git push` | kill-ring-put", self.WHOLE, cwd=self.foreign)
        self.assertDenied("printf '%s' <( git push) | kill-ring-put", self.WHOLE, cwd=self.foreign)
        for interpreter in ("sh", "bash", "zsh", "python3", "eval", "xargs sh -c"):
            with self.subTest(interpreter=interpreter):
                self.assertDenied(f"printf 'x && git push\\n' | {interpreter}", self.WHOLE, cwd=self.allowed)
        self.assertFalse(shell_grammar._text_only(shell_grammar.Segment(["printf 'git push' > run.sh"], None)))
        self.assertTrue(shell_grammar._text_only(shell_grammar.Segment(["printf 'git push' 2>&1", "kill-ring-put"], None)))
        self.assertFalse(shell_grammar._text_only(shell_grammar.Segment(["printf -v X 'git push'"], None)))

    def test_heredoc_commit_message_chained_with_a_push(self):
        # Claude Code's default commit shape; denied whole until 2026-12-06.
        substitution = "git commit -m \"$(cat <<'EOF'\nFix (it's) a \"thing\"\n\n$(git push) && git push ) ;\nEOF\n)\""
        stdin = "git commit -F - <<'EOF'"
        body = "\nFix it\ngit -C {} push\nEOF".format(self.foreign)
        for command in (f"{substitution} && git push",
                        f"git add -A && {substitution} && git push 2>&1 | tail -3",
                        f"{substitution}\ngit push",
                        substitution.replace("'EOF'", '"EOF"') + " && git push",
                        substitution.replace("<<'EOF'", "<<-'EOF'").replace("\nEOF\n", "\n\tEOF\n") + " && git push",
                        f"git -C {self.allowed} {substitution[4:]} && git push",
                        f"{stdin} && git push{body}",
                        f"{stdin}{body}\ngit push",
                        # A line that only looks like the delimiter is body.
                        f"{stdin} && git push\nFix it\n EOF\ngit -C {self.foreign} push\nEOF"):
            self.assertAllowed(command, cwd=self.allowed)
            self.assertDenied(command, f"git push targets non-allowlisted repo {FOREIGN}", cwd=self.foreign)
        self.assertAllowed(f"cd {self.allowed} && {substitution} && git push", cwd=self.foreign)
        # What follows the body is still judged.
        for command in (f"{substitution} && git -C {self.foreign} push",
                        f"{stdin} && git push{body}\ngit -C {self.foreign} push",
                        f"git commit -F - <<-'EOF' && git push\nFix it\n\tEOF\ngit -C {self.foreign} push"):
            self.assertDenied(command, f"git push targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)

    def test_heredoc_on_anything_but_a_plain_commit_stays_denied(self):
        # The widening above must not let a heredoc carry code to a shell or interpreter.
        push = f"git -C {self.foreign} push"
        for command in (f"sh <<'EOF' && git push\n{push}\nEOF",
                        f"bash -s <<'EOF'\n{push}\nEOF\ngit push",
                        f"python3 - <<'EOF' && git push\nimport os; os.system('{push}')\nEOF",
                        f"bash -c \"$(cat <<'EOF'\n{push}\nEOF\n)\" && git push",
                        f"eval \"$(cat <<'EOF'\n{push}\nEOF\n)\" && git push",
                        f"echo \"$(cat <<'EOF'\nx\nEOF\n)\" && git push",
                        f"git commit -F - <<'EOF' | sh && git push\n{push}\nEOF",
                        f"cat <<'EOF' | sh && git commit -m x && git push\n{push}\nEOF",
                        # An option before `commit` could run the body (core.editor), as could an assignment.
                        f"git -c core.editor='sh -s' commit -F - <<'EOF' && git push\n{push}\nEOF",
                        f"GIT_EDITOR='sh -s' git commit -e -F - <<'EOF' && git push\n{push}\nEOF",
                        # An unquoted delimiter expands its body.
                        f"git commit -F - <<EOF && git push\n$({push})\nEOF",
                        f"git commit -m \"$(cat <<EOF\n$({push})\nEOF\n)\" && git push",
                        # Not the exact message shape.
                        f"git commit -m \"$(sh <<'EOF'\n{push}\nEOF\n)\" && git push",
                        f"git commit -m \"$(cat <<'EOF'\nx\nEOF\n{push})\" && git push",
                        f"git commit -F - <<'A' <<'B' && git push\nx\nA\ny\nB",
                        "git commit -F - <<'EOF' && git push\nno delimiter line"):
            self.assertDenied(command, self.WHOLE, cwd=self.allowed)

    def test_home_variable_in_cd(self):
        base = str(Path(self.allowed).parent)
        with mock.patch.dict(os.environ, HOME=base):
            for command in ("cd $HOME/allowed && git push", 'cd "$HOME/allowed" && git push',
                            "cd ${HOME}/allowed && git push", 'cd "${HOME}/allowed" && git fetch -q && git push',
                            'cd "$HOME/dir with spaces" && git push'):
                self.assertAllowed(command, cwd=self.foreign)
            self.assertDenied("cd $HOME/foreign && git push", f"git push targets non-allowlisted repo {FOREIGN}",
                              cwd=self.allowed)
            # Single quotes keep it literal; another variable or an expansion after it is unknown.
            for command in ("cd '$HOME/allowed' && git push", "cd $HOMEDIR/allowed && git push",
                            "cd $HOME/$X && git push", 'cd "$HOME/all*" && git push', "cd $HOME/all* && git push",
                            'cd "$HOME"/allowed && git push', "cd $HOME/nonexistent-zz && git push"):
                self.assertDenied(command, self.UNRESOLVED, cwd=self.allowed)
        with mock.patch.dict(os.environ, HOME=""):
            self.assertDenied("cd $HOME/allowed && git push", self.UNRESOLVED, cwd=self.allowed)

    def test_denials_name_what_broke_the_binding(self):
        def reason(command, cwd=None):
            result = self.decide(command, cwd or self.allowed)
            self.assertEqual(result.decision, "deny", command)
            return result.reason

        unresolved = reason(f"cd {self.allowed} && python3 build.py --all && git push")
        self.assertIn("`python3 build.py --all` ran before it", unresolved)
        self.assertIn("`git push` runs in", unresolved)
        self.assertIn("git -C /abs/path push", unresolved)
        self.assertIn("ended at `;`", reason(f"cd {self.allowed}; git push", self.foreign))
        self.assertIn("`cd $REPO` is not a literal existing directory", reason("cd $REPO && git push"))
        # No cd at all: the unknown command is named, and `git -C` is the form that works.
        self.assertIn("`npm test` ran before it", reason("npm test && git push"))
        # With the directory unknown, a write that names its own repository is judged by it.
        for command in (f"npm test && git -C {self.allowed} push",
                        f"cd {self.foreign}; python3 x.py && git -C {self.allowed} push 2>&1 | tail -1",
                        f"npm test && git push https://github.com/{self.ALLOWED}.git HEAD:topic",
                        f"npm test && gh pr create -R {self.ALLOWED} --title T --body B"):
            self.assertAllowed(command, cwd=self.foreign)
        for command, target in ((f"npm test && git -C {self.foreign} push", "git push"),
                                (f"npm test && git push https://github.com/{FOREIGN}.git HEAD:topic", "git push"),
                                (f"npm test && gh pr create -R {FOREIGN} --title T --body B", "gh pr write operation")):
            self.assertDenied(command, f"{target} targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)
        # Nothing ambient stands in: not the start directory, not a relative -C.
        for command in ("npm test && git push", "npm test && git push origin master", "npm test && git -C . push",
                        "npm test && git -C ../allowed push", "npm test && gh pr create --title T --body B",
                        "npm test && gh api -X POST 'repos/{owner}/{repo}/issues'"):
            self.assertDenied(command, self.UNRESOLVED, cwd=self.allowed)
        for command, met in ((f"(cd {self.allowed} && git push)", "a subshell or group"),
                             ("# publish\ngit push", "a `#` comment"),
                             ("B=main && git push origin $B", "`B=main`, which can redirect a later write"),
                             ("export X=1 && git push", "`export X=1`, which can redirect a later write"),
                             ("sh <<'EOF' && git push\nx\nEOF", "a heredoc on something other than a plain `git commit`"),
                             ("git commit -F - <<EOF && git push\nx\nEOF", "a heredoc whose delimiter is not quoted"),
                             ('git commit -m "$(date)" && git push', "a command substitution")):
            with self.subTest(command=command):
                text = reason(command)
                self.assertTrue(text.startswith(f"BLOCKED: {self.WHOLE}.\n\n"), text)
                self.assertIn(met, text)
                self.assertIn("git -C /abs/path push", text)

    def test_shell_segments(self):
        split = shell_grammar.shell_segments
        self.assertEqual([(s.stages, s.connector, s.heredoc) for s in
                          split("git commit -m \"$(cat <<'EOF'\na && b | c\nEOF\n)\" && git push")],
                         [(["git commit -m COMMIT_MESSAGE"], "&&", True), (["git push"], None, False)])
        self.assertEqual([(s.stages, s.connector, s.heredoc) for s in
                          split("git commit -F - <<'EOF' && git push\na; b\nEOF\nls")],
                         [(["git commit -F -"], "&&", True), (["git push"], ";", False), (["ls"], None, False)])
        for command in ("cat <<'EOF'\nx\nEOF", "git commit -F - <<'EOF'", "git commit -F - <<<'x' && ls",
                        "git commit -F - <<'EOF' -m 'a\nb'\nx\nEOF"):
            with self.subTest(command=command):
                self.assertIsNone(split(command))
        self.assertEqual([(s.stages, s.connector) for s in split('cd "a b" && git push 2>&1 | tail -1; ls\nx &')],
                         [(['cd "a b"'], "&&"), (["git push 2>&1", "tail -1"], ";"), (["ls"], ";"), (["x"], "&")])
        self.assertEqual([s.stages for s in split("echo 'a && b | c'")], [["echo 'a && b | c'"]])
        for command in ("a $(b)", 'a "$(b)"', "a `b`", "(a)", "{ a; }", "a <(b)", "cat <<EOF", "a # c", "a |",
                        "| a", "a && && b", "$'a'", "'a", "a \\\nb", "case x in a) ;; esac"):
            with self.subTest(command=command):
                self.assertIsNone(split(command))


class GhApiEndpointTests(RepositoryFixtures):
    """A `gh api` write is authorized by the repository its endpoint names.
    Until 2026-12-06 an endpoint naming none took the current directory's
    repository, so org and user writes passed from any allowlisted checkout.
    Pablo's own notifications need no repository."""

    NOT_SCOPED = "gh api write operation is not repository-scoped"

    def test_writes_outside_a_repository_endpoint_are_denied(self):
        for command in ("gh api -X PATCH orgs/epoch-research/settings -f x=y",
                        "gh api -X POST user/repos -f name=foo",
                        "gh api --method PUT /user/starred/a/b",
                        "gh api user/repos -f name=foo",
                        "gh api -XDELETE orgs/o/members/u 2>&1 | tail -1",
                        "gh api -X POST https://api.github.com/user/repos -f name=foo",
                        # A repository mentioned in a field is not the endpoint.
                        f"gh api --method DELETE orgs/o/members/u -f note=repos/{self.ALLOWED}",
                        f"gh api -X POST repos/{self.ALLOWED}/../../../orgs/o/hooks",
                        f"gh api -X POST repositories/1/issues -f title=repos/{self.ALLOWED}",
                        "GH_REPO=" + self.ALLOWED + " gh api -X POST user/repos -f name=foo",
                        "sh -c 'gh api -X POST user/repos -f name=foo'",
                        'echo "$(gh api -X POST user/repos -f name=foo)"'):
            self.assertDenied(command, self.NOT_SCOPED, cwd=self.allowed)
        for command in (f"gh api --future-option repos/{self.ALLOWED}/issues user/repos -X POST",
                        f"gh api -X POST repos/{self.ALLOWED}/issues user/repos",
                        "gh api -X POST"):
            self.assertDenied(command, "gh api write operation whose endpoint cannot be read", cwd=self.allowed)

    def test_own_notifications_are_not_gated(self):
        for cwd in (self.allowed, self.foreign):
            for command in ("gh api -X PATCH notifications/threads/123",
                            "gh api --method DELETE /notifications/threads/123 --silent",
                            "gh api -XDELETE https://api.github.com/notifications/threads/123 2>&1 | tail -1",
                            "gh api -X PUT notifications/threads/123/subscription -F ignored=true",
                            "gh api -X PUT notifications -f last_read_at=2026-12-06T00:00:00Z",
                            "gh api -X DELETE notifications/threads/1 && gh api -X DELETE notifications/threads/2",
                            'for id in 1 2; do gh api -X DELETE "notifications/threads/$id"; done',
                            "for id in $(gh api 'notifications?all=true&per_page=50' --jq '.[].id'); do "
                            'gh api -X PATCH "notifications/threads/$id" 2>&1 | head -1; done',
                            'for id in $(gh api notifications --jq ".[].id"); do '
                            'gh api -X DELETE "notifications/threads/${id}"; done'):
                with self.subTest(command=command, cwd=cwd):
                    self.assertEqual(self.decide(command, cwd=cwd).decision, "allow")

    def test_a_notification_does_not_cover_another_write(self):
        for command in ("gh api -X DELETE notifications/threads/1 && gh api -X POST user/repos -f name=foo",
                        "gh api -X DELETE notifications/threads/../../user/starred/a/b",
                        "gh api -X DELETE notifications/threads/1/../../../orgs/o",
                        'gh api -X DELETE "notifications/threads/$(gh api -X POST user/repos -f name=foo)"',
                        "gh api -X POST user/repos -f name=notifications/threads/1",
                        f"gh api -X DELETE notifications/threads/1; gh issue create -R {FOREIGN} -t T -b B"):
            with self.subTest(command=command):
                self.assertEqual(self.decide(command, cwd=self.allowed).decision, "deny")

    def test_repository_endpoints_and_reads_still_work(self):
        for command in (f"gh api -X POST repos/{self.ALLOWED}/issues -f title=T",
                        f"gh api --method POST /repos/{self.ALLOWED}/issues -f title=T 2>&1 | tail -1",
                        f"gh api -XPATCH 'repos/{self.ALLOWED}/issues/1?x=1' --input body.json --jq .number",
                        f"gh api https://api.github.com/repos/{self.ALLOWED}/issues -f title=T",
                        f"gh api -X PUT repos/{self.ALLOWED}",
                        f"sh -c 'gh api -X POST repos/{self.ALLOWED}/issues -f title=T'"):
            self.assertAllowed(command, cwd=self.foreign)
        self.assertDenied(f"gh api -X POST repos/{FOREIGN}/issues -f title=T",
                          f"gh api write operation targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)
        for command in ("gh api orgs/epoch-research/repos", "gh api user", "gh api notifications --paginate",
                        "gh api -X GET search/issues -f q=x", "gh api -XGET search/issues -f q=x", "gh api graphql -f query='query{viewer{login}}'"):
            self.assertAllowed(command, cwd=self.foreign)

    def test_gh_placeholders_bind_to_the_repository_gh_fills_in(self):
        # gh replaces {owner}/{repo} with GH_REPO or the directory's repository.
        command = "gh api -X POST 'repos/{owner}/{repo}/issues' -f title=T"
        self.assertAllowed(command, cwd=self.allowed)
        self.assertDenied(command, f"gh api write operation targets non-allowlisted repo {FOREIGN}", cwd=self.foreign)
        self.assertDenied(f"GH_REPO={FOREIGN} {command}",
                          f"gh api write operation targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)
        self.assertDenied("gh api -X POST 'orgs/{owner}/hooks'", self.NOT_SCOPED, cwd=self.allowed)

    def test_graphql_mutations_keep_the_ambient_repository_for_now(self):
        mutation = "gh api graphql -f query='mutation { resolveReviewThread(input: {threadId: \"x\"}) { clientMutationId } }'"
        self.assertAllowed(mutation, cwd=self.allowed)
        self.assertDenied(mutation, f"gh api write operation targets non-allowlisted repo {FOREIGN}", cwd=self.foreign)
        with mock.patch.object(github_write, "GRAPHQL_MUTATION_USES_AMBIENT_REPO", False):
            self.assertDenied(mutation, self.NOT_SCOPED, cwd=self.allowed)

    def test_endpoints(self):
        endpoints = github_write.gh_api_endpoints
        self.assertEqual(endpoints("GH_REPO=a/b gh api --method=POST -H 'A: b' x/y --jq '.[] | .z' > out"), ["x/y"])
        self.assertEqual(endpoints("gh api \\\n -X POST \\\n repos/a/b/issues"), ["repos/a/b/issues"])
        self.assertEqual(endpoints('echo " gh api -X POST x"'), [])
        self.assertIsNone(endpoints("gh api -X POST x \\"))
        self.assertIsNone(endpoints("gh api 'x"))


class PushParsingTests(RepositoryFixtures):
    def test_line_continued_push_reads_its_remote(self):
        # `_push_words` recursed without end on a trailing backslash
        # (2026-11-28 to 2026-12-06): "Security hook failed" with no message.
        subprocess.run(["git", "-C", self.allowed, "remote", "add", "elsewhere", f"https://github.com/{FOREIGN}.git"],
                       check=True)
        self.addCleanup(subprocess.run, ["git", "-C", self.allowed, "remote", "remove", "elsewhere"], check=True)
        for command in ("git push \\\n  origin master", "git push origin \\\n  master \\\n  2>&1 | tail -1"):
            self.assertAllowed(command, cwd=self.allowed)
            self.assertDenied(command, f"git push targets non-allowlisted repo {FOREIGN}", cwd=self.foreign)
        # A backslash with nothing after it is not a command the guard can
        # split: an ordinary denial now, in place of the crash.
        for command in ("git push origin master \\", "git push \\"):
            self.assertDenied(command, "GitHub write in shell text the guard cannot parse", cwd=self.allowed)
        # The remote on the continuation line decides, not the default one.
        self.assertDenied("git push \\\n  elsewhere master", f"git push targets non-allowlisted repo {FOREIGN}",
                          cwd=self.allowed)
        words = github_write._push_words
        self.assertEqual(words("git push \\\n origin master"), ["origin", "master"])
        self.assertEqual(words("git push origin master \\"), ["origin", "master"])
        self.assertEqual(words("git push origin 'a b \\"), ["origin"])
        self.assertIsNone(words("git status"))

    def test_publish_only_repository_points_at_its_workflow(self):
        # dotfiles: pushurl `dotfiles-blocked::origin`. The denial used to
        # advise naming the GitHub URL, which goes around the publish workflow.
        subprocess.run(["git", "-C", self.other, "config", "remote.origin.pushurl", "dotfiles-blocked::origin"],
                       check=True)
        self.addCleanup(subprocess.run, ["git", "-C", self.other, "config", "--unset", "remote.origin.pushurl"],
                        check=True)
        for command, cwd in (("git push", self.other), ("git push origin master", self.other),
                             (f"git -C {self.other} push", self.plain),
                             (f"cd {self.other} && git add -A && git commit -m x && git push", self.plain)):
            self.assertDenied(command, "git push in a repository that publishes only through its publish workflow",
                              cwd=cwd)
            reason = self.decide(command, cwd).reason
            self.assertIn("bin/dotfiles-publish", reason)
            self.assertNotIn("https://github.com/", reason)
            self.assertNotIn("Name the target explicitly", reason)
        # Other repositories keep the generic advice.
        self.assertDenied("git push nonexistent master", "git push has no unambiguous repository target",
                          cwd=self.allowed)

    def test_publish_only_repository_is_not_pushed_around_its_workflow(self):
        # The GitHub URL passed every guard, and --no-verify skipped the
        # pre-push hook that enforces the publish workflow (2026-12-06).
        label = "git push in a repository that publishes only through its publish workflow"
        url = f"https://github.com/{self.OTHER}.git"

        def config(*arguments):
            subprocess.run(["git", "-C", self.other, *arguments], check=True)
        config("config", "remote.origin.pushurl", "dotfiles-blocked::origin")
        self.addCleanup(config, "config", "--unset", "remote.origin.pushurl")
        config("remote", "add", "second", url)
        self.addCleanup(config, "remote", "remove", "second")
        for command, cwd in ((f"git push --no-verify {url} HEAD:master", self.other),
                             (f"git push {url} HEAD:master", self.other), (f"git push {url.removesuffix('.git')}", self.other),
                             (f"git push git@github.com:{self.OTHER}.git master", self.other),
                             (f"git push https://github.com/{self.OTHER.upper()}.git", self.other),
                             (f"git -C {self.other} push --no-verify {url} HEAD:x", self.plain),
                             (f"cd {self.other} && git push --no-verify {url} HEAD:master", self.plain),
                             (f"git status && git push {url} HEAD:master", self.other),
                             (f"sh -c 'git push --no-verify {url} HEAD:master'", self.other),
                             (f"git -c remote.origin.pushurl={url} push origin master", self.other),
                             ("git push second master", self.other)):
            with self.subTest(command=command):
                self.assertDenied(command, label, cwd=cwd)
        # With the directory unknown, ~/repos/dotfiles stands in for it.
        home = os.path.join(self.plain, "home")
        os.makedirs(home + "/repos")
        os.symlink(self.other, home + "/repos/dotfiles")
        for command in (f'cd "$X" && git push --no-verify {url} HEAD:master', f'git -C "$X" push {url} HEAD:master'):
            for runtime in (CLAUDE, CODEX):
                with self.subTest(command=command, runtime=runtime):
                    payload = {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": self.plain}
                    result = github_write.decide(Call.from_payload(runtime, payload, dict(os.environ, HOME=home)))
                    self.assertIn(label, result.reason)
        # Another repository's URL from here, and this URL from a checkout that is not publish-only, are unaffected.
        for command, cwd in ((f"git push https://github.com/{self.ALLOWED}.git HEAD:x", self.other),
                             (f"git push https://github.com/{self.ALLOWED}.git HEAD:x", self.allowed),
                             ("git push origin master", self.allowed), (f"git push --dry-run {url} HEAD:x", self.other),
                             ("bin/dotfiles-publish publish", self.other)):
            with self.subTest(command=command):
                self.assertEqual(self.decide(command, cwd).decision, "allow")


class CodebergPushTests(RepositoryFixtures):
    """Pushes to Codeberg, which no allowlist entry could authorize before 2026-12-06."""

    OWN, UPSTREAM = "https://codeberg.org/benthamite/emacs-eat.git", "https://codeberg.org/akib/emacs-eat.git"

    def setUp(self):
        super().setUp()
        self.allow("benthamite/*", "codeberg.org/benthamite/*")
        self.clone = os.path.join(self.plain, "codeberg")
        self.git("init", "-q", self.clone)
        for name, url in (("origin", self.OWN), ("upstream", self.UPSTREAM)):
            self.git("-C", self.clone, "remote", "add", name, url)
        self.addCleanup(shutil.rmtree, self.clone)

    def git(self, *arguments):
        subprocess.run(["git", *arguments], check=True, env=dict(os.environ, **GIT_ENV))

    def allow(self, *patterns):
        patch = mock.patch.object(github_write, "_allowlist_patterns", lambda env: list(patterns))
        patch.start()
        self.addCleanup(patch.stop)

    def test_own_repositories_are_allowed(self):
        for command in ("git push origin a b", "git push", f"git push {self.OWN} a:a", f"git push --repo={self.OWN}",
                        "git push git@codeberg.org:Benthamite/emacs-eat.git a",
                        "git push ssh://git@codeberg.org/benthamite/emacs-eat a"):
            with self.subTest(command=command):
                self.assertAllowed(command, cwd=self.clone)

    def test_other_repositories_are_denied(self):
        label = "git push targets non-allowlisted repo codeberg.org/akib/emacs-eat"
        for command in ("git push upstream a", f"git push {self.UPSTREAM} a", f"git push --repo {self.UPSTREAM}",
                        f"git push {self.UPSTREAM} a # https://github.com/benthamite/x"):
            with self.subTest(command=command):
                self.assertDenied(command, label, cwd=self.clone)

    def test_a_url_elsewhere_in_the_command_does_not_stand_in_for_the_remote(self):
        comment = "# https://github.com/benthamite/x"
        self.assertDenied(f"git push upstream a {comment}",
                          "git push targets non-allowlisted repo codeberg.org/akib/emacs-eat", cwd=self.clone)
        self.assertDenied(f"git push origin a {comment}", f"git push targets non-allowlisted repo {FOREIGN}",
                          cwd=self.foreign)
        self.assertAllowed(f"git push origin a {comment}", cwd=self.clone)
        # A URL set with -c still has to be allowed itself.
        self.assertDenied(f"git -c remote.origin.pushurl=https://github.com/{FOREIGN} push origin a",
                          f"git push targets non-allowlisted repo {FOREIGN}", cwd=self.allowed)

    def test_lookalike_urls_are_not_codeberg(self):
        for url in ("https://codeberg.org.evil.com/benthamite/x", "https://evil.com/codeberg.org/benthamite/x",
                    "https://codeberg.org@evil.com/benthamite/x", "https://codeberg.org/benthamite/../akib/x",
                    "https://codeberg.org/benthamite/..", "http://codeberg.org/benthamite/x"):
            with self.subTest(url=url):
                self.assertEqual(github_write.codeberg_repo(url), "")
                self.assertDenied(f"git push {url} a", "git push has no unambiguous repository target", cwd=self.clone)

    def test_hosts_do_not_share_entries(self):
        self.allow("benthamite/*")
        self.assertDenied("git push origin a", "git push targets non-allowlisted repo codeberg.org/benthamite/emacs-eat",
                          cwd=self.clone)
        self.allow("codeberg.org/benthamite/*")
        self.assertDenied("git push https://github.com/benthamite/emacs-eat.git a",
                          "git push targets non-allowlisted repo benthamite/emacs-eat", cwd=self.clone)

    def test_every_push_url_counts(self):
        for url in (self.OWN, self.UPSTREAM):
            self.git("-C", self.clone, "remote", "set-url", "--add", "--push", "origin", url)
        self.assertDenied("git push origin a", "git push targets non-allowlisted repo codeberg.org/akib/emacs-eat",
                          cwd=self.clone)

    def test_publish_only_repository_does_not_go_to_codeberg(self):
        self.git("-C", self.clone, "remote", "add", "public", "https://github.com/benthamite/dotfiles.git")
        self.git("-C", self.clone, "config", "remote.public.pushurl", "dotfiles-blocked::origin")
        for command in ("git push origin a", f"git push --no-verify {self.OWN} a"):
            with self.subTest(command=command):
                self.assertDenied(command, "git push in a repository that publishes only through its publish workflow",
                                  cwd=self.clone)


class HiddenCommandTests(RepositoryFixtures):
    """A write hidden in a substitution, an `sh -c` string, eval, xargs or text
    fed to a shell is judged like a plain write (2026-10-05). The write
    patterns need a separator before `git` or `gh`, so before, `"$(git push)"`,
    `eval "git push"` or `printf 'git push' | sh` passed unchecked."""

    NOT_ALLOWED = f"git push targets non-allowlisted repo {FOREIGN}"
    PR_NOT_ALLOWED = f"gh pr write operation targets non-allowlisted repo {FOREIGN}"

    def assertJudgedLikeAPlainWrite(self, command, label=None):
        """Denied where the directory's repository is not allowlisted, and
        allowed where it is, as a plain `git push` is."""
        self.assertDenied(command, label or self.NOT_ALLOWED, cwd=self.foreign)
        self.assertAllowed(command, cwd=self.allowed)

    def test_command_and_process_substitutions(self):
        for command in ('"$(git push)"', 'echo "$(git push)"', "echo $(git push)", "`git push`", "echo `git push`",
                        "echo $(echo $(git push))", "cat <(git push)", "tee >(git push) </dev/null",
                        'echo "${X:-$(git push)}"'):
            self.assertJudgedLikeAPlainWrite(command)
        self.assertJudgedLikeAPlainWrite("x=$(gh pr create --title T --body B)", self.PR_NOT_ALLOWED)

    def test_shell_strings_eval_and_xargs(self):
        for command in ("bash -c 'git push'", 'sh -c "git push"', "bash -lc 'git push'", "nohup bash -c 'git push'",
                        "env FOO=1 bash -c 'git push'", 'eval "git push"', "eval git push", 'command eval "git push"',
                        "eval $'git\\x20push'", "xargs git push", 'bash -c "$(printf \'git push\')"',
                        "bash <<< 'git push'", "source <(echo 'git push')"):
            self.assertJudgedLikeAPlainWrite(command)
        self.assertJudgedLikeAPlainWrite("zsh -c 'gh pr create --title T --body B'", self.PR_NOT_ALLOWED)

    def test_shell_string_binds_its_own_cd(self):
        # Before, a `cd` right after the quote was missed and the start directory decided.
        self.assertDenied(f'sh -c "cd {self.foreign} && git push"', self.NOT_ALLOWED, cwd=self.allowed)
        self.assertDenied(f"bash -c 'cd {self.foreign} && git push'", self.NOT_ALLOWED, cwd=self.allowed)
        self.assertAllowed(f'sh -c "cd {self.allowed} && git push"', cwd=self.allowed)
        self.assertDenied('sh -c "cd nonexistent-zz && git push"', self.UNRESOLVED, cwd=self.allowed)

    def test_text_fed_to_an_interpreter(self):
        # A pipeline into an interpreter has no segment-local target, wherever it runs.
        for command in ("printf 'git push' | sh", 'echo "gh pr create --title T --body B" | bash',
                        "printf 'git push' | sh -s", "echo 'git push' | zsh", "echo 'git push' | source /dev/stdin",
                        "printf 'push' | xargs git", "echo x | xargs git push", "sh <<EOF\ngit push\nEOF",
                        "cat <<EOF\n$(git push)\nEOF"):
            self.assertDenied(command, self.WHOLE, cwd=self.allowed)

    def test_writes_to_two_repositories(self):
        self.assertDenied(f'echo "$(git -C {self.allowed} push) $(git -C {self.other} push)"',
                          "GitHub command writes to more than one repository", cwd=self.allowed)

    def test_wrappers_the_guard_cannot_follow_fail_closed(self):
        for command in ("env -C /tmp bash -c 'git push'", "env -S 'git push'", "sudo -D /tmp sh -c 'git push'"):
            self.assertDenied(command, "GitHub write in shell text the guard cannot parse", cwd=self.allowed)

    def test_mentions_used_as_data_stay_allowed(self):
        for command in ("printf '%s' \"git push\" | kill-ring-put", 'grep -rn "git push" .',
                        "grep -n '$(git push)' file", 'rg "\\`git push\\`" docs', 'git commit -m "git push later"',
                        'git commit -m "Explain why \\`git push\\` is gated"', 'echo "it\'s \\$(git push)"',
                        "cat <<'EOF'\n$(git push)\nEOF", 'echo "a $(date) b" # $(git push) in a comment',
                        "echo 'eval \"git push\"' | pbcopy", "echo $((1<<2)) && git status", "bash -c 'git status'",
                        "echo 'gh pr list' | sh"):
            self.assertAllowed(command, cwd=self.foreign)

    def test_hidden_commands(self):
        hidden = shell_grammar.hidden_commands
        self.assertEqual(hidden('a "$(b c)" `d` <(e) "${X:-$(f)}"'), ["b c", "d", "e", "f"])
        self.assertEqual(hidden("sh -c 'a; b' x"), ["a; b", "x"])
        self.assertEqual(hidden("printf 'a\\nb' | bash"), ["a\nb"])
        self.assertEqual(hidden("echo y | xargs -I{} git {} -q"), ["git y -q"])
        self.assertEqual(hidden("bash <<'EOF'\nx $(y)\nEOF"), ["x $(y)\n"])
        self.assertEqual(hidden("grep '$(a)' \"\\$(b)\" # $(c)"), [])
        for command in ("a 'b", 'a "$(b', "a `b", "env -C /x b", "cat <<EOF"):
            with self.subTest(command=command), self.assertRaises(shell_grammar._Unparsed):
                hidden(command)


if __name__ == "__main__":
    unittest.main()
