"""agent_guard.inert_text: text a command only carries is not scanned as a command,
and text that can still run is."""

import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard.inert_text import PLACEHOLDER, mask_data_arguments, mask_inert_text  # noqa: E402
from agent_guard.shell_text import mask_heredoc_bodies  # noqa: E402

SEC = "secu" + "rity"
PUSH = "git push https://github.com/someone-else/not-owned.git master"
SEND = "/Users/tester/repos/dotfiles/bin/agent-send '*claude: x*'"
RING = "~/repos/dotfiles/claude/bin/kill-ring-put"


def denied(runtime: str, command: str) -> bool:
    tool = "Bash" if runtime == "claude" else "exec_command"
    result = run_engine(runtime, {"tool_name": tool, "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
    return result.returncode != 0 or (result.decision() or {}).get("permissionDecision") == "deny"


class MaskTests(unittest.TestCase):
    def test_masked(self):
        for command, expected in {
            "printf '%s' 'git push && x' | kill-ring-put": f"printf {PLACEHOLDER} {PLACEHOLDER} | kill-ring-put",
            f'echo "rm -rf x" | {RING} && ls': f"echo {PLACEHOLDER} | {RING} && ls",
            "echo 'a' 2>&1 | cat | head -3": f"echo {PLACEHOLDER} 2>&1 | cat | head -3",
            "sed -n '/git push/p' README.md": f"sed -n {PLACEHOLDER} README.md",
            "sed -nE '/a b/,/c\\/d/p' f": f"sed -nE {PLACEHOLDER} f",
            "grep -rn 'git push' docs | head": f"grep -rn {PLACEHOLDER} docs | head",
            "grep -n -A 3 -e 'a b' -e .env f": f"grep -n -A 3 -e {PLACEHOLDER} -e {PLACEHOLDER} f",
            "cd x && rg -g '*.md' -n 'git push' .": f"cd x && rg -g '*.md' -n {PLACEHOLDER} .",
            "grep --include '*.py' -- '-x y' f": f"grep --include '*.py' -- {PLACEHOLDER} f",
        }.items():
            with self.subTest(command=command):
                self.assertEqual(mask_data_arguments(command), expected)

    def test_only_the_safe_occurrence_is_masked(self):
        self.assertEqual(mask_data_arguments("printf 'git push' | cat; printf 'git push' | sh"),
                         f"printf {PLACEHOLDER} | cat; printf 'git push' | sh")

    def test_kept(self):
        for command in (
            "printf 'git push' | sh", "printf 'git push' | cat | sh", "printf 'git push' | xargs -I{} sh -c '{}'",
            "printf 'git push' | tee run.sh", "printf 'git push' > run.sh", "printf 'git push' | cat > run.sh",
            "printf 'git push'", "printf -v X 'git push' | cat", 'printf "$X a b" | cat',
            "PATH=/tmp/x printf 'a b' | cat", "printf 'a b' | PATH=/tmp/x cat", "printf '.env' | sort --files0-from=-",
            # The output, the meaning of a word or the input of a later stage is not what it seems.
            "(printf 'git push' | cat) | sh", "{ printf 'git push' | cat; } | sh",
            "bash -c \"$(printf 'git push' | cat)\"", "sh <(printf 'git push' | cat)", "eval `printf 'git push' | cat`",
            "alias cat=sh; printf 'git push' | cat", "cat() { sh; }; printf 'git push' | cat",
            "for x in 1\ndo\nprintf 'git push' | cat\ndone | sh", "while true; do\nprintf 'a b' | cat\ndone | sh",
            "if true\nthen\nprintf 'a b' | cat\nfi | sh", "exec >x.sh; printf 'git push' | cat",
            # Search patterns whose matches run, and operands that are files.
            "grep -h 'git push' cmds | sh", "grep 'git push' cmds > x.sh", "sed -n '/git push/p' cmds | sh",
            "sed -n '/x/e' f", "sed -n '1w .env' f", "sed '/a b/d' f", "sed -n '/a b/p' -i f", "grep -f '.env' f",
            "rg --pre 'cat .env' x", "rg --files '.env'", "grep '.env'*", "awk '/git push/' f",
        ):
            with self.subTest(command=command):
                self.assertEqual(mask_data_arguments(command), command)

    def test_optional_value_of_grep_context_does_not_hide_the_file(self):
        # `grep --context . FILE` searches FILE for `.`; only rg takes the next word as the value.
        for command in ("grep --context . FILE", "grep -n --context x FILE | head"):
            self.assertEqual(mask_data_arguments(command), command)
        self.assertEqual(mask_data_arguments("rg --context 2 x FILE"), f"rg --context 2 {PLACEHOLDER} FILE")

    def test_file_operands_stay(self):
        self.assertEqual(mask_data_arguments("grep -n KEY '/x/.env'"), f"grep -n {PLACEHOLDER} '/x/.env'")
        self.assertEqual(mask_data_arguments("grep -e KEY '.env'"), f"grep -e {PLACEHOLDER} '.env'")
        self.assertEqual(mask_data_arguments("rg -r KEY x '.env'"), "rg -r KEY x '.env'")


class HeredocTests(unittest.TestCase):
    def test_hand_off_mode_keeps_a_script_written_to_a_file(self):
        script = "cat > x.sh <<'EOF'\nrm things\nEOF"
        self.assertEqual(mask_inert_text(script, "handoff"), script)
        self.assertEqual(mask_inert_text(script), "cat > x.sh <<'EOF'\nEOF")
        self.assertEqual(mask_inert_text("agent-send X <<'EOF'\nrm things\nEOF", "handoff"), "agent-send X <<'EOF'\nEOF")

    def test_a_substitution_the_shell_runs_keeps_the_body(self):
        for body in ("$(cat .env)", "a `cat .env` b", "x\n${A:-$(cat .env)}\ny", "\\\\$(cat .env)"):
            for mode in ("sinks", "handoff", "nonshell"):
                command = f"kill-ring-put <<EOF\n{body}\nEOF"
                with self.subTest(body=body, mode=mode):
                    self.assertEqual(mask_heredoc_bodies(command, mode), command)
        for body, opener in (("$(cat .env)", "'EOF'"), ("\\$(cat .env) \\`x\\`", "EOF"), ("$HOME/.env", "EOF")):
            with self.subTest(body=body):
                self.assertEqual(mask_heredoc_bodies(f"cat <<{opener}\n{body}\nEOF"), f"cat <<{opener}\nEOF")
        self.assertIn(".env", mask_heredoc_bodies("cat <<EOF\n$(cat .env)"))


class EngineTests(unittest.TestCase):
    """The production chains of both runtimes."""

    TEXTS = (PUSH + " && gh pr create --fill", "source ~/.zshenv-secrets", "ssh host 'rm -rf /tmp/mine'",
             ";;; -*- lexical-binding: t -*-", "**Bold**\n* star\nDone?", f"Re-run the {SEC} audit.",
             "I ran ps aux and saw nothing.", "npx prettier --check .", "op item list", "Use `git push` here.")

    def check(self, commands, expected: bool):
        for runtime in ("claude", "codex"):
            for command in commands:
                with self.subTest(runtime=runtime, command=command):
                    self.assertEqual(denied(runtime, command), expected)

    def test_text_handed_to_a_person_or_session_passes(self):
        self.check([f"{helper} <<'EOF'\n{text}\nEOF" for helper in (SEND, RING) for text in self.TEXTS], False)

    def test_piped_text_and_patterns_pass(self):
        self.check([f"printf '%s' '{PUSH} && gh pr create --fill' | {RING}",
                    f"printf '%s' 'source ~/.zshenv-secrets' | {RING}", f'echo "{PUSH}" | {SEND}',
                    f"printf '%s' 'bash -c x; rm -rf y' | {RING}", "sed -n '/git push/p' README.md",
                    "grep -rn '.zshenv-secrets' docs", "grep -rn 'ssh host; rm -rf x' docs"], False)

    def test_text_that_runs_stays_denied(self):
        self.check([f"bash <<'EOF'\n{PUSH}\nEOF", f"printf '%s' '{PUSH}' | sh", f"printf '{PUSH}' | cat | bash",
                    f"sh -c '{PUSH}'", "bash <<'EOF'\nrm -rf x\nEOF", "printf 'rm -rf x' | bash",
                    "cat > x.sh <<'EOF'\nrm -rf x\nEOF\nbash x.sh", "grep -h 'rm -rf x' cmds | sh",
                    f"{SEND} <<'EOF' | sh\nrm -rf x\nEOF", "grep -n KEY '/x/.env'", "sed -n '1,5p' /x/.env",
                    "printf 'cat /x/.env' | sh"], True)

    def test_a_credential_read_in_an_unquoted_heredoc_is_denied(self):
        self.check([f"{reader} <<EOF\n{body}\nEOF" for reader in ("cat", SEND, RING) for body in (
            "$(cat /x/.env)", f"$({SEC} find-generic-password -w)", "`op read op://a/b/c`",
            "$(op-automations read op://a/b/c)", "$(rm -rf x)", f"$({PUSH})")], True)

    def test_raw_op_in_a_written_file(self):
        self.check(["cat > /tmp/s.py <<'EOF'\nop = 'eq'\nif op == 'eq':\n    pass\nEOF"], False)
        self.check([f"cat > /tmp/s.sh <<'EOF'\nop read op://a/b/c\nEOF\n{run}" for run in (
            "sh /tmp/s.sh", "chmod +x /tmp/s.sh", "/tmp/s.sh", ". /tmp/s.sh")] + ["sh <<'EOF'\nop item list\nEOF"], True)


class NothingRanTests(unittest.TestCase):
    """A denial of a compound command says that none of its parts ran."""

    NOTE = "No part of this command ran; re-run the other steps on their own."
    # The line that ends every denial (engine.AFTER_DENIAL).
    NEXT = 'Next: ~/repos/dotfiles/claude/context/gated-actions.md, "When a command is denied".'

    def reason(self, runtime, tool, tool_input):
        result = run_engine(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": str(ROOT)}, cwd=ROOT)
        return (result.decision() or {}).get("permissionDecisionReason", "")

    def test_compound_commands(self):
        for runtime, tool in (("claude", "Bash"), ("codex", "exec_command")):
            for command in ("ls && rm -rf x", "touch a; rm -rf x", "ls\nrm -rf x", "rm -rf x || true",
                            "cat > f <<'EOF'\nx\nEOF\nrm -rf x", "for f in a; do rm -rf $f; done"):
                with self.subTest(runtime=runtime, command=command):
                    reason = self.reason(runtime, tool, {"command": command})
                    self.assertEqual(reason.count(self.NOTE), 1)
                    self.assertTrue(reason.endswith(self.NOTE + "\n\n" + self.NEXT))

    def test_one_note_for_several_denials(self):
        self.assertEqual(self.reason("claude", "Bash", {"command": "rm -rf x; cat .env"}).count(self.NOTE), 1)

    def test_single_commands(self):
        for command in ("rm -rf x", "rm -rf 'a; b && c'", "cat .env | head", "bash <<'EOF'\nrm -rf x\nEOF",
                        "rm -rf x 2>&1"):
            with self.subTest(command=command):
                reason = self.reason("claude", "Bash", {"command": command})
                self.assertIn("BLOCKED", reason)
                self.assertNotIn(self.NOTE, reason)
                self.assertTrue(reason.endswith("\n\n" + self.NEXT))
                self.assertEqual(reason.count(self.NEXT), 1)

    def test_every_tool_s_denial_ends_with_where_to_read_next(self):
        for runtime, tool, tool_input in (("claude", "Read", {"file_path": "/x/.env"}),
                                          ("claude", "Monitor", {"command": "cat /x/.env"}),
                                          ("codex", "exec_command", {"cmd": "cat /x/.env"})):
            with self.subTest(tool=tool):
                self.assertTrue(self.reason(runtime, tool, tool_input).endswith("\n\n" + self.NEXT))

    def test_codex_programs(self):
        one = 'const r = await tools.exec_command({cmd: "cat /x/.env"}); text(r.output);'
        two = one + ' const s = await tools.exec_command({cmd: "ls"}); text(s.output);'
        for program, count in ((one, 0), (two, 1), (one.replace("cat", "ls && cat"), 1)):
            with self.subTest(program=program):
                reason = self.reason("codex", "functions.exec", {"input": program})
                self.assertIn("BLOCKED", reason)
                self.assertEqual(reason.count(self.NOTE), count)

    def test_other_tools(self):
        self.assertNotIn(self.NOTE, self.reason("claude", "Read", {"file_path": "/x/.env"}))


if __name__ == "__main__":
    unittest.main()
