"""agent_guard.policies.saved_result_sed: `sed` on a saved tool result in a Claude Bash command.

PROMPTED holds the shape of each of the 14 `sed` commands that Pablo approved
at a prompt between 2026-12-06 and 2026-12-09, and PASSED starts with the
shapes of recorded commands that ran unprompted. The project, session and file
names and the patterns are replaced by neutral ones.
"""

import os
import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard import engine  # noqa: E402
from agent_guard.core import CLAUDE, CODEX, Call, Result  # noqa: E402
from agent_guard.policies import saved_result_sed  # noqa: E402
from agent_guard.policies.saved_result_sed import line_print, saved_result  # noqa: E402

HOME = "/Users/u"
TR = f"{HOME}/.claude-work/projects/-Users-u-repos-project/0f0f0f0f-0000-4000-8000-000000000001/tool-results"

# command -> the `sed` commands the denial names
PROMPTED = {
    f"""F={TR}/b0aaaaaa1.txt; sed -n '200,$p' $F | cut -c1-190; cd ~/repos/project; grep -n "def run" -A14 tests/test_a.py; grep -n "def _last\\|def finish" tests/test_a.py | head""":
        ["sed -n '200,$p'"],
    f"F={TR}/b0aaaaaa2.txt; sed -n '25,$p' $F | tail -c +29001 | head -c 29500": ["sed -n '25,$p'"],
    f"F={TR}/b0aaaaaa2.txt; sed -n '25,$p' $F | tail -c +58501": ["sed -n '25,$p'"],
    f"""sed -n '/### date:20000101/,$p' "{TR}/b0aaaaaa3.txt" | cut -f1-3 | cut -c1-170 | grep -vE "^(Mon|Tue) ... .{{11,13}} 2000" | head -170""":
        ["sed -n '/### date:20000101/,$p'"],
    f"sed -n '/^ALPHA/,/^beta/p' {TR}/b0aaaaaa4.txt | cut -c1-230": ["sed -n '/^ALPHA/,/^beta/p'"],
    f"sed -n '4,$p' {TR}/b0aaaaaa5.txt | head -c 27000": ["sed -n '4,$p'"],
    f"cd /Users/u/repos/project; sed -n 214,230p docs/notes.md; sed 's/source:.*//' {TR}/b0aaaaaa6.txt | sed -n '/#####/,$p' | cut -c1-330 | head -c 24000":
        ["sed 's/source:.*//'"],
    f"sed -n '40,$p' {TR}/b0aaaaaa7.txt": ["sed -n '40,$p'"],
    f"sed -n '30,$p' {TR}/b0aaaaaa8.txt | cut -c1-420 | head -c 24000": ["sed -n '30,$p'"],
    f"F={TR}/b0aaaaaa9.txt; grep -n -E '^=====|^====X' $F; grep -i -E 'word([^s]|$)' $F | grep -i -E '12|34|abc' | cut -c1-300 | head -45; sed -n '/^=====/,$p' $F | cut -c1-260 | head -60":
        ["sed -n '/^=====/,$p'"],
    f"F={TR}/b0aaaaab1.txt; sed -n '26,$p' $F | cut -c1-260 | head -c 26000": ["sed -n '26,$p'"],
    f"""f={TR}/b0aaaaab2.txt; sed -n '/==== B/,$p' $f | cut -c1-2500; echo; echo OTHERS; sed '/==== B/,$d' $f | tail -n +14 | grep -i -v "2000-01-01" | cut -c1-260 | head -70""":
        ["sed -n '/==== B/,$p'", "sed '/==== B/,$d'"],
    f"F={TR}/b0aaaaab3.txt; sed -n '/^#### one/,/^#### two/p' $F": ["sed -n '/^#### one/,/^#### two/p'"],
    f"F={TR}/b0aaaaab3.txt; sed -n '/^#### two/,/^#### three/p' $F": ["sed -n '/^#### two/,/^#### three/p'"],
}

# Other spellings of the same thing; the first four were recorded too.
ALSO_REFUSED = {
    f"T={TR}; sed -n '12,$p' $T/b0x.txt | cut -c1-420 | head -110": ["sed -n '12,$p'"],
    f"sed 's/^\\(.\\{{420\\}}\\).*/\\1/' {TR}/b0x.txt | grep -v '^==' | sort -u | head -110": ["sed 's/^\\(.\\{420\\}\\).*/\\1/'"],
    f"cd /Users/u/repos/project; F={TR}/b0x.txt; sed '/^=====/,$d' $F | cut -c1-420 | sed -n '4,200p'": ["sed '/^=====/,$d'"],
    f"sed -n '497,520p;' {TR}/b0x.txt": ["sed -n '497,520p;'"],
    f'F={TR}/b0x.txt; sed -n \'/a/,/b/p\' "$F"': ["sed -n /a/,/b/p"],
    f"F={TR}/b0x.txt; sed -n '/a/,/b/p' ${{F}}": ["sed -n /a/,/b/p"],
    f"D={TR}; G=$D/b0x.txt; sed -n '12,$p' \"$G\"": ["sed -n '12,$p'"],
    f"export F={TR}/b0x.txt && sed -n '12,$p' $F": ["sed -n '12,$p'"],
    "sed -n '12,$p' ~/.claude/projects/p/s/tool-results/b0x.txt": ["sed -n '12,$p'"],
    "sed -n '12,$p' $HOME/.claude-work/projects/p/s/tool-results/b0x.txt": ["sed -n '12,$p'"],
    'F="${HOME}/.claude-work/projects/p/s/tool-results/b0x.txt"; sed -n \'12,$p\' "$F"': ["sed -n '12,$p'"],
    f"sed -n -e '1,5p' {TR}/b0x.txt": ["sed -n -e 1,5p"],
    f"sed -n --expression='/a/,$p' {TR}/b0x.txt": ["sed -n '--expression=/a/,$p'"],
    f"sed '1,10d' {TR}/b0x.txt | cut -c1-420": ["sed 1,10d"],
    f"sed -E -n '/a|b/p' {TR}/b0x.txt {TR}/b0y.txt": ["sed -E -n '/a|b/p'"],
    f"sed 5q {TR}/*.txt": ["sed 5q"],
    f"/usr/bin/sed -n '$p' {TR}/b0x.txt": ["sed -n '$p'"],
    f"sed -i '' 's/a/b/' {TR}/b0x.txt": ["sed -i '' s/a/b/"],
    f"F={TR}/b0x.txt; n=$(sed -n '/^total/p' $F | wc -l); echo $n": ["sed -n '/^total/p'"],
    f"F={TR}/b0x.txt; bash -c \"sed -n '/^a/,/^b/p' $F\"": ["sed -n '/^a/,/^b/p'"],
    f"for n in 1 2; do sed -n \"/^$n/p\" {TR}/b0x.txt; done": ["sed -n '/^$n/p'"],
}

PASSED = (
    f"sed -n 8,400p {TR}/b0x.txt | cut -c1-600",
    f"F={TR}/b0x.txt; sed -n '105,118p;355,392p;489,516p' $F",
    f"F={TR}/b0x.txt; sed -n '283,299p;740,746p;359,373p' \"$F\" | cut -c1-900",
    f"sed -n '14,60p' {TR}/b0x.txt | cut -c1-350",
    f"T={TR}; sed -n '40,330p' $T/b0x.txt | head -c 27000",
    f"sed -n 5p {TR}/b0x.txt; sed -n ' 1,5p ; 9p ' {TR}/b0x.txt; sed -nE '1,5p' {TR}/b0x.txt {TR}/b0y.txt",
    # sed reading a pipe has no file operand
    f"T={TR}; cut -c1-260 $T/b0x.txt | sed -n '18,140p'",
    f'grep -v "^-" {TR}/b0x.txt | sed -n 60,620p',
    f"F={TR}; grep -n '^==' $F/b0x.txt $F/b0y.txt | sed 's/.*txt:[0-9]*:==//' | cut -c1-90 | sort -u",
    f"cat {TR}/b0x.txt | sed -n '/^a/,/^b/p'", f"sed -n '/^a/,/^b/p' < {TR}/b0x.txt",
    # a relative operand is not judged: Claude Code stopped none
    f"cd {TR}/; sed -n '21,$p' b0x.txt | cut -c1-260 | head -c 24000", f"cd {TR} && sed '/^====$/,$d' b0x.txt",
    f"cd {TR}/..; sed -n '/a/,$p' tool-results/b0x.txt",
    # the other readers are left alone
    f"awk '/^a/,/^b/' {TR}/b0x.txt", f"grep -n PATTERN {TR}/b0x.txt", f"head -c 3000 {TR}/b0x.txt",
    f"tail -n +30 {TR}/b0x.txt | cut -c1-200", f"wc -l {TR}/b0x.txt", f"cat {TR}/b0x.txt",
    f"cp {TR}/b0x.pdf /private/tmp/scratch/x.pdf",
    # sed on files that are not saved tool results
    "sed -n '/^a/,/^b/p' src/model.mjs", "sed -n '30,$p' /private/tmp/scratch/out.txt",
    "sed -n '30,$p' /private/tmp/tool-results/out.txt", f"sed -n '30,$p' {HOME}/repos/project/tool-results/out.txt",
    f"sed -n '/a/,$p' {HOME}/.claude-work/projects/p/session.jsonl", f"F={TR}/b0x.txt; sed -n '30,$p' notes.txt; wc -l $F",
    f"sed -n '/a/,$p' /Users/other/.claude/projects/p/s/tool-results/b0x.txt",
    # text that only mentions the command
    f"echo \"sed -n '30,\\$p' {TR}/b0x.txt\"", f"cat > notes.md <<'EOF'\nsed -n '/a/,$p' {TR}/b0x.txt\nEOF",
    f"grep -c \"sed -n '/a/,/b/p' {TR}/b0x.txt\" notes.md", f"git commit -m \"Stop sed -n '30,\\$p' {TR}/b0x.txt\"",
    # operands the policy cannot read, and commands it cannot parse
    f"for f in {TR}/a.txt {TR}/b.txt; do sed -n '/a/,$p' \"$f\"; done",
    f"sed -n '/a/,$p' \"$(ls -t {TR}/*.txt | head -1)\"", f"sed -n '/a/,$p' {TR}/b0x.txt 'unclosed",
    "sed -n '/a/,$p' \"$CLAUDE_CONFIG_DIR/projects/p/s/tool-results/b0x.txt\"",
    # a variable set after the command, or only for it
    f"sed -n '/a/,$p' $F; F={TR}/b0x.txt", f"F={TR}/b0x.txt sed -n '/a/,$p' $F",
)


def call(command, tool="Bash", runtime=CLAUDE, key="command"):
    payload = {"tool_name": tool, "tool_input": {key: command}, "cwd": f"{HOME}/repos/project"}
    return Call.from_payload(runtime, payload, env={"HOME": HOME, "CLAUDE_CONFIG_DIR": f"{HOME}/.claude-work"})


class SavedResultSedTests(unittest.TestCase):
    def test_every_recorded_prompting_command_is_refused(self):
        self.assertEqual(len(PROMPTED), 14)
        for command, seds in PROMPTED.items():
            with self.subTest(command=command):
                self.assertEqual(saved_result_sed.findings(command, HOME), seds)
                result = saved_result_sed.decide(call(command))
                self.assertEqual(result.decision, "deny")
                self.assertTrue(result.reason.startswith(f"BLOCKED: `{seds[0]}`"))
                self.assertIn("reads a saved tool result (a file under `tool-results` in a `~/.claude*` folder), and its "
                              "program is not a numbered line print.", result.reason)
                self.assertIn("Read a saved tool result with the Read tool (offset and limit). To find a pattern first, "
                              "`grep -n PATTERN FILE`; `awk` also works for pattern ranges", result.reason)

    def test_other_spellings_are_refused(self):
        for command, seds in ALSO_REFUSED.items():
            with self.subTest(command=command):
                self.assertEqual(saved_result_sed.findings(command, HOME), seds)
                self.assertEqual(saved_result_sed.decide(call(command)).decision, "deny")

    def test_line_prints_other_readers_and_other_files_are_allowed(self):
        for command in PASSED:
            with self.subTest(command=command):
                self.assertEqual(saved_result_sed.findings(command, HOME), [])
                self.assertEqual(saved_result_sed.decide(call(command)), Result.allow())

    def test_line_print_is_claude_codes_allowlist(self):
        for arguments in (["-n", "5p"], ["-n", "1,5p"], ["-n", "1,5p;8p"], ["-n", " 1,5p ; 8p "], ["-n", "p"],
                          ["-nE", "1,5p"], ["-n", "-E", "1,5p", "file"], ["--quiet", "1,5p"], ["--silent", "-r", "1,5p"],
                          ["-n", "--", "1,5p", "file"], ["-n", "1,5p", "a", "b"], ["-zn", "3p"]):
            self.assertTrue(line_print(arguments), arguments)
        for arguments in (["1,5p"], ["-E", "1,5p"], ["-n"], ["-n", ""], ["-n", "1,$p"], ["-n", "$p"], ["-n", "/a/p"],
                          ["-n", "/a/,/b/p"], ["-n", "1,5p;"], ["-n", "1,5 p"], ["-n", "1~2p"], ["-n", "5,10!p"],
                          ["-n", "1,5p\n9p"], ["-n", "-e", "1,5p"], ["-ne", "1,5p"], ["-n", "--expression=1,5p"],
                          ["-n", "-f", "prog.sed"], ["-n", "-i", "1,5p"], ["-ni", "1,5p"], ["-n", "1,5p", "-"],
                          ["-n", "s/a/b/p"], ["-n", "1,5d"], ["-n", "1,5w out"], ["-n", "١,٥p"]):
            self.assertFalse(line_print(arguments), arguments)

    def test_saved_result_paths(self):
        for path in (f"{TR}/b0x.txt", f"{HOME}/.claude/projects/p/s/tool-results/b0x.txt",
                     f"{HOME}/.claude-two/projects/p/tool-results/pdf/page.txt", f"{TR}/*.txt"):
            self.assertTrue(saved_result(path, HOME), path)
        for path in (TR, f"{HOME}/.claude/projects/p/s/notes/b0x.txt", f"{HOME}/.claude/tool-results",
                     f"{HOME}/.claude.json", f"{HOME}/claude/projects/p/s/tool-results/b0x.txt",
                     f"{HOME}/repos/.claude/tool-results/b0x.txt", "/private/tmp/.claude/p/tool-results/b0x.txt",
                     "/Users/other/.claude/projects/p/s/tool-results/b0x.txt"):
            self.assertFalse(saved_result(path, HOME), path)

    def test_only_claude_bash_is_judged(self):
        command = f"sed -n '30,$p' {TR}/b0x.txt"
        self.assertEqual(saved_result_sed.decide(call(command)).decision, "deny")
        self.assertEqual(saved_result_sed.decide(call(command, runtime=CODEX, tool="exec_command", key="cmd")), Result.allow())
        self.assertEqual(saved_result_sed.decide(call(command, runtime=CODEX)), Result.allow())
        self.assertEqual(saved_result_sed.decide(call(command, tool="Write", key="content")), Result.allow())
        self.assertIn(saved_result_sed, list(engine.policies_for(CLAUDE, "Bash")))
        for runtime, tool in ((CLAUDE, "Write"), (CLAUDE, "Edit"), (CLAUDE, "Read"), (CODEX, "Bash"),
                              (CODEX, "exec_command"), (CODEX, "functions.exec"), (CODEX, "apply_patch")):
            self.assertNotIn(saved_result_sed, list(engine.policies_for(runtime, tool)), (runtime, tool))

    def test_engine_denies_with_the_forms_to_use(self):
        home = os.path.expanduser("~")
        command = f"F={home}/.claude/projects/p/s/tool-results/b0x.txt; sed -n '/^a/,/^b/p' $F | cut -c1-200"
        result = run_engine(CLAUDE, {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
        decision = result.decision()
        self.assertEqual(decision["permissionDecision"], "deny")
        reason = decision["permissionDecisionReason"]
        self.assertIn("BLOCKED: `sed -n '/^a/,/^b/p'` reads a saved tool result", reason)
        self.assertIn("`tail -n +N FILE` prints from line N on. `sed -n 'N,Mp' FILE` stays allowed, with several ranges "
                      "joined by `;`.", reason)
        self.assertTrue(reason.endswith(engine.NOTHING_RAN + "\n\n" + engine.AFTER_DENIAL))

    def test_engine_stays_silent_on_a_line_print(self):
        """No decision at all: Claude Code's own checks still judge the command."""
        home = os.path.expanduser("~")
        command = f"sed -n '14,60p' {home}/.claude/projects/p/s/tool-results/b0x.txt"
        result = run_engine(CLAUDE, {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
        self.assertIsNone(result.decision())


if __name__ == "__main__":
    unittest.main()
