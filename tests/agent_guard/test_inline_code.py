"""agent_guard.inline_code: a program on an interpreter's command line is judged
like the same program in a heredoc. Payloads only; nothing here is run."""

import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard.inline_code import programs  # noqa: E402

SEC, PB, BROKER = "secu" + "rity", "pb" + "paste", "op-" + "automations"
READ = f"{SEC} find-generic-password -w -s fixture"


def denied(runtime: str, command: str, nested: bool = False) -> bool:
    tool, tool_input = ("Bash", {"command": command}) if runtime == "claude" else ("exec_command", {"cmd": command})
    if nested:
        import json
        tool = "functions.exec"
        tool_input = {"input": f"const r = await tools.exec_command({{cmd: {json.dumps(command)}}}); text(r.output);"}
    result = run_engine(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": str(ROOT)}, cwd=ROOT)
    return result.returncode != 0 or (result.decision() or {}).get("permissionDecision") == "deny"


class InlineCodeTests(unittest.TestCase):
    def check(self, commands, expected: bool):
        for command in commands:
            # Codex's functions.exec also denies some harmless mentions, by other rules.
            for runtime, nested in (("claude", False), ("codex", False), ("codex", True))[:3 if expected else 2]:
                with self.subTest(runtime=runtime, nested=nested, command=command):
                    self.assertEqual(denied(runtime, command, nested), expected)

    def test_python_that_runs_a_credential_tool(self):
        self.check([
            f"""python3 -c "import os; os.system('{READ}')\"""", f"""python3 -c 'import os; os.popen("{PB}").read()'""",
            f"""python3 -c 'import subprocess; subprocess.run(["{SEC}", "dump-keychain"])'""",
            f"""python3 -c 'import subprocess; subprocess.run(["{BROKER}", "read", "op://a/b/c"])'""",
            f"""python3 -c '__import__("os").system("{READ}")'""", f"""python3 -c 'exec("import os; os.system(\\"{PB}\\")")'""",
            f"""python3 -c 'import os; getattr(os, "sys" + "tem")("{BROKER} read op://a/b/c")'""",
            # Spelled so that the name is not in the text.
            """python3 -c 'import os; os.system("\\x70bpaste")'""", """python3 -c 'import os; os.system("pb" "paste")'""",
            # Other ways to give Python its code.
            f"""python3 -Ic 'import os; os.system("{PB}")'""", f"""python3 -W ignore -c 'import os; os.system("{PB}")'""",
            f"""python3 -c'import os; os.system("{PB}")'""", f"""/usr/bin/env python3 -c 'import os; os.system("{PB}")'""",
            f"""uv run python -c 'import os; os.system("{PB}")'""", f""".venv/bin/python3.12 -c 'import os; os.system("{PB}")'""",
            f"""PY=python3; "$PY" -c 'import os; os.system("{PB}")'""", f"""xargs python3 -c 'import os; os.system("{PB}")' < f""",
            f"""python3 -c 'import subprocess, sys; subprocess.run(sys.argv[1:])' '{SEC}' dump-keychain""",
        ], True)

    def test_other_interpreters(self):
        self.check([
            f"""node -e 'require("child_process").execSync("{READ}")'""", f"""node -pe 'require("child_process").execSync("{PB}")'""",
            f"""node --eval='require("child_process").execSync("{PB}")'""", f"""bun -e 'Bun.spawnSync(["{PB}"])'""",
            f"""deno eval 'new Deno.Command("{PB}").outputSync()'""", f"""perl -e 'system("{READ}")'""",
            f"""perl -lne 'print qx({PB})' f""", f"""ruby -rjson -e 'puts `{PB}`'""", f"""php -r 'system("{PB}");'""",
            f"""osascript -e 'do shell script "{READ}"'""", f"""osascript -l JavaScript -e 'app.doShellScript("{PB}")'""",
            f"""awk 'BEGIN {{ system("{PB}") }}'""", f"""awk 'BEGIN {{ "{PB}" | getline x; print x }}'""",
            f"""emacs --batch --eval '(princ (shell-command-to-string "{PB}"))'""",
            f"""node -e 'require("child_process").execSync("{BROKER} read op://a/b/c")'""",
        ], True)

    def test_inside_other_commands(self):
        code = f"""import os; os.system("{PB}")"""
        self.check([f"cd /tmp && python3 -c '{code}' | head -1", f"x=$(python3 -c '{code}')", f"(python3 -c '{code}')",
                    f"if true; then python3 -c '{code}'; fi", f"echo \"$(python3 -c '{code}')\"",
                    f"bash -c \"python3 -c 'import os; os.system(\\\"{PB}\\\")'\""], True)

    def test_text_that_can_reach_a_shell(self):
        show = f"""python3 -c 'print("{READ}")'"""
        self.check([show + " | sh", f"eval \"$({show})\"", show + " > x.sh", show + " | tee x.sh", f"x=$({show}); $x",
                    f"""python3 -c 'open("a.md", "w").write("{READ}")'; sh a.md""",
                    f"""python3 -c "print('{SEC} $X')\""""], True)

    def test_same_decision_as_the_heredoc(self):
        for interpreter, flag, body in (
            ("python3", "-c", f'print("{SEC}")'), ("python3", "-c", f'import os\nos.system("{PB}")'), ("python3", "-c", "print(1)"),
            ("python3", "-c", f'import socket\nprint("{SEC}")'), ("node", "-e", f'console.log("{PB}")'),
            ("node", "-e", "console.log(1)"), ("ruby", "-e", f'puts "{SEC}"'), ("perl", "-e", 'print "x"'),
            ("python3", "-c", f'print("{BROKER}")'), ("node", "-e", f'console.log("{BROKER}")'),
        ):
            for runtime in ("claude", "codex"):
                with self.subTest(interpreter=interpreter, body=body, runtime=runtime):
                    self.assertEqual(denied(runtime, f"{interpreter} {flag} '{body}'"),
                                     denied(runtime, f"{interpreter} - <<'EOF'\n{body}\nEOF"))

    def test_raw_op_in_a_program(self):
        bodies = ("import subprocess\nsubprocess.run([\"op\", \"read\", \"op://a/b/c\"])",
                  "import subprocess\nsubprocess.run([\n  \"/opt/homebrew/bin/op\",\n  \"item\", \"get\"])",
                  "import os\nos.system(\"op read op://a/b/c\")")
        self.check([f"python3 -c '{body}'" for body in bodies] + [f"python3 - <<'EOF'\n{body}\nEOF" for body in bodies]
                   + ["""node -e 'require("child_process").execFileSync("op", ["read", "op://a/b/c"])'""",
                      "ruby -e 'puts `op read op://a/b/c`'", "ruby - <<'EOF'\nx = \"#{`op read op://a/b/c`}\"\nprint(x)\nEOF"], True)
        # Markdown in a string of a file edit.
        self.check(["python3 - <<'EOF'\np = 'tool'\ns = open(p).read()\n"
                    "open(p, 'w').write(s.replace('a', 'written by `op read -o FILE`'))\nEOF"], False)
        self.check(["""python3 -c 'import subprocess; op = "eq"; print({"op": "read"}); subprocess.run(["ls", op])'""",
                    "python3 - <<'EOF'\nimport subprocess\nfor op in ('add', 'item'):\n    subprocess.run(['x', op])\nEOF"], False)

    def test_harmless_programs_and_arguments_pass(self):
        self.check([
            f"""python3 -c 'print("{SEC}")'""", f"""python3 -c "print('{BROKER}')" | head -3""",
            f"""cat a.json | python3 -c "import json, sys; print(json.load(sys.stdin)['{SEC}'])\"""",
            f"""gh api x | python3 -c 'import json,sys; d=json.load(sys.stdin); print(d["{SEC}_and_analysis"])' && ls""",
            "python3 -c 'import subprocess; subprocess.run([\"ls\"])'", "node -e 'console.log(process.version)'",
            f"python3 tool.py -c '{SEC} fixes'", f"python3 -m pytest -c '{SEC}.ini'", f"perl tool.pl -e '{SEC}'",
            f"awk '/{SEC}/ {{ print $1 }}' notes.txt", f"awk '/a|{SEC}/ || /b/' notes.txt",
            f"""emacsclient -n -e '(find-file "/x/{SEC}/a.org")'""", f"grep -rn python -e '{SEC}' docs",
            f"""git commit -m "Deny python3 -c 'os.system({SEC})'" -- a""",
        ], False)

    def test_programs_are_found_by_what_runs(self):
        self.assertEqual([p.interpreter for p in programs("python3 -c 'a'; echo \"$(node -e 'b')\"")], ["python3", "node"])
        self.assertEqual(programs("python3 x.py -c a; echo python3 -c b; python3 - <<'EOF'\nc\nEOF"), [])


if __name__ == "__main__":
    unittest.main()
