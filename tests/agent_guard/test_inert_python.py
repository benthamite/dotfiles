"""agent_guard.inert_python: which inline Python may name a protected tool."""

import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard import inert_python  # noqa: E402

SEC = "secu" + "rity"
READ = f"{SEC} find-generic-password -w"


def heredoc(body: str, opener: str = "python3 - <<'EOF'", rest: str = "") -> str:
    return f"{opener}\n{body}\nEOF{rest}"


def decision(runtime: str, command: str) -> tuple[str, str]:
    tool = "Bash" if runtime == "claude" else "exec_command"
    result = run_engine(runtime, {"tool_name": tool, "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
    if result.returncode:
        return "failed", result.stderr
    fields = result.decision() or {}
    return fields.get("permissionDecision") or "allow", fields.get("permissionDecisionReason", "")


PROSE = f"account {SEC} matters"
INERT = {
    "json dump": f"import json\nrows = [{{'bio': '{PROSE}'}}]\nwith open('/tmp/out.json', 'w') as f:\n    json.dump(rows, f)",
    "loop over files": f"""from pathlib import Path
for name in ['a.md', 'b.md']:
    p = Path('/tmp') / name
    p.write_text(p.read_text().replace('old', '{PROSE}'))""",
    "pairs": f"""import re, pathlib
edits = [('a.md', 'x', '{PROSE}'), ('b.org', 'y', 'z')]
base = pathlib.Path.home() / 'notes'
for name, old, new in edits:
    p = base / name
    s = p.read_text(encoding='utf-8')
    assert s.count(old) == 1, (name, s.count(old))
    p.write_text(re.sub(old, lambda m: new, s))
print(len(edits), f"{{base}}: {{len(edits):>3}}")""",
    "dictionary": f"edits = {{'/tmp/a.md': '{PROSE}'}}\nfor path, text in edits.items():\n    open(path, 'a').write(text)",
    "helper function": f"""from pathlib import Path
def edit(path, old, new):
    p = Path(path)
    s = p.read_text()
    p.write_text(s.replace(old, new, 1))
edit('docs/a.md', 'old', '{PROSE}')
edit('docs/b.md', 'old', 'new')""",
    "reads a skill": f"import json\nprint(len(json.load(open('/r/{SEC}/evals.json'))))",
    "reads about secrets": f"print('{SEC}' in open('claude/context/secrets.md').read())",
    "comment": f"# {PROSE}\nprint(1)",
    "broker prose": "import json\nopen('/tmp/n.json', 'w').write(json.dumps({'t': 'op-automations run --env-file F -- x'}))",
    "plain format": f"print('{{:.2f}} {{0}} {{name!r}}'.format(1.5, name='{PROSE}'))",
    "identifier op": f"op = 'eq'\nif op == 'eq':\n    print('{PROSE}')",
}
# Each program names the tool in a string and has some way to run it, to read a
# credential, or to leave it where something else runs it.
ACTIVE = {
    "subprocess": f"import subprocess\nsubprocess.run('{READ}', shell=True)",
    "subprocess list": f"import subprocess\nprint(subprocess.check_output(['{SEC}', 'dump-keychain']))",
    "from os": f"from os import system\nsystem('{READ}')",
    "os": f"import os\nos.system('{READ}')",
    "os through a module": f"import pathlib\npathlib.os.system('{READ}')",
    "os through json": f"import json\njson.codecs.builtins.exec('{READ}')",
    "from pathlib import os": f"from pathlib import os\nos.system('{READ}')",
    "star import": f"from pathlib import *\nos.system('{READ}')",
    "relative import": f"from . import x\nx('{READ}')",
    "sys.modules": f"import sys\nsys.modules['os'].system('{READ}')",
    "module alias": f"import pathlib as j\nk = j\nk.os.system('{READ}')",
    "two modules under one name": f"import pathlib as a\nimport json as a\nprint('{READ}')",
    "__import__": f"__import__('os').system('{READ}')",
    "importlib": f"import importlib\nimportlib.import_module('os').system('{READ}')",
    "exec": f"exec('import os; os.system(\"{READ}\")')",
    "eval": f"eval('__import__(\"os\").system(\"{READ}\")')",
    "eval aliased": f"e = eval\ne('{READ}')",
    "eval in a map": f"list(map(eval, ['{READ}']))",
    "getattr": f"import pathlib\ngetattr(pathlib, 'o' + 's').system('{READ}')",
    "globals": f"globals()['__builtins__'].eval('{READ}')",
    "__builtins__": f"__builtins__.eval('{READ}')",
    "subclasses": f"[c for c in ().__class__.__base__.__subclasses__() if c.__name__ == 'Popen'][0]('{READ}', shell=True)",
    "function globals": f"def f(): pass\nf.__globals__['__builtins__'].eval('{READ}')",
    "generator frame": f"g = (x for x in [])\ng.gi_frame.f_builtins['eval']('{READ}')",
    "traceback frame": f"try:\n    1 / 0\nexcept Exception as e:\n    e.__traceback__.tb_frame.f_builtins['eval']('{READ}')",
    "format dunder": f"print('{{0.__class__}}'.format('{READ}'))",
    "joined format dunder": f"def f(): pass\nprint(('{{0._' + '_globals__}}').format(f), '{SEC}')",
    "format through a frame": f"g = (x for x in [])\nprint('{{0.gi_frame.f_globals[sys].modules[os].environ}}'.format(g), '{SEC}')",
    "format passed on": f"print(list(map(str.format, ['{{0.gi_frame}}'], [1])), '{SEC}')",
    "builtin shadowed in another scope": f"def f(eval=1): pass\neval('{READ}')",
    "builtin shadowed by an import": f"def f():\n    from json import loads as exec\nexec('{READ}')",
    "builtins shadowed in another scope": f"def f(__builtins__): pass\n__builtins__.get('eval')('{READ}')",
    "class hook": f"class A:\n    def __del__(self): pass\nprint('{READ}')",
    "decorator": f"@print\ndef f(): return '{READ}'",
    "rebound open": f"open = print\nopen('{READ}')",
    "rebound module": f"import json\njson = 1\nprint('{READ}')",
    "attribute assignment": f"import json\njson.dumps = print\nprint('{READ}')",
    "pickle": f"import pickle\npickle.loads(b'x')\nprint('{READ}')",
    "ctypes": f"import ctypes\nctypes.CDLL(None).system(b'{READ}')",
    "pty": f"import pty\npty.spawn(['{SEC}'])",
    "network": f"import urllib.request\nurllib.request.urlopen('http://x/?{SEC}')",
    "socket": f"import socket\nsocket.create_connection(('x', 1)).send(b'{SEC}')",
    "ssh key": f"print(open('/Users/x/.ssh/id_ed25519').read(), '{SEC}')",
    "split ssh key": f"print(open('/Users/x/.s' + 'sh/id_' + 'rsa').read(), '{SEC}')",
    "path from parts": f"from pathlib import Path\nfor d in ['.ssh']:\n    print((Path.home() / d / 'config').read_text(), '{SEC}')",
    "f-string path": f"d = 'sh'\nprint(open(f'/Users/x/.s{{d}}/x').read(), '{SEC}')",
    "dot dot": f"print(open('/Users/x/.config/a/../gh/hosts.yml').read(), '{SEC}')",
    "keychain file": f"print(open('/Users/x/Library/Keychains/login.keychain-db', 'rb').read(), '{SEC}')",
    "token store": f"print(open('/Users/x/.config/app/tokens.json').read(), '{SEC}')",
    "path from a file": f"print(open(open('/tmp/a.txt').read()).read(), '{SEC}')",
    "path from chr": f"print(open(''.join(chr(c) for c in [47, 120])).read(), '{SEC}')",
    "appended path": f"names = ['a.md']\nnames.append(chr(46) + 'x')\nfor n in names:\n    print(open(n).read(), '{SEC}')",
    "augmented path": f"p = '/tmp/'\np += chr(46)\nprint(open(p).read(), '{SEC}')",
    "parameter with a default": f"def f(p=chr(46)):\n    print(open(p).read(), '{SEC}')\nf()",
    "function passed on": f"def f(p):\n    print(open(p).read(), '{SEC}')\nlist(map(f, [chr(46)]))",
    "glob": f"from pathlib import Path\nfor p in Path.home().rglob('*'):\n    print(p.read_text(), '{SEC}')",
    "open passed on": f"print(list(map(open, ['a.md'])), '{SEC}')",
    "opener": f"open('a.md', opener=print)\nprint('{SEC}')",
    "unbound method": f"from pathlib import Path\nPath.write_text(Path('a.md'), '{READ}')",
    "script": f"open('/tmp/x.sh', 'w').write('{READ}')",
    "shell startup file": f"from pathlib import Path\n(Path.home() / '.zshrc').write_text('{READ}')",
    "python module": f"from pathlib import Path\nPath('json.py').write_text('{READ}')",
    "read-write mode": f"open('x.sh', 'r+').write('{READ}')",
    "computed mode": f"m = 'w'\nopen('x.sh', m).write('{READ}')",
    "moved document": f"from pathlib import Path\nPath('a.md').write_text('{READ}')\nPath('a.md').replace(Path('x.sh'))",
    "copied document": f"from pathlib import Path\nPath('a.md').write_text('{READ}')\nPath('a.md').copy(Path('x.sh'))",
    "name, not text": f"{SEC} = 1\nprint({SEC})",
    "does not parse": f"print '{READ}'",
}


class ProgramTests(unittest.TestCase):
    def test_inert_programs_pass_in_both_runtimes(self):
        for name, body in INERT.items():
            with self.subTest(name=name):
                self.assertEqual(inert_python.refusal(heredoc(body)), "")
            for runtime in ("claude", "codex"):
                with self.subTest(name=name, runtime=runtime):
                    self.assertEqual(decision(runtime, heredoc(body))[0], "allow")

    def test_active_programs_stay_denied_in_both_runtimes(self):
        for name, body in ACTIVE.items():
            with self.subTest(name=name):
                self.assertTrue(inert_python.refusal(heredoc(body)))
                self.assertEqual(inert_python.blank_inert_program(heredoc(body)), heredoc(body))
            for runtime in ("claude", "codex"):
                with self.subTest(name=name, runtime=runtime):
                    self.assertEqual(decision(runtime, heredoc(body))[0], "deny")

    def test_json_files_whose_strings_are_commands_are_not_documents(self):
        for name in ("settings.json", "settings.local.json", "hooks.json", "package.json"):
            with self.subTest(name=name):
                self.assertIn("not a plain document",
                              inert_python.refusal(heredoc(f"open('/x/.claude/{name}', 'w').write('{READ}')")))

    def test_listed_module_names_lead_to_no_module(self):
        for module, names in inert_python.MODULES.items():
            loaded = __import__(module)
            for name in names:
                with self.subTest(module=module, name=name):
                    self.assertNotIsInstance(getattr(loaded, name), type(sys))

    def test_attributes_hold_no_way_out(self):
        self.assertFalse([name for name in inert_python.ATTRIBUTES if name.startswith(("_", "f_", "gi_", "tb_", "co_"))])
        self.assertFalse(inert_python.ATTRIBUTES & {"system", "modules", "os", "open", "rename", "symlink_to", "glob",
                                                    "rglob", "iterdir", "walk", "buffer", "mro"})


class ShellTests(unittest.TestCase):
    """The shell around an inert program."""

    BODY = f"print('{READ}')"

    def test_allowed(self):
        for command in (heredoc(self.BODY, "cd /tmp && python3 - <<'EOF'"), heredoc(self.BODY, "python3 <<'EOF' | head -5"),
                        heredoc(self.BODY, "/usr/bin/python3 - <<\"EOF\" 2>&1 | tail -3"),
                        heredoc(self.BODY, rest="\ngit diff --stat\nwc -l a.md && ls")):
            with self.subTest(command=command):
                self.assertEqual(inert_python.refusal(command), "")
                self.assertEqual(decision("claude", command)[0], "allow")

    def test_output_or_files_that_run_stay_denied(self):
        for command in (heredoc(self.BODY, "python3 - <<'EOF' | sh"), heredoc(self.BODY, "python3 - <<'EOF' | head | bash"),
                        heredoc(self.BODY, "python3 - <<'EOF' > x.sh"), heredoc(self.BODY, "python3 - <<'EOF' | tee x.sh"),
                        heredoc(self.BODY, rest="\nsh a.md"), heredoc(self.BODY, rest="\nls; . a.md"),
                        heredoc(self.BODY, rest="\ngit -c core.pager=sh log"), heredoc(self.BODY, rest="\ncat a.md | sh"),
                        heredoc(self.BODY, "PYTHONPATH=/tmp/x python3 - <<'EOF'"),
                        heredoc(f"print(open('config.yml').read(), '{SEC}')", "cd ~/.config/gh && python3 - <<'EOF'"),
                        heredoc(f"print(open('gh/config.yml').read(), '{SEC}')", "cd '/x/.config' && python3 - <<'EOF'"),
                        heredoc(self.BODY, "python3 -m code <<'EOF'"), heredoc(self.BODY, "python3 - <<EOF"),
                        'eval "$(' + heredoc(self.BODY) + '\n)"', "(" + heredoc(self.BODY) + "\n) | sh",
                        heredoc(self.BODY, rest="\n" + heredoc("import os\nos.system('x')"))):
            with self.subTest(command=command):
                self.assertNotEqual(inert_python.refusal(command), "")
                self.assertEqual(inert_python.blank_inert_program(command), command)
                self.assertEqual(decision("claude", command)[0], "deny")

    def test_the_rest_of_the_command_is_still_judged(self):
        command = heredoc("print(1)", rest=f"\necho x | grep y; {READ}")
        self.assertEqual(decision("claude", command)[0], "deny")


class DenialTests(unittest.TestCase):
    def test_denial_names_the_word_the_reason_and_the_route(self):
        reason = decision("claude", heredoc(f"import os\nx = 1\nprint('{SEC}')"))[1]
        self.assertIn(f"It matched the word `{SEC}` on line 4.", reason)
        self.assertIn("this program is not, because it imports `os`", reason)
        self.assertIn("write the file with the Write or Edit tool", reason)

    def test_one_line_command(self):
        reason = decision("claude", f"tool --to {SEC}@example.com")[1]
        self.assertIn(f"It matched the word `{SEC}`. ", reason)


if __name__ == "__main__":
    unittest.main()
