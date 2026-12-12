"""agent_guard.policies.double_dollar: two dollar signs before a bracket in a Claude Bash command.

STOPPED holds the shape of each of the 15 commands that Claude Code's removal
check stopped between 2026-12-06 and 2026-12-09: the commands around the
script are kept, and paths, names and script bodies are replaced by neutral
ones. 11 hold the brace form (a template string printing a dollar amount), 4
only the parenthesis form (a helper named with two dollar signs).
"""

import json
import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard import engine  # noqa: E402
from agent_guard.core import CLAUDE, CODEX, Call, Result  # noqa: E402
from agent_guard.policies import double_dollar  # noqa: E402

STOPPED = {
    "python heredoc, then a piped test run": r"""cd ~/repos/project && python3 - <<'EOF'
p = 'src/page.mjs'
s = open(p).read()
def rep(a, b):
    global s
    assert a in s
    s = s.replace(a, b)
rep("rate = $${f(r.rate, 2)}.`);", "rate: $${f(r.hour, 2)}; ${Math.round(100 * r.share)}% of the time.`);")
open(p, 'w').write(s)
EOF
node --test test/a.test.mjs test/b.test.mjs 2>&1 | grep -E "^✖|is not|Error|test.mjs:[0-9]+:[0-9]+\)$|^ℹ (pass|fail)" | head -40""",
    "assignment, script written with cat, then run": r"""D=/private/tmp/scratch/check.x1
cat > $D/b.mjs <<'E'
import { rank } from '/Users/u/repos/project/src/core.mjs';
const show = (tag, o) => console.log(tag, o.map(e => `${e.ids.join('+')}: ratio ${e.ratio.toFixed(3)} $${e.value.toFixed(1)}/${e.cost.toFixed(1)}`).join(' | '));
E
node $D/b.mjs""",
    "two heredocs and a loop": r"""cd ~/repos/project && python3 - <<'E'
print(len(open('src/core.mjs').read()))
E
S=/private/tmp/scratch/pilot; node --test test/ > $S/tests.txt 2>&1; grep -E "^(✖|ℹ (pass|fail))|Error" $S/tests.txt
node tools/build.mjs --partial --out $S/data.json | grep -E "^!|problems"
cat > $S/w.mjs <<'E'
console.log(`\n## ${p} ${mode} total ${r.total.toFixed(0)} h; hour $${r.hour}; entries: ${r.entries.filter(e=>e.ratio>=1).length}`);
E
(for a in "us full" "eu full"; do node $S/w.mjs ${=a} > "$S/o-${a// /-}.txt" 2>&1 & done; wait); cat $S/o-us-full.txt $S/o-eu-full.txt""",
    "python heredoc, build, script written to an absolute path": r"""python3 -I - <<'EOF'
import json
print(sorted(json.load(open('data/items.json')))[:3])
EOF
P=/private/tmp/scratch/preview; node tools/build.mjs --out $P/data.json && cat > /private/tmp/scratch/rank.mjs <<'EOF'
r.entries.slice(0, v === 0 ? 45 : 22).forEach((e, i) => console.log(`${i + 1}. ${e.ids.join(' + ')} | $${e.first.toFixed(0)} cost ${e.cost.toFixed(0)}`));
EOF
node /private/tmp/scratch/rank.mjs 0""",
    "greps and a sed around two heredocs": r"""grep -n 'function total' -A45 src/core.mjs | head -70; python3 -I - <<'EOF'
print(1)
EOF
sed -n '/for (const \[a, b\]/,/^    }$/p' src/core.mjs | grep -n 'ws'
cat > /private/tmp/scratch/sens.mjs <<'EOF'
const go = (label, data, s) => { const r = rank(data, s); console.log(`\n== ${label}: ${r.count}`); r.entries.filter((e) => e.ratio > 1).forEach((e) => console.log(`  $${e.value.toFixed(0)} ${e.ids[0]}`)); };
EOF
node /private/tmp/scratch/sens.mjs""",
    "cd, assignment, cat heredoc, background jobs": r"""cd ~/repos/project; P=/private/tmp/scratch; cat > $P/list.mjs <<'E'
const show = (r, min) => r.entries.filter((e) => e.ratio > min).forEach((e) => console.log(e.ratio.toFixed(2), `$${e.first.toFixed(0)} cost ${e.cost.toFixed(0)}`, e.ids.join(' + ')));
E
for x in a b c; do node $P/list.mjs $x > $P/list-$x.txt & done; (node --test test/ > $P/test.txt 2>&1; tail -9 $P/test.txt) & wait; cat $P/list-?.txt; node tools/page.mjs --data $P/preview/data.json --out $P/preview/site/page.html""",
    "assignment && cat heredoc, then run": r"""P=/private/tmp/scratch && cat > $P/fast/one.mjs <<'E'
const go = (name, q) => { const r = rank(d, { quick: q }); console.log(name, r.entries.map((e) => `${e.label}: $${e.value.toFixed(0)}`)); };
E
node $P/fast/one.mjs""",
    "quoted target, then a chain of readers": r"""S=/private/tmp/scratch && cat > "$S/ask.mjs" <<'E'
const one = (ids, s = {}) => rank(d, s).entries.map((e) => `${e.ids[0]}@${e.level}: $${Math.round(e.value)}/$${Math.round(e.cost)} = ${e.ratio.toFixed(2)}`).join('\n');
E
node "$S/ask.mjs"; sed -n 1,66p docs/notes.md | cut -c1-700; grep -n "perYear =" -A4 src/ui.js; grep -n "data-id" src/ui.js | cut -c1-200 | head -20; cat src/ui.css; grep -n "label\|Label\|for:" src/ui.js test/a.test.mjs | cut -c1-300""",
    "helper call in a python heredoc, then syntax checks": r"""cd /Users/u/repos/app/worker && python3 - <<'EOF'
p = 'public/app.js'
s = open(p).read()
s = s.replace('''  unwrap($$("#list .row"));''', '''  $$("#list .button").forEach((b) => b.remove());
  unwrap($$("#list .row"));''')
open(p, 'w').write(s)
EOF
node --check public/app.js && node --check tests/e2e/run.mjs && tail -12 /private/tmp/scratch/page/run.log | cut -c1-600""",
    "cd; assignment; python heredoc; in-place sed": r"""cd ~/repos/project; S=/private/tmp/scratch; python3 - <<'E'
u = open('src/ui.js').read()
u = u.replace("${s.extra ? '; extra counts too' : ''}`", "${s.extra ? '; extra counts too' : ''}${s.bonus ? `; a bonus worth $${num(s.bonus, 0)}` : ''}`")
open('src/ui.js', 'w').write(u)
E
sed -i '' 's/(`first`: one, two,/(`first`: one, three,/; s|  // old), so that all|  // new), so that all|' src/core.mjs; sed -n 2066,2076p src/core.mjs; cat /private/tmp/scratch/out.txt; ls src""",
    "helper call, other heredoc delimiter, grep and check": r"""cd ~/repos/app/worker && python3 - <<'PYEOF'
p = 'public/app.js'
s = open(p).read()
s = s.replace("const rows = [];", "const rows = $$(\".row\", box);")
s += '''
for (const c of $$(".row", box)) { c.style.top = ""; }
'''
open(p, 'w').write(s)
PYEOF
grep -n 'clearRow\|rowText\|V\.row' public/app.js | cut -c1-160; node --check public/app.js && echo syntax-ok""",
    "helper call in a shell script written with cat": r"""S=/private/tmp/scratch/e2e && cat > "$S/mutate.sh" <<'EOF'
#!/bin/sh
python3 - "$1" <<'PY'
js = open('public/app.js').read()
js = js.replace('const rows = $$(".row", box);', 'const rows = $$(".row:not(.now)", box);')
open('public/app.js', 'w').write(js)
PY
EOF
chmod +x "$S/mutate.sh" && "$S/mutate.sh" none 'a click on a row opens it'""",
    "assignment; cd; readers; python heredoc; greps": r"""S=/private/tmp/scratch; cd ~/repos/project; grep -n "labelText" src/ui.js; sed -n 84,100p docs/notes.md; python3 -I - <<'E'
u = open('src/ui.js').read()
def sub(text, a, b):
    assert a in text
    return text.replace(a, b)
u = sub(u, "p.bonus > 0 ? `; a bonus worth $${p.bonus} million` : ''", "p.hours > 0 ? `; a bonus worth ${Number(p.hours).toLocaleString('en-US')} hours` : ''")
open('src/ui.js', 'w').write(u)
E
grep -n "labelText(" src/ui.js; grep -n "bonus" -r src test $S/page.mjs $S/calc.mjs | cut -c1-200""",
    "assignment; appended heredoc; piped run": r"""S=/private/tmp/scratch; cat >> $S/aw.mjs <<'E'
for (const quick of [false, true]) { const r = rank(d, s, { quick }); console.log(quick ? 'quick' : 'full', r.entries.map((e, n) => `#${n + 1} $${e.value.toFixed(0)}`).join(' ')); }
E
node $S/aw.mjs | tail -3""",
    "helper call, then checks, an assignment and a test run": r"""python3 - <<'EOF'
p = 'public/app.js'
s = open(p).read()
s = s.replace("const items = [];", "const items = $$(\"#menu .item\"), i = items.indexOf(document.activeElement);")
open(p, 'w').write(s)
EOF
node --check public/app.js && node --test tests/*.test.mjs 2>&1 | grep -E "^not ok|^ℹ (pass|fail)"; S=/private/tmp/scratch; mkdir -p $S/e2e4; node tests/e2e/run.mjs --out $S/e2e4 > $S/e2e4.log 2>&1; echo "exit=$?"; grep -nE "^FAIL|checks passed" -A4 $S/e2e4.log | cut -c1-300""",
}

# One dollar sign before a brace, and two dollar signs before anything else.
ALLOWED = (
    'echo "${HOME}/x"',
    'S=/private/tmp/scratch; for a in "us full" "eu full"; do node $S/w.mjs ${=a} > "$S/o-${a// /-}.txt" 2>&1 & done; wait',
    "cat > /private/tmp/scratch/a.mjs <<'E'\nconsole.log(`${a} of ${b}: ${(100 * a / b).toFixed(1)}%`);\nE\nnode /private/tmp/scratch/a.mjs",
    "cat > /private/tmp/scratch/b.mjs <<'E'\nconsole.log(`cost: $ ${e.cost.toFixed(0)}, USD ${e.value}`);\nE",
    "python3 - <<'EOF'\nprint('$%.2f and $5' % 1.5)\nprint(f\"${1.5:.2f}\")\nEOF",
    "echo $$", 'echo "pid $$"; echo done', "kill -0 $$ && echo alive", "ps -p $$ -o comm=", "echo $$ ${x} $$\n",
    'echo "$(date +%s)"', "x=$((1 + 2)); echo $x", 'echo "${a[1]}" "$((a[1]))"',
    r"grep -n '\$\$[({]' notes.txt", "echo '$ ${x}' \"$ $(date)\" '$ $[1]'", "awk '{print $1 \"$\" $2}' f",
    "node /private/tmp/scratch/rank.mjs 0", "python3 -I /private/tmp/scratch/patch.py",
)


def decide(command, tool="Bash", runtime=CLAUDE, key="command"):
    payload = {"tool_name": tool, "tool_input": {key: command}, "cwd": "/Users/u/repos/project"}
    return double_dollar.decide(Call.from_payload(runtime, payload, env={"HOME": "/Users/u"}))


class DoubleDollarTests(unittest.TestCase):
    def test_every_recorded_stopped_command_is_refused(self):
        brackets = []
        for name, command in STOPPED.items():
            with self.subTest(name=name):
                result = decide(command)
                self.assertEqual(result.decision, "deny")
                self.assertTrue(result.reason.startswith("BLOCKED: the command text holds two dollar signs before `"))
                self.assertIn("Write the script to a file with the Write tool and run it by path "
                              "(`node FILE`, `python3 -I FILE`)", result.reason)
                brackets.append(double_dollar.finding(command)[0])
        self.assertEqual((len(STOPPED), brackets.count("{"), brackets.count("(")), (15, 11, 4))

    def test_the_message_names_the_bracket_and_the_line(self):
        self.assertEqual(double_dollar.finding("echo a\necho b\ncat <<'E'\nx\n`total $${n}`\nE"), ("{", 5))
        self.assertEqual(double_dollar.finding("node -e 'const all = $$(\".row\")'"), ("(", 1))
        self.assertEqual(double_dollar.finding("grep -c '$$[0-9]' Makefile"), ("[", 1))
        reason = decide("cat > /private/tmp/scratch/a.mjs <<'E'\nconsole.log(`$${n}`);\nE").reason
        self.assertIn("two dollar signs before `{` (line 2 of the command)", reason)
        self.assertIn("it prompts the user or refuses, although nothing is removed", reason)

    def test_the_sequence_counts_wherever_it_is(self):
        for command in ("git commit -m 'Print the amount as $${amount}'", 'echo "cost: \\$${AMOUNT}"',
                        "printf '%s\\n' '$$(VAR)' >> Makefile", "cat <<EOF\n$${x}\nEOF", "# $${x}\nls"):
            with self.subTest(command=command):
                self.assertEqual(decide(command).decision, "deny")

    def test_one_dollar_sign_and_other_text_are_allowed(self):
        for command in ALLOWED:
            with self.subTest(command=command):
                self.assertIsNone(double_dollar.finding(command))
                self.assertEqual(decide(command), Result.allow())

    def test_only_claude_bash_is_judged(self):
        command = STOPPED["assignment && cat heredoc, then run"]
        self.assertEqual(decide(command, runtime=CODEX, tool="exec_command", key="cmd"), Result.allow())
        self.assertEqual(decide(command, runtime=CODEX), Result.allow())
        self.assertEqual(decide(command, tool="Write", key="content"), Result.allow())
        self.assertIn(double_dollar, list(engine.policies_for(CLAUDE, "Bash")))
        for runtime, tool in ((CLAUDE, "Write"), (CLAUDE, "Edit"), (CLAUDE, "Read"), (CODEX, "Bash"),
                              (CODEX, "exec_command"), (CODEX, "functions.exec"), (CODEX, "apply_patch")):
            self.assertNotIn(double_dollar, list(engine.policies_for(runtime, tool)), (runtime, tool))

    def test_engine_denies_and_says_nothing_ran(self):
        command = STOPPED["assignment; appended heredoc; piped run"]
        result = run_engine(CLAUDE, {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
        decision = result.decision()
        self.assertEqual(decision["permissionDecision"], "deny")
        self.assertIn("BLOCKED: the command text holds two dollar signs before `{` (line 2 of the command)",
                      decision["permissionDecisionReason"])
        self.assertTrue(decision["permissionDecisionReason"].endswith(engine.NOTHING_RAN + "\n\n" + engine.AFTER_DENIAL))

    def test_engine_stays_silent_on_an_allowed_command(self):
        """No decision at all: Claude Code's own checks still judge the command."""
        result = run_engine(CLAUDE, {"tool_name": "Bash", "tool_input": {"command": 'echo "${HOME}" $$'}, "cwd": str(ROOT)},
                            cwd=ROOT)
        self.assertIsNone(result.decision())

    def test_other_policies_still_judge_a_refused_command(self):
        command = "pytest -q | tail -5 && git commit -m x -- a; echo 'total $${n}'"
        result = run_engine(CLAUDE, {"tool_name": "Bash", "tool_input": {"command": command}, "cwd": str(ROOT)}, cwd=ROOT)
        reason = result.decision()["permissionDecisionReason"]
        self.assertIn("`git commit` would run even if `pytest` fails", reason)
        self.assertIn("two dollar signs before `{`", reason)

    def test_codex_engine_ignores_the_sequence(self):
        result = run_engine(CODEX, {"tool_name": "exec_command", "tool_input": {"cmd": "echo 'total $${n}'"},
                                    "cwd": str(ROOT)}, cwd=ROOT)
        self.assertNotIn("deny", json.dumps(result.decision() or {}))


if __name__ == "__main__":
    unittest.main()
