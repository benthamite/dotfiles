"""Synthetic guard inputs; only the known document edit runs in owned fixtures."""

import importlib.util
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
from guard_harness import run_guard  # noqa: E402

from agent_guard import classifiers, codex_payload  # noqa: E402
from agent_guard.policies import secret_leak  # noqa: E402

ROOT = Path(__file__).resolve().parents[1]
HELPERS = [ROOT / provider / "hooks/lib-python-heredoc.py" for provider in ("claude", "codex")]
ORIGINAL_DENIED_COMMAND = """PYTHONDONTWRITEBYTECODE=1 PYTHONPATH=tests python3 - <<'PY'
import io
from contextlib import redirect_stdout
from types import SimpleNamespace
from unittest import mock
import test_orchestrate_review as t
case = t.StageAtomicRunTests()
case.setUp()
try:
    case.create_run()
    def ambiguous(*args, **kwargs):
        case.acknowledge(*args, **kwargs)
        raise t.orchestrator.EmacsClientError('fixture transport error')
    with mock.patch.object(t.orchestrator.session, 'submit_to_agent', side_effect=ambiguous):
        try:
            t.orchestrator.submit(case.submit_args('spec'))
        except t.orchestrator.EmacsClientError:
            pass
    real_marker = t.orchestrator.session._marker_delivered
    def replace_after_read(*args, **kwargs):
        delivered = real_marker(*args, **kwargs)
        new_file = case.directory / 'replacement-during-receipt.jsonl'
        new_file.write_bytes(case.agent1_transcript.read_bytes())
        new_file.replace(case.agent1_transcript)
        return delivered
    with mock.patch.object(t.orchestrator.session, '_marker_delivered', side_effect=replace_after_read), redirect_stdout(io.StringIO()):
        t.orchestrator.reconcile_submission(SimpleNamespace(run_file=str(case.run_file), delivered=True))
    print({'reconciliation_after_same_path_replacement': t.orchestrator.load_run(case.run_file)['status']})
finally:
    case.doCleanups()
PY
"""
DOCUMENT_EDIT_BODY = '''import json
from pathlib import Path
p=Path('architectural-issues.md');s=p.read_text();old="  Independent112-test and root67-test selections passed. No rebuild/load.\\n";assert old in s
s=s.replace(old,"  Independent112-test and root67-test selections passed. A later distinct-take\\n  census exposed two suffix bounds missed by the initial guard: Babo... Zeira...\\n  2000173586 and Ceferino200018516 print numeric date followed by `or earlier`.\\n  The guard now recognizes that bound too. Independent full comparison changes\\n  only those two rows (102 to104 unresolved), preserving all earlier unresolved\\n  rows and338 year rows;19 independent and37 root focused tests pass. No load.\\n");p.write_text(s)
p=Path('backend/data/reconciliation/case_verdicts/2026-09-08-continuous/rie-payaso-dahr-qualified-dates.json');r=json.loads(p.read_text());r['suffix_bound_followup']={'reviewer':'dahr_suffix_bound_review','source_ids':['2000173586','200018516'],'raw_dates':['11/18/1931 or earlierRio de Janeiro, Brazil [unconfirmed]','9/6/1934 or earlierBuenos Aires, Argentina [unconfirmed]'],'invariant':'A numeric date followed by or earlier remains a bound even when another take has an exact date.','production_rows':3847,'additional_changed_rows':2,'unresolved_before':102,'unresolved_after':104,'all_prior_unresolved_and_338_year_rows_unchanged':True,'complete_take_evidence_preserved':True,'independent_tests':19,'root_tests':37,'date_identity_decisions':False,'rebuild_or_load':False};p.write_text(json.dumps(r,ensure_ascii=False,indent=2)+'\\n')'''
DOCUMENT_UPDATE_BODY = '''from pathlib import Path
import json
path = Path('fixture.md')
content = path.read_text()
old = 'Checks remain pending.'
new = 'The tests pass.'
assert old in content
path.write_text(content.replace(old, new))
report_path = Path('fixture.json')
report = json.loads(report_path.read_text())
report.update({'status': 'The tests pass.'})
report_path.write_text(json.dumps(report, indent=2) + '\\n')'''
spec = importlib.util.spec_from_file_location("python_heredoc_policy", HELPERS[0])
policy = importlib.util.module_from_spec(spec)
spec.loader.exec_module(policy)


def heredoc(body, prefix="python3 -", delimiter="'PY'", suffix="", strip=False):
    name = delimiter.strip("\"'")
    return f"{prefix} <<{'-' if strip else ''}{delimiter}\n{body}\n{name}{suffix}"


def python_source_writer(source, path="fixture.py"):
    return ("from pathlib import Path\n"
            f"p = Path({path!r})\n"
            "if p.exists():\n"
            "    raise SystemExit('Script already exists; inspect before proceeding')\n"
            f"code = {source!r}\n"
            "p.write_text(code)\n"
            "p.chmod(0o600)\n"
            "print(p)")


class PythonProjectionTests(unittest.TestCase):
    def test_paired_helpers_are_identical(self):
        self.assertEqual(HELPERS[0].read_bytes(), HELPERS[1].read_bytes())

    def test_only_pass_ast_spans_are_exempt_and_outside_bytes_are_preserved(self):
        body = "try:\n    raise ValueError\nexcept ValueError:\n    pass"
        self.assertEqual(policy._project_body(body, False), body.replace("    pass", "        "))
        command = heredoc(body, suffix="\nprintf done\n")
        masked = bytes(10 if byte == 10 else 32 for byte in body.encode()).decode()
        self.assertEqual(policy.project_command(command), heredoc(masked, suffix="\nprintf done\n"))

    def test_utf8_byte_columns_nested_blocks_and_inline_statements(self):
        body = '@decorator\ndef outer():\n    def inner():\n        name = "é🌱"; pass\n    pass'
        self.assertEqual(policy._project_body(body, False), body.replace("pass", "    "))

    def test_tab_stripped_heredoc_preserves_original_layout(self):
        command = heredoc("\tif True:\n\t\tpass", strip=True)
        # <<- strips every leading tab, so this body is invalid Python and
        # must stay unchanged, not be guessed into another indentation level.
        self.assertEqual(policy.project_command(command), command)
        body = "\tif True:\n\t    pass"
        self.assertEqual(policy._project_body(body, True), body.replace("pass", "    "))

    def test_strings_multiline_strings_and_comments_are_not_pass_nodes(self):
        for body in ('text = "pbpaste"', 'text = """first\nsecurity\nlast"""',
                     '# tests pbpaste\npass', 'text = "\\x70bpaste"', 'text = "secu" "rity"'):
            with self.subTest(body=body):
                with self.assertRaises(policy.ProtectedPythonReference):
                    policy.project_command(heredoc(body))

    def test_unknown_malformed_unclosed_and_ambiguous_heredocs_are_unchanged(self):
        commands = [heredoc("if :\n    pass"), heredoc("pass", delimiter="PY"),
                    heredoc("pass", prefix="bash"), heredoc("pass", prefix="sudo python3 -"),
                    heredoc("pass", prefix="python3 -c something"),
                    "python3 - <<'PY'\npass", "echo before\n" + heredoc("pass"),
                    "bash <<'SH'; " + heredoc("pass"),
                    "echo '" + heredoc("pass") + "'"]
        for command in commands:
            with self.subTest(command=command):
                self.assertEqual(policy.project_command(command), command)

    def test_consecutive_bodies_and_python_shift_are_projected(self):
        command = heredoc("value = 1 << 2\npass") + "\n\n" + heredoc("pass", delimiter="'OTHER'")
        self.assertEqual(policy.project_command(command),
                         heredoc(" " * 14 + "\n    ") + "\n\n" + heredoc("    ", delimiter="'OTHER'"))

    def test_unknown_shell_tail_cannot_expose_a_fake_python_opener(self):
        tail = "\nbash <<'SH'\n" + heredoc("pass") + "\nSH"
        self.assertEqual(policy.project_command(heredoc("pass") + tail), heredoc("    ") + tail)

    def test_header_suffix_is_kept_and_the_body_projected(self):
        # A control operator or output redirection after the delimiter leaves
        # the heredoc a Python program; the suffix itself stays shell text.
        for suffix in (" | head -3", " |& tee log", " && echo ok", " || true", "; echo ok",
                       " &", " > out.txt", " 2>&1 | head", " >> log", " &> log"):
            with self.subTest(suffix=suffix):
                command = heredoc("pass").replace("<<'PY'", "<<'PY'" + suffix, 1)
                expected = heredoc("    ").replace("<<'PY'", "<<'PY'" + suffix, 1)
                self.assertEqual(policy.project_command(command), expected)
        for suffix in (" x", " <in.txt", " $(date)"):
            with self.subTest(suffix=suffix):
                command = heredoc("pass").replace("<<'PY'", "<<'PY'" + suffix, 1)
                self.assertEqual(policy.project_command(command), command)

    def test_shell_text_after_the_terminator_is_never_projected(self):
        for tail in ("\npass", "\nsecurity find-generic-password -w -s fixture", "\npbpaste"):
            command = heredoc("pass", suffix=tail)
            self.assertEqual(policy.project_command(command), heredoc("    ", suffix=tail))

    def test_source_writer_preserves_multiline_utf8_offsets_and_residual_checks(self):
        source = "class Árbol:\n    pass\n"
        body = python_source_writer(source).replace("code", "código")
        bodies = [body,
                  body.replace(repr(source), "'''" + source + "'''"),
                  body.replace(repr(source), "('class Árbol:\\n'\n '    pass\\n')")]
        for current in bodies:
            with self.subTest(body=current):
                projected = policy._project_body(current, False, document_edit=True)
                self.assertIsNotNone(projected)
                self.assertEqual(projected.count("\n"), current.count("\n"))
                self.assertNotIn("pass", projected)
                self.assertIn("p.write_text(código)", projected)
        for current in (
                body.replace(repr(source), "('class Árbol:\\n' # security\n '    pass\\n')"),
                body.replace("'Script already exists; inspect before proceeding'", "'pb' 'paste'"),
                body.replace("'Script already exists; inspect before proceeding'", "'\\x70bpaste'"),
                body + "\n# pbpaste remains a protected reference",
        ):
            with self.subTest(body=current):
                with self.assertRaises(policy.ProtectedPythonReference):
                    policy.project_command(heredoc(current))


class NativePythonHeredocGuardTests(unittest.TestCase):
    def setUp(self):
        self.scratch = tempfile.TemporaryDirectory(prefix="python-heredoc-guard-", dir="/tmp")
        self.addCleanup(self.scratch.cleanup)
        self.directory = Path(self.scratch.name)

    def guard(self, provider, command, tool="Bash", hook=None):
        if tool == "functions.exec":
            values = {"input": "text(await tools.exec_command({cmd: " + json.dumps(command) + "}));"}
        else:
            values = {"command" if tool == "Bash" else "cmd": command}
        result = run_guard(hook or ROOT/provider/"hooks/block-secret-leak.sh",
                           {"tool_name": tool, "tool_input": values, "cwd": str(self.directory)},
                           cwd=self.directory)
        self.assertEqual(result.returncode, 0, result.stderr)
        output = result.decision() or {}
        self.last_reason = output.get("permissionDecisionReason", "")
        return output.get("permissionDecision", "allow")

    def run_codex_exec(self, program, **payload):
        result = run_guard(ROOT/"codex/hooks/block-secret-leak.sh",
                           {"tool_name": "functions.exec", "tool_input": {"input": program}, **payload},
                           cwd=self.directory)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def assert_hooks(self, command, expected):
        for provider, tool in (("claude", "Bash"), ("codex", "Bash"),
                               ("codex", "functions.exec_command"), ("codex", "functions.exec")):
            with self.subTest(provider=provider, tool=tool, command=command):
                self.assertEqual(self.guard(provider, command, tool), expected)

    def test_piped_heredoc_body_is_not_read_as_shell_words(self):
        # Follow-up 1 of the 2026-09-30 redesign: with `| head -3` on the
        # header, a glob in Python source was scanned as an executable glob.
        body = "def g(p):\n    return p\ny = g('*/**')\nprint(y)"
        for suffix in ("", " | head -3", " 2>&1 | tail -5", " > out.txt"):
            with self.subTest(suffix=suffix):
                self.assert_hooks(heredoc(body).replace("<<'PY'", "<<'PY'" + suffix, 1), "allow")
        for suffix in (" | security find-generic-password -w -s fixture", "; pbpaste"):
            with self.subTest(suffix=suffix):
                self.assert_hooks(heredoc(body).replace("<<'PY'", "<<'PY'" + suffix, 1), "deny")

    def test_header_suffix_disables_the_document_edit_exemption(self):
        # The document's text could reach a later command through the suffix.
        command = heredoc('from pathlib import Path\n# security and pbpaste are documented here\n'
                          'Path("docs/pass.md").write_text("pa" "ss", encoding="utf-8")')
        self.assert_hooks(command, "allow")
        for suffix in (" | sh", " | head -3 | sh", " > out.txt"):
            with self.subTest(suffix=suffix):
                self.assert_hooks(command.replace("<<'PY'", "<<'PY'" + suffix, 1), "deny")
        # head only shows the output of a program that runs nothing (inert_python, 2026-12-06).
        self.assert_hooks(command.replace("<<'PY'", "<<'PY' | head -3", 1), "allow")

    def test_original_incident_shape_and_minimal_pass_are_allowed(self):
        self.assert_hooks(heredoc("try:\n    raise ValueError\nexcept ValueError:\n    pass"), "allow")
        self.assert_hooks(heredoc(
            "from unittest import mock\ntry:\n    with mock.patch.object(object, 'method'):\n"
            "        try:\n            raise ValueError\n        except ValueError:\n            pass\n"
            "finally:\n    print('fixture complete')",
            prefix="PYTHONDONTWRITEBYTECODE=1 PYTHONPATH=tests python3 -"), "allow")

    def test_exact_original_denied_command_with_varargs_is_allowed(self):
        self.assert_hooks(ORIGINAL_DENIED_COMMAND, "allow")

    def test_reported_python_source_writer_is_allowed_and_writes_only_fixture(self):
        source = ("class ProbeStop(RuntimeError):\n    pass\n"
                  "try:\n    raise ProbeStop\nexcept ProbeStop:\n    pass\n")
        body = python_source_writer(source)
        self.assert_hooks(heredoc(body), "allow")
        result = subprocess.run(["python3", "-"], input=body, cwd=self.directory,
                                text=True, capture_output=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        path = self.directory / "fixture.py"
        self.assertEqual(path.read_text(), source)
        self.assertEqual(path.stat().st_mode & 0o777, 0o600)
        # The fixture source is inspected, never imported or executed.
        result = subprocess.run(["python3", "-"], input=body, cwd=self.directory,
                                text=True, capture_output=True, timeout=15)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(path.read_text(), source)

    def test_python_source_writer_keeps_protected_execution_and_unknown_shapes_denied(self):
        for name in ("security", "pbpaste"):
            for source in (f'import subprocess\nsubprocess.run(["{name}"])',
                           f'import os\nos.system("{name}")',
                           f'exec("import os; os.system(\\\"{name}\\\")")'):
                self.assert_hooks(heredoc(python_source_writer(source)), "deny")
        for source in ('import os\nos.system("pb" "paste")',
                       'import os\nos.system("\\x70bpaste")',
                       '# pbpaste is a clipboard tool\npass', 'if :\n    pbpaste'):
            self.assert_hooks(heredoc(python_source_writer(source)), "deny")
        body = python_source_writer("pbpaste\n")
        for command in (heredoc(body + "\nexec(code)"),
                        heredoc(body.replace("p.chmod(0o600)", "p.chmod(0o700)")),
                        heredoc(body.replace("print(p)", "print(code)")),
                        heredoc(body.replace("code =", "code = transform(") + ")"),
                        heredoc(body.replace("p.write_text(code)", "code = code.replace('x', 'y')\np.write_text(code)")),
                        heredoc(body.replace("p.write_text(code)", "p.write_text(code)\np.write_text(code)")),
                        heredoc(body.replace("raise SystemExit('Script already exists; inspect before proceeding')",
                                             "raise SystemExit('exists') from unknown()")),
                        heredoc(body.replace("if p.exists():", "if p.exists(unknown()):")),
                        heredoc(body.replace("code =", "Path =")),
                        heredoc(body.replace("code", "print")),
                        heredoc(body.replace("code", "SystemExit")),
                        heredoc(body.replace("p.write_text(code)", "unused = 'security'\np.write_text(code)")),
                        heredoc(body.replace("p.write_text(code)", "p.write_text(code, encoding=unknown())")),
                        heredoc(body, suffix="\npython3 fixture.py"),
                        heredoc(body, prefix="env python3 -"),
                        heredoc(body, delimiter="PY")):
            self.assert_hooks(command, "deny")

    def test_python_source_writer_composed_exec_keeps_original_denial(self):
        command = heredoc('from pathlib import Path\nPath("fixture.md").write_text("pbpaste")')
        program = ("await tools.exec_command(" + json.dumps({"cmd": command}) + ");\n"
                   "await tools.exec_command({cmd: 'true'});")
        result = self.run_codex_exec(program, cwd=str(self.directory))
        self.assertEqual((result.decision() or {}).get("permissionDecision"), "deny")

    def test_consecutive_tangodb_python_heredocs_are_allowed(self):
        command = heredoc("print('fixture first')", prefix="PYENV_VERSION=3.11.9 pyenv exec python -")
        command += "\n" + heredoc(
            "import json\npaths=[]\n"
            "for p in paths:\n print('\\nFILE',p)\n"
            " try:walk(json.load(open('data/'+p)))\n except FileNotFoundError:pass")
        self.assert_hooks(command, "allow")

    def test_consecutive_heredocs_keep_protected_references_and_shell_tails_denied(self):
        safe = heredoc("pass")
        unsafe = heredoc('import os\nos.system("\\x70bpaste")')
        for command in (safe + "\n" + unsafe, unsafe + "\n" + safe,
                        safe + "\n" + safe + "\npbpaste",
                        safe + "\nbash <<'SH'\n" + heredoc("pbpaste") + "\nSH",
                        safe + "\n" + heredoc("if :\n pbpaste"),
                        safe + "\npython3 - <<'PY'\npbpaste"):
            self.assert_hooks(command, "deny")

    def test_pyenv_exec_python_source_is_not_outer_shell_syntax(self):
        for prefix in ("pyenv exec python -", "/opt/homebrew/bin/pyenv exec python3 -B -",
                       "env PYENV_VERSION=3.11.9 pyenv exec python -"):
            for body in ("def flush(self):\n    pass",
                         "items = [1, 2]\nprint([item for item in items])"):
                self.assert_hooks(heredoc(body, prefix=prefix), "allow")

    def test_pyenv_tangodb_read_only_count_command(self):
        command = """pyenv exec python - <<'PY'
import json
from pathlib import Path
base=Path('backend/data/reconciliation/case_verdicts/2026-09-08-continuous')
ids={v.get('pair_id') for p in base.glob('*.json') if (v:=json.loads(p.read_text())).get('pair_id')}
merges=json.loads(Path('backend/data/reconciliation/recording_merges.json').read_text())['merges']
print('Continuous-session merge corrections:',sum(m.get('judgment',{}).get('pair_id') in ids for m in merges))
print('Verdict artifacts:',len(list(base.glob('*.json'))))
PY"""
        self.assert_hooks(command, "allow")

    def test_pyenv_heredoc_after_other_commands_is_not_outer_shell_syntax(self):
        # The Python projection walks only leading heredocs. A body that
        # follows other lines or commands is masked by lib-heredoc.sh, whose
        # wrapper list must know that `pyenv exec` forwards stdin (2026-09-17:
        # a tangodb count command was denied for `glob('.../*.json')`).
        body = ("import json,glob,collections\nc=collections.Counter()\n"
                "for f in glob.glob('data/case_verdicts/*.json'):\n"
                "    c[json.load(open(f)).get('verdict')]+=1\nprint(dict(c))")
        command = ("NEW=/tmp/coord\ncd backend && ls data/*.json | wc -l; "
                   + heredoc(body, prefix="pyenv exec python -", suffix="\necho done"))
        self.assert_hooks(command, "allow")
        command = "NEW=/tmp/coord\ncd backend && " + heredoc(
            body, prefix="PYENV_VERSION=3.11.9 /opt/homebrew/bin/pyenv exec python3 -B -")
        self.assert_hooks(command, "allow")
        # A substitution in an earlier command on the line does not change who
        # reads the body; one around the interpreter itself keeps it scanned.
        command = ('cd backend && f=$(ls "$TD"/agent-*.jsonl | head -1) && '
                   + heredoc(body, prefix='pyenv exec python - "$f"'))
        self.assert_hooks(command, "allow")
        self.assert_hooks("x=$(" + heredoc(body, prefix="pyenv exec python -") + "\n)", "deny")
        # Protected names in such a body are still program source.
        command = "NEW=/tmp/coord\ncd backend; " + heredoc(
            'import subprocess\nsubprocess.run(["security", "find-generic-password", "-s", "fixture"])',
            prefix="pyenv exec python -")
        self.assert_hooks(command, "deny")
        # Other pyenv subcommands are the program themselves.
        command = "NEW=/tmp/coord\ncd backend; " + heredoc("pbpaste", prefix="pyenv which python -")
        self.assert_hooks(command, "deny")

    def test_pyenv_exec_keeps_credential_and_unknown_interpreter_checks(self):
        for body in ('import subprocess\nsubprocess.run(["security", "find-generic-password", "-s", "fixture"])',
                     'import os\nos.system("\\x70bpaste")'):
            self.assert_hooks(heredoc(body, prefix="pyenv exec python -"), "deny")
        for prefix in ("pyenv exec bash", "pyenv exec python -c something",
                       "pyenv exec $PY -", "pyenv which python -"):
            self.assert_hooks(heredoc("pbpaste", prefix=prefix), "deny")
        self.assert_hooks(heredoc("pass", prefix="pyenv exec python -", suffix="\npbpaste"), "deny")

    def test_literal_prefixes_quoted_delimiters_and_nested_pass_blocks_are_allowed(self):
        body = '@decorator\ndef outer():\n    name = "é🌱"; pass\n    def inner():\n        pass'
        for prefix in ("python3", "/usr/bin/python3 -B -", "env PYTHONPATH=tests python3 -",
                       "env -i -u FIXTURE PYTHONPATH=tests python3 -", "command python3 -"):
            for delimiter in ("'PY'", '"PY"'):
                with self.subTest(prefix=prefix, delimiter=delimiter):
                    self.assert_hooks(heredoc(body, prefix=prefix, delimiter=delimiter), "allow")

    def test_python_subprocess_os_and_exec_credential_literals_are_denied(self):
        for name in ("security", "pbpaste"):
            for body in (f'import subprocess\nsubprocess.run(["{name}"])',
                         f'import os\nos.system("{name}")',
                         f'import os\nos.execvp("{name}", ["{name}"])',
                         f'exec("import os; os.system(\\\"{name}\\\")")'):
                with self.subTest(name=name, body=body):
                    self.assert_hooks(heredoc(body), "deny")
                    self.assert_hooks(heredoc("pass\n" + body), "deny")

    def test_decoded_and_adjacent_python_string_literals_are_denied(self):
        for body in ('import os\nos.system("\\x70bpaste")',
                     'import os\nos.system("pb" "paste")',
                     'import os\nos.system("\\x73ecurity")',
                     'import os\nos.system("secu" "rity")'):
            self.assert_hooks(heredoc(body), "deny")

    def test_nested_astral_unicode_does_not_skip_credential_classification(self):
        command = heredoc('import subprocess\ntext = "🌱"\nsubprocess.run(["pbpaste"])')
        self.assert_hooks(command, "deny")

    def test_invalid_nested_unicode_and_nul_are_denied(self):
        for field in ("cmd", "workdir"):
            for value in ("\ud800", "\udc00", "a\0b"):
                with self.subTest(field=field, codepoints=[ord(char) for char in value]):
                    values = {"cmd": "true", field: value}
                    program = "text(await tools.exec_command(" + json.dumps(values) + "));"
                    result = self.run_codex_exec(program)
                    self.assertEqual(result.decision()["permissionDecision"], "deny")
                    self.assertEqual(result.stderr, "")

    def test_failed_or_invalid_extraction_refuses_even_after_partial_output(self):
        # The shell test replaced codex_nested_exec_contexts in a hook copy;
        # here the extractor fails or returns an invalid record in-process.
        # Its unparsable-record case has no equivalent: records are dicts.
        record = {"cmd": "true", "workdir": None, "ambiguous": False}
        for effect in (codex_payload.PartialOutput("exit 7", []), codex_payload.PartialOutput("exit 7", [record]),
                       [{"cmd": [], "workdir": None, "ambiguous": False}]):
            kind = "side_effect" if isinstance(effect, Exception) else "return_value"
            with self.subTest(effect=repr(effect)), \
                    mock.patch.object(secret_leak, "nested_exec_contexts", **{kind: effect}):
                self.assertEqual(self.guard("codex", "true", "functions.exec"), "deny")

    def test_cached_commands_preserve_trailing_lf_and_backslash_lf_bytes(self):
        # The shell test stopped a hook copy to dump SECRET_NESTED_COMMANDS;
        # the engine's equivalent is the command list it classifies.
        commands = ["printf fixture\\\n", "printf fixture\n\n\n", "printf é🌱\n", "", "printf dot."]
        program = "\n".join("await tools.exec_command(" + json.dumps({"cmd": command}) + ");"
                            for command in commands)
        self.assertEqual(secret_leak._nested_commands(program), commands)

    def test_data_mentions_pass_only_in_a_program_that_runs_nothing(self):
        # Denied until 2026-12-06; agent_guard/inert_python.py now proves them inert.
        for body in ('print("pbpaste")', 'text = """first\nsecurity\nlast"""', '# pbpaste is a clipboard tool\npass'):
            self.assert_hooks(heredoc(body), "allow")
            self.assert_hooks(heredoc("import os\n" + body), "deny")

    def test_unclassified_bibliography_program_denial_does_not_claim_execution(self):
        # Faithful minimal incident: prose plus a benign subprocess preflight
        # exceeds the closed document-edit language. No proposed program runs.
        body = ('import subprocess\nfrom pathlib import Path\n'
                'subprocess.check_output(["emacsclient", "--eval", "nil"], text=True)\n'
                'Path("fixture.org").write_text("The first pass found 67 keys. "\n'
                '    "Use this table for the substantive reading pass. A literature search hit "\n'
                '    "is not a completed screening.")')
        self.assert_hooks(heredoc(body), "allow")
        for command in (heredoc(body.replace("reading pass", "security review")),
                        "security find-generic-password -w -s fixture", "pbpaste",
                        heredoc('import subprocess\nsubprocess.run(["pbpaste"])')):
            for provider, tool in (("claude", "Bash"), ("codex", "Bash"),
                                   ("codex", "functions.exec_command"), ("codex", "functions.exec")):
                with self.subTest(provider=provider, tool=tool, command=command):
                    self.assertEqual(self.guard(provider, command, tool), "deny")
                    self.assertIn("cannot be classified as safe", self.last_reason)
                    self.assertIn("including prose strings", self.last_reason)
                    self.assertNotIn("invokes a secret-printing", self.last_reason)

    def test_reported_document_and_json_edit_is_allowed_and_runs_only_in_fixture(self):
        command = heredoc(DOCUMENT_EDIT_BODY,
                          prefix="/Users/pablostafforini/.pyenv/versions/3.11.9/bin/python -")
        self.assert_hooks(command, "allow")
        document = self.directory / "architectural-issues.md"
        document.write_text("  Independent112-test and root67-test selections passed. No rebuild/load.\n")
        evidence = self.directory / "backend/data/reconciliation/case_verdicts/2026-09-08-continuous/rie-payaso-dahr-qualified-dates.json"
        evidence.parent.mkdir(parents=True)
        evidence.write_text('{"preserved": true}\n')
        # The synthetic negative controls below are never executed. This one
        # known document edit executes only against owned temporary files.
        result = subprocess.run(["python3", "-"], input=DOCUMENT_EDIT_BODY,
                                cwd=self.directory, text=True, capture_output=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("root focused tests pass. No load.", document.read_text())
        data = json.loads(evidence.read_text())
        self.assertTrue(data["preserved"])
        self.assertEqual(data["suffix_bound_followup"]["unresolved_after"], 104)

    def test_document_literals_and_comments_are_allowed_in_closed_edit_language(self):
        bodies = [
            'from pathlib import Path\nPath("/tmp/documentation-fixture.md").write_text("root focused tests pass. No load.")',
            'from pathlib import Path\n# security and pbpaste are documented here\nPath("docs/pass.md").write_text("pa" "ss", encoding="utf-8")',
            'from pathlib import Path\nPath("docs/security.org").write_text("\\x70ass")',
        ]
        for body in bodies:
            self.assert_hooks(heredoc(body), "allow")

    def test_reported_mapping_update_is_allowed_and_runs_only_in_fixture(self):
        command = heredoc(DOCUMENT_UPDATE_BODY)
        self.assert_hooks(command, "allow")
        program = ('text(await tools.exec_command({cmd:' + json.dumps(command)
                   + ',workdir:' + json.dumps(str(self.directory)) + ',max_output_tokens:1000}));')
        result = self.run_codex_exec(program, cwd=str(self.directory))
        self.assertEqual((result.decision() or {}).get("permissionDecision", "allow"), "allow")
        document = self.directory / "fixture.md"
        report = self.directory / "fixture.json"
        document.write_text("Checks remain pending.")
        report.write_text('{"preserved": true}\n')
        result = subprocess.run(["python3", "-"], input=DOCUMENT_UPDATE_BODY,
                                cwd=self.directory, text=True, capture_output=True, timeout=15)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(document.read_text(), "The tests pass.")
        self.assertEqual(json.loads(report.read_text()), {"preserved": True, "status": "The tests pass."})

    def test_mapping_update_of_unknown_objects_is_denied(self):
        prefix = 'from pathlib import Path\nimport json\nreport = {}\n'
        write = '\nPath("fixture.json").write_text(json.dumps(report) + "pbpaste")'
        calls = [
            'report.update({"status": unknown()})', 'unknown.update({"status": "pbpaste"})',
            'report = unknown\nreport.update({"status": "pbpaste"})',
            'report.update = unknown\nreport.update({"status": "pbpaste"})',
        ]
        for call in calls:
            self.assert_hooks(heredoc(prefix + call + write), "deny")
        # In-memory data of known types runs nothing, whatever the call's shape
        # (inert_python, 2026-12-06; denied until then).
        for call in ('report.update(status="pbpaste")', 'report.update(report)', 'report.update({**report})',
                     'json.loads("{}").update({"status": "pbpaste"})', 'update = report.update\nupdate({"a": "pbpaste"})',
                     'result = report.update({"status": "pbpaste"})'):
            self.assert_hooks(heredoc(prefix + call + write), "allow")
        self.assert_hooks(heredoc(prefix + 'report.update({"status": "pbpaste"})'), "allow")

    def test_document_exception_rejects_unknown_calls_bindings_and_execution(self):
        safe = 'from pathlib import Path\nPath("fixture.md").write_text("pbpaste")'
        bodies = [
            safe + '\nexec("print(1)")', safe + '\neval("1")',
            safe + '\nunknown()', safe + '\nimport subprocess',
            safe + '\nimport os\nos.system("\\x70bpaste")',
            'from pathlib import Path\nPath = arbitrary\nPath("fixture.md").write_text("pbpaste")',
            'from pathlib import Path as P\nP("fixture.sh").write_text("pbpaste")',
            'from pathlib import *\nPath("fixture.md").write_text("pbpaste")',
            'from pathlib import Path\np=Path("fixture.md")\nf=p.write_text\nf("pbpaste")',
            'import json\nfrom pathlib import Path\njson.loads = eval\nPath("fixture.md").write_text(json.loads("pbpaste"))',
            'import json\nfrom pathlib import Path\nPath("fixture.md").write_text(json.dumps({},default=eval)+"pbpaste")',
            'from pathlib import Path\nPath("fixture.py").write_text("pbpaste")',
            'from pathlib import Path\nPath("fixture.md").write_text(f"pbpaste {unknown()}")',
            'from pathlib import Path\nPath("fixture.md").write_text("pbpaste", **options)',
        ]
        for body in bodies:
            self.assert_hooks(heredoc(body), "deny")

    def test_document_exception_rejects_shell_exterior_and_preserves_secret_checks(self):
        safe = 'from pathlib import Path\nPath("fixture.md").write_text("pbpaste")'
        commands = [heredoc(safe, suffix="\npython3 fixture.md"),
                    heredoc(safe, suffix="\npbpaste"), heredoc(safe) + "\n" + heredoc("pass"),
                    heredoc(safe, prefix="true; python3 -"),
                    heredoc(safe, prefix="PYTHONPATH=/tmp python3 -"),
                    heredoc(safe, delimiter="PY")]
        for command in commands:
            self.assert_hooks(command, "deny")
        marker = "-" * 5 + "BEGIN PRIVATE KEY" + "-" * 5
        self.assert_hooks(heredoc(safe.replace('"pbpaste"', repr(marker + " pbpaste"))), "deny")

    def test_document_exception_requires_one_complete_literal_orchestration(self):
        command = heredoc('from pathlib import Path\nPath("fixture.md").write_text("pbpaste")')
        call = 'await tools.exec_command({cmd: ' + json.dumps(command) + '})'
        quoted = 'await tools.exec_command(' + json.dumps({"cmd": command}) + ')'
        programs = [
            ('text(' + quoted + ');', "allow"),
            (quoted + '; await tools.exec_command({cmd: "true"});', "deny"),
            (quoted.replace('})', ', cmd: "true"})') + ';', "deny"),
            (call.replace('})', ', "cmd": "true"})') + ';', "deny"),
            (quoted.replace('})', ', "max_output_tokens": "1000"})') + ';', "deny"),
            (quoted.replace('})', ', "workdir": 1000})') + ';', "deny"),
            (quoted.replace('})', ', "shell": "/bin/sh"})') + ';', "deny"),
            (quoted.replace('})', ', "yield_time_ms": false})') + ';', "deny"),
            (call + '; await tools.exec_command({cmd: "sh fixture.md"});', "deny"),
            ('await tools.exec_command({cmd: "true"});' + call + ';', "deny"),
            (call + '; unknown();', "deny"),
            ('const payload = {cmd: ' + json.dumps(command) + '}; await tools.exec_command(payload);', "deny"),
            (call.replace('})', ', shell: "/bin/sh"})') + ';', "deny"),
            (call.replace('})', ', unknown: sideEffect()})') + ';', "deny"),
            ('text(' + call.replace('})', ', workdir: "/tmp", max_output_tokens: 1000, yield_time_ms: 1000})') + ');', "allow"),
            (call + ';', "allow"),
        ]
        for program, expected in programs:
            with self.subTest(program=program):
                result = self.run_codex_exec(program, cwd=str(self.directory))
                self.assertEqual((result.decision() or {}).get("permissionDecision", "allow"), expected)

    def test_shell_and_interpolation_controls_remain_denied(self):
        document = 'from pathlib import Path\nPath("fixture.md").write_text("pbpaste")'
        commands = ["security find-generic-password -w -s fixture", "pbpaste",
                    heredoc("security find-generic-password -w -s fixture", prefix="bash"),
                    heredoc("security find-generic-password -w -s fixture", prefix="cat") + "\npbpaste",
                    heredoc('text = "$(security find-generic-password -w -s fixture)"', delimiter="PY"),
                    heredoc('text = "`pbpaste`"', delimiter="PY"),
                    heredoc("pass", suffix="\nsecurity find-generic-password -w -s fixture"),
                    heredoc("pass", suffix="\n$(command -v pbpaste)"),
                    heredoc("pass", suffix="\npbpast? --version"),
                    heredoc(document, prefix="sudo python3 -"),
                    heredoc("if :\n    " + document.replace("\n", "\n    "))]
        for command in commands:
            self.assert_hooks(command, "deny")

    def test_original_content_still_reaches_secret_value_checks(self):
        # This public header is only a recognizable pattern, not a key.
        marker = "-" * 5 + "BEGIN PRIVATE KEY" + "-" * 5
        self.assert_hooks(heredoc(f"text = {marker!r}\npass"), "deny")

    def test_missing_projection_helper_denies_instead_of_silently_allowing(self):
        real_load = classifiers.load

        def load(name):
            if name == "python-heredoc":
                raise FileNotFoundError("lib-python-heredoc.py")
            return real_load(name)

        for provider in ("claude", "codex"):
            with self.subTest(provider=provider), mock.patch.object(classifiers, "load", side_effect=load):
                result = run_guard(ROOT/provider/"hooks/block-secret-leak.sh",
                                   {"tool_name": "Bash", "tool_input": {"command": heredoc("pass")}},
                                   cwd=self.directory)
                if result.returncode == 0:
                    self.assertEqual(result.decision()["permissionDecision"], "deny")
                else:
                    self.assertEqual(result.returncode, 2)
                    self.assertIn("Security hook failed", result.stderr)


class NestedUnicodeDecoderTests(unittest.TestCase):
    def extract(self, program, mode):
        """`_codex_nested_exec_values MODE`: (status, NUL-framed records)."""
        function = codex_payload.nested_exec_commands if mode == "commands" else codex_payload.nested_exec_contexts
        try:
            return 0, function(program)
        except codex_payload.PartialOutput as failure:
            return 1, failure.values

    def test_literal_and_escaped_bmp_and_astral_text_round_trip_in_both_modes(self):
        command = "printf é🌱"
        workdir = "/tmp/é🌱"
        for ascii_only in (True, False):
            program = "await tools.exec_command(" + json.dumps(
                {"cmd": command, "workdir": workdir}, ensure_ascii=ascii_only) + ");"
            for mode in ("commands", "contexts"):
                with self.subTest(ascii_only=ascii_only, mode=mode):
                    status, values = self.extract(program, mode)
                    self.assertEqual(status, 0)
                    if mode == "commands":
                        self.assertEqual(values, [command])
                    else:
                        self.assertEqual(values, [{"cmd": command, "workdir": workdir, "ambiguous": False}])

    def test_unpaired_surrogates_and_nul_fail_in_both_modes(self):
        for field in ("cmd", "workdir"):
            for value in ("\ud800", "\udc00", "a\0b"):
                program = "await tools.exec_command(" + json.dumps({"cmd": "true", field: value}) + ");"
                for mode in ("commands", "contexts"):
                    with self.subTest(field=field, mode=mode, codepoints=[ord(char) for char in value]):
                        status, values = self.extract(program, mode)
                        self.assertNotEqual(status, 0)
                        self.assertEqual(values, [])


if __name__ == "__main__":
    unittest.main()
