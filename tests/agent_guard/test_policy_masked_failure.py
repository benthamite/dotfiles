"""agent_guard.policies.masked_failure: `tests | tail && git commit`."""

import sys
import unittest
from pathlib import Path

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests"))

from guard_harness import run_engine  # noqa: E402

from agent_guard.policies.masked_failure import finding  # noqa: E402


class MaskedFailureTests(unittest.TestCase):
    def test_denied(self):
        for command, expected in {
            "pytest -q | tail -5 && git commit -m x": ("pytest", "tail", "git commit"),
            "python3 -m unittest tests.x 2>&1 | tail -3 && git push": ("python3", "tail", "git push"),
            "make test | grep -v ok && git add a && git commit -m x": ("make", "grep", "git commit"),
            "npm run lint 2>&1 | head && ~/repos/dotfiles/bin/commit-own commit -m x a": ("npm", "head", "commit-own commit"),
            "cd x && emacs/batch-test.sh foo | tail -2 &&\n git -C y commit -m x": ("batch-test.sh", "tail", "git commit"),
            "bin/test-guards | tee log | tail -1 && git commit -m x": ("test-guards", "tail", "git commit"),
            "PYTHONPATH=. timeout 60 pytest | tail && git commit -m x": ("pytest", "tail", "git commit"),
            "(pytest | tail -5) && git commit -m x": ("pytest", "tail", "git commit"),
            "pytest | tail -5 && (git add a; git commit -m x)": ("pytest", "tail", "git commit"),
            "pytest | tail -5 && git commit -m \"$(cat <<'EOF'\nmessage\nEOF\n)\"": ("pytest", "tail", "git commit"),
            "bash -c 'pytest | tail && git commit -m x'": ("pytest", "tail", "git commit"),
            "set -o pipefail; set +o pipefail; pytest | tail && git commit -m x": ("pytest", "tail", "git commit"),
            "echo pipefail; pytest | tail && git commit -m x": ("pytest", "tail", "git commit"),
        }.items():
            with self.subTest(command=command):
                self.assertEqual(finding(command), expected)

    def test_allowed(self):
        for command in (
            "pytest -q && git commit -m x", "pytest > /tmp/o 2>&1 && git commit -m x; tail /tmp/o",
            "git log | head && git commit -m x", "grep x f | head && git commit -m x", "git diff | cat && git commit -m x",
            "ls | wc -l && git push", "cat f | sort && git commit -m x", "test -f a | cat && git commit -m x",
            "pytest | tail; git commit -m x", "pytest | tail\ngit commit -m x", "pytest | tail || git commit -m x",
            "pytest | tail && ls; git commit -m x", "(pytest | tail); git commit -m x", "pytest | tail && (ls); git commit -m x", "git commit -m x && pytest | tail", "pytest | tail && git status",
            "set -o pipefail; pytest | tail && git commit -m x", "set -euo pipefail\npytest | tail && git commit -m x",
            "setopt pipefail && pytest | tail && git commit -m x", "setopt PIPE_FAIL; pytest | tail && git push",
            "bash -o pipefail -c 'pytest | tail && git commit -m x'",
            "pytest | tail && [ ${PIPESTATUS[0]} -eq 0 ] && git commit -m x",
            "echo 'pytest | tail && git commit'", "git commit -m 'Deny pytest | tail && git commit'",
            "cat > n.md <<'EOF'\npytest | tail && git commit -m x\nEOF", "grep 'make | tail && git push' f",
        ):
            with self.subTest(command=command):
                self.assertIsNone(finding(command))

    def test_both_runtimes(self):
        command = "pytest -q | tail -5 && git commit -m x -- a"
        program = f'const r = await tools.exec_command({{cmd: "{command}"}}); text(r.output);'
        for runtime, tool, tool_input in (("claude", "Bash", {"command": command}), ("codex", "exec_command", {"cmd": command}),
                                          ("codex", "functions.exec", {"input": program})):
            with self.subTest(runtime=runtime, tool=tool):
                result = run_engine(runtime, {"tool_name": tool, "tool_input": tool_input, "cwd": str(ROOT)}, cwd=ROOT)
                reason = (result.decision() or {}).get("permissionDecisionReason", "")
                self.assertIn("`git commit` would run even if `pytest` fails", reason)
                self.assertIn("Run the check unpiped", reason)


if __name__ == "__main__":
    unittest.main()
