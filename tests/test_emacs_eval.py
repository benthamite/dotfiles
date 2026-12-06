"""Exercise response limits in real clean Emacs, without the user's server."""

import base64
import importlib.machinery
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

sys.dont_write_bytecode = True
ROOT = Path(__file__).resolve().parents[1]
loader = importlib.machinery.SourceFileLoader("emacs_eval", str(ROOT / "bin/emacs-eval"))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
loader.exec_module(module)


class BoundedResponses(unittest.TestCase):
    def evaluate(self, expression):
        form = "(princ " + module.wrapped_expression(expression) + ")"
        run = subprocess.run(["emacs", "-Q", "--batch", "--eval", form],
                             capture_output=True, text=True, timeout=10, check=True)
        return json.loads(base64.b64decode(run.stdout).decode("utf-8"))

    def test_expression_survives_wrapping_in_another_form(self):
        # The emacsclient shim wraps an agent's expression in `(let ((v EXPR)) ...)`. One stray
        # closing paren in EXPR closed that `let` early, so every emacs-eval call from an agent
        # session failed with "void variable agent-eval--value" (found 2026-11-14).
        form = "(princ (let ((v " + module.wrapped_expression("(+ 1 2)") + ")) v))"
        run = subprocess.run(["emacs", "-Q", "--batch", "--eval", form],
                             capture_output=True, text=True, timeout=10, check=True)
        result = json.loads(base64.b64decode(run.stdout).decode("utf-8"))
        self.assertTrue(result["ok"])
        self.assertEqual(result["result"], "3")

    def test_client_timeout_is_passed_to_the_shim_as_the_eval_limit(self):
        # The shim's default limit on agent evaluations is 15 s; a caller that
        # asks emacs-eval for longer must get that long.
        with tempfile.TemporaryDirectory() as directory:
            seen = Path(directory) / "limit"
            fake = Path(directory) / "emacsclient"
            fake.write_text(f'#!/bin/sh\nprintf %s "$EMACSCLIENT_EVAL_LIMIT" > "{seen}"\nexit 1\n')
            fake.chmod(0o755)
            env = {**os.environ, "EMACSCLIENT_SHIM_REAL": str(fake)}
            env.pop("EMACSCLIENT_EVAL_LIMIT", None)
            for arguments, expected in (([], "15"), (["--timeout", "60"], "60"), (["--timeout", "0.5"], "1")):
                subprocess.run([str(ROOT / "bin/emacs-eval"), *arguments, "(+ 1 2)"],
                               env=env, capture_output=True, text=True, timeout=10)
                self.assertEqual(seen.read_text(), expected)

    def test_unicode_and_control_characters_roundtrip(self):
        result = self.evaluate('(list t "Valéry’s Cahiers" "line\\nnext\\r")')
        self.assertTrue(result["ok"])
        self.assertFalse(result["truncated"])
        self.assertIn("Valéry’s", result["result"])

    def test_accidental_database_return_never_walks_hash_contents(self):
        result = self.evaluate("(let ((db (make-hash-table))) (dotimes (i 50000) (puthash i (make-string 1000 120) db)) (let ((databases (list (list (cons 'entries db))))) (memq (car databases) databases)))")
        self.assertTrue(result["ok"])
        self.assertTrue(result["truncated"])
        self.assertIn("50000 entries", result["result"])
        self.assertLess(len(result["result"]), 200)

    def test_circular_list_is_bounded(self):
        result = self.evaluate("(let ((items (list 'cycle))) (setcdr items items) items)")
        self.assertTrue(result["truncated"])
        self.assertLess(len(result["result"]), 300)

    def test_long_string_is_shortened_before_printing(self):
        result = self.evaluate("(make-string 10000000 120)")
        self.assertTrue(result["truncated"])
        self.assertLess(len(result["result"]), 1100)

    def test_nested_values_have_total_and_depth_limits(self):
        result = self.evaluate("(let ((v 'end)) (dotimes (_ 1000) (setq v (list v v v))) v)")
        self.assertTrue(result["truncated"])
        self.assertLessEqual(len(result["result"]), 8193)

    def test_error_objects_are_summarized_without_printing_them(self):
        result = self.evaluate("(signal 'wrong-type-argument (list 'stringp (make-hash-table)))")
        self.assertFalse(result["ok"])
        self.assertIn("wrong-type-argument", result["result"])
        self.assertTrue(result["truncated"])


if __name__ == "__main__":
    unittest.main()
