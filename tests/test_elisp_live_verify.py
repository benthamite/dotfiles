"""elisp-live-verify on a dotfiles extras package, with a fake running Emacs."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[1]


class ElispLiveVerifyExtrasTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name).resolve()
        self.tool = self.root / "dotfiles"
        for relative in ("claude/bin/elisp-live-verify", "claude/bin/elisp-evidence",
                         "claude/bin/elisp-reload-caveats", "bin/elpaca-package-resolve"):
            target = self.tool / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ROOT / relative, target)
        self.calls = self.root / "calls"
        rebuild = self.tool / "claude/bin/elpaca-rebuild-wait"
        rebuild.write_text(f'#!/bin/sh\necho "rebuild $1" >> "{self.calls}"\n')
        rebuild.chmod(0o755)
        extras = self.tool / "emacs/extras"
        extras.mkdir(parents=True)
        (extras / "fresh-extras.el").write_text("(provide 'fresh-extras)\n")
        self.fake_bin = self.root / "bin"
        self.fake_bin.mkdir()
        client = self.fake_bin / "emacsclient"
        # The running Emacs: an Elpaca entry only when FAKE_REGISTERED is set;
        # a source load provides the feature; any other expression is true.
        client.write_text(f'''#!/bin/sh
form="$*"
echo "emacsclient $form" >> "{self.calls}"
case "$form" in
  *elpaca-get*) if [ -n "$FAKE_REGISTERED" ]; then echo t; else echo nil; fi ;;
  *) echo t ;;
esac
''')
        client.chmod(0o755)
        self.env = {key: value for key, value in os.environ.items()
                    if not key.startswith("GIT_")}
        self.env.update(PATH=f"{self.fake_bin}:{self.env['PATH']}",
                        DOTFILES_ROOT=str(self.tool), GIT_CONFIG_NOSYSTEM="1",
                        GIT_CONFIG_GLOBAL="/dev/null",
                        AGENT_ELISP_EVIDENCE_DIR=str(self.root / "evidence"))
        for args in (["init", "-q"], ["config", "user.email", "fixture@example.invalid"],
                     ["config", "user.name", "Fixture"], ["config", "core.hooksPath", "/dev/null"],
                     ["add", "."], ["commit", "-qm", "fixture"]):
            subprocess.run(["git", "-C", str(self.tool), *args], env=self.env,
                           check=True, capture_output=True, text=True)

    def verify(self):
        return subprocess.run(
            [str(self.tool / "claude/bin/elisp-live-verify"), "fresh-extras", "--",
             "(featurep 'fresh-extras)"],
            env=self.env, cwd=self.tool, text=True, capture_output=True, timeout=30)

    def test_undeclared_extras_package_is_loaded_from_its_source(self):
        result = self.verify()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("loaded its committed source", result.stdout)
        calls = self.calls.read_text()
        self.assertNotIn("rebuild", calls)
        self.assertIn(str(self.tool / "emacs/extras/fresh-extras.el"),
                      self.decoded_loads(calls))

    def test_declared_extras_package_is_rebuilt_by_elpaca(self):
        self.env["FAKE_REGISTERED"] = "1"
        result = self.verify()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("rebuild fresh-extras", self.calls.read_text())
        self.assertNotIn("loaded its committed source", result.stdout)

    # --- what a reload does not change -----------------------------------

    def commit_extras(self, text):
        (self.tool / "emacs/extras/fresh-extras.el").write_text(text)
        subprocess.run(["git", "-C", str(self.tool), "commit", "-qam", "change"], env=self.env,
                       check=True, capture_output=True, text=True)

    BASE = """(defvar fresh-extras-limit 1
  "Limit.")
(defcustom fresh-extras-style 'a "Style." :type 'symbol)
(defface fresh-extras-face '((t :weight bold)) "Face.")
(defvar fresh-extras-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "a" #'fresh-extras-old)
    map))
(define-minor-mode fresh-extras-mode "Mode." :lighter " F")
(defun fresh-extras-old () (interactive) 1)
(defun fresh-extras-keep () 1)
(add-hook 'text-mode-hook #'fresh-extras-keep)
(provide 'fresh-extras)
"""

    def test_live_verify_warns_about_state_a_reload_keeps(self):
        self.commit_extras(self.BASE)
        self.commit_extras("""(defvar fresh-extras-limit 2
  "Limit.")
(defcustom fresh-extras-style 'b "Style." :type 'symbol)
(defface fresh-extras-face '((t :weight normal)) "Face.")
(defvar fresh-extras-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "b" #'fresh-extras-keep)
    map))
(define-minor-mode fresh-extras-mode "Mode." :lighter " G")
(defun fresh-extras-keep () 2)
(defvar fresh-extras-new 3)
(provide 'fresh-extras)
""")
        result = self.verify()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("recorded live evidence", result.stdout + result.stderr)
        for expected in ("defvar `fresh-extras-limit' changed", "defcustom `fresh-extras-style' changed",
                         "defface `fresh-extras-face' changed", "keymap `fresh-extras-mode-map' changed",
                         "mode `fresh-extras-mode' changed", "`fresh-extras-old' was removed or renamed",
                         "removed top-level call stays in effect: (add-hook 'text-mode-hook"):
            self.assertIn(expected, result.stderr)
        # A changed function body and a new variable need no warning.
        self.assertNotIn("fresh-extras-keep' ", result.stderr)
        self.assertNotIn("fresh-extras-new", result.stderr)

    def test_live_verify_is_quiet_for_a_function_only_commit(self):
        self.commit_extras(self.BASE)
        self.commit_extras(self.BASE.replace("(defun fresh-extras-keep () 1)",
                                             ";; Reformatted.\n(defun fresh-extras-keep ()\n  2)")
                           .replace('(defvar fresh-extras-limit 1\n  "Limit.")',
                                    '(defvar fresh-extras-limit 1 "Limit.")'))
        result = self.verify()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertNotIn("reload does not update", result.stderr)

    def test_reload_caveats_skip_test_files_and_root_commits(self):
        tool = str(ROOT / "claude/bin/elisp-reload-caveats")
        head = subprocess.run(["git", "-C", str(self.tool), "rev-parse", "HEAD"], env=self.env,
                              check=True, capture_output=True, text=True).stdout.strip()
        root = subprocess.run([tool, str(self.tool), head], env=self.env, capture_output=True, text=True)
        self.assertEqual((root.returncode, root.stderr), (0, ""))
        test = self.tool / "emacs/extras/test/fresh-extras-test.el"
        test.parent.mkdir()
        for value in (1, 2):
            test.write_text(f"(defvar fresh-extras-test-value {value})\n")
            subprocess.run(["git", "-C", str(self.tool), "add", "."], env=self.env, check=True)
            subprocess.run(["git", "-C", str(self.tool), "commit", "-qm", "t"], env=self.env, check=True)
        result = subprocess.run([tool, str(self.tool), "HEAD"], env=self.env, capture_output=True, text=True)
        self.assertEqual((result.returncode, result.stderr), (0, ""))

    def decoded_loads(self, calls):
        """Return the paths that the base64-encoded load forms name."""
        import base64
        import re
        return " ".join(base64.b64decode(match).decode()
                        for match in re.findall(r'base64-decode-string \\?"([A-Za-z0-9+/=]+)', calls))


if __name__ == "__main__":
    unittest.main()
