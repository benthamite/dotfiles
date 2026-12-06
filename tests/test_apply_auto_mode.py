"""apply-auto-mode changes the live settings only when run with no arguments."""
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


class ApplyAutoModeTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        root = Path(temp.name)
        (root / "claude/bin").mkdir(parents=True)
        self.tool = root / "claude/bin/apply-auto-mode"
        self.tool.write_text((ROOT / "claude/bin/apply-auto-mode").read_text())
        (root / "claude/auto-mode.json").write_text('{"allow": ["new"]}')
        self.config = root / "config"
        self.config.mkdir()
        self.settings = self.config / "settings.json"
        self.original = '{"permissions": {}, "autoMode": {"allow": ["old"]}}'
        self.settings.write_text(self.original)

    def run_tool(self, *args):
        return subprocess.run(["python3", str(self.tool), *args], capture_output=True, text=True,
                              env={**os.environ, "CLAUDE_CONFIG_DIR": str(self.config)})

    def test_help_check_and_unknown_options_change_nothing(self):
        for args, code in ((["--help"], 0), (["--check"], 1), (["--chekc"], 2), (["x"], 2)):
            with self.subTest(args=args):
                self.assertEqual(self.run_tool(*args).returncode, code)
                self.assertEqual(self.settings.read_text(), self.original)
                self.assertEqual(os.listdir(self.config), ["settings.json"])

    def test_no_arguments_installs_the_block(self):
        self.assertEqual(self.run_tool().returncode, 0)
        self.assertEqual(json.loads(self.settings.read_text())["autoMode"], {"allow": ["new"]})
        self.assertEqual(self.run_tool("--check").returncode, 0)


if __name__ == "__main__":
    unittest.main()
