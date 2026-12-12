"""Contracts of the Backblaze exclusion installer, on temporary files."""

from __future__ import annotations

import importlib.machinery
import importlib.util
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock
import xml.etree.ElementTree as ET

DOTFILES = Path(__file__).resolve().parents[1]


def load_script():
    loader = importlib.machinery.SourceFileLoader(
        "isolated_backblaze_exclusions", str(DOTFILES / "bin/backblaze-exclusions"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    sys.modules[loader.name] = module
    loader.exec_module(module)
    return module


script = load_script()
HOME = Path("/Users/someone")
DEFAULTS = ('<?xml version="1.0" encoding="UTF-8" ?>\n<bzexclusions>\n'
            '<excludefname_rule plat="mac" osVers="*" ruleIsOptional="t" '
            'skipFirstCharThenStartsWith="users/" contains_1="/itunes/" contains_2="*" '
            'doesNotContain="*" endsWith="*" hasFileExtension="*" />\n</bzexclusions>')


class RenderTest(unittest.TestCase):
    def test_a_folder_becomes_a_prefix_rule_under_the_home_folder(self):
        block = script.render("folder ~/.Cache/uv\n", HOME)
        self.assertIn('skipFirstCharThenStartsWith="users/someone/.cache/uv/"', block)
        self.assertIn('contains_1="*"', block)

    def test_a_fragment_matches_anywhere_under_users(self):
        block = script.render("anywhere /node_modules/\n", HOME)
        self.assertIn('skipFirstCharThenStartsWith="users/" contains_1="/node_modules/"',
                      block)
        self.assertIn('doesNotContain="*"', block)

    def test_an_exception_becomes_does_not_contain(self):
        block = script.render("anywhere /build/ except /My Drive/\n", HOME)
        self.assertIn('contains_1="/build/"', block)
        self.assertIn('doesNotContain="/my drive/"', block)

    def test_comments_and_blank_lines_make_no_rule(self):
        block = script.render("# note\n\nfolder ~/go\n", HOME)
        self.assertEqual(block.count("<excludefname_rule"), 1)

    def test_a_line_that_is_not_a_rule_is_refused(self):
        for line in ("folder /etc", "anywhere node_modules", "exclude ~/x", "anywhere //"):
            with self.assertRaises(ValueError):
                script.render(line + "\n", HOME)

    def test_the_shipped_list_renders_to_well_formed_rules(self):
        block = script.render(script.RULES_FILE.read_text(), HOME)
        root = ET.fromstring(f"<r>{block}</r>")
        self.assertGreater(len(root.findall("excludefname_rule")), 30)
        for element in root.findall("excludefname_rule"):
            prefix = element.get("skipFirstCharThenStartsWith")
            self.assertTrue(prefix.startswith("users/") and prefix.endswith("/"))
            self.assertGreaterEqual(len(prefix), 4)


class InstallTest(unittest.TestCase):
    def setUp(self):
        self.dir = Path(tempfile.mkdtemp())
        self.installed = self.dir / "bzexcluderules_editable.xml"
        self.installed.write_text(DEFAULTS)
        patches = [mock.patch.object(script, "INSTALLED_FILE", self.installed),
                   mock.patch.object(script, "BACKUP_DIR", self.dir / "backups")]
        for patch in patches:
            patch.start()
            self.addCleanup(patch.stop)
        self.block = script.render("folder ~/go\nanywhere /node_modules/\n", HOME)

    def test_check_fails_until_the_rules_are_applied(self):
        self.assertIn("none of the approved", script.difference(
            self.block, script.read_installed()))
        self.assertEqual(script.apply(self.block), 0)
        self.assertIsNone(script.difference(self.block, script.read_installed()))

    def test_apply_keeps_backblazes_own_rules_and_a_copy_of_the_old_file(self):
        script.apply(self.block)
        text = self.installed.read_text()
        self.assertIn('contains_1="/itunes/"', text)
        self.assertEqual(len(ET.fromstring(text).findall("excludefname_rule")), 3)
        self.assertEqual([p.read_text() for p in (self.dir / "backups").iterdir()],
                         [DEFAULTS])

    def test_apply_replaces_an_older_block_instead_of_adding_a_second(self):
        script.apply(script.render("folder ~/old\n", HOME))
        script.apply(self.block)
        text = self.installed.read_text()
        self.assertEqual(text.count(script.BEGIN), 1)
        self.assertNotIn("users/someone/old/", text)

    def test_check_reports_a_changed_block_and_a_missing_file(self):
        script.apply(self.block)
        other = script.render("folder ~/go\n", HOME)
        self.assertIn("differ", script.difference(other, script.read_installed()))
        self.installed.unlink()
        self.assertIn("missing", script.difference(self.block, script.read_installed()))

    def test_apply_refuses_a_file_without_the_closing_tag(self):
        self.installed.write_text("<bzexclusions>")
        with self.assertRaises(ValueError):
            script.apply(self.block)
        self.assertEqual(self.installed.read_text(), "<bzexclusions>")


if __name__ == "__main__":
    unittest.main()
