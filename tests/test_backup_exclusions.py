"""Contracts of the backup exclusion script, on temporary files."""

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
        "isolated_backup_exclusions", str(DOTFILES / "bin/backup-exclusions"))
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


class TimeMachineTest(unittest.TestCase):
    RULES = "folder ~/.pyenv\nanywhere /node_modules/\nanywhere /build/ except /my drive/\n"

    def tree(self, tmp):
        home = Path(tmp)
        for path in (".pyenv/versions", "repos/a/node_modules/x/node_modules", "repos/a/src",
                     "repos/b/Build", "My Drive/site/build", "done/node_modules"):
            (home / path).mkdir(parents=True)
        (home / "link").symlink_to(home / "repos/a/node_modules")
        return home

    def test_finds_named_folders_without_descending_into_them(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = self.tree(tmp)
            found = script.unmarked_folders(self.RULES, home, marked=lambda path: path.name == "done")
            self.assertEqual(sorted(str(path.relative_to(home)) for path in found),
                             [".pyenv", "repos/a/node_modules", "repos/b/Build"])

    def test_a_marked_folder_is_not_marked_again(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = self.tree(tmp)
            self.assertEqual(script.unmarked_folders(self.RULES, home, marked=lambda path: True), [])

    def test_marks_each_folder_found(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = self.tree(tmp)
            marked = []
            with mock.patch.object(script, "has_time_machine_mark", return_value=False):
                self.assertEqual(script.mark_for_time_machine(self.RULES, home, mark=marked.append), 0)
            self.assertEqual(len(marked), 4)

    def test_a_read_only_folder_is_reported_and_the_rest_marked(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = self.tree(tmp)
            marked = []

            def mark(path):
                if path.name == ".pyenv":
                    raise PermissionError(13, "no")
                marked.append(path)
            with mock.patch.object(script, "has_time_machine_mark", return_value=False), \
                    mock.patch("builtins.print") as out:
                self.assertEqual(script.mark_for_time_machine(self.RULES, home, mark=mark), 0)
            self.assertEqual(len(marked), 3)
            self.assertIn(".pyenv", out.call_args_list[-1].args[0])

    def test_the_mark_is_the_one_time_machine_reads(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp) / "x"
            folder.mkdir()
            self.assertFalse(script.has_time_machine_mark(folder))
            script.set_time_machine_mark(folder)
            self.assertTrue(script.has_time_machine_mark(folder))
            self.assertIn(b"com.apple.backupd", script.TM_VALUE)

    def test_a_fragment_of_several_folders_is_refused(self):
        with self.assertRaises(ValueError):
            script.time_machine_targets("anywhere /a/b/\n", Path("/Users/someone"))

    def test_the_shipped_list_names_only_single_folders(self):
        folders, names = script.time_machine_targets(script.RULES_FILE.read_text(), Path("/Users/someone"))
        self.assertTrue(folders and names)


if __name__ == "__main__":
    unittest.main()
