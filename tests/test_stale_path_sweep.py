"""Run bin/stale-path-sweep against a temporary fake home; nothing outside it is read."""
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TOOL = ROOT / "bin/stale-path-sweep"


class StalePathSweepTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.home = Path(os.path.realpath(self.tmp.name)) / "home"
        (self.home / "repos").mkdir(parents=True)
        self.old = self.home / "My Drive/proj"

    def write(self, relative, text):
        path = self.home / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        return path

    def repo(self, name):
        path = self.home / "repos" / name
        path.mkdir(parents=True)
        subprocess.run(["git", "init", "-q", str(path)], check=True, env=self.env())
        return path

    def env(self):
        return {
            "HOME": str(self.home), "PATH": os.environ["PATH"],
            "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull,
        }

    def sweep(self, *args):
        return subprocess.run([sys.executable, str(TOOL), *args], capture_output=True, text=True,
                              env=self.env(), timeout=120)

    def test_clean_home_exits_zero(self):
        self.write(".zshenv", "export EDITOR=emacs\n")
        result = self.sweep(str(self.old))
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("Clean", result.stdout)

    def test_every_location_and_spelling_is_found(self):
        self.write(".zvars", 'export DOTFILES="$HOME/My Drive/proj"\n')
        self.write(".zshrc", "source ~/My\\ Drive/proj/rc\n")
        self.write("Library/LaunchAgents/com.example.job.plist",
                   f"<string>{self.old}/bin/job</string>\n")
        self.write("repos/launchd/registry/jobs.json", '{"cwd": "~/My Drive/proj"}\n')
        self.write(".claude-work/settings.local.json", '{"dir": "${HOME}/My Drive/proj/x"}\n')
        self.write(".codex-tlon/config.toml", f'[projects."{self.old}"]\n')
        self.write(".codex/hooks.json", f'{{"command": "{self.old}/hook"}}\n')
        self.write(".local/state/tool/state.json", f'{{"root": "{self.old}"}}\n')
        self.write(".config/tool/config.yml", "root: ~/My Drive/proj\n")
        munged = re.sub(r"[^A-Za-z0-9]", "-", str(self.old))  # as Claude names project folders
        self.write(f".config/tool/projects/{munged}/keep", "x\n")
        var = ".config/emacs-profiles/var"
        self.write(f"{var}/org/id-locations.el", '(("~/My Drive/proj/a.org" "ID1") ("~/My Drive/proj/b.org" "ID2"))\n')
        self.write(f"{var}/recentf-save.el", f'(setq recentf-list \'("{self.old}/a.org"))\n')
        self.write("My Drive/Misc/bookmarks", '(("b" (filename . "~/My Drive/proj/a.org")))\n')
        (self.home / "link").symlink_to(self.old / "bin")
        repo = self.repo("alpha")
        (repo / "tracked.txt").write_text("see ~/My Drive/proj/README\n")
        subprocess.run(["git", "-C", str(repo), "add", "tracked.txt"], check=True, env=self.env())
        (repo / "untracked.txt").write_text(f"cd {self.old}\n")
        (repo / "logs").mkdir()
        (repo / "logs/old.md").write_text(f"cd {self.old}\n")
        (repo / "node_modules/pkg").mkdir(parents=True)
        (repo / "node_modules/pkg/index.js").write_text(f"// {self.old}\n")
        hook = repo / ".git/hooks/pre-commit"
        hook.symlink_to(self.old / "hooks/pre-commit")

        result = self.sweep("--all", str(self.old))
        out = result.stdout
        self.assertEqual(result.returncode, 1, out + result.stderr)
        for expected in (
            "~/.zvars", "~/.zshrc", "com.example.job.plist", "~/repos/launchd/registry/jobs.json",
            "~/.claude-work/settings.local.json", "~/.codex-tlon/config.toml", "~/.codex/hooks.json",
            "~/.local/state/tool/state.json", "~/.config/tool/config.yml", munged,
            "id-locations.el", "recentf-save.el", "~/My Drive/Misc/bookmarks",
            "~/link", ".git/hooks/pre-commit", "tracked.txt", "untracked.txt",
        ):
            self.assertIn(expected, out)
        self.assertNotIn("logs/old.md", out)
        self.assertNotIn("node_modules", out)
        self.assertIn("(x2)", out)  # both entries on the single id-locations line
        self.assertIn("== Home shell files: 2", out)
        self.assertIn("== Symlinks pointing into the old path: 2", out)

    def test_secret_file_reports_line_number_only(self):
        self.write(".zshenv-secrets", 'export TOKEN=hunter2\nexport KEY=abc X="$HOME/My Drive/proj"\n')
        repo = self.repo("alpha")
        (repo / ".env").write_text(f"PASSWORD=swordfish ROOT={self.old}\n")
        result = self.sweep(str(self.old))
        self.assertEqual(result.returncode, 1)
        self.assertIn("~/.zshenv-secrets", result.stdout)
        self.assertIn("2: [line not shown", result.stdout)
        self.assertIn("~/repos/alpha/.env", result.stdout)
        for secret in ("hunter2", "abc", "swordfish"):
            self.assertNotIn(secret, result.stdout + result.stderr)

    def test_longer_names_and_the_new_path_do_not_match(self):
        self.write(".zshrc", "\n".join((
            "a=~/My Drive/proj-old",
            "b=~/My Drive/project",
            "c=~/My Drive/proj.bak/x",
            "d=~/My Drive/proj/archive-2/x",
            "")))
        new = self.old / "archive-2"
        result = self.sweep(str(self.old), str(new))
        self.assertEqual(result.returncode, 0, result.stdout)
        result = self.sweep(str(self.old))
        self.assertEqual(result.returncode, 1)
        self.assertIn("4: d=", result.stdout)
        self.assertIn("== Home shell files: 1", result.stdout)

    def test_tilde_home_variable_and_absolute_arguments_are_the_same_path(self):
        self.write(".zprofile", f"export P={self.old}/bin\n")
        for spelling in ("~/My Drive/proj", "$HOME/My Drive/proj/", str(self.old)):
            result = self.sweep(spelling)
            self.assertEqual(result.returncode, 1, spelling)
            self.assertIn("~/.zprofile", result.stdout)

    def test_historical_records_are_listed_but_not_counted(self):
        repo = self.repo("alpha")
        (repo / "docs/plans").mkdir(parents=True)
        (repo / "docs/plans/2026-01-01-move.md").write_text(f"mv {self.old} elsewhere\n")
        self.write(".local/state/session-migration/run1/manifest.json", f'"{self.old}"\n')
        result = self.sweep(str(self.old))
        self.assertEqual(result.returncode, 0, result.stdout)
        self.assertIn("~/repos/alpha: 1 line(s) in 1 file(s)", result.stdout)
        self.assertIn("~/.local/state/session-migration: 1 line(s)", result.stdout)
        self.assertEqual(self.sweep("--strict", str(self.old)).returncode, 1)

    def test_log_files_and_excluded_folders_are_skipped(self):
        self.write(".local/state/tool/run.log", f"{self.old}\n")
        self.write(".local/state/noisy/record.txt", f"{self.old}\n")
        self.assertEqual(self.sweep(str(self.old)).returncode, 1)
        self.assertEqual(self.sweep("--exclude", "noisy", str(self.old)).returncode, 0)

    def test_repository_still_at_the_old_path_is_not_searched(self):
        old_repo = self.repo("moved")
        (old_repo / "self.txt").write_text(f"{old_repo}/x\n")
        other = self.repo("other")
        (other / "ref.txt").write_text(f"{old_repo}/x\n")
        result = self.sweep(str(old_repo))
        self.assertEqual(result.returncode, 1)
        self.assertIn("ref.txt", result.stdout)
        self.assertNotIn("self.txt", result.stdout)

    def test_too_broad_old_path_is_refused(self):
        for broad in ("~", "/", "~/repos"):
            self.assertEqual(self.sweep(broad).returncode, 2, broad)

    def test_binary_plist_is_decoded(self):
        import plistlib
        path = self.home / "Library/LaunchAgents/com.example.bin.plist"
        path.parent.mkdir(parents=True)
        path.write_bytes(plistlib.dumps({"ProgramArguments": [f"{self.old}/bin/job"]},
                                        fmt=plistlib.FMT_BINARY))
        result = self.sweep(str(self.old))
        self.assertEqual(result.returncode, 1)
        self.assertIn("com.example.bin.plist", result.stdout)


if __name__ == "__main__":
    unittest.main()
