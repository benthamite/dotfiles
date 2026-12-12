import importlib.util
import importlib.machinery
import pathlib
import io
import contextlib
import json
import tempfile
import subprocess
import sys
import hashlib
import zipfile
import unittest
from argparse import Namespace
from datetime import datetime, timedelta, timezone
from unittest.mock import patch


ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "personal-updates"
POLICY_DIR = ROOT / "macos" / "personal-updates"


def load_module():
    loader = importlib.machinery.SourceFileLoader("personal_updates", str(SCRIPT))
    spec = importlib.util.spec_from_loader("personal_updates", loader)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    # No test may reach this host's Codex accounts: on 2026-12-12 a scan test
    # that did not stub the model check ran it on the real homes.
    real_homes = module.codex_homes

    def codex_homes(home=None):
        if home is None:
            raise AssertionError("a test reached the real Codex homes; stub command_codex_model or pass homes")
        return real_homes(home)

    def codex_update_pending():
        raise AssertionError("a test asked Homebrew whether Codex is outdated; pass update_pending")

    module.codex_homes = codex_homes
    module.codex_update_pending = codex_update_pending
    return module


def isolate_from_installed_kegs(mod):
    """Keep command_delayed from reading this host's kegs or downloading bottles."""
    mod.installed_linkage = lambda: {}
    # No earlier releases unless a test supplies plans.
    mod.plan_earlier_releases = lambda names, observations, cutoff, plan=None: {}
    mod.plan_earlier_casks = lambda tokens, cutoff, plan=None: {}
    def no_helper(mode, request):
        raise AssertionError(f"unexpected Homebrew helper call: {mode}")
    mod.brew_helper = no_helper
    def no_bottles(name):
        raise AssertionError(f"unexpected bottle listing for {name}")
    mod.new_bottle_files = no_bottles
    # No security advisories unless a test supplies them.
    mod.delayed_security_fixes = lambda args, current, holds, now: {}


class PersonalUpdatesStateTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        isolate_from_installed_kegs(self.mod)
        self.now = datetime(2026, 6, 7, 12, 0, tzinfo=timezone.utc)

    def test_scan_records_new_updates_with_first_seen_timestamp(self):
        state = {}
        updates = {
            "brew_formula": [
                {
                    "name": "ripgrep",
                    "installed": "14.1.0",
                    "available": "14.2.0",
                }
            ]
        }

        result = self.mod.merge_scan(state, updates, self.now)

        self.assertEqual(
            result,
            {
                "brew_formula": {
                    "ripgrep": {
                        "installed": "14.1.0",
                        "available": "14.2.0",
                        "first_seen": "2026-06-07T12:00:00+00:00",
                    }
                }
            },
        )

    def test_delayed_rechecks_changed_version_before_upgrade(self):
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs",
                             hold_file=base / "holds", excluded_casks_file=base / "excluded",
                             min_age_days=7, dry_run=False)
            args.state_file.write_text(json.dumps({"brew_formula": {"old": {
                "installed": "1.0", "available": "1.1",
                "first_seen": "2026-05-01T00:00:00+00:00"}}}))
            newer = {"brew_formula": [{"name": "old", "installed": "1.0", "available": "2.0"}]}
            with patch.object(self.mod, "brew_outdated", return_value=newer), \
                 patch.object(self.mod, "observe_artifacts", return_value={}), \
                 patch.object(self.mod, "upgrade_brew") as upgrade:
                self.mod.command_delayed(args, now=self.now)
            upgrade.assert_not_called()

    def test_scan_preserves_first_seen_for_same_available_version(self):
        state = {
            "brew_formula": {
                "ripgrep": {
                    "installed": "14.1.0",
                    "available": "14.2.0",
                    "first_seen": "2026-06-01T12:00:00+00:00",
                }
            }
        }
        updates = {
            "brew_formula": [
                {
                    "name": "ripgrep",
                    "installed": "14.1.0",
                    "available": "14.2.0",
                }
            ]
        }

        result = self.mod.merge_scan(state, updates, self.now)

        self.assertEqual(
            result["brew_formula"]["ripgrep"]["first_seen"],
            "2026-06-01T12:00:00+00:00",
        )

    def test_scan_resets_first_seen_when_available_version_changes(self):
        state = {
            "brew_formula": {
                "ripgrep": {
                    "installed": "14.1.0",
                    "available": "14.2.0",
                    "first_seen": "2026-06-01T12:00:00+00:00",
                }
            }
        }
        updates = {
            "brew_formula": [
                {
                    "name": "ripgrep",
                    "installed": "14.1.0",
                    "available": "14.3.0",
                }
            ]
        }

        result = self.mod.merge_scan(state, updates, self.now)

        self.assertEqual(
            result["brew_formula"]["ripgrep"]["first_seen"],
            "2026-06-07T12:00:00+00:00",
        )

    def test_scan_drops_updates_that_are_no_longer_outdated(self):
        state = {
            "brew_formula": {
                "ripgrep": {
                    "installed": "14.1.0",
                    "available": "14.2.0",
                    "first_seen": "2026-06-01T12:00:00+00:00",
                }
            }
        }

        result = self.mod.merge_scan(state, {"brew_formula": []}, self.now)

        self.assertEqual(result, {"brew_formula": {}})

    def test_eligible_updates_respects_minimum_age_holds_and_excluded_casks(self):
        state = {
            "brew_formula": {
                "old": {
                    "installed": "1.0.0",
                    "available": "1.1.0",
                    "first_seen": "2026-05-30T12:00:00+00:00",
                },
                "new": {
                    "installed": "1.0.0",
                    "available": "1.1.0",
                    "first_seen": "2026-06-05T12:00:00+00:00",
                },
            },
            "brew_cask": {
                "aged-cask": {
                    "installed": "1.0.0",
                    "available": "1.1.0",
                    "first_seen": "2026-05-31T12:00:00+00:00",
                }
            },
        }

        result = self.mod.eligible_updates(
            state,
            min_age_days=7,
            now=self.now,
            holds={"brew_cask/aged-cask"},
            excluded_casks={"excluded-cask"},
        )

        self.assertEqual(
            result,
            {
                "brew_formula": ["old"],
            },
        )

    def test_eligible_updates_skips_excluded_casks(self):
        state = {
            "brew_cask": {
                "excluded-cask": {
                    "installed": "1.0.0",
                    "available": "1.1.0",
                    "first_seen": "2026-05-31T12:00:00+00:00",
                }
            }
        }

        result = self.mod.eligible_updates(
            state,
            min_age_days=7,
            now=self.now,
            excluded_casks={"excluded-cask"},
        )

        self.assertEqual(result, {})

    def test_load_holds_ignores_comments_and_blank_lines(self):
        text = """
        # held package
        visual-studio-code

        brew_formula/python
        """

        result = self.mod.parse_holds(text)

        self.assertEqual(result, {"visual-studio-code", "brew_formula/python"})

    def test_default_fast_brew_packages_exclude_native_claude_install(self):
        self.assertEqual(
            self.mod.DEFAULT_FAST_BREW_PACKAGES,
            ("codex",),
        )

    def test_load_fast_brew_packages_extends_defaults(self):
        class FakePath:
            def exists(self):
                return True

            def read_text(self):
                return "extra-tool\ncodex\n"

        result = self.mod.load_fast_brew_packages(FakePath())

        self.assertEqual(result, ["codex", "extra-tool"])

    def test_brew_update_uses_update_reset_before_update(self):
        commands = []

        self.mod.brew_update(run_command=lambda command, **_kwargs: commands.append(command))

        self.assertEqual(commands, [["brew", "update-reset", "-q"], ["brew", "update"]])

    def test_discovery_finds_brave_and_reports_actual_bundle_not_stale_receipt(self):
        brave = {"token": "brave-browser", "version": "1.95.102.0", "installed": "1.80.122.0",
                 "auto_updates": True, "bundle_short_version": "147.1.89.132", "bundle_version": "189.132"}
        def brew(command, **kwargs):
            self.assertEqual(kwargs["env_overrides"]["HOMEBREW_NO_AUTO_UPDATE"], "1")
            if command[1] == "outdated":
                # Homebrew's normal bundle comparison misses the Chromium
                # prefix; greedy discovery can still find the old receipt.
                casks = [{"name": "brave-browser", "current_version": brave["version"]}] \
                    if "--greedy-auto-updates" in command else []
                return subprocess.CompletedProcess(command, 0, json.dumps({"casks": casks}), "")
            self.assertEqual(command[1:], ["info", "--json=v2", "--cask", "--installed"])
            return subprocess.CompletedProcess(command, 0, json.dumps({"casks": [brave]}), "")
        with patch.object(self.mod, "run", side_effect=brew), patch.object(self.mod, "brew_update") as refresh:
            updates = self.mod.brew_outdated(refresh=False)
        refresh.assert_not_called()
        self.assertEqual(updates["brew_cask"], [{"name": "brave-browser", "available": "1.95.102.0",
                                               "installed": "147.1.89.132", "installed_receipt": "1.80.122.0",
                                               "bundle_short_version": "147.1.89.132", "bundle_version": "189.132"}])

    def test_bundle_discovery_detects_drift_even_when_receipt_is_current(self):
        item = {"token": "brave-browser", "version": "1.95.102.0", "installed": "1.95.102.0",
                "auto_updates": True, "bundle_short_version": "147.1.89.132", "bundle_version": "189.132"}
        update = self.mod.cask_updates([], [item])[0]
        self.assertEqual(update["installed"], "147.1.89.132")
        self.assertIn("verified reinstall is required", update["version_check_error"])

    def test_self_updated_or_newer_bundles_are_not_reinstalled_from_old_receipts(self):
        for name, available, actual in (("brave-browser", "1.95.102.0", "153.1.95.102"),
                                        ("brave-browser", "1.95.102.0", "1.95.102.0"),
                                        ("brave-browser", "1.95.102.0", "154.1.96.1"),
                                        ("google-chrome", "153.0.8010.48", "153.0.8010.48"),
                                        ("firefox", "156.0", "157.0")):
            with self.subTest(name=name, actual=actual):
                item = {"token": name, "version": available, "installed": "0.1",
                        "auto_updates": True, "bundle_short_version": actual}
                self.assertEqual(self.mod.cask_updates([{"name": name}], [item]), [])

    def test_bundle_comparison_checks_numeric_builds_and_limits_brave_normalization(self):
        cases = (("tool", "2.61-2057", "2.61", "2057", 0),
                 ("tool", "2026.9.2,2026.2995", "2026.9.2", "2026.2994", -1),
                 ("keyboard-maestro", "11.1.1,1111", "11.1.1", "11.1.1", 0),
                 ("plex-media-server", "1.43.4.10903,e5521bd8c", "1.43.4", "1.43.4.10903", 0),
                 ("plex-media-server", "1.43.4.10903,e5521bd8c", "1.43.4", "1.43.4.10904", 1),
                 ("descript", "114.0.4-release.20250509.32955", "114.0.4-release.20250509.32955", "20250509.32955", 0),
                 ("tool", "1.95.102.0", "147.1.89.132", "189.132", 1))
        for name, available, short, build, expected in cases:
            item = {"token": name, "version": available, "bundle_short_version": short, "bundle_version": build}
            self.assertEqual(self.mod.cask_bundle_comparison(item), (expected, None))

    def test_missing_or_incomparable_bundle_versions_are_explicitly_unchecked(self):
        for actual in (None, "preview-next"):
            item = {"token": "tool", "version": "2.0", "installed": "1.0", "auto_updates": True,
                    "bundle_short_version": actual}
            update = self.mod.cask_updates([], [item])[0]
            self.assertIn("version_check_error", update)
            state = self.mod.merge_scan({}, {"brew_cask": [update]}, self.now)
            self.assertEqual(state["brew_cask"]["tool"]["version_check_error"], update["version_check_error"])

    def test_non_app_casks_read_versions_from_their_install_location(self):
        import plistlib
        with tempfile.TemporaryDirectory() as directory:
            bundle = pathlib.Path(directory) / "Driver.fs"
            (bundle / "Contents").mkdir(parents=True)
            (bundle / "Contents/Info.plist").write_bytes(plistlib.dumps(
                {"CFBundleShortVersionString": "5.1.3", "CFBundleVersion": "5.1.3"}))
            version_file = pathlib.Path(directory) / "VERSION"
            version_file.write_text("564.0.0\n")
            sources = {"driver": bundle, "sdk": version_file, "gone": pathlib.Path(directory) / "Gone.app"}
            items = [{"token": token, "version": available, "installed": installed, "auto_updates": True}
                     for token, installed, available in (("driver", "5.1.3", "5.3.3"),
                                                         ("sdk", "560.0.0", "564.0.0"),
                                                         ("gone", "1.0", "2.0"))]
            with patch.object(self.mod, "INSTALLED_VERSION_SOURCES", sources):
                updates = {update["name"]: update for update in self.mod.cask_updates([], items)}
        self.assertEqual(updates["driver"]["installed"], "5.1.3")
        self.assertNotIn("version_check_error", updates["driver"])
        # The SDK updated itself past its stale receipt, so it is not reinstalled.
        self.assertNotIn("sdk", updates)
        self.assertEqual(updates["gone"]["version_check_error"], "installed application bundle version is unavailable")

    def test_tailscale_version_is_read_from_its_application(self):
        # tailscale-app installs a pkg, so Homebrew reports no bundle version;
        # it was deferred as "bundle version is unavailable" from 13 Nov 2026.
        import plistlib
        self.assertEqual(self.mod.INSTALLED_VERSION_SOURCES["tailscale-app"],
                         pathlib.Path("/Applications/Tailscale.app"))
        with tempfile.TemporaryDirectory() as directory:
            bundle = pathlib.Path(directory) / "Tailscale.app"
            (bundle / "Contents").mkdir(parents=True)
            (bundle / "Contents/Info.plist").write_bytes(plistlib.dumps(
                {"CFBundleShortVersionString": "1.102.4", "CFBundleVersion": "1.102.4"}))
            item = {"token": "tailscale-app", "version": "1.104.7", "installed": "1.102.4", "auto_updates": True}
            with patch.object(self.mod, "INSTALLED_VERSION_SOURCES", {"tailscale-app": bundle}):
                update, = self.mod.cask_updates([], [item])
        self.assertEqual(update["installed"], "1.102.4")
        self.assertNotIn("version_check_error", update)

    def test_delayed_defers_unchecked_bundle_even_when_artifact_is_age_qualified(self):
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs",
                             hold_file=base / "holds", excluded_casks_file=base / "excluded",
                             min_age_days=7, dry_run=False)
            observation = self.observation("tool", "2026-05-01T00:00:00+00:00")
            update = {"name": "tool", "installed": "unknown", "available": "1",
                      "version_check_error": "installed application bundle version is unavailable"}
            args.state_file.write_text(json.dumps({"brew_cask": {"tool": {
                **update, "first_seen": observation["first_seen"]}},
                "observations": {"brew_cask": {"tool": observation}}}))
            with patch.object(self.mod, "brew_outdated", return_value={"brew_cask": [update]}), \
                 patch.object(self.mod, "observe_artifacts", return_value={"brew_cask": {"tool": observation}}), \
                 patch.object(self.mod, "upgrade_brew") as upgrade, patch.object(sys, "stderr"):
                self.mod.command_delayed(args, now=self.now)
            upgrade.assert_not_called()
            log = "".join(path.read_text() for path in args.log_dir.iterdir())
            self.assertIn("delayed deferred brew_cask/tool: installed application bundle version is unavailable", log)

    def test_brew_upgrade_commands_use_greedy_for_casks(self):
        result = self.mod.brew_upgrade_commands_for_eligible(
            {"brew_formula": ["ripgrep"], "brew_cask": ["visual-studio-code"]}
        )

        self.assertEqual(
            result,
            [
                ["brew", "upgrade", "--formula", "ripgrep"],
                ["brew", "upgrade", "--cask", "--greedy", "--require-sha", "visual-studio-code"],
            ],
        )

    def test_run_sets_homebrew_no_install_cleanup(self):
        result = self.mod.run(
            [
                sys.executable,
                "-c",
                "import os; print(os.environ.get('HOMEBREW_NO_INSTALL_CLEANUP'))",
            ]
        )

        self.assertEqual(result.stdout.strip(), "1")

    def test_delayed_command_skips_upgrade_when_nothing_is_eligible(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            temp_path = pathlib.Path(temp_dir)
            state_file = temp_path / "state.json"
            state_file.write_text(
                """
                {
                  "brew_formula": {
                    "new": {
                      "installed": "1.0.0",
                      "available": "1.1.0",
                      "first_seen": "2026-06-05T12:00:00+00:00"
                    }
                  }
                }
                """
            )
            args = Namespace(
                state_file=state_file,
                log_dir=temp_path / "logs",
                hold_file=temp_path / "hold.txt",
                excluded_casks_file=temp_path / "excluded-casks.txt",
                min_age_days=7,
                dry_run=False,
            )
            old_upgrade_brew = self.mod.upgrade_brew
            old_command_scan = self.mod.command_scan
            self.mod.upgrade_brew = lambda _eligible: self.fail("upgrade_brew called")
            self.mod.command_scan = lambda _args: self.fail("command_scan called")
            try:
                with patch.object(self.mod, "brew_outdated", return_value={}), \
                     patch.object(self.mod, "observe_artifacts", return_value={}):
                    self.mod.command_delayed(args, now=self.now)
            finally:
                self.mod.upgrade_brew = old_upgrade_brew
                self.mod.command_scan = old_command_scan

    def test_upgrade_brew_runs_doctor_without_failing_job(self):
        calls = []
        old_run = self.mod.run
        self.mod.run = lambda command, **kwargs: calls.append((command, kwargs))
        try:
            with patch.object(self.mod, "brew_helper") as helper:
                self.mod.upgrade_brew({"brew_formula": ["ripgrep"]}, {"brew_formula": {}})
            helper.assert_called_once_with("upgrade", {"allowed": {"brew_formula": {}},
                                                       "upgrade_args": ["--formula", "ripgrep"]})
        finally:
            self.mod.run = old_run

        self.assertEqual(
            calls,
            [
                (["brew", "doctor"], {"check": False}),
            ],
        )

    def test_default_policy_files_live_in_macos_directory(self):
        self.assertEqual(self.mod.DEFAULT_POLICY_DIR, POLICY_DIR)
        self.assertEqual(self.mod.DEFAULT_HOLD_FILE, POLICY_DIR / "hold.txt")
        self.assertEqual(
            self.mod.DEFAULT_EXCLUDED_CASKS_FILE,
            POLICY_DIR / "excluded-casks.txt",
        )
        self.assertEqual(
            self.mod.DEFAULT_FAST_BREW_FILE,
            POLICY_DIR / "fast-brew.txt",
        )

    def test_artifact_replacement_restarts_wait_even_at_same_version(self):
        old = {"brew_formula": {"tool": {"name": "tool", "available": "1.0",
                "artifact": "old", "first_seen": "2026-05-01T00:00:00+00:00"}}}
        observed = {"brew_formula": {"tool": {"name": "tool", "available": "1.0", "artifact": "new"}}}
        merged = self.mod.merge_observations(old, observed, self.now)
        self.assertEqual(merged["brew_formula"]["tool"]["first_seen"], self.now.isoformat())
        self.assertEqual(self.mod.age_qualified_artifacts(merged, 7, self.now, set(), set()),
                         {"brew_formula": {}, "brew_cask": {}})

    def test_delayed_installs_aged_unchanged_artifact_through_guard(self):
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs",
                             hold_file=base / "holds", excluded_casks_file=base / "excluded",
                             min_age_days=7, dry_run=False)
            observation = {"name": "tool", "available": "1.1", "artifact": "checksum-id",
                           "first_seen": "2026-05-01T00:00:00+00:00"}
            args.state_file.write_text(json.dumps({"brew_formula": {"tool": {
                "installed": "1.0", "available": "1.1", "first_seen": observation["first_seen"]}},
                "observations": {"brew_formula": {"tool": observation}}}))
            current = {"brew_formula": [{"name": "tool", "installed": "1.0", "available": "1.1"}]}
            with patch.object(self.mod, "brew_outdated", return_value=current) as outdated, \
                 patch.object(self.mod, "observe_artifacts", return_value={"brew_formula": {"tool": observation}}), \
                 patch.object(self.mod, "upgrade_brew") as upgrade, \
                 patch.object(self.mod, "command_scan"):
                self.mod.command_delayed(args, now=self.now)
            outdated.assert_called_once_with(refresh=False)
            upgrade.assert_called_once_with({"brew_formula": ["tool"]},
                                            {"brew_formula": {"tool": observation}, "brew_cask": {}})

    def test_legacy_state_does_not_grandfather_unobserved_artifacts(self):
        observed = {"brew_formula": {"tool": {"name": "tool", "available": "1.0", "artifact": "hash"}}}
        merged = self.mod.merge_observations({}, observed, self.now)
        self.assertEqual(self.mod.age_qualified_artifacts(merged, 7, self.now, set(), set())["brew_formula"], {})

    def test_implicit_dependency_holds_and_cask_exclusions_are_enforced(self):
        observations = {kind: {name: {"name": name, "available": "1", "artifact": "hash",
                        "first_seen": "2026-05-01T00:00:00+00:00"}}
                        for kind, name in [("brew_formula", "tap/tools/held"), ("brew_cask", "homebrew/cask/excluded")]}
        self.assertEqual(self.mod.age_qualified_artifacts(observations, 7, self.now, {"held"}, {"excluded"}),
                         {"brew_formula": {}, "brew_cask": {}})

    def observation(self, name, first_seen, pending_deps=(), artifact="hash"):
        return {"name": name, "available": "1", "artifact": artifact,
                "first_seen": first_seen, "pending_deps": list(pending_deps)}

    def test_dependency_blockers_follow_pending_edges_transitively(self):
        aged, fresh = "2026-05-01T00:00:00+00:00", self.now.isoformat()
        observations = {"brew_formula": {
            "top": self.observation("top", aged, ["brew_formula/mid", "brew_formula/held"]),
            "mid": self.observation("mid", aged, ["brew_formula/leaf", "brew_formula/unobserved"]),
            "leaf": self.observation("leaf", fresh),
            "held": self.observation("held", aged),
            "current": self.observation("current", aged),
        }, "brew_cask": {}}
        allowed = self.mod.age_qualified_artifacts(observations, 7, self.now, {"held"}, set())
        self.assertEqual(self.mod.dependency_blockers("brew_formula", "top", observations, allowed),
                         ["brew_formula/held", "brew_formula/leaf", "brew_formula/unobserved"])
        self.assertEqual(self.mod.dependency_blockers("brew_formula", "current", observations, allowed), [])

    def test_delayed_defers_candidate_until_pending_dependency_qualifies(self):
        # Regression: imagemagick and graphviz were selected while their
        # dependency aom was still waiting, so the in-Homebrew guard raised a
        # hard error and the job exited 1 every day of the waiting period.
        aged = "2026-05-01T00:00:00+00:00"
        for dep_first_seen, expect_upgrade in ((self.now.isoformat(), False), (aged, True)):
            with self.subTest(dependency_qualified=expect_upgrade), tempfile.TemporaryDirectory() as directory:
                base = pathlib.Path(directory)
                args = Namespace(state_file=base / "state.json", log_dir=base / "logs",
                                 hold_file=base / "holds", excluded_casks_file=base / "excluded",
                                 min_age_days=7, dry_run=False)
                observations = {"brew_formula": {
                    "imagemagick": self.observation("imagemagick", aged, ["brew_formula/aom"]),
                    "aom": self.observation("aom", dep_first_seen)}}
                args.state_file.write_text(json.dumps({
                    "brew_formula": {"imagemagick": {"installed": "0", "available": "1", "first_seen": aged},
                                     "aom": {"installed": "0", "available": "1", "first_seen": dep_first_seen}},
                    "observations": observations}))
                current = {"brew_formula": [{"name": "imagemagick", "installed": "0", "available": "1"},
                                            {"name": "aom", "installed": "0", "available": "1"}]}
                observed = {kind: {name: {k: v for k, v in entry.items() if k != "first_seen"}
                                   for name, entry in entries.items()} for kind, entries in observations.items()}
                with patch.object(self.mod, "brew_outdated", return_value=current), \
                     patch.object(self.mod, "observe_artifacts", return_value=observed), \
                     patch.object(self.mod, "upgrade_brew") as upgrade, \
                     patch.object(self.mod, "command_scan"), \
                     patch.object(sys, "stderr"):
                    self.mod.command_delayed(args, now=self.now)
                log = "".join(path.read_text() for path in args.log_dir.iterdir())
                if expect_upgrade:
                    self.assertEqual(upgrade.call_args[0][0], {"brew_formula": ["aom", "imagemagick"]})
                    self.assertNotIn("deferred", log)
                else:
                    upgrade.assert_not_called()
                    self.assertIn("delayed deferred brew_formula/imagemagick: dependencies brew_formula/aom "
                                  "are unchecked or have not completed the waiting period", log)
                    self.assertNotIn("error", log)

    def bottles(self, listings):
        def files(name):
            if name not in listings:
                raise RuntimeError("no bottle to list")
            return frozenset(listings[name])
        return files

    def test_library_hold_keeps_a_dependency_whose_new_bottle_drops_a_linked_library(self):
        # Regression (2026-11-09): simdjson was upgraded alone while node's
        # rebuild waited, and its new bottle no longer had the library node
        # links, so node did not start. Both go once node goes too.
        observations = {"brew_formula": {
            "node": self.observation("node", "x", ["brew_formula/simdjson"]),
            "simdjson": self.observation("simdjson", "x"),
        }, "brew_cask": {}}
        links = {"simdjson": {"lib/libsimdjson.27.dylib": ["node"]}}
        bottles = self.bottles({"simdjson": ["lib/libsimdjson.29.dylib"]})
        eligible, deferred = self.mod.library_holds(
            {"brew_formula": ["simdjson", "zstd"]}, observations, links, bottles)
        self.assertEqual(eligible, {"brew_formula": ["zstd"]})
        self.assertEqual(deferred, ["brew_formula/simdjson: the upgrade would remove libraries that installed "
                                    "formulae not upgraded now still link: simdjson lib/libsimdjson.27.dylib "
                                    "(linked by node)"])
        eligible, deferred = self.mod.library_holds(
            {"brew_formula": ["node", "simdjson"]}, observations, links, bottles)
        self.assertEqual(eligible, {"brew_formula": ["node", "simdjson"]})
        self.assertEqual(deferred, [])

    def test_waiting_dependent_does_not_hold_a_library_its_new_bottle_keeps(self):
        # Regression (2026-11): awscli has a release younger than the waiting
        # period almost every day, and the old rule held everything it depends
        # on while it waited: lz4 17 days, ca-certificates 23, and through
        # them every package that pulls them in. lz4 1.11 still ships liblz4.1.
        observations = {"brew_formula": {
            "awscli": self.observation("awscli", "x", ["brew_formula/lz4", "brew_formula/ca-certificates"]),
            "lz4": self.observation("lz4", "x"),
            "ca-certificates": self.observation("ca-certificates", "x"),
            "gtk+3": self.observation("gtk+3", "x", ["brew_formula/lz4"]),
        }, "brew_cask": {}}
        links = {"lz4": {"lib/liblz4.1.dylib": ["awscli", "zstd"]}}
        bottles = self.bottles({"lz4": ["lib/liblz4.1.dylib", "lib/liblz4.1.11.1.dylib"]})
        eligible, deferred = self.mod.library_holds(
            {"brew_formula": ["ca-certificates", "gtk+3", "lz4"]}, observations, links, bottles)
        self.assertEqual(eligible, {"brew_formula": ["ca-certificates", "gtk+3", "lz4"]})
        self.assertEqual(deferred, [])

    def test_library_hold_cascades_through_the_upgrade_closure(self):
        # Traced 2026-11-28: aws-c-s3 1.5 ships libaws-c-s3.1.5 but awscli,
        # still waiting, links 1.3; aws-c-s3 also upgrades aws-c-auth, whose
        # old library awscli links too. So both wait while awscli waits.
        observations = {"brew_formula": {
            "aws-c-s3": self.observation("aws-c-s3", "x", ["brew_formula/aws-c-auth"]),
            "aws-c-auth": self.observation("aws-c-auth", "x"),
        }, "brew_cask": {}}
        links = {"aws-c-s3": {"lib/libaws-c-s3.1.3.dylib": ["awscli"]},
                 "aws-c-auth": {"lib/libaws-c-auth.1.0.dylib": ["awscli"]}}
        bottles = self.bottles({"aws-c-s3": ["lib/libaws-c-s3.1.5.dylib"],
                                "aws-c-auth": ["lib/libaws-c-auth.1.1.dylib"]})
        eligible, deferred = self.mod.library_holds(
            {"brew_formula": ["aws-c-auth", "aws-c-s3"]}, observations, links, bottles)
        self.assertEqual(eligible, {"brew_formula": []})
        self.assertIn("aws-c-auth lib/libaws-c-auth.1.0.dylib (linked by awscli)", deferred[1])
        self.assertIn("aws-c-s3 lib/libaws-c-s3.1.3.dylib (linked by awscli)", deferred[1])

    def test_library_hold_defers_when_the_new_bottle_cannot_be_listed(self):
        observations = {"brew_formula": {"lib": self.observation("lib", "x")}, "brew_cask": {}}
        eligible, deferred = self.mod.library_holds(
            {"brew_formula": ["lib"]}, observations, {"lib": {"lib/liblib.1.dylib": ["user"]}}, self.bottles({}))
        self.assertEqual(eligible, {"brew_formula": []})
        self.assertIn("lib's new bottle could not be listed (no bottle to list)", deferred[0])
        # Nothing links it: no listing is needed.
        eligible, _ = self.mod.library_holds({"brew_formula": ["lib"]}, observations, {}, self.bottles({}))
        self.assertEqual(eligible, {"brew_formula": ["lib"]})

    def awscli_case(self):
        """Traced 2026-11-28: awscli's newest release is never 7 days old; 2.42.1
        (published 21 Nov) needs aws-c-mqtt 1.1.3_1, whose newest 1.1.4 is 4.5
        days old, and aws-c-auth, whose newest release has aged."""
        aged = "2026-05-01T00:00:00+00:00"
        observations = {"brew_formula": {
            "awscli": {"name": "awscli", "available": "2.42.5", "artifact": "new", "first_seen": self.now.isoformat(),
                       "pending_deps": ["brew_formula/aws-c-mqtt"],
                       "pending_minimums": {"brew_formula/aws-c-mqtt": "1.1.4"}},
            "aws-c-mqtt": {"name": "aws-c-mqtt", "available": "1.1.4", "artifact": "m4",
                           "first_seen": self.now.isoformat(), "pending_deps": []},
            "aws-c-auth": {"name": "aws-c-auth", "available": "1.1.0", "artifact": "a",
                           "first_seen": aged, "pending_deps": []}}, "brew_cask": {}}
        plans = {
            "awscli": {"name": "awscli", "available": "2.42.1", "artifact": "old", "commit": "c1",
                       "published": "2026-11-21T02:30:12Z",
                       "pending_deps": ["brew_formula/aws-c-auth", "brew_formula/aws-c-mqtt"],
                       "pending_minimums": {"brew_formula/aws-c-auth": "1.1.0", "brew_formula/aws-c-mqtt": "1.1.3_1"},
                       "satisfies": {}},
            "aws-c-mqtt": {"name": "aws-c-mqtt", "available": "1.1.3_1", "artifact": "m3", "commit": "c2",
                           "published": "2026-11-14T08:06:42Z", "pending_deps": [], "pending_minimums": {},
                           "satisfies": {"1.1.3_1": True, "1.1.4": False}}}
        allowed = self.mod.age_qualified_artifacts(observations, 7, self.now, set(), set())
        return observations, plans, allowed

    def test_earlier_release_of_a_dependency_satisfies_the_bottle_minimum(self):
        observations, plans, allowed = self.awscli_case()
        self.assertEqual(self.mod.resolve_dependencies(plans["awscli"], observations, allowed, plans),
                         ([], {"aws-c-mqtt"}))
        # The newest awscli needs aws-c-mqtt 1.1.4, which no aged release provides.
        self.assertEqual(self.mod.resolve_dependencies(observations["brew_formula"]["awscli"],
                                                       observations, allowed, plans),
                         (["brew_formula/aws-c-mqtt"], set()))
        # Without a recorded minimum Homebrew installs the newest release.
        no_minimum = {**plans["awscli"], "pending_minimums": {}}
        self.assertEqual(self.mod.resolve_dependencies(no_minimum, observations, allowed, plans)[0],
                         ["brew_formula/aws-c-mqtt"])

    def test_earlier_releases_install_dependencies_first_then_normal_upgrades(self):
        observations, plans, allowed = self.awscli_case()
        items = {("brew_formula", "awscli"): plans["awscli"],
                 ("brew_formula", "aws-c-auth"): observations["brew_formula"]["aws-c-auth"]}
        eligible, earlier, guard, deferred = self.mod.select_updates(
            items, observations, allowed, plans, {}, lambda name: frozenset())
        self.assertEqual(eligible, {"brew_formula": ["aws-c-auth"]})
        self.assertEqual([(item["kind"], item["name"], item["commit"]) for item in earlier],
                         [("brew_formula", "aws-c-mqtt", "c2"), ("brew_formula", "awscli", "c1")])
        self.assertEqual(deferred, [])
        self.assertEqual({name: entry["artifact"] for name, entry in guard["brew_formula"].items()},
                         {"aws-c-auth": "a", "aws-c-mqtt": "m3", "awscli": "old"})

    def test_library_check_reads_the_earlier_release_bottle(self):
        observations, plans, allowed = self.awscli_case()
        links = {"aws-c-mqtt": {"lib/libaws-c-mqtt.1.1.dylib": ["other-tool"]}}
        listed = []
        def earlier_files(name, commit):
            listed.append((name, commit))
            return frozenset({"lib/libaws-c-mqtt.1.1.dylib"})
        with patch.object(self.mod, "earlier_bottle_files", side_effect=earlier_files):
            eligible, earlier, _guard, deferred = self.mod.select_updates(
                {("brew_formula", "awscli"): plans["awscli"]}, observations, allowed, plans, links,
                lambda name: self.fail(f"listed the newest bottle of {name}"))
        self.assertEqual(([item["name"] for item in earlier], deferred), (["aws-c-mqtt", "awscli"], []))
        self.assertEqual(listed, [("aws-c-mqtt", "c2")])

    def test_plans_are_asked_again_for_minimums_only_planned_releases_record(self):
        observations, _plans, _allowed = self.awscli_case()
        requests = []
        def plan(request):
            requests.append(request["items"])
            return {"awscli": {"artifact": "old", "pending_minimums": {"brew_formula/aws-c-mqtt": "1.1.3_1"}},
                    "aws-c-mqtt": {"artifact": "m3", "satisfies": {m: True for m in request["items"].get("aws-c-mqtt", [])}}}
        plans = load_module().plan_earlier_releases(["aws-c-mqtt", "awscli"], observations, self.now, plan)
        self.assertEqual(requests, [{"aws-c-mqtt": ["1.1.4"], "awscli": []}, {"aws-c-mqtt": ["1.1.3_1", "1.1.4"]}])
        self.assertEqual(plans["aws-c-mqtt"]["satisfies"], {"1.1.3_1": True, "1.1.4": True})

    def test_delayed_installs_earlier_releases_before_upgrading(self):
        observations, plans, _allowed = self.awscli_case()
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs", hold_file=base / "holds",
                             excluded_casks_file=base / "excluded", min_age_days=7, dry_run=False)
            aged = "2026-05-01T00:00:00+00:00"
            args.state_file.write_text(json.dumps({
                "brew_formula": {name: {"installed": "0", "available": "1", "first_seen": aged}
                                 for name in ("awscli", "aws-c-mqtt", "aws-c-auth")},
                "observations": observations}))
            updates = {"brew_formula": [{"name": name, "installed": "0", "available": "1"}
                                        for name in ("awscli", "aws-c-mqtt", "aws-c-auth")]}
            observed = {kind: {name: {k: v for k, v in entry.items() if k != "first_seen"}
                               for name, entry in entries.items()} for kind, entries in observations.items()}
            order = []
            with patch.object(self.mod, "brew_outdated", return_value=updates), \
                 patch.object(self.mod, "observe_artifacts", return_value=observed), \
                 patch.object(self.mod, "plan_earlier_releases", return_value=plans), \
                 patch.object(self.mod, "install_earlier",
                              side_effect=lambda e, g, report: [report(i, None) for i in e] and
                              order.append(("earlier", [i["name"] for i in e])) or []), \
                 patch.object(self.mod, "upgrade_brew", side_effect=lambda e, g: order.append(("upgrade", e))), \
                 patch.object(self.mod, "command_scan"), patch.object(sys, "stderr"):
                self.mod.command_delayed(args, now=self.now)
            log = "".join(path.read_text() for path in args.log_dir.iterdir())
        self.assertEqual(order, [("earlier", ["aws-c-mqtt", "awscli"]), ("upgrade", {"brew_formula": ["aws-c-auth"]})])
        self.assertIn("delayed installed earlier release brew_formula/awscli 2.42.1 (published 2026-11-21T02:30:12Z)", log)

    def cask_plan(self, **extra):
        return {"name": "claude", "available": "6.28899.6,2f5f", "artifact": "c6", "commit": "k1",
                "published": "2026-11-21T01:01:15Z", "url": "https://example.invalid/Claude.zip",
                "auto_updates": True, "pending_deps": [], "pending_minimums": {}, "satisfies": {}, **extra}

    def test_earlier_cask_never_replaces_a_newer_self_updated_app(self):
        served = lambda url: True
        with patch.object(self.mod, "download_served", side_effect=served):
            # Claude's app was at 5.11 while the cask was at 7.37 (2026-11-28).
            self.assertIsNone(self.mod.earlier_cask_problem(
                {"bundle_short_version": "5.11492.5", "bundle_version": "5.11492.5"}, self.cask_plan()))
            self.assertIn("already at or past", self.mod.earlier_cask_problem(
                {"bundle_short_version": "7.0.0", "bundle_version": "7.0.0"}, self.cask_plan()))
            self.assertIn("unavailable", self.mod.earlier_cask_problem({}, self.cask_plan()))

    def delayed_brave(self, directory, observation_first_seen, plans):
        """Run command_delayed for Brave as on 2026-11-29: bundle 157.1.99.57, cask 1.100.59.0."""
        base = pathlib.Path(directory)
        args = Namespace(state_file=base / "state.json", log_dir=base / "logs", hold_file=base / "holds",
                         excluded_casks_file=base / "excluded", min_age_days=7, dry_run=False)
        update = {"name": "brave-browser", "installed": "157.1.99.57", "available": "1.100.59.0,200.59",
                  "installed_receipt": "1.99.57.0", "bundle_short_version": "157.1.99.57", "bundle_version": "199.57"}
        observation = {"name": "brave-browser", "available": "1.100.59.0,200.59", "artifact": "new",
                       "pending_deps": [], "homebrew_outdated": False}
        args.state_file.write_text(json.dumps({
            "brew_cask": {"brave-browser": {**update, "first_seen": observation_first_seen}},
            "observations": {"brew_cask": {"brave-browser": {**observation, "first_seen": observation_first_seen}}}}))
        with patch.object(self.mod, "brew_outdated", return_value={"brew_cask": [update]}), \
             patch.object(self.mod, "observe_artifacts", return_value={"brew_cask": {"brave-browser": observation}}), \
             patch.object(self.mod, "plan_earlier_casks", return_value=plans), \
             patch.object(self.mod, "download_served", return_value=True), \
             patch.object(self.mod, "install_earlier") as earlier, \
             patch.object(self.mod, "upgrade_brew") as upgrade, \
             patch.object(self.mod, "command_scan"), patch.object(sys, "stderr"):
            self.mod.command_delayed(args, now=self.now)
        earlier.assert_not_called()
        upgrade.assert_not_called()
        return "".join(path.read_text() for path in args.log_dir.iterdir())

    def test_delayed_defers_an_earlier_cask_homebrew_would_decline(self):
        # 2026-11-29: this script reads Brave's bundle 157.1.99.57 as release
        # 1.99.57, older than the aged cask 1.100.58.0; Homebrew compares the
        # raw 157.1.99.57, calls it newer and declines. The install was
        # attempted, Homebrew refused and the job exited 1 before anything else.
        plan = self.cask_plan(name="brave-browser", available="1.100.58.0,200.58", homebrew_outdated=False)
        with tempfile.TemporaryDirectory() as directory:
            # Reported although the entry has not been pending for the whole period.
            log = self.delayed_brave(directory, self.now.isoformat(), {"brave-browser": plan})
        self.assertIn("delayed deferred brew_cask/brave-browser: Homebrew does not consider the installed "
                      "application (157.1.99.57) older than 1.100.58.0,200.58 and would not install it", log)

    def test_delayed_defers_an_aged_newest_cask_homebrew_would_decline(self):
        # The same disagreement in the normal lane, where `brew upgrade' only
        # warned and exited 0, so an upgrade that did not happen was logged.
        with tempfile.TemporaryDirectory() as directory:
            log = self.delayed_brave(directory, "2026-05-01T00:00:00+00:00", {})
        self.assertIn("delayed deferred brew_cask/brave-browser: Homebrew does not consider the installed "
                      "application (157.1.99.57) older than 1.100.59.0,200.59 and would not install it", log)
        self.assertNotIn("delayed upgraded", log)

    def test_homebrew_refusal_only_for_a_cask_homebrew_says_it_would_decline(self):
        refusal = self.mod.homebrew_refusal
        self.assertIsNone(refusal("brew_cask", "claude", "5.11", self.cask_plan(homebrew_outdated=True)))
        # Nothing recorded: a formula, or a cask that is not installed.
        self.assertIsNone(refusal("brew_cask", "claude", "5.11", self.cask_plan()))
        self.assertIsNone(refusal("brew_formula", "tool", "1", {"available": "2", "homebrew_outdated": False}))

    def test_fast_lane_defers_a_cask_homebrew_would_decline(self):
        observed = {"name": "codex", "available": "2", "artifact": "a", "pending_deps": [], "homebrew_outdated": False}
        eligible, earlier, _guard, deferred = self.mod.fast_lane_selection(
            {"codex"}, {"brew_cask": [{"name": "codex", "installed": "1", "available": "2"}]},
            {"brew_cask": {"codex": observed}, "brew_formula": {}}, {"brew_formula": {}, "brew_cask": {}},
            {}, {}, lambda name: frozenset())
        self.assertEqual((eligible, earlier), ({}, []))
        self.assertIn("Homebrew does not consider the installed application (1) older than 2", deferred[0])

    def test_one_failed_earlier_release_does_not_stop_the_others(self):
        items = [{"kind": "brew_cask", "name": name, "commit": "k", "available": "2", "published": "p"}
                 for name in ("brave-browser", "chatgpt", "claude")]
        calls, reports = [], []
        def helper(mode, request):
            calls.append((mode, [item["name"] for item in request["items"]]))
            if request["items"][0]["name"] == "brave-browser":
                raise RuntimeError("Homebrew install-aged failed (exit 1); no unguarded retry was attempted")
        with patch.object(self.mod, "brew_helper", side_effect=helper), patch.object(self.mod, "prune_recipes"):
            failures = self.mod.install_earlier(items, {}, lambda item, error: reports.append((item["name"], bool(error))))
        self.assertEqual(calls, [("install-aged", [name]) for name in ("brave-browser", "chatgpt", "claude")])
        # Reported one by one, as each finishes.
        self.assertEqual(reports, [("brave-browser", True), ("chatgpt", False), ("claude", False)])
        self.assertEqual(len(failures), 1)
        self.assertIn("brew_cask/brave-browser 2: Homebrew install-aged failed", failures[0])

    def test_delayed_finishes_the_run_then_fails_when_an_earlier_release_failed(self):
        observations, plans, _allowed = self.awscli_case()
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs", hold_file=base / "holds",
                             excluded_casks_file=base / "excluded", min_age_days=7, dry_run=False)
            names = ("awscli", "aws-c-mqtt", "aws-c-auth")
            args.state_file.write_text(json.dumps({
                "brew_formula": {name: {"installed": "0", "available": "1", "first_seen": "2026-05-01T00:00:00+00:00"}
                                 for name in names},
                "observations": observations}))
            updates = {"brew_formula": [{"name": name, "installed": "0", "available": "1"} for name in names]}
            observed = {kind: {name: {k: v for k, v in entry.items() if k != "first_seen"}
                               for name, entry in entries.items()} for kind, entries in observations.items()}
            def helper(mode, request):
                if request["items"][0]["name"] == "aws-c-mqtt":
                    raise RuntimeError("Homebrew install-aged failed (exit 1); no unguarded retry was attempted")
            with patch.object(self.mod, "brew_outdated", return_value=updates), \
                 patch.object(self.mod, "observe_artifacts", return_value=observed), \
                 patch.object(self.mod, "plan_earlier_releases", return_value=plans), \
                 patch.object(self.mod, "brew_helper", side_effect=helper), \
                 patch.object(self.mod, "prune_recipes"), \
                 patch.object(self.mod, "upgrade_brew") as upgrade, \
                 patch.object(self.mod, "command_scan") as scan, patch.object(sys, "stderr"):
                with self.assertRaisesRegex(RuntimeError, "earlier releases failed to install: brew_formula/aws-c-mqtt"):
                    self.mod.command_delayed(args, now=self.now)
            log = "".join(path.read_text() for path in args.log_dir.iterdir())
        upgrade.assert_called_once()
        scan.assert_called_once()
        self.assertIn("delayed failed to install earlier release brew_formula/aws-c-mqtt", log)
        self.assertIn("delayed installed earlier release brew_formula/awscli 2.42.1", log)
        self.assertIn("delayed upgraded 2 updates", log)

    def test_earlier_cask_needs_its_download_still_served(self):
        with patch.object(self.mod, "download_served", return_value=False):
            self.assertIn("no longer serves the download",
                          self.mod.earlier_cask_problem({}, self.cask_plan(auto_updates=False)))

    def test_earlier_cask_installs_after_earlier_formulae(self):
        observations, plans, allowed = self.awscli_case()
        items = {("brew_formula", "awscli"): plans["awscli"], ("brew_cask", "claude"): self.cask_plan()}
        eligible, earlier, guard, deferred = self.mod.select_updates(
            items, observations, allowed, plans, {}, lambda name: frozenset())
        self.assertEqual((eligible, deferred), ({}, []))
        self.assertEqual([(item["kind"], item["name"]) for item in earlier],
                         [("brew_formula", "aws-c-mqtt"), ("brew_formula", "awscli"), ("brew_cask", "claude")])
        self.assertEqual(guard["brew_cask"]["claude"]["artifact"], "c6")

    def test_installed_linkage_maps_libraries_to_their_linkers(self):
        output = ("==> Checking node linkage\nSystem libraries:\n  /usr/lib/libc++.1.dylib\n"
                  "Homebrew libraries:\n  /opt/homebrew/opt/simdjson/lib/libsimdjson.27.dylib (simdjson)\n"
                  "  /opt/homebrew/Cellar/lz4/1.10.0/lib/liblz4.1.dylib (lz4)\n"
                  "Dependencies with no linkage:\n  ca-certificates\n"
                  "==> Checking gtk+3 linkage\nHomebrew libraries:\n"
                  "  /opt/homebrew/lib/libgdk_pixbuf-2.0.0.dylib (gdk-pixbuf)\n"
                  "  /opt/homebrew/opt/lz4/lib/liblz4.1.dylib (lz4)\n"
                  "  /opt/homebrew/opt/x/lib/libx.dylib (someone/tap/x)\n")
        def fake_run(command, **kwargs):
            self.assertEqual(command, ["brew", "linkage", "--cached"])
            return subprocess.CompletedProcess(command, 0, output, "")
        self.assertEqual(load_module().installed_linkage(fake_run), {
            "simdjson": {"lib/libsimdjson.27.dylib": ["node"]},
            "lz4": {"lib/liblz4.1.dylib": ["gtk+3", "node"]},
            "gdk-pixbuf": {"lib/libgdk_pixbuf-2.0.0.dylib": ["gtk+3"]},
            "x": {"lib/libx.dylib": ["gtk+3"]}})
        failed = lambda command, **kwargs: subprocess.CompletedProcess(command, 1, "", "Error: boom")
        with self.assertRaisesRegex(RuntimeError, "brew linkage --cached failed"):
            load_module().installed_linkage(failed)

    def test_new_bottle_files_lists_paths_inside_the_keg(self):
        # libarchive's bottle is a rebuild, named .bottle.1.tar.gz.
        path = "/cache/abc--libarchive--3.8.11.arm64_golden_gate.bottle.1.tar.gz"
        def fake_run(command, **kwargs):
            if command[:2] == ["brew", "fetch"]:
                return subprocess.CompletedProcess(command, 0, "", "")
            if command[:2] == ["brew", "--cache"]:
                return subprocess.CompletedProcess(command, 0, path + "\n", "")
            self.assertEqual(command, ["tar", "-tzf", path])
            return subprocess.CompletedProcess(command, 0, "libarchive/3.8.11/\nlibarchive/3.8.11/lib/\n"
                                               "libarchive/3.8.11/lib/libarchive.13.dylib\n", "")
        self.assertEqual(load_module().new_bottle_files("libarchive", fake_run),
                         frozenset({"lib/", "lib/libarchive.13.dylib"}))
        source = lambda command, **kwargs: subprocess.CompletedProcess(
            command, 0, "/cache/abc--tool--1.0.tar.gz" if command[1] == "--cache" else "", "")
        with self.assertRaisesRegex(RuntimeError, "no bottle to list"):
            load_module().new_bottle_files("tool", source)

    def test_broken_linkage_names_formulae_with_missing_libraries(self):
        # Undeclared dependencies break nothing; `brew linkage --test' fails on them
        # since Homebrew eb096172cc (22 Nov 2026), which is why the plain report is read.
        output = ("==> Checking node linkage\nSystem libraries:\n  /usr/lib/libc++.1.dylib\n"
                  "==> Checking webp linkage\nUndeclared dependencies with linkage:\n  libtiff\n"
                  "==> Checking r linkage\nBroken dependencies:\n"
                  "  /opt/homebrew/opt/tcl-tk/lib/libtcl9.0.dylib (tcl-tk)\n"
                  "==> Checking foo linkage\nMissing libraries:\n  /opt/homebrew/lib/libfoo.dylib\n"
                  "==> Checking zstd linkage\n")
        def fake_run(command, **kwargs):
            self.assertEqual(command, ["brew", "linkage"])
            return subprocess.CompletedProcess(command, 0, output, "")
        self.assertEqual(self.mod.broken_linkage(fake_run), ["r", "foo"])
        clean = lambda command, **kwargs: subprocess.CompletedProcess(command, 0, "==> Checking zstd linkage\n", "")
        self.assertEqual(self.mod.broken_linkage(clean), [])

    def test_broken_linkage_raises_when_brew_fails(self):
        partial = "==> Checking r linkage\nBroken dependencies:\n  /opt/x/libtcl9.0.dylib (tcl-tk)\n"
        for code in (1, -9):
            failed = lambda command, **kwargs: subprocess.CompletedProcess(command, code, partial, "Error: boom")
            with self.assertRaisesRegex(RuntimeError, "brew linkage failed"):
                self.mod.broken_linkage(failed)

    def test_helper_disables_auto_update_and_cleans_private_request(self):
        recorded = []
        def fake_run(command, **kwargs):
            self.assertEqual(command[:3], ["brew", "personal-updates-helper", "upgrade"])
            request = pathlib.Path(command[3])
            self.assertEqual(request.stat().st_mode & 0o777, 0o600)
            self.assertEqual(json.loads(request.read_text()), {"allowed": {}, "upgrade_args": ["--formula", "tool"]})
            recorded.append(request)
            self.assertEqual(kwargs["env_overrides"]["HOMEBREW_NO_AUTO_UPDATE"], "1")
            self.assertEqual(kwargs["env_overrides"]["HOMEBREW_NO_ASK"], "1")
            return subprocess.CompletedProcess(command, 0, "{}", "")
        mod = load_module()
        with patch.object(mod, "run", side_effect=fake_run), patch.object(mod, "check_helper_link"), \
             patch.object(mod, "helper_link"):
            mod.brew_helper("upgrade", {"allowed": {}, "upgrade_args": ["--formula", "tool"]})
        self.assertFalse(recorded[0].exists())

    def test_helper_failure_reports_homebrew_output(self):
        failed = subprocess.CompletedProcess([], 1, "", "Error: bottle fetch failed")
        stderr = io.StringIO()
        mod = load_module()
        with patch.object(mod, "run", return_value=failed), patch.object(mod, "check_helper_link"), \
             patch.object(mod, "helper_link"), contextlib.redirect_stderr(stderr):
            with self.assertRaisesRegex(RuntimeError, "Homebrew upgrade failed"):
                mod.brew_helper("upgrade", {"allowed": {}, "upgrade_args": []})
        self.assertIn("Error: bottle fetch failed", stderr.getvalue())


class PersonalUpdatesBrewBoundaryTest(unittest.TestCase):
    """Run the real Ruby adapter against disposable installer implementations."""

    RUBY = "/opt/homebrew/Library/Homebrew/vendor/portable-ruby/current/bin/ruby"
    STUB = r'''
require "json"
class Item
  attr_accessor :version
  def initialize(name, version = "1.1", checksum = "a" * 64)
    @name, @version, @checksum = name, version, checksum
  end
  def full_name = @name
  def pkg_version = @version
  # VCS_SOURCE models a git-tag or svn-revision stable source: no download checksum.
  def stable = Struct.new(:checksum).new(ENV["VCS_SOURCE"] == "1" ? nil : @checksum)
  def head? = false
  def urls_hash = {"stable" => {"checksum" => stable.checksum}}
  def bottle_hash = {"files" => {"fixture" => {"sha256" => "b" * 64}}}
  def bottle_specification
    host = ENV["NO_BOTTLE"] == "1" ? nil : Struct.new(:checksum).new("b" * 64)
    collector = Object.new
    collector.define_singleton_method(:specification_for) { |_tag| host }
    Struct.new(:collector).new(collector)
  end
  # PENDING_DEP models a runtime dependency; DEP_INSTALLED marks it current.
  # HIDDEN_DEP models an outdated dependency ("deep") reachable only through a
  # dependency that is already current ("mid").
  def deps
    dep = Struct.new(:to_formula) do
      def test? = false
      def optional? = false
      def build? = false
      def name = to_formula.full_name
      # Mirrors Dependency#installed?: current, or at least the bottle's minimum.
      def satisfied?(minimum_version: nil, minimum_revision: nil)
        return true if to_formula.latest_version_installed?
        return false unless minimum_version
        Gem::Version.new(ENV.fetch("DEP_INSTALLED_VERSION", "1.0")) >= Gem::Version.new(minimum_version.to_s)
      end
    end
    if ENV["HIDDEN_DEP"] == "1"
      return [dep.new(Item.new("mid"))] if @name == "tool"
      return [dep.new(Item.new("deep", "3.0"))] if @name == "mid"
    end
    return [] unless ENV["PENDING_DEP"] == "1" && @name == "tool"
    [dep.new(Item.new("dep", "2.0")), dep.new(Item.new("build-only")).tap { |d| d.define_singleton_method(:build?) { true } }]
  end
  # Mirrors Dependency.expand: a pruned dependency is dropped with its subtree;
  # a skipped one is dropped but its own dependencies expanded; every other
  # dependency is kept and its own dependencies expanded.
  def recursive_dependencies(&block)
    deps.flat_map do |dep|
      action = block.call(self, dep)
      next [] if action == Dependable::PRUNE
      below = dep.to_formula.recursive_dependencies(&block)
      action == Dependable::SKIP ? below : below + [dep]
    end.uniq { |dep| dep.to_formula.full_name }
  end
  # BOTTLE_MIN is the version of "dep" recorded in the bottle's tab; NO_TAB
  # models a tab that cannot be fetched.
  def bottle
    tab = ENV["BOTTLE_MIN"] ? [{"full_name" => "dep", "version" => ENV["BOTTLE_MIN"], "revision" => 0}] : []
    Object.new.tap do |bottle|
      bottle.define_singleton_method(:fetch_tab) { |**_| raise IOError, "offline" if ENV["NO_TAB"] == "1" }
      bottle.define_singleton_method(:tab_attributes) { {"runtime_dependencies" => tab} }
    end
  end
  def latest_version_installed? = !%w[dep deep].include?(@name) || ENV["DEP_INSTALLED"] == "1"
  def sha256 = @checksum
  def url = "https://example.invalid/fixture"
  # Cask side. HOMEBREW_DECLINES models Homebrew judging the installed
  # application not older than the cask (Brave, 2026-11-29).
  def token = @name
  def installed? = true
  def depends_on = Struct.new(:formula, :cask).new([], [])
  def outdated_version(greedy: false) = ENV["HOMEBREW_DECLINES"] == "1" ? nil : "1.0"
  def installed_version
    marker = ENV["INSTALLED_MARKER"]
    marker && File.exist?(marker) ? File.read(marker) : "1.0"
  end
end
module Dependable
  PRUNE = :prune
  SKIP = :skip
end
Version = Gem::Version
# Homebrew's VERSION_REVISION form, comparable like Homebrew's PkgVersion.
class PkgVersion
  include Comparable
  attr_reader :version, :revision
  def initialize(version, revision) = (@version, @revision = Gem::Version.new(version.to_s), revision)
  def self.parse(text) = new(*text.split("_").then { |v, r| [v, r.to_i] })
  def <=>(other) = [version, revision] <=> [other.version, other.revision]
  def to_s = revision.positive? ? "#{version}_#{revision}" : version.to_s
end
module Utils
  module Bottles
    def self.tag = "fixture"
  end
end
module Formulary
  def self.factory(name) = Item.new(name)
end
class FormulaInstaller
  attr_reader :formula
  def initialize(formula, **_kwargs) = @formula = formula
  def pour_bottle? = ENV["SOURCE_BUILD"] != "1"
  def install
    if ENV["NEW_DEPENDENCY"] == "1"
      FormulaInstaller.new(Item.new("new-dependency", "9.0")).install
    end
    File.write(ENV.fetch("INSTALLED_MARKER"), formula.pkg_version)
  end
  def build = File.write(ENV.fetch("INSTALLED_MARKER"), "source")
end
module Cask
  class Installer
    attr_reader :cask
    def initialize(cask) = @cask = cask
    def fetch; end
    def install_artifacts(**_kwargs)
      raise "synthetic installation failure" if ENV["FAIL_NEW_CASK"] == "1" && cask.version == "1.1"
      File.write(ENV.fetch("INSTALLED_MARKER"), cask.version)
    end
    def revert_upgrade(**_kwargs)
      if ENV["UNRELATED_ROLLBACK"] == "1"
        Installer.new(Item.new("tool", "0.9")).install_artifacts
      elsif ENV["REPLACED_PREDECESSOR"] == "1"
        Installer.new(Item.new("tool", "1.0")).install_artifacts
      else
        install_artifacts
      end
    end
  end
  module CaskLoader
    def self.load(name) = Item.new(name, ENV.fetch("CANDIDATE_VERSION", "1.1"), ENV.fetch("CHECKSUM", "a" * 64))
  end
  class Upgrade
    # Mirrors Cask::Upgrade.upgrade_casks!: a declined cask is a warning and false.
    def self.upgrade_casks!(cask, **_kwargs)
      unless cask.outdated_version(greedy: true)
        warn "Warning: Not upgrading #{cask.token}, no newer app version was detected"
        return false
      end
      upgrade_cask(Item.new(cask.token, "1.0"), cask)
      true
    end
    def self.upgrade_cask(old_cask, new_cask, **_kwargs)
      File.write(ENV.fetch("UNINSTALLED_MARKER"), old_cask.version)
      begin
        Installer.new(new_cask).install_artifacts
      rescue
        Installer.new(old_cask).revert_upgrade(predecessor: new_cask)
        raise
      end
    end
  end
end
module Homebrew
  def self.failed? = false
  module CLI
    class Args; end
  end
  module Cmd
    class UpgradeCmd
      def initialize(args) = @args = args
      def run
        item = Item.new("tool", ENV.fetch("CANDIDATE_VERSION", "1.1"), ENV.fetch("CHECKSUM", "a" * 64))
        if @args.include?("--cask")
          Cask::Upgrade.upgrade_casks!(item)
        else
          installer = FormulaInstaller.new(item)
          item.version = ENV["AFTER_SELECTION_VERSION"] if ENV["AFTER_SELECTION_VERSION"]
          ENV["BUILD_FALLBACK"] == "1" ? installer.build : installer.install
        end
      end
    end
  end
end
'''

    def run_boundary(self, kind="brew_formula", **scenario):
        if not pathlib.Path(self.RUBY).exists():
            self.skipTest("Homebrew's Ruby runtime is not available")
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            (base / "cmd").mkdir()
            (base / "cask").mkdir()
            (base / "cmd" / "upgrade.rb").write_text(self.STUB)
            (base / "formulary.rb").write_text("")
            (base / "cask" / "cask_loader.rb").write_text("")
            source_checksum = None if scenario.get("VCS_SOURCE") == "1" else "a" * 64
            artifact = ["1.1", {"stable": {"checksum": source_checksum}},
                        {"files": {"fixture": {"sha256": "b" * 64}}}] if kind == "brew_formula" else \
                       ["1.1", "a" * 64, "https://example.invalid/fixture"]
            digest = hashlib.sha256(json.dumps(artifact, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
            policy = base / "policy.json"
            policy.write_text(json.dumps({
                "allowed": {kind: {"tool": {"available": "1.1", "artifact": digest}}},
                "upgrade_args": ["--formula" if kind == "brew_formula" else "--cask", "tool"]}))
            installed, uninstalled = base / "installed", base / "uninstalled"
            env = {"PATH": "/usr/bin:/bin", "INSTALLED_MARKER": str(installed),
                   "UNINSTALLED_MARKER": str(uninstalled), **scenario}
            result = subprocess.run([self.RUBY, "-I", str(base), str(ROOT / "bin" / "personal-updates-brew.rb"),
                                     "upgrade", str(policy)],
                                    env=env, capture_output=True, text=True, timeout=20)
            return result, installed.read_text() if installed.exists() else None, uninstalled.exists()

    # The earlier cask comes from homebrew-cask's git history; here it is a fixture.
    AGED_WRAPPER = r'''
load ARGV.shift
module PersonalUpdatePolicy
  def self.core_cask_path(token) = token
  def self.cask_at(token, _path, _commit) = Item.new(token, "1.1")
end
PersonalUpdatePolicy.main(ARGV[0], JSON.parse(File.read(ARGV[1])))
'''

    def run_helper(self, mode, request, **scenario):
        """Run MODE of the adapter on REQUEST against the stand-in Homebrew; its result and the installed version."""
        if not pathlib.Path(self.RUBY).exists():
            self.skipTest("Homebrew's Ruby runtime is not available")
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            (base / "cmd").mkdir()
            (base / "cask").mkdir()
            (base / "cmd" / "upgrade.rb").write_text(self.STUB)
            (base / "formulary.rb").write_text("")
            (base / "cask" / "cask_loader.rb").write_text("")
            (base / "wrapper.rb").write_text(self.AGED_WRAPPER)
            (base / "request.json").write_text(json.dumps(request))
            installed = base / "installed"
            env = {"PATH": "/usr/bin:/bin", "INSTALLED_MARKER": str(installed),
                   "UNINSTALLED_MARKER": str(base / "uninstalled"), **scenario}
            result = subprocess.run([self.RUBY, "-I", str(base), str(base / "wrapper.rb"),
                                     str(ROOT / "bin" / "personal-updates-brew.rb"), mode, str(base / "request.json")],
                                    env=env, capture_output=True, text=True, timeout=20)
            return result, installed.read_text() if installed.exists() else None

    def aged_cask_request(self):
        artifact = ["1.1", "a" * 64, "https://example.invalid/fixture"]
        digest = hashlib.sha256(json.dumps(artifact, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
        return {"allowed": {"brew_cask": {"tool": {"available": "1.1", "artifact": digest}}}, "recipe_dir": "/nonexistent",
                "items": [{"kind": "brew_cask", "name": "tool", "commit": "k1"}]}

    def test_install_aged_installs_the_planned_cask(self):
        result, installed = self.run_helper("install-aged", self.aged_cask_request())
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(installed, "1.1")

    def test_install_aged_fails_when_homebrew_declines_a_planned_cask(self):
        # The plan defers a cask Homebrew says it would decline, so a refusal
        # here is one the plan did not predict and must stay a failure.
        result, installed = self.run_helper("install-aged", self.aged_cask_request(), HOMEBREW_DECLINES="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("no newer app version was detected", result.stderr)
        self.assertIn("Homebrew did not upgrade tool to 1.1", result.stderr)
        self.assertIsNone(installed)

    def test_upgrade_fails_when_homebrew_declines_the_cask_with_only_a_warning(self):
        # `brew upgrade --cask NAME' exits 0 after "Not upgrading"; the lane
        # then logged an upgrade that had not happened.
        result, installed, uninstalled = self.run_boundary("brew_cask", HOMEBREW_DECLINES="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Homebrew did not upgrade tool to 1.1", result.stderr)
        self.assertIsNone(installed)
        self.assertFalse(uninstalled)

    def test_observe_records_whether_homebrew_would_upgrade_an_installed_cask(self):
        request = {"brew_formula": [], "brew_cask": [{"name": "tool"}]}
        for scenario, expected in (({}, True), ({"HOMEBREW_DECLINES": "1"}, False)):
            with self.subTest(scenario=scenario):
                result, _ = self.run_helper("observe", request, **scenario)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIs(json.loads(result.stdout)["brew_cask"]["tool"]["homebrew_outdated"], expected)

    def run_observe(self, whole=False, **scenario):
        if not pathlib.Path(self.RUBY).exists():
            self.skipTest("Homebrew's Ruby runtime is not available")
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            (base / "cmd").mkdir()
            (base / "cask").mkdir()
            (base / "cmd" / "upgrade.rb").write_text(self.STUB)
            (base / "formulary.rb").write_text("")
            (base / "cask" / "cask_loader.rb").write_text("")
            request = base / "request.json"
            request.write_text(json.dumps({"brew_formula": [{"name": "tool"}], "brew_cask": []}))
            result = subprocess.run([self.RUBY, "-I", str(base), str(ROOT / "bin" / "personal-updates-brew.rb"),
                                     "observe", str(request)], env={"PATH": "/usr/bin:/bin", **scenario},
                                    capture_output=True, text=True, timeout=20)
            self.assertEqual(result.returncode, 0, result.stderr)
            formulae = json.loads(result.stdout)["brew_formula"]
            return formulae if whole else formulae["tool"]

    def test_installs_exact_qualified_formula(self):
        result, installed, _ = self.run_boundary()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(installed, "1.1")

    def test_installs_exact_qualified_cask(self):
        result, installed, _ = self.run_boundary("brew_cask")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(installed, "1.1")

    def test_formula_change_after_python_check_is_rejected(self):
        result, installed, _ = self.run_boundary(CANDIDATE_VERSION="2.0")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("not age-qualified", result.stderr)
        self.assertIsNone(installed)

    def test_formula_change_after_installer_selection_is_rejected(self):
        result, installed, _ = self.run_boundary(AFTER_SELECTION_VERSION="2.0")
        self.assertNotEqual(result.returncode, 0)
        self.assertIsNone(installed)

    def test_changed_cask_is_rejected_before_old_cask_uninstall(self):
        result, installed, uninstalled = self.run_boundary("brew_cask", CANDIDATE_VERSION="2.0")
        self.assertNotEqual(result.returncode, 0)
        self.assertIsNone(installed)
        self.assertFalse(uninstalled)

    def test_same_version_changed_artifact_is_rejected(self):
        result, installed, _ = self.run_boundary(CHECKSUM="c" * 64)
        self.assertNotEqual(result.returncode, 0)
        self.assertIsNone(installed)

    def test_unobserved_dependency_is_rejected(self):
        result, installed, _ = self.run_boundary(NEW_DEPENDENCY="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("new-dependency", result.stderr)
        self.assertIsNone(installed)

    def test_source_build_and_bottle_fallback_are_rejected(self):
        for scenario in ({"SOURCE_BUILD": "1"}, {"BUILD_FALLBACK": "1"}):
            with self.subTest(scenario=scenario):
                result, installed, _ = self.run_boundary(**scenario)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("Delayed update refused", result.stderr)
                self.assertIsNone(installed)

    def test_vcs_sourced_bottled_formula_is_identified_by_host_bottle(self):
        # Regression: aom, netpbm, bun, flyctl and glab pin a git tag or svn
        # revision, so their stable source has no checksum. They were reported
        # as unchecked forever, and every dependent upgrade was refused daily.
        observed = self.run_observe(VCS_SOURCE="1")
        self.assertRegex(observed["artifact"] or "", r"^[0-9a-f]{64}$")
        result, installed, _ = self.run_boundary(VCS_SOURCE="1")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(installed, "1.1")

    def test_vcs_sourced_formula_without_host_bottle_stays_unchecked(self):
        observed = self.run_observe(VCS_SOURCE="1", NO_BOTTLE="1")
        self.assertIsNone(observed["artifact"])
        result, installed, _ = self.run_boundary(VCS_SOURCE="1", NO_BOTTLE="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("not age-qualified", result.stderr)
        self.assertIsNone(installed)

    def test_observe_records_dependencies_homebrew_would_install(self):
        formulae = self.run_observe(whole=True, PENDING_DEP="1")
        self.assertEqual(formulae["tool"]["pending_deps"], ["brew_formula/dep"])
        self.assertRegex(formulae["dep"]["artifact"] or "", r"^[0-9a-f]{64}$")
        self.assertNotIn("build-only", formulae)
        self.assertEqual(self.run_observe(PENDING_DEP="1", DEP_INSTALLED="1")["pending_deps"], [])

    def test_observe_records_outdated_dependencies_below_current_ones(self):
        # Regression: qt3d was selected while xz, reachable only through the
        # already-current zstd, was still waiting. Homebrew expands through a
        # current dependency, so the guard refused xz and the job exited 1.
        formulae = self.run_observe(whole=True, HIDDEN_DEP="1")
        self.assertEqual(formulae["tool"]["pending_deps"], ["brew_formula/deep"])
        self.assertRegex(formulae["deep"]["artifact"] or "", r"^[0-9a-f]{64}$")

    def test_observe_omits_dependencies_the_bottle_minimum_already_satisfies(self):
        # Regression (2026-11): gtk+3 waited 33 days because every outdated
        # dependency counted as upgraded with it, and one of seven always had
        # a fresh release. Homebrew upgrades a dependency only when the
        # installed version is below the one recorded in the bottle's tab.
        self.assertEqual(self.run_observe(PENDING_DEP="1", BOTTLE_MIN="1.0")["pending_deps"], [])
        self.assertEqual(self.run_observe(PENDING_DEP="1", BOTTLE_MIN="2.0")["pending_deps"],
                         ["brew_formula/dep"])

    def test_observe_counts_every_outdated_dependency_without_a_bottle_tab(self):
        observed = self.run_observe(PENDING_DEP="1", BOTTLE_MIN="1.0", NO_TAB="1")
        self.assertEqual(observed["pending_deps"], ["brew_formula/dep"])

    def test_checksum_free_cask_is_rejected(self):
        result, installed, uninstalled = self.run_boundary("brew_cask", CHECKSUM="no_check")
        self.assertNotEqual(result.returncode, 0)
        self.assertIsNone(installed)
        self.assertFalse(uninstalled)

    def test_failed_cask_upgrade_restores_exact_recorded_predecessor(self):
        result, installed, uninstalled = self.run_boundary("brew_cask", FAIL_NEW_CASK="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("synthetic installation failure", result.stderr)
        self.assertTrue(uninstalled)
        self.assertEqual(installed, "1.0")

    def test_rollback_cannot_install_unrelated_old_version(self):
        result, installed, uninstalled = self.run_boundary("brew_cask", FAIL_NEW_CASK="1", UNRELATED_ROLLBACK="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("not age-qualified", result.stderr)
        self.assertTrue(uninstalled)
        self.assertIsNone(installed)

    def test_rollback_requires_recorded_instance_not_matching_version(self):
        result, installed, _ = self.run_boundary("brew_cask", FAIL_NEW_CASK="1", REPLACED_PREDECESSOR="1")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("not age-qualified", result.stderr)
        self.assertIsNone(installed)


class PersonalUpdatesLuluTest(unittest.TestCase):
    """Upgrades that would strand a LuLu rule are held back and reported."""

    def setUp(self):
        self.mod = load_module()
        isolate_from_installed_kegs(self.mod)
        self.now = datetime(2026, 6, 15, tzinfo=timezone.utc)

    def test_delayed_holds_package_lulu_would_not_cover(self):
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs",
                             hold_file=base / "holds", excluded_casks_file=base / "excluded",
                             min_age_days=7, dry_run=True)
            observation = {"name": "git", "available": "1.1", "artifact": "checksum-id",
                           "first_seen": "2026-05-01T00:00:00+00:00"}
            args.state_file.write_text(json.dumps({"brew_formula": {"git": {
                "installed": "1.0", "available": "1.1", "first_seen": observation["first_seen"]}},
                "observations": {"brew_formula": {"git": observation}}}))
            current = {"brew_formula": [{"name": "git", "installed": "1.0", "available": "1.1"}]}
            output = io.StringIO()
            with patch.object(self.mod, "brew_outdated", return_value=current), \
                 patch.object(self.mod, "observe_artifacts", return_value={"brew_formula": {"git": observation}}), \
                 contextlib.redirect_stdout(output):
                self.mod.command_delayed(args, now=self.now, lulu_held={"git"})
            result = json.loads(output.getvalue())
        self.assertEqual(result["eligible"], {})
        self.assertIn("brew_formula/git: its LuLu allow rule would not cover the new version",
                      result["deferred"])

    def fast_args(self, base, dry_run=False):
        (base / "fast-brew.txt").write_text("yt-dlp\n")
        return Namespace(log_dir=base / "logs", fast_brew_file=base / "fast-brew.txt",
                         state_file=base / "state.json", hold_file=base / "holds",
                         excluded_casks_file=base / "excluded", min_age_days=7, dry_run=dry_run)

    def run_fast_brew(self, observed, lulu_held=frozenset(), state=None):
        updates = {"brew_formula": [{"name": "yt-dlp", "installed": "0", "available": "1"}],
                   "brew_cask": [{"name": "codex", "installed": "0", "available": "1"}]}
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = self.fast_args(base)
            if state:
                args.state_file.write_text(json.dumps(state))
            with patch.object(self.mod, "brew_outdated", return_value=updates), \
                 patch.object(self.mod, "observe_artifacts", return_value=observed), \
                 patch.object(self.mod, "upgrade_brew") as upgrade, patch.object(sys, "stderr"):
                self.mod.command_fast_brew(args, now=self.now, lulu_held=lulu_held)
            log = "".join(path.read_text() for path in args.log_dir.iterdir())
        return upgrade, log

    def test_fast_brew_skips_held_package(self):
        observed = {"brew_formula": {"yt-dlp": {"name": "yt-dlp", "available": "1", "artifact": "y"}},
                    "brew_cask": {"codex": {"name": "codex", "available": "1", "artifact": "c"}}}
        upgrade, _log = self.run_fast_brew(observed, lulu_held={"codex"})
        self.assertEqual(upgrade.call_args[0][0], {"brew_formula": ["yt-dlp"]})

    def test_fast_brew_exempts_only_the_package_not_what_it_brings(self):
        # Regression (2026-11-28): upgrading yt-dlp by name installed
        # curl-impersonate half a day after its release, unaged.
        aged = "2026-05-01T00:00:00+00:00"
        observed = {"brew_formula": {
            "yt-dlp": {"name": "yt-dlp", "available": "1", "artifact": "y",
                       "pending_deps": ["brew_formula/curl-impersonate", "brew_formula/lz4"]},
            "curl-impersonate": {"name": "curl-impersonate", "available": "1", "artifact": "ci", "pending_deps": []},
            "lz4": {"name": "lz4", "available": "1", "artifact": "l", "pending_deps": []}}, "brew_cask": {}}
        aged_lz4 = {"observations": {"brew_formula": {"lz4": {**observed["brew_formula"]["lz4"], "first_seen": aged}}}}
        upgrade, log = self.run_fast_brew(observed, lulu_held={"codex"}, state=aged_lz4)
        upgrade.assert_not_called()
        self.assertIn("fast brew deferred brew_formula/yt-dlp: dependencies brew_formula/curl-impersonate "
                      "are unchecked or have not completed the waiting period", log)
        aged_both = {"observations": {"brew_formula": {
            name: {**observed["brew_formula"][name], "first_seen": aged} for name in ("lz4", "curl-impersonate")}}}
        upgrade, log = self.run_fast_brew(observed, lulu_held={"codex"}, state=aged_both)
        eligible, allowed = upgrade.call_args[0]
        self.assertEqual(eligible, {"brew_formula": ["yt-dlp"]})
        # The fresh yt-dlp release itself is allowed; the guard checks the rest.
        self.assertEqual(sorted(allowed["brew_formula"]), ["curl-impersonate", "lz4", "yt-dlp"])
        self.assertIn("fast brew upgraded yt-dlp", log)

    def test_uncovered_packages_are_read_from_the_check(self):
        check = subprocess.CompletedProcess([], 1, stdout="/opt/homebrew/Cellar/git\n"
                                            "/opt/homebrew/Caskroom/codex\n"
                                            "/Users/x/.local/share/claude/versions\n", stderr="")
        with patch.object(self.mod.subprocess, "run", return_value=check):
            self.assertEqual(self.mod.lulu_uncovered_packages(), {"git", "codex"})

    def test_failed_check_is_an_error_not_an_empty_hold(self):
        check = subprocess.CompletedProcess([], 2, stdout="", stderr="no rules file")
        with patch.object(self.mod.subprocess, "run", return_value=check):
            with self.assertRaisesRegex(RuntimeError, "no rules file"):
                self.mod.lulu_uncovered_packages()

    def run_main(self, command, held, broken=()):
        with tempfile.TemporaryDirectory() as directory:
            argv = ["--log-dir", directory, command]
            with patch.object(self.mod, "lulu_uncovered_packages", return_value=held), \
                 patch.object(self.mod, "broken_linkage", return_value=list(broken)), \
                 patch.object(self.mod, "command_delayed") as delayed, \
                 patch.object(self.mod, "command_fast_brew") as fast_brew, \
                 patch.object(self.mod, "whatsmeow_lane", return_value={"status": "current", "current": "v1"}), \
                 patch.object(self.mod, "send_report") as alert, \
                 patch.object(self.mod, "send_heartbeat") as heartbeat, \
                 contextlib.redirect_stdout(io.StringIO()):
                status = self.mod.main(argv)
        return status, delayed, fast_brew, alert, heartbeat

    def test_delayed_alerts_on_held_packages_then_reports_liveness(self):
        status, delayed, _fast, alert, heartbeat = self.run_main("delayed", {"git"})
        self.assertEqual(status, 0)
        self.assertEqual(delayed.call_args.kwargs["lulu_held"], {"git"})
        self.assertIn("git", alert.call_args.args[0])
        self.assertIn("lulu-directory-rules add", alert.call_args.args[0])
        heartbeat.assert_called_once_with()

    def test_fast_brew_holds_without_a_second_daily_alert(self):
        status, _delayed, fast_brew, alert, heartbeat = self.run_main("fast-brew", {"codex"})
        self.assertEqual(status, 0)
        self.assertEqual(fast_brew.call_args.kwargs["lulu_held"], {"codex"})
        alert.assert_not_called()
        heartbeat.assert_called_once_with()

    def test_delayed_alerts_on_broken_linkage_then_reports_liveness(self):
        status, _delayed, _fast, alert, heartbeat = self.run_main("delayed", set(), ["node"])
        self.assertEqual(status, 0)
        self.assertIn("node", alert.call_args.args[0])
        self.assertIn("brew linkage FORMULA", alert.call_args.args[0])
        heartbeat.assert_called_once_with()

    def test_covered_run_sends_no_alert(self):
        _status, _delayed, _fast, alert, heartbeat = self.run_main("delayed", set())
        alert.assert_not_called()
        heartbeat.assert_called_once_with()


OLD = "v0.0.0-20261017175727-b2b1e71d45e2"
NEW = "v0.0.0-20261101120000-aaaaaaaaaaaa"
NEWER = "v0.0.0-20261116172437-19d61352436f"
GO_MOD = "module example.com/fake\n\ngo 1.27.2\n\nrequire go.mau.fi/whatsmeow {version}\n"


class PersonalUpdatesWhatsmeowTest(unittest.TestCase):
    """The whatsmeow lane, against a throwaway git repository standing in for wa-archive."""

    def setUp(self):
        self.mod = load_module()
        self.now = datetime(2026, 11, 19, 5, 0, tzinfo=timezone.utc)
        self.directory = tempfile.TemporaryDirectory()
        self.base = pathlib.Path(self.directory.name)
        self.repo = self.base / "wa-archive"
        self.repo.mkdir()
        hooks = self.base / "no-hooks"
        hooks.mkdir()
        (self.repo / "go.mod").write_text(GO_MOD.format(version=OLD))
        (self.repo / "go.sum").write_text(f"go.mau.fi/whatsmeow {OLD} h1:old=\n")
        (self.repo / "install.sh").write_text(
            '#!/bin/sh\necho ran >> "$(dirname "$0")/../install-ran"\nexit "${FAKE_INSTALL_STATUS:-0}"\n')
        (self.repo / "install.sh").chmod(0o755)
        for command in (["init", "-q", "-b", "master"], ["config", "core.hooksPath", str(hooks)],
                        ["config", "commit.gpgsign", "false"], ["config", "user.name", "Test"],
                        ["config", "user.email", "test@example.com"], ["add", "."],
                        ["commit", "-q", "-m", "init"]):
            subprocess.run(["git", *command], cwd=self.repo, check=True, capture_output=True)
        self.state_file = self.base / "whatsmeow.json"
        self.times = {OLD: "2026-10-17T17:57:27Z", NEW: "2026-11-01T12:00:00Z",
                      NEWER: "2026-11-16T17:24:37Z", "main": "2026-11-16T17:24:37Z"}
        self.module_times = {}
        self.go_test_fails = False
        self.calls = []

    def tearDown(self):
        self.directory.cleanup()

    def args(self, dry_run=False):
        return Namespace(wa_archive=self.repo, whatsmeow_state_file=self.state_file,
                         log_dir=self.base / "logs", min_age_days=7, dry_run=dry_run)

    def fake_module_info(self, queries):
        infos = []
        for query in queries:
            path, version = query.split("@", 1)
            if path == self.mod.WHATSMEOW:
                resolved = NEWER if version == "main" else version
                infos.append({"Path": path, "Version": resolved, "Time": self.times[version]})
            elif query in self.module_times:
                infos.append({"Path": path, "Version": version, "Time": self.module_times[query]})
            else:
                infos.append({"Path": path, "Version": version, "Error": {"Err": "404 Not Found"}})
        return infos

    def resolution(self, version, extra_sum=""):
        before = {"Go": "1.27.2", "Require": [{"Path": self.mod.WHATSMEOW, "Version": OLD}]}
        after = {"Go": "1.27.2", "Require": [{"Path": self.mod.WHATSMEOW, "Version": version}]}
        go_sum = f"go.mau.fi/whatsmeow {version} h1:new=\n{extra_sum}"
        return {"before_mod": before, "after_mod": after,
                "before_sum": (self.repo / "go.sum").read_text(), "after_sum": go_sum,
                "go_mod": GO_MOD.format(version=version).encode(), "go_sum": go_sum.encode(),
                "goos": "darwin", "goarch": "arm64"}

    def fake_run_step(self, real):
        def run_step(step, command, cwd, **kwargs):
            self.calls.append(step)
            if command[:2] == ["go", "test"]:
                if self.go_test_fails:
                    raise self.mod.WhatsmeowStepError("go test ./... failed (exit 1): FAIL")
                return b""
            return real(step, command, cwd, **kwargs)
        return run_step

    def write_state(self, first_seen):
        self.state_file.write_text(json.dumps({"current": OLD, "candidates": {
            NEW: {"commit_time": "2026-11-01T12:00:00+00:00", "first_seen": first_seen}}}))

    def run_lane(self, resolution=None, dry_run=False, waive_age=False, install_status="0"):
        alerts = []
        with patch.object(self.mod, "go_module_info", side_effect=self.fake_module_info), \
             patch.object(self.mod, "resolve_whatsmeow_update",
                          side_effect=lambda repo, version: resolution or self.resolution(version)), \
             patch.object(self.mod, "run_step", side_effect=self.fake_run_step(self.mod.run_step)), \
             patch.object(self.mod, "now_utc", return_value=self.now), \
             patch.object(self.mod, "send_report", side_effect=alerts.append), \
             patch.dict("os.environ", {"FAKE_INSTALL_STATUS": install_status}), \
             contextlib.redirect_stdout(io.StringIO()) as out, contextlib.redirect_stderr(io.StringIO()):
            report = self.mod.run_whatsmeow_lane(self.args(dry_run), waive_age=waive_age)
        return report, alerts, out.getvalue()

    def git(self, *args):
        return subprocess.run(["git", *args], cwd=self.repo, check=True, capture_output=True,
                              text=True).stdout

    def assert_untouched(self):
        self.assertEqual(self.git("status", "--porcelain"), "")
        self.assertEqual(self.git("log", "--format=%s"), "init\n")

    def test_scan_records_new_head_and_keeps_its_first_sighting(self):
        earlier = datetime(2026, 11, 17, tzinfo=timezone.utc)
        with patch.object(self.mod, "go_module_info", side_effect=self.fake_module_info), \
             contextlib.redirect_stdout(io.StringIO()):
            self.mod.command_whatsmeow_scan(self.args(), now=earlier)
            self.mod.command_whatsmeow_scan(self.args(), now=self.now)
        state = json.loads(self.state_file.read_text())
        self.assertEqual(state["current"], OLD)
        self.assertEqual(state["candidates"], {NEWER: {"commit_time": "2026-11-16T17:24:37+00:00",
                                                       "first_seen": earlier.isoformat()}})

    def test_merge_drops_commits_not_newer_than_go_mod(self):
        current = datetime(2026, 11, 2, tzinfo=timezone.utc)
        candidates = {NEW: {"commit_time": "2026-11-01T12:00:00+00:00", "first_seen": "x"}}
        head = {"Version": NEWER, "Time": "2026-11-16T17:24:37Z"}
        merged = self.mod.merge_whatsmeow_candidates(candidates, head, current, self.now)
        self.assertEqual(list(merged), [NEWER])

    def test_selection_takes_newest_commit_whose_commit_and_sighting_have_aged(self):
        current = datetime(2026, 10, 17, tzinfo=timezone.utc)
        candidates = {
            NEW: {"commit_time": "2026-11-01T12:00:00+00:00", "first_seen": "2026-11-02T00:00:00+00:00"},
            "v0.0.0-20261105000000-bbbbbbbbbbbb": {"commit_time": "2026-11-05T00:00:00+00:00",
                                                   "first_seen": "2026-11-15T00:00:00+00:00"},
            NEWER: {"commit_time": "2026-11-16T17:24:37+00:00", "first_seen": "2026-11-17T00:00:00+00:00"},
        }
        self.assertEqual(self.mod.select_whatsmeow_candidate(candidates, current, 7, self.now), NEW)
        self.assertIsNone(self.mod.select_whatsmeow_candidate(
            candidates, datetime(2026, 11, 2, tzinfo=timezone.utc), 7, self.now))

    def test_changed_versions_include_code_new_to_go_sum(self):
        before_sum = "golang.org/x/net v0.61.0/go.mod h1:a=\ngolang.org/x/text v0.43.0 h1:b=\n"
        after_sum = ("golang.org/x/net v0.61.0 h1:c=\ngolang.org/x/net v0.61.0/go.mod h1:a=\n"
                     "golang.org/x/text v0.43.0 h1:b=\ngolang.org/x/sys v0.50.0/go.mod h1:d=\n")
        before = {"Require": [{"Path": "go.mau.fi/whatsmeow", "Version": OLD}]}
        after = {"Require": [{"Path": "go.mau.fi/whatsmeow", "Version": NEW}]}
        self.assertEqual(self.mod.changed_module_versions(before, after, before_sum, after_sum),
                         [("go.mau.fi/whatsmeow", NEW), ("golang.org/x/net", "v0.61.0"),
                          ("golang.org/x/sys", "v0.50.0")])

    def test_go_and_toolchain_line_changes_are_aged_as_toolchain_modules(self):
        changes = self.mod.toolchain_changes({"Go": "1.27.2"},
                                             {"Go": "1.27.4", "Toolchain": {"Name": "go1.27.4"}},
                                             "darwin", "arm64")
        self.assertEqual(changes, [
            ("go line 1.27.4", "golang.org/toolchain@v0.0.1-go1.27.4.darwin-arm64"),
            ("toolchain line go1.27.4", "golang.org/toolchain@v0.0.1-go1.27.4.darwin-arm64")])

    def test_go_list_json_stream_is_split_into_objects(self):
        self.assertEqual(self.mod.decode_json_stream('{\n "a": 1\n}\n{\n "b": {"c": 2}\n}\n'),
                         [{"a": 1}, {"b": {"c": 2}}])

    def test_aged_update_is_tested_deployed_and_committed(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        report, alerts, _out = self.run_lane()
        self.assertEqual(report["status"], "updated", report)
        self.assertEqual(report["candidate"], NEW)
        self.assertEqual(alerts, [])
        self.assertLess(self.calls.index("go test ./..."), self.calls.index("install.sh"))
        self.assertTrue((self.base / "install-ran").exists())
        self.assertEqual(self.git("status", "--porcelain"), "")
        self.assertEqual(self.git("log", "-1", "--format=%s"), f"Update whatsmeow to {NEW}\n")
        self.assertIn(NEW, (self.repo / "go.mod").read_text())

    def test_failed_install_restores_go_files_and_alerts(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        report, alerts, _out = self.run_lane(install_status="1")
        self.assertEqual(report["status"], "failed")
        self.assertIn("install.sh failed", report["error"])
        self.assertTrue((self.base / "install-ran").exists())
        self.assert_untouched()
        self.assertEqual(len(alerts), 1)
        self.assertIn(NEW, alerts[0])
        self.assertIn("personal-updates whatsmeow", alerts[0])

    def test_failed_tests_stop_before_install(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        self.go_test_fails = True
        report, alerts, _out = self.run_lane()
        self.assertEqual(report["status"], "failed")
        self.assertNotIn("install.sh", self.calls)
        self.assert_untouched()
        self.assertEqual(len(alerts), 1)

    def test_unaged_dependency_defers_and_names_it(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        self.module_times = {"go.mau.fi/util@v0.12.0": "2026-11-18T00:00:00Z",
                             "golang.org/x/text@v0.44.0": "2026-10-01T00:00:00Z"}
        resolution = self.resolution(NEW, "go.mau.fi/util v0.12.0 h1:u=\ngolang.org/x/text v0.44.0 h1:t=\n"
                                          "golang.org/x/sys v0.50.0 h1:s=\n")
        report, alerts, _out = self.run_lane(resolution)
        self.assertEqual(report["status"], "deferred")
        self.assertEqual(len(report["deferred"]), 2)
        self.assertIn("go.mau.fi/util@v0.12.0 (published 2026-11-18", report["deferred"][0])
        self.assertIn("golang.org/x/sys@v0.50.0 (unchecked: 404 Not Found)", report["deferred"][1])
        self.assertEqual(alerts, [])
        self.assertNotIn("install.sh", self.calls)
        self.assert_untouched()

    def test_unaged_candidate_waits(self):
        self.write_state("2026-11-15T00:00:00+00:00")
        report, alerts, _out = self.run_lane()
        self.assertEqual(report["status"], "waiting")
        self.assertEqual(report["waiting"], [NEW])
        self.assertEqual(alerts, [])
        self.assert_untouched()

    def test_dry_run_reports_without_changing_anything(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        state_before = self.state_file.read_text()
        report, alerts, out = self.run_lane(dry_run=True)
        self.assertEqual(report["status"], "eligible")
        self.assertEqual(json.loads(out)["whatsmeow"]["candidate"], NEW)
        self.assertEqual(alerts, [])
        self.assertFalse((self.base / "install-ran").exists())
        self.assertNotIn("commit signing check", self.calls)
        self.assertEqual(self.state_file.read_text(), state_before)
        self.assertFalse((self.base / "logs").exists())
        self.assert_untouched()

    def test_uncommitted_changes_defer_the_update(self):
        self.write_state("2026-11-02T00:00:00+00:00")
        (self.repo / "main.go").write_text("package main\n")
        report, alerts, _out = self.run_lane()
        self.assertEqual(report["status"], "deferred")
        self.assertIn("uncommitted changes", report["deferred"][0])
        self.assertNotIn("install.sh", self.calls)
        self.assertEqual(alerts, [])

    def test_waived_age_takes_main_now_but_still_ages_other_dependencies(self):
        report, _alerts, _out = self.run_lane(waive_age=True)
        self.assertEqual(report["status"], "updated", report)
        self.assertEqual(report["candidate"], NEWER)
        self.assertEqual(self.git("log", "-1", "--format=%s"), f"Update whatsmeow to {NEWER}\n")

        # The author's other modules are waived with whatsmeow ...
        self.module_times = {"go.mau.fi/util@v0.12.0": "2026-11-18T00:00:00Z",
                             "golang.org/x/crypto@v0.99.0": "2026-11-18T00:00:00Z"}
        self.times[NEWER] = self.times["main"] = "2026-11-18T09:00:00Z"
        self.git("reset", "-q", "--hard", "HEAD^")
        resolution = self.resolution(NEWER, "go.mau.fi/util v0.12.0 h1:u=\n")
        report, _alerts, _out = self.run_lane(resolution, waive_age=True)
        self.assertEqual(report["status"], "updated", report)
        # ... but any other module must still have aged.
        self.git("reset", "-q", "--hard", "HEAD^")
        resolution = self.resolution(NEWER, "go.mau.fi/util v0.12.0 h1:u=\ngolang.org/x/crypto v0.99.0 h1:c=\n")
        report, _alerts, _out = self.run_lane(resolution, waive_age=True)
        self.assertEqual(report["status"], "deferred")
        self.assertEqual(report["changes"], ["golang.org/x/crypto@v0.99.0"])

    def test_dry_run_failure_exits_nonzero_without_alerting(self):
        failed = {"status": "failed", "current": OLD, "candidate": NEW, "error": "go get failed"}
        with patch.object(self.mod, "whatsmeow_lane", return_value=failed), \
             patch.object(self.mod, "lulu_uncovered_packages", return_value=set()), \
             patch.object(self.mod, "command_delayed") as delayed, \
             patch.object(self.mod, "send_report") as alert, \
             patch.object(self.mod, "send_heartbeat") as heartbeat, \
             contextlib.redirect_stdout(io.StringIO()):
            status = self.mod.main(["--log-dir", str(self.base / "logs"), "delayed", "--dry-run"])
        self.assertEqual(status, 1)
        delayed.assert_called_once()
        alert.assert_not_called()
        heartbeat.assert_not_called()

    def test_failed_lane_alerts_and_homebrew_lane_still_runs(self):
        failed = {"status": "failed", "current": OLD, "candidate": NEW, "error": "go get failed"}
        with patch.object(self.mod, "whatsmeow_lane", return_value=failed), \
             patch.object(self.mod, "lulu_uncovered_packages", return_value=set()), \
             patch.object(self.mod, "broken_linkage", return_value=[]), \
             patch.object(self.mod, "command_delayed") as delayed, \
             patch.object(self.mod, "send_report") as alert, \
             patch.object(self.mod, "send_heartbeat") as heartbeat, \
             contextlib.redirect_stderr(io.StringIO()):
            status = self.mod.main(["--log-dir", str(self.base / "logs"), "delayed"])
        self.assertEqual(status, 0)
        delayed.assert_called_once()
        self.assertIn("go get failed", alert.call_args.args[0])
        heartbeat.assert_called_once_with()

    def test_failed_whatsmeow_scan_still_runs_homebrew_scan_and_fails_the_job(self):
        with patch.object(self.mod, "command_whatsmeow_scan", side_effect=RuntimeError("proxy down")), \
             patch.object(self.mod, "command_scan") as scan, \
             patch.object(self.mod, "command_tap_lag"), \
             patch.object(self.mod, "command_codex_model") as codex_model, \
             contextlib.redirect_stderr(io.StringIO()):
            status = self.mod.main(["--log-dir", str(self.base / "logs"), "scan"])
        self.assertEqual(status, 1)
        scan.assert_called_once()
        codex_model.assert_called_once()

    def test_failed_codex_model_check_still_runs_homebrew_scan_and_fails_the_job(self):
        with patch.object(self.mod, "command_whatsmeow_scan"), \
             patch.object(self.mod, "command_codex_model", side_effect=RuntimeError("notice not delivered")), \
             patch.object(self.mod, "command_scan") as scan, \
             patch.object(self.mod, "command_tap_lag") as tap_lag, \
             contextlib.redirect_stderr(io.StringIO()):
            status = self.mod.main(["--log-dir", str(self.base / "logs"), "scan"])
        self.assertEqual(status, 1)
        scan.assert_called_once()
        tap_lag.assert_called_once()


class TapLagTest(unittest.TestCase):
    """Third-party taps compared with their GitHub upstream (detection only)."""

    def setUp(self):
        self.mod = load_module()
        self.now = datetime(2026, 11, 19, 2, 0, tzinfo=timezone.utc)
        self.temp = tempfile.TemporaryDirectory()
        base = pathlib.Path(self.temp.name)
        self.exempt = base / "exempt.txt"
        self.exempt.write_text("d12frosted/emacs-plus  # self-published\nother/tap/tool # reason\n")
        self.args = Namespace(tap_lag_state_file=base / "tap-lag.json", tap_lag_exempt_file=self.exempt,
                              state_file=base / "state.json", log_dir=base / "logs", dry_run=False)
        self.info = {
            "formulae": [
                {"full_name": "asternic/wuzapi/wuzapi", "tap": "asternic/wuzapi",
                 "versions": {"stable": "1.0.5"}, "homepage": "https://github.com/asternic/wuzapi",
                 "urls": {"stable": {"url": "https://github.com/asternic/wuzapi/archive/refs/heads/main.tar.gz"}}},
                {"full_name": "ripgrep", "tap": "homebrew/core", "versions": {"stable": "14.0"},
                 "homepage": "https://github.com/BurntSushi/ripgrep", "urls": {}},
                {"full_name": "other/tap/tool", "tap": "other/tap", "versions": {"stable": "1.0"},
                 "homepage": "https://github.com/o/tool", "urls": {}},
            ],
            "casks": [
                {"full_token": "d12frosted/emacs-plus/emacs-plus-app", "tap": "d12frosted/emacs-plus",
                 "version": "31.1-406", "url": "https://github.com/d12frosted/homebrew-emacs-plus/x.zip"},
                {"full_token": "firefox", "tap": "homebrew/cask", "version": "1", "url": "https://x"},
            ],
        }

    def tearDown(self):
        self.temp.cleanup()

    def responses(self, table):
        def get(url):
            response = table[url]
            if isinstance(response, Exception):
                raise response
            return response
        return get

    def release(self, tag, date="2026-11-13T14:10:48Z"):
        return (200, "", json.dumps({"tag_name": tag, "published_at": date}))

    def brew_info(self, info=None):
        return patch.object(self.mod, "run", return_value=Namespace(stdout=json.dumps(info or self.info)))

    API = "https://api.github.com/repos/"

    def test_only_unexempted_third_party_packages_are_checked(self):
        packages = self.mod.third_party_packages(self.info, self.mod.load_tap_lag_exempt(self.exempt))
        self.assertEqual([p["name"] for p in packages], ["asternic/wuzapi/wuzapi"])

    def test_repository_comes_from_the_first_github_url(self):
        self.assertEqual(self.mod.github_repository(
            [None, "https://example.com/x", "https://github.com/a/b.git", "https://github.com/c/d"]), "a/b")
        self.assertEqual(self.mod.github_repository(
            ["https://github.com/a/b/releases/download/v1/x.zip"]), "a/b")
        self.assertIsNone(self.mod.github_repository(["https://storage.googleapis.com/x.dmg", None]))

    def test_lagging_release_is_alerted_with_its_date(self):
        get = self.responses({self.API + "asternic/wuzapi/releases/latest": self.release("v1.1.1")})
        with self.brew_info(), patch.object(self.mod, "send_report") as alert:
            state = self.mod.command_tap_lag(self.args, now=self.now, get=get)
        self.assertEqual(state["packages"]["asternic/wuzapi/wuzapi"]["status"], "lagging")
        text = alert.call_args.args[0]
        self.assertIn("asternic/wuzapi/wuzapi 1.0.5 (upstream 1.1.1, 2026-11-13", text)

    def test_current_package_sends_no_alert(self):
        get = self.responses({self.API + "asternic/wuzapi/releases/latest": self.release("1.0.5")})
        with self.brew_info(), patch.object(self.mod, "send_report") as alert:
            state = self.mod.command_tap_lag(self.args, now=self.now, get=get)
        self.assertEqual(state["packages"]["asternic/wuzapi/wuzapi"]["status"], "current")
        alert.assert_not_called()

    def test_tags_are_read_across_pages_and_have_no_date(self):
        base = self.API + "asternic/wuzapi/tags?per_page=100"
        page2 = self.API + "asternic/wuzapi/tags?per_page=100&page=2"
        get = self.responses({
            self.API + "asternic/wuzapi/releases/latest": (404, "", "{}"),
            base: (200, f'link: <{page2}>; rel="next"\n', json.dumps([{"name": "v1.0.9"}, {"name": "nightly"}])),
            page2: (200, "", json.dumps([{"name": "v1.10.0"}, {"name": "v1.2.0"}])),
        })
        self.assertEqual(self.mod.upstream_version("asternic/wuzapi", get),
                         {"version": "1.10.0", "date": None, "source": "tag"})
        with self.brew_info(), patch.object(self.mod, "send_report") as alert:
            self.mod.command_tap_lag(self.args, now=self.now, get=get)
        self.assertIn("upstream 1.10.0, date unavailable", alert.call_args.args[0])

    def test_incomplete_tag_pages_are_a_failure_not_current(self):
        base = self.API + "asternic/wuzapi/tags?per_page=100"
        page2 = base + "&page=2"
        get = self.responses({
            self.API + "asternic/wuzapi/releases/latest": (404, "", "{}"),
            base: (200, f'link: <{page2}>; rel="next"\n', json.dumps([{"name": "v1.0.5"}])),
            page2: (502, "", ""),
        })
        result = self.mod.check_tap_lag(
            self.mod.third_party_packages(self.info, self.mod.load_tap_lag_exempt(self.exempt)), get)
        self.assertEqual(result["asternic/wuzapi/wuzapi"]["status"], "failed")

    def test_endless_tag_pages_are_a_failure(self):
        base = self.API + "asternic/wuzapi/tags?per_page=100"
        table = {self.API + "asternic/wuzapi/releases/latest": (404, "", "{}")}
        url = base
        for page in range(self.mod.TAG_PAGE_LIMIT):
            following = f"{base}&page={page + 2}"
            table[url] = (200, f'link: <{following}>; rel="next"\n', json.dumps([{"name": "v1.0"}]))
            url = following
        with self.assertRaises(self.mod.TapLagFetchError):
            self.mod.upstream_version("asternic/wuzapi", self.responses(table))

    def test_uncheckable_package_is_alerted_at_once(self):
        info = {"formulae": [{"full_name": "a/b/tool", "tap": "a/b", "versions": {"stable": "1.0"},
                              "homepage": "https://example.com", "urls": {}}], "casks": []}
        with self.brew_info(info), patch.object(self.mod, "send_report") as alert:
            self.mod.command_tap_lag(self.args, now=self.now, get=self.responses({}))
        self.assertIn("Cannot check", alert.call_args.args[0])
        self.assertIn("a/b/tool: its source is not on github.com", alert.call_args.args[0])

    def test_fetch_failures_alert_only_on_the_third_consecutive_scan(self):
        failing = self.responses({self.API + "asternic/wuzapi/releases/latest": (503, "", "")})
        alerts = []
        with self.brew_info(), patch.object(self.mod, "send_report", side_effect=alerts.append):
            for _ in range(3):
                self.mod.command_tap_lag(self.args, now=self.now, get=failing)
                # The Homebrew scan and delayed lane rewrite state.json in
                # between; the streak lives in its own file and survives.
                self.mod.save_json(self.args.state_file, self.mod.merge_scan({}, {}, self.now))
                self.assertLessEqual(len(alerts), 1)
        self.assertEqual(len(alerts), 1)
        self.assertIn("HTTP 503", alerts[0])
        ok = self.responses({self.API + "asternic/wuzapi/releases/latest": self.release("1.0.5")})
        with self.brew_info(), patch.object(self.mod, "send_report", side_effect=alerts.append):
            state = self.mod.command_tap_lag(self.args, now=self.now, get=ok)
        self.assertEqual(state["packages"]["asternic/wuzapi/wuzapi"]["failures"], 0)
        self.assertEqual(len(alerts), 1)

    def test_dry_run_writes_and_sends_nothing(self):
        self.args.dry_run = True
        get = self.responses({self.API + "asternic/wuzapi/releases/latest": self.release("v1.1.1")})
        with self.brew_info(), patch.object(self.mod, "send_report") as alert, \
             contextlib.redirect_stdout(io.StringIO()) as out:
            self.mod.command_tap_lag(self.args, now=self.now, get=get)
        alert.assert_not_called()
        self.assertFalse(self.args.tap_lag_state_file.exists())
        self.assertFalse(self.args.log_dir.exists())
        self.assertIn("lagging", out.getvalue())

    def test_failed_alert_fails_the_scan_and_keeps_the_state(self):
        get = self.responses({self.API + "asternic/wuzapi/releases/latest": self.release("v1.1.1")})
        argv = ["--tap-lag-state-file", str(self.args.tap_lag_state_file),
                "--tap-lag-exempt-file", str(self.exempt), "--log-dir", str(self.args.log_dir),
                "--state-file", str(self.args.state_file), "scan"]
        def get_or_fail(url):
            if url not in (self.API + "asternic/wuzapi/releases/latest",):
                raise AssertionError(url)
            return get(url)
        with self.brew_info(), \
             patch.object(self.mod, "http_get", side_effect=get_or_fail) as fetch, \
             patch.object(self.mod, "command_whatsmeow_scan"), \
             patch.object(self.mod, "command_scan"), \
             patch.object(self.mod, "command_codex_model") as codex_model, \
             patch.object(self.mod, "send_report", side_effect=RuntimeError("report not delivered: down")), \
             contextlib.redirect_stderr(io.StringIO()):
            status = self.mod.main(argv)
        self.assertEqual(status, 1)
        fetch.assert_called_once()
        codex_model.assert_called_once()
        saved = json.loads(self.args.tap_lag_state_file.read_text())
        self.assertEqual(saved["packages"]["asternic/wuzapi/wuzapi"]["status"], "lagging")
        log = "".join(p.read_text() for p in self.args.log_dir.glob("*.log"))
        self.assertIn("error: report not delivered: down", log)


class SecurityFixesTest(unittest.TestCase):
    """A release fixing an advisory against the installed version waits less."""

    def setUp(self):
        self.mod = load_module()
        isolate_from_installed_kegs(self.mod)
        self.now = datetime(2026, 6, 7, 12, 0, tzinfo=timezone.utc)

    def record(self, ident, repo, versions, fixed=True, aliases=(), ranges=()):
        events = [{"introduced": "abc"}] + ([{"fixed": "def"}] if fixed else [])
        return {"id": ident, "aliases": list(aliases), "affected": [{
            "ranges": [{"type": "GIT", "repo": repo, "events": events}, *ranges], "versions": list(versions)}]}

    def info(self, name, stable, head=None, homepage=None):
        return {"name": name, "homepage": homepage,
                "urls": {"stable": {"url": stable}, "head": {"url": head} if head else None}}

    def fixes(self, pending, infos, records, exploited=(), aliases=None):
        compact = [self.mod.compact_advisory(record) for record in records]
        return self.mod.security_fixes(pending, infos, [c for c in compact if c], set(exploited), aliases or {})

    def test_versions_and_repositories_have_one_spelling(self):
        version = self.mod.advisory_version
        self.assertEqual([version("curl-8_3_0"), version("v1.2.3"), version("n9.0.2"), version("OpenSSL_1_1_1w")],
                         ["8.3.0", "1.2.3", "9.0.2", "1.1.1w"])
        self.assertEqual(self.mod.formula_advisory_version("9.0.2_1"), "9.0.2")
        self.assertEqual(self.mod.formula_advisory_version("7.1.2-31"), "7.1.2-31")
        repo = self.mod.normalize_repository
        self.assertEqual(repo("https://github.com/curl/curl/archive/refs/tags/curl-8_3_0.tar.gz"), "github.com/curl/curl")
        self.assertEqual(repo("https://gitlab.gnome.org/GNOME/libxml2.git"), "gitlab.gnome.org/gnome/libxml2")
        self.assertEqual(repo("git+https://github.com/A/B.git"), "github.com/a/b")
        self.assertIsNone(repo("https://www.python.org/"))

    def test_ranges_cover_introduced_up_to_fixed_or_last_affected(self):
        inside = self.mod.in_advisory_range
        events = [("introduced", "7.69.0"), ("fixed", "8.4.0"), ("introduced", "9.0"), ("last_affected", "9.1")]
        self.assertEqual([inside(v, events) for v in ("7.68", "7.69.0", "8.3.0", "8.4.0", "9.0", "9.1", "9.1.1")],
                         [False, True, True, False, True, True, False])
        self.assertTrue(inside("1.0", [("introduced", "0")]))
        self.assertFalse(inside("1.1.1w", [("introduced", "0")]))

    def test_release_fixing_an_advisory_against_the_installed_version_counts(self):
        infos = {"curl": self.info("curl", "https://curl.se/download/curl-8.3.0.tar.xz", "https://github.com/curl/curl.git")}
        records = [self.record("CURL-1", "https://github.com/curl/curl.git", ["curl-8_3_0"], aliases=["CVE-1"]),
                   self.record("CURL-2", "https://github.com/curl/curl.git", ["8.3.0"], fixed=False),
                   self.record("CURL-3", "https://github.com/curl/curl.git", ["8.3.0", "8.4.0"]),
                   self.record("OTHER", "https://github.com/other/curl.git", ["8.3.0"])]
        fixes = self.fixes({"curl": {"installed": "8.3.0_1", "available": "8.4.0"}}, infos, records, ["CVE-1"])
        # CURL-2 has no fix, CURL-3 still affects 8.4.0, OTHER is another project.
        self.assertEqual(fixes, {"curl": {"installed": "8.3.0_1", "available": "8.4.0",
                                          "advisories": ["CURL-1"], "exploited": ["CURL-1"]}})

    def test_semver_range_overrides_a_missing_version_list(self):
        infos = {"tool": self.info("tool", "https://github.com/o/tool/archive/v1.0.tar.gz")}
        semver = {"type": "SEMVER", "events": [{"introduced": "0"}, {"fixed": "1.3.0"}]}
        records = [self.record("T-1", "https://github.com/o/tool", [], ranges=[semver])]
        self.assertEqual(list(self.fixes({"tool": {"installed": "1.0", "available": "1.3.0"}}, infos, records)), ["tool"])
        self.assertEqual(self.fixes({"tool": {"installed": "1.0", "available": "1.2.0"}}, infos, records), {})

    def test_formulae_map_through_aliases_gnome_sources_and_name_name(self):
        python = self.info("python@3.14", "https://www.python.org/ftp/python/3.14.0/Python-3.14.0.tgz")
        glib = self.info("glib", "https://download.gnome.org/sources/glib/2.86/glib-2.86.0.tar.xz")
        sqlite = self.info("sqlite", "https://www.sqlite.org/2026/sqlite-autoconf-3500000.tar.gz")
        aliases = self.mod.load_repository_aliases(POLICY_DIR / "advisory-repositories.txt")
        records = [self.record("PY", "https://github.com/python/cpython", ["v3.14.0"]),
                   self.record("GL", "https://gitlab.gnome.org/GNOME/glib", ["2.86.0"]),
                   self.record("SQ", "https://github.com/sqlite/sqlite", ["version-3.50.0"])]
        pending = {"python@3.14": {"installed": "3.14.0", "available": "3.14.1"},
                   "glib": {"installed": "2.86.0", "available": "2.86.1"},
                   "sqlite": {"installed": "3.50.0", "available": "3.50.1"}}
        fixes = self.fixes(pending, {"python@3.14": python, "glib": glib, "sqlite": sqlite}, records, aliases=aliases)
        self.assertEqual({name: fix["advisories"] for name, fix in fixes.items()},
                         {"python@3.14": ["PY"], "glib": ["GL"], "sqlite": ["SQ"]})

    def test_shortened_wait_is_one_day_and_none_when_exploited(self):
        def observations(first_seen):
            return {"brew_formula": {"tool": {"name": "tool", "artifact": "hash", "first_seen": first_seen}}}
        current = {"brew_formula": {"tool": {"available": "1.1"}}}
        fix = {"installed": "1.0", "available": "1.1", "advisories": ["X"], "exploited": []}
        hours_ago = lambda hours: (self.now - timedelta(hours=hours)).isoformat()
        allowed = self.mod.security_allowed
        self.assertEqual(allowed({"tool": fix}, current, observations(hours_ago(23)), self.now), {})
        self.assertIn("tool", allowed({"tool": fix}, current, observations(hours_ago(25)), self.now))
        self.assertIn("tool", allowed({"tool": {**fix, "exploited": ["X"]}}, current,
                                      observations(self.now.isoformat()), self.now))
        # The advisory was matched against another version than the one observed.
        self.assertEqual(allowed({"tool": {**fix, "available": "1.2"}}, current, observations(hours_ago(48)),
                                 self.now), {})

    def delayed(self, fixes, deps=()):
        with tempfile.TemporaryDirectory() as directory:
            base = pathlib.Path(directory)
            args = Namespace(state_file=base / "state.json", log_dir=base / "logs", hold_file=base / "holds",
                             excluded_casks_file=base / "excluded", min_age_days=7, dry_run=False)
            seen = (self.now - timedelta(days=2)).isoformat()
            observation = {"name": "tool", "available": "1.1", "artifact": "a", "first_seen": seen,
                           "pending_deps": [f"brew_formula/{dep}" for dep in deps]}
            observed = {"tool": observation, **{dep: {"name": dep, "available": "2", "artifact": "d",
                                                      "first_seen": seen} for dep in deps}}
            args.state_file.write_text(json.dumps({"brew_formula": {"tool": {
                "installed": "1.0", "available": "1.1", "first_seen": seen}}, "observations": {"brew_formula": observed}}))
            current = {"brew_formula": [{"name": "tool", "installed": "1.0", "available": "1.1"}]}
            alerts, notices = [], []
            with patch.object(self.mod, "brew_outdated", return_value=current), \
                 patch.object(self.mod, "observe_artifacts", return_value={"brew_formula": observed}), \
                 patch.object(self.mod, "delayed_security_fixes", return_value=fixes), \
                 patch.object(self.mod, "new_bottle_files", return_value=set()), \
                 patch.object(self.mod, "upgrade_brew") as upgrade, \
                 patch.object(self.mod, "send_report", side_effect=alerts.append), \
                 patch.object(self.mod, "send_notice", side_effect=notices.append), \
                 patch.object(self.mod, "command_scan"), patch.object(sys, "stderr"):
                self.mod.command_delayed(args, now=self.now)
            return upgrade, alerts, notices

    def test_delayed_installs_a_security_fix_early_and_sends_a_notice(self):
        fix = {"installed": "1.0", "available": "1.1", "advisories": ["CVE-9"], "exploited": []}
        upgrade, alerts, notices = self.delayed({"tool": fix})
        upgrade.assert_called_once()
        self.assertEqual(upgrade.call_args.args[0], {"brew_formula": ["tool"]})
        self.assertEqual(alerts, [])
        self.assertEqual(notices, ["personal-updates installed tool 1.1 after 1 day instead of 7: "
                                   "it fixes CVE-9 affecting 1.0."])

    def test_dependencies_of_a_security_fix_still_wait_the_full_period(self):
        fix = {"installed": "1.0", "available": "1.1", "advisories": ["CVE-9"], "exploited": []}
        upgrade, alerts, notices = self.delayed({"tool": fix}, deps=["fresh-dep"])
        upgrade.assert_not_called()
        self.assertEqual(alerts + notices, [])

    def test_without_a_fix_the_update_keeps_waiting(self):
        upgrade, _alerts, _notices = self.delayed({})
        upgrade.assert_not_called()

    def sync(self, directory, csv, statuses, meta=None):
        calls = []

        def download(url, destination):
            calls.append(url)
            destination.parent.mkdir(parents=True, exist_ok=True)
            if url.endswith("all.zip"):
                with zipfile.ZipFile(destination, "w") as archive:
                    archive.writestr("OLD.json", json.dumps(self.record("OLD", "https://github.com/o/r", ["1"])))
                return "Sat, 06 Jun 2026 00:00:00 GMT"
            destination.write_text(csv if url.endswith(".csv") else '{"vulnerabilities": [{"cveID": "CVE-1"}]}')
            return None

        def download_many(pairs):
            for url, destination in pairs:
                calls.append(url)
                destination.parent.mkdir(parents=True, exist_ok=True)
                destination.write_text(json.dumps(self.record(destination.stem, "https://github.com/o/r", ["1"])))
            return {url: statuses.get(url.rsplit("/", 1)[1].removesuffix(".json"), 200) for url, _ in pairs}

        if meta is not None:
            (directory / "sync.json").write_text(json.dumps(meta))
        self.mod.sync_advisories(directory, self.now, download, download_many)
        return calls

    def test_sync_downloads_the_archive_then_only_changed_records(self):
        csv = ("2026-06-07T10:00:00.123456789Z,NEW\n2026-06-06T00:30:00Z,EDGE\n"
               "2026-06-05T00:00:00Z,STALE\n2026-06-07T09:00:00Z,GONE\n")
        with tempfile.TemporaryDirectory() as name:
            directory = pathlib.Path(name)
            calls = self.sync(directory, csv, {"GONE": 404})
            self.assertTrue(calls[0].endswith("/GIT/all.zip"))
            fetched = sorted(url.rsplit("/", 1)[1] for url in calls if url.endswith(".json") and "/GIT/" in url)
            # The archive is dated 06-06 00:00; records changed in the hour before it are fetched again.
            self.assertEqual(fetched, ["EDGE.json", "GONE.json", "NEW.json"])
            meta = json.loads((directory / "sync.json").read_text())
            self.assertEqual(meta["removed"], ["GONE"])
            self.assertEqual(meta["synced_through"], "2026-06-07T10:00:00.123456+00:00")
            self.assertFalse((directory / "overlay/GONE.json").exists())
            records = self.mod.advisory_records(directory, {"github.com/o/r"}, set())
            self.assertEqual(sorted(record["id"] for record in records), ["EDGE", "NEW", "OLD"])
            self.assertEqual(self.mod.exploited_cves(directory), {"CVE-1"})
            # The next day only what changed since is fetched, and the archive is kept.
            calls = self.sync(directory, "2026-06-07T11:00:00Z,LATER\n" + csv, {})
            self.assertEqual([url.rsplit("/", 1)[1] for url in calls if "/GIT/" in url],
                             ["modified_id.csv", "LATER.json"])

    def test_sync_refuses_a_failed_record_download(self):
        with tempfile.TemporaryDirectory() as name:
            with self.assertRaisesRegex(self.mod.AdvisoryError, "OSV record NEW: HTTP 500"):
                self.sync(pathlib.Path(name), "2026-06-07T10:00:00Z,NEW\n", {"NEW": 500})

    def test_failed_sync_alerts_and_uses_the_last_data(self):
        with tempfile.TemporaryDirectory() as name:
            directory = pathlib.Path(name)
            (directory / "sync.json").write_text(json.dumps({"checked": "2026-06-06T05:00:00+00:00"}))
            alerts = []
            with patch.object(self.mod, "sync_advisories", side_effect=self.mod.AdvisoryError("down")), \
                 patch.object(self.mod, "send_report", side_effect=alerts.append), patch.object(sys, "stderr"):
                fixes = self.mod.pending_security_fixes({}, directory, directory / "aliases", self.now,
                                                        directory / "logs")
            self.assertEqual(fixes, {})
            self.assertEqual(alerts, ["personal-updates: security advisories could not be updated (down); "
                                      "using the data synced 2026-06-06T05:00:00+00:00."])


class CodexModelTest(unittest.TestCase):
    """Each Codex home's pinned model compared with the best model it is offered."""

    CATALOG = [
        {"slug": "gpt-6.2-sol", "visibility": "list", "description": "Fast, go-to model."},
        {"slug": "gpt-6.2-astra", "visibility": "list", "description": "Our most capable model for complex work."},
        {"slug": "gpt-secret", "visibility": "hide", "description": "Our most capable hidden model."},
    ]

    def setUp(self):
        self.mod = load_module()
        self.temp = tempfile.TemporaryDirectory()
        self.base = pathlib.Path(self.temp.name)
        self.args = Namespace(codex_model_state_file=self.base / "codex-model.json",
                              log_dir=self.base / "logs", dry_run=False)

    def tearDown(self):
        self.temp.cleanup()

    def home(self, name, model):
        home = self.base / name
        home.mkdir()
        (home / "config.toml").write_text(f'model = "{model}"\n[features]\nhooks = true\n')
        return home

    def run_check(self, homes, catalog=None, outdated=False):
        return self.mod.command_codex_model(self.args, catalog=catalog or (lambda home: self.CATALOG),
                                            homes=homes, update_pending=lambda: outdated)

    def pinned(self, home):
        return self.mod.codex_pinned_model(home)

    def test_homes_are_the_default_and_account_homes_with_a_config(self):
        self.home(".codex", "a")
        self.home(".codex-tlon", "a")
        (self.base / ".codex-current-account").write_text("tlon")
        (self.base / ".codex-empty").mkdir()
        self.assertEqual([path.name for path in self.mod.codex_homes(self.base)], [".codex", ".codex-tlon"])

    def test_pin_on_the_best_model_is_left_alone(self):
        home = self.home(".codex", "gpt-6.2-astra")
        before = (home / "config.toml").read_text()
        state = self.run_check([home])
        self.assertEqual(state["homes"][".codex"]["status"], "current")
        self.assertEqual((home / "config.toml").read_text(), before)

    def test_pin_behind_the_best_model_is_switched_and_only_that_line_changes(self):
        behind, current = self.home(".codex", "gpt-6-astra"), self.home(".codex-tlon", "gpt-6.2-astra")
        (behind / "config.toml").write_text('# note\nmodel = "gpt-6-astra"\n[profiles.x]\nmodel = "other"\n')
        state = self.run_check([behind, current])
        self.assertEqual((behind / "config.toml").read_text(),
                         '# note\nmodel = "gpt-6.2-astra"\n[profiles.x]\nmodel = "other"\n')
        self.assertEqual(state["homes"][".codex"]["status"], "current")
        self.assertEqual(state["homes"][".codex"]["switched_from"], "gpt-6-astra")
        log = next(self.args.log_dir.iterdir()).read_text()
        self.assertIn("codex model switched .codex: gpt-6-astra -> gpt-6.2-astra", log)

    def test_home_with_no_pin_gets_one_and_a_linked_config_stays_a_link(self):
        home = self.home(".codex", "x")
        real = self.base / "real.toml"
        real.write_text('[features]\nhooks = true\n')
        (home / "config.toml").unlink()
        (home / "config.toml").symlink_to(real)
        self.run_check([home])
        self.assertTrue((home / "config.toml").is_symlink())
        self.assertEqual(real.read_text(), 'model = "gpt-6.2-astra"\n[features]\nhooks = true\n')

    def test_no_message_is_ever_sent_to_pablo(self):
        self.assertFalse(hasattr(self.mod, "send_notice_email"))
        with patch.object(self.mod, "send_report") as report, patch.object(self.mod, "send_notice") as notice:
            self.run_check([self.home(".codex", "gpt-6-astra")])
        report.assert_not_called()
        notice.assert_not_called()

    VAGUE = [{"slug": "gpt-9", "visibility": "list", "description": "Previous generation model."}]

    def test_no_best_model_while_a_codex_upgrade_is_pending_is_waited_out(self):
        home = self.home(".codex", "gpt-9")
        for _ in range(5):
            state = self.run_check([home], catalog=lambda _home: self.VAGUE, outdated=True)
        self.assertEqual(state["homes"][".codex"]["status"], "uncheckable")
        self.assertEqual(state["homes"][".codex"]["failures"], 0)
        self.assertEqual(self.pinned(home), "gpt-9")

    def test_no_best_model_with_a_current_codex_fails_the_third_scan(self):
        home = self.home(".codex", "gpt-9")
        for _ in range(2):
            self.run_check([home], catalog=lambda _home: self.VAGUE)
        with self.assertRaisesRegex(RuntimeError, "3 scans in a row.*0 listed models"):
            self.run_check([home], catalog=lambda _home: self.VAGUE)
        self.assertEqual(self.run_check([home])["homes"][".codex"]["failures"], 0)

    def test_unreadable_home_is_switched_to_the_best_model_of_the_other_homes(self):
        def catalog(home):
            if home.name == ".codex":
                raise RuntimeError("it may be signed out")
            return self.CATALOG
        unread = self.home(".codex", "gpt-6-astra")
        state = self.run_check([unread, self.home(".codex-tlon", "gpt-6.2-astra")], catalog=catalog)
        self.assertEqual(state["homes"][".codex"]["best_from"], "other homes")
        self.assertEqual(self.pinned(unread), "gpt-6.2-astra")

    def test_no_readable_home_fails_the_third_scan(self):
        def catalog(_home):
            raise RuntimeError("offline")
        home = self.home(".codex", "gpt-6.2-astra")
        for _ in range(2):
            self.run_check([home], catalog=catalog)
        with self.assertRaisesRegex(RuntimeError, ".codex: offline"):
            self.run_check([home], catalog=catalog)

    def test_only_a_freshly_read_model_list_counts_as_live(self):
        home = self.home(".codex", "gpt-6.2-astra")
        now = datetime(2026, 11, 29, 2, 0, tzinfo=timezone.utc)
        done = subprocess.CompletedProcess([], 0, stdout='{"models": []}', stderr="")
        cache = {"fetched_at": "2026-09-09T13:17:28.866913Z", "models": self.CATALOG}
        (home / "models_cache.json").write_text(json.dumps(cache))
        with patch.object(self.mod.subprocess, "run", return_value=done):
            with self.assertRaisesRegex(RuntimeError, "2026-09-09; it may be signed out"):
                self.mod.codex_catalog(home, now)
            cache["fetched_at"] = "2026-11-29T01:30:00Z"
            (home / "models_cache.json").write_text(json.dumps(cache))
            self.assertEqual(self.mod.codex_catalog(home, now), self.CATALOG)

    def test_dry_run_saves_and_switches_nothing(self):
        self.args.dry_run = True
        home = self.home(".codex", "gpt-6-astra")
        with contextlib.redirect_stdout(io.StringIO()) as out:
            self.run_check([home])
        self.assertEqual(self.pinned(home), "gpt-6-astra")
        self.assertFalse(self.args.codex_model_state_file.exists())
        self.assertEqual(json.loads(out.getvalue())["would_switch"], [".codex: gpt-6-astra -> gpt-6.2-astra"])


if __name__ == "__main__":
    unittest.main()
