import importlib.machinery
import importlib.util
import io
import json
import pathlib
import shutil
import subprocess
import tempfile
import unittest
from argparse import Namespace
from contextlib import redirect_stderr, redirect_stdout
from datetime import datetime, timedelta, timezone
from unittest.mock import patch


ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "elpaca-cooldown"

LOCKFILE = """((mine :source "elpaca-menu-lock-file" :recipe
       (:host github :repo "benthamite/mine" :package "mine" :ref
              "1111111111111111111111111111111111111111"))
 (theirs :source "elpaca-menu-lock-file" :recipe
         (:package "theirs" :fetcher github :repo "someone/theirs" :branch
                   "main" :ref "2222222222222222222222222222222222222222"))
 (mirrored :source "elpaca-menu-lock-file" :recipe
           (:package "mirrored" :host gnu :repo
                     ("https://github.com/emacsmirror/gnu_elpa" . "mirrored")
                     :branch "externals/mirrored" :ref
                     "3333333333333333333333333333333333333333"))
 (forked :source "elpaca-menu-lock-file" :recipe
         (:package "forked" :host gnu :repo
                   ("https://github.com/upstream/forked" . "forked") :remotes
                   (("fork" :host github :repo "benthamite/forked" :branch "fix")
                    "origin")
                   :ref "4444444444444444444444444444444444444444"))
 (tagged :source "elpaca-menu-lock-file" :recipe
         (:package "tagged" :host github :repo "someone/tagged" :tag "1.0"
                   :ref "5555555555555555555555555555555555555555")))
"""

CONFIG = """* Packages

#+begin_src emacs-lisp
(use-package theirs
  :ensure (:host github :repo "someone/theirs" :ref "abcdef12")
  :defer t)
(with-eval-after-load 'org
  (elpaca (forked :host github :repo "benthamite/forked" :tag "v2")))
(use-package mine :ensure t)
;; trailing comment
#+end_src

#+begin_src emacs-lisp
(use-package tagged
  :ensure (:host github :repo "someone/tagged" :tag "1.0"))
(use-package absent
  :ensure (:host github :repo "someone/absent" :ref "release_1"))
#+end_src
"""


def load_module():
    loader = importlib.machinery.SourceFileLoader("elpaca_cooldown", str(SCRIPT))
    spec = importlib.util.spec_from_loader("elpaca_cooldown", loader)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class RemoteTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()

    def test_remote_url_by_host(self):
        cases = {
            "github": "https://github.com/a/b.git",
            "gitlab": "https://gitlab.com/a/b.git",
            "codeberg": "https://codeberg.org/a/b.git",
            "sourcehut": "https://git.sr.ht/~a/b",
        }
        for host, url in cases.items():
            self.assertEqual(self.mod.remote_url({"id": "p", "host": host, "repo": "a/b"}), url)

    def test_remote_url_prefers_explicit_urls(self):
        self.assertEqual(self.mod.remote_url({"id": "p", "url": "https://x.org/p.git"}), "https://x.org/p.git")
        self.assertEqual(
            self.mod.remote_url({"id": "p", "host": "gnu", "repo": "https://github.com/a/b"}),
            "https://github.com/a/b",
        )

    def test_remote_url_prefers_repo_over_an_inherited_url(self):
        package = {"id": "bbdb", "host": "github", "repo": "benthamite/bbdb",
                   "url": "https://git.savannah.nongnu.org/git/bbdb.git"}
        self.assertEqual(self.mod.remote_url(package), "https://github.com/benthamite/bbdb.git")
        self.assertEqual(self.mod.classify(package, {"benthamite"})[0], "own")

    def test_remote_url_rejects_unknown_hosts(self):
        with self.assertRaises(ValueError):
            self.mod.remote_url({"id": "p", "host": "bitbucket", "repo": "a/b"})
        with self.assertRaises(ValueError):
            self.mod.remote_url({"id": "p"})

    def test_remote_owner(self):
        self.assertEqual(self.mod.remote_owner("https://github.com/Benthamite/elpaca.git"), "benthamite")
        self.assertEqual(self.mod.remote_owner("https://git.sr.ht/~someone/pkg"), "someone")
        self.assertEqual(self.mod.remote_owner("https://depp.brause.cc/nov.el.git"), "")

    def test_classify(self):
        exempt = {"benthamite"}
        classify = self.mod.classify
        self.assertEqual(classify({"id": "a", "host": "github", "repo": "benthamite/a"}, exempt)[0], "own")
        self.assertEqual(classify({"id": "b", "host": "github", "repo": "someone/b"}, exempt)[0], "third-party")
        tagged = {"id": "c", "host": "github", "repo": "someone/c", "tag": "1.0"}
        self.assertEqual(classify(tagged, exempt)[0], "tagged")


class FetchTipsTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.remotes = {"a": ("https://example.org/a.git", None),
                        "b": ("https://example.org/b.git", None)}

    def fetch_with(self, failures):
        """Fetch with remote_tip failing FAILURES[url] times before succeeding."""
        calls = {}

        def remote_tip(url, branch):
            calls[url] = calls.get(url, 0) + 1
            if calls[url] <= failures.get(url, 0):
                raise RuntimeError(f"empty reply from {url}")
            return "sha-" + url[-5]

        with patch.object(self.mod, "remote_tip", remote_tip), \
             patch.object(self.mod.time, "sleep") as sleep:
            tips, errors = self.mod.fetch_tips(self.remotes)
        return tips, errors, calls, sleep

    def test_no_retry_when_every_remote_reads(self):
        tips, errors, calls, sleep = self.fetch_with({})
        self.assertEqual(tips, {"a": "sha-a", "b": "sha-b"})
        self.assertEqual(errors, {})
        sleep.assert_not_called()

    def test_a_remote_that_fails_once_is_read_on_retry(self):
        tips, errors, calls, sleep = self.fetch_with({"https://example.org/a.git": 1})
        self.assertEqual(tips, {"a": "sha-a", "b": "sha-b"})
        self.assertEqual(errors, {})
        self.assertEqual(calls, {"https://example.org/a.git": 2, "https://example.org/b.git": 1})
        sleep.assert_called_once_with(self.mod.RETRY_DELAY_SECONDS)

    def test_a_remote_that_fails_twice_is_reported(self):
        tips, errors, calls, sleep = self.fetch_with({"https://example.org/a.git": 2})
        self.assertEqual(tips, {"b": "sha-b"})
        self.assertIn("empty reply", errors["a"])
        self.assertEqual(calls["https://example.org/a.git"], 2)


class ObservationTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.now = datetime(2026, 9, 18, 12, 0, tzinfo=timezone.utc)

    def test_record_tip_appends_only_new_tips(self):
        observations = {}
        self.mod.record_tip(observations, "k", "aaa", self.now)
        self.mod.record_tip(observations, "k", "aaa", self.now + timedelta(days=1))
        self.mod.record_tip(observations, "k", "bbb", self.now + timedelta(days=2))
        self.assertEqual([entry["sha"] for entry in observations["k"]], ["aaa", "bbb"])
        self.assertEqual(observations["k"][0]["first_seen"], self.now.isoformat())

    def test_aged_tip_returns_newest_old_enough_observation(self):
        history = [
            {"sha": "old", "first_seen": (self.now - timedelta(days=20)).isoformat()},
            {"sha": "aged", "first_seen": (self.now - timedelta(days=7)).isoformat()},
            {"sha": "fresh", "first_seen": (self.now - timedelta(days=6, hours=23)).isoformat()},
        ]
        self.assertEqual(self.mod.aged_tip(history, self.now, 7)["sha"], "aged")

    def test_aged_tip_is_none_without_old_observations(self):
        history = [{"sha": "fresh", "first_seen": (self.now - timedelta(days=1)).isoformat()}]
        self.assertIsNone(self.mod.aged_tip(history, self.now, 7))
        self.assertIsNone(self.mod.aged_tip([], self.now, 7))


class UnreadTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.now = datetime(2026, 12, 1, 5, 30, tzinfo=timezone.utc)
        self.remotes = {"a#HEAD": ("a", None), "b#HEAD": ("b", None)}

    def update(self, unread_since, tips):
        return self.mod.update_unread(unread_since, self.remotes, tips, self.now)

    def test_a_first_failure_is_stamped_and_not_overdue(self):
        current, overdue = self.update({}, {"a#HEAD": "1"})
        self.assertEqual(current, {"b#HEAD": self.now.isoformat()})
        self.assertEqual(overdue, [])

    def test_a_remote_unread_for_three_days_is_overdue(self):
        since = (self.now - timedelta(days=3)).isoformat()
        current, overdue = self.update({"b#HEAD": since}, {"a#HEAD": "1"})
        self.assertEqual(current, {"b#HEAD": since})
        self.assertEqual(overdue, ["b#HEAD"])

    def test_a_remote_unread_for_two_days_is_not_overdue(self):
        since = (self.now - timedelta(days=2)).isoformat()
        self.assertEqual(self.update({"b#HEAD": since}, {"a#HEAD": "1"})[1], [])

    def test_a_read_or_dropped_remote_leaves_the_record(self):
        old = (self.now - timedelta(days=9)).isoformat()
        current, overdue = self.update(
            {"b#HEAD": old, "gone#HEAD": old}, {"a#HEAD": "1", "b#HEAD": "2"})
        self.assertEqual((current, overdue), ({}, []))

    def observe(self, directory, errors):
        state = pathlib.Path(directory) / "observations.json"
        tips = {key: "1" for key in self.remotes if key not in errors}
        args = Namespace(lockfile=None, policy_dir=None, state_file=state)
        with patch.object(self.mod, "export_lockfile", return_value=[]), \
             patch.object(self.mod, "load_exempt_owners", return_value=set()), \
             patch.object(self.mod, "third_party_remotes", return_value=self.remotes), \
             patch.object(self.mod, "fetch_tips", return_value=(tips, errors)), \
             patch.object(self.mod, "now_utc", return_value=self.now), \
             redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            self.mod.command_observe(args)
        return state

    def test_observe_records_and_succeeds_on_a_one_night_failure(self):
        with tempfile.TemporaryDirectory() as directory:
            state = self.observe(directory, {"b#HEAD": "502"})
            self.assertEqual(list(json.loads(state.read_text())), ["a#HEAD"])
            unread = json.loads(state.with_name("unread-since.json").read_text())
            self.assertEqual(unread, {"b#HEAD": self.now.isoformat()})

    def test_observe_fails_once_a_remote_is_overdue(self):
        with tempfile.TemporaryDirectory() as directory:
            unread = pathlib.Path(directory) / "unread-since.json"
            unread.write_text(json.dumps({"b#HEAD": (self.now - timedelta(days=4)).isoformat()}))
            with self.assertRaisesRegex(RuntimeError, "b#HEAD"):
                self.observe(directory, {"b#HEAD": "502"})


class DecideTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.now = datetime(2026, 9, 18, 12, 0, tzinfo=timezone.utc)
        self.package = {"id": "pkg", "ref": "pinned", "tag": None}

    def decide(self, kind, history=(), take_now=(), package=None, hold=()):
        return self.mod.decide(
            package or self.package, kind, "url", "tip", list(history), self.now, 7, set(take_now), set(hold)
        )

    def aged(self, sha, days):
        return {"sha": sha, "first_seen": (self.now - timedelta(days=days)).isoformat()}

    def test_own_packages_take_the_tip(self):
        self.assertEqual(self.decide("own"), ("tip", ("own", ""), False))

    def test_tagged_packages_keep_their_ref(self):
        package = {"id": "pkg", "ref": "pinned", "tag": "1.0"}
        self.assertEqual(self.decide("tagged", package=package), ("pinned", ("pinned to a tag", "1.0"), False))

    def test_third_party_without_aged_observation_is_held(self):
        ref, (category, _), check = self.decide("third-party", [self.aged("tip", 2)])
        self.assertEqual((ref, category, check), ("pinned", "held", False))

    def test_third_party_takes_aged_tip_not_current_tip(self):
        ref, (category, _), check = self.decide("third-party", [self.aged("aged", 9), self.aged("tip", 1)])
        self.assertEqual((ref, category, check), ("aged", "updated", True))

    def test_third_party_already_at_aged_tip_is_unchanged(self):
        ref, (category, _), check = self.decide("third-party", [self.aged("pinned", 30)])
        self.assertEqual((ref, category, check), ("pinned", "unchanged", False))

    def test_take_now_bypasses_the_cooldown_and_says_so(self):
        ref, (category, _), check = self.decide("third-party", [self.aged("tip", 1)], take_now=["pkg"])
        self.assertEqual((ref, category, check), ("tip", "taken now without cooldown", False))

    def test_take_now_does_not_apply_to_tagged_packages(self):
        package = {"id": "pkg", "ref": "pinned", "tag": "1.0"}
        self.assertEqual(self.decide("tagged", take_now=["pkg"], package=package)[0], "pinned")

    def test_hold_keeps_the_pinned_ref_despite_an_aged_tip(self):
        ref, (category, detail), check = self.decide("third-party", [self.aged("aged", 9)], hold=["pkg"])
        self.assertEqual((ref, category, check), ("pinned", "held", False))
        self.assertIn("review", detail)


class ReportTest(unittest.TestCase):
    def test_report_counts_every_group_and_lists_changes(self):
        mod = load_module()
        packages = [{"id": "a", "ref": "1" * 40}, {"id": "b", "ref": "2" * 40}, {"id": "c", "ref": "3" * 40}]
        decisions = {
            "a": ["9" * 40, ("updated", "tip first seen 2026-09-01")],
            "b": ["2" * 40, ("held", "no observation is old enough yet")],
            "c": ["3" * 40, ("unchanged", "")],
        }
        report = mod.format_report(packages, decisions, 7)
        self.assertIn("updated: 1", report)
        self.assertIn("held: 1", report)
        self.assertIn("unchanged: 1", report)
        self.assertIn("a: 1111111111 -> 9999999999 (tip first seen 2026-09-01)", report)
        self.assertIn("b: 2222222222 (no observation is old enough yet)", report)
        self.assertNotIn("\nc:", report)


class UnusedTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.directory = tempfile.TemporaryDirectory()
        self.log = pathlib.Path(self.directory.name) / "package-usage.log"

    def tearDown(self):
        self.directory.cleanup()

    def test_read_usage_log_keeps_last_load_and_first_date(self):
        self.log.write_text("2026-07-01 vundo\n2026-09-01 vundo\n2026-08-01 wgrep\n\n")
        last, first = self.mod.read_usage_log(self.log)
        self.assertEqual(last["vundo"].isoformat(), "2026-09-01")
        self.assertEqual(last["wgrep"].isoformat(), "2026-08-01")
        self.assertEqual(first.isoformat(), "2026-07-01")

    def test_unused_lists_stale_and_never_loaded_third_party_packages(self):
        date = datetime(2026, 12, 1).date
        packages = [
            {"id": "fresh", "host": "github", "repo": "someone/fresh"},
            {"id": "stale", "host": "github", "repo": "someone/stale"},
            {"id": "never", "host": "github", "repo": "someone/never"},
            {"id": "mine", "host": "github", "repo": "benthamite/mine"},
        ]
        last = {"fresh": datetime(2026, 11, 20).date(), "stale": datetime(2026, 9, 1).date()}
        unused = self.mod.unused_packages(packages, {"benthamite"}, last, date(), 60)
        self.assertEqual(unused, [("never", None), ("stale", datetime(2026, 9, 1).date())])

    def test_young_log_reports_nothing(self):
        today = self.mod.now_utc().date()
        self.log.write_text(f"{today.isoformat()} vundo\n")
        args = Namespace(usage_log=self.log, days=60, lockfile=None, policy_dir=None)
        with redirect_stdout(io.StringIO()) as output:
            self.mod.command_unused(args)
        self.assertIn("covers 0 days", output.getvalue())


@unittest.skipUnless(shutil.which("emacs"), "needs emacs")
class LockfileTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.directory = tempfile.TemporaryDirectory()
        self.lockfile = pathlib.Path(self.directory.name) / "lockfile.el"
        self.lockfile.write_text(LOCKFILE)

    def tearDown(self):
        self.directory.cleanup()

    def test_export_reports_the_tracked_remote(self):
        packages = {package["id"]: package for package in self.mod.export_lockfile(self.lockfile)}
        self.assertEqual(self.mod.remote_url(packages["theirs"]), "https://github.com/someone/theirs.git")
        self.assertEqual(packages["theirs"]["branch"], "main")
        self.assertEqual(self.mod.remote_url(packages["mirrored"]), "https://github.com/emacsmirror/gnu_elpa")
        self.assertEqual(packages["mirrored"]["branch"], "externals/mirrored")
        self.assertEqual(self.mod.remote_url(packages["forked"]), "https://github.com/benthamite/forked.git")
        self.assertEqual(packages["forked"]["branch"], "fix")
        self.assertEqual(packages["tagged"]["tag"], "1.0")

    def test_rewrite_changes_only_the_named_refs(self):
        out = pathlib.Path(self.directory.name) / "candidate.el"
        self.mod.rewrite_lockfile(self.lockfile, {"theirs": "a" * 40}, out)
        before = {package["id"]: package for package in self.mod.export_lockfile(self.lockfile)}
        after = {package["id"]: package for package in self.mod.export_lockfile(out)}
        self.assertEqual(after["theirs"]["ref"], "a" * 40)
        before["theirs"]["ref"] = "a" * 40
        self.assertEqual(before, after)

    def test_rewrite_rejects_unknown_packages(self):
        out = pathlib.Path(self.directory.name) / "candidate.el"
        with self.assertRaises(RuntimeError):
            self.mod.rewrite_lockfile(self.lockfile, {"absent": "a" * 40}, out)
        self.assertFalse(out.exists())

    def plan_args(self, config_text="", take_now=(), hold=(), moves=None):
        config = pathlib.Path(self.directory.name) / "config.org"
        config.write_text(config_text)
        return Namespace(
            lockfile=self.lockfile, config=config, policy_dir=ROOT / "emacs/elpaca-cooldown",
            state_file=pathlib.Path(self.directory.name) / "observations.json",
            out=pathlib.Path(self.directory.name) / "candidate.el", report=None, min_age_days=7,
            take_now=list(take_now), drop=["mirrored"], hold=list(hold), moves=moves,
        )

    def plan_with_an_aged_tip_for_theirs(self, **kwargs):
        """Run the plan with a nine-day-old observation of a new tip of `theirs'."""
        moves = pathlib.Path(self.directory.name) / "moves.json"
        args = self.plan_args(moves=moves, **kwargs)
        seen = (datetime.now(timezone.utc) - timedelta(days=9)).isoformat()
        args.state_file.write_text(json.dumps(
            {"https://github.com/someone/theirs.git#main": [{"sha": "a" * 40, "first_seen": seen}]}
        ))
        tips = lambda remotes: ({key: "f" * 40 for key in remotes}, {})
        with patch.object(self.mod, "fetch_tips", tips), \
             patch.object(self.mod, "check_ancestry", return_value=None), redirect_stdout(io.StringIO()):
            self.mod.command_plan(args)
        refs = {package["id"]: package["ref"] for package in self.mod.export_lockfile(args.out)}
        return refs, json.loads(moves.read_text())

    def test_plan_lists_the_third_party_repositories_it_moves(self):
        refs, moves = self.plan_with_an_aged_tip_for_theirs()
        self.assertEqual(refs["theirs"], "a" * 40)
        self.assertEqual(moves, [{
            "url": "https://github.com/someone/theirs.git", "branch": "main",
            "previous": "2" * 40, "chosen": "a" * 40, "tip": "f" * 40, "packages": ["theirs"],
        }])

    def test_plan_hold_keeps_a_package_the_cooldown_would_move(self):
        refs, moves = self.plan_with_an_aged_tip_for_theirs(hold=["theirs"])
        self.assertEqual(refs["theirs"], "2" * 40)
        self.assertEqual(moves, [])

    def test_plan_refuses_hold_together_with_take_now(self):
        args = self.plan_args(take_now=["theirs"], hold=["theirs"])
        with self.assertRaises(RuntimeError):
            self.mod.command_plan(args)

    def test_config_pins_reads_use_package_and_elpaca_recipes(self):
        config = pathlib.Path(self.directory.name) / "config.org"
        config.write_text(CONFIG)
        self.assertEqual(self.mod.config_pins(config), {
            "theirs": {"ref": "abcdef12", "tag": None},
            "forked": {"ref": None, "tag": "v2"},
            "tagged": {"ref": None, "tag": "1.0"},
            "absent": {"ref": "release_1", "tag": None},
        })

    def test_config_pins_rejects_conflicting_pins(self):
        config = pathlib.Path(self.directory.name) / "config.org"
        config.write_text(CONFIG + CONFIG.replace('"abcdef12"', '"bbbbbbbb"'))
        with self.assertRaises(RuntimeError):
            self.mod.config_pins(config)

    def test_resolve_pin_keeps_the_recorded_commit_of_an_abbreviated_pin(self):
        package = {"id": "pkg", "ref": "abcdef12" + "0" * 32}
        self.assertEqual(self.mod.resolve_pin(package, {"ref": "abcdef12"}, "url"), package["ref"])
        self.assertEqual(self.mod.resolve_pin(package, {"ref": "c" * 40}, "url"), "c" * 40)
        with self.assertRaises(RuntimeError):
            self.mod.resolve_pin(package, {"ref": "1234567"}, "url")

    def test_resolve_pin_prefers_the_peeled_tag_commit(self):
        advertised = "a\trefs/tags/v2\nb\trefs/tags/v2^{}\n"
        with patch.object(self.mod, "git", return_value=advertised):
            self.assertEqual(self.mod.resolve_pin({"id": "pkg", "ref": "x"}, {"tag": "v2"}, "url"), "b")
        with patch.object(self.mod, "git", return_value=""), self.assertRaises(RuntimeError):
            self.mod.resolve_pin({"id": "pkg", "ref": "x"}, {"ref": "release_1"}, "url")

    def test_plan_builds_config_pins_at_their_pin(self):
        args = self.plan_args(CONFIG.replace('"abcdef12"', '"' + "c" * 40 + '"'))
        tips = lambda remotes: ({key: "f" * 40 for key in remotes}, {})
        with patch.object(self.mod, "fetch_tips", tips), patch.object(self.mod, "git", return_value="d" * 40 + "\trefs/tags/v2\n"), redirect_stdout(io.StringIO()):
            self.mod.command_plan(args)
        refs = {package["id"]: package["ref"] for package in self.mod.export_lockfile(args.out)}
        self.assertEqual(refs["theirs"], "c" * 40)
        self.assertEqual(refs["forked"], "d" * 40)
        self.assertEqual(refs["mine"], "f" * 40)
        self.assertEqual(refs["tagged"], "5" * 40)

    def test_plan_refuses_take_now_for_a_config_pin(self):
        args = self.plan_args(CONFIG.replace('"abcdef12"', '"' + "c" * 40 + '"'), take_now=["theirs"])
        with self.assertRaises(RuntimeError):
            self.mod.command_plan(args)

    def test_plan_holds_third_party_and_advances_own(self):
        args = self.plan_args()
        out = args.out
        tips = lambda remotes: ({key: "f" * 40 for key in remotes}, {})
        with patch.object(self.mod, "fetch_tips", tips), redirect_stdout(io.StringIO()):
            self.mod.command_plan(args)
        refs = {package["id"]: package["ref"] for package in self.mod.export_lockfile(out)}
        self.assertEqual(refs["mine"], "f" * 40)
        self.assertEqual(refs["forked"], "f" * 40)
        self.assertEqual(refs["theirs"], "2" * 40)
        self.assertNotIn("mirrored", refs)
        self.assertEqual(refs["tagged"], "5" * 40)

    def test_verify_build_flags_drift_and_lists_new_packages(self):
        built = pathlib.Path(self.directory.name) / "built.el"
        built.write_text(LOCKFILE.replace("2" * 40, "e" * 40))
        args = Namespace(candidate=self.lockfile, built=built)
        with redirect_stdout(io.StringIO()) as output, self.assertRaises(RuntimeError):
            self.mod.command_verify_build(args)
        self.assertIn("DRIFT: theirs", output.getvalue())


class ReviewMaterialTest(unittest.TestCase):
    """Run `review-material' against a local repository with three commits."""

    def setUp(self):
        self.mod = load_module()
        self.directory = tempfile.TemporaryDirectory()
        self.root = pathlib.Path(self.directory.name)
        self.repo = self.root / "upstream"
        self.repo.mkdir()
        self.git("init", "--quiet", "--initial-branch=main")
        self.commits = [self.commit(text, subject) for text, subject in (
            ("one\n", "Pinned state"),
            ("one\ntwo incoming\n", "Add the incoming line"),
            ("one\n", "Revert the incoming line"),
        )]

    def tearDown(self):
        self.directory.cleanup()

    def git(self, *arguments):
        identity = ["-c", "user.name=Test", "-c", "user.email=test@example.org", "-c", "commit.gpgsign=false"]
        return subprocess.run(
            ["git", *identity, *arguments], cwd=self.repo, check=True, capture_output=True, text=True
        ).stdout.strip()

    def commit(self, text, subject):
        (self.repo / "pkg.el").write_text(text)
        self.git("add", "pkg.el")
        self.git("commit", "--quiet", "-m", subject)
        return self.git("rev-parse", "HEAD")

    def run_review(self, moves):
        moves_file = self.root / "moves.json"
        moves_file.write_text(json.dumps(moves))
        args = Namespace(moves=moves_file, out=self.root / "review")
        with redirect_stdout(io.StringIO()):
            self.mod.command_review_material(args)
        return json.loads((args.out / "index.json").read_text())

    def move(self, **changes):
        return {"url": self.repo.as_uri(), "branch": None, "previous": self.commits[0],
                "chosen": self.commits[1], "tip": self.commits[2], "packages": ["pkg"], **changes}

    def test_writes_the_incoming_diff_and_the_newer_commits(self):
        [entry] = self.run_review([self.move()])
        directory = self.root / "review" / entry["directory"]
        self.assertEqual(entry["directory"], "001-pkg")
        self.assertEqual((entry["incoming_commits"], entry["newer_commits"]), (1, 1))
        self.assertIn("+two incoming", (directory / "incoming.diff").read_text())
        incoming = (directory / "incoming.log").read_text()
        self.assertIn("Add the incoming line", incoming)
        self.assertNotIn("Revert the incoming line", incoming)
        self.assertIn("Revert the incoming line", (directory / "newer.log").read_text())

    def test_a_repository_that_cannot_be_read_fails_the_run(self):
        moves = [self.move(), self.move(url=(self.root / "absent").as_uri(), packages=["gone"])]
        with redirect_stderr(io.StringIO()), self.assertRaises(RuntimeError):
            self.run_review(moves)
        index = json.loads((self.root / "review" / "index.json").read_text())
        self.assertEqual([("error" in entry) for entry in index], [False, True])

    def test_refuses_a_directory_that_already_holds_material(self):
        self.run_review([self.move()])
        with self.assertRaises(RuntimeError):
            self.run_review([self.move()])


if __name__ == "__main__":
    unittest.main()
