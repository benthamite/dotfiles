"""Tests for bin/midnight-repo-sync, run against real git repositories."""

import importlib.machinery
import importlib.util
import json
import os
import pathlib
import stat
import subprocess
import tempfile
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "bin" / "midnight-repo-sync"


def load_module():
    loader = importlib.machinery.SourceFileLoader("midnight_repo_sync", str(SCRIPT))
    spec = importlib.util.spec_from_loader("midnight_repo_sync", loader)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


GIT_ENV = {
    "GIT_AUTHOR_NAME": "Test",
    "GIT_AUTHOR_EMAIL": "test@example.com",
    "GIT_COMMITTER_NAME": "Test",
    "GIT_COMMITTER_EMAIL": "test@example.com",
    "GIT_CONFIG_GLOBAL": "/dev/null",
    "GIT_CONFIG_NOSYSTEM": "1",
}


def git(cwd, *args):
    env = {**os.environ, **GIT_ENV}
    return subprocess.run(["git", *args], cwd=cwd, env=env, check=True,
                          capture_output=True, text=True).stdout.strip()


class SyncTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()
        self.tmp = tempfile.TemporaryDirectory()
        base = pathlib.Path(self.tmp.name)
        self.remote = base / "remote.git"
        git(base, "init", "-q", "--bare", "-b", "main", str(self.remote))
        self.local = base / "local"
        self.other = base / "other"
        git(base, "clone", "-q", str(self.remote), str(self.local))
        self.write(self.local, "a.txt", "one\n")
        git(self.local, "add", "a.txt")
        git(self.local, "commit", "-q", "-m", "init")
        git(self.local, "push", "-q", "-u", "origin", "main")
        git(base, "clone", "-q", str(self.remote), str(self.other))
        self.failures = base / "state" / "failures.jsonl"
        # A fake heartbeat client that records each call.
        self.calls = base / "calls.log"
        self.heartbeat = base / "heartbeat"
        self.heartbeat.write_text(
            "#!/bin/sh\n"
            f'printf "%s\\n" "$*" >> "{self.calls}"\n'
        )
        self.heartbeat.chmod(self.heartbeat.stat().st_mode | stat.S_IXUSR)
        self.old_env = {k: os.environ.get(k) for k in GIT_ENV}
        os.environ.update(GIT_ENV)

    def tearDown(self):
        for key, value in self.old_env.items():
            if value is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = value
        self.tmp.cleanup()

    def write(self, repo, name, text):
        (repo / name).write_text(text)

    def remote_commit(self, name, text):
        git(self.other, "pull", "-q", "--no-rebase")
        self.write(self.other, name, text)
        git(self.other, "add", name)
        git(self.other, "commit", "-q", "-m", "remote change")
        git(self.other, "push", "-q")

    def run_sync(self, *repos):
        return self.mod.main(["--heartbeat", str(self.heartbeat),
                              "--failures", str(self.failures), *map(str, repos)])

    def failure(self):
        """The one recorded failure, as (job, text)."""
        [line] = self.failures.read_text().splitlines()
        record = json.loads(line)
        self.assertIsInstance(record["at"], float)
        return record["job"], record["text"]

    def calls_text(self):
        return self.calls.read_text() if self.calls.exists() else ""

    def assert_in_sync(self):
        git(self.local, "fetch", "-q")
        self.assertEqual(git(self.local, "rev-list", "--count", "@{u}..HEAD"), "0")
        self.assertEqual(git(self.local, "rev-list", "--count", "HEAD..@{u}"), "0")

    def test_commits_pushes_and_sends_heartbeat(self):
        self.write(self.local, "b.txt", "new\n")
        self.assertEqual(self.run_sync(self.local), 0)
        self.assert_in_sync()
        self.assertEqual(git(self.local, "log", "-1", "--format=%s"), "Midnight update")
        self.assertEqual(self.calls_text(), "send midnight-repo-sync\n")

    def test_merges_a_remote_commit_that_merges_cleanly(self):
        # The 10 Sep 2026 case: a collaborator pushed, so a plain push was
        # rejected as non-fast-forward every night.
        self.remote_commit("c.txt", "theirs\n")
        self.write(self.local, "b.txt", "mine\n")
        self.assertEqual(self.run_sync(self.local), 0)
        self.assert_in_sync()
        self.assertTrue((self.local / "c.txt").exists())
        self.assertEqual(self.calls_text(), "send midnight-repo-sync\n")

    def test_conflict_aborts_the_merge_and_reports(self):
        self.remote_commit("a.txt", "theirs\n")
        self.write(self.local, "a.txt", "mine\n")
        self.assertEqual(self.run_sync(self.local), 0)
        self.assertFalse((self.local / ".git" / "MERGE_HEAD").exists())
        self.assertEqual((self.local / "a.txt").read_text(), "mine\n")
        self.assertEqual(git(self.local, "status", "--porcelain"), "")
        job, text = self.failure()
        self.assertEqual(job, "midnight-repo-sync-local")
        self.assertIn(str(self.local), text)
        self.assertIn("conflict", text)
        self.assertEqual(self.failures.stat().st_mode & 0o777, 0o600)
        # The run itself completed, so its heartbeat is still sent.
        self.assertEqual(self.calls_text(), "send midnight-repo-sync\n")

    def test_rejected_push_is_reported(self):
        hook = self.remote / "hooks" / "pre-receive"
        hook.write_text("#!/bin/sh\necho 'refused by test' >&2\nexit 1\n")
        hook.chmod(0o755)
        self.write(self.local, "b.txt", "new\n")
        self.run_sync(self.local)
        _, text = self.failure()
        self.assertIn("push", text)
        self.assertIn("refused by test", text)

    def test_missing_repository_is_reported(self):
        missing = pathlib.Path(self.tmp.name) / "gone"
        self.write(self.local, "b.txt", "new\n")
        self.run_sync(missing, self.local)
        job, text = self.failure()
        self.assertEqual(job, "midnight-repo-sync-gone")
        self.assertIn(str(missing), text)
        # The other repository is still synced.
        self.assert_in_sync()

    def test_repository_mid_merge_is_left_alone_and_reported(self):
        self.remote_commit("a.txt", "theirs\n")
        self.write(self.local, "a.txt", "mine\n")
        git(self.local, "commit", "-q", "-am", "mine")
        git(self.local, "fetch", "-q")
        subprocess.run(["git", "merge", "@{u}"], cwd=self.local, capture_output=True)
        self.assertTrue((self.local / ".git" / "MERGE_HEAD").exists())
        self.run_sync(self.local)
        self.assertTrue((self.local / ".git" / "MERGE_HEAD").exists())
        self.assertIn("in the middle of", self.failure()[1])

    def test_unrecorded_failure_withholds_heartbeat_and_fails(self):
        self.failures = pathlib.Path("/dev/null/failures.jsonl")
        missing = pathlib.Path(self.tmp.name) / "gone"
        self.write(self.local, "b.txt", "new\n")
        self.assertNotEqual(self.run_sync(missing, self.local), 0)
        self.assertEqual(self.calls_text(), "")
        # The other repository is still synced.
        self.assert_in_sync()


if __name__ == "__main__":
    unittest.main()
