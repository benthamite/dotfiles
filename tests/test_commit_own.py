"""Tests for bin/commit-own, in throwaway repos: a bare origin, the shared
checkout `a` where several sessions work, and another person's clone `b`.

Run: python3 -m unittest tests.test_commit_own
"""

import os
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SCRIPT = os.path.join(ROOT, "bin", "commit-own")
HOOKS = os.path.join(ROOT, "claude", "git-hooks")
ENV = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1",
           GIT_AUTHOR_NAME="T", GIT_AUTHOR_EMAIL="t@example.org",
           GIT_COMMITTER_NAME="T", GIT_COMMITTER_EMAIL="t@example.org")
for var in ("CLAUDE_CODE_SESSION_ID", "CODEX_THREAD_ID", "GIT_INDEX_FILE", "GIT_DIR", "COMMIT_OWN_AMEND"):
    ENV.pop(var, None)

LOG = "logs/2026-11-10--pablo.md"
CLOSE = "**Closeout**\n- README: done · refresh: done · tasks: done · committed: no · pushed: no\n"


def entry(time, sid, body="Did a thing."):
    return f"## {time} · Title {sid} · session {sid}\nTranscript: `t`\n\n{body}\n\n{CLOSE}"


def join(*entries):
    return "\n---\n\n".join(entries)


class Repo:
    def __init__(self, path, env=ENV):
        self.path = path
        self.env = env

    def git(self, *args, check=True):
        r = subprocess.run(["git", *args], cwd=self.path, env=self.env, capture_output=True, text=True)
        if check and r.returncode:
            raise AssertionError(f"git {args}: {r.stderr}")
        return r.stdout.strip()

    def run(self, *args):
        return subprocess.run([SCRIPT, *args], cwd=self.path, env=self.env, capture_output=True, text=True)

    def write(self, rel, content):
        p = os.path.join(self.path, rel)
        os.makedirs(os.path.dirname(p), exist_ok=True)
        with open(p, "w", encoding="utf-8") as f:
            f.write(content)

    def read(self, rel):
        with open(os.path.join(self.path, rel), encoding="utf-8") as f:
            return f.read()

    def head(self, rel, rev="HEAD"):
        return self.git("show", f"{rev}:{rel}") + "\n"

    def commit_all(self, msg):
        self.git("add", "-A")
        self.git("commit", "-q", "-m", msg)


class CommitOwnTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        t = self.tmp.name
        subprocess.run(["git", "init", "-q", "--bare", "-b", "main", f"{t}/origin.git"], env=ENV, check=True)
        subprocess.run(["git", "clone", "-q", f"{t}/origin.git", f"{t}/a"], env=ENV, check=True,
                       capture_output=True)
        self.a = Repo(f"{t}/a")
        self.a.write(LOG, entry("09:05", "s1"))
        self.a.write("README.md", "".join(f"line {i}\n" for i in range(1, 21)))
        self.a.write("g.md", "g\n")
        self.a.commit_all("init")
        self.a.git("push", "-q", "origin", "main")
        subprocess.run(["git", "clone", "-q", f"{t}/origin.git", f"{t}/b"], env=ENV, check=True,
                       capture_output=True)
        self.b = Repo(f"{t}/b")

    def tearDown(self):
        self.tmp.cleanup()

    def ok(self, r):
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        return r.stdout

    # --- one session's entry in a shared log --------------------------------------

    def test_log_entry_alone_past_foreign_edits(self):
        """Another session's orphan edit to s1's identical Closeout line and its
        uncommitted s2 entry stay out of s3's commit and stay on disk."""
        orphan = entry("09:05", "s1").replace("committed: no · pushed: no", "committed: yes · pushed: yes")
        wt = join(orphan, entry("15:20", "s2"), entry("15:49", "s3"))
        self.a.write(LOG, wt)
        r = self.a.run("commit", "-m", "docs: close out s3", "--session", "s3", "--log", LOG)
        self.ok(r)
        self.assertEqual(self.a.head(LOG), join(entry("09:05", "s1"), entry("15:49", "s3")))
        self.assertEqual(self.a.read(LOG), wt)
        self.assertEqual(self.a.git("diff", "--cached", "--name-only"), "")
        self.assertEqual(self.a.git("show", "--name-only", "--format=", "HEAD"), LOG)
        self.assertIn("session s1 differs from HEAD", r.stderr)

    def test_no_warning_without_orphans(self):
        self.a.write(LOG, join(entry("09:05", "s1"), entry("15:20", "s2"), entry("15:49", "s3")))
        r = self.a.run("commit", "-m", "c", "--session", "s3", "--log", LOG)
        self.ok(r)
        self.assertNotIn("warning", r.stderr)

    def test_entries_keep_working_tree_order(self):
        wt = join(entry("09:05", "s1"), entry("15:20", "x"), entry("15:49", "b"))
        self.a.write(LOG, wt)
        self.ok(self.a.run("commit", "-m", "b", "--session", "b", "--log", LOG))
        self.assertEqual(self.a.head(LOG), join(entry("09:05", "s1"), entry("15:49", "b")))
        self.ok(self.a.run("commit", "-m", "x", "--session", "x", "--log", LOG))
        self.assertEqual(self.a.head(LOG), wt)
        self.assertEqual(self.a.git("status", "--porcelain"), "")

    def test_retry_updates_entry_in_place_or_does_nothing(self):
        self.a.write(LOG, join(entry("09:05", "s1"), entry("15:49", "s3")))
        self.ok(self.a.run("commit", "-m", "c", "--session", "s3", "--log", LOG))
        out = self.ok(self.a.run("commit", "-m", "c", "--session", "s3", "--log", LOG))
        self.assertIn("nothing to commit", out)
        self.a.write(LOG, join(entry("09:05", "s1"), entry("15:49", "s3", "Did two things.")))
        self.ok(self.a.run("commit", "-m", "c2", "--session", "s3", "--log", LOG))
        self.assertEqual(self.a.head(LOG), self.a.read(LOG))

    def test_new_log_file(self):
        new = "logs/2026-11-11--pablo.md"
        self.a.write(new, join(entry("08:00", "x"), entry("09:00", "s3")))
        self.ok(self.a.run("commit", "-m", "c", "--session", "s3", "--log", new))
        self.assertEqual(self.a.head(new), entry("09:00", "s3"))

    def test_missing_or_repeated_entry_refused(self):
        self.a.write(LOG, join(entry("09:05", "s1"), entry("10:00", "s3"), entry("11:00", "s3")))
        self.assertEqual(self.a.run("commit", "-m", "c", "--session", "s3", "--log", LOG).returncode, 1)
        self.assertEqual(self.a.run("commit", "-m", "c", "--session", "zz", "--log", LOG).returncode, 1)
        self.assertEqual(self.a.git("rev-list", "--count", "HEAD"), "1")

    # --- hunks and paths ----------------------------------------------------------

    def test_own_hunk_only(self):
        lines = self.a.read("README.md").split("\n")
        lines[1] = "line 2 (mine)"
        lines[14] = "line 15 (theirs)"
        self.a.write("README.md", "\n".join(lines))
        out = self.ok(self.a.run("hunks", "README.md"))
        self.assertIn("[1]", out)
        self.assertIn("[2]", out)
        self.ok(self.a.run("commit", "-m", "mine", "README.md:1"))
        head = self.a.head("README.md")
        self.assertIn("line 2 (mine)", head)
        self.assertNotIn("theirs", head)
        self.assertIn("theirs", self.a.read("README.md"))
        self.assertIn("+line 15 (theirs)", self.a.git("diff", "HEAD"))
        self.assertNotIn("mine", self.a.git("diff", "HEAD"))
        self.assertEqual(self.a.git("diff", "--cached", "--name-only"), "")

    def test_paths_from_a_subdirectory(self):
        self.a.write("logs/note.md", "n\n")
        r = subprocess.run([SCRIPT, "commit", "-m", "n", "note.md"], cwd=os.path.join(self.a.path, "logs"),
                           env=ENV, capture_output=True, text=True)
        self.ok(r)
        self.assertEqual(self.a.head("logs/note.md"), "n\n")

    def test_staged_foreign_file_stays_out_and_staged(self):
        self.a.write("theirs.md", "t\n")
        self.a.git("add", "theirs.md")
        self.a.write("mine.md", "m\n")
        out = self.ok(self.a.run("commit", "-m", "m", "mine.md"))
        self.assertEqual(self.a.git("show", "--name-only", "--format=", "HEAD"), "mine.md")
        self.assertEqual(self.a.git("diff", "--cached", "--name-only"), "theirs.md")
        self.assertNotIn("left them staged", out)

    def test_folder(self):
        self.a.write("projects/x/README.md", "x\n")
        self.a.write("projects/x/notes/n.md", "n\n")
        self.a.commit_all("x")
        os.remove(os.path.join(self.a.path, "projects/x/notes/n.md"))
        self.a.write("projects/x/README.md", "x2\n")
        self.a.write("projects/x/new.md", "new\n")
        self.a.write("projects/y.md", "theirs\n")
        self.ok(self.a.run("commit", "-m", "x", "projects/x"))
        self.assertEqual(sorted(self.a.git("show", "--name-only", "--format=", "HEAD").split()),
                         ["projects/x/README.md", "projects/x/new.md", "projects/x/notes/n.md"])
        self.assertEqual(self.a.git("status", "--porcelain"), "?? projects/y.md")

    def test_submodule_pointer(self):
        """A submodule path commits its checked-out commit, not its files."""
        t = self.tmp.name
        subprocess.run(["git", "init", "-q", "-b", "main", f"{t}/sub"], env=ENV, check=True)
        sub = Repo(f"{t}/sub")
        sub.write("f.md", "1\n")
        sub.commit_all("one")
        self.a.git("-c", "protocol.file.allow=always", "submodule", "add", "-q", f"{t}/sub", "ext")
        self.a.git("commit", "-q", "-m", "add ext")
        inner = Repo(os.path.join(self.a.path, "ext"))
        inner.write("f.md", "2\n")
        inner.commit_all("two")
        self.a.write("README.md", "mine\n")
        self.ok(self.a.run("commit", "-m", "bump", "ext"))
        self.assertEqual(self.a.git("ls-tree", "HEAD", "--", "ext").split()[2], inner.git("rev-parse", "HEAD"))
        self.assertEqual(self.a.git("status", "--porcelain"), "M README.md")

    def test_deletion(self):
        os.remove(os.path.join(self.a.path, "g.md"))
        self.ok(self.a.run("commit", "-m", "rm", "g.md"))
        self.assertEqual(self.a.git("ls-tree", "HEAD", "--", "g.md"), "")
        self.assertEqual(self.a.git("status", "--porcelain"), "")

    def test_hook_can_refuse(self):
        hook = os.path.join(self.a.path, ".git/hooks/pre-commit")
        with open(hook, "w") as f:
            f.write("#!/bin/sh\nexit 1\n")
        os.chmod(hook, 0o755)
        self.a.write("mine.md", "m\n")
        self.assertEqual(self.a.run("commit", "-m", "m", "mine.md").returncode, 1)
        self.assertEqual(self.a.git("rev-list", "--count", "HEAD"), "1")

    def test_amend(self):
        self.a.write("mine.md", "1\n")
        self.ok(self.a.run("commit", "-m", "docs: mine", "mine.md"))
        first = self.a.git("rev-parse", "HEAD")
        self.a.write("mine.md", "2\n")
        self.assertEqual(self.a.run("commit", "--amend", "-m", "other", "mine.md").returncode, 1)
        self.ok(self.a.run("commit", "--amend", "-m", "docs: mine", "mine.md"))
        self.assertNotEqual(self.a.git("rev-parse", "HEAD"), first)
        self.assertEqual(self.a.git("rev-parse", "HEAD^"), self.a.git("rev-parse", f"{first}^"))
        self.assertEqual(self.a.head("mine.md"), "2\n")
        self.a.git("push", "-q", "origin", "main")
        self.a.write("mine.md", "3\n")
        self.assertEqual(self.a.run("commit", "--amend", "-m", "docs: mine", "mine.md").returncode, 1)

    # --- a checkout shared with other sessions ------------------------------------

    def test_foreign_staged_file_and_foreign_hunk_in_same_file(self):
        """Another session has a file staged and a hunk in the file this session
        edits; only this session's hunk is committed and theirs stay as they were."""
        self.a.write("theirs.md", "t\n")
        self.a.git("add", "theirs.md")
        lines = self.a.read("README.md").split("\n")
        lines[1] = "line 2 (mine)"
        lines[14] = "line 15 (theirs)"
        self.a.write("README.md", "\n".join(lines))
        wt = self.a.read("README.md")
        self.ok(self.a.run("commit", "-m", "mine", "README.md:1"))
        self.assertEqual(self.a.git("show", "--name-only", "--format=", "HEAD"), "README.md")
        self.assertIn("line 2 (mine)", self.a.head("README.md"))
        self.assertNotIn("theirs", self.a.head("README.md"))
        self.assertEqual(self.a.read("README.md"), wt)
        self.assertEqual(self.a.git("status", "--porcelain").split("\n"), ["M README.md", "A  theirs.md"])
        self.assertEqual(self.a.git("diff", "-U0", "HEAD", "--", "README.md").count("\n+line"), 1)

    def test_foreign_staged_change_to_named_file_stays_staged(self):
        """A path another session staged is committed from the working tree as
        named, and their staged entry is left alone and reported."""
        self.a.write("g.md", "staged by another\n")
        self.a.git("add", "g.md")
        self.a.write("g.md", "mine\n")
        out = self.ok(self.a.run("commit", "-m", "m", "g.md"))
        self.assertIn("left them staged", out)
        self.assertEqual(self.a.head("g.md"), "mine\n")
        self.assertEqual(self.a.git("show", ":g.md"), "staged by another")

    def test_expect_head_refuses_after_another_commit(self):
        seen = self.a.git("rev-parse", "HEAD")
        self.a.write("other.md", "another session's\n")
        self.ok(self.a.run("commit", "-m", "another session", "other.md"))
        moved = self.a.git("rev-parse", "HEAD")
        self.a.write("mine.md", "m\n")
        r = self.a.run("commit", "-m", "m", "--expect-head", seen, "mine.md")
        self.assertEqual(r.returncode, 1)
        self.assertIn("another commit landed since you looked", r.stderr)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), moved)
        self.assertEqual(self.a.git("status", "--porcelain"), "?? mine.md")
        self.ok(self.a.run("commit", "-m", "m", "--expect-head", moved, "mine.md"))
        self.assertEqual(self.a.git("rev-parse", "HEAD^"), moved)

    def test_refuses_when_head_moves_while_the_commit_is_built(self):
        """Another session commits between this commit's start and its end (here,
        from inside the pre-commit hook): refused, nothing of either is lost."""
        hook = os.path.join(self.a.path, ".git/hooks/pre-commit")
        with open(hook, "w") as f:
            f.write("#!/bin/sh\nunset GIT_INDEX_FILE\n"
                    "new=$(git commit-tree -p HEAD -m 'another session' 'HEAD^{tree}')\n"
                    "git update-ref HEAD \"$new\"\n")
        os.chmod(hook, 0o755)
        self.a.write("mine.md", "m\n")
        r = self.a.run("commit", "-m", "m", "mine.md")
        self.assertEqual(r.returncode, 1)
        self.assertIn("another commit landed", r.stderr)
        self.assertEqual(self.a.git("log", "-1", "--format=%s"), "another session")
        self.assertEqual(self.a.git("rev-list", "--count", "HEAD"), "2")
        self.assertEqual(self.a.git("status", "--porcelain"), "?? mine.md")

    def test_amend_refuses_another_sessions_head(self):
        """--amend never rewrites a commit with another subject, as another
        session's commit on top of this session's would be."""
        self.a.write("mine.md", "1\n")
        self.ok(self.a.run("commit", "-m", "docs: mine", "mine.md"))
        self.a.write("other.md", "o\n")
        self.ok(self.a.run("commit", "-m", "docs: another session's", "other.md"))
        top = self.a.git("rev-parse", "HEAD")
        self.a.write("mine.md", "2\n")
        r = self.a.run("commit", "--amend", "-m", "docs: mine", "mine.md")
        self.assertEqual(r.returncode, 1)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), top)

    def test_binary_file_has_no_hunks(self):
        with open(os.path.join(self.a.path, "blob.bin"), "wb") as f:
            f.write(b"a\n\0b\n")
        self.a.commit_all("bin")
        with open(os.path.join(self.a.path, "blob.bin"), "wb") as f:
            f.write(b"a2\n\0b\n")
        r = self.a.run("commit", "-m", "m", "blob.bin:1")
        self.assertEqual(r.returncode, 1)
        self.assertIn("commit it whole", r.stderr)
        self.ok(self.a.run("commit", "-m", "m", "blob.bin"))
        self.assertEqual(self.a.git("status", "--porcelain"), "")

    def test_unborn_branch_refused(self):
        path = os.path.join(self.tmp.name, "fresh")
        subprocess.run(["git", "init", "-q", "-b", "main", path], env=ENV, check=True)
        fresh = Repo(path)
        fresh.write("f.md", "f\n")
        r = fresh.run("commit", "-m", "m", "f.md")
        self.assertEqual(r.returncode, 1)
        self.assertIn("no commit yet", r.stderr)

    @unittest.skipUnless(shutil.which("ssh-keygen"), "needs ssh-keygen")
    def test_signs_when_the_repository_signs_commits(self):
        """`git commit-tree` ignores commit.gpgSign; commit-own must not."""
        key = os.path.join(self.tmp.name, "key")
        subprocess.run(["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", key], check=True)
        self.a.write("unsigned.md", "u\n")
        self.ok(self.a.run("commit", "-m", "unsigned", "unsigned.md"))
        self.assertNotIn("gpgsig", self.a.git("cat-file", "commit", "HEAD"))
        for name, value in (("gpg.format", "ssh"), ("user.signingkey", key + ".pub"), ("commit.gpgsign", "true")):
            self.a.git("config", name, value)
        self.a.write("signed.md", "s\n")
        self.ok(self.a.run("commit", "-m", "signed", "signed.md"))
        self.assertIn("gpgsig", self.a.git("cat-file", "commit", "HEAD"))

    # --- sync ------------------------------------------------------------------------

    def push_from_b(self, rel, content):
        self.b.git("pull", "-q")
        self.b.write(rel, content)
        self.b.commit_all(f"b: {rel}")
        self.b.git("push", "-q", "origin", "main")

    def test_sync_replays_past_dirty_files(self):
        self.push_from_b("f.md", "from upstream\n")
        self.a.write("g.md", "dirty, someone else's\n")
        self.a.write("h.md", "mine\n")
        self.ok(self.a.run("commit", "-m", "mine", "h.md"))
        self.ok(self.a.run("sync"))
        self.assertEqual(self.a.read("f.md"), "from upstream\n")
        self.assertEqual(self.a.read("g.md"), "dirty, someone else's\n")
        self.assertEqual(self.a.git("log", "--format=%s", "-2"), "mine\nb: f.md")
        self.assertEqual(self.a.git("status", "--porcelain"), "M g.md")
        self.a.git("push", "-q", "origin", "main")

    def test_sync_fast_forward_and_up_to_date(self):
        self.push_from_b("f.md", "x\n")
        self.a.write("g.md", "dirty\n")
        self.ok(self.a.run("sync"))
        self.assertEqual(self.a.read("f.md"), "x\n")
        self.assertIn("up to date", self.ok(self.a.run("sync")))

    def test_sync_refuses_to_overwrite_dirty_file(self):
        self.push_from_b("g.md", "from upstream\n")
        self.a.write("g.md", "dirty\n")
        before = self.a.git("rev-parse", "HEAD")
        self.assertEqual(self.a.run("sync").returncode, 1)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), before)
        self.assertEqual(self.a.read("g.md"), "dirty\n")

    def readme(self, changes):
        lines = [f"line {i}\n" for i in range(1, 21)]
        for i, v in changes.items():
            lines[i - 1] = v
        return "".join(lines)

    def test_sync_carries_foreign_edits_across(self):
        self.push_from_b("README.md", self.readme({18: "line 18, upstream\n"}))
        self.a.write("README.md", self.readme({2: "line 2, someone else's\n"}))
        self.a.write("h.md", "mine\n")
        self.ok(self.a.run("commit", "-m", "mine", "h.md"))
        res = self.ok(self.a.run("sync"))
        self.assertIn("carried", res)
        self.assertEqual(self.a.read("README.md"), self.readme({2: "line 2, someone else's\n", 18: "line 18, upstream\n"}))
        self.assertEqual(self.a.head("README.md"), self.readme({18: "line 18, upstream\n"}))
        self.assertEqual(self.a.git("status", "--porcelain"), "M README.md")
        self.assertEqual(self.a.git("log", "--format=%s", "-2"), "mine\nb: README.md")
        backup = os.path.join(self.a.git("rev-parse", "--absolute-git-dir"), "commit-own-carried",
                              self.a.git("rev-parse", "--short", "HEAD"), "README.md")
        with open(backup, encoding="utf-8") as f:
            self.assertEqual(f.read(), self.readme({2: "line 2, someone else's\n"}))

    def test_sync_refuses_overlapping_foreign_edits(self):
        self.push_from_b("README.md", self.readme({5: "line 5, upstream\n"}))
        self.push_from_b("f.md", "x\n")
        edited = self.readme({5: "line 5, someone else's\n"})
        self.a.write("README.md", edited)
        before = self.a.git("rev-parse", "HEAD")
        r = self.a.run("sync")
        self.assertEqual(r.returncode, 1)
        self.assertIn("README.md (the uncommitted edits overlap", r.stderr)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), before)
        self.assertEqual(self.a.read("README.md"), edited)
        self.assertFalse(os.path.exists(os.path.join(self.a.path, "f.md")))

    def test_sync_refuses_staged_foreign_edits(self):
        self.push_from_b("README.md", self.readme({18: "line 18, upstream\n"}))
        edited = self.readme({2: "line 2, staged\n"})
        self.a.write("README.md", edited)
        self.a.git("add", "README.md")
        before = self.a.git("rev-parse", "HEAD")
        r = self.a.run("sync")
        self.assertEqual(r.returncode, 1)
        self.assertIn("README.md (staged)", r.stderr)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), before)
        self.assertEqual(self.a.read("README.md"), edited)
        self.assertEqual(self.a.git("diff", "--cached", "--name-only"), "README.md")

    def test_sync_to_carries_foreign_edits_across(self):
        self.push_from_b("README.md", self.readme({18: "line 18, upstream\n"}))
        self.a.write("README.md", self.readme({2: "line 2, someone else's\n"}))
        self.a.git("fetch", "-q", "origin")
        self.ok(self.a.run("sync", "--to", "origin/main"))
        self.assertEqual(self.a.read("README.md"), self.readme({2: "line 2, someone else's\n", 18: "line 18, upstream\n"}))

    def test_sync_conflict_changes_nothing_then_resolves_with_to(self):
        self.push_from_b("g.md", "upstream's\n")
        self.a.write("g.md", "mine\n")
        self.ok(self.a.run("commit", "-m", "mine", "g.md"))
        mine = self.a.git("rev-parse", "HEAD")
        r = self.a.run("sync")
        self.assertEqual(r.returncode, 1)
        self.assertIn("g.md", r.stderr)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), mine)
        wt = os.path.join(self.tmp.name, "wt")
        self.a.git("worktree", "add", "-q", "--detach", wt, "origin/main")
        w = Repo(wt)
        w.git("cherry-pick", mine, check=False)
        w.write("g.md", "upstream's\nmine\n")
        w.git("add", "g.md")
        w.git("-c", "core.editor=true", "cherry-pick", "--continue")
        self.ok(self.a.run("sync", "--to", w.git("rev-parse", "HEAD")))
        self.assertEqual(self.a.read("g.md"), "upstream's\nmine\n")
        self.a.git("worktree", "remove", wt)
        self.a.git("push", "-q", "origin", "main")

    def test_sync_to_refuses_to_drop_another_sessions_commit(self):
        """A resolution built before another session committed locally must
        not drop that commit."""
        self.push_from_b("g.md", "upstream's\n")
        self.a.write("g.md", "mine\n")
        self.ok(self.a.run("commit", "-m", "mine", "g.md"))
        mine = self.a.git("rev-parse", "HEAD")
        self.assertEqual(self.a.run("sync").returncode, 1)
        wt = os.path.join(self.tmp.name, "wt")
        self.a.git("worktree", "add", "-q", "--detach", wt, "origin/main")
        w = Repo(wt)
        w.git("cherry-pick", mine, check=False)
        w.write("g.md", "upstream's\nmine\n")
        w.git("add", "g.md")
        w.git("-c", "core.editor=true", "cherry-pick", "--continue")
        # Meanwhile another session commits in the shared checkout.
        self.a.write("fin.md", "fin\n")
        self.ok(self.a.run("commit", "-m", "docs: fin record", "fin.md"))
        fin = self.a.git("rev-parse", "HEAD")
        r = self.a.run("sync", "--to", w.git("rev-parse", "HEAD"))
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        self.assertIn("docs: fin record", r.stderr)
        self.assertEqual(self.a.git("rev-parse", "HEAD"), fin)
        self.assertEqual(self.a.read("fin.md"), "fin\n")
        # Rebuilt with that commit too, the resolution goes through.
        w.git("cherry-pick", fin)
        self.ok(self.a.run("sync", "--to", w.git("rev-parse", "HEAD")))
        self.assertEqual(self.a.read("g.md"), "upstream's\nmine\n")
        self.assertEqual(self.a.head("fin.md"), "fin\n")
        self.assertEqual(self.a.git("status", "--porcelain"), "")
        self.a.git("worktree", "remove", wt)


class GlobalHooksTest(unittest.TestCase):
    """commit-own under the global hook directory (claude/git-hooks) in an agent
    session: the documentation gates and the repository's own hooks must judge
    the private index, as they do for `git commit`."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        base = os.path.realpath(self.tmp.name)
        with open(os.path.join(base, "gitconfig"), "w") as f:
            f.write(f"[core]\n\thooksPath = {HOOKS}\n[user]\n\tname = T\n\temail = t@example.org\n")
        env = {k: v for k, v in ENV.items() if not k.startswith("GIT_")}
        env.update(GIT_CONFIG_GLOBAL=os.path.join(base, "gitconfig"), GIT_CONFIG_NOSYSTEM="1",
                   AGENT_ELISP_EVIDENCE_DIR=os.path.join(base, "state"), CLAUDE_CODE_SESSION_ID="s",
                   AGENT_ELISP_EVIDENCE_CHECK_TEMP="1")
        os.mkdir(os.path.join(base, "repo"))
        self.r = Repo(os.path.join(base, "repo"), env)
        self.r.git("init", "-q", "-b", "main")
        self.r.write("claude/hooks/x.sh", "a\n")
        self.r.write("claude/README.org", "a\n")
        self.r.write("notes.md", "a\n")
        self.r.git("add", "-A")
        self.r.git("commit", "-q", "--no-verify", "-m", "init")

    def tearDown(self):
        self.tmp.cleanup()

    def test_gate_blocks_hook_change_without_readme(self):
        self.r.write("claude/hooks/x.sh", "b\n")
        r = self.r.run("commit", "-m", "change", "claude/hooks/x.sh")
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        self.assertIn("claude/README.org", r.stderr)
        self.assertEqual(self.r.git("rev-list", "--count", "HEAD"), "1")

    def test_gate_passes_with_readme(self):
        self.r.write("claude/hooks/x.sh", "b\n")
        self.r.write("claude/README.org", "b\n")
        r = self.r.run("commit", "-m", "change", "claude/hooks/x.sh", "claude/README.org")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.r.git("status", "--porcelain"), "")

    def test_gate_judges_the_private_index_not_the_shared_one(self):
        """Another session's staged hook change does not block this commit, and a
        README staged by another session does not excuse this one's hook change."""
        self.r.write("claude/hooks/x.sh", "theirs\n")
        self.r.git("add", "claude/hooks/x.sh")
        self.r.write("notes.md", "mine\n")
        r = self.r.run("commit", "-m", "notes", "notes.md")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.r.git("show", "--name-only", "--format=", "HEAD"), "notes.md")
        self.r.git("commit", "-q", "--no-verify", "-m", "theirs")
        self.r.write("claude/README.org", "theirs\n")
        self.r.git("add", "claude/README.org")
        self.r.write("claude/hooks/x.sh", "mine\n")
        r = self.r.run("commit", "-m", "change", "claude/hooks/x.sh")
        self.assertEqual(r.returncode, 1, r.stdout + r.stderr)
        self.assertIn("claude/README.org", r.stderr)

    def test_amend_is_judged_against_the_parent(self):
        self.r.write("claude/hooks/x.sh", "b\n")
        self.r.write("claude/README.org", "b\n")
        self.assertEqual(self.r.run("commit", "-m", "change", "claude").returncode, 0)
        self.r.write("claude/hooks/x.sh", "c\n")
        r = self.r.run("commit", "--amend", "-m", "change", "claude/hooks/x.sh")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.r.git("rev-list", "--count", "HEAD"), "2")
        self.assertEqual(self.r.head("claude/hooks/x.sh"), "c\n")

    def test_repository_hooks_run_through_the_dispatcher(self):
        for name, body in (("pre-commit", "git diff --cached --name-only > \"$(git rev-parse --git-dir)/seen\"\n"),
                           ("commit-msg", "grep -q allowed \"$1\"\n")):
            hook = os.path.join(self.r.path, ".git/hooks", name)
            with open(hook, "w") as f:
                f.write("#!/bin/sh\n" + body)
            os.chmod(hook, 0o755)
        self.r.write("other.md", "another session's\n")
        self.r.git("add", "other.md")
        self.r.write("notes.md", "mine\n")
        self.assertEqual(self.r.run("commit", "-m", "refused", "notes.md").returncode, 1)
        self.assertEqual(self.r.git("rev-list", "--count", "HEAD"), "1")
        r = self.r.run("commit", "-m", "allowed", "notes.md")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(self.r.read(".git/seen"), "notes.md\n")


if __name__ == "__main__":
    unittest.main()
