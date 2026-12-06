"""Tests of the session-learning helper: record rules, clusters, digest, resolve."""
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
HELPERS = {tool: ROOT / tool / "skills/session-learning-capture/scripts/learning-record"
           for tool in ("claude", "codex")}


def record(session, date, *candidates):
    text = f"# Session learnings: claude {session}\n\nCaptured: {date}\nProject: fixture\nCoverage: complete\n"
    for slug, value in candidates:
        text += (f"\n## Title for {slug}\n\n**Mechanism:** {slug}\n**Target:** claude/skills/x/SKILL.md\n"
                 f"**Observed:** something happened\n**Proposed change:** change the thing\n"
                 f"**Evidence:** commit abc\n**Value:** {value}\n")
    return text


class LearningRecordTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="session-learning-")
        self.addCleanup(temp.cleanup)
        self.base = Path(temp.name).resolve() / "learnings"
        self.inbox = self.base / "inbox"
        self.inbox.mkdir(parents=True)
        (self.base / "archive").mkdir()
        self.drafts = Path(temp.name).resolve() / "drafts"
        self.drafts.mkdir()
        self.env = {**os.environ, "SESSION_LEARNING_INBOX": str(self.inbox)}

    def run_helper(self, *args, tool="claude"):
        return subprocess.run([str(HELPERS[tool]), *args], capture_output=True, text=True,
                              timeout=30, env=self.env)

    def publish(self, session, date, *candidates):
        draft = self.drafts / f"{session}.md"
        draft.write_text(record(session, date, *candidates))
        return self.run_helper("publish", f"claude-{session}", str(draft))

    def test_helpers_match(self):
        for name in ("learning-record", "learning_clusters.py"):
            self.assertEqual((HELPERS["claude"].parent / name).read_text(),
                             (HELPERS["codex"].parent / name).read_text())

    def test_publish_and_show(self):
        result = self.publish("session-aaaa", "2026-12-07", ("guard-blocks-prose", 70))
        self.assertEqual(result.returncode, 0, result.stderr)
        shown = self.run_helper("show", "claude-session-aaaa")
        self.assertIn("guard-blocks-prose", shown.stdout)

    def test_publish_refuses_three_candidates(self):
        result = self.publish("session-aaaa", "2026-12-07", ("a-b", 70), ("c-d", 70), ("e-f", 70))
        self.assertEqual(result.returncode, 6)
        self.assertIn("limit is 2", result.stderr)
        self.assertFalse(list(self.inbox.glob("*.md")))

    def test_low_value_needs_a_known_mechanism(self):
        self.assertEqual(self.publish("session-aaaa", "2026-12-07", ("new-thing", 40)).returncode, 6)
        self.assertEqual(self.publish("session-bbbb", "2026-12-07", ("new-thing", 70)).returncode, 0)
        self.assertEqual(self.publish("session-cccc", "2026-12-08", ("new-thing", 40)).returncode, 0)

    def test_publish_refuses_missing_field_and_bad_slug(self):
        draft = self.drafts / "bad.md"
        draft.write_text(record("session-aaaa", "2026-12-07", ("Bad Slug", 70)).replace("**Evidence:** commit abc\n", ""))
        result = self.run_helper("publish", "claude-session-aaaa", str(draft))
        self.assertEqual(result.returncode, 6)
        self.assertIn("missing **Evidence:**", result.stderr)
        self.assertIn("not a lowercase hyphenated slug", result.stderr)

    def test_clusters_count_sessions_and_find(self):
        self.publish("session-aaaa", "2026-12-07", ("guard-blocks-prose", 70))
        self.publish("session-bbbb", "2026-12-08", ("guard-blocks-prose", 65), ("other-thing", 85))
        listing = self.run_helper("list").stdout.splitlines()
        self.assertTrue(listing[0].startswith("guard-blocks-prose  [open, 2 session(s), value 70]"))
        self.assertIn("other-thing", listing[1])
        found = self.run_helper("find", "PROSE").stdout
        self.assertIn("guard-blocks-prose", found)
        self.assertNotIn("other-thing", found)
        self.assertIn("session-aaaa", self.run_helper("cluster", "guard-blocks-prose").stdout)

    def test_digest_shows_only_new_or_grown_clusters(self):
        self.publish("session-aaaa", "2026-12-07", ("guard-blocks-prose", 70))
        self.assertIn("nothing new", self.run_helper("digest").stdout)  # one session, value < 80
        self.publish("session-bbbb", "2026-12-08", ("guard-blocks-prose", 65))
        self.assertIn("guard-blocks-prose", self.run_helper("digest").stdout)
        # The state advances only on --send; simulate a sent digest.
        (self.base / "digest-state.json").write_text(json.dumps({"guard-blocks-prose": 2}))
        self.assertIn("nothing new", self.run_helper("digest").stdout)
        self.publish("session-cccc", "2026-12-09", ("guard-blocks-prose", 65))
        self.assertIn("3 session(s)", self.run_helper("digest").stdout)

    def test_resolve_archives_and_recurrence_reopens(self):
        self.publish("session-aaaa", "2026-12-07", ("guard-blocks-prose", 70), ("other-thing", 85))
        self.publish("session-bbbb", "2026-12-08", ("guard-blocks-prose", 65))
        result = self.run_helper("resolve", "guard-blocks-prose", "--status", "implemented", "--note", "commit x")
        self.assertIn("1 record(s) archived", result.stdout)  # aaaa still has an open mechanism
        self.assertTrue((self.inbox / "claude-session-aaaa.md").exists())
        self.assertEqual(len(list((self.base / "archive").glob("*/claude-session-bbbb.md"))), 1)
        self.assertNotIn("guard-blocks-prose", self.run_helper("list").stdout)
        self.publish("session-dddd", "2099-01-01", ("guard-blocks-prose", 30))
        self.assertIn("guard-blocks-prose  [recurred after fix, 1 session(s)",
                      self.run_helper("list").stdout.splitlines()[0])
        self.assertIn("recurred after fix", self.run_helper("digest").stdout)

    def test_rejected_reopens_after_three_sessions(self):
        self.publish("session-aaaa", "2026-12-07", ("some-idea", 70))
        self.run_helper("resolve", "some-idea", "--status", "rejected")
        for number in (1, 2):
            self.publish(f"session-later{number}", "2099-01-01", ("some-idea", 30))
        self.assertNotIn("some-idea", self.run_helper("list").stdout)
        self.publish("session-later3", "2099-01-01", ("some-idea", 30))
        self.assertIn("recurred after rejection", self.run_helper("list").stdout)


if __name__ == "__main__":
    unittest.main()
