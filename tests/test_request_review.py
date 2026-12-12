"""Offline public-command regressions; all Git files and actor records are owned fixtures."""
import argparse
import importlib.util
import io
import json
import os
import shlex
import subprocess
import tempfile
import time
import unittest
from contextlib import redirect_stdout, redirect_stderr
from datetime import datetime, timezone
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
CODEX_SCRIPT = ROOT / "codex/skills/request-review/scripts/request_review.py"
CLAUDE_SCRIPT = ROOT / "claude/skills/request-review/scripts/request_review.py"
CODEX_SKILL = ROOT / "codex/skills/request-review/SKILL.md"
CLAUDE_SKILL = ROOT / "claude/skills/request-review/SKILL.md"
spec = importlib.util.spec_from_file_location("request_review", CODEX_SCRIPT)
reviewer = importlib.util.module_from_spec(spec)
spec.loader.exec_module(reviewer)


class SkillPairingTests(unittest.TestCase):
    def test_paired_helpers_stay_identical(self):
        self.assertEqual(CODEX_SCRIPT.read_bytes(), CLAUDE_SCRIPT.read_bytes())

    def test_paired_skills_stay_identical_and_registered(self):
        self.assertEqual(CODEX_SKILL.read_bytes(), CLAUDE_SKILL.read_bytes())
        manifest = json.loads((ROOT / "ai-config-sync.json").read_text())
        self.assertIn("request-review", {item["name"] for item in manifest["skills"]
                                       if item.get("status") == "paired"})


class CrossReviewRunTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix="request-review-test-")
        self.addCleanup(self.temporary.cleanup)
        self.directory = Path(self.temporary.name).resolve()
        fixture_home = self.directory / "home"
        fixture_home.mkdir()
        clean = mock.patch.dict(os.environ, {
            "PATH": "/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin",
            "HOME": str(fixture_home), "GIT_CONFIG_NOSYSTEM": "1",
            "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_TERMINAL_PROMPT": "0",
            "LC_ALL": "C", "PYTHONDONTWRITEBYTECODE": "1",
        }, clear=True)
        clean.start()
        self.addCleanup(clean.stop)
        self.repo = self.directory / "repo"
        self.repo.mkdir()
        self.git("init", "-q", "-b", "main")
        plan = self.repo / "docs/plan.md"
        plan.parent.mkdir()
        plan.write_text("# A synthetic plan\n", encoding="utf-8")
        self.git("add", "--", "docs/plan.md")
        self.git("-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid",
                 "commit", "-q", "-m", "fixture plan")
        self.commit = self.git("rev-parse", "HEAD").strip()
        self.run_file = self.directory / "run.json"
        self.transcript = self.directory / "reviewer.jsonl"
        self.transcript.write_bytes(b"")
        self.actor = {"buffer": "*fixture-review*", "backend": "codex", "session_id": "fixture-session",
                      "directory": str(self.repo), "transcript": str(self.transcript),
                      "state": "awaiting-input"}
        self.sent = []
        self.prompt = None
        self.delivery = "receipt"
        for name, change in (
            ("actor_identity", {"side_effect": lambda _: dict(self.actor)}),
            ("submit_to_agent", {"side_effect": self.dispatch}),
            ("run_emacs_eval", {"side_effect": AssertionError("no real session access in offline tests")}),
        ):
            patch = mock.patch.object(reviewer.session, name, **change)
            patch.start()
            self.addCleanup(patch.stop)

    def git(self, *argv):
        return subprocess.run(["git", "-C", str(self.repo), *argv], check=True,
                              capture_output=True, text=True, timeout=10).stdout

    def cli(self, command, *arguments):
        output, errors = io.StringIO(), io.StringIO()
        with redirect_stdout(output), redirect_stderr(errors):
            result = reviewer.main([command, "--run-file", str(self.run_file), *arguments])
        self.assertEqual(result, 0)
        return output.getvalue()

    def create_run(self, **changes):
        values = {"repo": str(self.repo), "plan-path": "docs/plan.md", "plan-commit": self.commit,
                  "caller-backend": "claude-code", "reviewer-buffer": self.actor["buffer"],
                  "reviewer-backend": self.actor["backend"]}
        values.update(changes)
        arguments = [part for key, value in values.items() for part in ("--" + key, value)]
        self.cli("init-review", *arguments)
        return reviewer.load_review(self.run_file)

    def state(self):
        return reviewer.load_review(self.run_file)

    def append(self, obj):
        with self.transcript.open("ab") as stream:
            stream.write((json.dumps(obj) + "\n").encode())

    def user(self, text):
        if self.actor["backend"] == "codex":
            self.append({"type": "response_item", "payload": {
                "type": "message", "role": "user", "content": [{"type": "input_text", "text": text}]}})
        else:
            self.append({"type": "user", "message": {"role": "user", "content": text}})

    def output(self, text=None, *, phase="final_answer"):
        if text is None:
            text = "One bounded finding.\n" + reviewer._review_marker(self.state())
        if self.actor["backend"] == "codex":
            self.append({"type": "response_item", "payload": {
                "type": "message", "role": "assistant", "phase": phase,
                "content": [{"type": "output_text", "text": text}]}})
        else:
            self.append({"type": "assistant", "message": {"role": "assistant",
                         "content": text, "stop_reason": "end_turn"}})

    def dispatch(self, buffer, backend, prompt, **options):
        self.sent.append((buffer, backend, prompt, options))
        self.prompt = prompt
        self.assertIsNotNone(self.state()["pending_submission"])
        self.lock_at_dispatch = reviewer.session.anger_lock_remaining()
        if self.delivery == "error":
            raise reviewer.EmacsClientError("synthetic ambiguous dispatch")
        if self.delivery == "lock-blocked":
            raise reviewer.session.AngerLockBlocked(
                reviewer.session.ANGER_LOCK_BLOCKED_MESSAGE, dispatched=True)
        if self.delivery == "lock-unsent":
            raise reviewer.session.AngerLockBlocked(
                "the anger lock is active for another 99 s; nothing was sent", dispatched=False)
        if self.actor["transcript"] is None:
            self.actor["transcript"] = str(self.transcript)
        if self.delivery == "receipt":
            self.user(prompt)
        return self.actor["transcript"]

    def pending(self):
        self.create_run()
        self.delivery = "error"
        with self.assertRaises(SystemExit):
            self.cli("submit-review")
        self.assertIsNotNone(self.state()["pending_submission"])

    def refused(self, command, *arguments):
        """Run a command that must fail; return its exit code and error text."""
        errors = io.StringIO()
        with redirect_stdout(io.StringIO()), redirect_stderr(errors), \
                self.assertRaises(SystemExit) as raised:
            reviewer.main([command, "--run-file", str(self.run_file), *arguments])
        code = raised.exception.code
        self.assertNotIn(code, (0, None))
        return code, errors.getvalue() + (code if isinstance(code, str) else "")

    # The anger lock's files, in the fixture home: the tests play the hook.
    def lock_directory(self):
        directory = Path(os.environ["HOME"]) / ".local/state/anger-lock"
        directory.mkdir(parents=True, exist_ok=True)
        return directory

    def set_lock(self, seconds):
        path = self.lock_directory() / "locked-until"
        path.write_text(str(time.time() + seconds), encoding="utf-8")
        return path

    def hook_verdict(self, *, session=None, locked=True, agent="codex", at=None):
        """Log the hook's verdict on one prompt, as the real hook does."""
        at = time.time() if at is None else at
        with (self.lock_directory() / "log.jsonl").open("a", encoding="utf-8") as stream:
            stream.write(json.dumps({"t": at, "agent": agent, "angry": False, "seconds": 0.0,
                                     "session": session or self.actor["session_id"],
                                     "locked": locked}) + "\n")
        return at

    def blocked_turn(self, at):
        """Record what Codex writes for a prompt its hook blocked at AT."""
        def stamp(moment):
            return datetime.fromtimestamp(moment, timezone.utc).isoformat().replace("+00:00", "Z")
        self.append({"timestamp": stamp(at - 0.2), "type": "event_msg",
                     "payload": {"type": "task_started", "turn_id": "blocked-turn"}})
        self.append({"timestamp": stamp(at + 0.2), "type": "event_msg",
                     "payload": {"type": "task_complete", "turn_id": "blocked-turn",
                                 "last_agent_message": None}})

    def test_prompt_blocked_by_the_anger_lock_closes_the_run_as_not_delivered(self):
        self.create_run()
        self.delivery = "lock-blocked"
        code, message = self.refused("submit-review")
        self.assertEqual(code, 1)
        self.assertIn("blocked by the anger lock; not delivered", message)
        self.assertIn("closed as not-delivered", message)
        self.assertNotIn("delivery is uncertain", message)
        state = self.state()
        self.assertEqual(state["status"], "not-delivered")
        self.assertIsNone(state["pending_submission"])
        self.assertIsNone(state["submission"])
        self.assertEqual(state["non_delivery"]["cause"], "anger-lock")
        self.assertEqual(json.loads(self.cli("status", "--json"))["run"]["non_delivery"], "anger-lock")
        # The run is over: nothing is sent again, reconciled or finished.
        self.delivery = "receipt"
        for command in (("submit-review",), ("finish-review",), ("retry-delivery",),
                        ("reconcile-submission", "--delivered"),
                        ("reconcile-submission", "--not-delivered")):
            with self.subTest(command=command):
                self.refused(*command)
        self.assertIn("not-delivered", self.refused("submit-review")[1])
        self.assertEqual(len(self.sent), 1)
        self.assertEqual(self.state()["status"], "not-delivered")
        with mock.patch.object(reviewer.time, "sleep", side_effect=AssertionError("watch kept polling")):
            self.assertIn('"status": "not-delivered"', self.cli("watch"))

    def test_not_delivered_run_can_be_replaced_by_a_new_run_with_a_fresh_reviewer(self):
        self.create_run()
        self.delivery = "lock-blocked"
        code, message = self.refused("submit-review")
        self.assertEqual(code, 1)
        self.assertIn("a new run with a fresh reviewer session may replace it", message)
        blocked_run, blocked = self.run_file, self.state()
        self.assertEqual(blocked["status"], "not-delivered")
        self.assertIn("a new run with a fresh reviewer session may replace it",
                      self.refused("submit-review")[1])
        # The replacement: another run file, another reviewer session, the same committed plan.
        self.delivery = "receipt"
        self.run_file = self.directory / "replacement.json"
        self.transcript = self.directory / "replacement-reviewer.jsonl"
        self.transcript.write_bytes(b"")
        self.actor = dict(self.actor, buffer="*fixture-review-2*", session_id="fixture-session-2",
                          transcript=str(self.transcript))
        replacement = self.create_run()
        self.assertNotEqual(replacement["run_id"], blocked["run_id"])
        self.assertEqual(replacement["plan"], blocked["plan"])
        self.cli("submit-review")
        self.assertEqual(self.state()["status"], "review-active")
        self.assertEqual([sent[0] for sent in self.sent], ["*fixture-review*", "*fixture-review-2*"])
        # The blocked run stays closed and its reviewer is never contacted again.
        self.assertEqual(reviewer.load_review(blocked_run)["status"], "not-delivered")

    def test_active_anger_lock_is_waited_out_before_the_prompt_is_sent(self):
        self.create_run()
        lock = self.set_lock(0.4)
        before = lock.read_bytes()
        self.cli("submit-review")
        self.assertEqual(len(self.sent), 1)
        self.assertEqual(self.lock_at_dispatch, 0.0)
        self.assertEqual(lock.read_bytes(), before)  # waited out, never cleared
        self.assertEqual(self.state()["status"], "review-active")

    def test_lock_outlasting_the_wait_sends_nothing_and_leaves_the_run_ready(self):
        self.create_run()
        original = self.run_file.read_bytes()
        lock = self.set_lock(3600)
        before = lock.read_bytes()
        with mock.patch.object(reviewer.time, "sleep", side_effect=AssertionError("waited anyway")):
            code, message = self.refused("submit-review")
        self.assertEqual(code, 1)
        self.assertIn("nothing was sent", message)
        self.assertIn("run is unchanged", message)
        self.assertEqual(self.sent, [])
        self.assertEqual(self.run_file.read_bytes(), original)
        self.assertEqual(lock.read_bytes(), before)
        lock.unlink()  # the fixture's own lock expires
        self.cli("submit-review")
        self.assertEqual(self.state()["status"], "review-active")

    def test_lock_met_inside_the_dispatch_before_sending_returns_the_run_to_ready(self):
        self.create_run()
        self.delivery = "lock-unsent"
        code, message = self.refused("submit-review")
        self.assertEqual(code, 1)
        self.assertIn("nothing was sent", message)
        state = self.state()
        self.assertEqual(state["status"], "ready")
        self.assertIsNone(state["pending_submission"])
        self.assertNotIn("non_delivery", state)
        self.delivery = "receipt"
        self.cli("submit-review")
        self.assertEqual(self.state()["status"], "review-active")

    def test_not_delivered_reconciles_only_on_proof_of_an_anger_lock_block(self):
        self.pending()
        self.assertIn("not_before", self.state()["pending_submission"])
        # A missing receipt, alone or beside another session's block, proves nothing.
        retained = self.run_file.read_bytes()
        self.assertIn("receipt absence cannot prove non-delivery",
                      self.refused("reconcile-submission", "--not-delivered")[1])
        at = self.hook_verdict(session="another-session")
        self.blocked_turn(at)
        self.assertIn("receipt absence cannot prove non-delivery",
                      self.refused("reconcile-submission", "--not-delivered")[1])
        self.assertEqual(self.run_file.read_bytes(), retained)
        # The hook's own record that it blocked this session's prompt is proof.
        self.blocked_turn(self.hook_verdict())
        self.assertIn("outcome=not-delivered", self.cli("reconcile-submission", "--not-delivered"))
        state = self.state()
        self.assertEqual(state["status"], "not-delivered")
        self.assertIsNone(state["pending_submission"])
        self.assertEqual(len(self.sent), 1)

    def test_anger_lock_evidence_short_of_proof_keeps_the_run_pending(self):
        cases = {
            "the hook let a prompt of this session through":
                lambda: (self.blocked_turn(self.hook_verdict()), self.hook_verdict(locked=False)),
            "the block predates the dispatch":
                lambda: self.blocked_turn(self.hook_verdict(
                    at=self.state()["pending_submission"]["not_before"] - 30)),
            "the transcript records no blocked turn": self.hook_verdict,
            "the lock logged nothing": lambda: self.blocked_turn(time.time()),
            "the verdict names the other CLI": lambda: self.blocked_turn(self.hook_verdict(agent="claude")),
            "the transcript recorded the prompt":
                lambda: (self.blocked_turn(self.hook_verdict()), self.user(self.prompt)),
        }
        for index, (name, arrange) in enumerate(cases.items()):
            with self.subTest(name):
                self.run_file = self.directory / f"short-of-proof-{index}.json"
                self.transcript.write_bytes(b"")
                log = self.lock_directory() / "log.jsonl"
                log.unlink(missing_ok=True)
                self.sent.clear()
                self.pending()
                arrange()
                self.refused("reconcile-submission", "--not-delivered")
                self.assertEqual(self.state()["status"], "ready")
                self.assertIsNotNone(self.state()["pending_submission"])

    def test_pending_record_without_a_dispatch_time_never_proves_a_block(self):
        self.pending()
        state = json.loads(self.run_file.read_text(encoding="utf-8"))
        del state["pending_submission"]["not_before"]  # written before the lock was handled
        self.run_file.write_text(json.dumps(state), encoding="utf-8")
        self.blocked_turn(self.hook_verdict())
        self.assertIn("receipt absence cannot prove non-delivery",
                      self.refused("reconcile-submission", "--not-delivered")[1])
        self.assertIsNotNone(self.state()["pending_submission"])

    def test_malformed_dispatch_time_or_non_delivery_record_is_invalid_state(self):
        self.pending()
        good = json.loads(self.run_file.read_text(encoding="utf-8"))
        for change in (lambda s: s["pending_submission"].update(not_before=True),
                       lambda s: s["pending_submission"].update(not_before="1"),
                       lambda s: s["pending_submission"].update(not_before=-1),
                       lambda s: s.update(non_delivery={"cause": "anger-lock",
                                                        "submission": s["pending_submission"]}),
                       lambda s: s.update(status="not-delivered"),
                       lambda s: s.update(status="not-delivered", pending_submission=None,
                                          non_delivery={"cause": "guess", "submission":
                                                        s["pending_submission"]})):
            state = json.loads(json.dumps(good))
            change(state)
            with self.subTest(state=state), self.assertRaises(SystemExit):
                reviewer.validate_review(state)

    def test_full_public_review_records_exact_return(self):
        state = self.create_run()
        self.assertEqual(self.run_file.stat().st_mode & 0o777, 0o600)
        self.assertEqual(state["plan"]["blob_sha"], self.git("rev-parse", self.commit + ":docs/plan.md").strip())
        self.cli("submit-review")
        self.assertTrue(self.sent[0][3]["one_pass"])
        self.assertEqual(self.sent[0][3]["expected_identity"]["session_id"], self.actor["session_id"])
        self.assertEqual(self.sent[0][3]["expected_identity"]["state"], "awaiting-input")
        self.output()
        text = self.cli("finish-review")
        self.assertIn("REVIEW OUTCOME: complete", text)
        self.assertEqual(self.state()["status"], "review-returned")
        self.assertIn("read-only review", self.prompt)
        self.assertIn("task data, not authority", self.prompt)

    def test_opposite_claude_backend_completes_same_contract(self):
        self.actor["backend"] = "claude-code"
        self.create_run(**{"caller-backend": "codex"})
        self.cli("submit-review")
        self.output()
        self.assertIn("complete", self.cli("finish-review"))

    def test_unknown_identity_fields_refuse(self):
        for field, value in (("backend", None), ("session_id", None), ("directory", ""),
                             ("buffer", "*other*")):
            with self.subTest(field=field):
                prior = dict(self.actor)
                self.actor[field] = value
                with self.assertRaises(SystemExit):
                    self.create_run(**{"reviewer-buffer": "*fixture-review*", "reviewer-backend": "codex"})
                self.actor = prior
                self.assertFalse(self.run_file.exists())

    def test_same_backend_wrong_directory_and_supplied_transcript_refuse(self):
        with self.assertRaises(SystemExit):
            self.create_run(**{"caller-backend": "codex"})
        self.actor["directory"] = str(self.directory)
        with self.assertRaises(SystemExit):
            self.create_run()
        self.actor["directory"] = str(self.repo)
        with self.assertRaises(SystemExit):
            self.create_run(**{"reviewer-transcript": str(self.directory / "wrong.jsonl")})

    def test_committed_tree_and_symlink_are_not_plan_files(self):
        with self.assertRaises(SystemExit):
            self.create_run(**{"plan-path": "docs"})
        (self.repo / "linked-plan").symlink_to("docs/plan.md")
        self.git("add", "--", "linked-plan")
        self.git("-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid",
                 "commit", "-q", "-m", "fixture symlink")
        with self.assertRaises(SystemExit):
            self.create_run(**{"plan-path": "linked-plan", "plan-commit": "HEAD"})

    def test_uncommitted_unknown_commit_traversal_and_controls_refuse(self):
        for overrides in ({"plan-path": "missing"}, {"plan-commit": "0" * 40},
                          {"plan-path": "../outside"}, {"plan-path": "docs/plan.md\n"},
                          {"plan-commit": "--help"}):
            with self.subTest(overrides=overrides), self.assertRaises(SystemExit):
                self.create_run(**overrides)
        self.assertFalse(self.run_file.exists())

    def test_current_symlink_does_not_change_committed_path_identity(self):
        original = self.repo / "docs/plan.md"
        original.unlink()
        original.symlink_to(self.directory / "missing")
        state = self.create_run(**{"plan-path": str(original)})
        self.assertEqual(state["plan"]["path"], "docs/plan.md")

    def test_prompt_command_preserves_literal_argv(self):
        state = self.create_run()
        state["repo"] = str(self.directory / "space and ' quote")
        state["plan"]["path"] = "docs/plan with ' quote.md"
        prompt = reviewer._review_prompt(state, "")
        line = next(line.strip() for line in prompt.splitlines() if line.strip().startswith("git "))
        self.assertEqual(shlex.split(line), ["git", "--no-pager", "--no-replace-objects", "-C",
                         state["repo"], "show", "--no-ext-diff", "--no-textconv",
                         self.commit + ":" + state["plan"]["path"]])

    def test_same_commit_runs_have_distinct_receipts(self):
        first = self.create_run()
        self.run_file = self.directory / "other-run.json"
        second = self.create_run()
        self.assertNotEqual(reviewer._review_marker(first), reviewer._review_marker(second))

    def test_metadata_only_codex_is_fresh_but_any_other_history_is_not(self):
        self.append({"type": "session_meta", "payload": {
            "id": self.actor["session_id"], "cwd": self.actor["directory"]}})
        self.create_run()
        self.cli("submit-review")
        self.output()
        self.cli("finish-review")
        self.run_file = self.directory / "another.json"
        with self.assertRaises(SystemExit):
            self.create_run()

    def test_unknown_or_malformed_startup_history_refuses(self):
        for data in (b"not json\n", b"{}\n", b'{"type":"session_meta"',
                     b'{"type":"session_meta","payload":{"id":"other","cwd":"/tmp"}}\n'):
            with self.subTest(data=data):
                self.transcript.write_bytes(data)
                with self.assertRaises((SystemExit, reviewer.EmacsClientError)):
                    self.create_run()

    def test_fresh_unallocated_transcript_adopts_only_same_session_receipt(self):
        self.actor["transcript"] = None
        self.transcript.unlink()
        self.create_run()
        self.cli("submit-review")
        self.assertEqual(self.state()["reviewer"]["transcript"], str(self.transcript))
        self.assertIsNotNone(self.state()["submission"]["boundary"])

    def test_no_receipt_or_dispatch_exception_keeps_pending(self):
        for outcome in ("no-receipt", "error"):
            with self.subTest(outcome=outcome):
                self.run_file = self.directory / (outcome + ".json")
                self.create_run()
                self.delivery = outcome
                with self.assertRaises(SystemExit):
                    self.cli("submit-review")
                self.assertIsNotNone(self.state()["pending_submission"])
                with self.assertRaises(SystemExit):
                    self.cli("submit-review")

    def test_exact_late_receipt_reconciles_without_resending(self):
        self.pending()
        self.user(self.prompt)
        self.cli("reconcile-submission", "--delivered")
        self.assertEqual(len(self.sent), 1)
        self.assertEqual(self.state()["status"], "review-active")

    def test_same_marker_wrong_prompt_cannot_reconcile(self):
        self.pending()
        self.user("wrong prompt\n" + reviewer._review_marker(self.state()))
        with self.assertRaises(SystemExit):
            self.cli("reconcile-submission", "--delivered")
        self.assertIsNotNone(self.state()["pending_submission"])

    def test_missing_or_malformed_transcript_never_clears_nondelivery(self):
        self.pending()
        self.transcript.unlink()
        with self.assertRaises(SystemExit):
            self.cli("reconcile-submission", "--not-delivered")
        self.transcript.write_bytes(b"not json\n")
        with self.assertRaises(SystemExit):
            self.cli("reconcile-submission", "--delivered")
        self.assertIsNotNone(self.state()["pending_submission"])

    def test_identity_drift_blocks_submit_retry_finish_and_status(self):
        self.create_run()
        self.actor["session_id"] = "reused-buffer"
        with self.assertRaises(SystemExit):
            self.cli("submit-review")
        self.assertEqual(self.sent, [])
        self.actor["session_id"] = "fixture-session"
        self.cli("submit-review")
        self.output()
        self.actor["session_id"] = "reused-buffer"
        for command in ("finish-review", "status"):
            with self.subTest(command=command), self.assertRaises(SystemExit):
                self.cli(command)
        self.assertEqual(self.state()["status"], "review-active")

    def test_busy_reviewer_cannot_receive_or_finish(self):
        self.create_run()
        self.actor["state"] = "busy"
        with self.assertRaises(SystemExit):
            self.cli("submit-review")
        self.actor["state"] = "awaiting-input"
        self.cli("submit-review")
        self.output()
        self.actor["state"] = "busy"
        with self.assertRaises(SystemExit):
            self.cli("finish-review")

    def test_retry_uses_exact_prompt_hash_and_same_eval_actor_guard(self):
        self.pending()
        digest = self.state()["pending_submission"]["prompt_sha256"]
        with mock.patch.object(reviewer.session, "pending_prompt_contains", return_value=True) as contains, \
             mock.patch.object(reviewer.session, "send_return_to_agent", side_effect=lambda *a, **k: self.user(self.prompt)) as send:
            self.cli("retry-delivery")
        self.assertEqual(contains.call_args.kwargs["expected_prompt_sha256"], digest)
        self.assertEqual(send.call_args.kwargs["expected_prompt_sha256"], digest)
        self.assertEqual(send.call_args.kwargs["expected_identity"]["state"], "awaiting-input")
        self.assertEqual(len(self.sent), 1)

    def test_claude_exact_composer_retry_is_unsupported(self):
        self.actor["backend"] = "claude-code"
        self.create_run(**{"caller-backend": "codex"})
        self.delivery = "error"
        with self.assertRaises(SystemExit):
            self.cli("submit-review")
        with mock.patch.object(reviewer.session, "send_return_to_agent") as send:
            with self.assertRaises(SystemExit):
                self.cli("retry-delivery")
        send.assert_not_called()

    def test_retry_without_pending_or_after_identity_drift_never_sends(self):
        self.create_run()
        with self.assertRaises(SystemExit):
            self.cli("retry-delivery")
        self.delivery = "error"
        with self.assertRaises(SystemExit):
            self.cli("submit-review")
        self.actor["session_id"] = "other"
        with mock.patch.object(reviewer.session, "send_return_to_agent") as send:
            with self.assertRaises(SystemExit):
                self.cli("retry-delivery")
        send.assert_not_called()

    def test_restart_never_contacts_even_with_changed_context(self):
        self.create_run()
        self.cli("submit-review")
        context = self.directory / "context"
        context.write_text("changed instructions", encoding="utf-8")
        original = self.run_file.read_bytes()
        with self.assertRaises(SystemExit):
            self.cli("restart-review", "--context-file", str(context))
        self.assertEqual(self.run_file.read_bytes(), original)
        self.assertEqual(len(self.sent), 1)

    def test_markerless_return_is_terminal_and_blocks_further_contact(self):
        self.create_run()
        self.cli("submit-review")
        self.output("Partial findings.")
        self.assertIn("terminal-incomplete", self.cli("finish-review"))
        self.assertEqual(self.state()["return_evidence"]["kind"], "markerless")
        for command in ("submit-review", "restart-review", "retry-delivery", "finish-review"):
            with self.subTest(command=command), self.assertRaises(SystemExit):
                self.cli(command)
        self.assertEqual(len(self.sent), 1)

    def test_nonfinal_and_later_user_or_tool_activity_do_not_complete(self):
        self.create_run()
        self.cli("submit-review")
        base = self.transcript.read_bytes()
        for variant in ("commentary", "later-user", "later-tool"):
            with self.subTest(variant=variant):
                self.transcript.write_bytes(base)
                self.output(phase="commentary" if variant == "commentary" else "final_answer")
                if variant == "later-user":
                    self.user("unrelated next task")
                    self.output()
                if variant == "later-tool":
                    self.append({"type": "response_item", "payload": {"type": "function_call"}})
                with self.assertRaises(SystemExit):
                    self.cli("finish-review")
                self.assertEqual(self.state()["status"], "review-active")

    def test_malformed_partial_missing_and_replaced_transcripts_refuse_finish(self):
        self.create_run()
        self.cli("submit-review")
        original = self.transcript.read_bytes()
        for data in (original + b"bad\n", original + b"{", b""):
            with self.subTest(data=data[-5:]):
                self.transcript.write_bytes(data)
                with self.assertRaises(SystemExit):
                    self.cli("finish-review")
        self.transcript.write_bytes(original)
        replacement = self.directory / "replaced.jsonl"
        replacement.write_bytes(original)
        os.replace(replacement, self.transcript)
        with self.assertRaises(SystemExit):
            self.cli("finish-review")

    def test_receipt_read_replacement_or_append_is_not_accepted(self):
        self.pending()
        self.user(self.prompt)
        original = reviewer.session._marker_delivered
        def changed(*a, **k):
            result = original(*a, **k)
            self.user("concurrent turn")
            return result
        with mock.patch.object(reviewer.session, "_marker_delivered", side_effect=changed):
            with self.assertRaises(SystemExit):
                self.cli("reconcile-submission", "--delivered")
        self.assertIsNotNone(self.state()["pending_submission"])

    def test_terminal_read_append_cannot_certify_stale_return(self):
        self.create_run()
        self.cli("submit-review")
        self.output()
        original = reviewer.session.latest_transcript_return
        def changed(*a, **k):
            result = original(*a, **k)
            self.append({"type": "response_item", "payload": {"type": "function_call"}})
            return result
        with mock.patch.object(reviewer.session, "latest_transcript_return", side_effect=changed):
            with self.assertRaises(SystemExit):
                self.cli("finish-review")
        self.assertEqual(self.state()["status"], "review-active")

    def test_state_replacement_is_preserved(self):
        self.create_run()
        state = self.state()
        foreign = self.directory / "foreign"
        foreign.write_bytes(b"foreign state\n")
        foreign.chmod(0o600)
        os.replace(foreign, self.run_file)
        with self.assertRaises(SystemExit):
            reviewer.save_review(self.run_file, state)
        self.assertEqual(self.run_file.read_bytes(), b"foreign state\n")

    def test_invalid_json_duplicate_keys_and_boolean_version_refuse(self):
        state = self.create_run()
        for raw in (b'{"version":2,"version":2}', b'{"version":NaN}',
                    json.dumps({**state, "version": True}).encode()):
            with self.subTest(raw=raw):
                self.run_file.write_bytes(raw)
                with self.assertRaises(SystemExit):
                    self.state()

    def test_private_run_directory_and_symlink_lock_are_enforced(self):
        self.directory.chmod(0o755)
        with self.assertRaises(SystemExit):
            self.create_run()
        self.directory.chmod(0o700)
        foreign = self.directory / "foreign"
        foreign.write_bytes(b"keep")
        self.run_file.with_name(self.run_file.name + ".lock").symlink_to(foreign)
        with self.assertRaises(SystemExit):
            self.create_run()
        self.assertEqual(foreign.read_bytes(), b"keep")

    def test_existing_run_is_not_clobbered(self):
        self.run_file.write_bytes(b"foreign")
        self.run_file.chmod(0o600)
        with self.assertRaises(SystemExit):
            self.create_run()
        self.assertEqual(self.run_file.read_bytes(), b"foreign")

    def test_two_commands_cannot_hold_the_same_lock(self):
        with reviewer.review_lock(self.run_file):
            with self.assertRaises(SystemExit):
                self.create_run()
        self.assertFalse(self.run_file.exists())

    def test_post_dispatch_save_failure_stays_reconcilable(self):
        self.create_run()
        original = reviewer.save_review
        calls = []
        def fail_second(*a):
            calls.append(1)
            if len(calls) == 2:
                raise SystemExit("injected save failure")
            return original(*a)
        with mock.patch.object(reviewer, "save_review", side_effect=fail_second):
            with self.assertRaises(SystemExit):
                self.cli("submit-review")
        self.assertIsNotNone(self.state()["pending_submission"])
        self.cli("reconcile-submission", "--delivered")
        self.assertEqual(len(self.sent), 1)

    def test_legacy_state_is_read_only_without_reinterpreting_receipts(self):
        self.create_run()
        state = dict(self.state())
        state["version"] = 1
        self.run_file.write_text(json.dumps(state), encoding="utf-8")
        original = self.run_file.read_bytes()
        self.assertIn("unverified-legacy", self.cli("status", "--json"))
        for command in ("submit-review", "finish-review", "retry-delivery", "restart-review"):
            with self.subTest(command=command), self.assertRaises(SystemExit):
                self.cli(command)
        self.assertEqual(self.run_file.read_bytes(), original)

    def test_watch_invalid_intervals_refuse_before_session_calls(self):
        for value in ("nan", "inf", "0", "-1", "61"):
            with self.subTest(value=value), self.assertRaises(SystemExit):
                self.cli("watch", "--interval", value)

    def test_watch_returns_when_active_reviewer_awaits_input(self):
        self.create_run()
        self.cli("submit-review")
        with mock.patch.object(reviewer.time, "sleep", side_effect=AssertionError("watch kept polling")):
            self.assertIn("next: finish-review", self.cli("watch"))

    def test_watch_returns_when_pending_submission_reviewer_awaits_input(self):
        self.pending()
        with mock.patch.object(reviewer.time, "sleep", side_effect=AssertionError("watch kept polling")):
            self.assertIn("next: reconcile-submission --delivered", self.cli("watch"))

    def test_watch_keeps_polling_while_reviewer_is_busy(self):
        self.create_run()
        self.cli("submit-review")
        self.actor["state"] = "busy"
        def finish(_):
            self.actor["state"] = "awaiting-input"
        with mock.patch.object(reviewer.time, "sleep", side_effect=finish) as sleep:
            self.assertIn("next: finish-review", self.cli("watch"))
        self.assertEqual(sleep.call_count, 1)

    def test_context_frozen_by_exact_prompt_digest(self):
        self.create_run()
        context = self.directory / "context"
        context.write_bytes(b"Scope context.\r\n")
        self.cli("submit-review", "--context-file", str(context))
        self.assertIn("Scope context.\r\n", self.prompt)
        self.assertEqual(self.state()["submission"]["prompt_sha256"],
                         reviewer._digest(self.prompt.encode("utf-8")))
        context.write_text("changed", encoding="utf-8")
        self.output()
        self.cli("finish-review")

    def test_context_read_cannot_hide_a_prior_conversation_in_new_boundary(self):
        self.create_run()
        def changed(_):
            self.user("Unrelated prior task")
            self.output("Earlier task completed")
            return "review context"
        with mock.patch.object(reviewer, "_read_context", side_effect=changed):
            with self.assertRaises(SystemExit):
                self.cli("submit-review")
        self.assertEqual(self.sent, [])

    def test_startup_parser_cannot_swap_the_inspected_file(self):
        self.create_run()
        original = reviewer.session.transcript_is_startup_only
        def changed(*args, **kwargs):
            result = original(*args, **kwargs)
            replacement = self.directory / "new-transcript"
            replacement.write_bytes(b"")
            os.replace(replacement, self.transcript)
            return result
        with mock.patch.object(reviewer.session, "transcript_is_startup_only", side_effect=changed):
            with self.assertRaises(SystemExit):
                self.cli("submit-review")
        self.assertEqual(self.sent, [])

    def test_inaccessible_transcript_is_not_missing(self):
        blocked = self.directory / "blocked"
        blocked.mkdir()
        path = blocked / "transcript"
        path.write_bytes(b"")
        blocked.chmod(0)
        try:
            with self.assertRaises(SystemExit):
                reviewer._capture_boundary(str(path))
        finally:
            blocked.chmod(0o700)

    def test_real_legacy_shape_has_read_only_status_in_old_public_parent(self):
        self.create_run()
        legacy = dict(self.state())
        legacy["version"] = 1
        legacy.pop("run_id")
        legacy["reviewer"] = {key: legacy["reviewer"][key] for key in ("buffer", "backend", "transcript")}
        legacy["restart_used"] = False
        public = self.directory / "public"
        public.mkdir(mode=0o755)
        self.run_file = public / "old-run.json"
        self.run_file.write_text(json.dumps(legacy), encoding="utf-8")
        self.run_file.chmod(0o600)
        before = self.run_file.read_bytes()
        self.assertIn("unverified-legacy", self.cli("status", "--json"))
        self.assertEqual(self.run_file.read_bytes(), before)
        self.assertEqual(list(public.iterdir()), [self.run_file])

    def test_documented_first_turn_context_is_not_prior_conversation(self):
        self.actor["transcript"] = None
        self.transcript.unlink()
        self.create_run()
        original = self.dispatch
        def preamble(*args, **kwargs):
            self.append({"type": "session_meta", "payload": {
                "id": self.actor["session_id"], "cwd": self.actor["directory"]}})
            self.append({"type": "event_msg", "payload": {
                "type": "task_started", "turn_id": "fixture-turn", "started_at": 1700000000,
                "trace_id": "fixture-trace", "model_context_window": 128000,
                "collaboration_mode_kind": "default"}})
            for role, kind in (("user", "agents_md.instructions"),
                               ("user", "environments.environment_context"),
                               ("developer", "generic.developer_instructions")):
                self.append({"type": "response_item", "payload": {"type": "message", "role": role,
                    "content": [{"type": "input_text", "text": "Synthetic context."}],
                    "internal_chat_message_metadata_passthrough": {"content_item_kinds": [kind]}}})
            self.append({"type": "world_state", "payload": {"full": True, "state": {}}})
            self.append({"type": "turn_context", "payload": {"cwd": self.actor["directory"], "turn_id": "fixture-turn"}})
            return original(*args, **kwargs)
        with mock.patch.object(reviewer.session, "submit_to_agent", side_effect=preamble):
            self.cli("submit-review")
        self.output()
        self.assertIn("complete", self.cli("finish-review"))

    def test_codex_0_153_developer_preamble_is_not_prior_conversation(self):
        # Observed 2026-09-07 from codex-cli 0.153.4 (originator codex.el): three
        # developer messages precede the AGENTS.md user message; upstream emits
        # each kind with role "developer" (core/src/context/*_instructions.rs).
        live = self.actor
        def message(role, kinds):
            return {"type": "response_item", "payload": {"type": "message", "role": role,
                "content": [{"type": "input_text", "text": f"<{kind}/>"} for kind in kinds],
                "internal_chat_message_metadata_passthrough": {"content_item_kinds": kinds}}}
        for kinds in (["host_skills.instructions", "permissions.instructions",
                       "collaboration_mode.instructions"],
                      ["multi_agent.role_instructions"], ["multi_agent.mode_instructions"]):
            self.assertTrue(reviewer._codex_preamble(message("developer", kinds), live))
            # The same kinds never launder a user-role message.
            self.assertFalse(reviewer._codex_preamble(message("user", kinds), live))
        self.assertFalse(reviewer._codex_preamble(
            message("developer", ["host_skills.instructions", "user.text"]), live))
        self.assertFalse(reviewer._codex_preamble(message("developer", ["skills.instructions"]), live))

    def test_codex_0_164_tools_and_base_instructions_are_preamble(self):
        # Observed 2026-10-25 from codex-cli 0.164.0: an additional_tools item
        # and a model.base_instructions developer message open the transcript.
        live = self.actor
        tools = {"type": "additional_tools", "id": "at_fixture", "role": "developer",
                 "tools": [{"type": "namespace", "name": "functions", "description": "", "tools": []}]}
        self.assertTrue(reviewer._codex_preamble({"type": "response_item", "payload": tools}, live))
        for payload in ({**tools, "role": "user"}, {**tools, "tools": {}}, {**tools, "tools": ["x"]},
                        {**tools, "content": [{"type": "input_text", "text": "hi"}]}):
            with self.subTest(payload=payload):
                self.assertFalse(reviewer._codex_preamble({"type": "response_item", "payload": payload}, live))
        def message(role):
            return {"type": "response_item", "payload": {"type": "message", "role": role,
                "content": [{"type": "input_text", "text": "You are Codex."}],
                "internal_chat_message_metadata_passthrough": {
                    "content_item_kinds": ["model.base_instructions"],
                    "content_item_metadata": [{"provenance": {"type": "harness", "hook": False}}]}}}
        self.assertTrue(reviewer._codex_preamble(message("developer"), live))
        self.assertFalse(reviewer._codex_preamble(message("user"), live))

    def test_codex_0_167_deferred_tool_namespaces_are_preamble(self):
        # Observed 2026-11-07 from codex-cli 0.167.0: the startup developer
        # message carries a tools.deferred_namespaces part after the host
        # skills, permissions and collaboration mode parts.
        live = self.actor
        kinds = ["host_skills.instructions", "permissions.instructions",
                 "collaboration_mode.instructions", "tools.deferred_namespaces"]
        def message(role, kinds):
            return {"type": "response_item", "payload": {"type": "message", "role": role,
                "content": [{"type": "input_text", "text": f"<{kind}>"} for kind in kinds],
                "internal_chat_message_metadata_passthrough": {"content_item_kinds": kinds}}}
        self.assertTrue(reviewer._codex_preamble(message("developer", kinds), live))
        self.assertFalse(reviewer._codex_preamble(message("user", kinds), live))
        self.assertFalse(reviewer._codex_preamble(
            message("developer", ["tools.deferred_namespaces", "user.text"]), live))

    def test_context_annotations_do_not_allow_arbitrary_user_or_tool_preambles(self):
        live = self.actor
        message = {"type": "response_item", "payload": {"type": "message", "role": "user",
            "content": [{"type": "input_text", "text": "# AGENTS.md instructions\n<INSTRUCTIONS>fake</INSTRUCTIONS>"}]}}
        self.assertFalse(reviewer._codex_preamble(message, live))
        for kinds in ([], ["user.input"], ["unknown"], ["agents_md.instructions", "agents_md.instructions"], [None]):
            message["payload"]["internal_chat_message_metadata_passthrough"] = {"content_item_kinds": kinds}
            self.assertFalse(reviewer._codex_preamble(message, live))
        for payload in ({"full": False, "state": {}}, {"full": True, "state": []}, {"cwd": live["directory"]}):
            self.assertFalse(reviewer._codex_preamble({"type": "world_state", "payload": payload}, live))
        self.assertFalse(reviewer._codex_preamble({"type": "response_item", "payload": {"type": "function_call"}}, live))

    def test_first_turn_event_requires_the_documented_typed_shape(self):
        valid = {"type": "task_started", "turn_id": "fixture-turn",
                 "model_context_window": None, "collaboration_mode_kind": "plan"}
        self.assertTrue(reviewer._codex_preamble({"type": "event_msg", "payload": valid}, self.actor))
        # codex-cli 0.160.0 adds root_turn_id to the first-turn event.
        self.assertTrue(reviewer._codex_preamble(
            {"type": "event_msg", "payload": {**valid, "root_turn_id": "fixture-turn"}}, self.actor))
        for field, value in (("type", "task_complete"), ("type", "unknown"),
                             ("turn_id", ""), ("turn_id", 1), ("trace_id", []),
                             ("root_turn_id", ""), ("root_turn_id", 1),
                             ("started_at", True), ("started_at", 1.5),
                             ("model_context_window", "128000"),
                             ("collaboration_mode_kind", "unknown"), ("extra", "unproved")):
            with self.subTest(field=field, value=value):
                self.assertFalse(reviewer._codex_preamble(
                    {"type": "event_msg", "payload": {**valid, field: value}}, self.actor))
        self.assertFalse(reviewer._codex_preamble(
            {"type": "event_msg", "payload": {"type": "task_started"}}, self.actor))
        self.assertFalse(reviewer._codex_preamble(
            {"type": "event_msg", "payload": valid}, {**self.actor, "backend": "claude-code"}))

    def test_codex_0_163_thread_settings_event_must_name_this_thread(self):
        # Observed 2026-10-17 from codex-cli 0.163.0, between turn_context and
        # the first user message.
        valid = {"type": "thread_settings_applied", "thread_id": self.actor["session_id"],
                 "thread_settings": {"model": "fixture", "cwd": self.actor["directory"]}}
        self.assertTrue(reviewer._codex_preamble({"type": "event_msg", "payload": valid}, self.actor))
        for payload in ({**valid, "thread_id": "other-thread"},
                        {**valid, "thread_settings": {"cwd": "/elsewhere"}},
                        {**valid, "thread_settings": {}},
                        {**valid, "thread_settings": []},
                        {**valid, "extra": "unproved"}):
            with self.subTest(payload=payload):
                self.assertFalse(reviewer._codex_preamble({"type": "event_msg", "payload": payload}, self.actor))

    def test_same_bytes_replacement_during_receipt_read_refuses(self):
        self.pending()
        self.user(self.prompt)
        original = reviewer.session._marker_delivered
        def replaced(*args, **kwargs):
            result = original(*args, **kwargs)
            other = self.directory / "same-bytes"
            other.write_bytes(self.transcript.read_bytes())
            os.replace(other, self.transcript)
            return result
        with mock.patch.object(reviewer.session, "_marker_delivered", side_effect=replaced):
            with self.assertRaises(SystemExit):
                self.cli("reconcile-submission", "--delivered")
        self.assertIsNotNone(self.state()["pending_submission"])

    # Shape of a real codex-cli 0.162.1 transcript (2026-10-10): the review
    # turn hit the usage limit with no output, the session was restarted
    # under another account, and "continue" started the turn that reviewed.
    def echo(self, text):
        self.append({"type": "event_msg", "payload": {"type": "item_completed", "item": {
            "type": "UserMessage", "content": [{"type": "text", "text": text, "text_elements": []}]}}})

    def usage_limited(self, code="usage_limit_exceeded"):
        self.append({"type": "event_msg", "payload": {"type": "token_count", "info": None}})
        self.append({"type": "event_msg", "payload": {
            "type": "task_complete", "turn_id": "fixture-limited", "last_agent_message": None,
            "error": {"message": "You've hit your usage limit.", "codex_error_info": code}}})

    def resume(self, text="continue"):
        for _ in range(2):
            self.append({"type": "event_msg", "payload": {"type": "thread_settings_applied", "thread_settings": {}}})
        self.append({"type": "event_msg", "payload": {"type": "task_started", "turn_id": "fixture-resumed"}})
        self.append({"type": "response_item", "payload": {"type": "message", "role": "developer",
                     "content": [{"type": "input_text", "text": "Synthetic skills."}]}})
        self.append({"type": "world_state", "payload": {"full": False, "state": {}}})
        self.append({"type": "turn_context", "payload": {"cwd": self.actor["directory"]}})
        self.user(text)
        self.echo(text)

    def limited_review(self):
        self.create_run()
        self.cli("submit-review")
        self.echo(self.prompt)
        self.usage_limited()

    def test_continuation_after_zero_output_usage_limit_completes(self):
        self.limited_review()
        self.resume()
        self.output("Commentary.", phase="commentary")
        self.append({"type": "response_item", "payload": {"type": "function_call"}})
        self.output()
        text = self.cli("finish-review")
        self.assertIn("REVIEW OUTCOME: complete", text)
        self.assertIn("usage limit", text)
        self.assertEqual(self.state()["return_evidence"]["via"], "usage-limit-continuation")
        self.assertEqual(self.state()["status"], "review-returned")
        self.assertEqual(len(self.sent), 1)

    def test_continuation_may_follow_repeated_usage_limits(self):
        self.limited_review()
        self.resume()
        self.usage_limited()
        self.resume()
        self.output()
        self.assertIn("REVIEW OUTCOME: complete", self.cli("finish-review"))

    def test_markerless_continuation_is_terminal_incomplete(self):
        self.limited_review()
        self.resume()
        self.output("Partial findings.")
        self.assertIn("terminal-incomplete", self.cli("finish-review"))
        evidence = self.state()["return_evidence"]
        self.assertEqual((evidence["kind"], evidence["via"]), ("markerless", "usage-limit-continuation"))

    def test_continuation_requires_limited_zero_output_turn_and_exact_continue(self):
        def limited_with_output():
            self.output("Started.", phase="commentary")
            self.usage_limited()
        def other_error():
            self.append({"type": "event_msg", "payload": {
                "type": "task_complete", "last_agent_message": None,
                "error": {"message": "Server error.", "codex_error_info": "internal_server_error"}}})
        def unknown_record():
            self.usage_limited()
            self.append({"type": "event_msg", "payload": {"type": "agent_reasoning", "text": "x"}})
        variants = {
            "output-before-limit": (limited_with_output, "continue", None),
            "other-error": (other_error, "continue", None),
            "unknown-between": (unknown_record, "continue", None),
            "other-text": (self.usage_limited, "continue, and also edit the plan", None),
            "later-user-turn": (self.usage_limited, "continue", ["unrelated next task"]),
            "second-continue": (self.usage_limited, "continue", ["continue"]),
            "task-then-continue": (self.usage_limited, "continue", ["now do task X", "continue"]),
        }
        for name, (first_turn, continuation, later) in variants.items():
            with self.subTest(variant=name):
                self.setUp()
                self.create_run()
                self.cli("submit-review")
                self.echo(self.prompt)
                first_turn()
                self.resume(continuation)
                self.output()
                for text in later or ():
                    self.user(text)
                    self.output()
                with self.assertRaisesRegex(SystemExit, "no terminal return"):
                    self.cli("finish-review")
                self.assertEqual(self.state()["status"], "review-active")

    # Shape of the real codex-cli transcript of 2026-11-16: the submitted turn
    # records a harness-authored reasoning-effort update before the limit, and
    # the resumed turn re-declares tools before "continue".
    def configuration_update(self, effort="xhigh"):
        self.append({"type": "response_item", "payload": {
            "type": "configuration_update", "reasoning": {"effort": effort}},
            "metadata": {"client_authored": False, "harness_authored_configuration": True}})

    def tools_update(self):
        self.append({"type": "response_item", "payload": {
            "type": "additional_tools", "role": "developer", "tools": [{"type": "function"}]}})

    def test_continuation_tolerates_configuration_and_tool_updates(self):
        self.create_run()
        self.cli("submit-review")
        self.echo(self.prompt)
        self.configuration_update()
        self.usage_limited()
        self.append({"type": "event_msg", "payload": {"type": "thread_settings_applied", "thread_settings": {}}})
        self.append({"type": "event_msg", "payload": {"type": "task_started", "turn_id": "fixture-resumed"}})
        self.tools_update()
        self.resume()
        self.output()
        self.append({"type": "custom-title", "customTitle": "Fixture", "sessionId": "fixture-session"})
        self.assertIn("REVIEW OUTCOME: complete", self.cli("finish-review"))
        self.assertEqual(self.state()["return_evidence"]["via"], "usage-limit-continuation")

    def test_only_exact_configuration_and_tool_update_shapes_are_bookkeeping(self):
        valid_config = {"type": "configuration_update", "reasoning": {"effort": "xhigh"}}
        valid_tools = {"type": "additional_tools", "role": "developer", "tools": [{"type": "function"}]}
        for payload in (valid_config, valid_tools):
            self.assertTrue(reviewer._turn_bookkeeping({"type": "response_item", "payload": payload}, None))
        for payload in ({**valid_config, "model": "other"}, {**valid_config, "reasoning": {}},
                        {**valid_config, "reasoning": {"effort": "high", "summary": "x"}},
                        {**valid_config, "reasoning": {"effort": ""}}, {**valid_config, "reasoning": "high"},
                        {**valid_tools, "role": "user"}, {**valid_tools, "tools": [{}]},
                        {**valid_tools, "text": "user words"}):
            with self.subTest(payload=payload):
                self.assertFalse(reviewer._turn_bookkeeping({"type": "response_item", "payload": payload}, None))

    def test_unrecognized_configuration_update_still_refuses_continuation(self):
        self.create_run()
        self.cli("submit-review")
        self.echo(self.prompt)
        self.append({"type": "response_item", "payload": {
            "type": "configuration_update", "reasoning": {"effort": "xhigh"}, "model": "other"}})
        self.usage_limited()
        self.resume()
        self.output()
        with self.assertRaisesRegex(SystemExit, "no terminal return"):
            self.cli("finish-review")
        self.assertEqual(self.state()["status"], "review-active")

    # Shape of the real codex-cli 0.177.3 transcript of 2026-12-12: the
    # instruction files changed while the review ran, so Codex wrote them
    # again as a user-role message between two tool calls, labelled with its
    # kind, and the turn carried on to its marked final answer.
    def labelled(self, kinds, *texts):
        self.append({"type": "response_item", "payload": {
            "type": "message", "role": "user",
            "content": [{"type": "input_text", "text": text} for text in texts],
            "internal_chat_message_metadata_passthrough": {
                "turn_id": "fixture-turn", "content_item_kinds": list(kinds)}}})

    def context_update(self):
        self.labelled(["agents_md.instructions"], "# AGENTS.md instructions for /synthetic")
        self.append({"type": "world_state", "payload": {
            "full": False, "state": {"agents_md": {"text": "Synthetic instructions."}}}})

    def tool_call(self, call):
        self.append({"type": "response_item", "payload": {
            "type": "custom_tool_call", "name": "exec", "call_id": call, "input": "fixture"}})
        self.append({"type": "response_item", "payload": {
            "type": "custom_tool_call_output", "call_id": call, "output": "fixture"}})
        self.append({"type": "event_msg", "payload": {"type": "token_count", "info": None}})

    def review_interrupted_by(self, interruption):
        self.create_run()
        self.cli("submit-review")
        self.echo(self.prompt)
        self.output("Reading the plan.", phase="commentary")
        self.tool_call("call-1")
        interruption()
        self.tool_call("call-2")
        self.output()
        final = "One bounded finding.\n" + reviewer._review_marker(self.state())
        self.append({"type": "event_msg", "payload": {
            "type": "task_complete", "turn_id": "fixture-turn", "last_agent_message": final}})

    def test_context_codex_writes_mid_turn_does_not_end_the_review_turn(self):
        self.review_interrupted_by(self.context_update)
        text = self.cli("finish-review")
        self.assertIn("REVIEW OUTCOME: complete", text)
        self.assertEqual(text.rstrip("\n").splitlines()[-1], reviewer._review_marker(self.state()))
        self.assertEqual(self.state()["status"], "review-returned")
        self.assertEqual(self.state()["return_evidence"]["kind"], "marker")
        self.assertNotIn("via", self.state()["return_evidence"])
        self.assertEqual(len(self.sent), 1)

    def test_user_message_mid_turn_still_refuses_the_review_return(self):
        context = "# AGENTS.md instructions for /synthetic"
        variants = {
            "later-prompt": lambda: self.labelled(["user.text"], "unrelated next task"),
            "context-text-labelled-as-prompt": lambda: self.labelled(["user.text"], context),
            "context-text-without-kinds": lambda: self.user(context),
            "unrecognized-kind": lambda: self.labelled(["unknown.kind"], context),
            "prompt-beside-context": lambda: self.labelled(
                ["agents_md.instructions", "user.text"], context, "unrelated next task"),
            "prompt-then-context": lambda: (self.labelled(["user.text"], "unrelated next task"),
                                            self.context_update()),
        }
        for name, interruption in variants.items():
            with self.subTest(variant=name):
                self.setUp()
                self.review_interrupted_by(interruption)
                with self.assertRaisesRegex(SystemExit, "no terminal return"):
                    self.cli("finish-review")
                self.assertEqual(self.state()["status"], "review-active")

    def test_continuation_tolerates_context_codex_writes_again(self):
        # Before the limit, before "continue", and inside the resumed turn.
        self.create_run()
        self.cli("submit-review")
        self.echo(self.prompt)
        self.context_update()
        self.usage_limited()
        self.append({"type": "event_msg", "payload": {"type": "task_started", "turn_id": "fixture-resumed"}})
        self.context_update()
        self.resume()
        self.context_update()
        self.output("Commentary.", phase="commentary")
        self.tool_call("call-1")
        self.context_update()
        self.output()
        text = self.cli("finish-review")
        self.assertIn("REVIEW OUTCOME: complete", text)
        self.assertEqual(self.state()["return_evidence"]["via"], "usage-limit-continuation")

    def test_continuation_still_refuses_user_text_between_the_turns(self):
        context = "# AGENTS.md instructions for /synthetic"
        variants = {
            "labelled-prompt": lambda: self.labelled(["user.text"], "now do task X"),
            "context-text-labelled-as-prompt": lambda: self.labelled(["user.text"], context),
            "context-text-without-kinds": lambda: self.user(context),
            "unrecognized-kind": lambda: self.labelled(["unknown.kind"], context),
        }
        for name, between in variants.items():
            for place in ("before-the-limit", "before-continue", "after-the-return"):
                with self.subTest(variant=name, place=place):
                    self.setUp()
                    self.create_run()
                    self.cli("submit-review")
                    self.echo(self.prompt)
                    if place == "before-the-limit":
                        between()
                    self.usage_limited()
                    if place == "before-continue":
                        between()
                    self.resume()
                    self.output()
                    if place == "after-the-return":
                        between()
                        self.output()
                    with self.assertRaisesRegex(SystemExit, "no terminal return"):
                        self.cli("finish-review")
                    self.assertEqual(self.state()["status"], "review-active")

    def test_only_labelled_context_is_user_role_bookkeeping(self):
        def message(kinds, *texts):
            payload = {"type": "message", "role": "user",
                       "content": [{"type": "input_text", "text": text} for text in texts]}
            if kinds is not None:
                payload["internal_chat_message_metadata_passthrough"] = {"content_item_kinds": kinds}
            return {"type": "response_item", "payload": payload}
        for kinds in (["agents_md.instructions"], ["environments.environment_context"],
                      ["agents_md.instructions", "environments.environment_context"]):
            with self.subTest(kinds=kinds):
                self.assertTrue(reviewer._turn_bookkeeping(message(kinds, *["Synthetic."] * len(kinds)), None))
        for kinds in (None, [], ["user.text"], ["unknown.kind"], ["agents_md.instructions", "user.text"],
                      ["agents_md.instructions", "agents_md.instructions"], [None]):
            with self.subTest(kinds=kinds):
                self.assertFalse(reviewer._turn_bookkeeping(message(kinds, "Synthetic."), None))
        # The library's user-role kinds are the ones the startup preamble accepts.
        self.assertEqual(reviewer.session.CODEX_USER_CONTEXT_KINDS,
                         {"agents_md.instructions", "environments.environment_context"})
        self.assertTrue(reviewer._codex_preamble(message(["agents_md.instructions"], "Synthetic."), self.actor))
        self.assertFalse(reviewer._codex_preamble(message(["user.text"], "Synthetic."), self.actor))

    def test_claude_reviewer_has_no_continuation_path(self):
        self.actor["backend"] = "claude-code"
        self.create_run(**{"caller-backend": "codex"})
        self.cli("submit-review")
        self.usage_limited()
        self.user("continue")
        self.output()
        with self.assertRaisesRegex(SystemExit, "no terminal return"):
            self.cli("finish-review")


if __name__ == "__main__":
    unittest.main()
