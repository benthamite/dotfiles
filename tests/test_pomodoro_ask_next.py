"""Tests for bin/pomodoro-ask-next: what is sent to the phone and what is reported."""

import asyncio
import importlib.machinery
import importlib.util
import json
import subprocess
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "pomodoro-ask-next"


def load_script():
    loader = importlib.machinery.SourceFileLoader("pomodoro_ask_next", str(SCRIPT))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


ask = load_script()


class FakeHomeAssistant:
    """A websocket that accepts every command and replays PRESSES as events.

    PRESSES are the action names of the buttons pressed once the question has
    been sent; "yes" and "no" stand for this question's own buttons.
    """

    def __init__(self, presses=(), sign_in="auth_ok", refuse=None):
        self.presses = list(presses)
        self.refuse = refuse
        self.sent = []
        self.inbox = asyncio.Queue()
        self.inbox.put_nowait({"type": "auth_required"})
        self.sign_in = sign_in

    async def send(self, text):
        message = json.loads(text)
        self.sent.append(message)
        if message["type"] == "auth":
            self.inbox.put_nowait({"type": self.sign_in})
            return
        refused = message["type"] == self.refuse
        reply = {"id": message["id"], "type": "result", "success": not refused}
        if refused:
            reply["error"] = {"message": "not today"}
        self.inbox.put_nowait(reply)
        if self.is_question(message):
            for press in self.presses:
                self.inbox.put_nowait(self.event(message, press))

    async def recv(self):
        return json.dumps(await self.inbox.get())

    def is_question(self, message):
        return (
            message["type"] == "call_service"
            and "actions" in message["service_data"].get("data", {})
        )

    def event(self, question, press):
        actions = question["service_data"]["data"]["actions"]
        names = {"yes": actions[0]["action"], "no": actions[1]["action"]}
        return {
            "id": self.sent[1]["id"],
            "type": "event",
            "event": {"data": {"action": names.get(press, press)}},
        }

    def notifications(self):
        return [m["service_data"] for m in self.sent if m["type"] == "call_service"]


def converse(home, timeout=5):
    return asyncio.run(ask.converse(home, "token", "mobile_app_phone", timeout, "abc"))


class ConversationTests(unittest.TestCase):
    def test_reports_yes(self):
        self.assertEqual(converse(FakeHomeAssistant(["yes"])), "yes")

    def test_reports_no(self):
        self.assertEqual(converse(FakeHomeAssistant(["no"])), "no")

    def test_ignores_buttons_of_other_notifications(self):
        home = FakeHomeAssistant(["POMODORO_NEXT_YES_old", "SOMETHING_ELSE", "no"])
        self.assertEqual(converse(home), "no")

    def test_listens_before_asking(self):
        home = FakeHomeAssistant(["yes"])
        converse(home)
        self.assertEqual(
            [message["type"] for message in home.sent],
            ["auth", "subscribe_events", "call_service"],
        )
        self.assertEqual(home.sent[1]["event_type"], "mobile_app_notification_action")

    def test_question_goes_to_the_phone_with_two_buttons(self):
        home = FakeHomeAssistant(["yes"])
        converse(home)
        question = home.sent[2]
        self.assertEqual(
            (question["domain"], question["service"]), ("notify", "mobile_app_phone")
        )
        self.assertEqual(question["service_data"]["message"], ask.QUESTION)
        self.assertEqual(
            question["service_data"]["data"]["actions"],
            [
                {"action": "POMODORO_NEXT_YES_abc", "title": "Yes"},
                {"action": "POMODORO_NEXT_NO_abc", "title": "No"},
            ],
        )

    def test_unanswered_question_is_removed_from_the_phone(self):
        home = FakeHomeAssistant()
        self.assertEqual(converse(home, timeout=0.05), "unanswered")
        self.assertEqual(
            home.notifications()[-1],
            {"message": "clear_notification", "data": {"tag": ask.TAG}},
        )

    def test_cancelled_question_is_removed_from_the_phone(self):
        home = FakeHomeAssistant()

        async def cancel_soon():
            task = asyncio.ensure_future(
                ask.converse(home, "token", "mobile_app_phone", None, "abc")
            )
            await asyncio.sleep(0.05)
            task.cancel()
            return await task

        self.assertEqual(asyncio.run(cancel_soon()), "cancelled")
        self.assertEqual(home.notifications()[-1]["message"], "clear_notification")

    def test_rejected_token_is_its_own_error(self):
        with self.assertRaises(ask.BadToken):
            converse(FakeHomeAssistant(sign_in="auth_invalid"))

    def test_refused_question_is_an_error_that_names_the_reason(self):
        with self.assertRaisesRegex(ask.Unusable, "call_service: not today"):
            converse(FakeHomeAssistant(refuse="call_service"))


class BrokerTests(unittest.TestCase):
    def test_reads_the_cached_token(self):
        calls = []

        def run(command, **_options):
            calls.append(command)
            return subprocess.CompletedProcess(command, 0, stdout="secret\n")

        self.assertEqual(ask.broker("read", run), "secret\n")
        self.assertEqual(
            calls[0][1:], ["@personal", "cache", "read", ask.TOKEN_REF]
        )

    def test_failure_does_not_repeat_the_broker_output(self):
        def run(command, **_options):
            raise subprocess.CalledProcessError(1, command, output="secret")

        with self.assertRaises(ask.Unusable) as caught:
            ask.broker("read", run)
        self.assertNotIn("secret", str(caught.exception))


class CommandTests(unittest.TestCase):
    def test_unreachable_home_assistant_exits_one_with_a_reason(self):
        result = subprocess.run(
            [str(SCRIPT), "--url", "ws://127.0.0.1:9/api/websocket", "--timeout", "1"],
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual((result.returncode, result.stdout), (1, ""), result.stderr)
        self.assertIn("pomodoro-ask-next:", result.stderr)


if __name__ == "__main__":
    unittest.main()
