import importlib.machinery
import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "claude" / "bin" / "ask-model"


def load_module():
    loader = importlib.machinery.SourceFileLoader("ask_model", str(SCRIPT))
    spec = importlib.util.spec_from_loader("ask_model", loader)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


am = load_module()
ARGS = SimpleNamespace(effort=None, no_search=False, x_search=False)


class AccountTest(unittest.TestCase):
    def test_forethought_folders_use_forethought_keys(self):
        root = am.ACCOUNTS["forethought"]["roots"][0]
        self.assertEqual(am.account_for(root / "ph-ps" / "projects", None), "forethought")

    def test_other_folders_stop_rather_than_borrow(self):
        with tempfile.TemporaryDirectory() as tmp, self.assertRaises(am.AskError):
            am.account_for(Path(tmp), None)

    def test_unknown_named_account_stops(self):
        with self.assertRaises(am.AskError):
            am.account_for(Path.home(), "epoch")


class RequestTest(unittest.TestCase):
    def test_grok_request_uses_deepest_effort_and_search(self):
        body = am.grok_request("p", "s", "xhigh", True, True)
        self.assertEqual(body, {"model": "grok-4.7", "instructions": "s", "input": "p",
                                "reasoning": {"effort": "xhigh"},
                                "tools": [{"type": "web_search"}, {"type": "x_search"}]})
        self.assertNotIn("tools", am.grok_request("p", "s", "xhigh", False, False))

    def test_gemini_request_uses_deepest_level_and_search(self):
        body = am.gemini_request("p", "s", "high", True)
        self.assertEqual(body, {"model": "gemini-4-carbon", "system_instruction": "s", "input": "p",
                                "generation_config": {"thinking_level": "high"},
                                "tools": [{"type": "google_search"}, {"type": "url_context"}]})

    def test_files_are_appended_as_labelled_blocks(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "plan.md"
            path.write_text("the plan\n", encoding="utf-8")
            prompt = am.build_prompt("Review this.", [path])
        self.assertEqual(prompt, f'Review this.\n\n<file path="{path}">\nthe plan\n</file>')

    def test_system_text_carries_the_date_and_the_search_rule(self):
        self.assertIn("search for anything newer", am.system_text(None, True))
        self.assertIn("no web access", am.system_text("extra", False))
        self.assertTrue(am.system_text("extra", True).endswith("extra"))


class ReplyTest(unittest.TestCase):
    def test_grok_reply_reads_text_and_cost(self):
        raw = {"output": [{"type": "reasoning"},
                          {"type": "message", "content": [{"type": "output_text", "text": "hi"}]}],
               "usage": {"input_tokens": 3, "output_tokens": 4, "cost_in_usd_ticks": 25_000_000_000}}
        self.assertEqual(am.grok_reply(raw), ("hi", "3 in, 4 out, $2.50"))

    def test_gemini_reply_reads_model_output_steps(self):
        raw = {"steps": [{"type": "thought"},
                         {"type": "model_output", "content": [{"type": "text", "text": "hi"}]}],
               "usage": {"total_input_tokens": 3, "total_output_tokens": 4, "total_thought_tokens": 2}}
        self.assertEqual(am.gemini_reply(raw), ("hi", "3 in, 4 out (2 thinking)"))


class AskTest(unittest.TestCase):
    def test_rejected_cached_key_is_forgotten_and_read_once_more(self):
        good = {"output": [{"type": "message", "content": [{"type": "output_text", "text": "ok"}]}]}
        with mock.patch.object(am, "read_key", side_effect=["old", "new"]) as read, \
             mock.patch.object(am, "forget_key") as forget, \
             mock.patch.object(am, "post", side_effect=[am.AskError("HTTP 401: no"), good]) as post:
            text, _ = am.ask("grok", "forethought", "p", "s", ARGS)
        self.assertEqual(text, "ok")
        self.assertEqual(read.call_count, 2)
        forget.assert_called_once_with("forethought", "grok")
        self.assertEqual(post.call_args_list[1].args[1], {"Authorization": "Bearer new"})

    def test_other_errors_are_not_retried(self):
        with mock.patch.object(am, "read_key", return_value="k"), \
             mock.patch.object(am, "post", side_effect=am.AskError("HTTP 500: boom")) as post, \
             self.assertRaises(am.AskError):
            am.ask("gemini", "forethought", "p", "s", ARGS)
        self.assertEqual(post.call_count, 1)

    def test_empty_reply_is_an_error(self):
        with mock.patch.object(am, "read_key", return_value="k"), \
             mock.patch.object(am, "post", return_value={"steps": []}), \
             self.assertRaises(am.AskError):
            am.ask("gemini", "forethought", "p", "s", ARGS)


if __name__ == "__main__":
    unittest.main()
