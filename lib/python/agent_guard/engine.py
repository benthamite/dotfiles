"""Run the policies a runtime registered for a tool, and render one response.

The chains mirror the former hook registrations exactly (~/.claude/settings.json
PreToolUse and codex/hooks.json), in their order. A denial from any policy
denies; reasons are joined in chain order. Only Claude's Bash dispatcher
rewrites commands or adds context, and Codex's
credential-prone shell commands are wrapped (policies.codex_wrap). A policy's
``advice`` (policies.scheduled_job) is a reminder: it reaches the agent as
additionalContext with no permission decision, and is dropped when the call
is denied.
"""

from __future__ import annotations

import json
import locale
import os
import re
import sys
import traceback

from . import codex_payload
from .core import CLAUDE, CODEX, CODEX_SHELL_TOOLS, Call, HookFailure, Result
from .policies import (ahrefs, codex_wrap, destructive, dirty_tree, dispatcher, dotfiles_main_checkout, double_dollar, elisp_cookie, emacs_tree_traversal, elisp_skill, elpaca_dotfiles_edit, elpaca_rebuild,
                       github_write, hookspath, launchagent, long_pipeline, masked_failure, named_agent, retired_secrets, saved_result_sed, search_root, secret_leak,
                       scheduled_job, security_controls, sensitive_read, shared_checkout_git, stale_team, texi_edit, time_machine,
                       untrusted_execution, walk_list)
from .shell_grammar import runs_several_commands

# A Claude `Monitor` call has no row: core.Call.from_payload turns it into the
# Bash call with the same command, so it runs the Bash chain.
CHAINS = {
    CLAUDE: [
        ("Bash", (dispatcher, dirty_tree, launchagent, security_controls, time_machine, retired_secrets, search_root,
                  emacs_tree_traversal, elisp_cookie, shared_checkout_git, masked_failure, double_dollar, saved_result_sed)),
        ("Read", (sensitive_read, walk_list)),
        ("Edit|Write|NotebookEdit", (secret_leak, retired_secrets, elpaca_dotfiles_edit, elisp_skill, texi_edit, walk_list,
                                     launchagent, elisp_cookie, security_controls, scheduled_job, dotfiles_main_checkout)),
        ("Grep", (sensitive_read, walk_list, search_root)),
        ("Glob", (walk_list, search_root)),
        ("SendMessage", (stale_team,)),
        ("Agent", (named_agent,)),
    ],
    CODEX: [
        ("|".join(re.escape(t) for t in CODEX_SHELL_TOOLS),
         (sensitive_read, secret_leak, ahrefs, github_write, destructive, walk_list, elpaca_rebuild, dirty_tree,
          launchagent, security_controls, time_machine, untrusted_execution, hookspath, retired_secrets, search_root, emacs_tree_traversal,
          elisp_cookie, shared_checkout_git, masked_failure, long_pipeline, codex_wrap)),
        ("apply_patch|Edit|Write", (secret_leak, elpaca_dotfiles_edit, elisp_skill, texi_edit, walk_list, launchagent, retired_secrets,
                                    elisp_cookie, security_controls, scheduled_job, dotfiles_main_checkout)),
    ],
}

FAILED = "Security hook failed; tool execution denied."
NOTHING_RAN = "No part of this command ran; re-run the other steps on their own."
# The last line of every denial, whichever policy made it: where the rules for
# what to do next are written (do not rephrase the command to get past a guard).
AFTER_DENIAL = 'Next: ~/repos/dotfiles/claude/context/gated-actions.md, "When a command is denied".'


def policies_for(runtime: str, tool: str):
    for matcher, chain in CHAINS[runtime]:
        if re.fullmatch(matcher, tool):
            yield from chain


def _compound(call: Call) -> bool:
    """Whether CALL is a shell call with several commands, or a Codex program
    with several nested ones. It only chooses the wording of a denial, so a
    call it cannot read counts as compound rather than raising."""
    if not call.is_shell:
        return False
    try:
        command = call.shell_command()
        if call.tool_name != "functions.exec":
            return runs_several_commands(command)
        contexts = codex_payload.nested_exec_contexts(command)
        return len(contexts) != 1 or runs_several_commands(contexts[0]["cmd"])
    except Exception:  # noqa: BLE001 - see above
        return True


def decide(call: Call) -> Result:
    """The combined decision. A HookFailure propagates at once (the caller denies).

    Any other policy crash lets the rest of the chain run: if any policy
    denies, before or after the crash, the call is denied with those reasons,
    because main() would otherwise turn the crash into an allow-with-warning
    on a read-only tool (crash_warning) and drop the denial. With no denial,
    the first crash propagates.
    """
    reasons: list[str] = []
    updated, context = None, ""
    advice: list[str] = []
    crash: Exception | None = None
    for policy in policies_for(call.runtime, call.tool_name):
        try:
            result = policy.decide(call)
        except HookFailure:
            raise
        except Exception as error:  # noqa: BLE001 - re-raised below unless a policy denies
            crash = crash or error
            continue
        if result.decision == "deny":
            reasons.append(result.reason)
        updated = updated or result.updated_input
        context = context or result.context
        if result.advice:
            advice.append(result.advice)
    if reasons:
        if crash is not None:
            reasons.append(f"(Another guard policy also crashed: {_crash_cause(crash)}.)")
        if _compound(call):
            # Agents took the other steps of a denied command for done (2026-12-06).
            reasons.append(NOTHING_RAN)
        reasons.append(AFTER_DENIAL)
        return Result.deny("\n\n".join(reasons))
    if crash is not None:
        raise crash
    return Result(decision="allow", updated_input=updated, context=context, advice="\n\n".join(advice))


def render(runtime: str, result: Result) -> dict | None:
    """The hook response, or None to stay silent (allow).

    Advice alone carries no permissionDecision: an explicit allow skips
    Claude's permission prompt, and a reminder must not approve the call.
    """
    out: dict = {"hookEventName": "PreToolUse"}
    if result.decision == "deny":
        out.update(permissionDecision="deny", permissionDecisionReason=result.reason)
        return {"hookSpecificOutput": out}
    text = "\n\n".join(part for part in (result.context, result.advice) if part)
    if result.context or (result.updated_input is not None and runtime == CODEX):
        # Codex requires an explicit allow alongside updatedInput.
        out["permissionDecision"] = "allow"
    elif result.updated_input is None and not text:
        return None
    if text:
        out["additionalContext"] = text
    if result.updated_input is not None:
        out["updatedInput"] = result.updated_input
    return {"hookSpecificOutput": out}


def set_collation() -> None:
    """Adopt the environment's LC_COLLATE, as the former shell guards' `sort -u` did.

    Labeled fallback: the pyenv interpreters link Homebrew's libintl, whose
    setlocale rejects "" when no LC_ALL, LC_COLLATE or LANG is set, as under
    launchd. libc's setlocale, which `sort` used, resolves that environment
    to "C", so C is the shell guards' collation there, not a weaker default.
    Raising instead denied every tool call of every unattended agent.
    """
    try:
        locale.setlocale(locale.LC_COLLATE, "")
    except locale.Error:
        if any(os.environ.get(name) for name in ("LC_ALL", "LC_COLLATE", "LANG")):
            raise
        locale.setlocale(locale.LC_COLLATE, "C")


READ_ONLY_TOOLS = {CLAUDE: ("Read", "Grep", "Glob"), CODEX: ()}


def crash_warning(runtime: str, tool: str, cause: str) -> dict | None:
    """The allow-with-warning response for a read-only TOOL when the guard
    crashed, or None when the call must stay denied.

    A crash used to deny every tool, so an agent could not even read the guard
    to diagnose it (2026-10-01/02). Read, Grep and Glob change nothing, so a
    crash lets them through unguarded (sensitive_read, walk_list and
    search_root do not run) with a warning to the user and the agent; Bash,
    Edit, Write and every other tool stay denied. There is no permissionDecision, so the normal
    permission flow still applies. Codex has no such tools.
    claude/hooks/agent-guard.sh applies the same rule when the engine cannot
    even start.
    """
    if tool not in READ_ONLY_TOOLS[runtime]:
        return None
    message = (f"WARNING: agent-guard crashed ({cause}). {tool} was allowed WITHOUT its guard checks "
               "(sensitive-read, walk-list, search-root); Bash, Edit, Write and other tools stay blocked until the "
               "guard is fixed.")
    return {"systemMessage": message,
            "hookSpecificOutput": {"hookEventName": "PreToolUse", "additionalContext": message}}


def _crash_cause(error: Exception) -> str:
    """The exception type and innermost frame, never its message, which could
    quote what the call was reading."""
    frames = traceback.extract_tb(error.__traceback__)
    where = f" at {os.path.basename(frames[-1].filename)}:{frames[-1].lineno}" if frames else ""
    return type(error).__name__ + where


def main(runtime: str) -> int:
    """Hook entry point: stdin payload, stdout response, exit 2 on any failure,
    except a crash on a read-only tool (crash_warning).

    A HookFailure is a policy's deliberate "cannot decide", not a crash, so it
    denies every tool. So does a payload that is not a JSON object, whose tool
    is unknown.
    """
    payload = None
    try:
        text = sys.stdin.read()
        # jq rejected lone-surrogate escapes (\ud800), so every shell guard
        # failed closed on them; json.loads accepts them. Keep failing closed.
        text.encode("utf-8")
        payload = json.loads(text)
        json.dumps(payload, ensure_ascii=False).encode("utf-8")
        if not isinstance(payload, dict):
            raise HookFailure("payload is not an object")
        set_collation()
        response = render(runtime, decide(Call.from_payload(runtime, payload)))
    except HookFailure:
        print(FAILED, file=sys.stderr)
        return 2
    except Exception as error:  # noqa: BLE001 - any other failure denies, as the shell guards' EXIT traps did
        tool = payload.get("tool_name") if isinstance(payload, dict) else None
        warning = crash_warning(runtime, tool, _crash_cause(error)) if isinstance(tool, str) else None
        if warning is None:
            print(FAILED, file=sys.stderr)
            return 2
        print(warning["systemMessage"], file=sys.stderr)
        print(json.dumps(warning))
        return 0
    if response is not None:
        print(json.dumps(response))
    return 0
