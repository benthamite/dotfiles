"""Elisp edits before the conventions skill, ported from claude/hooks/require-elisp-skill.sh.

Both runtimes. A PostToolUse hook leaves a per-session marker in /tmp when the
session loads the elisp-conventions skill; without it, .el edits are denied.

- Claude: claude/hooks/track-elisp-skill.sh, on the Skill tool. Edit, Write
  and NotebookEdit are checked through `file_path`.
- Codex (2026-12-12): codex/hooks/track-elisp-skill.sh, on a shell call whose
  text names elisp-conventions/SKILL.md, since Codex loads a skill by reading
  that file and has no Skill tool. apply_patch, Edit and Write are checked on
  every path the call changes.

A marker lasts until it is a week old (the trackers' cleanup), so a long
session is not re-blocked; before 2026-12-12 any skill load deleted every
marker older than two hours, including those of sessions still running.
"""

from __future__ import annotations

import os

from ..codex_paths import codex_changed_paths
from ..codex_payload import command_substitution, jq_text
from ..core import CODEX, Call, Result

REASON = ("BLOCKED: You must load the elisp-conventions skill before editing .el files. "
          "Run: Skill(skill: \"elisp-conventions\")")
CODEX_REASON = ("BLOCKED: You must load the elisp-conventions skill before editing .el files. "
                "Read ~/.codex/skills/elisp-conventions/SKILL.md (for example with cat), then retry.")


def marker(runtime: str, session: str) -> str:
    return f"/tmp/{'codex' if runtime == CODEX else 'claude'}-elisp-skill-{session}"


def decide(call: Call) -> Result:
    if call.runtime == CODEX:
        paths = codex_changed_paths(call.raw)
    else:
        paths = [command_substitution(jq_text(call.tool_input.get("file_path")))]
    if not any(path.endswith(".el") for path in paths):
        return Result.allow()
    session = command_substitution(jq_text(call.raw.get("session_id")))
    if os.path.isfile(marker(call.runtime, session)):
        return Result.allow()
    return Result.deny(CODEX_REASON if call.runtime == CODEX else REASON)
