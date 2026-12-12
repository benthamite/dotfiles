"""Leave a session marker once a Codex session loads the elisp-conventions skill.

Run by codex/hooks/track-elisp-skill.sh, a PostToolUse hook for the shell
tools. Codex loads a skill by reading its SKILL.md, so a shell call whose text
names elisp-conventions/SKILL.md counts as loading it, and the guard policy
agent_guard.policies.elisp_skill then lets the session edit .el files. The Claude counterpart is
claude/hooks/track-elisp-skill.sh, which watches the Skill tool.

Markers older than a week are removed; a running session's marker is never
removed for being a few hours old. Any failure only skips the marker (the
guard then denies the edit and says how to load the skill), so this hook
always exits 0 and prints nothing.
"""

from __future__ import annotations

import json
import sys
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

SKILL_FILE = "elisp-conventions/SKILL.md"
MARKER_PREFIX = "codex-elisp-skill-"
MARKER_DIR = Path("/tmp")
MAX_AGE_SECONDS = 7 * 24 * 3600


def loads_skill(payload: dict) -> bool:
    from agent_guard import codex_payload  # noqa: PLC0415 - path set above

    if not codex_payload.is_shell_tool(codex_payload.tool_name(payload)):
        return False
    return SKILL_FILE in codex_payload.shell_command(payload)


def remove_old_markers(now: float) -> None:
    for old in MARKER_DIR.glob(MARKER_PREFIX + "*"):
        try:
            if now - old.stat().st_mtime > MAX_AGE_SECONDS:
                old.unlink()
        except OSError:
            pass


def main() -> int:
    try:
        payload = json.load(sys.stdin)
        session = str(payload.get("session_id") or "")
        if session and "/" not in session and loads_skill(payload):
            (MARKER_DIR / (MARKER_PREFIX + session)).touch()
            remove_old_markers(time.time())
    except Exception as error:  # noqa: BLE001 - the hook must never fail the tool call
        print(f"track-elisp-skill: {error}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
