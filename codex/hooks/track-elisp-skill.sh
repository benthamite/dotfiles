#!/bin/bash
# PostToolUse (shell tools): leave the session marker the guard policy
# elisp_skill needs before a .el edit, once the session has read
# elisp-conventions/SKILL.md, which is how Codex loads a skill. The logic is
# in lib/python/elisp_skill_marker.py; the Claude counterpart of the same name
# watches the Skill tool. Registered in codex/hooks.json; Codex runs it only
# after the hook is trusted (/hooks).
#
# A failure only skips the marker: the module exits 0 and prints nothing.
PY="$HOME/.pyenv/versions/3.11.9/bin/python3"
exec "$PY" -S -E -X pycache_prefix="$HOME/.cache/agent-guard/pycache" \
  "$HOME/repos/dotfiles/lib/python/elisp_skill_marker.py"
