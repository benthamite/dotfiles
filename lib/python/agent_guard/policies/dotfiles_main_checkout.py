"""Agent edits to the main dotfiles checkout go through a worktree (2026-12-07).

Several agents edit ~/repos/dotfiles at once; on 2026-12-07 concurrent
sessions emptied claude/context/repair.md and others swept or clobbered each
other's hunks. Pablo approved the rule that each agent changes dotfiles in its
own linked worktree and lands it on master only when done
(bin/dotfiles-worktree). This policy refuses an Edit, Write, NotebookEdit or
apply_patch whose real path (symlinks resolved, so ~/.claude/CLAUDE.md
counts) is inside the main checkout, and names the helper.

It acts only on files a merge could carry: a path git ignores (logs/, the
root CLAUDE.md and AGENTS.md session maps that update-log writes, the
learning inbox, caches) never reaches master through a branch, so it is allowed, as is a path
in another repository nested below the checkout. RUNTIME_STATE lists the
tracked files that tools write in the main checkout by design. Reads are never
refused, and shell commands are not parsed for writes: no existing guard reads
the targets of redirections, `sed -i`, scripts and the like reliably.

Only agent sessions run this hook, so Pablo's own edits in Emacs are
unaffected. A git failure while classifying a path counts as "tracked", so the
edit is refused rather than let through unexamined.
"""

from __future__ import annotations

import fnmatch
import os
import subprocess

from ..codex_payload import command_substitution, jq_alternative, jq_text
from ..codex_paths import codex_changed_paths
from ..core import CODEX, Call, Result

HELPER = "~/repos/dotfiles/bin/dotfiles-worktree"

# Tracked paths (relative to the checkout, fnmatch patterns) that tools and
# skills write in the main checkout by design, as runtime state rather than as
# a change to land. Each needs its reason; keep the list short.
RUNTIME_STATE = {
    # The emacs-freeze skill appends each incident to this record and
    # updates it as the incident evolves; it is a log, committed in place.
    "emacs/freeze-incidents.org": "emacs-freeze incident record",
    # A grant counts only once committed on the main checkout's HEAD
    # (bin/github-operation-authorization reads `git show HEAD:`), so the
    # grant-then-retire route edits and commits it there.
    "agents/github-operation-authorizations.json": "GitHub operation grants, read from HEAD",
    # reorder-supplies keeps its shop and price registry in its own SKILL.md
    # and updates it after each order.
    "claude/skills/reorder-supplies/SKILL.md": "reorder-supplies registry",
    "codex/skills/reorder-supplies/SKILL.md": "reorder-supplies registry",
}


def _home(call: Call) -> str:
    return call.env.get("HOME") or os.path.expanduser("~")


def main_checkout(call: Call) -> str:
    return os.path.realpath(os.path.join(_home(call), "repos", "dotfiles"))


def _paths(call: Call) -> list[str]:
    if call.runtime == CODEX:
        return [path for path in codex_changed_paths(call.raw) if path]
    fields = call.tool_input
    path = command_substitution(jq_text(jq_alternative(fields.get("file_path"), fields.get("filePath"),
                                                       fields.get("notebook_path"))))
    return [path] if path else []


def _git(directory: str, *args: str) -> subprocess.CompletedProcess:
    env = {name: value for name, value in os.environ.items() if not name.startswith("GIT_")}
    return subprocess.run(["git", "-C", directory, *args], env=env, text=True,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)


def _nearest_directory(path: str) -> str:
    directory = os.path.dirname(path)
    while directory != "/" and not os.path.isdir(directory):
        directory = os.path.dirname(directory)
    return directory


def needs_worktree(real: str, main: str) -> str | None:
    """The path of REAL relative to MAIN when an edit there must go through a
    worktree, else None."""
    if real != main and not real.startswith(main + "/"):
        return None
    relative = os.path.relpath(real, main)
    if relative == "." or relative == ".git" or relative.startswith(".git/"):
        return None                                   # git's own files: no branch carries them
    if any(fnmatch.fnmatchcase(relative, pattern) for pattern in RUNTIME_STATE):
        return None
    top = _git(_nearest_directory(real), "rev-parse", "--show-toplevel")
    if top.returncode == 0 and os.path.realpath(top.stdout.strip()) != main:
        return None                                   # a repository nested below the checkout
    if _git(main, "check-ignore", "-q", "--", relative).returncode == 0:
        return None                                   # ignored: no merge would carry it
    return relative


def reason(relative: str) -> str:
    return (f"BLOCKED: {relative} is in the main dotfiles checkout (~/repos/dotfiles), which other sessions "
            "edit at the same time. Make the change in your own worktree and land it when it is done:\n\n"
            f"  {HELPER} start NAME     # NAME: a short slug for your task; prints the worktree's path, "
            "reuses it if it exists\n"
            f"  ... edit WORKTREE/{relative} there, commit with plain git ...\n"
            f"  {HELPER} finish NAME    # rebases onto master, fast-forwards master, removes the worktree\n\n"
            "Paths under ~/.claude, ~/.codex and other links into dotfiles count: edit the file at the same "
            "relative path in the worktree. A change is live only once it is on master.")


def decide(call: Call) -> Result:
    main = main_checkout(call)
    for path in _paths(call):
        if path == "~" or path.startswith("~/"):
            path = _home(call) + path[1:]
        absolute = path if os.path.isabs(path) else os.path.join(call.cwd or "/", path)
        relative = needs_worktree(os.path.realpath(absolute), main)
        if relative is not None:
            return Result.deny(reason(relative))
    return Result.allow()
