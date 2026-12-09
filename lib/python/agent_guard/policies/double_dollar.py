"""Command text Claude Code cannot parse: two dollar signs before a bracket (2026-12-09). Claude only.

Claude Code parses a Bash command before running it. Two dollar signs followed
by `(`, `{` or `[` anywhere in the text, a quoted heredoc body included, make
it count the whole command as unparsed. It then cannot rule out a removal, and
its removal check stops the command: the main session prompts Pablo, a
subagent is refused, the classifier may not approve it, and approving "for the
session" does not carry to the next command. The sequence comes from
JavaScript written in a heredoc: a template string that prints a dollar amount
(a dollar sign before `${…}`), or a helper named with two dollar signs.

From 2026-12-06 to 2026-12-09 this stopped 15 commands (11 prompts to Pablo,
4 refusals in subagents); none removed anything. Pablo approved refusing the
form here, at once, with the form that never prompts: the script in a file,
written with the Write tool and run by path.

BRACKETS is Claude Code's own pattern (read in its 2.1.337 source), so a
command refused here is one it would not have parsed. It lets such a command
through when nothing else in it needs a check: 14 did run in those four days.
This policy refuses those as well, because telling them apart would mean
copying Claude Code's permission rules.

This is the approved exception to "a guard that refuses a plainly read-only
command is a defect" (claude/context/gated-actions.md, section 4). The policy
only denies: a command it lets through is judged by the other policies and by
Claude Code as before.
"""

from __future__ import annotations

import re

from ..core import CLAUDE, Call, Result

# Pablo's approval named the brace; 4 of the 15 stopped commands held only `(`.
BRACKETS = "({["
_UNPARSED = re.compile(r"\$\$([" + re.escape(BRACKETS) + "])")

REASON = ("BLOCKED: the command text holds two dollar signs before `{bracket}` (line {line} of the command). Claude Code "
          "cannot parse a command with that sequence anywhere in it, a quoted heredoc included: it cannot rule out a "
          "removal, so it prompts the user or refuses, although nothing is removed. Write the script to a file with the "
          "Write tool and run it by path (`node FILE`, `python3 -I FILE`). Other text that holds the sequence (a search "
          "pattern, a message) goes in a file too.")


def finding(command: str) -> tuple[str, int] | None:
    """(bracket, line number) of the first such sequence in COMMAND."""
    found = _UNPARSED.search(command)
    return (found.group(1), command.count("\n", 0, found.start()) + 1) if found else None


def decide(call: Call) -> Result:
    if call.runtime != CLAUDE or call.tool_name != "Bash":
        return Result.allow()
    found = finding(call.shell_command())
    if found is None:
        return Result.allow()
    bracket, line = found
    return Result.deny(REASON.format(bracket=bracket, line=line))
