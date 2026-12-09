"""`sed` on a saved tool result, other than a numbered line print (2026-12-09). Claude only.

Claude Code saves a long tool result as a file under
`~/.claude*/projects/<project>/<session>/tool-results/`, and agents read it
back with shell tools. `sed` can write files, so Claude Code's protected-folder
check takes `sed` on a file inside its own folder for a possible edit, unless
the program is on its allowlist of line prints: `-n`, and a program made only
of `Np` and `N,Mp` joined with `;`. `sed -n '30,$p' FILE`, a pattern range
(`sed -n '/^a/,/^b/p' FILE`) and a substitution are not on it. The classifier
may not approve a command this check stops, so Pablo is prompted, and
approving "for the session" does not carry to the next one.

From 2026-12-06 to 2026-12-09 Pablo approved 14 such commands at a prompt, each
of which only read; others waited at one for up to twenty minutes and were
turned down. He approved refusing the form here, at once, with the forms that
never prompt: the Read tool, `grep -n`, `awk` and the numbered line print. The
message also names `tail -n +N FILE`, which ran unprompted on a saved result
all 16 times in those records.

A command is judged by the `sed` commands it runs, found with shell_grammar,
code in `sh -c`, eval and substitutions included. A file operand counts when
it names an absolute path below a `tool-results` directory inside a
`~/.claude*` folder, as written or once `~`, `$HOME` and the variables assigned
earlier in the command are applied (`F=…; sed … $F`, `"$F"`, `${F}`,
`$T/x.txt`). Paths are compared as written; no file is touched.

Not judged: a relative operand, whatever `cd` comes before it (Claude Code
stopped none in the records); an operand the policy cannot read (a loop
variable, a substitution); `sed` reading a pipe, which has no file operand;
`awk`, `grep`, `head`, `tail`, `cat`, `wc` and `cp`; a command the policy
cannot parse.

line_print is Claude Code's own allowlist, read in its 2.1.337 source. The rest
of what Claude Code decides is not copied: in those four days it let 21 such
commands run unprompted, 15 of them with a `cd` before the `sed`, and this
policy refuses those too, because the rule that tells them apart is not one to
rebuild here. This is the approved exception to "a guard that refuses a plainly
read-only command is a defect" (claude/context/gated-actions.md, section 4).
The policy only denies: a command it lets through is judged by the other
policies and by Claude Code as before.
"""

from __future__ import annotations

import os
import re
import shlex

from ..core import CLAUDE, Call, Result
from ..shell_grammar import _ASSIGNMENT, _HIDDEN_DEPTH, _Scanner, _Unparsed, _brief, _strip_prefixes, hidden_commands, \
    pipeline_elements
from .search_root import _expand_home, _home
from .shared_checkout_git import _Walk as _GitWalk

SAVED = "tool-results"
_PREFILTER = re.compile(r"\bsed\b")
# Claude Code's line-print allowlist: these options only, one of the first three among them.
_PRINT_OPTIONS = ("-n", "--quiet", "--silent", "-E", "--regexp-extended", "-r", "-z", "--zero-terminated", "--posix")
_PRINT_LETTERS = {option[1] for option in _PRINT_OPTIONS if len(option) == 2}
_PRINT = re.compile(r"(?:[0-9]+|[0-9]+,[0-9]+)?p")
_DECLARATIONS = {"export", "local", "typeset", "declare", "readonly"}
_VARIABLE = re.compile(r"\$(?:([A-Za-z_][A-Za-z0-9_]*)|\{([A-Za-z_][A-Za-z0-9_]*)\})")
_BRACED_NAME = re.compile(r"([A-Za-z_][A-Za-z0-9_]*)\}")
_PLACEHOLDER = re.compile(r"__guard_(?:subst_[0-9]+|var)__")

ADVICE = ("Claude Code takes `sed` on a file in its own folder for a possible edit unless the program only prints "
          "numbered lines, and it prompts the user although the command only reads. Read a saved tool result with the "
          "Read tool (offset and limit). To find a pattern first, `grep -n PATTERN FILE`; `awk` also works for pattern "
          "ranges, and `tail -n +N FILE` prints from line N on. `sed -n 'N,Mp' FILE` stays allowed, with several ranges "
          "joined by `;`.")


def line_print(arguments: list[str]) -> bool:
    """Whether sed's ARGUMENTS make a numbered line print as Claude Code allows it."""
    quiet = False
    for option in (word for word in arguments if word.startswith("-") and word != "--"):
        if not option.startswith("--") and len(option) > 2:
            if not set(option[1:]) <= _PRINT_LETTERS:
                return False
            quiet = quiet or "n" in option
        elif option not in _PRINT_OPTIONS:
            return False
        else:
            quiet = quiet or option in _PRINT_OPTIONS[:3]
    programs = [word for word in arguments if not word.startswith("-")]
    if not quiet or not programs:
        return False
    return all(_PRINT.fullmatch(piece.strip()) for piece in programs[0].split(";"))


def operands(arguments: list[str]) -> list[str]:
    """The words of sed's ARGUMENTS that may name an input file: those that are
    not options, less the program when it is the first of them (no `-e` or
    `-f` gives it). A program or a backup suffix taken for a file does no
    harm: it names no saved result."""
    cut = arguments.index("--") if "--" in arguments else len(arguments)
    options = [word for word in arguments[:cut] if word.startswith("-")]
    words = [word for word in arguments[:cut] if not word.startswith("-")] + arguments[cut + 1:]
    given = any(option.startswith(("--expression", "--file")) or
                (not option.startswith("--") and set(option[1:]) & {"e", "f"}) for option in options)
    return words if given else words[1:]


def saved_result(path: str, home: str) -> bool:
    """Whether PATH, absolute and as written (links are not followed), lies
    below a `tool-results` directory inside a `~/.claude*` folder."""
    root = home.rstrip("/")
    return path.startswith(root + "/.claude") and SAVED in path[len(root) + 1:].split("/")[1:-1]


class _Names(_Scanner):
    """_Scanner, except that a plain `${NAME}` stays in the outer text, so that
    the walk can look NAME up; the scanner turns every `${…}` into one word."""

    def parameter(self, i: int, out: list[str] | None) -> int:
        name = _BRACED_NAME.match(self.text, i)
        if name and out is not None:
            out.append("${" + name.group(1) + "}")
            return name.end()
        return super().parameter(i, out)


class _Walk:
    """The refused `sed` commands of one shell command."""

    def __init__(self, home: str):
        self.home = home
        self.assigned: dict[str, str] = {}
        self.found: list[str] = []

    def run(self, command: str, depth: int = 0) -> None:
        if not _PREFILTER.search(command) or depth > _HIDDEN_DEPTH:
            return
        try:
            scanner = _Names(command)
            codes = hidden_commands(command)
        except (_Unparsed, RecursionError):
            return
        for element in pipeline_elements(scanner.outer):
            for stage in element.stages:
                try:
                    raw = shlex.split(stage)
                    words = _strip_prefixes(_GitWalk.without_redirects(raw))
                except (ValueError, _Unparsed):
                    continue
                if not words:
                    self.assign(raw)    # `F=…` alone; before a command it sets nothing for that command's words
                elif words[0] in _DECLARATIONS:
                    self.assign(words[1:])
                elif os.path.basename(words[0]) == "sed":
                    self.sed(words[1:])
        for code in codes:
            self.run(code, depth + 1)

    def assign(self, words: list[str]) -> None:
        for word in words:
            if _ASSIGNMENT.match(word):
                name, _, value = word.partition("=")
                self.assigned[name] = value

    def path(self, word: str) -> str | None:
        """The absolute path WORD names; None for a relative path and for one
        that cannot be read."""
        for _ in range(5):
            expanded = _VARIABLE.sub(lambda match: self.assigned.get(match[1] or match[2], match[0]), word)
            if expanded == word:
                break
            word = expanded
        word = _expand_home(word, self.home)
        if not word.startswith("/") or "$" in word or "`" in word or "__guard_" in word:
            return None
        return os.path.normpath(word)

    def sed(self, arguments: list[str]) -> None:
        if line_print(arguments):
            return
        files = [word for word in operands(arguments) if (path := self.path(word)) and saved_result(path, self.home)]
        if files:
            shown = shlex.join(["sed", *(word for word in arguments if word not in files)])
            shown = _brief(_PLACEHOLDER.sub("…", shown))
            if shown not in self.found:
                self.found.append(shown)


def findings(command: str, home: str) -> list[str]:
    """Each `sed` in COMMAND that reads a saved tool result with a program
    other than a numbered line print, without its file operands."""
    if SAVED not in command:
        return []
    walk = _Walk(home)
    walk.run(command)
    return walk.found


def decide(call: Call) -> Result:
    if call.runtime != CLAUDE or call.tool_name != "Bash":
        return Result.allow()
    found = findings(call.shell_command(), _home(call))
    if not found:
        return Result.allow()
    forms = "; ".join(f"`{form}`" for form in found)
    return Result.deny(f"BLOCKED: {forms} reads a saved tool result (a file under `tool-results` in a `~/.claude*` folder), "
                       f"and its program is not a numbered line print.\n\n{ADVICE}")
