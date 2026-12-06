"""Programs given to an interpreter on its command line (2026-12-06).

`python3 -c CODE`, `node -e CODE` and the like take their program as a quoted
argument. The secret guard blanks quoted arguments as data, so a program that
ran a credential tool passed there, while the same program in a heredoc was
denied. programs() finds those arguments, also inside `sh -c`, eval and
substitutions, and as_heredoc() spells one as the heredoc it is equivalent to,
so that policies.secret_leak has one rule for both.

awk and Emacs have no heredoc form, and their programs search and edit text
far more often than they run anything. They count only when they can start a
process.
"""

from __future__ import annotations

import os
import re
import shlex
from dataclasses import dataclass

from . import inert_python
from .inert_text import _only_reads, _PIPE_SINKS, _writes_no_file
from .shell_grammar import (_HIDDEN_DEPTH, _OutsideGrammar, _Scanner, _Unparsed, _parse_segments, hidden_commands,
                            pipeline_elements)

# The short options that take code, and the long ones. Others may precede the
# letter in one cluster: `python3 -Ic`, `perl -lane`. VARIABLE is an interpreter
# the command names through an expansion (`"$PY" -c`).
_CODE_OPTIONS = {
    "python": ("c", ()), "node": ("ep", ("--eval", "--print")), "nodejs": ("ep", ("--eval", "--print")),
    "bun": ("ep", ("--eval", "--print")), "deno": ("", ("eval",)), "ruby": ("e", ()), "perl": ("eE", ()),
    "php": ("rBRE", ("--run",)), "lua": ("e", ()), "luajit": ("e", ()), "osascript": ("e", ()), "Rscript": ("e", ()),
    "julia": ("eE", ("--eval", "--print")), "swift": ("e", ()), "expect": ("c", ()),
    "VARIABLE": ("ce", ("--eval",)),
    "emacs": ("", ("--eval", "-eval", "--execute", "-execute")), "emacsclient": ("e", ("--eval",)),
}
# Options whose value is the next word; another word ends the interpreter's own
# options, and what follows belongs to its script.
_VALUE_OPTIONS = {
    "python": {"-W", "-X", "--check-hash-based-pycs"}, "ruby": {"-r", "-I", "-C", "-E"}, "perl": {"-I"},
    "node": {"-r", "--require", "--import", "--loader", "--input-type", "-C", "--conditions"}, "php": {"-d", "-c"},
    "bun": {"-r", "--preload"}, "lua": {"-l"}, "luajit": {"-l", "-j"}, "osascript": {"-l", "-s"}, "julia": {"-L", "-J", "-t"},
    "expect": {"-f"},
}
# They only read or print their arguments, which may name an interpreter.
_TEXT_HEADS = {"grep", "egrep", "fgrep", "rg", "git", "echo", "printf", "ls", "cat", "man", "which", "type"}
_PYTHON = re.compile(r"(?:python|pypy)[0-9.]*")
_AWK = {"awk", "gawk", "mawk", "nawk"}
_AWK_PROCESS = re.compile(r"system\s*\(|\|&?\s*getline|\bprintf?\b[^;}\n]*[^|]\|[^|]")
_EMACS_PROCESS = re.compile(r"process|shell|command|compile|term\b|intern|\bread\b|\bload|\beval\b|funcall|apply")
# In the shell text when a command cannot be parsed.
_ANY_PROGRAM = re.compile(
    r"(?:^|[^A-Za-z0-9_.-])(?:python|pypy|node|deno|bun|ruby|perl|php|lua|osascript|Rscript|julia|swift|expect)[a-z0-9.]*"
    r"[^;&|]*\s(?:-[A-Za-z]*[ceEpr]|--eval|--print|--run|eval)\b")


@dataclass
class Program:
    """An interpreter and the words after it, of which at least one is code."""
    interpreter: str
    words: list[str]

    def as_heredoc(self) -> str:
        """The same text as a heredoc the interpreter reads."""
        body, delimiter = "\n".join(self.words), "INLINE_CODE"
        while delimiter in body:
            delimiter += "_"
        return f"{self.interpreter} - <<'{delimiter}'\n{body}\n{delimiter}"


def _kind(word: str) -> str:
    if re.fullmatch(r"\$[A-Za-z_][A-Za-z0-9_]*|__guard_\w+__", word.strip()):
        return "VARIABLE"
    name = os.path.basename(word)
    return "python" if _PYTHON.fullmatch(name) else name


def _code_at(kind: str, words: list[str]) -> bool:
    """Whether WORDS, the interpreter's arguments, hold an option that takes code."""
    letters, long_options = _CODE_OPTIONS[kind]
    skip = False
    for word in words:
        if skip:
            skip = False
        elif word.partition("=")[0] in long_options:
            return True
        elif word in _VALUE_OPTIONS.get(kind, ()):
            skip = True
        elif kind == "python" and re.match(r"-[A-Zabd-l]*m", word):
            return False    # `-m MODULE`: the rest is the module's
        elif letters and re.match(rf"-[A-Za-z0-9]*[{letters}]", word):
            return True
        elif not word.startswith("-") and not kind.startswith("emacs"):
            return False
    return False


def _stage_programs(stage: str) -> list[Program]:
    words = shlex.split(stage)
    if words and os.path.basename(words[0]) in _TEXT_HEADS:
        return []
    # Anywhere in the stage: after env, xargs, `uv run`, `pyenv exec`, `find -exec`.
    for index, word in enumerate(words):
        kind, rest = _kind(word), words[index + 1:]
        if kind in _AWK:
            return [Program(os.path.basename(word), rest)] if _AWK_PROCESS.search(" ".join(rest)) else []
        if kind in _CODE_OPTIONS and _code_at(kind, rest):
            if kind.startswith("emacs") and not _EMACS_PROCESS.search(" ".join(rest)):
                return []
            return [Program("python3" if kind == "VARIABLE" else os.path.basename(word), rest)]
    return []


def programs(command: str, depth: int = 0) -> list[Program]:
    """The inline programs COMMAND runs. Text that cannot be parsed counts as
    one program when it looks like it holds any."""
    try:
        scanner = _Scanner(command)
        found = [program for element in pipeline_elements(scanner.outer) for stage in element.stages
                 for program in _stage_programs(stage)]
        codes = hidden_commands(command)
    except (_Unparsed, ValueError, RecursionError):
        return [Program("sh", [command])] if _ANY_PROGRAM.search(command) else []
    if depth < _HIDDEN_DEPTH:
        for code in codes:
            found += programs(code, depth + 1)
    return found


# --- inline Python that provably runs nothing ---------------------------------------

_PYTHON_C = re.compile(r"(?:[A-Za-z0-9_./~-]+/)?python(?:3(?:\.[0-9]+)?)?")


def inert(command: str) -> bool:
    """Whether every inline program of COMMAND is `python3 -c` in the language
    of inert_python, writes no file, and prints only to commands that show
    what they read. The whole command must be in the plain grammar, so its
    output reaches no substitution."""
    try:
        segments = _parse_segments(command)
    except _OutsideGrammar:
        return False
    for segment in segments:
        for index, stage in enumerate(segment.stages):
            try:
                words = shlex.split(stage)
                if not _stage_programs(stage):
                    continue
            except ValueError:
                return False
            # An expansion could put other code in the program.
            if (len(words) < 3 or not _PYTHON_C.fullmatch(words[0]) or words[1] != "-c"
                    or re.search(r"[$`]", re.sub(r"'[^']*'", "", stage)) or not _writes_no_file(stage)
                    or not all(_only_reads(later, _PIPE_SINKS) for later in segment.stages[index + 1:])
                    or inert_python.inline_refusal(words[2])):
                return False
    return True
