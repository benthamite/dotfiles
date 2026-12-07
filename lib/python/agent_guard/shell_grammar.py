"""Shell text split into the commands it runs, shared by the guard policies.

Moved unchanged from policies/github_write.py (2026-12-06), which judges
compound commands with it, so that the inert-text mask (inert_text) and the
policies that ask what a command runs (shared_checkout_git, masked_failure)
read a command the same way. "The hook" and _Guard below are that policy.
"""

from __future__ import annotations

import os
import re
import shlex
from dataclasses import dataclass

from .shell_text import BASH_SPACE

# compound_shell_command_p: a write piped only into these readers keeps one target.
_OUTPUT_FILTERS = {"tail", "head", "grep", "wc", "cat"}


# --- compound commands (2026-10-05) ----------------------------------------------
#
# A compound command with a write used to be denied outright, which blocked the
# ordinary `cd ~/repos/x && git fetch -q && git push` and even text that only
# quoted a write (`printf '%s' '… git push' | kill-ring-put`). A compound command
# inside the small grammar of shell_segments is now judged one and-or list
# element at a time (_Guard.compound):
#
# - Each element that runs a write is judged alone by the whole hook, in the
#   directory it runs in, so `git -C`, `gh -R`, GH_REPO and URL targets stay
#   authoritative; all writes must resolve to one repository.
# - That directory starts as the command's own context and changes only at a
#   literal `cd DIR` element. Its scope is the rest of the `&&` chain: after
#   any other connector (`;`, newline, `||`, `&`), after a `cd` that cannot be
#   resolved, and after an element whose command word may change the
#   directory (anything outside _CWD_PRESERVING, such as zoxide's `z`), the
#   directory is unknown until the next resolvable `cd`, and a write there is
#   denied unless it names its own repository (`git -C /abs/path push`, a
#   GitHub URL, `gh … -R OWNER/REPO`). A later `cd` replaces the binding.
# - An element whose every pipeline stage is a text-only command
#   (_TEXT_ONLY) with no file redirection runs no write, whatever it quotes.
#
# Anything the grammar does not model returns None and keeps the whole-command
# denial: command or process substitution outside single quotes, backticks,
# subshells and groups, heredocs, comments, `$'…'`, line continuations,
# unbalanced quotes, empty pipeline stages, a `cd` inside a pipeline, and the
# commands in _STATEFUL or an assignment-only element, which could redirect a
# later write through the environment or the directory stack. The denial names
# which of these it met (2026-12-06).
#
# One heredoc shape is inside the grammar (2026-12-06): the message of a plain
# `git commit`, written as `-m "$(cat <<'EOF' … EOF)"` or fed on standard
# input (`-F - <<'EOF'`), with a quoted delimiter, so the shell expands nothing
# in it. It is Claude Code's default commit shape, and chained with a push it
# was denied whole. The body is dropped as the inert text it is. The same
# heredoc on any other command (a shell, an interpreter, a pipeline) stays
# outside the grammar: there the body may be code.

@dataclass
class Segment:
    """One element of a top-level and-or list: its pipeline stages and the
    connector after it ("&&", "||", ";" for `;` or a newline, "&", or None)."""
    stages: list[str]
    connector: str | None
    # The element takes a quoted-delimiter heredoc, whose body was dropped.
    heredoc: bool = False

    @property
    def text(self) -> str:
        return " | ".join(self.stages)


_STATEFUL = {"pushd", "popd", "export", "declare", "typeset", "local", "readonly", "unset", "source", ".", "eval",
             "builtin", "command", "exec", "alias", "unalias", "shopt", "enable", "hash", "trap", "read", "mapfile",
             "readarray", "let", "function", "getopts", "setopt", "unsetopt", "emulate", "autoload", "zmodload",
             "chdir", "dirs", "set", "env"}
_TEXT_ONLY = {"printf", "echo", "pbcopy", "kill-ring-put"} | _OUTPUT_FILTERS
_CWD_PRESERVING = _TEXT_ONLY | {"git", "gh", "true", "false", "ls", "pwd", "test", "[", "sleep", "date", "make", "jq",
                                "sed", "awk", "rg", "find", "sort", "uniq", "diff", "tr", "cut", "tee", "mkdir", "touch",
                                "commit-own", "trash"}
_ASSIGNMENT = re.compile(r"[A-Za-z_][A-Za-z0-9_]*\+?=")
# Redirections that write no file: fd duplication and /dev/null.
_HARMLESS_REDIRECT = re.compile(r"[0-9]*>&[0-9]+-?|&>/dev/null|[0-9]*>>?/dev/null")
_GLOB_OR_EXPANSION = set("$`*?[~")
# `<<'WORD'` or `<<"WORD"`: a heredoc whose body the shell does not expand.
_QUOTED_HEREDOC = r"""<<(-?)[ \t]*(?:'([A-Za-z_][A-Za-z0-9_]*)'|"([A-Za-z_][A-Za-z0-9_]*)")"""
_HEREDOC_OPERATOR = re.compile(_QUOTED_HEREDOC + rf"(?=\Z|[{re.escape(BASH_SPACE)};&|])")
_MESSAGE_SUBSTITUTION = re.compile(r'"\$\([ \t]*cat[ \t]+' + _QUOTED_HEREDOC + r"[ \t]*\n")
_MESSAGE_SUBSTITUTION_END = re.compile(r'\n[ \t\n]*\)"')


class _OutsideGrammar(Exception):
    """What put a command outside the grammar of shell_segments."""


def _heredoc_end(command: str, start: int, delimiter: str, strip: bool) -> int | None:
    """The index after the delimiter line of the heredoc body that starts at
    START (at that line's newline, or the end of COMMAND); None without one."""
    while True:
        newline = command.find("\n", start)
        line = command[start:len(command) if newline < 0 else newline]
        if (line.lstrip("\t") if strip else line) == delimiter:
            return start + len(line)
        if newline < 0:
            return None
        start = newline + 1


def _plain_commit(segment: Segment) -> bool:
    """SEGMENT is one `git commit` or `git -C DIR commit` command: no pipe,
    no assignment before it and no other option before `commit` (`-c
    core.editor=sh` would run its standard input)."""
    if len(segment.stages) != 1 or _ASSIGNMENT.match(segment.stages[0]):
        return False
    try:
        words = shlex.split(segment.stages[0])
    except ValueError:
        return False
    if words[:1] != ["git"]:
        return False
    rest = words[3:] if words[1:2] == ["-C"] else words[1:]
    return rest[:1] == ["commit"]


def shell_segments(command: str) -> list[Segment] | None:
    """COMMAND split at its unquoted `&&`, `||`, `;`, `&` and newlines, each
    element at its pipes (`|`, `|&`); None outside the grammar described above."""
    try:
        return _parse_segments(command)
    except _OutsideGrammar:
        return None


def _parse_segments(command: str) -> list[Segment]:
    """shell_segments, raising _OutsideGrammar with what it met."""
    segments: list[Segment] = []
    stages: list[str] = []
    current: list[str] = []
    quote = None
    index, end = 0, len(command)
    pending: tuple[str, bool] | None = None  # a heredoc whose body starts at the next newline
    heredoc = False  # the element being read takes a heredoc

    def outside(what: str):
        raise _OutsideGrammar(what)

    empty = "an empty pipeline stage or list element"

    def close_stage() -> bool:
        stage = "".join(current).strip(BASH_SPACE)
        current.clear()
        if not stage:
            return False
        stages.append(stage)
        return True

    def close_segment(connector) -> bool:
        if not "".join(current).strip(BASH_SPACE):
            current.clear()
            if stages:
                return False  # `a |` followed by a connector
            # An empty element is a blank line or a trailing `;` or `&`.
            return not segments or segments[-1].connector in (";", "&")
        close_stage()
        nonlocal heredoc
        segments.append(Segment(list(stages), connector, heredoc))
        heredoc = False
        stages.clear()
        return True

    substitution = ("a command substitution (`$(…)` or backticks) other than a `git commit` message written as "
                    "`\"$(cat <<'EOF' … EOF)\"`")
    while index < end:
        char = command[index]
        following = command[index + 1:index + 2]
        if quote is not None and char == "\n" and pending:
            outside("a quoted newline on a heredoc's line")
        if quote == "'":
            current.append(char)
            quote = None if char == "'" else quote
            index += 1
            continue
        if quote == '"':
            if char == "\\":
                current.append(command[index:index + 2])
                index += 2
                continue
            if char == "`" or (char == "$" and following == "("):
                outside(substitution)
            current.append(char)
            quote = None if char == '"' else quote
            index += 1
            continue
        if char == "\\":
            if following in ("", "\n"):
                outside("a backslash line continuation")
            current.append(command[index:index + 2])
            index += 2
            continue
        if char in ("'", '"'):
            if char == "'" and current and current[-1] == "$":
                outside("`$'…'` quoting")
            if char == '"' and (opener := _MESSAGE_SUBSTITUTION.match(command, index)):
                # "$(cat <<'EOF' … EOF)": its value is the body, unexpanded.
                body_end = _heredoc_end(command, opener.end(), opener.group(2) or opener.group(3),
                                        bool(opener.group(1)))
                closer = None if body_end is None else _MESSAGE_SUBSTITUTION_END.match(command, body_end)
                if closer:
                    current.append("COMMIT_MESSAGE")
                    heredoc = True
                    index = closer.end()
                    continue
            quote = char
            current.append(char)
        elif char == "{" and current and current[-1] == "$":
            close = command.find("}", index)
            if close < 0 or any(c in command[index:close] for c in "`'\"(\\$"):
                outside("a `${…}` expansion the guard cannot follow")
            current.append(command[index:close + 1])
            index = close + 1
            continue
        elif char in "`(){}":
            outside("a backtick substitution" if char == "`" else "a subshell or group (`( … )`, `{ … }`)")
        elif char == "$" and following == "(":
            outside(substitution)
        elif char in "<>" and following == "(":
            outside("a process substitution")
        elif char == "<" and following == "<":
            operator = _HEREDOC_OPERATOR.match(command, index)
            if command[index + 2:index + 3] == "<":
                outside("a here-string")
            if not operator or pending:
                outside("a heredoc whose delimiter is not quoted (`<<'EOF'`), or more than one heredoc")
            pending = (operator.group(2) or operator.group(3), bool(operator.group(1)))
            heredoc = True
            index = operator.end()
            continue
        elif char == "#" and (not current or current[-1] in BASH_SPACE):
            outside("a `#` comment")
        elif char == "|":
            if following == "|":
                if not close_segment("||"):
                    outside(empty)
                index += 2
                continue
            if not close_stage():
                outside(empty)
            index += 2 if following == "&" else 1
            continue
        elif char == "&":
            if following == "&":
                if not close_segment("&&"):
                    outside(empty)
                index += 2
                continue
            if (current and current[-1] in "<>") or following == ">":
                current.append(char)  # 2>&1, >&2, &>file
            elif not close_segment("&"):
                outside(empty)
        elif char in ";\n":
            if char == ";" and following in (";", "&"):
                outside("a `case` statement")
            if not close_segment(";"):
                outside(empty)
            if char == "\n" and pending:
                # The heredoc body: every line up to the delimiter.
                body_end = _heredoc_end(command, index + 1, *pending)
                if body_end is None:
                    outside("a heredoc with no closing delimiter line")
                pending = None
                index = body_end
                continue
        else:
            current.append(char)
        index += 1
    if quote is not None:
        outside("an unbalanced quote")
    if pending:
        outside("a heredoc with no body")
    if not close_segment(None):
        outside(empty)
    for segment in segments:
        if segment.heredoc and not _plain_commit(segment):
            outside("a heredoc on something other than a plain `git commit` (there its body may be code)")
    return segments


def _brief(text: str, limit: int = 80) -> str:
    """TEXT on one line, cut to LIMIT characters, for a denial message."""
    text = " ".join(text.split())
    return text if len(text) <= limit else text[:limit - 1] + "…"


def _command_words(stage: str) -> list[str] | None:
    """STAGE's words from its command word on; None when it cannot be split or
    only assigns variables."""
    try:
        words = shlex.split(stage)
    except ValueError:
        return None
    while words and _ASSIGNMENT.match(words[0]):
        words = words[1:]
    return words or None


def _unquoted(stage: str) -> str:
    """STAGE with its quoted spans and escaped characters blanked."""
    return re.sub(r"""'[^']*'|"(\\.|[^"\\])*"|\\.""", " ", stage)


def _text_only(segment: Segment) -> bool:
    """Every stage is a text-only command that writes no file, so the element
    runs no write whatever its arguments quote. shell_segments already
    rejected substitutions, and no stage is an interpreter, because every
    stage is in _TEXT_ONLY."""
    for stage in segment.stages:
        words = _command_words(stage)
        if words is None or words[0] not in _TEXT_ONLY:
            return False
        if words[0] == "printf" and any(word.startswith("-v") for word in words[1:]):
            return False
        if re.search("[<>]", _HARMLESS_REDIRECT.sub(" ", _unquoted(stage))):
            return False
    return True


def _stateful(segment: Segment) -> bool:
    for stage in segment.stages:
        words = _command_words(stage)
        if words is None or words[0] in _STATEFUL or (words[0] == "cd" and len(segment.stages) > 1):
            return True
    return False


# --- hidden commands (2026-10-05) ---------------------------------------------------
#
# The write patterns need a separator before `git` or `gh`, so a write inside a
# substitution or a string run as code passed unchecked: `"$(git push)"`,
# `` `git push` ``, `eval "git push"`, `printf 'git push' | sh`; and
# `sh -c "cd x && git push"` missed its `cd`. _Hidden finds the code a command
# runs besides its own words:
#
# - the bodies of command substitutions, backticks and process substitutions
#   (outside single quotes, including those in unquoted-delimiter heredocs);
# - the string after `sh|bash|zsh|… -c`, and the arguments after it;
# - the arguments of eval, and the command xargs runs with its input appended;
# - the text a shell, `source /dev/stdin` or xargs reads: a here-string, a
#   heredoc, or the literal arguments of the earlier stages of its pipeline;
# - the literal output of a substitution used as code (`bash -c "$(printf …)"`).
#
# Each piece is judged as a whole command by the whole hook, in the directory
# the command starts in (_Guard.check_hidden). Mentions used as data (grep
# patterns, commit messages, `printf … | kill-ring-put`) are not code here.
# Text the parser cannot follow, `env -C`, `env -S` and `sudo -D` raise
# _Unparsed: then a write pattern anywhere in the command, with quotes and
# brackets ignored, denies. Not covered: scripts in files, other interpreters
# (python, node, perl), and code built from variables.

class _Unparsed(Exception):
    """Shell text _Hidden cannot follow."""


_SHELLS = {"sh", "bash", "zsh", "dash", "ksh", "mksh", "fish"}
_STDIN_PATHS = {"/dev/stdin", "-", "/dev/fd/0"}
_RESERVED = {"!", "if", "then", "else", "elif", "do", "while", "until", "time", "{", "}"}
# Wrappers that run their operand, and their options that take an argument.
_PREFIXES = {"command": "", "builtin": "", "exec": "a", "nohup": "", "nice": "n", "caffeinate": "", "stdbuf": "",
             "timeout": "sk", "sudo": "ughpCTUrt", "env": "uP"}
_REDIRECT = re.compile(r"([0-9]*)(<<<|<<-|<<|>>|>&|<&|&>>|&>|>\||<>|<|>)(.*)", re.DOTALL)
_HEREDOC_WORD = re.compile(r"__guard_heredoc_([0-9]+)__")
_SUBST_WORD = re.compile(r"__guard_subst_([0-9]+)__")
_HIDDEN_DEPTH = 8


def _ansi_c(text: str) -> str:
    """The value of a `$'…'` body."""
    try:
        return text.encode("latin-1", "backslashreplace").decode("unicode_escape")
    except UnicodeDecodeError as error:
        raise _Unparsed from error


class _Scanner:
    """COMMAND's top-level substitution and heredoc bodies, and its text
    (outer) with each substitution replaced by the word __guard_subst_N__, each
    heredoc operand by __guard_heredoc_N__, `$'…'` by its single-quoted value
    and `${…}` by a word.

    The OUT argument collects the top-level text; it is None inside a
    substitution body, whose own substitutions are found when that body is
    judged as a command of its own."""

    def __init__(self, command: str):
        self.text = command
        self.substitutions: list[str] = []
        self.heredocs: dict[int, str] = {}
        self.pending: list[tuple[str, bool, bool, int | None]] = []
        self.arithmetic = 0
        out: list[str] = []
        self.code(0, None, out)
        if self.pending:
            raise _Unparsed
        self.outer = "".join(out)

    def code(self, i: int, closer: str | None, out: list[str] | None) -> int:
        text, end, depth = self.text, len(self.text), 0
        while i < end:
            char, following = text[i], text[i + 1:i + 2]
            if char == "\\":
                self.emit(out, text[i:i + 2])
                i += 2
            elif char == "'":
                close = text.find("'", i + 1)
                if close < 0:
                    raise _Unparsed
                self.emit(out, text[i:close + 1])
                i = close + 1
            elif char == "$" and following == "'":
                close = i + 2
                while close < end and text[close] != "'":
                    close += 2 if text[close] == "\\" else 1
                if close >= end:
                    raise _Unparsed
                self.emit(out, shlex.quote(_ansi_c(text[i + 2:close])))
                i = close + 1
            elif char == '"':
                self.emit(out, char)
                i = self.expansions(i + 1, out, '"')
            elif char == "`":
                i = self.backtick(i, out)
            elif char in "$<>" and following == "(":
                i = self.substitution(i, out)
            elif char == "$" and following == "{":
                i = self.parameter(i + 2, out)
            elif text.startswith("<<<", i):
                self.emit(out, "<<<")
                i += 3
            elif char == "<" and following == "<" and not self.arithmetic:
                i = self.heredoc_operator(i + 2, out)
            elif char == "\n" and self.pending:
                self.emit(out, char)
                i = self.heredoc_bodies(i + 1, out is not None)
            elif char == "#" and (i == 0 or text[i - 1] in BASH_SPACE + ";&|()"):
                close = text.find("\n", i)
                i = end if close < 0 else close
            else:
                if char == "(":
                    depth += 1
                elif char == ")":
                    if depth == 0 and closer == ")":
                        return i
                    depth = max(depth - 1, 0)  # a stray `)` at top level: a case pattern
                self.emit(out, char)
                i += 1
        if closer is not None:
            raise _Unparsed
        return i

    @staticmethod
    def emit(out: list[str] | None, text: str):
        if out is not None:
            out.append(text)

    def record(self, out: list[str] | None, body: str):
        if out is not None:
            out.append(f" __guard_subst_{len(self.substitutions)}__ ")
            self.substitutions.append(body)

    def expansions(self, i: int, out: list[str] | None, terminator: str | None, end: int | None = None) -> int:
        """Inside double quotes (TERMINATOR '"') or a heredoc body (up to END):
        backslashes, backticks, `$(` and `${` stay active."""
        text, end = self.text, len(self.text) if end is None else end
        while i < end:
            char, following = text[i], text[i + 1:i + 2]
            if char == "\\":
                self.emit(out, text[i:i + 2])
                i += 2
            elif char == terminator:
                self.emit(out, char)
                return i + 1
            elif char == "`":
                i = self.backtick(i, out)
            elif char == "$" and following == "(":
                i = self.substitution(i, out)
            elif char == "$" and following == "{":
                i = self.parameter(i + 2, out)
            else:
                self.emit(out, char)
                i += 1
        if terminator is not None:
            raise _Unparsed
        return i

    def backtick(self, i: int, out: list[str] | None) -> int:
        close = i + 1
        while close < len(self.text) and self.text[close] != "`":
            close += 2 if self.text[close] == "\\" else 1
        if close >= len(self.text):
            raise _Unparsed
        self.record(out, re.sub(r"\\([\\`$])", r"\1", self.text[i + 1:close]))
        return close + 1

    def substitution(self, i: int, out: list[str] | None) -> int:
        arithmetic = self.text[i:i + 3] == "$(("
        self.arithmetic += arithmetic
        close = self.code(i + 2, ")", None)
        self.arithmetic -= arithmetic
        self.record(out, self.text[i + 2:close])
        return close + 1

    def parameter(self, i: int, out: list[str] | None) -> int:
        """`${…}` up to its `}`; substitutions inside it still run."""
        scratch = [] if out is not None else None
        text, depth = self.text, 0
        while i < len(text):
            char, following = text[i], text[i + 1:i + 2]
            if char == "\\":
                i += 2
            elif char == '"':
                i = self.expansions(i + 1, scratch, '"')
            elif char == "`":
                i = self.backtick(i, scratch)
            elif char == "$" and following == "(":
                i = self.substitution(i, scratch)
            elif char == "$" and following == "{":
                depth += 1
                i += 2
            elif char == "}":
                if depth == 0:
                    if out is not None:
                        out.extend(word for word in scratch if word.startswith(" __guard_subst_"))
                        out.append(" __guard_var__ ")
                    return i + 1
                depth -= 1
                i += 1
            else:
                i += 1
        raise _Unparsed

    def heredoc_operator(self, i: int, out: list[str] | None) -> int:
        text = self.text
        strip = text[i:i + 1] == "-"
        i += strip
        while i < len(text) and text[i] in " \t":
            i += 1
        word, quoted = [], False
        while i < len(text) and text[i] not in BASH_SPACE + ";&|<>()":
            char = text[i]
            if char in "'\"":
                close = text.find(char, i + 1)
                if close < 0:
                    raise _Unparsed
                word.append(text[i + 1:close])
                quoted, i = True, close + 1
            elif char == "\\":
                word.append(text[i + 1:i + 2])
                quoted, i = True, i + 2
            else:
                word.append(char)
                i += 1
        delimiter = "".join(word)
        if not delimiter:
            raise _Unparsed
        index = None
        if out is not None:
            index = len(self.heredocs)
            self.heredocs[index] = ""
            out.append(f" <<__guard_heredoc_{index}__ ")
        self.pending.append((delimiter, strip, not quoted, index))
        return i

    def heredoc_bodies(self, i: int, recording: bool) -> int:
        text = self.text
        for delimiter, strip, expands, index in self.pending:
            start = i
            while True:
                newline = text.find("\n", i)
                line = text[i:len(text) if newline < 0 else newline]
                if (line.lstrip("\t") if strip else line) == delimiter:
                    body_end, i = i, (len(text) if newline < 0 else newline + 1)
                    break
                if newline < 0:
                    body_end = i = len(text)  # bash reads to the end, with a warning
                    break
                i = newline + 1
            if index is not None:
                self.heredocs[index] = text[start:body_end]
            if expands and recording:
                self.expansions(start, [], None, body_end)
        self.pending.clear()
        return i


@dataclass
class Element:
    """One pipeline of a command, wherever it is nested: its stages, the
    operator after it, the open subshells it is in, outermost first, and how
    many are open at that operator."""
    stages: list[str]
    connector: str
    group: tuple[int, ...]
    level: int


def _pipelines(outer: str) -> list[list[str]]:
    """OUTER split into pipelines of stages at its unquoted control operators,
    parentheses and standalone braces."""
    return [element.stages for element in pipeline_elements(outer)]


def pipeline_elements(outer: str) -> list[Element]:
    """_pipelines with what joins them. The operator after a group is also the
    one after the group's last pipeline: `(a | b) && c`."""
    pipelines: list[Element] = []
    stages, current = [], []
    groups: list[int] = []
    quote, i = None, 0

    def close_stage():
        stage = "".join(current).strip(BASH_SPACE)
        current.clear()
        if stage:
            stages.append(stage)

    def close_pipeline(connector: str):
        close_stage()
        if stages:
            pipelines.append(Element(list(stages), connector, tuple(groups), len(groups)))
        elif pipelines and pipelines[-1].connector in (")", "}"):
            pipelines[-1].connector, pipelines[-1].level = connector, len(groups)
        stages.clear()
        if connector == "(":
            groups.append(i)
        elif connector == ")" and groups:
            groups.pop()

    while i < len(outer):
        char, following, previous = outer[i], outer[i + 1:i + 2], outer[i - 1:i]
        if char == "\\" and quote != "'":
            current.append(outer[i:i + 2])
            i += 2
            continue
        if quote:
            quote = None if char == quote else quote
            current.append(char)
        elif char in "'\"":
            quote = char
            current.append(char)
        elif char == "|" and following != "|":
            close_stage()
            i += 2 if following == "&" else 1
            continue
        elif char in "|&" and following == char:
            close_pipeline(char * 2)
            i += 2
            continue
        elif char == "&" and (previous in ("<", ">") or following == ">"):
            current.append(char)
        elif char in ";\n()&" or (char in "{}" and (not previous or previous in BASH_SPACE + ";&|")
                                   and following in ("", *BASH_SPACE, ";")):
            close_pipeline(";" if char == "\n" else char)
        else:
            current.append(char)
        i += 1
    close_pipeline("")
    return pipelines


def runs_several_commands(command: str) -> bool:
    """Whether COMMAND is a list of commands (`;`, `&&`, `||`, `&`, newlines,
    groups, loops), not one command or pipeline. Text the parser cannot follow
    counts when it holds one of those operators."""
    try:
        return len(_pipelines(_Scanner(command).outer)) > 1
    except (_Unparsed, RecursionError):
        return re.search(r"[;\n]|&&|\|\|", command.strip(BASH_SPACE)) is not None


def _strip_prefixes(words: list[str]) -> list[str]:
    """WORDS from the command a stage runs, past assignments, reserved words
    and wrappers that run their operand; _Unparsed for a wrapper that changes
    directory or splits a string into a command."""
    i = 0
    while i < len(words):
        word = words[i]
        name = os.path.basename(word)
        if _ASSIGNMENT.match(word) or word in _RESERVED:
            i += 1
            continue
        if name not in _PREFIXES:
            break
        if name == "command" and words[i + 1:i + 2] in (["-v"], ["-V"]):
            return []
        i += 1
        while i < len(words):
            option = words[i]
            if name in ("env", "sudo") and option.startswith(("-C", "-D", "-S", "--chdir", "--split-string")):
                raise _Unparsed
            if name == "env" and _ASSIGNMENT.match(option):
                i += 1
            elif option == "--":
                i += 1
                break
            elif option.startswith("--"):
                i += 1
            elif option.startswith("-") and len(option) > 1:
                i += 2 if len(option) == 2 and option[1] in _PREFIXES[name] else 1
            else:
                break
        if name == "timeout":
            i += 1  # the duration
    return words[i:]


class _Hidden:
    """The code hidden in COMMAND (see above): codes, a list of shell texts."""

    def __init__(self, command: str):
        self.scanner = _Scanner(command)
        self.codes: list[str] = list(self.scanner.substitutions)
        self.output_parts: list[str] = []
        for pipeline in _pipelines(self.scanner.outer):
            produced: list[str] = []
            for index, stage in enumerate(pipeline):
                words, fed = self.stage(stage)
                stdin = fed if fed is not None else ("\n".join(produced) if index else None)
                if words:
                    self.analyze(words, stdin)
                produced.append(self.literal(words, stage))
                if fed:
                    produced.append(fed)
            self.output_parts.extend(produced)

    @property
    def output(self) -> str:
        """The literal text COMMAND prints, as far as its arguments and fed
        text tell (scanned as code wherever the command's output is run)."""
        return "\n".join(self.output_parts)

    def stage(self, stage: str) -> tuple[list[str], str | None]:
        """STAGE's command words without redirections, and the text a
        here-string or heredoc feeds it."""
        try:
            raw = shlex.split(stage)
        except ValueError as error:
            raise _Unparsed from error
        words, fed, i = [], None, 0
        while i < len(raw):
            match = _REDIRECT.fullmatch(raw[i])
            if not match:
                words.append(raw[i])
                i += 1
                continue
            target = match.group(3)
            if not target and i + 1 < len(raw):
                target, i = raw[i + 1], i + 1
            i += 1
            if match.group(2) == "<<<":
                fed = self.expand(target)
            elif match.group(2) in ("<<", "<<-") and (heredoc := _HEREDOC_WORD.fullmatch(target)):
                fed = self.scanner.heredocs.get(int(heredoc.group(1)), "")
        return _strip_prefixes(words), fed

    def expand(self, word: str) -> str:
        """WORD with each substitution replaced by its literal output."""
        return _SUBST_WORD.sub(lambda match: _Hidden(self.scanner.substitutions[int(match.group(1))]).output, word)

    def literal(self, words: list[str], stage: str) -> str:
        arguments = [self.expand(word) for word in words[1:] if word not in ("-e", "-n", "-E")]
        return " ".join(arguments).replace("\\n", "\n")

    def analyze(self, words: list[str], stdin: str | None):
        name = os.path.basename(words[0])
        if name in _SHELLS:
            i, command_string, reads_stdin = 1, False, False
            while i < len(words):
                word = words[i]
                if word == "--":
                    i += 1
                    break
                if word in ("-o", "+o", "-O", "+O", "--rcfile", "--init-file"):
                    i += 2
                elif word.startswith("--"):
                    i += 1
                elif word[:1] in "-+" and len(word) > 1:
                    command_string |= word[0] == "-" and "c" in word[1:]
                    reads_stdin |= "s" in word[1:]
                    i += 1
                else:
                    break
            operands = words[i:]
            if command_string:
                self.codes.extend(self.expand(word) for word in operands)
            elif operands and not reads_stdin:
                self.script(operands[0], stdin)
            elif stdin:
                self.codes.append(stdin)
        elif name == "eval":
            self.codes.append(self.expand(" ".join(words[1:])))
        elif name in ("source", "."):
            if len(words) > 1:
                self.script(words[1], stdin)
        elif name == "xargs":
            self.xargs(words[1:], stdin or "")

    def script(self, operand: str, stdin: str | None):
        """A shell or `source` reading OPERAND as its script; a file's
        contents are unknown."""
        if operand in _STDIN_PATHS:
            if stdin:
                self.codes.append(stdin)
        elif _SUBST_WORD.search(operand):
            self.codes.append(self.expand(operand))

    def xargs(self, words: list[str], stdin: str):
        i, replace = 0, None
        while i < len(words) and words[i].startswith("-") and words[i] != "-":
            word = words[i]
            i += 1
            if word == "--":
                break
            if word.startswith("--replace"):
                replace = word.partition("=")[2] or "{}"
            elif word.startswith("-i"):
                replace = word[2:] or "{}"
            elif not word.startswith("--") and word[1] in "IJLnPsEdaRS":
                argument = word[2:]
                if not argument and i < len(words):
                    argument, i = words[i], i + 1
                if word[1] in "IJ":
                    replace = argument
        command, arguments = words[i:] or ["echo"], " ".join(stdin.split())
        if replace:
            self.codes.append(shlex.join(word.replace(replace, arguments) for word in command))
        else:
            self.codes.append(f"{shlex.join(command)} {arguments}".rstrip())


def hidden_commands(command: str) -> list[str]:
    """The shell texts COMMAND runs as code besides its own words; raises
    _Unparsed when it cannot tell."""
    return [code for code in _Hidden(command).codes if code.strip(BASH_SPACE)]
