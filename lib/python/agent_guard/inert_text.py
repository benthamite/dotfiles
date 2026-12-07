"""One mask for text a command only carries: what github_write, sensitive_read
and destructive scan instead of the raw command (2026-12-06).

Those guards look for words such as `git push`, `.env` or `rm -rf` in command
text, so they also denied a command that only prints, stages or searches for
the words. mask_inert_text removes three kinds of text, and nothing else:

- the body of a heredoc read by a data sink (shell_text.mask_heredoc_bodies);
- the quoted arguments of `echo` or `printf` when every later stage of the
  pipeline is in _PIPE_SINKS and no stage writes a file;
- the pattern of `grep`, `rg` or a print-only `sed -n` when every later stage
  only reads text. Their file operands stay in the scan.

The last two need the whole command to fit shell_grammar's plain `&&`/`;`
grammar, with no substitution, group, loop, function, alias or other command
that changes what a later word means. Text fed to a shell, an interpreter,
xargs or a file therefore stays, and so does everything the parser cannot
follow.
"""

from __future__ import annotations

import os
import re
import shlex

from .shell_grammar import (_ASSIGNMENT, _HARMLESS_REDIRECT, _OutsideGrammar, _parse_segments, _stateful, _unquoted)
from .shell_text import BASH_SPACE, HANDOFF_SINKS, mask_heredoc_bodies

PLACEHOLDER = "INERT_TEXT"

# Programs that only pass on, count or stage what they read on standard input.
# Not `tee` (writes a file), `sort` (--files0-from opens the files its input
# names), git or gh (the input can be the write itself).
_PIPE_SINKS = HANDOFF_SINKS | {"pbcopy", "cat", "head", "tail", "wc", "grep", "tr", "cut", "fold", "nl", "column"}
_READERS = _PIPE_SINKS | {"sort", "uniq", "rg", "egrep", "fgrep"}
_COMPOUND_WORDS = {"if", "then", "elif", "else", "fi", "for", "while", "until", "select", "case", "esac", "do", "done",
                   "function", "coproc"}
_CANDIDATE = re.compile(r"\b(?:echo|printf|[ef]?grep|rg|sed)\b")
_PLAIN_WORD = re.compile(r"[A-Za-z0-9_./:@%+=,-]+")

# Options of grep and rg, as far as the first operand (the pattern) depends on
# them. An option outside these lists leaves the command unmasked.
_GREP_FLAGS = set("aEFGHhIiLlnoPqRrsUvwxyZzc0")
_RG_FLAGS = set("aFHIiLlNnoPpqSsUuvwxc0.")
_GREP_VALUES = set("ABCme")
_RG_VALUES = set("ABCmegtT")
_LONG_FLAGS = {"--" + name for name in (
    "color colour text count extended-regexp fixed-strings perl-regexp basic-regexp with-filename no-filename "
    "ignore-case files-with-matches files-without-match line-number no-line-number only-matching quiet silent "
    "recursive no-messages invert-match word-regexp line-regexp null hidden no-ignore no-heading heading "
    "smart-case case-sensitive multiline").split()}
_LONG_VALUES = {"--" + name for name in (
    "include exclude exclude-dir after-context before-context context max-count regexp color colour glob iglob type "
    "type-not").split()}
# `sed -n` scripts that only print a range: numbers, `$` or /patterns/, then `p`.
_SED_ADDRESS = r"(?:[0-9]+|\$|/(?:[^/\\\n]|\\[^\n])*/)"
_SED_PRINT = re.compile(rf"{_SED_ADDRESS}(?:,{_SED_ADDRESS})?p")


def _words(stage: str) -> list[tuple[int, int, str]]:
    """The words of STAGE: start, end and value of each. The grammar has
    already checked that its quotes balance."""
    words, start, i = [], None, 0
    while i <= len(stage):
        char = stage[i:i + 1]
        if not char or char in BASH_SPACE:
            if start is not None:
                words.append((start, i, "".join(shlex.split(stage[start:i]))))
                start = None
            i += 1
            continue
        start = i if start is None else start
        if char == "\\":
            i += 2
        elif char == "'":
            i = stage.index("'", i + 1) + 1
        elif char == '"':
            i += 1
            while stage[i] != '"':
                i += 2 if stage[i] == "\\" else 1
            i += 1
        else:
            i += 1
    return words


def _writes_no_file(stage: str) -> bool:
    return re.search("[<>]", _HARMLESS_REDIRECT.sub(" ", _unquoted(stage))) is None


def _only_reads(stage: str, programs: set[str] | frozenset[str]) -> bool:
    """STAGE is one of PROGRAMS, with no assignment before it, no file
    redirection and no option that makes it open the files its input names."""
    words = _words(stage)
    return (bool(words) and not _ASSIGNMENT.match(stage) and os.path.basename(words[0][2]) in programs
            and _writes_no_file(stage) and not any(value.startswith(("--files0", "--pre", "--compress-prog"))
                                                   for _, _, value in words[1:]))


def _constant(raw: str) -> bool:
    """The shell passes RAW on as it stands: one quoted span without an
    expansion, or a word of ordinary characters."""
    if re.fullmatch(r"'[^']*'", raw):
        return True
    if re.fullmatch(r'"(?:[^"\\]|\\.)*"', raw, re.DOTALL):
        return "$" not in raw and "`" not in raw
    return _PLAIN_WORD.fullmatch(raw) is not None


def _grep_patterns(words: list[tuple[int, int, str]], rg: bool) -> list[int]:
    """The indexes in WORDS of a grep or rg command's patterns; [] when its
    options are not all known."""
    flags, values = (_RG_FLAGS, _RG_VALUES) if rg else (_GREP_FLAGS, _GREP_VALUES)
    explicit, operands, i = [], [], 1
    while i < len(words):
        word = words[i][2]
        if word == "--":
            operands.extend(range(i + 1, len(words)))
            break
        if word.startswith("--"):
            name, joined, _ = word.partition("=")
            if word == "--context" and not rg:
                return []    # grep's value is optional and only attached, so the next word is the pattern
            if joined and name in _LONG_VALUES:
                if name == "--regexp":
                    return []
            elif word in _LONG_FLAGS:
                pass
            elif name in _LONG_VALUES and i + 1 < len(words):
                i += 1
                if name == "--regexp":
                    explicit.append(i)
            else:
                return []
        elif word.startswith("-") and len(word) > 1:
            if not re.fullmatch(r"-[0-9]+", word):
                for position, letter in enumerate(word[1:], 1):
                    if letter in values:
                        attached = word[position + 1:]
                        if letter == "e":
                            if attached or i + 1 >= len(words):
                                return []
                            explicit.append(i + 1)
                        i += 0 if attached else 1
                        break
                    if letter not in flags:
                        return []
        else:
            operands.append(i)
        i += 1
    return explicit or operands[:1]


def _sed_script(words: list[tuple[int, int, str]]) -> list[int]:
    """The index of the script of a print-only `sed -n`, or []."""
    i, quiet = 1, False
    while i < len(words) and re.fullmatch(r"-[nEr]+", words[i][2]):
        quiet |= "n" in words[i][2]
        i += 1
    if (not quiet or i >= len(words) or not _SED_PRINT.fullmatch(words[i][2])
            or any(value.startswith("-") for _, _, value in words[i + 1:])):
        return []
    return [i]


def _jq_filter(words: list[tuple[int, int, str]]) -> list[int]:
    """The index of a jq command's filter, or [] when its options are not all
    plain output flags or the filter could load a file (`import`, `include`)."""
    i = 1
    while i < len(words) and re.fullmatch(r"-[rcesSnjaCM]+", words[i][2]):
        i += 1
    if i >= len(words) or words[i][2].startswith("-") or re.search(r"\b(?:import|include)\b", words[i][2]):
        return []
    return [] if any(value.startswith("-") for _, _, value in words[i + 1:]) else [i]


def _masked_stage(stage: str, later: list[str], jq: bool = False) -> str:
    """STAGE with its inert arguments replaced, given the LATER stages of its pipeline."""
    words = _words(stage)
    if not words or _ASSIGNMENT.match(stage) or not _writes_no_file(stage):
        return stage
    program = os.path.basename(words[0][2])
    if program in ("echo", "printf"):
        if not later or not all(_only_reads(s, _PIPE_SINKS) for s in later):
            return stage
        if program == "printf" and any(value.startswith("-v") for _, _, value in words[1:]):
            return stage
        chosen = [i for i in range(1, len(words)) if stage[words[i][0]] in "'\""]
    elif program in ("grep", "egrep", "fgrep", "rg", "sed"):
        if not all(_only_reads(s, _READERS) for s in later):
            return stage
        chosen = _sed_script(words) if program == "sed" else _grep_patterns(words, program == "rg")
    elif program == "jq" and jq:
        if not all(_only_reads(s, _READERS) for s in later):
            return stage
        chosen = _jq_filter(words)
    else:
        return stage
    for i in sorted(chosen, reverse=True):
        start, end, _ = words[i]
        if _constant(stage[start:end]):
            stage = stage[:start] + PLACEHOLDER + stage[end:]
    return stage


def mask_data_arguments(command: str, jq: bool = False) -> str:
    """COMMAND with the echo/printf text and search patterns described above
    replaced by PLACEHOLDER; COMMAND itself when its shape is not proven.
    With JQ, jq filters too: `.env` in one is a JSON key. A filter can print
    the environment (`env`, `$ENV`), so only a check for file names may pass it."""
    if not _CANDIDATE.search(command) and not (jq and re.search(r"\bjq\b", command)):
        return command
    try:
        segments = _parse_segments(command)
    except _OutsideGrammar:
        return command
    for segment in segments:
        if segment.heredoc or _stateful(segment) or any(
                re.split(rf"[{re.escape(BASH_SPACE)}]", stage, maxsplit=1)[0] in _COMPOUND_WORDS
                for stage in segment.stages):
            return command
    out, position = [], 0
    for segment in segments:
        for index, stage in enumerate(segment.stages):
            # Stages are slices of COMMAND in order, separated by blanks and operators only.
            start = command.find(stage, position)
            if start < 0 or command[position:start].strip(BASH_SPACE + "|&;"):
                return command
            out += [command[position:start], _masked_stage(stage, segment.stages[index + 1:], jq)]
            position = start + len(stage)
    return "".join(out) + command[position:]


def mask_inert_text(command: str, heredocs: str = "sinks", jq: bool = False) -> str:
    """COMMAND without the text it only carries. HEREDOCS is the
    mask_heredoc_bodies mode: "sinks", or "handoff" for a guard that must
    still see a script written with `cat > FILE` and run later."""
    return mask_heredoc_bodies(mask_data_arguments(command, jq), heredocs)
