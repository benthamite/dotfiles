"""Bulk file traversals from an agent running inside Emacs.

macOS's XProtect watches scripted commands. It reads host-like words on a
command line as hosts and checks them against Apple's reputation list; on a
bad verdict it kills the whole "container", which for a session inside Emacs
is Emacs itself: no crash report, no kill-emacs-hook. A file name can be a
host name (any NAME.org note), so a command line carrying thousands of file
names has thousands of chances to hold a listed one. Established on
2026-11-23 from XProtect's block history (claude/context/xprotect-kills.md);
until then the kills of 2026-09-13/14, 2026-11-17 (`tr '\\n' '\\0' < files.txt
| xargs -0 rg` over ~12,000 org-id files) and 2026-11-20 (a full
`export-notes.el` scan of 5,276 notes) were put down to opening thousands of
files. This policy keeps long name lists off command lines; it does not know
which names are listed.

Only sessions inside Emacs are checked (CLAUDE_BUFFER_NAME,
CODEX_BUFFER_NAME or INSIDE_EMACS in the environment). Denied when the file
list has more than MAX_FILES entries:
- `PRODUCER | ... | xargs CMD`, where the list comes from a file (`< F`,
  `cat F`, `xargs -a F`), `git ls-files`, `find`/`fd`/`bfs`, or
  `rg --files`;
- `for VAR in $(PRODUCER)` with the same producers.
Lists are counted at check time (a file's lines, `git ls-files`'s output, a
directory walk that stops at MAX_FILES + 1), after one `find -name` or
`-iname`, a `-mtime -N` beside it, and any `head -N`. A list the guard cannot resolve
statically is allowed: this catches accidents, not evasion. A single search
process over a directory (`rg PATTERN DIR`) is left to search_root.
"""

from __future__ import annotations

import fnmatch
import os
import re
import subprocess
import time

from ..codex_payload import _extract_substitutions, _split_segments, _tokenize
from ..core import Call, Result
from ..shell_text import mask_heredoc_bodies
from .search_root import _command_start, _home, _shell_contexts, resolve

MAX_FILES = 500
MAX_VISITED = 50_000
EMACS_ENV = ("CLAUDE_BUFFER_NAME", "CODEX_BUFFER_NAME", "INSIDE_EMACS")
# xargs commands that do not open the listed files.
_HARMLESS = frozenset({"echo", "printf", "kill", "basename", "dirname"})
_WALKERS = frozenset({"find", "gfind", "bfs", "fd", "fdfind"})

REASON = ("BLOCKED: this command puts {count} file names on command lines from a shell inside Emacs "
          "({what}). XProtect reads file names as host names and kills Emacs itself when one is on "
          "Apple's reputation list (2026-11-23; claude/context/xprotect-kills.md in dotfiles). "
          "Instead: work on the few files you need; use the project's own entry point "
          "(e.g. stafforini.com's scripts/export-notes.sh, or EXPORT_FILE_LIST for one note); or use "
          "one search process over a directory (`rg PATTERN DIR`, `git grep`) rather than a file list. "
          f"Limit: {MAX_FILES} files ({__name__}).")


def inside_emacs(call: Call) -> bool:
    return any(call.env.get(name) for name in EMACS_ENV)


def _count_lines(path: str, cap: int) -> int:
    count = 0
    with open(path, "rb") as handle:
        for _ in handle:
            count += 1
            if count > cap:
                break
    return count


def _modified_since(path: str, cutoff: float) -> bool:
    try:
        return os.lstat(path).st_mtime >= cutoff
    except OSError:
        return True    # unreadable: count it


def _walk_count(root: str, cap: int, name_filter: tuple[str, bool, int | None] | None = None) -> int:
    """Files under ROOT, counted up to CAP + 1; with NAME_FILTER (see
    _name_filter), only the names `find` would print. A tree of more than
    MAX_VISITED files counts as over the cap."""
    count = visited = 0
    pattern, ignore_case, days = name_filter or (None, False, None)
    # `find -mtime -N` rounds ages up to whole days; a day's margin keeps this
    # count from ever being lower than find's.
    cutoff = None if days is None else time.time() - (days + 1) * 86400
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames[:] = [d for d in dirnames if d != ".git"]
        visited += len(filenames)
        if pattern is None:
            count += len(filenames)
        else:
            names = filenames + dirnames
            if ignore_case:
                matched = [name for name in names if fnmatch.fnmatchcase(name.lower(), pattern.lower())]
            else:
                matched = fnmatch.filter(names, pattern)
            if cutoff is not None:
                matched = [name for name in matched if _modified_since(os.path.join(dirpath, name), cutoff)]
            count += len(matched)
        if count > cap:
            break
        if visited > MAX_VISITED:
            return cap + 1
    return count


# `find` words that only test names or combine tests. With any other (an action
# such as -printf or -exec), its output may not be one name per line.
_FIND_LOGIC = {"!", "-not", "-o", "-or", ",", "(", ")", "-prune"}
_FIND_TESTS = {"-a", "-and", "-type", "-name", "-path", "-size", "-mtime", "-mmin", "-newer", "-empty", "-print", "-xdev", "-H", "-L", "-P"}
_FIND_PLAIN = _FIND_TESTS | _FIND_LOGIC | {"-iname", "-ipath", "-wholename", "-regex", "-user", "-perm"}


def _plain_find(args: list[str]) -> bool:
    return all(a in _FIND_PLAIN or re.fullmatch(r"-[0-9]+[A-Za-z]?", a) or not a.startswith("-") for a in args)


def _name_filter(args: list[str]) -> tuple[str, bool, int | None] | None:
    """(pattern, ignore case, days) for a plain `find` with one `-name` or
    `-iname`, which no -print precedes. DAYS is N when the find also has one
    `-mtime -N` (modified in the last N days), else None; any other -mtime
    form is not read, so the count is then by name alone."""
    names = [a for a in args if a in ("-name", "-iname")]
    if (not _plain_find(args) or len(names) != 1
            or any(a in _FIND_LOGIC or (a in _FIND_PLAIN - _FIND_TESTS and a != "-iname") for a in args)):
        return None
    position = args.index(names[0]) + 1
    if "-print" in args[:position] or position >= len(args) or "$" in args[position] or "__CODEX_SUB_" in args[position]:
        return None
    days = None
    if args.count("-mtime") == 1 and args[-1] != "-mtime":
        value = args[args.index("-mtime") + 1]
        days = int(value[1:]) if re.fullmatch(r"-[0-9]{1,4}", value) else None
    return args[position], names[0] == "-iname", days


def _head_limit(words: list[str]) -> int | None:
    """N for a `head` that passes on at most N lines."""
    pos = _command_start(words)
    if pos >= len(words) or os.path.basename(words[pos]) != "head":
        return None
    match = re.fullmatch(r"(?:-n ?|-)([0-9]{1,9})", " ".join(words[pos + 1:]))
    return int(match[1]) if match else (10 if pos + 1 == len(words) else None)


def _git_count(args: list[str], cwd: str | None) -> int | None:
    if cwd is None:
        return None
    try:
        out = subprocess.run(["git", "-C", cwd, "ls-files", *[a for a in args if not a.startswith("-")]],
                             capture_output=True, timeout=5, check=False).stdout
    except (OSError, subprocess.SubprocessError):
        return None
    return out.count(b"\n") + out.count(b"\0")


def _nul_separated(words: list[str]) -> bool:
    """Whether WORDS ask for NUL separators, which `head` does not count."""
    return any(word in ("-print0", "--print0", "-z", "-Z", "--null") or re.fullmatch(r"-[A-Za-z]*0[A-Za-z0-9]*", word)
               for word in words)


def _one_name_per_line(words: list[str]) -> bool:
    """Whether a file-list producer prints one name per line."""
    pos = _command_start(words)
    tool, args = os.path.basename(words[pos]), words[pos + 1:]
    if tool in ("find", "gfind", "bfs"):
        return _plain_find(args)
    return not any(a in ("-x", "-X", "--exec", "--exec-batch", "--format") or a.startswith("--format=") for a in args)


def _keeps_lines(words: list[str]) -> bool:
    """Whether a filter passes its input's lines on without joining them."""
    pos = _command_start(words)
    if pos >= len(words):
        return False
    tool, args = os.path.basename(words[pos]), words[pos + 1:]
    operands = sum(not a.startswith("-") for a in args)
    return (tool in ("sort", "uniq") and not operands) or (tool in ("grep", "egrep", "fgrep", "rg") and operands == 1)


def _list_count(stages: list[list[str]], cwd: str | None, home: str, consumer: list[str] = []) -> tuple[int, str] | None:
    """(file count, description) of the names the pipeline STAGES pass to the
    CONSUMER. `head` lowers the count only while each line holds one name."""
    narrow = not any(os.path.basename(word) == "xargs" for stage in stages for word in stage)
    source, lines = None, False
    plain = narrow and not _nul_separated([word for stage in [*stages, consumer] for word in stage])
    for stage in stages:
        found = _producer_count(stage, cwd, home, narrow)
        limit = _head_limit(stage)
        if found:
            source, lines = found, plain and _one_name_per_line(stage)
        elif limit is not None:
            if source and lines:
                source = (min(source[0], limit), source[1])
        elif not _keeps_lines(stage):
            lines = False
    return source


def _producer_count(words: list[str], cwd: str | None, home: str, narrow: bool = True) -> tuple[int, str] | None:
    """(file count, description) of a file-list producer, or None. With NARROW,
    `find -name` counts only the matching names."""
    pos = _command_start(words)
    if pos >= len(words):
        return None
    tool, args = os.path.basename(words[pos]), words[pos + 1:]
    if "<" in args[:-1]:
        path = resolve(args[args.index("<") + 1], cwd, home)
        if path and os.path.isfile(path):
            return _count_lines(path, MAX_FILES), f"a list read from {path}"
    if tool == "cat" and args and not args[0].startswith("-"):
        path = resolve(args[0], cwd, home)
        if path and os.path.isfile(path):
            return _count_lines(path, MAX_FILES), f"a list read from {path}"
    if tool == "git" and args[:1] == ["ls-files"]:
        count = _git_count(args[1:], cwd)
        return (count, "`git ls-files`") if count is not None else None
    if tool in _WALKERS or (tool == "rg" and "--files" in args):
        if any(a in ("-maxdepth", "--max-depth", "-d") for a in args):
            return None
        if tool in ("find", "gfind", "bfs"):    # roots come before the first expression word
            roots = []
            for arg in args:
                if arg.startswith("-") or arg in ("!", "(", ")"):
                    break
                roots.append(arg)
        else:
            operands = [a for a in args if not a.startswith("-")]
            roots = operands[1:] if tool in ("fd", "fdfind") else operands    # fd PATTERN PATH...
        roots = roots or ["."]
        name_filter = _name_filter(args) if narrow and tool in ("find", "gfind", "bfs") else None
        total = 0
        for root in roots:
            path = resolve(root, cwd, home)
            if not path or not os.path.isdir(path):
                return None
            total += _walk_count(path, MAX_FILES, name_filter)
        return total, f"`{tool}` over {', '.join(roots)}"
    return None


def _xargs_findings(segments, cwd, home) -> list[str]:
    findings = []
    pipeline: list[list[str]] = []
    for words, terminator in segments:
        pipeline.append(words)
        pos = _command_start(words)
        if pos < len(words) and os.path.basename(words[pos]) == "xargs":
            args = words[pos + 1:]
            source = None
            for flag in ("-a", "--arg-file"):
                if flag in args[:-1]:
                    path = resolve(args[args.index(flag) + 1], cwd, home)
                    if path and os.path.isfile(path):
                        source = (_count_lines(path, MAX_FILES), f"a list read from {path}")
            if source is None and len(pipeline) > 1:
                source = _list_count(pipeline[:-1], cwd, home, args)
            command = next((a for a in args if not a.startswith("-")), "echo")
            if source and source[0] > MAX_FILES and os.path.basename(command) not in _HARMLESS:
                findings.append(REASON.format(count=f"more than {MAX_FILES}",
                                              what=f"{source[1]} piped to `xargs {command}`"))
        if terminator != "|":
            pipeline = []
    return findings


def _for_findings(segments, substitutions, cwd, home) -> list[str]:
    findings = []
    for words, _terminator in segments:
        if len(words) >= 4 and words[0] == "for" and words[2] == "in":
            for word in words[3:]:
                if word.startswith("__CODEX_SUB_"):
                    index = int(word.strip("_").rpartition("_")[2])
                    stages: list[list[str]] = []
                    for sub_words, terminator in _split_segments(_tokenize(substitutions[index])):
                        stages.append(sub_words)
                        if terminator == "|":
                            continue
                        source = _list_count(stages, cwd, home)
                        stages = []
                        if source and source[0] > MAX_FILES:
                            findings.append(REASON.format(count=f"more than {MAX_FILES}",
                                                          what=f"a `for` loop over {source[1]}"))
    return findings


def findings(command: str, cwd: str | None, home: str) -> list[str]:
    command = mask_heredoc_bodies(command.replace("\\\n", ""))
    masked, substitutions, invalid = _extract_substitutions(command)
    if invalid:
        return []
    segments = list(_split_segments(_tokenize(masked)))
    for words, _ in segments:    # a leading `cd DIR` sets the directory later lists are read from
        pos = _command_start(words)
        if pos < len(words) and words[pos] == "cd" and len(words) > pos + 1:
            cwd = resolve(words[pos + 1], cwd, home) or cwd
            break
    return _xargs_findings(segments, cwd, home) + _for_findings(segments, substitutions, cwd, home)


def decide(call: Call) -> Result:
    if not call.is_shell or not inside_emacs(call):
        return Result.allow()
    home = _home(call)
    lines = []
    for command, workdir in _shell_contexts(call):
        cwd = resolve(workdir, None, home) if workdir else None
        lines += findings(command, cwd, home)
    return Result.deny("\n\n".join(dict.fromkeys(lines))) if lines else Result.allow()
