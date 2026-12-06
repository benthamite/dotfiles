"""A check whose failure a pipe hides from the commit it gates (2026-12-06).

A pipeline returns its last command's status, so `tests | tail -5 && git
commit` commits when the tests fail. The written rule is in the global
instructions ("Shell"); this policy enforces it in both runtimes: a pipeline
from a check into an output filter, whose success leads through `&&` to `git
commit`, `git push` or `commit-own commit`, is denied unless the command sets
pipefail first or reads PIPESTATUS.

Only a stage in _CHECKS, or a script named as a check, counts as one: the status
of `git log | head` or `grep x | head` decides nothing.
"""

from __future__ import annotations

import os
import re
import shlex

from ..core import Call, Result
from ..shell_grammar import _HIDDEN_DEPTH, _SHELLS, _Scanner, _Unparsed, _strip_prefixes, hidden_commands, pipeline_elements
from .search_root import _shell_contexts

_PREFILTER = re.compile(r"\|.*&&.*\b(?:commit|push)\b", re.DOTALL)
_STATUS_READ = re.compile(r"\$\{?pipestatus\b", re.I)
_FILTERS = {"tail", "head", "grep", "egrep", "fgrep", "rg", "cat", "tee", "wc", "sed", "awk", "cut", "sort", "uniq", "tr",
            "less", "more", "column", "nl", "fold"}
_CHECKS = set("""pytest tox nox unittest ruff mypy pyright flake8 pylint pyflakes black isort make gmake ninja cmake ctest
    npm npx pnpm yarn bun node deno tsc eslint prettier biome jest vitest mocha playwright cargo go swift xcodebuild gradle
    gradlew mvn uv uvx poetry pipenv hatch rake rspec bundle rubocop shellcheck shfmt bats pre-commit emacs eask cask eldev
    hugo terraform perl ruby gitleaks""".split()) | _SHELLS
_PYTHON = re.compile(r"python[0-9.]*")
# A script named after a check: bin/test-guards, batch-test.sh, lint.py, check_links.
_CHECK_NAME = re.compile(r"(?:^|[-_.])(?:tests?|checks?|lint|verify|validate|build|compile|audit)(?:[-_.]|$)")
_NOT_CHECKS = {"test", "[", "[["}


def _words(stage: str) -> list[str]:
    try:
        return _strip_prefixes(shlex.split(stage))
    except (ValueError, _Unparsed):
        return []


def _is_check(words: list[str]) -> bool:
    if not words or words[0] in _NOT_CHECKS:
        return False
    name = os.path.basename(words[0])
    return name in _CHECKS or _PYTHON.fullmatch(name) is not None or _CHECK_NAME.search(name) is not None


def _publishes(words: list[str]) -> str:
    """The commit or push WORDS run, or ""."""
    name = os.path.basename(words[0]) if words else ""
    if name == "commit-own":
        return "commit-own commit" if words[1:2] == ["commit"] else ""
    if name != "git":
        return ""
    i = 1
    while i < len(words) and words[i].startswith("-"):
        i += 2 if words[i] in ("-C", "-c", "--git-dir", "--work-tree") else 1
    return f"git {words[i]}" if words[i:i + 1] in (["commit"], ["push"]) else ""


def _pipefail(words: list[str]) -> bool | None:
    """What WORDS make of pipefail: True or False, None when they leave it."""
    if not words or words[0] not in ("set", "setopt", "unsetopt"):
        return None
    for index, word in enumerate(words[1:], 1):
        if word.lower().replace("_", "") == "pipefail":
            if words[0] == "set":
                return words[index - 1].startswith("-")
            return words[0] == "setopt"
    return None


def finding(command: str, depth: int = 0) -> tuple[str, str, str] | None:
    """(check, filter, commit or push) of the first masked failure in COMMAND."""
    if not _PREFILTER.search(command) or _STATUS_READ.search(command) or depth > _HIDDEN_DEPTH:
        return None
    try:
        elements = pipeline_elements(_Scanner(command).outer)
        codes = hidden_commands(command)
    except (_Unparsed, RecursionError):
        return None
    pipefail, masked, level = False, None, 0
    for element in elements:
        stages = [_words(stage) for stage in element.stages]
        for words in stages:
            change = _pipefail(words)
            pipefail = pipefail if change is None else change
            # `bash -o pipefail -c '…'` sets it for the code it runs.
            if words and os.path.basename(words[0]) in _SHELLS and "pipefail" in words:
                codes = []
        if masked:
            for words in stages:
                if done := _publishes(words):
                    return (*masked, done)
        if not pipefail and len(stages) > 1 and stages[-1] and os.path.basename(stages[-1][0]) in _FILTERS:
            check = next((words for words in stages[:-1] if _is_check(words)), None)
            if check:
                masked, level = (os.path.basename(check[0]), os.path.basename(stages[-1][0])), element.level
        # A `;` inside a later subshell, `&& (git add x; git commit)`, does not end the chain.
        if element.connector != "&&" and element.level <= level:
            masked = None
    for code in codes:
        if not pipefail and (found := finding(code, depth + 1)):
            return found
    return None


def decide(call: Call) -> Result:
    if not call.is_shell:
        return Result.allow()
    for command, _ in _shell_contexts(call):
        if found := finding(command):
            check, reader, done = found
            return Result.deny(
                f"BLOCKED: `{done}` would run even if `{check}` fails: a pipeline returns the status of its last command, "
                f"here `{reader}`.\n\nRun the check unpiped (`{check} … && {done} …`), or send its output to a file and read "
                f"the file afterwards (`{check} … > FILE 2>&1 && {done} …; tail FILE`). `set -o pipefail;` at the start of "
                "the command also works.")
    return Result.allow()
