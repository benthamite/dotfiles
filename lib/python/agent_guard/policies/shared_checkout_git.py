"""Whole-tree git commands in a checkout other sessions may share (2026-12-06).

Several sessions often work in one checkout under ~/repos at once. `git add -A`
and `git commit -a` take every session's edits, and `git stash` and
`--autostash` take them all off disk. The written rule (global instructions,
"Version control") names those forms and `bin/commit-own`; this policy enforces
it in both runtimes.

A command is judged by the git commands it runs, found with shell_grammar,
including code in `sh -c`, eval and substitutions, not by what it mentions.
Each is bound to its directory by the `cd`s before it and by `git -C`. Only a
repository whose top level is under ~/repos and not under ~/repos/.worktrees
counts: a linked worktree there belongs to one session, and scratch and
temporary repositories are nobody else's.

One form is refused in every repository: `git commit --no-verify` (`-n`),
which skips the commit gates (claude/bin/agent-commit-gates, run by the global
hooks in claude/git-hooks) and the repository's own hooks (2026-12-12).

This is a guard against a habit, not against evasion. Scripts, git aliases, and
a directory or a command that cannot be read are allowed.
"""

from __future__ import annotations

import os
import re
import shlex
import subprocess

from ..core import Call, Result
from ..shell_grammar import _ASSIGNMENT, _HIDDEN_DEPTH, _REDIRECT, _Scanner, _Unparsed, _strip_prefixes, hidden_commands, \
    pipeline_elements
from .search_root import _home, _shell_contexts, resolve

_PREFILTER = re.compile(r"\bgit\b")
_GIT_VALUES = {"-C", "-c", "--git-dir", "--work-tree", "--namespace", "--exec-path", "--config-env", "--super-prefix"}
_COMMIT_VALUES = {"--message", "--file", "--author", "--date", "--template", "--reuse-message", "--reedit-message",
                  "--fixup", "--squash", "--cleanup", "--trailer", "--pathspec-from-file"}
_STASH_READS = {"list", "show", "create", "store"}
_SUBSTITUTION = re.compile(r"__guard_subst_([0-9]+)__")
_VARIABLE = re.compile(r"\$(?:([A-Za-z_][A-Za-z0-9_]*)|\{([A-Za-z_][A-Za-z0-9_]*)\})")

ADVICE = ("Other sessions may have uncommitted work in this checkout. Name what is yours, with "
          "~/repos/dotfiles/bin/commit-own:\n"
          "- commit: `commit-own commit -m MSG PATH...` (only your paths; `PATH:N,M` for some of a file's changes, "
          "numbered by `commit-own hunks PATH`)\n"
          "- pull or rebase: `commit-own sync`\n"
          "- set work aside or test without it: use a linked worktree under ~/repos/.worktrees, or save a copy with "
          "`git diff -- PATH > FILE` in your scratch folder\n"
          "`git add PATH...` and `git stash list|show` are allowed.")

NO_VERIFY = ("BLOCKED: `git commit --no-verify` (`-n`) skips the commit gates and the repository's own hooks.\n\n"
             "Commit without it and fix what the gate reports. If the gate itself is wrong, do not bypass it: stop and "
             "report its output to Pablo.")


def _short_options(word: str, values: str) -> tuple[str, bool]:
    """The letters of a short-option cluster up to one in VALUES, which takes
    the rest; whether that one takes the next word instead."""
    for index, letter in enumerate(word[1:], 1):
        if letter in values:
            return word[1:index], index == len(word) - 1
    return word[1:], False


def _commit_all(arguments: list[str]) -> str:
    found, i = "", 0
    while i < len(arguments) and arguments[i] != "--":
        word = arguments[i]
        if word in ("--dry-run", "--help", "-h"):
            return ""
        if word == "--all":
            found = "git commit --all"
        elif word in _COMMIT_VALUES:
            i += 1
        elif word.startswith("-") and not word.startswith("--"):
            # -S and -u take an optional value, attached.
            letters, takes_next = _short_options(word, "mFCctSu")
            if "a" in letters:
                found = "git commit -a"
            if takes_next and word[-1] not in "Su":
                i += 1
        i += 1
    return found


def _commit_skips_hooks(arguments: list[str]) -> bool:
    """Whether `git commit ARGUMENTS` asks git not to run the commit hooks.

    Only an option counts: the value of -m (or of any option in
    _COMMIT_VALUES) is skipped, so a message that mentions -n is not one, and
    in a cluster the letters after m, F, C, c or t are that option's value
    (`-nm x` skips the hooks; `-mn` is the message "n"). Git also accepts a
    shortened long option (`--no-verif`); the last of --verify and
    --no-verify wins.
    """
    found, i = False, 0
    while i < len(arguments) and arguments[i] != "--":
        word = arguments[i]
        if word in ("--dry-run", "--help", "-h"):
            return False
        if word.startswith("--no-v") and "--no-verify".startswith(word):
            found = True
        elif word == "--verify":
            found = False
        elif word in _COMMIT_VALUES:
            i += 1
        elif word.startswith("-") and not word.startswith("--"):
            letters, takes_next = _short_options(word, "mFCctSu")
            if "n" in letters:
                found = True
            if takes_next and word[-1] not in "Su":
                i += 1
        i += 1
    return found


def _verb_index(words: list[str]) -> int:
    """Where git's subcommand is in WORDS (the words after `git`), past git's
    own options such as `-C DIR` and `-c NAME=VALUE`."""
    i = 0
    while i < len(words) and words[i].startswith("-"):
        option, equals, _ = words[i].partition("=")
        if option in _GIT_VALUES and not equals:
            i += 1
        i += 1
    return i


def _whole_tree(pathspec: str, directory: str, top: str) -> bool:
    if pathspec in (".", "./", "..", "../", "*", ":", ":/", ":/*", ":(top)"):
        return True
    return os.path.realpath(os.path.join(directory, pathspec)) == top


def _add_all(arguments: list[str], directory: str, top: str) -> str:
    option, paths, i = "", [], 0
    while i < len(arguments):
        word = arguments[i]
        if word == "--":
            paths += arguments[i + 1:]
            break
        if word in ("--dry-run", "--help", "-h", "--refresh") or word.startswith("--pathspec-from-file"):
            return ""
        if word in ("--all", "--no-ignore-removal", "--update"):
            option = word
        elif word == "--chmod":
            i += 1
        elif word.startswith("-") and not word.startswith("--"):
            if "n" in word:
                return ""
            option = next(("-" + letter for letter in word[1:] if letter in "Au"), option)
        elif not word.startswith("-"):
            paths.append(word)
        i += 1
    broad = [path for path in paths if _whole_tree(path, directory, top)]
    if broad:
        return f"git add {broad[0]}"
    # With named paths, -A and -u stage nothing outside them.
    return f"git add {option}" if option and not paths else ""


def _stash(arguments: list[str]) -> str:
    verb = arguments[0] if arguments else "push"
    if verb in _STASH_READS or verb in ("--help", "-h"):
        return ""
    return "git stash" + ("" if verb.startswith("-") or not arguments else f" {verb}")


def _autostash(verb: str, arguments: list[str], config: list[str]) -> str:
    chosen = [word for word in arguments if word in ("--autostash", "--no-autostash")]
    if chosen:
        return f"git {verb} --autostash" if chosen[-1] == "--autostash" else ""
    if any(re.fullmatch(r"(rebase|merge)\.autostash(=(true|yes|on|1))?", setting, re.I) for setting in config):
        return f"git -c rebase.autoStash {verb}"
    return ""


class _Walk:
    """The refused git commands of one shell command."""

    def __init__(self, env: dict, home: str):
        self.env, self.home = env, home
        self.found: list[tuple[str, str]] = []    # (command, top level)
        self.skips_hooks = False                  # a `git commit --no-verify`, in any repository

    def run(self, command: str, directory: str | None, depth: int = 0) -> None:
        if not _PREFILTER.search(command) or depth > _HIDDEN_DEPTH:
            return
        try:
            scanner = _Scanner(command)
            codes = hidden_commands(command)
        except (_Unparsed, RecursionError):
            return
        assigned: dict[str, str] = {}
        # One directory for each open subshell, the innermost last.
        scopes: list[tuple[int | None, str | None]] = [(None, directory)]
        first = directory
        for element in pipeline_elements(scanner.outer):
            while len(scopes) > 1 and scopes[-1][0] not in element.group:
                scopes.pop()
            for group in element.group[len(scopes) - 1:]:
                scopes.append((group, scopes[-1][1]))
            for stage in element.stages:
                try:
                    raw = shlex.split(stage)
                    words = _strip_prefixes(self.without_redirects(raw))
                except (ValueError, _Unparsed):
                    continue
                for word in raw:
                    if not _ASSIGNMENT.match(word):
                        break
                    if not words:
                        name, _, value = word.partition("=")
                        assigned[name] = value
                if not words:
                    continue
                here = scopes[-1][1]
                if words[0] in ("cd", "pushd") and len(element.stages) == 1:
                    operands = [word for word in words[1:] if word not in ("-P", "-L", "--")]
                    there = self.directory(operands[0] if operands else "~", here, assigned, scanner)
                    scopes[-1] = (scopes[-1][0], there)
                    if first == directory:
                        first = there
                elif os.path.basename(words[0]) == "git":
                    verb = _verb_index(words[1:]) + 1
                    if words[verb:verb + 1] == ["commit"] and _commit_skips_hooks(words[verb + 1:]):
                        self.skips_hooks = True    # whatever the directory, even one that cannot be read
                    if here is not None:
                        self.git(words[1:], here, assigned, scanner, raw)
        # Hidden code runs where the command has gone by then; its first `cd`
        # is the best guess for `cd REPO && sh -c '…'`.
        for code in codes:
            self.run(code, first, depth + 1)

    @staticmethod
    def without_redirects(words: list[str]) -> list[str]:
        kept, i = [], 0
        while i < len(words):
            match = _REDIRECT.fullmatch(words[i])
            if match:
                i += 1 if match.group(3) else 2
                continue
            kept.append(words[i])
            i += 1
        return kept

    def directory(self, word: str, here: str | None, assigned: dict, scanner: _Scanner) -> str | None:
        """The directory WORD names, or None when it cannot be read."""
        substitution = _SUBSTITUTION.fullmatch(word.strip())
        if substitution:
            body = scanner.substitutions[int(substitution.group(1))]
            top = re.fullmatch(r"\s*git\s+rev-parse\s+--show-toplevel(\s+2>\s*/dev/null)?\s*", body)
            return self.top_level(here) if top and here else None
        for _ in range(5):
            expanded = _VARIABLE.sub(lambda match: assigned.get(match[1] or match[2],
                                                                self.env.get(match[1] or match[2], match[0])), word)
            if expanded == word:
                break
            word = expanded
        if "__guard_" in word:
            return None
        return resolve(word, here, self.home)

    def top_level(self, directory: str) -> str | None:
        if not os.path.isdir(directory):
            return None
        env = {name: value for name, value in self.env.items() if not name.startswith("GIT_")}
        result = subprocess.run(["git", "-C", directory, "rev-parse", "--show-toplevel"], env=env, text=True,
                                stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
        top = result.stdout.strip()
        return os.path.realpath(top) if result.returncode == 0 and top else None

    def shared(self, top: str) -> bool:
        repos = os.path.realpath(os.path.join(self.home, "repos"))
        return top.startswith(repos + "/") and not top.startswith(repos + "/.worktrees/")

    def git(self, words: list[str], here: str, assigned: dict, scanner: _Scanner, raw: list[str]) -> None:
        config: list[str] = []
        directory: str | None = here
        i = 0
        while i < len(words) and words[i].startswith("-"):
            option, equals, value = words[i].partition("=")
            if option in _GIT_VALUES and not equals:
                i += 1
                value = words[i] if i < len(words) else ""
            if option in ("-C", "--work-tree"):
                directory = self.directory(value, directory, assigned, scanner)
            elif option == "-c":
                config.append(value)
            i += 1
        # A private index (GIT_INDEX_FILE) touches nobody's staged files.
        if i >= len(words) or directory is None or any(word.startswith("GIT_INDEX_FILE=") for word in raw):
            return
        verb, arguments = words[i], words[i + 1:]
        if verb not in ("commit", "add", "stage", "stash", "pull", "rebase", "merge"):
            return
        top = self.top_level(directory)
        if top is None or not self.shared(top):
            return
        if verb == "commit":
            found = _commit_all(arguments)
        elif verb in ("add", "stage"):
            found = _add_all(arguments, directory, top)
        elif verb == "stash":
            found = _stash(arguments)
        else:
            found = _autostash(verb, arguments, config)
        if found and (found, top) not in self.found:
            self.found.append((found, top))


def findings(command: str, directory: str | None, env: dict, home: str) -> list[tuple[str, str]]:
    walk = _Walk(env, home)
    walk.run(command, directory)
    return walk.found


def decide(call: Call) -> Result:
    if not call.is_shell:
        return Result.allow()
    home = _home(call)
    found: list[tuple[str, str]] = []
    skips_hooks = False
    for command, workdir in _shell_contexts(call):
        walk = _Walk(call.env, home)
        walk.run(command, resolve(workdir, None, home) if workdir else None)
        found += walk.found
        skips_hooks = skips_hooks or walk.skips_hooks
    reasons = [NO_VERIFY] if skips_hooks else []
    if found:
        forms = "; ".join(f"`{form}` in {top}" for form, top in dict.fromkeys(found))
        reasons.append(f"BLOCKED: {forms} acts on every session's uncommitted changes.\n\n{ADVICE}")
    return Result.deny("\n\n".join(reasons)) if reasons else Result.allow()
