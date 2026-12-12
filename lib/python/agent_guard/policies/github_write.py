"""GitHub writes outside the allowlist: block-github-write-command.sh (both runtimes).

A hard gate for the incident class where an agent pushes, opens PRs, sets
secrets or otherwise mutates a repository after inferring permission from
context. Read-only inspection stays allowed. A write needs one unambiguous
target repository that matches agents/github-write-allowlist.txt (exact
OWNER/REPO or OWNER/*), a repo declared in the committed automations
registry, or a committed scoped grant (bin/github-operation-authorization).
A push to Codeberg is judged the same way (2026-12-06), its target and its
allowlist entries written codeberg.org/OWNER/REPO, so that neither host's
entries authorize the other's repositories; pushes to other hosts are denied.
Both lists are read from committed blobs, never the working tree, so a
blocked agent cannot add its own target and retry (2026-08-31).

The Codex copy differs in three ways, kept here: it classifies each literal
nested exec_command of a functions.exec program by re-running itself in that
call's workdir, its ambiguous-target advice is worded differently, and it
fails closed (the Claude copy had no EXIT trap; it only ever ran delegated
from pretooluse-bash.sh, which denies any failure).

Patterns are the hook's: `grep -E` ones go through `agent_guard.ere` (one line
at a time, BSD grep's classes), `[[ =~ ]]` ones through `_bash_ere` (the whole command, where
`[[:space:]]` includes the newline and `$` is the end of the string).
"""

from __future__ import annotations

import contextlib
import functools
import json
import locale
import os
import re
import shlex
import subprocess
import tempfile

from .. import classifiers, codex_payload, ere, inert_python, repo
from ..codex_payload import bash_pwd, command_substitution, jq_raw, jq_text
from ..core import CLAUDE, CODEX, CODEX_SHELL_TOOLS, DOTFILES, Call, HookFailure, Result
from ..inert_text import mask_inert_text
from ..shell_grammar import (_ASSIGNMENT, _CWD_PRESERVING, _GLOB_OR_EXPANSION, _HIDDEN_DEPTH, _OUTPUT_FILTERS,
                             _OutsideGrammar, _Unparsed, _brief, _command_words, _parse_segments, _stateful,
                             _text_only, hidden_commands)
from ..shell_text import BASH_SPACE, mask_git_commit_messages
from .sensitive_read import tool_name

_GRANT_ADVICE = (
    "\n\nAfter explicit user authorization, supported fork/PR commands may use committed scoped grants "
    "(agents/github-operation-authorizations.md). Otherwise GitHub writes require a target that matches an exact "
    "OWNER/REPO entry or OWNER/* account wildcard in the committed `~/repos/dotfiles/agents/github-write-allowlist.txt` "
    "(working-tree edits do not count), or is declared by an Epoch project via :REPOS: and committed to the "
    "automations registry.")
_AMBIGUOUS_ADVICE = {
    CLAUDE: "The guard blocks ambiguous GitHub writes. Make the target repo explicit and add it to the allowlist only "
            "if Pablo personally created it.",
    CODEX: "The guard blocks ambiguous GitHub writes. Make the target repo explicit; use the allowlist only after "
           "Pablo explicitly authorizes agent writes to it.",
}
_NOT_ALLOWLISTED_ADVICE = (
    "Do not infer write permission from org membership, affected-repo context, maintainer requests, or a general "
    "\"proceed\". If this is one of Pablo's own repos, declare it in the owning project's :REPOS: drawer property, "
    "re-run 'make import' in automations-dashboard, and commit the registry -- declarations are read from the "
    "committed registry, so an uncommitted one has no effect.")

# Agents publish to epoch-research through the Writer app, never with Pablo's
# login: GitHub notifies the pusher of every failed push-triggered run
# (ai-enablement docs/superpowers/plans/2026-10-10-agent-push-attribution.md).
# On since 2026-10-10, after the alert coverage canary caught an app-pushed failure.
EPOCH_PUSH_ENFORCED = True
_EPOCH_OWNER = "epoch-research/"
# Declared repos the Writer app is not installed on, where an agent may push a
# non-default branch itself. Refresh with `epoch_publish.py --writer-coverage`.
_WRITER_MISSING_PATH = "agents/epoch-writer-missing.txt"
_EPOCH_PUSH_ADVICE = (
    "Agents publish to epoch-research only as the Epoch Automations Writer app, so that failed push-triggered "
    "runs do not notify Pablo. Commit on the branch to publish (the default branch, or a topic branch for a pull "
    "request), then run `$EPOCH_SHARED_DIR/scripts/epoch_publish.py <checkout>` and, for a topic branch, "
    "`gh pr create --head BRANCH`. Only in a repo without the Writer installation (agents/epoch-writer-missing.txt) "
    "may an agent `git push` a named non-default branch itself; default branches, force pushes, --all, --mirror, "
    "deletions and tags are never agent pushes. Do not route the push through another path.")
# git push options that take a separate value, and ones that are never agent pushes.
_PUSH_VALUE_OPTIONS = {"-o", "--push-option", "--repo", "--receive-pack", "--exec"}
_PUSH_REFUSED_OPTIONS = {"-f", "--force", "--all", "--branches", "--mirror", "-d", "--delete", "--tags", "--prune",
                         "--force-if-includes"}

# The helper transport of a repository whose pushes go through a publish
# workflow (bin/git-remote-dotfiles-blocked).
_PUBLISH_ONLY_TRANSPORT = "dotfiles-blocked::"

_ALLOWLIST_PATH = "agents/github-write-allowlist.txt"
_DECLARED_REPOS_PATH = "data/automations.json"
_REPO_CHARS = "A-Za-z0-9_.-"


def _bash_ere(pattern: str) -> re.Pattern:
    """A `[[ =~ ]]` pattern: `[:space:]` with the newline, `.` matching it too.
    Write `$` as `\\Z`."""
    return re.compile(pattern.replace("[:space:]", re.escape(BASH_SPACE)), re.DOTALL)


# `sh -c '…'`: drop the quote so the body is scanned as the command it is.
# Rules are the hook's `sed -E` expressions after shell double-quote removal.
_SHELL_C_QUOTE = (r"""((^|[[:space:];|&(])(bash|sh|zsh|dash|ksh)[[:space:]]+-[a-zA-Z]*c[a-zA-Z]*[[:space:]]+)['"]""",
                  r"\1", "g")
_URLISH = re.compile(rf"github\.com[:/]([{_REPO_CHARS}]+/[{_REPO_CHARS}]+)(\.git)?")
# A whole Codeberg remote URL; anything else on that host is not recognized.
_CODEBERG_URL = re.compile(rf"(?:https://|ssh://git@|git@)codeberg\.org[:/]([{_REPO_CHARS}]+/[{_REPO_CHARS}]+?)(?:\.git)?/?")
_CODEBERG_OWNER = "codeberg.org/"
_REPO_FLAG = _bash_ere(rf"(^|[[:space:]])(--repo|-R)(=|[[:space:]]+)([{_REPO_CHARS}]+/[{_REPO_CHARS}]+)")
_GH_REPO_QUOTES = (r"""GH_REPO=['"]([^'"]+)['"]""", r"GH_REPO=\1", "g")
_GH_REPO_ENV = _bash_ere(rf"(^|[[:space:];|&])GH_REPO=([{_REPO_CHARS}]+/[{_REPO_CHARS}]+)(\Z|[[:space:]])")
_REPO_POSITIONAL = _bash_ere(r"(^|[[:space:]])gh[[:space:]]+repo[[:space:]]+"
                             r"(create|delete|edit|rename|archive|unarchive|sync)[[:space:]]+"
                             rf"([{_REPO_CHARS}]+/[{_REPO_CHARS}]+)")
_API_ENDPOINT = _bash_ere(rf"(^|[^{_REPO_CHARS}])/?repos/([{_REPO_CHARS}]+)/([{_REPO_CHARS}]+)(\Z|[^{_REPO_CHARS}])")
_DIRECTORY_CHANGE = ere.ere(r"(^|[[:space:];|&(])(cd|pushd)[[:space:]]")
_DASH_C = _bash_ere(r"(^|[[:space:];|&])([^[:space:];|&]*/)?git[[:space:]]+-C[[:space:]]+([^[:space:];|&]+)")
_CD_REST = _bash_ere(r"(^|[[:space:];|&])(cd|pushd)[[:space:]]+(.*)")
_GIT_PUSH = ere.ere(
    r"""(^|[[:space:];|&])("[^"]*/git"|'[^']*/git'|[^[:space:];|&]*/git|git)"""
    r"([[:space:]]+(-C|-c|--git-dir|--work-tree|--namespace)(=|[[:space:]]+)[^[:space:];|&]+|[[:space:]]+-[pP]"
    r"|[[:space:]]+--(paginate|no-pager|bare|no-replace-objects|literal-pathspecs|glob-pathspecs|noglob-pathspecs"
    r"|icase-pathspecs))*[[:space:]]+push\b")
_DRY_RUN = ere.ere(r"(^|[[:space:]])--dry-run([[:space:]]|$)")
_GH = r"(^|[[:space:];|&])gh[[:space:]]+"
_GH_PR = ere.ere(_GH + r"pr[[:space:]]+(close|comment|create|edit|reopen|merge|revert|review|ready|lock|unlock"
                   r"|update-branch)\b")
_GH_ISSUE = ere.ere(_GH + r"issue[[:space:]]+(close|comment|create|reopen|edit|lock|unlock|transfer|delete|pin|unpin"
                      r"|develop)\b")
_GH_SECRET = ere.ere(_GH + r"(secret|variable)[[:space:]]+(set|delete|remove)\b")
_NOT_REPO_SCOPED = ere.ere(r"(^|[[:space:]])--(org|env|app)(=|[[:space:]]+)")
_GH_WORKFLOW = ere.ere(_GH + r"workflow[[:space:]]+(run|enable|disable)\b")
_GH_RUN = ere.ere(_GH + r"run[[:space:]]+(cancel|delete|rerun)\b")
_GH_RELEASE = ere.ere(_GH + r"release[[:space:]]+(create|delete|delete-asset|edit|upload)\b")
_GH_REPO = ere.ere(_GH + r"repo[[:space:]]+(create|delete|edit|rename|archive|unarchive|sync)\b")
_GH_REPO_CREATE = ere.ere(_GH + r"repo[[:space:]]+create\b")
_GH_LABEL = ere.ere(_GH + r"(label|milestone)[[:space:]]+(create|delete|edit)\b")
_GH_GIST = ere.ere(_GH + r"gist[[:space:]]+(create|delete|edit|rename)\b")
_GH_REPOSITORY = ere.ere(_GH + r"(cache[[:space:]]+delete|discussion[[:space:]]+(comment|create|edit)|repo[[:space:]]+"
                           r"(autolink[[:space:]]+(create|delete)|deploy-key[[:space:]]+(add|delete)))\b")
_GH_REPOSITORY_MORE = ere.ere(_GH + r"(agent-task[[:space:]]+create|label[[:space:]]+clone)\b")
_GH_UNSCOPED = ere.ere(_GH + r"(codespace[[:space:]]+(create|delete|edit|rebuild|stop)|gpg-key[[:space:]]+(add|delete)"
                         r"|ssh-key[[:space:]]+(add|delete)|project[[:space:]]+(close|copy|create|delete|edit"
                         r"|field-create|field-delete|item-add|item-archive|item-create|item-delete|item-edit|link"
                         r"|mark-template|unlink)|repo[[:space:]]+fork)\b")
_GH_API = ere.ere(_GH + r"api\b")
# `-XPOST`, the value attached to the short option, was not read as a method
# until 2026-12-06, so such a write passed as a read.
_WRITE_METHOD = ere.ere(r"(^|[[:space:]])(--method(=|[[:space:]]+)|-X(=|[[:space:]]*))(POST|PUT|PATCH|DELETE)\b")
_WRITE_WORD = ere.ere(r"(^|[[:space:]])(DELETE|PATCH|POST|PUT)\b")
_GRAPHQL = ere.ere(r"(^|[[:space:]])graphql([[:space:]]|$)")
_MUTATION = ere.ere(r"\bmutation\b")
_FIELD = ere.ere(r"(^|[[:space:]])(-f|-F|--field|--raw-field|--input)(=|[[:space:]]+)")
_GET_METHOD = ere.ere(r"(^|[[:space:]])(--method(=|[[:space:]]+)|-X(=|[[:space:]]*))GET\b")

# `gh api` (gh 2.x `gh api --help`): options that take a value, and flags.
_API_VALUE_OPTIONS = {"-H", "--header", "-f", "--raw-field", "-F", "--field", "-X", "--method", "--input", "-q", "--jq",
                      "-t", "--template", "--hostname", "-p", "--preview", "--cache"}
_API_FLAGS = {"-i", "--include", "--paginate", "--slurp", "--silent", "--verbose"}
_API_REPO_ENDPOINT = re.compile(
    rf"(?:https://api\.github\.com)?/?repos/([{_REPO_CHARS}]+)/([{_REPO_CHARS}]+)(?:[/?].*)?", re.DOTALL)
_API_PLACEHOLDER_ENDPOINT = re.compile(r"/?repos/(?:\{owner\}/\{repo\}|:owner/:repo)(?:[/?].*)?", re.DOTALL)
# Pablo's own notifications: marking one read or done, or muting its thread,
# changes his inbox and nothing anyone else sees, whatever repository it is
# about, so it is not a write this guard gates. Denying it (2026-12-06, a side
# effect of requiring a repository endpoint) only got in his way. A thread ID
# may be a plain shell variable, for clearing several in a loop.
_API_NOTIFICATION_ENDPOINT = re.compile(
    r"(?:https://api\.github\.com)?/?notifications"
    r"(?:/threads/(?:[0-9]+|\$[A-Za-z_][A-Za-z0-9_]*|\$\{[A-Za-z_][A-Za-z0-9_]*\})(?:/subscription)?)?(?:\?[A-Za-z0-9_=&:%.-]*)?")
# A GraphQL mutation names no repository in its endpoint. It still takes the
# target a `gh pr` command would (-R, GH_REPO, the directory's repository),
# which does not bind what the mutation changes. Left as it was on
# 2026-12-06, pending Pablo's decision; False denies every mutation that has
# no scoped grant.
GRAPHQL_MUTATION_USES_AMBIENT_REPO = True

# broker_secret_pipeline_repo
# Matched against one shlex token, so a quoted item name may contain spaces.
_REF = re.compile(r"op://.+")
_ACCOUNTS = {"@epoch", "@forethought", "@personal", "@tlon"}
_NO_NEWLINE = {"--no-newline", "-n"}
_PIPELINE_REPO = re.compile(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+")


class _Exit(Exception):
    """The hook's `exit 0`, carrying its decision."""

    def __init__(self, result: Result):
        super().__init__(result.reason)
        self.result = result


def _lower(text: str) -> str:
    """`tr '[:upper:]' '[:lower:]'` and awk's tolower: one character for one."""
    return "".join(lowered if len(lowered := char.lower()) == 1 else char for char in text)


def normalize_repo(value: str) -> str:
    for prefix in ("https://github.com/", "http://github.com/", "ssh://git@github.com/", "git@github.com:"):
        value = value.removeprefix(prefix)
    return _lower(value.removesuffix(".git").removesuffix("/"))


def repo_from_urlish(text: str) -> str:
    match = _URLISH.search(text)
    return normalize_repo(match.group(1)) if match else ""


def codeberg_repo(url: str) -> str:
    """codeberg.org/OWNER/REPO for a Codeberg remote URL, else ""."""
    match = _CODEBERG_URL.fullmatch(url)
    if not match or {".", ".."} & set(match.group(1).split("/")):
        return ""
    return _CODEBERG_OWNER + _lower(match.group(1))


def compound_shell_command(source: str) -> bool:
    """`compound_shell_command_p`: an unquoted `;`, `&`, `|` or newline outside
    a 2>&1 redirect, except one pipe into plain output filters."""
    def output_filters(rest):
        if any(char in rest for char in ";&<>$`\\\n(){}"):
            return False
        for segment in rest.split("|"):
            try:
                words = shlex.split(segment)
            except ValueError:
                return False
            if not words or words[0] not in _OUTPUT_FILTERS:
                return False
        return True

    quote = None
    escaped = False
    for index, char in enumerate(source):
        if escaped:
            escaped = False
            continue
        if char == "\\":
            escaped = True
            continue
        if quote is not None:
            if char == quote:
                quote = None
            continue
        if char in ("\"", "'", "`"):
            quote = char
            continue
        if char == "&" and source[index - 1:index] == ">":
            continue
        if char == "|" and source[index + 1:index + 2] not in ("|", "&"):
            head = source[:index].rstrip()
            if head.endswith("2>&1"):
                head = head[:-4]
            return not ("&" not in head and output_filters(source[index + 1:]))
        if char in (";", "|", "&", "\n"):
            return True
    return False


def broker_secret_pipeline_repo(source: str) -> str:
    """The lowercase OWNER/REPO of exactly `BROKER read REF | gh secret set
    NAME -R OWNER/REPO`, the sanctioned pipeline of context/secrets.md, or ""."""
    if any(char in source for char in ";&<>()$`\\\n{}#*?[]~!") or source.count("|") != 1:
        return ""
    first, second = source.split("|")
    try:
        reader = shlex.split(first)
        writer = shlex.split(second)
    except ValueError:
        return ""

    def read_args_ok(rest, allow_account):
        while rest:
            if rest[0] in _NO_NEWLINE:
                rest = rest[1:]
            elif allow_account and rest[0] == "--account" and len(rest) >= 2:
                rest = rest[2:]
            elif allow_account and rest[0].startswith("--account="):
                rest = rest[1:]
            else:
                break
        return len(rest) == 1 and bool(_REF.fullmatch(rest[0]))

    if reader[:1] == ["op-automations"]:
        rest = reader[1:]
        if rest[:1] and rest[0] in _ACCOUNTS:
            rest = rest[1:]
        reader_ok = rest[:1] == ["read"] and read_args_ok(rest[1:], allow_account=False)
    elif reader[:1] == ["op-desktop"]:
        rest = reader[1:]
        reader_ok = rest[:1] == ["read"] and read_args_ok(rest[1:], allow_account=True)
    else:
        reader_ok = False
    if not reader_ok or writer[:3] != ["gh", "secret", "set"]:
        return ""
    names, repos, index, args = [], [], 0, writer[3:]
    while index < len(args):
        word = args[index]
        if word in ("-R", "--repo"):
            if index + 1 >= len(args):
                return ""
            repos.append(args[index + 1])
            index += 2
            continue
        if word.startswith("--repo="):
            repos.append(word[len("--repo="):])
        elif word.startswith("-"):
            return ""
        else:
            names.append(word)
        index += 1
    if len(names) != 1 or not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", names[0]):
        return ""
    if len(repos) != 1 or not _PIPELINE_REPO.fullmatch(repos[0]):
        return ""
    return repos[0].lower()


def gh_api_endpoints(command: str) -> list[str] | None:
    """The endpoint of each `gh api` command among COMMAND's words; [] when
    it has none, None when an endpoint cannot be told from the options (an
    unknown option, no endpoint or more than one, unsplittable quoting)."""
    lexer = shlex.shlex(command.replace("\\\n", ""), posix=True, punctuation_chars=True)
    lexer.whitespace_split = True
    try:
        words = list(lexer)
    except ValueError:
        return None
    endpoints = []
    for start, word in enumerate(words):
        if os.path.basename(word) != "gh" or words[start + 1:start + 2] != ["api"]:
            continue
        positionals, index = [], start + 2
        while index < len(words):
            word = words[index]
            if word and set(word) <= set("();<>|&"):
                if ("<" in word or ">" in word) and positionals and positionals[-1].isdigit():
                    positionals.pop()  # the descriptor of `2>&1`
                break
            index += 1
            if word in _API_VALUE_OPTIONS:
                index += 1
            elif word in _API_FLAGS or word.split("=", 1)[0] in _API_VALUE_OPTIONS:
                continue
            elif word[:1] == "-" and word[:2] in _API_VALUE_OPTIONS and len(word) > 2:
                continue  # -XPOST, -fname=value
            elif word.startswith("-"):
                return None
            else:
                positionals.append(word)
        if len(positionals) != 1:
            return None
        endpoints.append(positionals[0])
    return endpoints


def _authorization_status(command: str) -> int:
    """The exit status of `github-operation-authorization check`: 0 for a
    committed scoped grant, 1 for none, 2 for an invalid grant. An exception
    its main() did not catch was a traceback, exit 1. In-process it reads
    GH_HOST from the engine's os.environ, the environment the subprocess got."""
    tool = classifiers.load("github-operation-authorization")
    try:
        return 0 if tool.authorized(command) else 1
    except (ValueError, TypeError, KeyError, OSError, subprocess.SubprocessError):
        return 2
    except Exception:  # noqa: BLE001 - an uncaught exception exited 1
        return 1


def _op_policy_allows(command: str) -> bool:
    """`lib-op-policy.py | grep -q '"decision": "allow"'`; a classifier crash
    exited nonzero, which pipefail turned into no match."""
    try:
        return classifiers.load("op-policy").decide(command).get("decision") == "allow"
    except Exception:  # noqa: BLE001 - any traceback was a nonzero exit
        return False


def _git_show(directory: str, spec: str, env: dict) -> bytes:
    return subprocess.run(["git", "-C", directory, "show", spec], env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL).stdout


def _allowlist_patterns(env: dict) -> list[str]:
    """The awk pass over the committed allowlist: first field, comment and
    whitespace removed, `.git` dropped, lowercased; blank and comment lines skipped."""
    patterns = []
    for line in _git_show(str(DOTFILES), "HEAD:" + _ALLOWLIST_PATH, env).decode("utf-8", "surrogateescape").split("\n"):
        if re.match(f"[{re.escape(BASH_SPACE)}]*($|#)", line):
            continue
        fields = re.split(r"[ \t]+", line.strip(" \t"))
        entry = re.sub(r"#.*", "", fields[0], count=1)
        entry = re.sub(f"[{re.escape(BASH_SPACE)}]", "", entry)
        patterns.append(_lower(re.sub(r"\.git\Z", "", entry)))
    return patterns


def _writer_missing(env: dict) -> set[str]:
    text = _git_show(str(DOTFILES), "HEAD:" + _WRITER_MISSING_PATH, env).decode("utf-8", "surrogateescape")
    return {_lower(line.split("#", 1)[0].strip()) for line in text.split("\n") if line.split("#", 1)[0].strip()}


def _push_words(command: str) -> list[str] | None:
    """The words after the first `git ... push` in COMMAND, up to its first
    shell operator or redirection; None when there is no such push. A quote
    the push does not close (it sits inside a `sh -c "..."` string, judged
    separately as a hidden command) ends the words. A backslash-newline joins
    its lines, as the shell does, so a remote named on a continuation line is
    read; a backslash that ends the text is dropped."""
    command = command.replace("\\\n", "")
    match = next((m for line in command.split("\n") for m in [_GIT_PUSH.search(line)] if m), None)
    if match is None:
        return None
    return _push_arguments(match.string[match.end():])


def _push_arguments(rest: str) -> list[str]:
    """The words of REST, the text after `git ... push` on its line."""
    lexer = shlex.shlex(rest, posix=True, punctuation_chars=True)
    lexer.whitespace_split = True
    words = []
    try:
        for token in lexer:
            if token and set(token) <= set("();<>|&"):
                if ">" in token or "<" in token:
                    if words and words[-1].isdigit():
                        words.pop()
                break
            words.append(token)
    except ValueError:
        # shlex gave up on an unclosed quote or on a backslash with nothing
        # after it. Reading again from the same text recursed without end
        # (2026-11-28 to 2026-12-06), so each retry must be shorter.
        quote = min((i for i in (rest.find('"'), rest.find("'")) if i >= 0), default=len(rest))
        shorter = rest[:quote] if quote < len(rest) else rest.rstrip(BASH_SPACE).rstrip("\\")
        return _push_arguments(shorter) if len(shorter) < len(rest) else words
    return words


def push_repository(command: str) -> str | None:
    """The <repository> a `git ... push ...` command names (its first
    positional or `--repo`), "" when it names none, None when unparsable."""
    words = _push_words(command)
    if words is None:
        return None
    repository, skip = "", False
    for index, word in enumerate(words):
        if skip:
            skip = False
        elif word == "--repo":
            if index + 1 >= len(words):
                return None
            repository = words[index + 1]
            skip = True
        elif word.startswith("--repo="):
            repository = word.removeprefix("--repo=")
        elif word in _PUSH_VALUE_OPTIONS:
            skip = True
        elif word.startswith("-"):
            continue
        else:
            return word
    return repository


def push_destinations(command: str, current_branch) -> list[str] | None:
    """The branch names a plain `git ... push ...` command updates, or None when
    it is not one (unparsable, a force, --all, a tag or other non-branch ref).
    CURRENT_BRANCH() names the checked-out branch, or None."""
    try:
        words = shlex.split(command)
    except ValueError:
        return None
    if "push" not in words:
        return None
    words = words[words.index("push") + 1:]
    positionals, skip = [], False
    for word in words:
        if skip:
            skip = False
        elif word in _PUSH_VALUE_OPTIONS:
            skip = True
        elif word.split("=", 1)[0] in _PUSH_REFUSED_OPTIONS or word.startswith("--force-with-lease"):
            return None
        elif word.startswith("-"):
            if not word.startswith("--") and len(word) > 2 and set(word[1:]) & {"f", "d"}:
                return None
        else:
            positionals.append(word)
    refspecs = positionals[1:]
    if not refspecs:
        branch = current_branch()
        return [branch] if branch else None
    out = []
    for spec in refspecs:
        if spec.startswith("+") or spec.startswith(":"):
            return None
        dest = spec.split(":", 1)[-1]
        if dest == "HEAD":
            dest = current_branch()
            if not dest:
                return None
        if dest.startswith("refs/"):
            if not dest.startswith("refs/heads/"):
                return None
            dest = dest.removeprefix("refs/heads/")
        out.append(dest)
    return out


def _jq_documents(text: str) -> list:
    """The JSON texts jq reads from TEXT, up to the first parse error."""
    decoder = json.JSONDecoder()
    documents, position = [], 0
    while True:
        while position < len(text) and text[position] in " \t\n\r":
            position += 1
        if position >= len(text):
            return documents
        try:
            document, position = decoder.raw_decode(text, position)
        except ValueError:
            return documents
        documents.append(document)


def _jq_iterate(value) -> list:
    """`.[]?`: the values of an array or object, nothing for anything else."""
    if isinstance(value, list):
        return value
    if isinstance(value, dict):
        return list(value.values())
    return []


def _jq_field(value, key: str):
    """`.KEY` of an object or null; anything else is a jq error, which ends
    the output for that document."""
    if isinstance(value, dict):
        return value.get(key)
    if value is None:
        return None
    raise ValueError(key)


def _declared_repos(env: dict) -> list[str]:
    """`jq -r '.projects[]?.repos[]? // empty' | tr` over the committed registry."""
    directory = os.path.join(env["HOME"], "repos/epoch/automations-dashboard")
    if not os.path.isdir(directory):
        return []
    text = _git_show(directory, "HEAD:" + _DECLARED_REPOS_PATH, env).decode("utf-8", "replace")
    output = ""
    for document in _jq_documents(text):
        try:
            for project in _jq_iterate(_jq_field(document, "projects")):
                for value in _jq_iterate(_jq_field(project, "repos")):
                    if value is not None and value is not False:
                        output += jq_raw(value) + "\n"
        except ValueError:
            continue
    return _lower(output).split("\n")[:-1]


def _sorted_unique(lines: list[str]) -> list[str]:
    """`sort -u` under the process's LC_COLLATE; only identical lines merged."""
    return sorted(set(lines), key=lambda line: (functools.cmp_to_key(locale.strcoll)(line), line))


@contextlib.contextmanager
def _working_directory(path: str):
    previous = os.getcwd()
    os.chdir(path)
    try:
        yield
    finally:
        os.chdir(previous)


def _trash_keeps_repository(words: list[str], here: str | None) -> bool:
    """Whether WORDS are a `trash` that leaves HERE in the same repository: each
    operand is literal, names no Git metadata and does not contain HERE."""
    if words[0] != "trash" or here is None or len(words) < 2:
        return False
    for word in words[1:]:
        if not re.fullmatch(r"[A-Za-z0-9_./~ +=@%,:-]+", word) or word.startswith("-") or (word.startswith("~") and word[1:2] != "/"):
            return False
        path = os.path.realpath(os.path.join(here, os.path.expanduser(word)))
        if any(part.lower().startswith(".git") for part in [*word.split("/"), *path.split("/")]):
            return False
        if os.path.commonpath([path, os.path.realpath(here)]) == path:
            return False
    return True


class _Guard:
    """One run of the hook over one command."""

    def __init__(self, call: Call, tool: str, command: str, segment: bool = False, depth: int = 0):
        self.call = call
        # A segment is one element of a compound command, judged by
        # compound(); the allowed targets of its writes collect in targets.
        self.segment = segment
        # depth > 0: code hidden in an enclosing command (check_hidden).
        self.depth = depth
        self.targets: set[str] = set()
        self.runtime = call.runtime
        self.tool = tool
        self.command = command
        self.env = call.env
        scan = mask_git_commit_messages(mask_inert_text(command))
        self.scan = command_substitution(ere.sed(scan, _SHELL_C_QUOTE))

    def fail(self, message: str, status: int):
        raise HookFailure(message, status=status if self.runtime == CLAUDE else 2)

    def deny(self, label: str, detail: str):
        raise _Exit(Result.deny("BLOCKED: " + label + ".\n\n" + detail + _GRANT_ADVICE))

    # --- targets -------------------------------------------------------------

    def repo_from_gh_repo_flag(self) -> str:
        match = _REPO_FLAG.search(self.command)
        return normalize_repo(match.group(4)) if match else repo_from_urlish(self.command)

    def repo_from_gh_repo_env(self) -> str:
        match = _GH_REPO_ENV.search(command_substitution(ere.sed(self.command, _GH_REPO_QUOTES)))
        return normalize_repo(match.group(2)) if match else ""

    def repo_from_gh_repo_positional(self) -> str:
        match = _REPO_POSITIONAL.search(self.command)
        return normalize_repo(match.group(3)) if match else ""

    def repo_from_gh_api_endpoint(self) -> str:
        match = _API_ENDPOINT.search(self.command)
        return normalize_repo(match.group(2) + "/" + match.group(3)) if match else ""

    def _git_text(self, args: list[str], cwd: str | None = None) -> str:
        result = subprocess.run(["git", *args], cwd=cwd, env=self.env,
                                stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
        return command_substitution(result.stdout.decode("utf-8", "surrogateescape"))

    def repo_from_local_git(self) -> str:
        """lib-repo-root.sh, then the origin, upstream or any other GitHub
        remote of that repository."""
        try:
            context = repo.repo_root(self.command, self.call.raw, self.runtime, self.env)
            in_repository, cwd = bool(context.root), context.cwd
        except HookFailure:
            # `cd "$REPO_ROOT"` failed inside `$(...)`, where errexit is off:
            # the remotes were read from the hook's own directory.
            in_repository, cwd = True, bash_pwd(self.env)
        if not in_repository:
            return ""
        for remote in ("origin", "upstream"):
            url = self._git_text(["remote", "get-url", remote], cwd)
            if url and (found := repo_from_urlish(url)):
                return found
        listing = subprocess.run(["git", "remote", "-v"], cwd=cwd, env=self.env,
                                 stdout=subprocess.PIPE, stderr=subprocess.DEVNULL).stdout
        records = listing.decode("utf-8", "surrogateescape").split("\n")
        if listing.endswith(b"\n") or not listing:
            records.pop()
        urls = [(re.split(r"[ \t]+", record.strip(" \t")) + [""])[1] for record in records]
        for url in _sorted_unique(urls):
            if found := repo_from_urlish(url):
                return found
        return ""

    def target_repo_for_gh(self) -> str:
        return self.repo_from_gh_repo_flag() or self.repo_from_gh_repo_env() or self.repo_from_local_git()

    def target_repo_for_api(self) -> str:
        """The repository a `gh api` write acts on, read from its endpoint.
        Until 2026-12-06 an endpoint that named no repository (`orgs/…`,
        `user/repos`) took the current directory's
        repository as its target, so it was allowed from any allowlisted
        checkout. Now only `repos/OWNER/REPO[/…]` names a target; gh's own
        `repos/{owner}/{repo}` placeholder is the repository gh fills in
        (GH_REPO, else the directory's), and anything else is denied."""
        endpoints = gh_api_endpoints(self.command)
        if endpoints is None:
            self.deny("gh api write operation whose endpoint cannot be read",
                      "The guard could not tell which argument is the endpoint (an option it does not know, more "
                      "than one endpoint, or quoting it cannot split). Write it as `gh api --method METHOD "
                      "repos/OWNER/REPO/… [fields]`.")
        if not endpoints:
            # `gh api` is not a command of its own here: it sits in a string
            # (judged again as hidden code where it is one) or in quoted text.
            if found := self.repo_from_gh_api_endpoint():
                return found
            self.deny("gh api write operation is not repository-scoped",
                      "The command names no `repos/OWNER/REPO/…` endpoint, so the repo allowlist cannot authorize "
                      "it, and the current directory's repository does not stand in for it.")
        targets = set()
        for endpoint in endpoints:
            if match := _API_REPO_ENDPOINT.fullmatch(endpoint):
                if ".." not in endpoint.split("?", 1)[0].split("/"):
                    targets.add(normalize_repo(match.group(1) + "/" + match.group(2)))
                    continue
            elif _API_PLACEHOLDER_ENDPOINT.fullmatch(endpoint):
                targets.add(self.repo_from_gh_repo_env() or self.repo_from_local_git())
                continue
            elif endpoint == "graphql" and GRAPHQL_MUTATION_USES_AMBIENT_REPO:
                targets.add(self.target_repo_for_gh())
                continue
            self.deny("gh api write operation is not repository-scoped",
                      f"The endpoint `{endpoint}` is not `repos/OWNER/REPO/…`, so the repo allowlist cannot authorize "
                      "it, and the current directory's repository does not stand in for it.")
        return targets.pop() if len(targets) == 1 else ""

    def resolved_run_dir(self) -> tuple[int, str]:
        """The single literal directory the command runs in: (0, path), (1, "")
        when a directory change cannot be resolved without evaluating the
        shell, (2, "") when it changes no directory."""
        changes = len(ere.grep_only(_DIRECTORY_CHANGE, self.command, echo=True))
        match = _DASH_C.search(self.command)
        dash_c = match.group(3) if match else ""
        if changes == 0 and not dash_c:
            return 2, ""
        if changes > 1:
            return 1, ""
        if dash_c:
            target = dash_c
        elif match := _CD_REST.search(self.command):
            target = match.group(3).split("&&", 1)[0].split(";", 1)[0].split("|", 1)[0]
            target = target.replace('"', "").replace("'", "").replace("\\ ", " ").rstrip(BASH_SPACE)
        else:
            return 1, ""
        home_value = self.env["HOME"]
        target = target.replace("${HOME}", home_value).replace("$HOME", home_value)
        if target.startswith("~"):
            target = home_value + target[1:]
        if any(char in target for char in "$`*?") or not os.path.isdir(target):
            return 1, ""
        return 0, target

    # --- allowlist -------------------------------------------------------------

    @functools.cached_property
    def allowlist(self) -> list[str]:
        return _allowlist_patterns(self.env)

    def repo_allowed(self, target: str) -> bool:
        target = normalize_repo(target)
        for pattern in self.allowlist:
            if pattern.endswith("/*"):
                if target.startswith(pattern[:-1]):
                    return True
            elif target == pattern:
                return True
        return target in _declared_repos(self.env)

    def deny_if_compound(self):
        if compound_shell_command(self.command):
            # compound() names what kept it from judging the elements one by one.
            met = getattr(self, "ungrammatical", "")
            self.deny("compound GitHub command has no segment-local repository target",
                      (f"The guard binds each write of a compound command to its repository only in plain "
                       f"`&&`/`;` chains, and this command has {met}. " if met else "")
                      + "Run each GitHub write in a separate tool call so the guard can bind it to exactly one "
                      "repository (`git -C /abs/path push` names it in the write itself).")

    def require_allowed_repo(self, action: str, target: str):
        self.deny_if_compound()
        self.require_allowed_segment_repo(action, target)

    def require_allowed_segment_repo(self, action: str, target: str):
        if not target:
            self.deny(f"{action} has no unambiguous repository target", _AMBIGUOUS_ADVICE[self.runtime])
        if not self.repo_allowed(target):
            self.deny(f"{action} targets non-allowlisted repo {target}", _NOT_ALLOWLISTED_ADVICE)
        self.targets.add(normalize_repo(target))

    # --- compound commands -------------------------------------------------------

    def writes(self) -> bool:
        """Whether the command runs any GitHub write that run() gates, in its
        own words or in code hidden in them."""
        if self.direct_writes():
            return True
        if self.depth >= _HIDDEN_DEPTH:
            return True
        try:
            codes = hidden_commands(self.command)
        except _Unparsed:
            return self.unparsed_writes()
        return any(self.child(code, segment=True).writes() for code in codes)

    def unparsed_writes(self) -> bool:
        """A write pattern anywhere in the command, quotes and brackets ignored."""
        relaxed = re.sub(r"[\"'`(){}$<>\\]", " ", self.command)
        return _Guard(self.call, self.tool, relaxed, segment=True, depth=_HIDDEN_DEPTH).direct_writes()

    def child(self, code: str, segment: bool = False) -> "_Guard":
        return _Guard(self.call, self.tool, code, segment=segment, depth=self.depth + 1)

    def direct_writes(self) -> bool:
        """Whether the command's own words run a GitHub write that run() gates."""
        scan = self.scan
        if ere.grep(_GIT_PUSH, scan):
            return True
        patterns = (_GH_PR, _GH_ISSUE, _GH_SECRET, _GH_WORKFLOW, _GH_RUN, _GH_RELEASE, _GH_REPO, _GH_LABEL, _GH_GIST,
                    _GH_REPOSITORY, _GH_REPOSITORY_MORE, _GH_UNSCOPED)
        return any(ere.grep(pattern, scan, echo=True) for pattern in patterns) or self.gh_api_write()

    def context_dir(self) -> str | None:
        """The absolute directory the command starts in, found as
        repo.repo_root finds it, or None."""
        directory = self.env.get("REPO_CONTEXT_DIR", "") or repo._payload_context_dir(self.call.raw)
        if self.runtime == CODEX:
            parent = codex_payload.parent_exec_workdir(self.call.raw, self.command)
            directory = command_substitution(parent or "") or directory
        directory = directory or bash_pwd(self.env)
        return os.path.abspath(directory) if os.path.isdir(directory) else None

    def cd_target(self, stage: str, words: list[str], here: str | None) -> str | None:
        """The directory a literal `cd DIR` element lands in from HERE (None:
        unknown), or None when it cannot be resolved without the shell."""
        if len(words) != 2 or _ASSIGNMENT.match(stage):
            return None  # `cd`, `cd -P DIR`, `cd A B`, `CDPATH=x cd DIR`
        target, raw = words[1], stage[2:].lstrip(BASH_SPACE)
        home = self.env.get("HOME", "")
        # $HOME or ${HOME} at the start, bare or in double quotes (2026-12-06).
        variable = next((name for name in ("$HOME", "${HOME}") if target == name or target.startswith(name + "/")), "")
        if target == raw and (raw == "~" or raw.startswith("~/")) and not _GLOB_OR_EXPANSION & set(raw[1:]):
            target = home + raw[1:]  # an unquoted ~ is HOME
        elif (variable and home and raw in (target, f'"{target}"')
              and not (_GLOB_OR_EXPANSION | {"\\"}) & set(target[len(variable):])):
            target = home + target[len(variable):]
        elif not target or target.startswith("-") or _GLOB_OR_EXPANSION & set(target):
            return None
        if not target.startswith("/"):
            # CDPATH could send a bare name elsewhere.
            if here is None or (self.env.get("CDPATH") and not target.startswith(("./", "../"))):
                return None
            target = os.path.join(here, target)
        target = os.path.normpath(target)
        return target if os.path.isdir(target) else None

    def judge_segment(self, text: str, directory: str, hidden: bool = False) -> tuple[Result, set[str]]:
        """The whole hook's decision for TEXT run in DIRECTORY, and the
        repositories its writes target. HIDDEN: TEXT is code hidden in this
        command, judged as a whole command (its own compound elements bound
        to their `cd`) but never matched against a scoped grant."""
        payload = {"tool_name": self.call.tool_name, "tool_input": {"command": text}, "cwd": directory}
        env = {key: value for key, value in self.env.items() if key != "REPO_CONTEXT_DIR"}
        env.update(PWD=directory, OLDPWD=bash_pwd(self.env))
        with _working_directory(directory):
            guard = _Guard(Call.from_payload(self.runtime, payload, env), self.tool, text, segment=not hidden,
                           depth=self.depth + hidden)
            try:
                result = guard.run()
            except _Exit as done:
                result = done.result
        return result, guard.targets

    def compound(self) -> Result | None:
        """The decision for a compound command judged element by element (see
        shell_segments), or None to keep the whole-command rule."""
        try:
            segments = _parse_segments(self.command)
        except _OutsideGrammar as error:
            self.ungrammatical = str(error)
            return None
        if stateful := next((segment for segment in segments if _stateful(segment)), None):
            self.ungrammatical = (f"`{_brief(stateful.text)}`, which can redirect a later write through the "
                                  "environment, the directory stack or a pipeline")
            return None
        start = self.context_dir()
        here, targets = start, set()
        lost = "the directory this command starts in does not exist"  # why `here` is None
        for segment in segments:
            words = _command_words(segment.stages[0])
            if len(segment.stages) == 1 and words[0] == "cd":
                here = self.cd_target(segment.stages[0], words, here)
                if here is None:
                    lost = (f"`{_brief(segment.text)}` is not a literal existing directory (the guard reads an "
                            "absolute path, a path relative to a known directory, `~/…` and `$HOME/…`)")
            elif not _text_only(segment):
                text = segment.text
                if _Guard(self.call, self.tool, text, segment=True).writes():
                    if here is None:
                        # The directory is unknown, so only a write that names
                        # its own repository can pass (2026-12-06): judged in
                        # an empty directory, nothing ambient stands in for it.
                        with tempfile.TemporaryDirectory() as nowhere:
                            result, found = self.judge_segment(text, nowhere)
                        if result.decision == "deny" and re.search(
                                "no unambiguous repository target|target directory cannot be resolved", result.reason):
                            self.deny("GitHub write target directory cannot be resolved",
                                      f"The guard cannot tell which directory `{_brief(text)}` runs in: {lost}. Name "
                                      "the repository in the write itself, `git -C /abs/path push` (for gh, `-R "
                                      "OWNER/REPO`), which works anywhere in the command; or keep `cd DIR && … && "
                                      "git push` in one `&&` chain; or run the write in its own tool call.")
                    else:
                        result, found = self.judge_segment(text, here)
                    if result.decision == "deny":
                        return result
                    targets |= found
                for stage in segment.stages:
                    stage_words = _command_words(stage)
                    if stage_words is None or (stage_words[0] not in _CWD_PRESERVING
                                               and not re.fullmatch(r"(?:\S*/)?bin/commit-own", stage_words[0])
                                               and not _trash_keeps_repository(stage_words, here)):
                        here = None
                        lost = (f"`{_brief(stage)}` ran before it, and the guard does not know that "
                                f"`{stage_words[0] if stage_words else stage}` leaves the directory unchanged")
                        break
            if segment.connector not in ("&&", None) and here is not None and here != start:
                here = None
                lost = (f"the `&&` chain of the earlier `cd` ended at `{segment.connector}` (`;` also stands for a "
                        f"newline) after `{_brief(segment.text)}`")
        if len(targets) > 1:
            self.deny("compound GitHub command writes to more than one repository",
                      "Targets: " + ", ".join(sorted(targets)) + ". Run each repository's writes in a separate tool "
                      "call.")
        return Result.allow()

    # --- the hook --------------------------------------------------------------

    def nested_exec(self) -> Result:
        """Each literal nested exec_command of a functions.exec program, run
        through the whole hook as `functions.exec_command` in its workdir.
        The shell read the contexts through a process substitution, so a
        parser failure still classifies the contexts found before it."""
        try:
            contexts = codex_payload.nested_exec_contexts(self.command)
        except codex_payload.PartialOutput as error:
            contexts = error.values
        for context in contexts:
            if context.get("ambiguous") is True:
                self.deny("functions.exec contains an ambiguous nested exec_command",
                          "Name cmd and workdir as literal object fields so the GitHub write target can be checked "
                          "without evaluating JavaScript.")
            nested_command = command_substitution(jq_text(context.get("cmd")))
            if not nested_command:
                self.deny("functions.exec contains an empty nested exec_command",
                          "The GitHub write guard cannot classify an empty command.")
            workdir = command_substitution(jq_text(context.get("workdir")))
            payload = {"tool_name": "functions.exec_command", "tool_input": {"cmd": nested_command}}
            if workdir:
                if not os.path.isdir(workdir):
                    self.deny("functions.exec nested workdir cannot be resolved",
                              "The literal workdir does not name an existing directory.")
                result = self._decide_in(workdir, payload)
            else:
                result = decide(Call.from_payload(CODEX, payload, self.env))
            if result.decision == "deny":
                return result
        return Result.allow()

    def _decide_in(self, workdir: str, payload: dict) -> Result:
        """`cd -- WORKDIR && … | "$0"`."""
        landed = codex_payload._bash_cd(workdir, self.env)
        if landed is None:
            raise HookFailure(f"cd {workdir}: cannot enter")
        directory, printed = landed
        if printed:
            # `cd` printed the directory into the captured result, which the
            # hook then emitted as its response: never a valid decision.
            raise HookFailure(f"cd {workdir} printed its target")
        env = dict(self.env, OLDPWD=bash_pwd(self.env), PWD=directory)
        with _working_directory(directory):
            return decide(Call.from_payload(CODEX, payload, env))

    def run(self) -> Result:
        if self.runtime == CODEX and self.tool == "functions.exec":
            return self.nested_exec()
        # A grant authorizes one exact command, so it is matched against the
        # whole command, never against one element of a compound command.
        status = 1 if self.segment or self.depth else _authorization_status(self.command)
        if status == 0:
            return Result.allow()
        if status != 1:
            self.deny("scoped GitHub authorization check failed", "Repair or remove the invalid grant; do not bypass the guard.")
        if "HOME" not in self.env:
            # DECLARED_REPOS_REPO="$HOME/…" is an unbound variable under `set -u`: exit 1.
            self.fail("HOME is unset", 1)

        pipeline_repo = broker_secret_pipeline_repo(self.command)
        if pipeline_repo and _op_policy_allows(self.command):
            self.require_allowed_segment_repo("gh secret/variable write operation", pipeline_repo)
            return Result.allow()

        if not self.segment and compound_shell_command(self.command):
            result = self.compound()
            if result is not None:
                return result
        command, scan = self.command, self.scan
        if ere.grep(_GIT_PUSH, scan):
            # The dry-run shortcut reads the whole command, so a compound
            # command could pair a dry run with a real push.
            self.deny_if_compound()
            if ere.grep(_DRY_RUN, command, echo=True):
                return Result.allow()
            named = push_repository(scan) or ""
            target = codeberg_repo(named) or repo_from_urlish(command)
            if target and not (codeberg_repo(named) or repo_from_urlish(named)):
                # The URL is not the pushed repository: a comment, or a `-c`
                # setting. It must be allowed, but until 2026-12-06 it also
                # stood in for the remote, so `git push foreign # OWN-URL` passed.
                self.deny_around_publish_workflow([target])
                self.require_allowed_repo("git push", target)
                target = ""
            if target:
                self.deny_around_publish_workflow([target])
            else:
                run_status, run_dir = self.resolved_run_dir()
                if run_status == 1:
                    self.deny("git push target directory cannot be resolved",
                              "The command changes directory and does not name a repository, so this guard cannot "
                              "tell which repo the push goes to without evaluating the shell. Name the target "
                              "explicitly, e.g. git push https://github.com/OWNER/REPO.git HEAD:BRANCH.")
                targets = self.push_remote_repos()
                if not targets and any(url.startswith(_PUBLISH_ONLY_TRANSPORT) for url in self.push_urls()):
                    # dotfiles: pushurl is `dotfiles-blocked::origin`. The advice
                    # below (name the URL) pointed agents around its publish
                    # workflow (2026-12-06).
                    self.deny_publish_only()
                if not targets:
                    self.deny("git push has no unambiguous repository target",
                              "The guard could not resolve the remote this push goes to (a remote name with no "
                              "GitHub or Codeberg URL, or an unconfigured one). Name the target explicitly, e.g. "
                              "git push https://github.com/OWNER/REPO.git HEAD:BRANCH.")
                self.deny_around_publish_workflow(targets)
                for target in targets[1:]:
                    self.require_allowed_repo("git push", target)
                target = targets[0]
            self.require_allowed_repo("git push", target)
            if EPOCH_PUSH_ENFORCED and normalize_repo(target).startswith(_EPOCH_OWNER):
                self.check_epoch_push(normalize_repo(target))

        for pattern, action in ((_GH_PR, "gh pr write operation"), (_GH_ISSUE, "gh issue write operation")):
            if ere.grep(pattern, scan, echo=True):
                self.require_allowed_repo(action, self.target_repo_for_gh())
        if ere.grep(_GH_SECRET, scan, echo=True):
            if ere.grep(_NOT_REPO_SCOPED, command, echo=True):
                self.deny("organization/environment/app GitHub secret or variable mutation",
                          "This operation is not repo-scoped, so the repo allowlist cannot authorize it.")
            self.require_allowed_repo("gh secret/variable write operation", self.target_repo_for_gh())
        for pattern, action in ((_GH_WORKFLOW, "gh workflow write operation"), (_GH_RUN, "gh run write operation"),
                                (_GH_RELEASE, "gh release write operation")):
            if ere.grep(pattern, scan, echo=True):
                self.require_allowed_repo(action, self.target_repo_for_gh())
        if ere.grep(_GH_REPO, scan, echo=True):
            target = self.repo_from_gh_repo_positional()
            if not target and ere.grep(_GH_REPO_CREATE, scan, echo=True):
                self.deny("gh repo create without an explicit OWNER/REPO target",
                          "A repo creation does not act on the current directory's repository, so that repository's "
                          "allowlist entry cannot authorize it. Name the target as OWNER/REPO.")
            if not target:
                target = self.target_repo_for_gh()
                if not target:
                    # `[ -n "$repo" ] || repo=$(target_repo_for_gh)` failed as
                    # the last command of an and-or list, so `set -e` exited.
                    self.fail("gh repo write operation: no target repository", 1)
            self.require_allowed_repo("gh repo write operation", target)
        if ere.grep(_GH_LABEL, scan, echo=True):
            self.require_allowed_repo("gh label/milestone write operation", self.target_repo_for_gh())
        if ere.grep(_GH_GIST, scan, echo=True):
            self.deny("gh gist write operation", "Gists are not repo-scoped, so the repo allowlist cannot authorize them.")
        for pattern in (_GH_REPOSITORY, _GH_REPOSITORY_MORE):
            if ere.grep(pattern, scan, echo=True):
                self.require_allowed_repo("gh repository write operation", self.target_repo_for_gh())
        if ere.grep(_GH_UNSCOPED, scan, echo=True):
            self.deny("non-repository-scoped gh write operation",
                      "This operation has no single existing repository target that the repo allowlist can authorize.")
        if self.gh_api_write():
            self.deny_if_compound()
            self.require_allowed_segment_repo("gh api write operation", self.target_repo_for_api())
        self.check_hidden()
        return Result.allow()

    def deny_publish_only(self):
        raise _Exit(Result.deny(
            "BLOCKED: git push in a repository that publishes only through its publish workflow.\n\n"
            f"This repository's push URL uses the `{_PUBLISH_ONLY_TRANSPORT}` transport: it publishes "
            "only through `bin/dotfiles-publish` (skill publish-dotfiles), which reviews the outgoing "
            "history first. Do not push it directly, by remote name or by URL; leave the commits local "
            "and say they are not pushed."))

    def deny_around_publish_workflow(self, targets: list[str]):
        """Deny a push to one of TARGETS from its own publish-only checkout by
        another route than the blocked push URL: the GitHub URL, which with
        --no-verify also skipped the pre-push hook, or a second remote
        (2026-12-06). Codeberg is never the publish workflow's destination, so
        any push there from such a checkout is denied. When the directory is unknown (compound() then judges the
        push outside any repository), the dotfiles checkout stands in for it."""
        directory = self.push_directory()
        if directory is None or not self._git_text(["rev-parse", "--git-dir"], directory):
            directory = os.path.join(self.env["HOME"], "repos/dotfiles")
            if not os.path.isdir(directory):
                return
        for remote in self._git_text(["remote"], directory).split("\n"):
            if not remote:
                continue
            pushes = self._git_text(["remote", "get-url", "--push", "--all", remote], directory).split("\n")
            if any(url.startswith(_PUBLISH_ONLY_TRANSPORT) for url in pushes):
                fetched = repo_from_urlish(self._git_text(["remote", "get-url", remote], directory))
                if (fetched and fetched in map(normalize_repo, targets)) or any(
                        target.startswith(_CODEBERG_OWNER) for target in targets):
                    self.deny_publish_only()

    def push_directory(self) -> str | None:
        status, directory = self.resolved_run_dir()
        if status == 0:
            return directory
        if status == 2:
            try:
                return repo.repo_root(self.command, self.call.raw, self.runtime, self.env).cwd
            except HookFailure:
                return None
        return None

    def push_remote_repos(self) -> list[str]:
        """The repositories a push without a repository URL goes to, chosen as
        git chooses: the named remote, else the current branch's pushRemote,
        remote.pushDefault, the branch's remote, then origin; every push URL of
        that remote. Empty when any of them is on neither GitHub nor Codeberg."""
        repos = [codeberg_repo(url) or repo_from_urlish(url) for url in self.push_urls()]
        return repos if repos and all(repos) else []

    def push_urls(self) -> list[str]:
        """Every push URL of the remote a push without a GitHub URL goes to."""
        directory = self.push_directory()
        repository = push_repository(self.scan)
        if directory is None or repository is None:
            return []

        def git_out(*args: str) -> str:
            return self._git_text(list(args), directory).strip()

        remote = repository
        if not remote:
            branch = git_out("symbolic-ref", "--quiet", "--short", "HEAD")
            for key in ([f"branch.{branch}.pushRemote"] if branch else []) + ["remote.pushDefault"] + (
                    [f"branch.{branch}.remote"] if branch else []):
                if remote := git_out("config", "--get", key):
                    break
            remote = remote or "origin"
        return [url for url in git_out("remote", "get-url", "--push", "--all", remote).split("\n") if url]

    def check_epoch_push(self, target: str):
        """Allow an agent push to epoch-research only for named non-default
        branches of a repo the Writer app is not installed on."""
        directory = self.push_directory()

        def git_out(*args: str) -> str:
            if directory is None:
                return ""
            return self._git_text(list(args), directory).strip()

        branches = push_destinations(self.command, lambda: git_out("symbolic-ref", "--quiet", "--short", "HEAD"))
        defaults = {"main", "master"}
        if remote_head := git_out("symbolic-ref", "--quiet", "--short", "refs/remotes/origin/HEAD"):
            defaults.add(remote_head.removeprefix("origin/"))
        if branches and not set(branches) & defaults and target in _writer_missing(self.env):
            return
        raise _Exit(Result.deny(f"BLOCKED: agent git push to {target}.\n\n" + _EPOCH_PUSH_ADVICE))

    def check_hidden(self):
        """Judge the code hidden in the command (see _Hidden) as whole commands
        run in the directory the command starts in. A compound command whose
        elements were not judged one by one cannot bind them to a directory."""
        try:
            codes = hidden_commands(self.command)
        except _Unparsed:
            if self.unparsed_writes():
                self.deny("GitHub write in shell text the guard cannot parse",
                          "The command hides a git/gh write in quoting, substitution or a wrapper (env -C, env -S, "
                          "sudo -D) that this guard cannot follow. Run the write as a plain command.")
            return
        hidden = [code for code in codes if self.child(code, segment=True).writes()]
        if not hidden:
            return
        if self.depth >= _HIDDEN_DEPTH:
            self.deny("GitHub write nested too deeply", "Run the write as a plain command.")
        self.deny_if_compound()
        directory = self.context_dir()
        if directory is None:
            self.deny("GitHub write target directory cannot be resolved",
                      "The command's starting directory does not exist, so the target of the write it runs as "
                      "hidden code cannot be checked.")
        for code in hidden:
            result, found = self.judge_segment(code, directory, hidden=True)
            if result.decision == "deny":
                raise _Exit(result)
            self.targets |= found
        if len(self.targets) > 1:
            self.deny("GitHub command writes to more than one repository",
                      "Targets: " + ", ".join(sorted(self.targets)) + ". Run each repository's writes in a separate "
                      "tool call.")

    def gh_api_write(self) -> bool:
        command = self.command
        if not ere.grep(_GH_API, self.scan, echo=True):
            return False
        endpoints = gh_api_endpoints(command)
        if endpoints and all(_API_NOTIFICATION_ENDPOINT.fullmatch(endpoint) for endpoint in endpoints):
            return False
        if ere.grep(_WRITE_METHOD, command, echo=True) or ere.grep(_WRITE_WORD, command, echo=True):
            return True
        if ere.grep(_GRAPHQL, command, echo=True) and ere.grep(_MUTATION, command, echo=True):
            return True
        if ere.grep(_FIELD, command, echo=True):
            if ere.grep(_GET_METHOD, command, echo=True):
                return False
            return not (ere.grep(_GRAPHQL, command, echo=True) and not ere.grep(_MUTATION, command, echo=True))
        return False


def decide(call: Call) -> Result:
    tool = tool_name(call)
    if tool not in (("Bash",) if call.runtime == CLAUDE else CODEX_SHELL_TOOLS):
        return Result.allow()
    command = call.shell_command()
    if not command:
        return Result.allow()
    # A Python heredoc that provably runs nothing (inert_python) cannot write
    # to GitHub, whatever its strings say (`'cd X && git push | tail'` in a
    # list of commands to print). Only its body is dropped: the rest of the
    # command is judged as before.
    command = inert_python.blank_inert_program(command)
    try:
        return _Guard(call, tool, command).run()
    except _Exit as done:
        return done.result
