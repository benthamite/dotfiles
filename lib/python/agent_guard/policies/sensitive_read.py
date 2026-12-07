"""Sensitive-file reads: block-sensitive-read.sh (both runtimes) and the
check_sensitive_read copy inlined in claude/hooks/pretooluse-bash.sh.

The hooks deny tool calls whose arguments name files likely to hold secrets.
Claude's copy classifies Read paths with `case` globs and Grep scopes by
directory; Codex's classifies Read paths with the same regexes it applies to
commands, in a different label order. Both are kept as they were.

The regexes are the hooks' `grep -E` patterns, matched through agent_guard.ere
as /usr/bin/grep matched them.
"""

from __future__ import annotations

import os
import re
import shlex

from ..codex_payload import (command_substitution, jq_alternative, jq_raw, jq_text, literal_exec_wrapper,
                             nested_exec_commands)
from ..core import CLAUDE, CODEX, Call, HookFailure, Result
from ..ere import ere, grep, grep_only, sed
from ..inert_text import mask_inert_text
from ..shell_text import mask_git_commit_messages


def tool_name(call: Call) -> str:
    """`$(jq -r '.tool_name // empty')` (and `codex_tool_name`)."""
    return command_substitution(jq_text(call.raw.get("tool_name")))


def claude_field(call: Call, key: str) -> str:
    """`$(jq -r '.tool_input.KEY // empty')`."""
    return command_substitution(jq_text(call.tool_input.get(key)))


def codex_field(call: Call, key: str) -> str:
    """`$(codex_tool_input_field "$INPUT" KEY)`."""
    return command_substitution(jq_text(call.tool_input.get(key)))


def command(call: Call) -> str:
    """The Bash command as the hook's `$(...)` captured it."""
    return call.shell_command()


def home(call: Call) -> str:
    """`$HOME`; unset, it was an unbound-variable error under `set -u`."""
    value = call.env.get("HOME")
    if value is None:
        raise HookFailure("HOME is unset")
    return value


def expand_tilde(path: str, home_dir: str) -> str:
    """`${PATH/#\\~/$HOME}`: a leading `~` (only the character) becomes $HOME."""
    return home_dir + path[1:] if path.startswith("~") else path


def _glob(*parts: str) -> re.Pattern:
    """A `case` pattern: `*` in PARTS is a wildcard, everything else literal."""
    return re.compile("".join(".*" if part == "*" else re.escape(part) for part in parts), re.S)


def _case(text: str, *patterns: re.Pattern) -> bool:
    return any(p.fullmatch(text) for p in patterns)


# --- reasons -------------------------------------------------------------------

_ADVICE = {
    CLAUDE: ("This could expose secret values in the conversation context. Use a safe alternative: "
             "op-automations/op-desktop/git-crypt for auth-managed secrets; ls/stat/file/wc -l/-c or git "
             "check-ignore/git ls-files for metadata; grep -l/-c/-q/-L for filename/count/quiet matches. Loading "
             "environment files into a subprocess is allowed only when the command does not print or inspect the "
             "loaded secrets."),
    CODEX: ("This could expose secret values in the conversation context. Use a safe alternative: "
              "op-automations/op-desktop/git-crypt/security for auth-managed secrets; ls/stat/file/wc or git "
              "check-ignore/git ls-files for metadata; grep/rg with -l, -c, -q, or -L for filename/count/quiet "
              "checks; or a purpose-built helper that returns only non-secret metadata."),
}
ENV_LOADER_CONTEXT = {
    CLAUDE: ("Sensitive environment file loading was allowed for this Bash command. Do not print, inspect, "
             "summarize, or quote loaded environment values; use them only as process environment for the "
             "requested command."),
    CODEX: ("Sensitive environment file loading was allowed for this shell command. Do not print, inspect, "
              "summarize, or quote loaded environment values; use them only as process environment for the "
              "requested command."),
}
_HEREDOC_DETAIL = ("a program fed to an interpreter through a heredoc names this file and the guard cannot prove "
                   "the program does not read it; write the program to a file and run that, or drop the mention (for "
                   "plain text with an unquoted delimiter and a substitution, quote the delimiter: <<'EOF')")
_COMPOUND = {CLAUDE: "compound Bash command", CODEX: "compound shell command"}
_CONTENTS = {CLAUDE: "Bash command appears", CODEX: "command appears"}


def _deny(runtime: str, label: str, detail: str) -> Result:
    return Result.deny(f"BLOCKED: sensitive read: {label} — {detail}.\n\n{_ADVICE[runtime]}")


# --- classification of command text ----------------------------------------------

# Files that show which variables a project needs, with no values.
_ENV_TEMPLATES = ("example", "template", "sample", "dist")
_ENV_OP_TEMPLATE = (
    (rf"\.env(\.[A-Za-z0-9_-]+)*\.({'|'.join(_ENV_TEMPLATES)})$", "ENV_EXAMPLE_TEMPLATE", ""),
    (rf"\.env(\.[A-Za-z0-9_-]+)*\.({'|'.join(_ENV_TEMPLATES)})([^A-Za-z0-9_.])", r"ENV_EXAMPLE_TEMPLATE\3", "g"),
    # Settings of the agent (cache times, pinentry). gpg.conf can hold a passphrase.
    (r"\.gnupg/gpg-agent\.conf$", "GPG_AGENT_CONF", ""),
    (r"\.gnupg/gpg-agent\.conf([^A-Za-z0-9_./])", r"GPG_AGENT_CONF\1", "g"),
    (r"\.env\.op$", "ENV_OP_TEMPLATE", ""),
    (r"\.env\.op([^A-Za-z0-9_.])", r"ENV_OP_TEMPLATE\1", "g"),
)

def _private_names() -> tuple[str, ...]:
    """Names of private files and volumes no agent may open, copy or search.

    One name per line in ~/.config/agent-guard/private-names, or in the file
    AGENT_GUARD_PRIVATE_NAMES names. The file is local and untracked, so the
    names stay out of this public repository. A name is letters, digits and
    underscores; any path component that is the name, with or without an
    extension, is denied. No file means no such names.
    """
    path = os.environ.get("AGENT_GUARD_PRIVATE_NAMES") or os.path.expanduser("~/.config/agent-guard/private-names")
    try:
        with open(path, encoding="utf-8") as handle:
            lines = handle.read().splitlines()
    except OSError:
        return ()
    return tuple(line.strip() for line in lines if re.fullmatch(r"[A-Za-z0-9_]+", line.strip()))


_PRIVATE_NAMES = _private_names()
_PRIVATE_LABEL = ("private local file",) if _PRIVATE_NAMES else ()

_SSH_KEY = ere(r"(^|[ /=])\.ssh/id_[A-Za-z0-9_]+\b")
# Each public key is dropped on its own, so it cannot excuse a private one
# named in the same command (2026-12-06).
_SSH_PUB = (r"\.ssh/id_[A-Za-z0-9_]+\.pub([^A-Za-z0-9_]|$)", r"SSH_PUBLIC_KEY\1", "g")
_SSH_PATTERN = re.compile(r"""\.ssh/([^\s;&|<>()'"`*?\[{]*)([*?\[{][^\s;&|<>()'"`]*)""")


def _names_ssh_private_key(text: str) -> bool:
    """Whether a path in TEXT is a private key, or a glob or brace list that
    takes one in: `~/.ssh/id_*`, `~/.ssh/{id_x,id_x.pub}`. `~/.ssh/*.pub` and
    patterns of other names (`config*`) are not."""
    if grep(_SSH_KEY, sed(text, _SSH_PUB), echo=True):
        return True
    for prefix, pattern in _SSH_PATTERN.findall(text):
        if not (prefix.startswith("id_") or "id_".startswith(prefix)) or re.fullmatch(r"[^{}]*\.pub", pattern):
            continue
        if re.search(r"[*?\[]", pattern) or "id_" in prefix + pattern:
            return True
    return False


_LABEL_TESTS = {
    "shell secrets file": ere(r"\.zshenv-secrets\b"),
    "MCP credential config": ere(r"(^|[[:space:]/])\.mcp\.json\b|(^|[[:space:]/])mcp\.json\b"),
    # A quote or parenthesis in front of the name (`open('.env')`) names the file too.
    "environment secrets file": ere(r"""(^|[[:space:]/:=("'])\.env([.[:space:]"';&|)]|$)|(^|[[:space:]/:=("'])\.envrc\b"""),
    "SSH private key": None,
    "GPG keyring": ere(r"\.gnupg/"),
    "OAuth tokens": ere(r"(^|[[:space:]])?/?[^[:space:]]*\.config/[^/[:space:]]+/tokens\.json\b"),
    "Gmail MCP credentials": ere(r"(^|[[:space:]])?/?[^[:space:]]*\.gmail-mcp-epoch/credentials/"),
    "1Password read cache": ere(r"op-automations/cache\b"),
    "OAuth client secret": ere(r"""(^|[[:space:]])?/?[^[:space:]]*\.config/[^/[:space:]]+/(secret\.json|client_secret[^"[:space:]]*\.json)\b"""),
    "credential JSON": ere(r"(^|[[:space:]/])(credentials\.json|service-account[^/[:space:]]*\.json|tokens\.json)\b"),
    # Credential stores that programs open by themselves (2026-11-17): an
    # agent has no reason to read, search or name them in a command.
    "Codex credentials": ere(r"\.codex(-[A-Za-z0-9_.-]+)?/auth\.json\b"),
    "Slack session cache": ere(r"\.cache/slack-chrome([^A-Za-z0-9_.-]|$)"),
    "GitHub CLI credentials": ere(r"(^|[^A-Za-z0-9_-])gh/hosts\.yml\b"),
    # The second branch is a cookie file named after a `cd` into the profile.
    "Chrome cookie database": ere(r"""Google/Chrome/[^/]+/(Network/)?Cookies(-journal)?([^A-Za-z0-9_.-]|$)"""
                                  r"""|Google/Chrome.*[[:space:]"'=]Cookies(-journal)?([^A-Za-z0-9_.-]|$)"""),
    **{label: ere("|".join(_PRIVATE_NAMES)) for label in _PRIVATE_LABEL},
    "shell history": ere(r"""(^|[[:space:]/"'=<>(:])\.(zsh_history|zsh_sessions|bash_history|python_history"""
                         r"""|psql_history|node_repl_history)\b"""),
}
_STORE_LABELS = ("Codex credentials", "Slack session cache", "GitHub CLI credentials", "Chrome cookie database",
                 *_PRIVATE_LABEL, "shell history")
_LABEL_ORDER = {
    CLAUDE: ("shell secrets file", "MCP credential config", "environment secrets file", "SSH private key",
             "GPG keyring", "OAuth tokens", "Gmail MCP credentials", "1Password read cache", "OAuth client secret",
             "credential JSON", *_STORE_LABELS),
    CODEX: ("MCP credential config", "shell secrets file", "SSH private key", "GPG keyring", "OAuth tokens",
              "Gmail MCP credentials", "1Password read cache", "OAuth client secret", "credential JSON",
              "environment secrets file", *_STORE_LABELS),
}


def label_for_text(runtime: str, text: str) -> str:
    """sensitive_label_for_command (Claude) / sensitive_label_for_text (Codex):
    the first sensitive-file label TEXT names, or ""."""
    text = command_substitution(sed(mask_git_commit_messages(text), *_ENV_OP_TEMPLATE))
    for label in _LABEL_ORDER[runtime]:
        if label == "SSH private key":
            if _names_ssh_private_key(text):
                return label
        elif grep(_LABEL_TESTS[label], text, echo=True):
            return label
    return ""


# --- allowances ---------------------------------------------------------------------

# ssh and scp open the key given with -i and never print it. Another word must
# follow the key, or `$_` would name it for the next command.
_SSH_IDENTITY = re.compile(
    r"""((?:^|[;&|\n])[ \t]*(?:ssh|scp)(?:[ \t]+-o[ \t]*[A-Za-z]+=[A-Za-z0-9]+|[ \t]+-[pP][ \t]*[0-9]+|[ \t]+-[46ACNTqrtv]+)*"""
    r"""[ \t]+-i[ \t]*)(?:"[A-Za-z0-9_./~${}-]+"|[A-Za-z0-9_./~${}-]+)(?=[ \t]+[A-Za-z0-9_./~@"'$-])""")
_REDEFINES_COMMANDS = re.compile(r"\balias\b|\bfunction\b|\(\s*\)|\bPATH\+?=|\bhash\b")


def mask_ssh_identity(command: str) -> str:
    """COMMAND without the key paths that are the value of `ssh -i` or `scp -i`.
    Any other mention of a key stays."""
    return command if _REDEFINES_COMMANDS.search(command) else _SSH_IDENTITY.sub(r"\1SSH_IDENTITY", command)


# `.` or `source` as a command, not as an argument: `jq . .env` prints the file
# (found 2026-12-07).
_COMMAND_START = r"(^|[&;|({]|\b(then|do|else|if|elif|while)[[:space:]]|![[:space:]])[[:space:]]*"
_ENV_SOURCE = ere(_COMMAND_START + r"""(\.|source)[[:space:]]+[^&;|[:space:]]*\.env([.[:space:]"';&|)]|$)"""
                  "|" + _COMMAND_START + r"""(\.|source)[[:space:]]+[^&;|[:space:]]*\.envrc\b""")
_ENV_DUMPERS = (
    # These commands commonly dump the whole environment or shell state.
    ere(r"(^|[[:space:]&;|])(env|printenv|declare|typeset)([[:space:]&;|]|$)"),
    ere(r"(^|[[:space:]&;|])export[[:space:]]+-p([[:space:]&;|]|$)"),
    ere(r"(^|[[:space:]&;|])set[[:space:]]*([;&|)]|$)"),
    # Sourcing is safe; printing or parsing the environment file contents is not.
    ere(r"""\b(cat|sed|awk|perl|python[0-9.]*|ruby|node|head|tail|less|more|grep|rg|ripgrep)\b[^&;|]*\.env([.[:space:]"';&|)]|$)"""),
    ere(r"\b(cat|sed|awk|perl|python[0-9.]*|ruby|node|head|tail|less|more|grep|rg|ripgrep)\b[^&;|]*\.envrc\b"),
)


_SHELL_WORD = r"""(?:"[^"]*"|'[^']*'|[^\s;&|()<>"'])+"""
# Loading a file, and testing that it exists: the uses that print nothing.
_ENV_USES = (
    (re.compile(r"((?:^|[&;|({\n]|\b(?:then|do|else|if|elif|while)\s|!\s)\s*)(?:\.|source)\s+" + _SHELL_WORD), r"\1:"),
    (re.compile(r"((?:^|[&;|({\n]|\b(?:then|do|else|if|elif|while)\s|!\s)\s*)(?:\[\[?|test)\s+(?:!\s+)?-[fedrwxs]\s+" + _SHELL_WORD), r"\1: "),
)


def is_safe_env_loader(runtime: str, command: str) -> bool:
    """Whether COMMAND sources an environment file and names one nowhere else:
    `source .env; jq -R . .env` loads the file and also prints it."""
    if not grep(_ENV_SOURCE, command, echo=True) or any(grep(p, command, echo=True) for p in _ENV_DUMPERS):
        return False
    rest = command
    for pattern, replacement in _ENV_USES:
        rest = pattern.sub(replacement, rest)
    return not label_for_text(runtime, mask_inert_text(rest, jq=True))


def is_safe_shell_export_classifier(command: str, home_dir: str) -> bool:
    """The security-audit skill's exact classify-shell-exports.py invocation."""
    target = f"{home_dir}/repos/dotfiles/shell/.zshenv-secrets"
    for python in ("python3", "/usr/bin/python3", "/opt/homebrew/bin/python3"):
        for tool in (".claude", ".codex"):
            helper = f"{home_dir}/repos/dotfiles/macos/{tool}/skills/security-audit/scripts/classify-shell-exports.py"
            if command in (f'{python} "{helper}" "{target}"', f"{python} '{helper}' '{target}'"):
                return True
    return False


_NO_MASKING = ere(r"OP_RUN_NO_MASKING")
_TERMINAL_REDIRECT = ere(r">[[:space:]]*(/dev/(std(out|err)|fd/|tty)|&|-([[:space:]]|$))")
_FILE_REDIRECT = (r"[[:space:]]*[12]?&?>>?[[:space:]]*[^[:space:];&|<>()]+", "", "g")
_DQ = r'"[^"`;&|<>()]*"'
_SQ = r"'[^']*'"
_WORD = r"[^[:space:];&|<>()]"
_VALUE = f"({_DQ}|{_SQ}|{_WORD}*)"
_PATH = f"({_DQ}|{_SQ}|{_WORD}+)"
_OP_RUN = ere(rf"^[[:space:]]*(cd[[:space:]]+{_PATH}[[:space:]]*&&[[:space:]]*)?"
              rf"([A-Za-z_][A-Za-z0-9_]*={_VALUE}[[:space:]]+)*([^;&|[:space:]]*/)?op-automations[[:space:]]+run"
              rf"[[:space:]]+(--env-file(=|[[:space:]]+){_PATH}[[:space:]]+)+--[[:space:]]+{_WORD}+"
              r"([[:space:]]+[^;&|<>()`]*)?$")
_OP_ASSIGNMENT = ere(r"(^|[[:space:]])OP_[A-Za-z0-9_]*=")
_OP_RUN_SHELL = ere(r"--[[:space:]]+([^[:space:]]*/)?(env|printenv|set|export|declare|typeset|bash|sh|zsh|dash|ksh|eval)"
                    r"([[:space:]]|$)")
_SUBSTITUTION = ere(r"\$\(|`")


def is_safe_op_run_loader(command: str) -> bool:
    """`op-automations run --env-file F -- <program>` loads F into the
    program's environment, as `source .env` does, with 1Password masking its
    output. Allowed when the only composition is an optional leading `cd DIR
    &&`, leading VAR=value assignments (none OP_*) and file redirects, and the
    program is not an environment dumper or a shell."""
    if grep(_NO_MASKING, command) or grep(_TERMINAL_REDIRECT, command):
        return False
    stripped = command_substitution(sed(command, _FILE_REDIRECT))
    return (grep(_OP_RUN, stripped)
            and not any(grep(p, stripped) for p in (_OP_ASSIGNMENT, _OP_RUN_SHELL, _SUBSTITUTION)))


# gitleaks 8.30: `dir` (aliases `file`, `directory`) takes the paths to scan; the older
# `detect --no-git --source PATH` still works. --redact with no value, or 100, replaces
# every finding's secret on screen and in the json, csv, junit and sarif reports
# (checked on synthetic files); a lower value, --verbose without it, a template report
# or a debug log level can show one.
_GITLEAKS = ("gitleaks", "/opt/homebrew/bin/gitleaks")
_GITLEAKS_SWITCHES = frozenset(("--redact", "--redact=100", "--no-banner", "--no-color", "--follow-symlinks",
                                "--ignore-gitleaks-allow", "--no-git"))
_GITLEAKS_VALUES = {
    "--exit-code": r"[0-9]+", "--timeout": r"[0-9]+", "--max-target-megabytes": r"[0-9]+",
    "--log-level": "info|warn|error|fatal", "-l": "info|warn|error|fatal",
    "--report-format": "json|csv|junit|sarif", "-f": "json|csv|junit|sarif",
}
_GITLEAKS_PATHS = frozenset(("--report-path", "-r", "--source", "-s"))
_UNQUOTED_SHELL = re.compile(r"[\n`$\\;|<>(){}*?\[\]!#]")


def is_safe_history_scan(runtime: str, command: str, home_dir: str) -> bool:
    """The security-audit skill's history check, and nothing wider: the
    Homebrew `gitleaks`, optionally after one `cd DIR &&`, scanning only
    shell or REPL history files with full redaction, any report going to a
    regular file, and no composition beyond file redirects. A flag outside
    the short list above, an environment prefix, a glob, an expansion other
    than $HOME, or another path makes it an ordinary read of the history."""
    if grep(_TERMINAL_REDIRECT, command):
        return False
    if any(label_for_text(runtime, redirect) for redirect in grep_only(_FILE_REDIRECT[0], command)):
        return False
    text = command_substitution(sed(command, _FILE_REDIRECT))
    text = re.sub(r"\$\{HOME\}|\$HOME(?![A-Za-z0-9_])", lambda _: home_dir, text)
    if _UNQUOTED_SHELL.search(text):
        return False
    try:
        words = shlex.split(text)
    except ValueError:
        return False
    if words[:1] == ["cd"]:
        if len(words) < 4 or words[1].startswith("-") or "&" in words[1] or words[2] != "&&":
            return False
        words = words[3:]
    if len(words) < 3 or words[0] not in _GITLEAKS or any("&" in word for word in words):
        return False
    subcommand, arguments = words[1], words[2:]
    if subcommand not in ("dir", "file", "directory", "detect"):
        return False
    scanned: list[str] = []
    index = 0
    while index < len(arguments):
        word = arguments[index]
        name, joined, value = word.partition("=")
        if word in _GITLEAKS_SWITCHES:
            index += 1
            continue
        if name in _GITLEAKS_VALUES or name in _GITLEAKS_PATHS:
            if not joined:
                index += 1
                if index >= len(arguments):
                    return False
                value = arguments[index]
            if name in _GITLEAKS_VALUES:
                if not re.fullmatch(_GITLEAKS_VALUES[name], value):
                    return False
            elif name in ("--source", "-s"):
                if subcommand != "detect":
                    return False
                scanned.append(value)
            elif (not value or value == "-" or value.startswith("/dev/") or label_for_text(runtime, value)
                  or _store_label(expand_tilde(value, home_dir))):
                return False  # the report must be a regular file that is no credential store
        elif word.startswith("-") or subcommand == "detect":
            return False
        else:
            scanned.append(word)
        index += 1
    if not any(word in ("--redact", "--redact=100") for word in arguments):
        return False
    if subcommand == "detect" and ("--no-git" not in arguments or len(scanned) != 1):
        return False
    return bool(scanned) and all(".." not in path and _store_label(expand_tilde(path, home_dir)) == "shell history"
                                 for path in scanned)


_COMPOSITION = ere(r"[;&|<>`]|[$][(]")


def has_shell_composition(command: str) -> bool:
    """A safe command prefix is not enough: `ls sensitive; cat sensitive` must
    not inherit the first command's allowance."""
    return grep(_COMPOSITION, command) or "\n" in command


_METADATA_COMMANDS = tuple(ere(p) for p in (
    # Auth-aware tools manage secrets safely; op-automations and op-desktop exec the real `op`.
    r"^[[:space:]]*(op[[:space:]]|op-automations[[:space:]]|op-desktop[[:space:]]|git-crypt[[:space:]]|security[[:space:]])",
    # Git ignore/index metadata; `-C DIR` only chooses the repository.
    r"^[[:space:]]*git[[:space:]]+(-C[[:space:]]+[^[:space:];&|<>()]+[[:space:]]+)?(check-ignore|ls-files)([[:space:]]|$)",
    r"^[[:space:]]*(ls|stat|file|basename|dirname|realpath)([[:space:]]|$)",
    r"^[[:space:]]*wc([[:space:]]+-[lcwmL]+)*([[:space:]]|$)",
    # grep/rg/ripgrep with a filename/count/quiet output flag.
    r"^[[:space:]]*(grep|rg|ripgrep)[[:space:]]+(-[a-zA-Z]*[lcqL][a-zA-Z]*[[:space:]]"
    r"|--(files-with-matches|files-without-match|count|quiet|silent)[[:space:]])",
    r"^[[:space:]]*(\[\[?|test)[[:space:]]+-[fedrwxs][[:space:]]",
))


def _check_command(runtime: str, command: str, home_dir: str) -> tuple[str, str, str]:
    """The Bash branch: (label, detail, "") for a denial, ("", "", context) otherwise."""
    # Heredoc bodies fed to a data sink, printed text and search patterns are
    # data; a body fed to an interpreter stays in the scan because it may read
    # the file.
    label = label_for_text(runtime, mask_ssh_identity(mask_inert_text(command, jq=True)))
    if not label:
        return "", "", ""
    if not label_for_text(runtime, mask_inert_text(command, "all", jq=True)):
        return label, _HEREDOC_DETAIL, ""
    if label == "shell secrets file" and is_safe_shell_export_classifier(command, home_dir):
        return "", "", ""
    if label == "environment secrets file" and (is_safe_env_loader(runtime, command) or is_safe_op_run_loader(command)):
        return "", "", ENV_LOADER_CONTEXT[runtime]
    # "shell history" is the last label tried, so the command names no other sensitive file.
    if label == "shell history" and is_safe_history_scan(runtime, command, home_dir):
        return "", "", ""
    if has_shell_composition(command):
        return label, f"{_COMPOUND[runtime]} cannot use a metadata-command allowance safely", ""
    if any(grep(p, command, echo=True) for p in _METADATA_COMMANDS):
        return "", "", ""
    return label, f"{_CONTENTS[runtime]} to read or process the contents of {label}", ""


# --- Claude Read and Grep -------------------------------------------------------------

_HISTORY_NAMES = (".zsh_history", ".bash_history", ".python_history", ".psql_history", ".node_repl_history")
# The stores of _STORE_LABELS as whole file paths, in any directory.
_STORE_FILES = tuple((label, re.compile("(.*/)?" + pattern, re.S)) for label, pattern in (
    ("Codex credentials", r"\.codex(-[^/]+)?/auth\.json"),
    ("Slack session cache", r"\.cache/slack-chrome(/.*)?"),
    ("GitHub CLI credentials", r"\.config/gh/hosts\.yml"),
    ("Chrome cookie database", r"Google/Chrome/[^/]+/(Network/)?Cookies(-journal)?"),
    *((label, "(" + "|".join(_PRIVATE_NAMES) + r")(\.[A-Za-z0-9]+)?(/.*)?") for label in _PRIVATE_LABEL),
    ("shell history", "(" + "|".join(map(re.escape, _HISTORY_NAMES)) + r"|\.zsh_sessions(/.*)?)"),
))
# Directories, relative to the home directory, whose content search would read one of those files.
_STORE_SCOPES = tuple((label, re.compile(pattern)) for label, pattern in (
    ("Codex credentials", r"/\.codex(-[^/]+)?"),
    ("Slack session cache", r"/\.cache"),
    ("GitHub CLI credentials", r"/\.config/gh"),
    ("Chrome cookie database", r"/Library/Application Support/Google/Chrome(/[^/]+(/Network)?)?"),
))
# Grep globs that pick a store out of a wider directory: (glob part, path part).
_STORE_GLOBS = (("auth.json", ".codex"), ("hosts.yml", ".config"), ("Cookies", "/Library"))


def _store_label(path: str) -> str:
    """The label of the credential store PATH names, or ""."""
    path = path.rstrip("/") or path
    return next((label for label, pattern in _STORE_FILES if pattern.fullmatch(path)), "")


def _store_scope_label(path: str, home_dir: str) -> str:
    """The label of the credential store a content search of directory PATH would read, or ""."""
    path = path.rstrip("/") or path
    for prefix in (home_dir, "/Users/pablostafforini"):
        if path.startswith(prefix + "/"):
            for label, pattern in _STORE_SCOPES:
                if pattern.fullmatch(path[len(prefix):]):
                    return label
    return ""


def _claude_read_label(path: str, home_dir: str) -> str:
    """Labels for an expanded Read path, in the hook's `case` order."""
    if _case(path, _glob("*", "/.mcp.json"), _glob("*", "/mcp.json")):
        return "MCP credential config"
    if _case(path, _glob("*", ".zshenv-secrets")):
        return "shell secrets file"
    # `.env.op` is the 1Password reference template (op:// references only).
    if not _case(path, _glob("*", "/.env.op"), *(_glob("*", "/.env", "*", "." + end) for end in _ENV_TEMPLATES)) and \
            _case(path, _glob("*", "/.env"), _glob("*", "/.env.", "*"), _glob("*", "/.envrc")):
        return "environment secrets file"
    for prefix in (home_dir, "/Users/pablostafforini"):
        if _case(path, _glob(prefix + "/.ssh/id_", "*")):
            return "SSH private key"
    for prefix in (home_dir, "/Users/pablostafforini"):
        if path != prefix + "/.gnupg/gpg-agent.conf" and _case(path, _glob(prefix + "/.gnupg/", "*")):
            return "GPG keyring"
    for prefix in (home_dir, "/Users/pablostafforini"):
        if _case(path, _glob(prefix + "/.config/", "*", "/tokens.json")):
            return "OAuth tokens"
    for prefix in (home_dir, "/Users/pablostafforini"):
        if _case(path, _glob(prefix + "/.gmail-mcp-epoch/credentials/", "*")):
            return "Gmail MCP credentials"
    if _case(path, _glob("*", "/op-automations/cache"), _glob("*", "/op-automations/cache/", "*")):
        return "1Password read cache"
    for prefix in (home_dir, "/Users/pablostafforini"):
        if _case(path, _glob(prefix + "/.config/", "*", "/secret.json"),
                 _glob(prefix + "/.config/", "*", "/client_secret", "*", ".json")):
            return "OAuth client secret"
    return _store_label(path)


def _scope_label(path: str, home_dir: str) -> str:
    """grep_scope_label: why a Grep content search under PATH may hit secrets."""
    def under(*dirs: str) -> bool:
        return any(_case(path, _glob(d), _glob(d + "/", "*")) for d in dirs)

    if path in (home_dir, home_dir + "/", "/"):
        return "broad directory scope containing user secrets"
    for name, label in ((".ssh", "SSH directory"), (".gnupg", "GPG keyring")):
        if under(f"{home_dir}/{name}", f"/Users/pablostafforini/{name}"):
            return label
    for prefix in (home_dir, "/Users/pablostafforini"):
        if path == f"{prefix}/.zsh_history" or under(f"{prefix}/.zsh_sessions"):
            return "shell history"
    store = _store_label(path) or _store_scope_label(path, home_dir)
    if store:
        return store
    if under(f"{home_dir}/.gmail-mcp-epoch/credentials", "/Users/pablostafforini/.gmail-mcp-epoch/credentials"):
        return "Gmail MCP credentials"
    if _case(path, _glob("*", "/op-automations/cache"), _glob("*", "/op-automations/cache/", "*"),
             _glob("*", "/op-automations"), _glob("*", "/.local/state"), _glob("*", "/.local")):
        return "1Password read cache"
    if _case(path, _glob(".env.op"), _glob("*", "/.env.op"),
             *(_glob(start, "*", "." + end) for start in (".env",) for end in _ENV_TEMPLATES),
             *(_glob("*", "/.env", "*", "." + end) for end in _ENV_TEMPLATES)):
        return ""
    if _case(path, _glob(".env"), _glob("*", "/.env"), _glob(".env.", "*"), _glob("*", "/.env.", "*"),
             _glob(".envrc"), _glob("*", "/.envrc")):
        return "environment secrets file"
    if _case(path, _glob(".mcp.json"), _glob("*", "/.mcp.json"), _glob("mcp.json"), _glob("*", "/mcp.json")):
        return "MCP credential config"
    if _case(path, _glob("*", ".zshenv-secrets")):
        return "shell secrets file"
    if _case(path, _glob("*", "/.config/", "*", "/tokens.json"), _glob("*", "/.config/", "*", "/secret.json"),
             _glob("*", "/.config/", "*", "/client_secret", "*", ".json")):
        return "OAuth credentials"
    if _case(path, _glob("*", "/credentials.json"), _glob("*", "/service-account", "*", ".json"),
             _glob("*", "/tokens.json")):
        return "credential JSON"
    return ""


_SENSITIVE_GLOB_PARTS = (".env", ".envrc", ".mcp.json", "mcp.json", ".zshenv-secrets", ".zsh_history",
                         ".zsh_sessions", ".gnupg", "id_", "credentials.json", "service-account", "tokens.json",
                         "secret.json", "client_secret", "slack-chrome", *_PRIVATE_NAMES, *_HISTORY_NAMES[1:])


def _bash_pwd(call: Call) -> str:
    """`$PWD` as bash set it at startup: the inherited PWD when it names the
    current directory, else the physical path."""
    pwd = call.env.get("PWD", "")
    try:
        if pwd.startswith("/") and os.path.samefile(pwd, "."):
            return pwd
    except OSError:
        pass
    return os.getcwd()


def _claude_grep(call: Call, home_dir: str) -> Result:
    fields = call.tool_input
    # Filename/count-only modes do not return matched file contents.
    mode = command_substitution(jq_raw(jq_alternative(fields.get("output_mode"), "files_with_matches")))
    if mode in ("files_with_matches", "count"):
        return Result.allow()
    grep_path = (claude_field(call, "path") or command_substitution(jq_text(call.raw.get("cwd")))
                 or _bash_pwd(call))
    pattern_glob = claude_field(call, "glob")
    label = _scope_label(expand_tilde(grep_path, home_dir), home_dir)
    if label:
        return _deny(CLAUDE, label, f"Grep content output could return matching lines from {grep_path}")
    if any(part in pattern_glob for part in _SENSITIVE_GLOB_PARTS) or any(
            part in pattern_glob and scope in expand_tilde(grep_path, home_dir) for part, scope in _STORE_GLOBS):
        return _deny(CLAUDE, "sensitive file glob",
                     f"Grep content output with glob {pattern_glob} could return secret values")
    return Result.allow()


# --- entry points -------------------------------------------------------------------

def _shell_result(runtime: str, command_text: str, home_dir: str) -> Result:
    label, detail, context = _check_command(runtime, command_text, home_dir)
    return _deny(runtime, label, detail) if label else Result(context=context)


def decide(call: Call) -> Result:
    name = tool_name(call)
    if call.runtime == CLAUDE:
        if name == "Read":
            path = claude_field(call, "file_path")
            if not path:
                return Result.allow()
            home_dir = home(call)
            label = _claude_read_label(expand_tilde(path, home_dir), home_dir)
            return _deny(CLAUDE, label, path) if label else Result.allow()
        if name == "Grep":
            return _claude_grep(call, home(call))
        if name == "Bash":
            command_text = command(call)
            return _shell_result(CLAUDE, command_text, home(call)) if command_text else Result.allow()
        return Result.allow()
    if name == "Read":
        path = codex_field(call, "file_path") or codex_field(call, "path")
        if not path:
            return Result.allow()
        label = label_for_text(call.runtime, expand_tilde(path, home(call)))
        return _deny(call.runtime, label, path) if label else Result.allow()
    if name in ("Bash", "exec_command", "functions.exec", "functions.exec_command"):
        command_text = command(call)
        if name == "functions.exec" and command_text:
            command_text = _only_nested_command(command_text)
        return _shell_result(call.runtime, command_text, home(call)) if command_text else Result.allow()
    return Result.allow()


def _only_nested_command(program: str) -> str:
    """The shell command of a functions.exec PROGRAM that is one literal exec
    call and nothing else, so that it is judged like a direct call; any other
    PROGRAM itself."""
    try:
        commands = nested_exec_commands(program) if literal_exec_wrapper(program) else []
    except ValueError:
        return program
    return commands[0] if len(commands) == 1 else program


def dispatcher_check(call: Call) -> tuple[list[str], str]:
    """check_sensitive_read in pretooluse-bash.sh: (deny reasons, allow context).

    Identical to the Claude Bash branch except that its heredoc denial omits
    the advice paragraph.
    """
    label, detail, context = _check_command(CLAUDE, command(call), home(call))
    if not label:
        return [], context
    if detail == _HEREDOC_DETAIL:
        return [f"BLOCKED: sensitive read: {label} — {detail}."], ""
    return [_deny(CLAUDE, label, detail).reason], ""
