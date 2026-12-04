"""Commands that widen the Time Machine backup, gated on measured SMB stalls (2026-12-04).

A backup that runs longer than the gap between two stalls of its network
destination never finishes, and stalls were once assumed gone rather than
measured before the backup was widened. The history is in the private note
~/repos/notes/mac-hardening/time-machine.md (pointer:
claude/context/time-machine.md).

The launchd job com.stafforini.mac-backup-health measures the stalls hourly
and keeps a gate in ~/.local/state/mac-backup-health/smb-stalls.json (see
~/repos/launchd/bin/mac-backup-health.py, stall_gate). This policy denies,
for both runtimes, commands that make a backup run longer or start over,
unless that gate is open, fresh and readable:

- `tmutil removeexclusion` (puts excluded data back into the backup);
- `tmutil setdestination`, `tmutil inheritbackup`, `tmutil associatedisk`
  (a new or re-pointed destination);
- `defaults write|delete` on the com.apple.TimeMachine domain (its
  exclusion lists and destinations).

A missing, unreadable or stale gate file denies: the gate proves the stalls
are gone, and its absence proves nothing. ALLOW_TM_WIDEN=1 in the command is
the override for one command Pablo approved in chat after seeing the gate's
state; no other source authorizes it.

Commands are judged by what they run, with the op-policy tokenizer the other
shell policies use: `grep tmutil notes.md` or a commit message naming the
verb is not a run. Code handed to a shell (`sh -c`, `eval`, substitutions)
is classified in turn; a command the tokenizer refuses is judged by its
operator-split segments.
"""

from __future__ import annotations

import datetime as dt
import json
import re
from pathlib import Path

from .. import classifiers
from ..core import Call, Result
from ..ere import ere, grep
from ..shell_text import mask_git_commit_messages, mask_heredoc_bodies

GATE_FILE = ".local/state/mac-backup-health/smb-stalls.json"
# The job runs hourly; a gate older than this is not trusted.
MAX_GATE_AGE = dt.timedelta(hours=3)
WIDENING_VERBS = {"removeexclusion", "setdestination", "inheritbackup", "associatedisk"}
_DEFAULTS_WRITES = {"write", "delete", "import", "rename"}
_RELEVANT = re.compile(r"tmutil|com\.apple\.TimeMachine", re.I)
_OVERRIDE = ere("(^|[[:space:]])ALLOW_TM_WIDEN=1([[:space:]]|$)")
_SHELLS = {"sh", "bash", "zsh", "dash", "ksh", "fish"}
_BOUNDARY = re.compile(r"\|\||&&|[;|&\n()`{}]|\$\(")
_WRAPPER_VALUES = {"sudo": {"-u", "-g", "-h", "-p", "-C", "-D", "-R", "-T"}, "env": {"-u", "-S", "-P", "-C"},
                   "nice": {"-n"}, "nohup": set(), "time": set(), "caffeinate": {"-t", "-w"},
                   "timeout": {"-s", "-k"}}


def _gate_state(home: str, now: dt.datetime) -> tuple[bool, str]:
    """(open, description) of the backup gate the stall monitor keeps."""
    path = Path(home) / GATE_FILE
    try:
        record = json.loads(path.read_text())
        gate = record["gate"]
        computed = dt.datetime.fromisoformat(gate["computed_at"])
    except FileNotFoundError:
        return False, f"{path} does not exist, so no stall-free period has been measured"
    except (OSError, ValueError, KeyError, TypeError) as error:
        return False, f"{path} could not be read ({type(error).__name__})"
    age = now - computed
    described = (f"{gate.get('stall_free_days')} of {gate.get('required_days')} stall-free days; "
                 f"last stall {record.get('last_stall')}; computed {gate['computed_at']}")
    if age > MAX_GATE_AGE:
        return False, f"the gate is stale ({described}); com.stafforini.mac-backup-health has not run since"
    return bool(gate.get("open")), described


def _skip_options(words: list, values: set[str]) -> list:
    rest = list(words)
    while rest and rest[0].text.startswith("-") and rest[0].text != "--":
        option = rest.pop(0).text
        if option in values and rest:
            rest.pop(0)
    if rest and rest[0].text == "--":
        rest.pop(0)
    return rest


class _Scan:
    def __init__(self):
        self.tokens = classifiers.load("op-policy")
        self.found: list[str] = []

    def classify(self, source: str, depth: int = 0) -> None:
        if not _RELEVANT.search(source) or depth > 6:
            if depth > 6:
                self.found.append("nested shell code naming tmutil, too deep to classify")
            return
        tokens = self.tokens
        shell = mask_heredoc_bodies(source, "nonshell").replace("\\\n", "")
        try:
            lifted, captures, _ = tokens._lift_substitutions(shell)
            pipelines = tokens._split_simple(list(tokens._tokenize(lifted)))
        except tokens.Deny:
            for segment in _BOUNDARY.split(shell):
                words = [tokens.Word(t, False, False, t) for t in segment.split()]
                self._check(words, depth)
            return
        for capture in captures:
            self.classify(capture.inner, depth + 1)
        for pipeline in pipelines:
            for simple in pipeline:
                self._check(list(simple.words), depth)
                if simple.here_string is not None and simple.words and \
                        tokens._basename(simple.words[0].text) in _SHELLS:
                    self.classify(simple.here_string.text, depth + 1)

    def _unwrapped(self, words: list):
        tokens = self.tokens
        while words:
            stripped = tokens._strip_wrappers(words)
            if len(stripped) != len(words):
                words = stripped
                continue
            base = tokens._basename(words[0].text).lower()
            if base in _WRAPPER_VALUES:
                words = _skip_options(words[1:], _WRAPPER_VALUES[base])
                if base == "env":
                    while words and "=" in words[0].text and not words[0].text.startswith("-"):
                        words = words[1:]
                continue
            return base, words[1:]
        return None

    def _check(self, words: list, depth: int) -> None:
        command = self._unwrapped(words)
        if command is None:
            return
        base, args = command
        texts = [word.text.strip("'\"") for word in args]
        if base in _SHELLS or base == "eval":
            for code in [" ".join(texts), *texts]:
                self.classify(code, depth + 1)
        if base == "tmutil":
            verbs = [text for text in texts if not text.startswith("-")]
            if verbs and verbs[0].lower() in WIDENING_VERBS:
                self.found.append(f"tmutil {verbs[0]}")
        if base == "defaults":
            operands = [text for text in texts if not text.startswith("-")]
            if operands and operands[0] in _DEFAULTS_WRITES and any(
                    re.search(r"com\.apple\.TimeMachine", text, re.I) for text in operands[1:3]):
                self.found.append(f"defaults {operands[0]} on Time Machine's settings")


def widening(command: str) -> list[str]:
    """The widening commands COMMAND runs, by label."""
    if not _RELEVANT.search(command):
        return []
    scan = _Scan()
    scan.classify(mask_git_commit_messages(command))
    return scan.found


def denial(command: str, home: str, now: dt.datetime | None = None) -> str:
    found = widening(command)
    if not found:
        return ""
    if grep(_OVERRIDE, command):
        return ""
    is_open, state = _gate_state(home, now or dt.datetime.now(dt.timezone.utc))
    if is_open:
        return ""
    return f"""BLOCKED: {', '.join(found)} would widen the Time Machine backup while the SMB stall gate is closed.

Gate: {state}.

A backup that runs longer than the gap between stalls never finishes. The
gate opens after 7 stall-free days measured by com.stafforini.mac-backup-health
(~/repos/launchd/bin/mac-backup-health.py). Read the private note
~/repos/notes/mac-hardening/time-machine.md ("Open causes and what they
block") before proposing this again.

Only Pablo can approve an exception, in chat, after you have shown him the
gate's state above; then prefix that one command with ALLOW_TM_WIDEN=1."""


def decide(call: Call) -> Result:
    if not call.is_shell:
        return Result.allow()
    command = call.shell_command()
    if not command:
        return Result.allow()
    reason = denial(command, call.env.get("HOME", str(Path.home())))
    return Result.deny(reason) if reason else Result.allow()
