"""Reminder to read the automation notes when a scheduled job is written.

Four governing notes in claude/context say where a job runs, how it alerts,
how it is triggered and how it is repaired. On 2026-12-05 an agent designed a
watchdog change without reading them, because nothing loaded at that moment
pointed to them. This names them when an Edit/Write (Claude) or
apply_patch/Edit/Write (Codex) call writes a file that defines a scheduled or
always-on job:

- a launchd plist: a `.plist` under a `LaunchAgents` or `agents` directory, or
  one whose content has a Label key and StartInterval, StartCalendarInterval,
  KeepAlive or RunAtLoad;
- a GitHub workflow (`.github/workflows/*.yml|yaml`) with a `schedule:` key
  and a `cron` entry;
- a Cloudflare Worker `wrangler.toml|jsonc|json` with a non-empty `crons`.

Only those file names are looked at, so prose and test fixtures that mention
the same words never fire it. The content judged is the text the call writes
plus, for an edit of an existing file, the file on disk, because an Edit
carries only the changed lines. Crontab files are out of scope.

It never denies and never approves: the result is `Result.advice`, which the
engine renders as additionalContext with no permission decision and drops
when another policy (launchagent, for a plist written into
~/Library/LaunchAgents) denies the call. Labeled exception to the engine's
"a policy crash denies" rule: any error here allows the call without the
reminder, because a reminder must not block an edit. The guard keeps no
per-session state, so the reminder repeats on every such edit.
"""

from __future__ import annotations

import os
import re

from ..codex_payload import command_substitution, jq_text
from ..codex_paths import codex_direct_file_path, codex_patch_text
from ..core import CODEX, HOME, Call, Result

NOTES = str(HOME / "repos/dotfiles/claude/context")

_PLIST_DIR = re.compile(r"(^|/)(LaunchAgents|agents)/")
_PLIST_LABEL = re.compile(r"<key>\s*Label\s*</key>")
_PLIST_SCHEDULE = re.compile(r"<key>\s*(StartInterval|StartCalendarInterval|KeepAlive|RunAtLoad)\s*</key>")
_WORKFLOW = re.compile(r"(^|/)\.github/workflows/[^/]+\.ya?ml$")
_WORKFLOW_SCHEDULE = re.compile(r"^\s*schedule\s*:", re.M)
_WORKFLOW_CRON = re.compile(r"^\s*-\s*cron\s*:\s*\S", re.M)
_WRANGLER = ("wrangler.toml", "wrangler.jsonc", "wrangler.json")
_COMMENT_LINE = re.compile(r"^\s*(#|//).*$", re.M)
_TOML_CRONS = re.compile(r"""^\s*crons\s*=\s*\[\s*["']""", re.M)
_JSON_CRONS = re.compile(r'"crons"\s*:\s*\[\s*"')

_MAX_READ = 1 << 20


def advice(path: str, kind: str) -> str:
    return (f"REMINDER (not a block): {path} defines {kind}. Before changing it, read the governing notes: "
            f"{NOTES}/repair.md (where the job runs and why; see \"Adding or changing a job\"), "
            f"{NOTES}/alerting.md (its alert route), "
            f"{NOTES}/scheduling.md (a second trigger if it must run on time) and "
            f"{NOTES}/hosting.md (hosting, if it is always-on). "
            "Confirm that its repair watchdog covers it, or record a dated opt-out.")


def job_kind(path: str, text: str) -> str:
    """What scheduled job PATH defines given its resulting TEXT, or ""."""
    name = path.rsplit("/", 1)[-1]
    if path.endswith(".plist"):
        if _PLIST_DIR.search(path) or (_PLIST_LABEL.search(text) and _PLIST_SCHEDULE.search(text)):
            return "a launchd job"
        return ""
    if _WORKFLOW.search(path):
        return "a scheduled GitHub workflow" if _WORKFLOW_SCHEDULE.search(text) and _WORKFLOW_CRON.search(text) else ""
    if name in _WRANGLER:
        live = _COMMENT_LINE.sub("", text)
        crons = _TOML_CRONS if name == "wrangler.toml" else _JSON_CRONS
        return "a Cloudflare Worker cron trigger" if crons.search(live) else ""
    return ""


def _candidate(path: str) -> bool:
    return path.endswith(".plist") or bool(_WORKFLOW.search(path)) or path.rsplit("/", 1)[-1] in _WRANGLER


def _on_disk(path: str, cwd: str) -> str:
    """The existing regular file at PATH, or "" (missing, unreadable, too large)."""
    full = os.path.join(cwd, os.path.expanduser(path))
    try:
        if not os.path.isfile(full) or os.path.getsize(full) > _MAX_READ:
            return ""
        with open(full, encoding="utf-8", errors="replace") as handle:
            return handle.read()
    except OSError:
        return ""


def _text(value) -> str:
    return value if isinstance(value, str) else ""


def _patch_files(patch: str) -> list[tuple[str, str, str]]:
    """(source, destination, kept text) per Add/Update section of an apply_patch.

    Kept text is the added and context lines, which are in the resulting file;
    removed lines are not. Delete sections define nothing.
    """
    files: list[list] = []
    current = None
    for line in patch.split("\n"):
        line = line.removesuffix("\r")
        header = next((kind for kind in ("Add", "Update", "Delete") if line.startswith(f"*** {kind} File: ")), None)
        if header:
            path = line[len(f"*** {header} File: "):].strip()
            current = None if header == "Delete" else [path, path, []]
            if current:
                files.append(current)
        elif current and line.startswith("*** Move to: "):
            current[1] = line[len("*** Move to: "):].strip()
        elif current and line[:1] in ("+", " "):
            current[2].append(line[1:])
    return [(source, destination, "\n".join(lines)) for source, destination, lines in files]


def _writes(call: Call) -> list[tuple[str, str]]:
    """(path, resulting text as far as it can be known) for every file the call writes."""
    fields = call.tool_input
    new = "\n".join(_text(fields.get(key)) for key in ("content", "new_string"))
    writes = []
    if call.runtime == CODEX:
        direct = codex_direct_file_path(call.raw)
        if direct:
            writes.append((direct, direct, new))
        writes += _patch_files(codex_patch_text(call.raw))
    else:
        path = command_substitution(jq_text(fields.get("file_path")))
        if path:
            writes.append((path, path, new))
    return [(destination, text + "\n" + _on_disk(source, call.cwd))
            for source, destination, text in writes if _candidate(destination)]


def decide(call: Call) -> Result:
    try:
        notes = []
        for path, text in _writes(call):
            kind = job_kind(path, text)
            if kind and path not in [seen for seen, _ in notes]:
                notes.append((path, advice(path, kind)))
        return Result(advice="\n\n".join(note for _, note in notes))
    except Exception:  # noqa: BLE001 - labeled in the module docstring: a reminder never blocks
        return Result.allow()
