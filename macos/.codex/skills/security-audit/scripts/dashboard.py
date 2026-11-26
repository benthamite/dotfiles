#!/usr/bin/env python3
"""Local dashboard for the security-audit skill.

    dashboard.py serve [--no-open] [--session-pid PID]
    dashboard.py wait [--timeout SECONDS]
    dashboard.py scan-local [--domain DOMAIN]
    dashboard.py set ROW --state STATE --basis BASIS [--note TEXT] [--item TEXT]
    dashboard.py checked ROW --result ok|not-checked [--reason TEXT]
    dashboard.py progress ROW --status STATUS [--detail TEXT]
    dashboard.py flag ROW --note TEXT
    dashboard.py connector ID --status connected|missing [--detail TEXT]
    dashboard.py probe-connectors
    dashboard.py check-profile [--against OLD]
    dashboard.py setup-status
    dashboard.py discover
    dashboard.py init --profile PATH
    dashboard.py add-connector KIND ID [--label TEXT] [--steps TEXT] [--device ID[:LABEL]]
                                 [--manager NAME]
    dashboard.py stop

The page lists every recommendation in `references/catalog.json` with the
state the private profile records for it. It is served on 127.0.0.1 only,
rendered from the profile on each request and never written to disk. Its
buttons queue events that the running agent session collects with `wait`;
the agent, not this script, makes every scan read (beyond `scan-local`) and
every change. Events carry row IDs and fixed action names only, never text.

Configuration is `~/.config/security-audit/config.json` (or the file named
by SECURITY_AUDIT_CONFIG):

    {"profile": "/path/to/security-profile.md",
     "connectors": [{"id": "phone-adb", "kind": "adb", "label": "Phone",
                     "probe": ["adb", "-s", "SERIAL", "get-state"],
                     "steps": "How to connect it."}],
     "devices": [{"id": "phone", "label": "Phone", "connector": "phone-adb"}],
     "browser_open": ["open", "{url}"]}

A first run has neither file. `setup-status` (which needs no configuration)
lists each kind of access, what it lets the agent read and how many
recommendations need it; `discover` (also without configuration) proposes
what this owner has, from installed apps and from what advertises itself on
the local network, reading nothing that needs a sign-in; `init` writes the configuration and a profile with
every catalog row unknown; `add-connector` records each access the owner
agrees to give. None of them overwrites an existing file or entry.

Standard library only.
"""

from __future__ import annotations

import argparse
import datetime
import fcntl
import hashlib
import hmac
import json
import os
import re
import secrets
import shutil
import stat
import subprocess
import sys
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

SKILL_DIR = Path(__file__).resolve().parent.parent
STATES = ("in place", "partly", "not in place", "accepted", "deferred", "n/a", "unknown")
BASES = ("seen", "told", "inferred", "")
DOMAINS = ("accounts", "machine", "secrets", "supply-chain", "agents", "habits")
CONNECTOR_KINDS = ("password-manager", "browser", "adb", "web", "ssh")
FIXES = ("agent", "prepared", "manual", "manual-only", "none")
ACTIONS = ("scan", "apply", "told-done", "ask", "recheck-connectors")
PROGRESS = ("running", "done", "failed", "skipped", "needs-you")
ROW_ID = re.compile(r"^[a-z0-9.-]+(:[a-z0-9-]+)?$")
MAX_BODY = 64 * 1024
MAX_LIFETIME = 12 * 3600
LISTEN_WINDOW = 4.0


class DashboardError(Exception):
    """A problem to report in one line, without a traceback."""


# ---------------------------------------------------------------- locations


def config_path() -> Path:
    override = os.environ.get("SECURITY_AUDIT_CONFIG")
    return Path(override) if override else Path.home() / ".config/security-audit/config.json"


def load_config() -> dict:
    path = config_path()
    if not path.is_file():
        raise DashboardError(
            f"no configuration at {path}: this is a first run. Follow \"First run\" in "
            "SKILL.md: `setup-status`, ask the owner, then `init --profile PATH` and `add-connector`"
        )
    try:
        config = json.loads(path.read_text())
    except ValueError as error:
        raise DashboardError(f"{path} is not valid JSON: {error}") from None
    if not isinstance(config, dict) or not isinstance(config.get("profile"), str):
        raise DashboardError(f"{path} must be an object with a string `profile`")
    config.setdefault("connectors", [])
    config.setdefault("devices", [])
    config.setdefault("browser_open", ["open", "{url}"])
    connector_ids = set()
    for connector in config["connectors"]:
        if connector.get("kind") not in CONNECTOR_KINDS or not connector.get("id"):
            raise DashboardError(f"{path}: each connector needs an id and a kind in {CONNECTOR_KINDS}")
        connector_ids.add(connector["id"])
    for device in config["devices"]:
        if not re.fullmatch(r"[a-z0-9-]+", str(device.get("id", ""))):
            raise DashboardError(f"{path}: each device needs an id matching [a-z0-9-]+")
        if device.get("connector") not in connector_ids:
            raise DashboardError(f"{path}: device {device['id']} names an unknown connector")
    return config


def profile_path(config: dict) -> Path:
    return Path(os.path.expanduser(config["profile"]))


def catalog_path() -> Path:
    override = os.environ.get("SECURITY_AUDIT_CATALOG")
    return Path(override) if override else SKILL_DIR / "references" / "catalog.json"


def load_catalog() -> dict:
    """Return the catalog as {id: item}, in file order."""
    try:
        data = json.loads(catalog_path().read_text())
    except (OSError, ValueError) as error:
        raise DashboardError(f"cannot read the catalog: {error}") from None
    return {item["id"]: item for item in data["items"]}


def load_connector_kinds() -> dict:
    """Return {kind: {label, unlocks, ask, steps}} from the catalog, in CONNECTOR_KINDS order."""
    try:
        data = json.loads(catalog_path().read_text())
    except (OSError, ValueError) as error:
        raise DashboardError(f"cannot read the catalog: {error}") from None
    described = data.get("connector_kinds", {})
    return {kind: {"label": kind, "unlocks": "", "ask": "", "steps": "", **described.get(kind, {})}
            for kind in CONNECTOR_KINDS}


def run_dir() -> Path:
    override = os.environ.get("SECURITY_AUDIT_RUN_DIR")
    path = Path(override) if override else Path.home() / "Library/Caches/security-audit/run"
    path.mkdir(parents=True, exist_ok=True)
    os.chmod(path, 0o700)
    return path


# ------------------------------------------------------------------ profile

_CELL_SPLIT = re.compile(r"(?<!\\)\|")


def split_row(line: str) -> list[str]:
    body = line.strip()
    if body.startswith("|"):
        body = body[1:]
    if body.endswith("|") and not body.endswith("\\|"):
        body = body[:-1]
    return [cell.strip() for cell in _CELL_SPLIT.split(body)]


def join_row(cells: list[str]) -> str:
    return "| " + " | ".join(cells) + " |"


class Row:
    def __init__(self, line_no: int, cells: list[str], columns: dict[str, int], section: str):
        self.line_no = line_no
        self.cells = cells
        self.columns = columns
        self.section = section

    def get(self, name: str) -> str:
        index = self.columns.get(name)
        return self.cells[index] if index is not None and index < len(self.cells) else ""

    @property
    def id(self) -> str:
        return self.get("id")

    @property
    def catalog_id(self) -> str:
        return self.id.split(":", 1)[0]

    @property
    def instance(self) -> str:
        return self.id.split(":", 1)[1] if ":" in self.id else ""


class Profile:
    """The Markdown profile: its lines and the rows of its state tables."""

    def __init__(self, path: Path):
        self.path = path
        try:
            self.text = path.read_text()
        except OSError as error:
            raise DashboardError(
                f"cannot read the profile {path}: {error}. "
                "On a first run, create it with `init --profile PATH`") from None
        self.lines = self.text.split("\n")
        self.rows: list[Row] = []
        self.unparsed: list[dict] = []
        self._parse()

    def _parse(self) -> None:
        section = ""
        index = 0
        while index < len(self.lines):
            line = self.lines[index]
            if line.startswith("#"):
                section = line.lstrip("#").strip()
            is_header = (
                line.startswith("|")
                and index + 1 < len(self.lines)
                and re.match(r"^\|\s*:?-{3,}", self.lines[index + 1])
            )
            if not is_header:
                index += 1
                continue
            names = [cell.lower() for cell in split_row(line)]
            columns = {name: position for position, name in enumerate(names)}
            index += 2
            while index < len(self.lines) and self.lines[index].startswith("|"):
                if "state" in columns:
                    cells = split_row(self.lines[index])
                    if len(cells) != len(names):
                        self.unparsed.append({"line": index + 1, "section": section})
                    else:
                        self.rows.append(Row(index, cells, columns, section))
                index += 1

    def by_id(self) -> dict[str, Row]:
        return {row.id: row for row in self.rows if row.id}

    def write(self) -> None:
        temporary = self.path.with_name(self.path.name + ".tmp")
        temporary.write_text("\n".join(self.lines))
        os.replace(temporary, self.path)


def clean_cell(text: str) -> str:
    if "\n" in text or "\r" in text:
        raise DashboardError("a table cell cannot contain a line break")
    return _CELL_SPLIT.sub(r"\\|", text.strip())


def set_row(profile: Profile, catalog: dict, row_id: str, state: str, basis: str,
            note: str | None, item: str | None, today: str | None = None) -> str:
    """Rewrite one row, or add it when ITEM is given and the row is new."""
    if not ROW_ID.match(row_id):
        raise DashboardError(f"bad row ID: {row_id}")
    if state not in STATES:
        raise DashboardError(f"state must be one of {STATES}")
    if basis not in BASES:
        raise DashboardError(f"basis must be one of {BASES[:-1]}")
    catalog_id = row_id.split(":", 1)[0]
    if catalog_id not in catalog:
        raise DashboardError(f"{catalog_id} is not in the catalog")
    today = today or datetime.date.today().isoformat()
    rows = profile.by_id()
    if row_id in rows:
        row = rows[row_id]
        cells = list(row.cells)
        values = {"state": state, "as of": today, "basis": basis}
        if note is not None:
            values["note"] = clean_cell(note)
        for name, value in values.items():
            if name in row.columns:
                cells[row.columns[name]] = value
        profile.lines[row.line_no] = join_row(cells)
        profile.write()
        return "updated"
    if item is None:
        raise DashboardError(f"no row {row_id} in the profile; pass --item to add it")
    anchor = None
    for row in profile.rows:
        if row.catalog_id == catalog_id:
            anchor = row
    if anchor is None:
        domain = catalog[catalog_id]["domain"]
        for row in profile.rows:
            if row.catalog_id in catalog and catalog[row.catalog_id]["domain"] == domain:
                anchor = row
    if anchor is None:
        raise DashboardError(f"no table holds rows of this domain; add {row_id} by hand")
    end = anchor.line_no
    while end + 1 < len(profile.lines) and profile.lines[end + 1].startswith("|"):
        end += 1
    insert_at = anchor.line_no if anchor.catalog_id == catalog_id else end
    cells = [""] * len(anchor.cells)
    values = {"id": row_id, "item": clean_cell(item), "state": state, "as of": today,
              "basis": basis, "note": clean_cell(note or "")}
    for name, value in values.items():
        if name in anchor.columns:
            cells[anchor.columns[name]] = value
    profile.lines.insert(insert_at + 1, join_row(cells))
    profile.write()
    return "added"


def check_profile(profile: Profile, catalog: dict, config: dict, against: Path | None) -> dict:
    devices = {device["id"] for device in config.get("devices", [])}
    seen: dict[str, int] = {}
    report: dict = {"rows_without_id": [], "unknown_ids": [], "duplicate_ids": [],
                    "bad_device_instances": [], "missing_items": [], "bad_states": [],
                    "unparsed": profile.unparsed}
    for row in profile.rows:
        if not row.id:
            report["rows_without_id"].append(row.get("item"))
            continue
        seen[row.id] = seen.get(row.id, 0) + 1
        if not ROW_ID.match(row.id) or row.catalog_id not in catalog:
            report["unknown_ids"].append(row.id)
            continue
        if row.get("state") not in STATES:
            report["bad_states"].append(row.id)
        if catalog[row.catalog_id].get("per") == "device" and row.instance and row.instance not in devices:
            report["bad_device_instances"].append(row.id)
    report["duplicate_ids"] = sorted(row_id for row_id, count in seen.items() if count > 1)
    present = {row.catalog_id for row in profile.rows if row.id}
    report["missing_items"] = [item for item in catalog if item not in present]
    if against is not None:
        old = Profile(against)
        new_rows = set()
        for row in profile.rows:
            new_rows.add(tuple(cell for name, cell in zip(_names(row), row.cells) if name != "id"))
        lost = []
        for row in old.rows:
            key = tuple(cell for name, cell in zip(_names(row), row.cells) if name != "id")
            if key not in new_rows:
                lost.append(row.get("item"))
        report["against"] = {"rows_changed_or_lost": lost}
    problems = [key for key, value in report.items()
                if key != "against" and value]
    if report.get("against", {}).get("rows_changed_or_lost"):
        problems.append("against")
    report["ok"] = not problems
    return report


def _names(row: Row) -> list[str]:
    ordered = sorted(row.columns.items(), key=lambda pair: pair[1])
    return [name for name, _ in ordered]


# ---------------------------------------------------------------- run state


class RunState:
    """Connector status, progress, scan coverage and flags for this run."""

    def __init__(self, directory: Path):
        self.directory = directory
        self.path = directory / "state.json"
        self.lock = directory / "state.lock"

    def read(self) -> dict:
        try:
            return json.loads(self.path.read_text())
        except (OSError, ValueError):
            return {}

    def update(self, section: str, key: str, value) -> None:
        with open(self.lock, "w") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            state = self.read()
            if key is None:
                state[section] = value
            else:
                state.setdefault(section, {})[key] = value
            temporary = self.path.with_name("state.json.tmp")
            temporary.write_text(json.dumps(state))
            os.chmod(temporary, 0o600)
            os.replace(temporary, self.path)


def server_info(directory: Path) -> dict | None:
    try:
        info = json.loads((directory / "server.json").read_text())
    except (OSError, ValueError):
        return None
    try:
        os.kill(info["pid"], 0)
    except (OSError, KeyError):
        return None
    return info


# --------------------------------------------------------------- page state


def page_state(state: str, fix: str) -> str:
    if state == "in place":
        return "done"
    if state in ("partly", "not in place"):
        return "needs-you" if fix in ("manual", "manual-only") else "todo"
    if state in ("accepted", "deferred"):
        return "decided"
    if state == "n/a":
        return "na"
    return "unknown"


def connectors_for(row: Row, item: dict, config: dict) -> list[dict]:
    """The configured connectors this row's read needs."""
    connectors = config.get("connectors", [])
    if item.get("per") == "device" and row.instance:
        for device in config.get("devices", []):
            if device["id"] == row.instance:
                return [c for c in connectors if c["id"] == device["connector"]]
    kinds = item.get("requires", [])
    return [c for c in connectors if c["kind"] in kinds]


def build_state(config: dict, directory: Path) -> dict:
    catalog = load_catalog()
    profile = Profile(profile_path(config))
    run = RunState(directory).read()
    connector_status = run.get("connectors", {})
    kinds = load_connector_kinds()
    configured_kinds = {connector["kind"] for connector in config.get("connectors", [])}
    bound_devices = {device["id"] for device in config.get("devices", [])}
    not_set_up: dict[str, int] = {}
    rows = []
    for row in profile.rows:
        item = catalog.get(row.catalog_id) if row.id else None
        entry = {
            "id": row.id, "item": row.get("item"), "state": row.get("state"),
            "asof": row.get("as of"), "basis": row.get("basis"), "note": row.get("note").replace("\\|", "|"),
            "section": row.section,
        }
        if item is None:
            entry.update({"domain": "other", "group": row.section, "title": row.get("item"),
                          "page": page_state(row.get("state"), "none"), "fix": "none",
                          "read": "", "kind": "", "why": "", "waiting": []})
        else:
            needed = connectors_for(row, item, config)
            entry.update({
                "domain": item["domain"], "group": item["group"], "title": item["title"],
                "why": item["why"], "kind": item["kind"], "fix": item["fix"],
                "read": item["read"], "checklist": item.get("checklist", []),
                "page": page_state(row.get("state"), item["fix"]),
                "waiting": [c.get("label", c["id"]) for c in needed
                            if connector_status.get(c["id"], {}).get("status") != "connected"],
            })
            if not (item.get("per") == "device" and row.instance in bound_devices):
                for kind in item.get("requires", []):
                    if kind not in configured_kinds:
                        not_set_up[kind] = not_set_up.get(kind, 0) + 1
                        entry["waiting"].append(kinds[kind]["label"] + " (not set up)")
        for section in ("progress", "checked", "flags"):
            if row.id and row.id in run.get(section, {}):
                entry[section] = run[section][row.id]
        rows.append(entry)
    connectors = []
    for connector in config.get("connectors", []):
        status = connector_status.get(connector["id"], {})
        connectors.append({
            "id": connector["id"], "kind": connector["kind"],
            "label": connector.get("label", connector["id"]),
            "steps": connector.get("steps") or kinds[connector["kind"]]["steps"],
            "status": status.get("status", "unknown"), "detail": status.get("detail", ""),
            "waiting": sum(1 for r in rows if connector.get("label", connector["id"]) in r["waiting"]),
        })
    try:
        listening = time.time() - (directory / "listening").stat().st_mtime < LISTEN_WINDOW
    except OSError:
        listening = False
    queued = len(list((directory / "events").glob("*.json"))) if (directory / "events").is_dir() else 0
    unconfigured = [{"kind": kind, "label": kinds[kind]["label"], "unlocks": kinds[kind]["unlocks"],
                     "steps": kinds[kind]["steps"], "waiting": not_set_up[kind]}
                    for kind in CONNECTOR_KINDS if kind in not_set_up]
    payload = {"rows": rows, "connectors": connectors, "unconfigured": unconfigured,
               "unparsed": profile.unparsed,
               "listening": listening, "busy": run.get("busy"), "queued": queued,
               "domains": list(DOMAINS) + ["other"]}
    payload["version"] = hashlib.sha256(json.dumps(payload, sort_keys=True).encode()).hexdigest()[:16]
    return payload


def validate_event(body: dict, config: dict) -> dict:
    """Return the event to queue, or raise ValueError naming the problem."""
    if not isinstance(body, dict) or body.get("action") not in ACTIONS:
        raise ValueError("unknown action")
    action = body["action"]
    if action == "recheck-connectors":
        return {"action": action}
    if action in ("scan", "ask"):
        domain = body.get("domain")
        if domain not in DOMAINS + ("all",):
            raise ValueError("unknown domain")
        return {"action": action, "domain": domain}
    catalog = load_catalog()
    rows = Profile(profile_path(config)).by_id()

    def known(row_ids) -> list[str]:
        if not isinstance(row_ids, list) or len(row_ids) > 500:
            raise ValueError("rows must be a list")
        for row_id in row_ids:
            if not isinstance(row_id, str) or row_id not in rows or rows[row_id].catalog_id not in catalog:
                raise ValueError("unknown row")
        return row_ids

    if action == "told-done":
        row_ids = known(body.get("rows"))
        if len(row_ids) != 1:
            raise ValueError("told-done takes one row")
        return {"action": action, "rows": row_ids}
    change = known(body.get("rows", []))
    steps = known(body.get("manual", []))
    if not change and not steps:
        raise ValueError("nothing selected")
    for row_id in change:
        fix = catalog[rows[row_id].catalog_id]["fix"]
        if fix not in ("agent", "prepared"):
            raise ValueError("a selected row is not one the agent may change")
        if rows[row_id].get("state") == "in place":
            raise ValueError("a selected row is already done")
    for row_id in steps:
        if catalog[rows[row_id].catalog_id]["fix"] not in ("manual", "manual-only"):
            raise ValueError("a row listed for steps is not a manual one")
    return {"action": action, "rows": change, "manual": steps}


def enqueue(directory: Path, event: dict) -> None:
    events = directory / "events"
    events.mkdir(exist_ok=True)
    os.chmod(events, 0o700)
    name = f"{time.time_ns():020d}-{secrets.token_hex(4)}.json"
    temporary = events / (name + ".tmp")
    temporary.write_text(json.dumps(event))
    os.chmod(temporary, 0o600)
    os.replace(temporary, events / name)


# ------------------------------------------------------------------- server

PAGE = r"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Security dashboard</title>
<style nonce="__NONCE__">
:root{--bg:#f6f5f1;--card:#fff;--ink:#1d1d1b;--mute:#6b6a66;--line:#dddbd3;--done:#2e7d4f;--todo:#b4541a;--you:#8a5a00;--unk:#55617a;--dec:#6b6a66;--accent:#1f4fbf;--warn:#a12a2a}
@media (prefers-color-scheme:dark){:root{--bg:#161614;--card:#20201d;--ink:#eceae4;--mute:#a09e97;--line:#383733;--done:#6cc491;--todo:#f09a5e;--you:#e2b34c;--unk:#9fb0d0;--dec:#a09e97;--accent:#8fb0ff;--warn:#ff8f8f}}
*{box-sizing:border-box}
body{margin:0;background:var(--bg);color:var(--ink);font:15px/1.45 -apple-system,BlinkMacSystemFont,"Segoe UI",sans-serif}
main{max-width:980px;margin:0 auto;padding:16px 16px 120px}
h1{font-size:22px;margin:8px 0 2px}h2{font-size:18px;margin:28px 0 6px;display:flex;gap:10px;align-items:center;flex-wrap:wrap}
h3{font-size:13px;text-transform:uppercase;letter-spacing:.05em;color:var(--mute);margin:16px 0 6px}
.sub{color:var(--mute);margin:0 0 12px}
.card{background:var(--card);border:1px solid var(--line);border-radius:10px;padding:12px 14px;margin:8px 0}
.chips{display:flex;flex-wrap:wrap;gap:6px;margin:10px 0}
button{font:inherit;color:var(--ink);background:var(--card);border:1px solid var(--line);border-radius:8px;padding:5px 11px;cursor:pointer}
button:disabled{opacity:.45;cursor:default}
button.primary{background:var(--accent);border-color:var(--accent);color:var(--bg);font-weight:600}
button.on{border-color:var(--accent);color:var(--accent);font-weight:600}
.row{display:grid;grid-template-columns:26px 1fr;gap:4px 8px;padding:10px 0;border-top:1px solid var(--line)}
.row:first-child{border-top:0}
.row .t{font-weight:600}.row .w,.row .n,.row .m{color:var(--mute);font-size:13.5px}
.row .n{color:var(--ink)}
.tag{display:inline-block;font-size:12px;border-radius:999px;padding:1px 8px;border:1px solid currentColor;margin-right:6px;white-space:nowrap}
.done{color:var(--done)}.todo{color:var(--todo)}.needs-you{color:var(--you)}.unknown{color:var(--unk)}.decided,.na{color:var(--dec)}
.warn{color:var(--warn)}
.bar{position:fixed;left:0;right:0;bottom:0;background:var(--card);border-top:1px solid var(--line);padding:10px 16px;display:flex;gap:12px;align-items:center;justify-content:center;flex-wrap:wrap}
.status{font-size:13.5px;color:var(--mute)}
input[type=checkbox]{width:17px;height:17px;margin-top:3px}
.steps{white-space:pre-wrap;background:var(--bg);border-radius:8px;padding:8px 10px;margin-top:4px;font-size:13.5px}
.conn{display:flex;justify-content:space-between;gap:10px;flex-wrap:wrap;padding:8px 0;border-top:1px solid var(--line)}
.conn:first-child{border-top:0}
</style></head><body><main>
<h1>Security dashboard</h1>
<p class="sub" id="summary">Loading…</p>
<div class="chips" id="filters"></div>
<div id="unparsed"></div>
<h2>Setup <button id="recheck">Recheck</button></h2>
<div class="card" id="connectors"></div>
<div id="domains"></div>
</main>
<div class="bar"><span class="status" id="agent"></span>
<button class="primary" id="apply" disabled>Apply</button></div>
<script nonce="__NONCE__">
"use strict";
const LABEL={done:"Done",todo:"To do",["needs-you"]:"Needs you",unknown:"Unknown",decided:"Decided",na:"Not applicable"};
const FIX={agent:"I can do this",prepared:"I prepare, you run",manual:"Only you can do this",["manual-only"]:"Only you can do this"};
const DOMAIN={accounts:"Accounts",machine:"This Mac and the home network",secrets:"Secrets",["supply-chain"]:"Supply chain",agents:"AI agents",habits:"Practices",other:"Other"};
let data=null,version="",filter="all";const ticked=new Set();
const el=(tag,cls,text)=>{const e=document.createElement(tag);if(cls)e.className=cls;if(text!=null)e.textContent=text;return e;};
async function post(body){
  const r=await fetch("/api/event",{method:"POST",headers:{"Content-Type":"application/json"},body:JSON.stringify(body)});
  if(!r.ok){const t=await r.text();document.getElementById("agent").textContent="Refused: "+t;}
  load();
}
function canAct(){return data&&(data.listening||data.busy);}
function selectable(r){
  if(!r.id||r.domain==="other")return false;
  if(r.page==="done"||r.page==="na")return false;
  return ["agent","prepared","manual","manual-only"].includes(r.fix);
}
function render(){
  const rows=data.rows,counts={};
  for(const r of rows)counts[r.page]=(counts[r.page]||0)+1;
  document.getElementById("summary").textContent=rows.length+" recommendations: "+
    ["done","todo","needs-you","unknown","decided","na"].filter(k=>counts[k]).map(k=>counts[k]+" "+LABEL[k].toLowerCase()).join(", ")+".";
  const filters=document.getElementById("filters");filters.replaceChildren();
  for(const key of ["all","todo","needs-you","unknown","done","decided","na"]){
    const b=el("button",filter===key?"on":"",key==="all"?"All":LABEL[key]+" "+(counts[key]||0));
    b.onclick=()=>{filter=key;render();};filters.append(b);
  }
  const unparsed=document.getElementById("unparsed");unparsed.replaceChildren();
  for(const u of data.unparsed)unparsed.append(el("p","warn","Profile line "+u.line+" ("+u.section+") could not be read as a table row."));
  const cs=document.getElementById("connectors");cs.replaceChildren();
  if(!data.connectors.length&&!data.unconfigured.length)cs.append(el("div","status","No recommendation needs access beyond this computer."));
  if(data.unconfigured.length)cs.append(el("div","status","The agent can read and change more when you give it access. Tell it in the conversation which of these you can set up."));
  for(const u of data.unconfigured){
    const line=el("div","conn"),left=el("div");
    left.append(el("div","t",u.label));
    left.append(el("span","tag todo","Not set up"));
    left.append(el("span","status",u.waiting+(u.waiting===1?" recommendation cannot":" recommendations cannot")+" be read without it"));
    if(u.unlocks)left.append(el("div","m",u.unlocks));
    if(u.steps)left.append(el("div","steps",u.steps));
    line.append(left);cs.append(line);
  }
  for(const c of data.connectors){
    const line=el("div","conn"),left=el("div");
    left.append(el("div","t",c.label));
    const st=c.status==="connected"?"done":(c.status==="missing"?"todo":"unknown");
    const tag=el("span","tag "+st,c.status==="connected"?"Connected":(c.status==="missing"?"Not connected":"Not checked yet"));
    left.append(tag);
    if(c.waiting)left.append(el("span","status",c.waiting+(c.waiting===1?" recommendation waits":" recommendations wait")+" on it"));
    if(c.detail)left.append(el("div","m",c.detail));
    if(c.status!=="connected"&&c.steps)left.append(el("div","steps",c.steps));
    line.append(left);cs.append(line);
  }
  const root=document.getElementById("domains");root.replaceChildren();
  for(const d of data.domains){
    const mine=rows.filter(r=>r.domain===d);if(!mine.length)continue;
    const h=el("h2",null,DOMAIN[d]||d);
    if(d!=="other"){
      const scan=el("button",null,"Scan");scan.disabled=!canAct();scan.onclick=()=>post({action:"scan",domain:d});h.append(scan);
      const asks=mine.filter(r=>r.read==="ask"&&r.page==="unknown").length;
      if(asks){const ask=el("button",null,"Ask me these ("+asks+")");ask.disabled=!canAct();ask.onclick=()=>post({action:"ask",domain:d});h.append(ask);}
    }
    root.append(h);
    const shown=mine.filter(r=>filter==="all"||r.page===filter);
    if(!shown.length){root.append(el("p","status","Nothing in this view."));continue;}
    let group=null,card=null;
    for(const r of shown){
      if(r.group!==group){group=r.group;root.append(el("h3",null,group));card=el("div","card");root.append(card);}
      card.append(renderRow(r));
    }
  }
  const change=[...ticked].filter(id=>{const r=rows.find(x=>x.id===id);return r&&["agent","prepared"].includes(r.fix);}).length;
  const manual=ticked.size-change;
  const apply=document.getElementById("apply");
  apply.textContent=ticked.size?("Apply "+change+" change"+(change===1?"":"s")+(manual?" and get steps for "+manual:"")):"Apply";
  apply.disabled=!ticked.size||!canAct();
  const agent=document.getElementById("agent");
  agent.textContent=data.busy?("The agent is working on: "+data.busy.action+(data.queued?" ("+data.queued+" queued)":"")):
    (data.listening?"The agent is listening.":"The agent session is not listening. Ask it to continue the dashboard run.");
}
function renderRow(r){
  const row=el("div","row"),left=el("div"),right=el("div");
  if(selectable(r)){
    const box=el("input");box.type="checkbox";box.checked=ticked.has(r.id);
    box.title=r.page==="decided"?"Reopen":"Select";
    box.onchange=()=>{box.checked?ticked.add(r.id):ticked.delete(r.id);render();};left.append(box);
  }
  const head=el("div");
  head.append(el("span","tag "+r.page,LABEL[r.page]));
  if(FIX[r.fix]&&r.page!=="done"&&r.page!=="na")head.append(el("span","tag",FIX[r.fix]));
  if(r.kind==="hardening")head.append(el("span","tag","Optional"));
  if(r.page==="decided")head.append(el("span","status",r.state+(r.asof?" on "+r.asof:"")+". Tick to reopen."));
  right.append(head);
  right.append(el("div","t",r.title));
  if(r.item&&r.item!==r.title)right.append(el("div","m",r.item));
  if(r.why)right.append(el("div","w",r.why));
  if(r.note)right.append(el("div","n",r.note));
  const meta=[];if(r.asof)meta.push("as of "+r.asof);if(r.basis)meta.push(r.basis);if(r.id)meta.push(r.id);
  if(meta.length)right.append(el("div","m",meta.join(" · ")));
  if(r.waiting&&r.waiting.length)right.append(el("div","m","Waits on: "+r.waiting.join(", ")));
  if(r.read==="ask"&&r.page==="unknown")right.append(el("div","m","Answered in the conversation."));
  if(r.checked&&r.checked.result==="not-checked")right.append(el("div","warn","Not verified this run: "+(r.checked.reason||"no reason given")));
  if(r.checked&&r.checked.result==="ok")right.append(el("div","m done","Verified this run."));
  if(r.flags)right.append(el("div","warn","Open again: "+r.flags.note));
  if(r.progress){
    right.append(el("div",r.progress.status==="failed"?"warn":"m","Progress: "+r.progress.status));
    if(r.progress.detail)right.append(el("div","steps",r.progress.detail));
  }
  if(r.page==="needs-you"||(r.page==="unknown"&&["manual","manual-only"].includes(r.fix))){
    const b=el("button",null,"I've done this");b.disabled=!canAct();
    b.onclick=()=>post({action:"told-done",rows:[r.id]});right.append(b);
  }
  row.append(left,right);return row;
}
document.getElementById("apply").onclick=()=>{
  const rows=[],manual=[];
  for(const id of ticked){const r=data.rows.find(x=>x.id===id);if(!r)continue;(["agent","prepared"].includes(r.fix)?rows:manual).push(id);}
  ticked.clear();post({action:"apply",rows,manual});
};
document.getElementById("recheck").onclick=()=>post({action:"recheck-connectors"});
async function load(){
  try{
    const r=await fetch("/api/state",{cache:"no-store"});
    if(!r.ok)throw new Error(r.status);
    const next=await r.json();
    if(next.version!==version){version=next.version;data=next;
      for(const id of [...ticked]){const row=data.rows.find(x=>x.id===id);if(!row||!selectable(row))ticked.delete(id);}
      render();}
  }catch(e){document.getElementById("agent").textContent="The dashboard server is not answering.";}
}
load();setInterval(load,3000);
</script></body></html>
"""


def make_handler(config: dict, directory: Path, port_box: list, cookie_secret: str, url_token: str):
    class Handler(BaseHTTPRequestHandler):
        server_version = "security-audit-dashboard"

        def log_message(self, *_args) -> None:
            return

        def _send(self, status: int, body: bytes, content_type: str, extra: dict | None = None) -> None:
            self.send_response(status)
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(body)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("X-Content-Type-Options", "nosniff")
            self.send_header("Referrer-Policy", "no-referrer")
            for name, value in (extra or {}).items():
                self.send_header(name, value)
            self.end_headers()
            self.wfile.write(body)

        def _text(self, status: int, message: str) -> None:
            self._send(status, message.encode(), "text/plain; charset=utf-8")

        def _host_ok(self) -> bool:
            return self.headers.get("Host") == f"127.0.0.1:{port_box[0]}"

        def _cookie_ok(self) -> bool:
            for part in self.headers.get("Cookie", "").split(";"):
                name, _, value = part.strip().partition("=")
                if name == "sa" and hmac.compare_digest(value, cookie_secret):
                    return True
            return False

        def do_GET(self) -> None:  # noqa: N802
            if not self._host_ok():
                return self._text(403, "forbidden")
            path, _, query = self.path.partition("?")
            if path == "/" and query.startswith("t="):
                if not hmac.compare_digest(query[2:], url_token):
                    return self._text(403, "forbidden")
                return self._send(303, b"", "text/plain", {
                    "Location": "/",
                    "Set-Cookie": f"sa={cookie_secret}; HttpOnly; SameSite=Strict; Path=/",
                })
            if not self._cookie_ok():
                return self._text(403, "forbidden")
            if path == "/":
                nonce = secrets.token_urlsafe(16)
                policy = (f"default-src 'none'; script-src 'nonce-{nonce}'; style-src 'nonce-{nonce}'; "
                          "connect-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'")
                body = PAGE.replace("__NONCE__", nonce).encode()
                return self._send(200, body, "text/html; charset=utf-8", {"Content-Security-Policy": policy})
            if path == "/api/state":
                try:
                    payload = build_state(config, directory)
                except DashboardError as error:
                    return self._text(500, str(error))
                return self._send(200, json.dumps(payload).encode(), "application/json")
            return self._text(404, "not found")

        def do_POST(self) -> None:  # noqa: N802
            if not self._host_ok() or not self._cookie_ok():
                return self._text(403, "forbidden")
            if self.headers.get("Origin") != f"http://127.0.0.1:{port_box[0]}":
                return self._text(403, "forbidden")
            if self.path != "/api/event":
                return self._text(404, "not found")
            if self.headers.get("Content-Type", "").split(";")[0].strip() != "application/json":
                return self._text(415, "json only")
            try:
                length = int(self.headers.get("Content-Length", ""))
            except ValueError:
                return self._text(411, "length required")
            if length < 0 or length > MAX_BODY:
                return self._text(413, "too large")
            try:
                event = validate_event(json.loads(self.rfile.read(length)), config)
            except (ValueError, DashboardError) as error:
                return self._text(400, str(error))
            enqueue(directory, event)
            return self._send(200, b"{}", "application/json")

    return Handler


def start_server(config: dict, directory: Path, port: int = 0):
    """Start the server; return (server, url). The caller runs serve_forever."""
    cookie_secret = secrets.token_urlsafe(32)
    url_token = secrets.token_urlsafe(32)
    port_box = [0]
    server = ThreadingHTTPServer(("127.0.0.1", port),
                                 make_handler(config, directory, port_box, cookie_secret, url_token))
    server.daemon_threads = True
    port_box[0] = server.server_address[1]
    return server, f"http://127.0.0.1:{port_box[0]}/?t={url_token}"


def command_serve(args) -> int:
    config = load_config()
    load_catalog()
    Profile(profile_path(config))
    directory = run_dir()
    if server_info(directory):
        raise DashboardError("a dashboard server is already running; run `stop` first")
    for leftover in ("state.json", "stop", "listening"):
        (directory / leftover).unlink(missing_ok=True)
    shutil.rmtree(directory / "events", ignore_errors=True)
    server, url = start_server(config, directory)
    info = directory / "server.json"
    info.write_text(json.dumps({"pid": os.getpid(), "port": server.server_address[1]}))
    os.chmod(info, 0o600)
    print(json.dumps({"status": "serving", "url": url}), flush=True)
    if not args.no_open:
        command = config["browser_open"]
        if isinstance(command, str):
            command = [command, "{url}"]
        subprocess.Popen([part.replace("{url}", url) for part in command],
                         stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    started = time.time()
    server.timeout = 1.0
    try:
        while True:
            server.handle_request()
            if (directory / "stop").exists() or time.time() - started > MAX_LIFETIME:
                break
            if args.session_pid:
                try:
                    os.kill(args.session_pid, 0)
                except OSError:
                    break
    finally:
        server.server_close()
        shutil.rmtree(directory, ignore_errors=True)
    return 0


def command_wait(args) -> int:
    directory = run_dir()
    run = RunState(directory)
    run.update("busy", None, None)
    deadline = time.time() + args.timeout
    events = directory / "events"
    while time.time() < deadline:
        if not server_info(directory):
            print(json.dumps({"action": "stopped"}))
            return 0
        (directory / "listening").touch()
        queued = sorted(events.glob("*.json")) if events.is_dir() else []
        if queued:
            event = json.loads(queued[0].read_text())
            queued[0].unlink()
            run.update("busy", None, {"action": event["action"], "at": time.time()})
            print(json.dumps(event))
            return 0
        time.sleep(0.5)
    print(json.dumps({"action": "timeout"}))
    return 0


def command_stop(_args) -> int:
    directory = run_dir()
    if server_info(directory):
        (directory / "stop").touch()
        for _ in range(50):
            if not (directory / "server.json").exists():
                break
            time.sleep(0.1)
    shutil.rmtree(directory, ignore_errors=True)
    print(json.dumps({"status": "stopped"}))
    return 0


# --------------------------------------------------------------- local scan


class NotChecked(Exception):
    """A read that could not be made; the message is the reason."""


def run_command(command: list[str], timeout: int = 15) -> str:
    """Return stdout and stderr of a read-only command, or raise NotChecked."""
    return command_result(command, timeout)[1]


def command_result(command: list[str], timeout: int = 15) -> tuple[int, str]:
    """Return a read-only command's exit status and output, or raise NotChecked."""
    if shutil.which(command[0]) is None and not os.path.isfile(command[0]):
        raise NotChecked(f"{os.path.basename(command[0])} is not available")
    try:
        result = subprocess.run(command, capture_output=True, text=True, timeout=timeout,
                                stdin=subprocess.DEVNULL, check=False)
    except subprocess.TimeoutExpired:
        raise NotChecked(f"{os.path.basename(command[0])} timed out") from None
    except OSError as error:
        raise NotChecked(f"{os.path.basename(command[0])} failed: {error.strerror}") from None
    return result.returncode, result.stdout + result.stderr


def _on_off(output: str, on: str, off: str, what: str) -> tuple[str, str]:
    lowered = output.lower()
    if on in lowered:
        return "in place", f"{what} on"
    if off in lowered:
        return "not in place", f"{what} off"
    raise NotChecked(f"{what}: the status output was not recognized")


def read_filevault():
    return _on_off(run_command(["fdesetup", "status"]), "filevault is on", "filevault is off", "FileVault")


def read_gatekeeper():
    return _on_off(run_command(["spctl", "--status"]), "assessments enabled", "assessments disabled", "Gatekeeper")


def read_sip():
    return _on_off(run_command(["csrutil", "status"]), "status: enabled", "status: disabled",
                   "System Integrity Protection")


def read_firewall():
    tool = "/usr/libexec/ApplicationFirewall/socketfilterfw"
    output = run_command([tool, "--getglobalstate"]).lower()
    if "disabled" in output or "state = 0" in output:
        return "not in place", "application firewall off"
    if "enabled" not in output and "state = " not in output:
        raise NotChecked("firewall: the status output was not recognized")
    stealth = run_command([tool, "--getstealthmode"]).lower()
    mode = "on" if ("is on" in stealth or "enabled" in stealth) else "off"
    return "in place", f"application firewall on; stealth mode {mode}"


def read_auto_updates():
    keys = ("AutomaticCheckEnabled", "AutomaticDownload", "AutomaticallyInstallMacOSUpdates",
            "CriticalUpdateInstall", "ConfigDataInstall")
    off, read = [], 0
    for key in keys:
        output = run_command(["defaults", "read", "/Library/Preferences/com.apple.SoftwareUpdate", key]).strip()
        if output in ("0", "1"):
            read += 1
            if output == "0":
                off.append(key)
    if not read:
        raise NotChecked("no automatic-update preference could be read")
    if off:
        return "partly", "switched off: " + ", ".join(off)
    return "in place", f"{read} automatic-update switches read, none off"


def read_lock_idle():
    output = run_command(["sysadminctl", "-screenLock", "status"]).lower()
    if "is off" in output:
        return "not in place", "no password is required after the screen locks"
    if "immediate" in output:
        return "in place", "password required immediately"
    match = re.search(r"delay is (\d+) seconds", output)
    if match:
        return "partly", f"password required after {match.group(1)} seconds"
    raise NotChecked("screen lock: the status output was not recognized")


def read_auto_login():
    # `defaults` exits nonzero when the key is absent; its wording varies by release.
    status, output = command_result(
        ["defaults", "read", "/Library/Preferences/com.apple.loginwindow", "autoLoginUser"])
    if status != 0:
        return "in place", "automatic login off"
    if output.strip():
        return "not in place", "automatic login is on"
    raise NotChecked("automatic login: the preference could not be read")


def read_guest_account():
    output = run_command(["sysadminctl", "-guestAccount", "status"]).lower()
    if "guest account disabled" in output:
        return "in place", "guest account off"
    if "guest account enabled" in output:
        return "not in place", "guest account enabled"
    raise NotChecked("guest account: the status output was not recognized")


def _launchd_service(label: str, what: str):
    output = run_command(["launchctl", "print-disabled", "system"])
    match = re.search(r'"' + re.escape(label) + r'"\s*=>\s*(\w+)', output)
    if not match:
        if "=>" not in output:
            raise NotChecked("the launchd service list could not be read")
        return "in place", f"{what} off (service not registered)"
    if match.group(1) in ("enabled", "false"):
        return "not in place", f"{what} is on"
    return "in place", f"{what} off"


def read_remote_login():
    return _launchd_service("com.openssh.sshd", "Remote Login")


def read_screen_sharing():
    return _launchd_service("com.apple.screensharing", "Screen Sharing")


def read_file_sharing():
    return _launchd_service("com.apple.smbd", "File Sharing")


def read_sudoers():
    files = [Path("/etc/sudoers")]
    directory = Path("/etc/sudoers.d")
    if directory.is_dir():
        files += sorted(path for path in directory.iterdir() if path.is_file())
    count = 0
    for path in files:
        try:
            text = path.read_text()
        except OSError:
            raise NotChecked("sudoers is readable only by root") from None
        count += sum(1 for line in text.splitlines()
                     if "NOPASSWD" in line and not line.lstrip().startswith("#"))
    if count:
        return "not in place", f"{count} NOPASSWD rules in {len(files)} sudoers files"
    return "in place", f"no NOPASSWD rule in {len(files)} sudoers files"


def read_path_order():
    writable = 0
    for entry in os.environ.get("PATH", "").split(os.pathsep):
        if entry in ("/usr/bin", "/bin", "/usr/sbin", "/sbin"):
            break
        if entry and os.path.isdir(entry) and os.access(entry, os.W_OK):
            writable += 1
    if writable:
        return "not in place", f"{writable} user-writable directories come before /usr/bin in this session's PATH"
    return "in place", "no user-writable directory comes before /usr/bin in this session's PATH"


def read_ssh_files():
    directory = Path.home() / ".ssh"
    if not directory.is_dir():
        return "n/a", "no ~/.ssh directory"
    loose = 1 if stat.S_IMODE(directory.stat().st_mode) & 0o077 else 0
    keys = 0
    for path in directory.iterdir():
        is_key = path.is_file() and path.suffix != ".pub" and (
            path.name.startswith("id_") or path.with_name(path.name + ".pub").exists())
        if is_key:
            keys += 1
            if stat.S_IMODE(path.stat().st_mode) & 0o077:
                loose += 1
    forwarding = False
    try:
        for line in (directory / "config").read_text().splitlines():
            if re.match(r"\s*ForwardAgent\s+yes\b", line, re.IGNORECASE):
                forwarding = True
    except OSError:
        pass
    problems = []
    if loose:
        problems.append(f"{loose} paths readable by other users")
    if forwarding:
        problems.append("agent forwarding is on in the config")
    if problems:
        return "not in place", "; ".join(problems)
    return "in place", f"{keys} private keys, modes correct, no agent forwarding; passphrases not checked"


def read_release_age():
    home = Path.home()
    managers = {
        "npm": (home / ".npmrc", r"^\s*min-release-age\s*=\s*\S"),
        "bun": (home / ".bunfig.toml", r"^\s*minimumReleaseAge\s*=\s*\S"),
        "uv": (home / ".config/uv/uv.toml", r"^\s*exclude-newer\s*=\s*\S"),
        "pip3": (home / ".config/pip/pip.conf", r"^\s*uploaded-prior-to\s*=\s*\S"),
    }
    installed, missing = [], []
    for name, (path, pattern) in managers.items():
        if shutil.which(name) is None:
            continue
        installed.append(name)
        try:
            found = any(re.match(pattern, line) for line in path.read_text().splitlines())
        except OSError:
            found = False
        if not found:
            missing.append(name)
    if not installed:
        return "n/a", "no supported package manager is installed"
    if missing:
        state = "not in place" if len(missing) == len(installed) else "partly"
        return state, "no release-age setting for: " + ", ".join(missing)
    return "in place", "release-age setting present for: " + ", ".join(installed) + "; versions not checked"


LOCAL_READS = {
    "machine.filevault": read_filevault,
    "machine.gatekeeper": read_gatekeeper,
    "machine.sip": read_sip,
    "machine.firewall": read_firewall,
    "machine.auto-updates": read_auto_updates,
    "machine.lock-idle": read_lock_idle,
    "machine.auto-login": read_auto_login,
    "machine.guest-account": read_guest_account,
    "machine.remote-login": read_remote_login,
    "machine.screen-sharing": read_screen_sharing,
    "machine.file-sharing": read_file_sharing,
    "machine.sudoers": read_sudoers,
    "machine.path-order": read_path_order,
    "machine.ssh-files": read_ssh_files,
    "supply-chain.release-age": read_release_age,
}


def advise(observed: str, recorded: str) -> str:
    """Say what an observation means for the profile entry it concerns."""
    if recorded in ("", "unknown"):
        return "record"
    if observed == recorded:
        return "refresh"
    if recorded in ("accepted", "deferred"):
        return "keep-decision" if observed != "in place" else "record"
    if recorded == "in place":
        return "regressed"
    return "record"


def scan_local(catalog: dict, recorded: dict[str, str], domain: str | None, reads=None) -> list[dict]:
    results = []
    for row_id, read in (reads or LOCAL_READS).items():
        item = catalog.get(row_id)
        if item is None or (domain not in (None, "all") and item["domain"] != domain):
            continue
        try:
            state, note = read()
        except NotChecked as reason:
            results.append({"id": row_id, "result": "not-checked", "reason": str(reason)})
            continue
        results.append({"id": row_id, "result": "ok", "state": state, "note": note,
                        "recorded": recorded.get(row_id, ""),
                        "advice": advise(state, recorded.get(row_id, ""))})
    return results


# ----------------------------------------------------------------- commands


def command_scan_local(args) -> int:
    config = load_config()
    catalog = load_catalog()
    rows = Profile(profile_path(config)).by_id()
    recorded = {row_id: row.get("state") for row_id, row in rows.items()}
    for result in scan_local(catalog, recorded, args.domain):
        print(json.dumps(result))
    return 0


def command_set(args) -> int:
    config = load_config()
    outcome = set_row(Profile(profile_path(config)), load_catalog(), args.row, args.state,
                      args.basis, args.note, args.item)
    print(json.dumps({"status": outcome, "row": args.row}))
    return 0


def _require_row(row_id: str) -> None:
    config = load_config()
    if row_id not in Profile(profile_path(config)).by_id():
        raise DashboardError(f"no row {row_id} in the profile")


def command_checked(args) -> int:
    _require_row(args.row)
    RunState(run_dir()).update("checked", args.row, {"result": args.result, "reason": args.reason or ""})
    return 0


def command_progress(args) -> int:
    _require_row(args.row)
    RunState(run_dir()).update("progress", args.row, {"status": args.status, "detail": args.detail or ""})
    return 0


def command_flag(args) -> int:
    _require_row(args.row)
    RunState(run_dir()).update("flags", args.row, {"note": args.note})
    return 0


def command_connector(args) -> int:
    config = load_config()
    if args.id not in {connector["id"] for connector in config["connectors"]}:
        raise DashboardError(f"no connector {args.id} in the configuration")
    RunState(run_dir()).update("connectors", args.id, {"status": args.status, "detail": args.detail or ""})
    return 0


def command_probe_connectors(_args) -> int:
    config = load_config()
    run = RunState(run_dir())
    for connector in config["connectors"]:
        probe = connector.get("probe")
        if not probe:
            print(json.dumps({"id": connector["id"], "kind": connector["kind"], "status": "agent-must-probe"}))
            continue
        try:
            result = subprocess.run(probe, capture_output=True, timeout=20, stdin=subprocess.DEVNULL, check=False)
            status = "connected" if result.returncode == 0 else "missing"
        except (OSError, subprocess.TimeoutExpired):
            status = "missing"
        run.update("connectors", connector["id"], {"status": status, "detail": ""})
        print(json.dumps({"id": connector["id"], "kind": connector["kind"], "status": status}))
    return 0


# ---------------------------------------------------------------- discovery

# Read-only, local, no sign-ins: what is installed here and what answers on
# the local network. The result is a proposal for the owner to correct, never
# the list itself, and every name in it is data read from other devices.

# `read` says who can run the manager's command-line tool: "agent" when the
# tool answers after the owner's one-time sign-in or a per-request approval,
# "owner" when it asks for the main password each time, "ask" when there is
# no tool and the owner reads the counts from the app. `inventory` is the
# name `vault-inventory.py --manager` takes.
PASSWORD_MANAGERS = {
    "1Password": {"apps": ("1Password.app", "1Password 7.app"), "cli": "op", "inventory": "1password",
                  "read": "agent"},
    "Bitwarden": {"apps": ("Bitwarden.app",), "cli": "bw", "inventory": "bitwarden", "read": "owner"},
    "Dashlane": {"apps": ("Dashlane.app",), "cli": "dcli", "inventory": "dashlane", "read": "agent"},
    "Proton Pass": {"apps": ("Proton Pass.app",), "cli": "pass-cli", "inventory": "proton-pass",
                    "read": "agent"},
    "KeePassXC": {"apps": ("KeePassXC.app",), "cli": "keepassxc-cli", "inventory": "keepassxc",
                  "read": "owner"},
    "Enpass": {"apps": ("Enpass.app",), "cli": None},
    "NordPass": {"apps": ("NordPass.app",), "cli": None},
    "Apple Passwords": {"apps": ("Passwords.app",), "cli": None},
}
BROWSERS = ("Google Chrome.app", "Safari.app", "Firefox.app", "Brave Browser.app", "Microsoft Edge.app",
            "Arc.app", "Vivaldi.app", "Opera.app", "Chromium.app", "Orion.app", "Zen.app", "Tor Browser.app")
APP_DIRECTORIES = ("/Applications", "/System/Applications", "/System/Cryptexes/App/System/Applications",
                   "~/Applications")
# Bonjour service type -> what kind of device advertises it.
BONJOUR_TYPES = {
    "_ipp._tcp": "printer", "_ipps._tcp": "printer", "_printer._tcp": "printer",
    "_pdl-datastream._tcp": "printer", "_scanner._tcp": "printer",
    "_smb._tcp": "file server", "_afpovertcp._tcp": "file server", "_nfs._tcp": "file server",
    "_adisk._tcp": "file server",
    "_home-assistant._tcp": "smart-home hub", "_hap._tcp": "smart-home device", "_hue._tcp": "smart-home hub",
    "_matter._tcp": "smart-home device", "_matterc._udp": "smart-home device", "_esphomelib._tcp": "smart-home device",
    "_rtsp._tcp": "camera", "_axis-video._tcp": "camera", "_onvif._tcp": "camera",
    "_airplay._tcp": "media device", "_raop._tcp": "media device", "_googlecast._tcp": "media device",
    "_spotify-connect._tcp": "media device", "_sonos._tcp": "media device", "_amzn-wplay._tcp": "media device",
    "_ssh._tcp": "computer", "_sftp-ssh._tcp": "computer", "_rfb._tcp": "computer",
    "_companion-link._tcp": "computer or phone", "_workstation._tcp": "computer",
    "_adb-tls-connect._tcp": "Android device with wireless debugging on",
    "_adb-tls-pairing._tcp": "Android device with wireless debugging on",
    "_http._tcp": "device with an admin page", "_https._tcp": "device with an admin page",
}
BROWSE_SECONDS = 3.0
# Which connector kind reads each kind of device, for the proposal.
DEVICE_CONNECTOR = {
    "printer": "web", "file server": "web", "smart-home hub": "web", "camera": "web",
    "device with an admin page": "web", "smart-home device": "web",
    "Android device with wireless debugging on": "adb", "computer": "ssh",
}


def safe_name(text: str) -> str:
    """A device's advertised name, as inert display text."""
    text = re.sub(r"\\(\d{3})", lambda match: chr(int(match.group(1))), text)
    return "".join(ch for ch in text if ch.isprintable()).strip()[:80]


def parse_browse(output: str) -> list[str]:
    """Instance names from `dns-sd -B` output (lines whose event is Add)."""
    names = []
    for line in output.splitlines():
        fields = line.split(None, 6)
        if len(fields) == 7 and fields[1] == "Add":
            name = re.sub(r"^[0-9A-Fa-f]{12}@", "", safe_name(fields[6]))
            if name and name not in names:
                names.append(name)
    return names


def group_devices(found: dict[str, list[str]], own_names: set[str]) -> list[dict]:
    """Turn {service type: [instance names]} into one entry per advertised name."""
    devices: dict[str, dict] = {}
    for service, names in found.items():
        for name in names:
            entry = devices.setdefault(name, {"name": name, "services": [], "looks_like": []})
            entry["services"].append(service)
            kind = BONJOUR_TYPES.get(service, "")
            if kind and kind not in entry["looks_like"]:
                entry["looks_like"].append(kind)
    result = []
    for entry in sorted(devices.values(), key=lambda item: item["name"].lower()):
        specific = [kind for kind in entry["looks_like"] if kind != "device with an admin page"]
        entry["looks_like"] = specific or entry["looks_like"]
        entry["this_computer"] = entry["name"].lower() in own_names
        connectors = {DEVICE_CONNECTOR[kind] for kind in entry["looks_like"] if kind in DEVICE_CONNECTOR}
        entry["connector_kind"] = sorted(connectors)[0] if connectors and not entry["this_computer"] else None
        result.append(entry)
    return result


def _output(command: list[str], timeout: float = 5.0) -> str | None:
    try:
        result = subprocess.run(command, capture_output=True, text=True, timeout=timeout, check=False)
    except (OSError, subprocess.SubprocessError):
        return None
    return result.stdout if result.returncode == 0 else None


def browse_network(seconds: float = BROWSE_SECONDS) -> dict[str, list[str]] | None:
    """Listen for Bonjour advertisements of the known types. None when it cannot run."""
    tool = shutil.which("dns-sd")
    if not tool:
        return None
    processes = {}
    for service in BONJOUR_TYPES:
        try:
            processes[service] = subprocess.Popen([tool, "-B", service, "local."], stdout=subprocess.PIPE,
                                                  stderr=subprocess.DEVNULL, text=True)
        except OSError:
            continue
    time.sleep(seconds)
    found = {}
    for service, process in processes.items():
        process.terminate()
        try:
            output, _ = process.communicate(timeout=2)
        except subprocess.SubprocessError:
            process.kill()
            continue
        names = parse_browse(output)
        if names:
            found[service] = names
    return found


def discover() -> dict:
    home = Path.home()
    directories = [Path(os.path.expanduser(directory)) for directory in APP_DIRECTORIES]
    installed = lambda app: any((directory / app).exists() for directory in directories)  # noqa: E731
    managers = []
    for name, spec in PASSWORD_MANAGERS.items():
        app = any(installed(candidate) for candidate in spec["apps"])
        cli = bool(spec["cli"] and shutil.which(spec["cli"]))
        if app or cli:
            managers.append({"name": name, "app": app, "command_line_tool": cli,
                             "read": spec["read"] if cli else "ask",
                             "inventory": spec["inventory"] if cli else None})
    browsers = [app[:-4] for app in BROWSERS if installed(app)]
    adb = shutil.which("adb")
    attached = None
    if adb:
        listing = _output([adb, "devices"], timeout=15)
        if listing is not None:
            attached = sum(1 for line in listing.splitlines()[1:] if line.strip().endswith("device"))
    own = set()
    for key in ("ComputerName", "LocalHostName"):
        value = _output(["scutil", "--get", key])
        if value:
            own.add(value.strip().lower())
    found = browse_network()
    route = _output(["route", "-n", "get", "default"]) or ""
    gateway = re.search(r"gateway:\s*(\S+)", route)
    neighbours = _output(["arp", "-an"])
    network: dict = {"checked": found is not None}
    if found is None:
        network["reason"] = "dns-sd is not available"
    else:
        network["devices"] = group_devices(found, own)
        if gateway:
            network["devices"].insert(0, {
                "name": "Router (this network's gateway)", "services": [], "looks_like": ["router"],
                "this_computer": False, "connector_kind": "web"})
        network["note"] = ("Only devices that advertise themselves appear. An empty list on a busy network "
                           "usually means this app lacks the Local Network permission.")
    network["router_address"] = gateway.group(1) if gateway else None
    seen = sum(1 for line in (neighbours or "").splitlines() if "incomplete" not in line)
    network["addresses_seen"] = seen or None
    return {
        "password_managers": managers,
        "browsers": browsers,
        "adb": {"installed": bool(adb), "attached_devices": attached},
        "network": network,
        "ios_backups": (home / "Library/Application Support/MobileSync/Backup").is_dir(),
        "not_covered": ["phones and tablets that are off or on mobile data",
                        "devices that do not advertise themselves (many routers, cameras and plugs)",
                        "online accounts"],
    }


def command_discover(_args) -> int:
    print(json.dumps(discover(), indent=2, ensure_ascii=False))
    return 0


DOMAIN_HEADINGS = {"accounts": "Accounts", "machine": "Machine", "secrets": "Secrets",
                   "supply-chain": "Supply chain", "agents": "Agents", "habits": "Practices"}

PROFILE_HEADER = """# Security profile

The standing record of how the owner's security is set up. The
`security-audit` skill reads it before every run, asks only for what it lacks
or marks unknown, and updates it before the run ends. Dated reports kept
beside it are history; this file is the current state. It is private.

States: **in place**; **partly**; **not in place**; **accepted** (left as is
by the owner's decision); **deferred** (by the owner, to be raised again);
**n/a**; **unknown** (never established: read it or ask).

Basis: **seen** (read by a run or done in a session), **told** (the owner's
answer, not seen), **inferred** (from other records).

An item that repeats per account or device gets one row each, with the ID
followed by `:name` (for example `:phone`).

## Decisions that stand

Do not raise these again unless a fact behind the decision changed.

| Decision | Date | Note |
|---|---|---|
"""


def new_profile_text(catalog: dict) -> str:
    """A profile holding every catalog item as an unknown row."""
    lines = [PROFILE_HEADER.rstrip("\n")]
    for domain in DOMAINS:
        items = [item for item in catalog.values() if item["domain"] == domain]
        if not items:
            continue
        lines += ["", f"## {DOMAIN_HEADINGS[domain]}"]
        groups: dict[str, list[dict]] = {}
        for item in items:
            groups.setdefault(item["group"], []).append(item)
        for group, members in groups.items():
            lines += ["", f"### {group}", "", "| ID | Item | State | As of | Basis | Note |",
                      "|---|---|---|---|---|---|"]
            lines += [join_row([item["id"], clean_cell(item["title"]), "unknown", "", "", ""])
                      for item in members]
    return "\n".join(lines) + "\n"


def write_private(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    descriptor = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(descriptor, "w") as handle:
        handle.write(text)


def setup_status() -> dict:
    """What access the catalog's reads need and what is configured. Needs no configuration."""
    catalog = load_catalog()
    kinds = load_connector_kinds()
    path = config_path()
    config = load_config() if path.is_file() else None
    profile = profile_path(config) if config else None
    report: dict = {
        "config": str(path), "config_exists": config is not None,
        "profile": str(profile) if profile else None,
        "profile_exists": bool(profile and profile.is_file()),
        "recommendations": len(catalog),
        "read_on_this_computer": sum(1 for item in catalog.values()
                                     if not item["requires"] and item["read"] != "ask"),
        "asked": sum(1 for item in catalog.values() if item["read"] == "ask"),
        "access": [],
    }
    for kind, described in kinds.items():
        needing = sum(1 for item in catalog.values() if kind in item["requires"])
        if not needing and kind != "ssh":
            continue
        report["access"].append({
            "kind": kind, "label": described["label"], "recommendations": needing,
            "configured": [c["id"] for c in (config or {}).get("connectors", []) if c["kind"] == kind],
            "unlocks": described["unlocks"], "ask": described["ask"], "steps": described["steps"],
        })
    report["first_run"] = config is None or not report["profile_exists"]
    return report


def command_setup_status(_args) -> int:
    print(json.dumps(setup_status(), indent=2))
    return 0


def command_init(args) -> int:
    catalog = load_catalog()
    path = config_path()
    created = []
    if path.is_file():
        config = load_config()
        if Path(os.path.expanduser(args.profile)) != profile_path(config):
            raise DashboardError(f"{path} already names another profile: {config['profile']}")
    else:
        os.makedirs(path.parent, mode=0o700, exist_ok=True)
        write_private(path, json.dumps({"profile": args.profile, "connectors": [], "devices": [],
                                        "browser_open": ["open", "{url}"]}, indent=1) + "\n")
        created.append("config")
        config = load_config()
    profile = profile_path(config)
    if not profile.exists():
        write_private(profile, new_profile_text(catalog))
        created.append("profile")
    print(json.dumps({"status": "ok", "created": created, "config": str(path), "profile": str(profile)}))
    return 0


def command_add_connector(args) -> int:
    path = config_path()
    load_config()
    raw = json.loads(path.read_text())
    connectors = raw.setdefault("connectors", [])
    devices = raw.setdefault("devices", [])
    if not re.fullmatch(r"[a-z0-9-]+", args.id):
        raise DashboardError("a connector ID must match [a-z0-9-]+")
    if any(connector.get("id") == args.id for connector in connectors):
        raise DashboardError(f"connector {args.id} is already configured")
    kinds = load_connector_kinds()
    connector = {"id": args.id, "kind": args.kind, "label": args.label or kinds[args.kind]["label"]}
    if args.steps:
        connector["steps"] = args.steps
    if args.manager:
        if args.kind != "password-manager":
            raise DashboardError("--manager belongs to a password-manager connector")
        connector["manager"] = args.manager
    connectors.append(connector)
    if args.device:
        device_id, _, label = args.device.partition(":")
        if not re.fullmatch(r"[a-z0-9-]+", device_id):
            raise DashboardError("a device ID must match [a-z0-9-]+")
        if any(device.get("id") == device_id for device in devices):
            raise DashboardError(f"device {device_id} is already configured")
        devices.append({"id": device_id, "label": label or connector["label"], "connector": args.id})
    temporary = path.with_name(path.name + ".tmp")
    temporary.write_text(json.dumps(raw, indent=1) + "\n")
    os.chmod(temporary, 0o600)
    os.replace(temporary, path)
    load_config()
    print(json.dumps({"status": "added", "connector": args.id}))
    return 0


def command_check_profile(args) -> int:
    config = load_config()
    against = Path(args.against) if args.against else None
    report = check_profile(Profile(profile_path(config)), load_catalog(), config, against)
    print(json.dumps(report, indent=2))
    return 0 if report["ok"] else 1


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    commands = parser.add_subparsers(dest="command", required=True)
    serve = commands.add_parser("serve")
    serve.add_argument("--no-open", action="store_true")
    serve.add_argument("--session-pid", type=int)
    serve.set_defaults(run=command_serve)
    wait = commands.add_parser("wait")
    wait.add_argument("--timeout", type=float, default=540)
    wait.set_defaults(run=command_wait)
    commands.add_parser("stop").set_defaults(run=command_stop)
    scan = commands.add_parser("scan-local")
    scan.add_argument("--domain", choices=DOMAINS + ("all",))
    scan.set_defaults(run=command_scan_local)
    setter = commands.add_parser("set")
    setter.add_argument("row")
    setter.add_argument("--state", required=True, choices=STATES)
    setter.add_argument("--basis", required=True, choices=BASES[:-1])
    setter.add_argument("--note")
    setter.add_argument("--item")
    setter.set_defaults(run=command_set)
    checked = commands.add_parser("checked")
    checked.add_argument("row")
    checked.add_argument("--result", required=True, choices=("ok", "not-checked"))
    checked.add_argument("--reason")
    checked.set_defaults(run=command_checked)
    progress = commands.add_parser("progress")
    progress.add_argument("row")
    progress.add_argument("--status", required=True, choices=PROGRESS)
    progress.add_argument("--detail")
    progress.set_defaults(run=command_progress)
    flag = commands.add_parser("flag")
    flag.add_argument("row")
    flag.add_argument("--note", required=True)
    flag.set_defaults(run=command_flag)
    connector = commands.add_parser("connector")
    connector.add_argument("id")
    connector.add_argument("--status", required=True, choices=("connected", "missing"))
    connector.add_argument("--detail")
    connector.set_defaults(run=command_connector)
    commands.add_parser("probe-connectors").set_defaults(run=command_probe_connectors)
    check = commands.add_parser("check-profile")
    check.add_argument("--against")
    check.set_defaults(run=command_check_profile)
    commands.add_parser("setup-status").set_defaults(run=command_setup_status)
    commands.add_parser("discover").set_defaults(run=command_discover)
    init = commands.add_parser("init")
    init.add_argument("--profile", required=True)
    init.set_defaults(run=command_init)
    add = commands.add_parser("add-connector")
    add.add_argument("kind", choices=CONNECTOR_KINDS)
    add.add_argument("id")
    add.add_argument("--label")
    add.add_argument("--steps")
    add.add_argument("--device")
    add.add_argument("--manager")
    add.set_defaults(run=command_add_connector)
    args = parser.parse_args(argv)
    try:
        return args.run(args)
    except DashboardError as error:
        print(json.dumps({"status": "error", "reason": str(error)}))
        return 2


if __name__ == "__main__":
    sys.exit(main())
