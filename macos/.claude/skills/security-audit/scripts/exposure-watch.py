#!/usr/bin/env python3
"""Watch what can reach what on this Mac, and report only what widened.

    exposure-watch.py collect [--surface S] [--counts]
    exposure-watch.py run [--alert-client PATH] [--monitor NAME]
    exposure-watch.py compare --surface S [--from FILE]
    exposure-watch.py pending [--all]
    exposure-watch.py accept ID... [--note TEXT]
    exposure-watch.py accept --surface S --first-output [--from FILE] [--note TEXT]
    exposure-watch.py close ID... [--note TEXT] [--unverified]
    exposure-watch.py apply-narrowings
    exposure-watch.py accepted --surface S [--not-seen]
    exposure-watch.py drop --surface S FACT-ID... [--note TEXT]
    exposure-watch.py set-state SURFACE off|silent|active [--force]
    exposure-watch.py status

A collector, one per surface, lists facts: names and settings, never a
secret value, and nothing that changes with an ordinary update (versions,
dates, process IDs, ports a program is given at start). A fact is one of:

- a reach fact: who can reach what. It names the `object` reached and a
  `width`: `narrow` (one application; this machine only), `general` (a
  general-purpose program, such as a shell, an interpreter or the Keychain
  tool, so any script it runs holds the reach) or `all` (every application;
  beyond this machine). `general` and `all` are marked wide.
- a protection fact: a safeguard in force, with a `strength`.

`run` compares each enabled surface with the facts last accepted for it (its
baseline). A widening is a new reach fact, a reach fact grown wider, or a
protection that disappeared or weakened; it waits, pending, for a decision
(`accept` or `close`). A narrowing is the opposite, and asks nobody. A reach
fact of width `all` covers the narrower facts on its object: replacing "all
applications" with one application is a narrowing, and the reverse a
widening.

`run` writes nothing beside the profile: that folder is a checkout other
sessions commit from. It records each narrowing once, with its date, in its
own state folder, and compares against the effective baseline: the accepted
facts with the recorded narrowings taken into account. So an accepted fact
that went away and comes back is a new widening, whether or not anyone has
looked in between. `apply-narrowings`, run by a session at the start of a
review, moves the recorded narrowings into the baseline files, marks the
profile row of each accepted fact that is gone, and clears the record.

A surface may be presence-based (its collector declares it; listening ports
is): what it reads is there only while a program runs. On such a surface an
accepted reach fact that is absent from a reading is not a narrowing: it
stays accepted, and its return is not a widening. Only a fact never accepted
is. An accepted fact of such a surface therefore stays until a review
removes it: `accepted --surface S --not-seen` lists the accepted facts the
current reading lacks, and `drop` removes the ones named from the baseline.

Unread is not empty. Each collector reports every source it reads as `read`,
`expected-unread` (known to be out of this process's reach; read it with the
owner, see the skill's review procedure) or `failed`. The accepted facts of
a source that was not read stay as they are, and it yields neither widenings
nor narrowings. A failed source makes the run incomplete. A source read for
the first time is compared only once its first output has been accepted
(`accept --surface S --first-output`).

A surface is `off`, `silent` (compared and recorded, nothing sent) or
`active` (its new widenings are sent). `run` sends at most one notice a day,
listing the widenings not yet sent and, once a week, those still undecided
after seven days; a notice that could not be delivered is sent by the next
run. It sends a heartbeat only after a complete comparison: every enabled
surface compared, no source failed, every message delivered, state written.
Anything else exits 1 with the failures in its output, for whatever runs it
to report. Messages go through one alert client, named by `--alert-client`
or by `exposure_watch.alert_client` in the skill's configuration, and called
as `CLIENT send MONITOR` (heartbeat) and `CLIENT notice MONITOR` with the
text on standard input.

Where state lives. The accepted baseline (`baseline/SURFACE.json`) and each
surface's state (`activation.json`) are in `exposure/` beside the private
profile that the skill's configuration names (the one `dashboard.py` reads).
Only commands a session runs during a review write there or in the profile:
`accept`, `apply-narrowings`, `drop` and `set-state`. What `run` and
`compare` write (pending widenings, recorded narrowings, the lock, the
last-run record, a history of every change) is in
`~/.local/state/exposure-watch/` (or EXPOSURE_WATCH_STATE_DIR). Neither
folder may lie inside the repository that holds this script.

`compare` is `run` for one surface by hand: no notice, no heartbeat. With
`--from FILE` it compares the facts in FILE (the format `collect` prints for
one surface) instead of running the collector, for a source only the owner
can read. `close` marks a pending widening reversed after checking that it
no longer stands.

Exit status: 0 done, 1 incomplete or refused, 2 usage or configuration
error, 75 another exposure-watch command holds the lock.

Standard library only.
"""

from __future__ import annotations

import argparse
import datetime
import fcntl
import hashlib
import importlib.machinery
import importlib.util
import ipaddress
import json
import os
import re
import subprocess
import sys
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
STATES = ("off", "silent", "active")
WIDTH_RANK = {"narrow": 1, "general": 2, "all": 3}
READ, EXPECTED_UNREAD, FAILED = "read", "expected-unread", "failed"
SILENT_DAYS = 7
REMINDER_DAYS = 7
EXIT_BUSY = 75
DEFAULT_MONITOR = "exposure-watch"


class WatchError(Exception):
    """A problem to report in one line, without a traceback."""


class Busy(Exception):
    """Another exposure-watch command holds the lock."""


class Unread(Exception):
    """A source could not be read; the message is the reason."""


def load_sibling(name: str, fresh: bool = False):
    """Load another script of this skill as a module (their names hold hyphens)."""
    key = "security_audit_" + re.sub(r"\W", "_", name.removesuffix(".py"))
    if not fresh and key in _SIBLINGS:
        return _SIBLINGS[key]
    loader = importlib.machinery.SourceFileLoader(key, str(SCRIPTS / name))
    spec = importlib.util.spec_from_loader(key, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    if not fresh:
        _SIBLINGS[key] = module
    return module


_SIBLINGS: dict = {}


def run_command(argv: list[str], timeout: int = 60) -> tuple[int, str, str]:
    """Run a read-only command; return its status, stdout and stderr, or raise Unread."""
    name = os.path.basename(argv[0])
    try:
        result = subprocess.run(argv, capture_output=True, timeout=timeout,
                                stdin=subprocess.DEVNULL, check=False)
    except subprocess.TimeoutExpired:
        raise Unread(f"{name} timed out after {timeout} s") from None
    except OSError as error:
        raise Unread(f"{name} could not be run: {error.strerror}") from None
    return (result.returncode, result.stdout.decode("utf-8", "replace"),
            result.stderr.decode("utf-8", "replace"))


# -------------------------------------------------------------------- facts


def fid(*parts) -> str:
    """Join PARTS into a fact identifier; a colon inside a part cannot split it."""
    return ":".join(str(part).replace("%", "%25").replace(":", "%3A") for part in parts)


def reach(fact_id: str, obj: str, width: str, source: str, text: str) -> dict:
    return {"id": fact_id, "polarity": "reach", "object": obj, "width": width,
            "source": source, "text": text}


def protection(fact_id: str, source: str, text: str, strength: int = 1) -> dict:
    return {"id": fact_id, "polarity": "protection", "strength": strength,
            "source": source, "text": text}


def is_wide(fact: dict) -> bool:
    return fact["polarity"] == "reach" and fact["width"] in ("general", "all")


_VERSION = re.compile(r"^v?\d+(\.\d+)+([._+-][0-9A-Za-z.]+)*$")
_UUID = re.compile(r"^[0-9A-Fa-f]{8}(-[0-9A-Fa-f]{4}){3}-[0-9A-Fa-f]{12}$")


def stable_path(path: str) -> str:
    """PATH with the segments an update changes (versions, UUIDs) written `*`."""
    if not path.startswith("/"):
        return path
    parts = path.split("/")
    stable = []
    for index, part in enumerate(parts):
        changes = part and (
            _VERSION.match(part) or _UUID.match(part)
            or (index >= 2 and parts[index - 2] in ("Cellar", "Caskroom"))
            or (parts[index - 1] == "Versions" and part[0].isdigit()))
        stable.append("*" if changes else part)
    return "/".join(stable)


def general_purpose(program: str) -> bool:
    """True when PROGRAM runs whatever it is handed, so its reach is any script's."""
    # One list of generic executors for the whole skill (tcc-grants.py), plus
    # the Keychain tool, through which any script reads what the tool may.
    return program.startswith("/") and (
        load_sibling("tcc-grants.py").is_generic_executor(program, 1)
        or os.path.basename(program) in ("security",))


def result_of(surface: str, sources: list[dict], facts: list[dict]) -> dict:
    """A collector's result: facts merged by identifier (the wider wins) and sorted."""
    merged: dict[str, dict] = {}
    for fact in facts:
        old = merged.get(fact["id"])
        if old is None or _rank(fact) > _rank(old):
            merged[fact["id"]] = fact
    return {"surface": surface, "sources": sources,
            "facts": [merged[key] for key in sorted(merged)]}


def _rank(fact: dict) -> int:
    return WIDTH_RANK[fact["width"]] if fact["polarity"] == "reach" else fact.get("strength", 1)


def source(source_id: str, status: str, reason: str = "") -> dict:
    entry = {"id": source_id, "status": status}
    if reason:
        entry["reason"] = reason
    return entry


# --------------------------------------------------------------- collectors

KEYCHAIN = Path.home() / "Library/Keychains/login.keychain-db"
KEYCHAIN_KINDS = {
    "genp": "generic password", "inet": "internet password",
    "0x00000010": "private key", "0x0000000F": "public key",
    "0x00000011": "symmetric key", "0x80001000": "certificate",
}
# Classes that hold nothing to decrypt; an open access list on one gives nothing away.
KEYCHAIN_PUBLIC = {"0x0000000F", "0x80001000"}
_ATTRIBUTE = re.compile(r'^\s+(?:"([^"]{4})"|(0x[0-9A-Fa-f]{8})) ?<[^>]*>=(.*)$')
_APPLICATION = re.compile(r"^\d+: (.*?)(?: \((?:OK|status -?\d+)\))?$")


def blob_text(value: str) -> str:
    """The text of an attribute value as the Keychain tool prints it."""
    value = value.strip()
    if value == "<NULL>":
        return ""
    match = re.match(r'^(?:0x[0-9A-Fa-f]+\s+)?"(.*)"$', value)
    if not match:
        return value
    text = match.group(1)
    while text.endswith("\\000"):
        text = text[:-4]
    return text


def parse_keychain_dump(text: str) -> list[dict]:
    """Return each item's class, attributes and access entries from `dump-keychain -a`."""
    items: list[dict] = []
    item = entry = None
    for line in text.splitlines():
        body = line.strip()
        if body.startswith("data:"):
            raise Unread("the listing holds item data, which this collector must never read")
        if body.startswith("keychain: "):
            item = {"class": "", "attributes": {}, "entries": []}
            items.append(item)
            entry = None
        elif item is None:
            continue
        elif body.startswith("class: "):
            name = body[len("class: "):].strip().strip('"')
            item["class"] = "0x" + name[2:].upper() if name.lower().startswith("0x") else name
        elif re.fullmatch(r"entry \d+:", body):
            entry = {"authorizations": [], "applications": []}
            item["entries"].append(entry)
        elif entry is None:
            match = _ATTRIBUTE.match(line)
            if match:
                item["attributes"][match.group(1) or match.group(2)] = blob_text(match.group(3))
        elif body.startswith("authorizations"):
            entry["authorizations"] = body.partition(":")[2].split()
        elif body == "applications: <null>":
            entry["applications"] = None
        elif body.startswith("applications ("):
            entry["applications"] = []
        elif isinstance(entry["applications"], list):
            match = _APPLICATION.match(body)
            if match:
                entry["applications"].append(blob_text(match.group(1)))
    return items


def keychain_facts(items: list[dict], source_id: str) -> list[dict]:
    facts = []
    for item in items:
        if item["class"] in KEYCHAIN_PUBLIC:
            continue
        attributes = item["attributes"]
        name = (attributes.get("svce") or attributes.get("srvr") or attributes.get("labl")
                or attributes.get("0x00000007") or attributes.get("0x00000001") or "(unnamed)")
        account = attributes.get("acct", "")
        kind = KEYCHAIN_KINDS.get(item["class"], item["class"] or "item")
        parts = ("keychain", item["class"], name, account)
        obj = fid(*parts)
        label = f'Keychain {kind} "{name}"' + (f' (account "{account}")' if account else "")
        for entry in item["entries"]:
            # `any` stands for every authorization, decrypt among them.
            if not {"decrypt", "any"} & set(entry["authorizations"]):
                continue
            if entry["applications"] is None:
                facts.append(reach(fid(*parts, "*"), obj, "all", source_id,
                                   f"{label} admits all applications"))
                continue
            for application in entry["applications"]:
                program = stable_path(application)
                facts.append(reach(fid(*parts, program), obj,
                                   "general" if general_purpose(application) else "narrow",
                                   source_id, f"{label} admits {program}"))
    return facts


def collect_keychain(runner=run_command, keychain: Path = KEYCHAIN) -> dict:
    """Which applications each login-Keychain item admits. Never passes `-d`."""
    source_id = "keychain:login"
    try:
        status, output, _ = runner(["/usr/bin/security", "dump-keychain", "-a", str(keychain)], 180)
        if status != 0:
            raise Unread(f"the Keychain listing exited {status}")
        items = parse_keychain_dump(output)
        if not items:
            raise Unread("the Keychain listing named no item")
    except Unread as reason:
        return result_of("keychain", [source(source_id, FAILED, str(reason))], [])
    return result_of("keychain", [source(source_id, READ)], keychain_facts(items, source_id))


_TCC_DENIED = ("authorization denied", "unable to open database file", "path lookup denied")
_TCC_EXPECTED = {
    "system": "the system privacy database needs Full Disk Access, which this process lacks; "
              "read it in a session that has it",
    "user": "the per-user privacy database cannot be read from macOS 27 on; "
            "read its grants in System Settings",
}


def privacy_grant_result(report: dict) -> dict:
    """Translate `tcc-grants.py`'s report (system database first, then the user's)."""
    databases = report.get("databases") if isinstance(report, dict) else None
    if not isinstance(databases, list) or len(databases) != 2:
        raise Unread("the privacy-grant helper did not report its two databases")
    sources, facts = [], []
    for name, database in zip(("system", "user"), databases):
        source_id = f"privacy-grants:{name}"
        status, reason = database.get("status"), str(database.get("reason") or "")
        denied = status == "unreadable" and any(text in reason for text in _TCC_DENIED)
        if status == "read":
            sources.append(source(source_id, READ))
        elif denied or (name == "user" and status == "location-unknown"):
            sources.append(source(source_id, EXPECTED_UNREAD, _TCC_EXPECTED[name]))
            continue
        else:
            sources.append(source(source_id, FAILED, f"{status}: {reason}".rstrip(": ")))
            continue
        for grant in database.get("grants", []):
            client, service, target = stable_path(grant["client"]), grant["service"], grant.get("target")
            parts = ("privacy-grants", service, client) + ((target,) if target else ())
            facts.append(reach(fid(*parts), fid(*parts),
                               "general" if grant.get("generic_executor") else "narrow", source_id,
                               f"{client} holds {service}" + (f" of {target}" if target else "")))
    return result_of("privacy-grants", sources, facts)


def collect_privacy_grants(runner=run_command) -> dict:
    """Standing privacy grants, through the skill's `tcc-grants.py`."""
    try:
        status, output, _ = runner([sys.executable, str(SCRIPTS / "tcc-grants.py")], 60)
        if status != 0:
            raise Unread(f"the privacy-grant helper exited {status}")
        try:
            report = json.loads(output)
        except ValueError:
            raise Unread("the privacy-grant helper printed no JSON") from None
        return privacy_grant_result(report)
    except Unread as reason:
        return result_of("privacy-grants",
                         [source(f"privacy-grants:{name}", FAILED, str(reason))
                          for name in ("system", "user")], [])


DYNAMIC_PORTS = range(49152, 65536)


def is_loopback(host: str) -> bool:
    host = host.strip("[]").split("%", 1)[0]
    try:
        address = ipaddress.ip_address(host)
    except ValueError:
        return host == "localhost"
    return (getattr(address, "ipv4_mapped", None) or address).is_loopback


def parse_listeners(text: str) -> set[tuple[str, str, str]]:
    """(command, host, port) for each listening socket in `lsof -F pcLn` output."""
    listeners, command = set(), None
    for line in text.splitlines():
        tag, value = line[:1], line[1:]
        if tag == "p":
            command = None
        elif tag == "c":
            command = value
        elif tag == "n" and command and ":" in value:
            host, _, port = value.rpartition(":")
            listeners.add((command, host, port))
    return listeners


def collect_listening_ports(runner=run_command) -> dict:
    """Which programs listen for TCP connections, on this machine only or beyond it.

    Without administrator rights `lsof` shows this user's processes only; the
    system's own services are the system-protections surface.
    """
    source_id = "listening-ports:lsof"
    try:
        status, output, _ = runner(["/usr/sbin/lsof", "-nP", "-iTCP", "-sTCP:LISTEN",
                                    "+c", "0", "-F", "pcLn"], 60)
        listeners = parse_listeners(output)
        if status != 0 or not listeners:
            # lsof also exits 1 when it finds nothing, which cannot be told
            # from a failed read; a Mac in use always has a listener.
            raise Unread(f"lsof exited {status} and listed {len(listeners)} listening sockets")
    except Unread as reason:
        return result_of("listening-ports", [source(source_id, FAILED, str(reason))], [])
    facts = []
    for command, host, port in listeners:
        parts = ("listening-ports", command)
        obj = fid(*parts)
        if is_loopback(host):
            # No port: many programs are given a new loopback port at each start.
            facts.append(reach(fid(*parts, "loopback"), obj, "narrow", source_id,
                               f"{command} listens on this machine only"))
        elif port.isdigit() and int(port) in DYNAMIC_PORTS:
            facts.append(reach(fid(*parts, "beyond", "dynamic"), obj, "all", source_id,
                               f"{command} listens beyond this machine on a port it is given at start"))
        else:
            facts.append(reach(fid(*parts, "beyond", port), obj, "all", source_id,
                               f"{command} listens beyond this machine on port {port}"))
    return result_of("listening-ports", [source(source_id, READ)], facts)


# A listener is there only while its program runs: one that is not running at
# the moment of a reading has not given up its access.
collect_listening_ports.presence_based = True


# Each: the source's name, the dashboard's read of it, and the fact's text.
_SYSTEM_PROTECTIONS = (
    ("filevault", "read_filevault", "FileVault is on"),
    ("gatekeeper", "read_gatekeeper", "Gatekeeper is on"),
    ("sip", "read_sip", "System Integrity Protection is on"),
    ("firewall", "read_firewall", "The application firewall is on"),
)
_SYSTEM_SERVICES = (
    ("remote-login", "read_remote_login", "Remote Login is on"),
    ("screen-sharing", "read_screen_sharing", "Screen Sharing is on"),
    ("file-sharing", "read_file_sharing", "File Sharing is on"),
)
LULU_FILTER = "/com.objective-see.lulu.extension"


def collect_system_protections(runner=run_command) -> dict:
    """Sharing services that are on and system protections in force.

    Every query is read-only and needs no administrator rights. The states
    come from the dashboard's own reads, run through RUNNER.
    """
    dashboard = load_sibling("dashboard.py", fresh=True)

    def command_result(command, timeout=15):
        try:
            status, output, error = runner(list(command), timeout)
        except Unread as reason:
            raise dashboard.NotChecked(str(reason)) from None
        return status, output + error

    dashboard.command_result = command_result
    sources, facts = [], []

    def read(name, function):
        source_id = f"system-protections:{name}"
        try:
            state, _note = getattr(dashboard, function)()
        except dashboard.NotChecked as reason:
            sources.append(source(source_id, FAILED, str(reason)))
            return source_id, None
        if state not in ("in place", "not in place"):
            sources.append(source(source_id, FAILED, f"unrecognized state: {state}"))
            return source_id, None
        sources.append(source(source_id, READ))
        return source_id, state == "in place"

    for name, function, text in _SYSTEM_PROTECTIONS:
        source_id, in_place = read(name, function)
        if in_place:
            facts.append(protection(fid("system-protections", name), source_id, text))
    for name, function, text in _SYSTEM_SERVICES:
        # The dashboard's "in place" for a sharing service is the service being off.
        source_id, off = read(name, function)
        if off is False:
            obj = fid("system-protections", name)
            facts.append(reach(obj, obj, "all", source_id, text))
    source_id = "system-protections:lulu"
    try:
        status, output, _ = runner(["/bin/ps", "-axo", "comm="], 30)
        if status != 0 or not output.strip():
            raise Unread(f"ps exited {status}")
        sources.append(source(source_id, READ))
        if any(line.strip().endswith(LULU_FILTER) for line in output.splitlines()):
            facts.append(protection(fid("system-protections", "lulu"), source_id,
                                    "LuLu's network filter is running"))
    except Unread as reason:
        sources.append(source(source_id, FAILED, str(reason)))
    return result_of("system-protections", sources, facts)


def default_surfaces(runner=run_command) -> dict:
    """Each surface: its collector, its catalog entry and its name in a profile row."""
    def surface(collector, catalog: str, title: str) -> dict:
        return {"collect": lambda: collector(runner), "catalog": catalog, "title": title,
                "presence_based": getattr(collector, "presence_based", False)}

    return {
        "keychain": surface(collect_keychain, "machine.exposure-keychain", "Keychain access lists"),
        "privacy-grants": surface(collect_privacy_grants, "machine.exposure-privacy-grants",
                                  "Privacy grants"),
        "listening-ports": surface(collect_listening_ports, "machine.exposure-listening-ports",
                                   "Listening ports"),
        "system-protections": surface(collect_system_protections, "machine.exposure-system-protections",
                                      "Sharing and system protections"),
    }


def collect_surface(surfaces: dict, name: str) -> dict:
    """The surface's facts; a collector that breaks is a failed source, never an empty list."""
    try:
        return checked_result(name, surfaces[name]["collect"]())
    except Exception as error:  # noqa: BLE001 - whatever broke, the surface went unread
        reason = str(error) if isinstance(error, Unread) else f"{type(error).__name__}: {error}"
        return result_of(name, [source(f"{name}:collector", FAILED, reason)], [])


def checked_result(surface: str, result) -> dict:
    """RESULT if it has a collector result's shape; otherwise raise Unread."""
    if not isinstance(result, dict) or not isinstance(result.get("sources"), list) \
            or not isinstance(result.get("facts"), list):
        raise Unread("the result is not an object with `sources` and `facts`")
    if result.get("surface") not in (None, surface):
        raise Unread(f"the result is for the surface {result.get('surface')}")
    read = set()
    for entry in result["sources"]:
        if not isinstance(entry, dict) or not isinstance(entry.get("id"), str) \
                or entry.get("status") not in (READ, EXPECTED_UNREAD, FAILED):
            raise Unread("a source lacks an id or a known status")
        if entry["status"] == READ:
            read.add(entry["id"])
    for fact in result["facts"]:
        if not isinstance(fact, dict) or not all(isinstance(fact.get(key), str)
                                                 for key in ("id", "source", "text")):
            raise Unread("a fact lacks an id, a source or a text")
        if fact["source"] not in read:
            raise Unread(f"a fact names the source {fact['source']}, which was not read")
        if fact.get("polarity") == "reach":
            if fact.get("width") not in WIDTH_RANK or not isinstance(fact.get("object"), str):
                raise Unread("a reach fact lacks an object or a known width")
        elif fact.get("polarity") == "protection":
            if not isinstance(fact.get("strength", 1), int):
                raise Unread("a protection fact has a strength that is not a number")
        else:
            raise Unread("a fact is neither a reach nor a protection")
    return result_of(surface, result["sources"], result["facts"])


# --------------------------------------------------------------- comparison

_DESCRIPTIVE = ("polarity", "object", "width", "strength", "source", "text")


def _accepted(fact: dict, today: str, via: str, old: dict | None = None) -> dict:
    """FACT as the baseline keeps it; OLD's acceptance and profile row carry over."""
    kept = {key: fact[key] for key in ("id",) + _DESCRIPTIVE if key in fact}
    kept["accepted"] = old.get("accepted", today) if old else today
    kept["via"] = old.get("via", via) if old else via
    if old and old.get("row"):
        kept["row"] = old["row"]
    return kept


def _covers(wide: dict, fact: dict) -> bool:
    return (wide["polarity"] == "reach" and fact["polarity"] == "reach"
            and wide["width"] == "all" and wide["object"] == fact["object"]
            and wide["id"] != fact["id"])


def effective(baseline: dict, recorded: dict) -> dict:
    """BASELINE as a comparison sees it: its facts with the RECORDED narrowings applied."""
    facts = {fact["id"]: fact for fact in baseline["facts"]}
    for fact_id, entry in recorded.items():
        if entry["fact"] is None:
            facts.pop(fact_id, None)
        else:
            facts[fact_id] = entry["fact"]
    return {**baseline, "facts": [facts[key] for key in sorted(facts)]}


def diff(baseline: dict, result: dict, today: str, whole: bool = True,
         presence_based: bool = False) -> dict:
    """Compare a collector RESULT with the effective BASELINE of its surface.

    Returns the widenings (to decide), the narrowings and the covered facts
    adopted (both already applied to the returned `facts`), and the state of
    every source. Only a source that was read and has a baseline is compared.
    WHOLE says the result is the collector's whole output, so a source with
    accepted facts that it does not mention has failed. On a PRESENCE_BASED
    surface an accepted reach fact that the result lacks stays accepted.
    """
    sources = {entry["id"]: entry for entry in result["sources"]}
    read = {key for key, entry in sources.items() if entry["status"] == READ}
    baselined = set(baseline["sources"])
    comparable = read & baselined
    failed = [(key, entry.get("reason", "")) for key, entry in sources.items()
              if entry["status"] == FAILED]
    if whole:
        known = baselined | {fact["source"] for fact in baseline["facts"]}
        failed += [(key, "the collector did not report this source, which has accepted facts")
                   for key in sorted(known - set(sources))]
    base = {fact["id"]: fact for fact in baseline["facts"]}
    current = {fact["id"]: fact for fact in result["facts"] if fact["source"] in comparable}
    facts = dict(base)
    widenings, narrowings, adopted = [], [], []
    for fact_id, fact in current.items():
        old = base.get(fact_id)
        if old is None:
            if fact["polarity"] == "protection":
                narrowings.append({"kind": "protection-new", "fact": fact})
                facts[fact_id] = _accepted(fact, today, "narrowing")
            elif any(_covers(wide, fact) for wide in base.values()):
                adopted.append(fact)
                facts[fact_id] = _accepted(fact, today, "covered")
            else:
                widenings.append({"kind": "new", "fact": fact})
            continue
        if old["source"] not in comparable or old["polarity"] != fact["polarity"]:
            continue
        change = _rank(fact) - _rank(old)
        grew = change > 0 if fact["polarity"] == "reach" else change < 0
        if change and grew:
            kind = "wider" if fact["polarity"] == "reach" else "protection-weaker"
            widenings.append({"kind": kind, "fact": fact, "previous": old})
            continue
        if change:
            kind = "narrower" if fact["polarity"] == "reach" else "protection-stronger"
            narrowings.append({"kind": kind, "fact": fact, "previous": old})
        facts[fact_id] = _accepted(fact, today, old.get("via", ""), old)
    unaccepted = [fact for fact_id, fact in current.items() if fact_id not in base]
    for fact_id, old in base.items():
        if fact_id in current or old["source"] not in comparable:
            continue
        if old["polarity"] == "protection":
            widenings.append({"kind": "protection-gone", "fact": old})
        elif any(_covers(wide, old) for wide in unaccepted):
            # The object was opened wider and that is not decided yet: keep
            # what was accepted, so that reversing the widening restores it.
            continue
        elif presence_based:
            continue
        else:
            narrowings.append({"kind": "gone", "fact": old})
            del facts[fact_id]
    return {
        "facts": facts, "widenings": widenings, "narrowings": narrowings, "adopted": adopted,
        "read": sorted(read), "comparable": comparable, "failed": failed,
        "unbaselined": sorted(read - baselined),
        "expected_unread": [(key, entry.get("reason", "")) for key, entry in sources.items()
                            if entry["status"] == EXPECTED_UNREAD],
    }


def widening_text(widening: dict) -> str:
    text = widening["fact"]["text"]
    previous = (widening.get("previous") or {}).get("text")
    if widening["kind"] == "protection-gone":
        return f"No longer in force: {text}"
    if widening["kind"] == "protection-weaker":
        return f"Weakened: {text}" + (f" (was: {previous})" if previous and previous != text else "")
    if widening["kind"] == "wider":
        return f"Wider than accepted: {text}" + (f" (was: {previous})" if previous and previous != text else "")
    return text


def widening_key(widening: dict) -> str:
    return widening["kind"] + "|" + widening["fact"]["id"]


def row_instance(fact_id: str) -> str:
    """A profile-row instance for FACT_ID: readable words and a short digest."""
    words = re.sub(r"[^a-z0-9]+", "-", fact_id.lower()).strip("-")[:40].strip("-")
    digest = hashlib.sha256(fact_id.encode()).hexdigest()[:8]
    return f"{words}-{digest}" if words else digest


def notice_text(new: list[dict], due: list[dict]) -> str:
    count = len(new) + len(due)
    lines = [f"{count} change{'' if count == 1 else 's'} on this Mac let something reach more than "
             "you last accepted, and nobody has decided on "
             f"{'it' if count == 1 else 'them'} yet.", ""]
    number = 0
    for heading, entries in (("New:", new), ("Still undecided after a week or more:", due)):
        if not entries:
            continue
        lines.append(heading)
        for entry in entries:
            number += 1
            mark = "WIDE: " if entry["wide"] else ""
            seen = f", first seen {entry['first_seen']}" if entries is due else ""
            lines.append(f"{number}. {mark}{entry['text']} ({entry['id']}{seen})")
        lines.append("")
    lines.append("What to do: in a Claude or Codex session, say \"review exposure changes\". "
                 "Each one is then accepted or reversed with you. Nothing breaks if you wait; "
                 "this list comes back once a week while anything is undecided.")
    return "\n".join(lines)


# -------------------------------------------------------------------- state


def read_json(path: Path, default):
    """PATH's JSON, DEFAULT if the file is missing; a file that is not JSON is an error."""
    try:
        text = path.read_text()
    except FileNotFoundError:
        return default
    except OSError as error:
        raise WatchError(f"cannot read {path}: {error.strerror}") from None
    try:
        return json.loads(text)
    except ValueError as error:
        raise WatchError(f"{path} is not valid JSON ({error}); it is never treated as empty") from None


def write_json(path: Path, data) -> None:
    try:
        path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        temporary = path.with_name(path.name + ".tmp")
        descriptor = os.open(temporary, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
        with os.fdopen(descriptor, "w") as handle:
            handle.write(json.dumps(data, indent=1, sort_keys=True, ensure_ascii=False) + "\n")
        os.replace(temporary, path)
    except OSError as error:
        raise WatchError(f"cannot write {path}: {error.strerror}") from None


def repository_root(start: Path) -> Path | None:
    for directory in (start, *start.parents):
        if (directory / ".git").exists():
            return directory
    return None


class Paths:
    """Where the accepted state (EXPOSURE) and the run's own state (STATE) live."""

    def __init__(self, exposure: Path, state: Path, repository: Path | None = None):
        self.exposure, self.state = Path(exposure), Path(state)
        root = repository_root(SCRIPTS) if repository is None else repository
        for directory in (self.exposure, self.state):
            resolved = directory.resolve()
            if root is not None and (resolved == root.resolve() or root.resolve() in resolved.parents):
                raise WatchError(f"{directory} is inside the repository {root}; "
                                 "exposure state must stay outside it")
        self.activation = self.exposure / "activation.json"
        self.pending = self.state / "pending.json"
        self.narrowings = self.state / "narrowings.json"
        self.record = self.state / "state.json"
        self.history = self.state / "history.jsonl"
        self.lock = self.state / "lock"

    def baseline(self, surface: str) -> Path:
        return self.exposure / "baseline" / f"{surface}.json"


class Lock:
    """An exclusive lock held for a whole command; a second holder gets Busy at once."""

    def __init__(self, path: Path):
        self.path, self.descriptor = path, None

    def __enter__(self):
        try:
            self.path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
            self.descriptor = os.open(self.path, os.O_RDWR | os.O_CREAT, 0o600)
        except OSError as error:
            raise WatchError(f"cannot open the lock {self.path}: {error.strerror}") from None
        try:
            fcntl.flock(self.descriptor, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            os.close(self.descriptor)
            self.descriptor = None
            raise Busy() from None
        return self

    def __exit__(self, *_exception):
        fcntl.flock(self.descriptor, fcntl.LOCK_UN)
        os.close(self.descriptor)
        self.descriptor = None


# ----------------------------------------------------------------- delivery


def client_delivery(client: str | None, monitor: str = DEFAULT_MONITOR):
    """Return the function that sends everything the watch sends.

    It takes a kind, `heartbeat` or `notice`, and a text, and returns
    (delivered, reason). Tests replace it with a stub.
    """

    def deliver(kind: str, text: str = "") -> tuple[bool, str]:
        if not client:
            return False, ("no alert client is configured (`exposure_watch.alert_client` in the "
                           "skill's configuration, or --alert-client)")
        command = [os.path.expanduser(client), "send" if kind == "heartbeat" else kind, monitor]
        try:
            result = subprocess.run(command, input=text, capture_output=True, text=True,
                                    timeout=120, check=False)
        except (OSError, subprocess.SubprocessError) as error:
            return False, f"{os.path.basename(client)} {command[1]}: {error}"
        if result.returncode != 0:
            return False, (f"{os.path.basename(client)} {command[1]} exited {result.returncode}: "
                           + result.stderr.strip()[:300])
        return True, ""

    return deliver


def dashboard_set_row(row: str, state: str, note: str, item: str | None = None) -> tuple[bool, str]:
    """Write a profile row through the dashboard's own `set` command."""
    command = [sys.executable, str(SCRIPTS / "dashboard.py"), "set", row, "--state", state,
               "--basis", "seen", "--note", " ".join(note.split())]
    if item:
        command += ["--item", " ".join(item.split())]
    try:
        result = subprocess.run(command, capture_output=True, text=True, timeout=60,
                                stdin=subprocess.DEVNULL, check=False)
    except (OSError, subprocess.SubprocessError) as error:
        return False, str(error)
    if result.returncode == 0:
        return True, ""
    try:
        return False, json.loads(result.stdout)["reason"]
    except (ValueError, KeyError, TypeError):
        return False, (result.stderr or result.stdout).strip()[:300]


# -------------------------------------------------------------------- watch


class Watch:
    """The comparison, the pending widenings and the notices, over injectable parts."""

    def __init__(self, paths: Paths, surfaces: dict | None = None, deliver=None,
                 set_row=dashboard_set_row, clock=None):
        self.paths = paths
        self.surfaces = default_surfaces() if surfaces is None else surfaces
        self.deliver = deliver or client_delivery(None)
        self.set_row = set_row
        self.clock = clock or (lambda: datetime.datetime.now().astimezone())

    # ---- small readers and writers

    def today(self) -> str:
        return self.clock().date().isoformat()

    def surface(self, name: str) -> dict:
        if name not in self.surfaces:
            raise WatchError(f"unknown surface {name}; known: {', '.join(self.surfaces)}")
        return self.surfaces[name]

    def collect(self, name: str) -> dict:
        self.surface(name)
        return collect_surface(self.surfaces, name)

    def activation(self) -> dict:
        data = read_json(self.paths.activation, {"surfaces": {}})
        if not isinstance(data, dict) or not isinstance(data.get("surfaces"), dict):
            raise WatchError(f"{self.paths.activation} must be an object with `surfaces`")
        return data

    def state_of(self, activation: dict, name: str) -> str:
        state = activation["surfaces"].get(name, {}).get("state", "off")
        if state not in STATES:
            raise WatchError(f"{self.paths.activation}: {name} has the unknown state {state}")
        return state

    def baseline(self, name: str) -> dict | None:
        data = read_json(self.paths.baseline(name), None)
        if data is None:
            return None
        if not isinstance(data, dict) or not isinstance(data.get("facts"), list) \
                or not isinstance(data.get("sources"), dict):
            raise WatchError(f"{self.paths.baseline(name)} must hold `sources` and `facts`")
        data.setdefault("absent", [])
        return data

    def write_baseline(self, name: str, baseline: dict, facts: dict) -> None:
        """Write the surface's baseline, unless the file already says the same."""
        document = {
            "version": 1, "surface": name, "sources": baseline["sources"],
            "facts": [facts[key] for key in sorted(facts)],
            "absent": sorted(baseline["absent"], key=lambda entry: entry["id"]),
        }
        if document != read_json(self.paths.baseline(name), None):
            write_json(self.paths.baseline(name), document)

    def pending_record(self) -> dict:
        data = read_json(self.paths.pending, {"next": 1, "entries": []})
        if not isinstance(data, dict) or not isinstance(data.get("entries"), list):
            raise WatchError(f"{self.paths.pending} must be an object with `entries`")
        return data

    def narrowing_record(self) -> dict:
        """The narrowings recorded and not yet applied: surface, then fact identifier."""
        data = read_json(self.paths.narrowings, {"surfaces": {}})
        if not isinstance(data, dict) or not isinstance(data.get("surfaces"), dict):
            raise WatchError(f"{self.paths.narrowings} must be an object with `surfaces`")
        return data

    def effective_baseline(self, name: str) -> dict | None:
        """The surface's baseline as a comparison sees it, or None without one."""
        baseline = self.baseline(name)
        if baseline is None:
            return None
        return effective(baseline, self.narrowing_record()["surfaces"].get(name, {}))

    def presence_based(self, name: str) -> bool:
        return bool(self.surfaces.get(name, {}).get("presence_based", False))

    def record(self) -> dict:
        data = read_json(self.paths.record, {})
        if not isinstance(data, dict):
            raise WatchError(f"{self.paths.record} must be an object")
        return data

    def log(self, event: str, **details) -> None:
        line = json.dumps({"at": self.clock().isoformat(timespec="seconds"), "event": event,
                           **details}, ensure_ascii=False, sort_keys=True)
        try:
            self.paths.state.mkdir(mode=0o700, parents=True, exist_ok=True)
            descriptor = os.open(self.paths.history, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600)
            with os.fdopen(descriptor, "a") as handle:
                handle.write(line + "\n")
        except OSError as error:
            raise WatchError(f"cannot write {self.paths.history}: {error.strerror}") from None

    def mark_gone(self, row: str, note: str) -> tuple[bool, str]:
        delivered, reason = self.set_row(row, "n/a", note)
        # A row somebody removed by hand has nothing left to mark.
        return (True, "") if not delivered and "no row" in reason else (delivered, reason)

    # ---- one surface

    def compare_surface(self, name: str, result: dict, pending: dict, narrowings: dict,
                        today: str, whole: bool = True) -> dict:
        """Compare one surface, record its narrowings and reconcile its pending widenings.

        Nothing is written here beside the profile: a narrowing goes in
        NARROWINGS, for `apply-narrowings` to move into the baseline.
        """
        report = {"sources": {entry["id"]: entry["status"] for entry in result["sources"]},
                  "facts": len(result["facts"]), "failures": [], "new": 0, "gone": 0,
                  "narrowings": 0, "adopted": 0, "compared": False}
        baseline = self.baseline(name)
        if baseline is None:
            report["failures"].append(f"{name} has no accepted baseline; accept its first output "
                                      "(`accept --surface ... --first-output`)")
            return report
        recorded = narrowings["surfaces"].setdefault(name, {})
        outcome = diff(effective(baseline, recorded), result, today, whole, self.presence_based(name))
        committed = {fact["id"] for fact in baseline["facts"]}
        report["failures"] += [f"{key} could not be read: {reason}" for key, reason in outcome["failed"]]
        report["expected_unread"] = [key for key, _ in outcome["expected_unread"]]
        report["unbaselined"] = outcome["unbaselined"]
        changes = [(narrowing["kind"], narrowing["fact"]) for narrowing in outcome["narrowings"]]
        changes += [("covered", fact) for fact in outcome["adopted"]]
        for kind, fact in changes:
            kept = outcome["facts"].get(fact["id"])     # None once the fact is gone
            if kept is None and fact["id"] not in committed:
                recorded.pop(fact["id"], None)          # it was only ever in the record
            else:
                recorded[fact["id"]] = {"kind": kind, "date": today, "text": fact["text"], "fact": kept}
            if kind == "covered":
                report["adopted"] += 1
                self.log("covered", surface=name, fact=fact["id"], text=fact["text"])
            else:
                report["narrowings"] += 1
                self.log("narrowing", surface=name, kind=kind, fact=fact["id"], text=fact["text"])
        standing = {widening_key(widening): widening for widening in outcome["widenings"]}
        open_keys = set()
        for entry in pending["entries"]:
            if entry["surface"] != name or entry["status"] != "open":
                continue
            widening = standing.get(entry["key"])
            if widening is not None:
                entry.update(fact=widening["fact"], text=widening_text(widening),
                             wide=is_wide(widening["fact"]))
                open_keys.add(entry["key"])
            elif entry["fact"]["source"] in outcome["comparable"] and not (
                    self.presence_based(name) and entry["fact"]["polarity"] == "reach"):
                entry.update(status="gone", closed=today)
                report["gone"] += 1
                self.log("widening-gone", surface=name, id=entry["id"], text=entry["text"])
            else:
                # Its source was not read, or the surface is presence-based and
                # the program is not running now: neither is gone.
                open_keys.add(entry["key"])
        for key, widening in standing.items():
            if key in open_keys:
                continue
            entry = {
                "id": f"w{pending['next']}", "surface": name, "key": key, "kind": widening["kind"],
                "fact": widening["fact"], "previous": widening.get("previous"),
                "text": widening_text(widening), "wide": is_wide(widening["fact"]),
                "status": "open", "first_seen": today, "notified": None, "last_listed": None,
                "closed": None, "note": "",
            }
            pending["next"] += 1
            pending["entries"].append(entry)
            report["new"] += 1
            self.log("widening", surface=name, id=entry["id"], kind=entry["kind"],
                     wide=entry["wide"], text=entry["text"])
        report["open"] = sum(1 for entry in pending["entries"]
                             if entry["surface"] == name and entry["status"] == "open")
        report["compared"] = True
        report["read"] = bool(outcome["comparable"])
        return report

    # ---- commands

    def run(self) -> tuple[int, dict]:
        """The daily comparison of every enabled surface, with its notice and heartbeat."""
        with Lock(self.paths.lock):
            today = self.today()
            activation, pending, record = self.activation(), self.pending_record(), self.record()
            narrowings = self.narrowing_record()
            report: dict = {"date": today, "surfaces": {}, "failures": []}
            states = {name: self.state_of(activation, name) for name in self.surfaces}
            silent = record.setdefault("silent", {})
            for name, state in states.items():
                if state == "off":
                    continue
                surface = self.compare_surface(name, self.collect(name), pending, narrowings, today)
                surface["state"] = state
                report["surfaces"][name] = surface
                failures = surface.pop("failures")
                report["failures"] += failures
                if state == "silent":
                    # A silent day counts only if the surface was really read that day.
                    days = silent.setdefault(name, {"read_days": [], "differences": 0})
                    if surface["compared"] and surface["read"] and not failures \
                            and today not in days["read_days"]:
                        days["read_days"].append(today)
                    days["differences"] += surface["new"] + surface["narrowings"] + surface["adopted"]
            report["notice"] = self._notify(pending, states, record, today, report["failures"])
            complete = bool(report["surfaces"]) and not report["failures"]
            record["last_run"] = {**report, "complete": complete, "heartbeat": "withheld"}
            self.write_narrowings(narrowings)
            write_json(self.paths.pending, pending)
            write_json(self.paths.record, record)
            if not report["surfaces"]:
                report["heartbeat"] = "withheld: no surface is enabled"
                return 0, report
            if complete:
                delivered, reason = self.deliver("heartbeat")
                if not delivered:
                    report["failures"].append(f"the heartbeat could not be sent: {reason}")
                record["last_run"]["heartbeat"] = "sent" if delivered else "failed"
                record["last_run"]["failures"] = report["failures"]
                record["last_run"]["complete"] = delivered
                write_json(self.paths.record, record)
            report["heartbeat"] = record["last_run"]["heartbeat"]
            return (0 if not report["failures"] else 1), report

    def _notify(self, pending: dict, states: dict, record: dict, today: str, failures: list) -> str:
        """Send today's one notice, if anything is due; return what happened."""
        waiting = [entry for entry in pending["entries"]
                   if entry["status"] == "open" and states.get(entry["surface"]) == "active"]
        new = [entry for entry in waiting if not entry["notified"]]
        due = [entry for entry in waiting if entry["notified"]
               and _days_between(entry["last_listed"], today) >= REMINDER_DAYS]
        if not new and not due:
            return "none"
        if record.get("last_notice") == today:
            return "held: one notice a day"
        delivered, reason = self.deliver("notice", notice_text(new, due))
        if not delivered:
            failures.append(f"the notice could not be delivered: {reason}")
            return "failed"
        for entry in new:
            entry["notified"] = today
        for entry in new + due:
            entry["last_listed"] = today
        record["last_notice"] = today
        self.log("notice", new=[entry["id"] for entry in new], reminded=[entry["id"] for entry in due])
        return "sent"

    def compare(self, name: str, provided: dict | None = None) -> tuple[int, dict]:
        """`run` for one surface by hand: nothing is sent and no day is counted."""
        self.surface(name)
        with Lock(self.paths.lock):
            pending, narrowings = self.pending_record(), self.narrowing_record()
            result = self._provided(name, provided) if provided is not None else self.collect(name)
            report = self.compare_surface(name, result, pending, narrowings, self.today(),
                                          whole=provided is None)
            self.write_narrowings(narrowings)
            write_json(self.paths.pending, pending)
            return (0 if not report["failures"] else 1), report

    def write_narrowings(self, narrowings: dict) -> None:
        """Write the recorded narrowings, unless there is nothing to say and no file."""
        narrowings["surfaces"] = {name: recorded for name, recorded in narrowings["surfaces"].items()
                                  if recorded}
        if narrowings["surfaces"] or self.paths.narrowings.exists():
            write_json(self.paths.narrowings, narrowings)

    def _provided(self, name: str, provided: dict) -> dict:
        try:
            return checked_result(name, provided)
        except Unread as reason:
            raise WatchError(f"the facts given for {name} cannot be used: {reason}") from None

    def accept_first_output(self, name: str, note: str = "", provided: dict | None = None) -> dict:
        """Make the current facts of every source that has no baseline yet its baseline."""
        surface = self.surface(name)
        with Lock(self.paths.lock):
            today = self.today()
            result = self._provided(name, provided) if provided is not None else self.collect(name)
            baseline = self.baseline(name) or {"sources": {}, "facts": [], "absent": []}
            read = [entry["id"] for entry in result["sources"] if entry["status"] == READ]
            fresh = [key for key in read if key not in baseline["sources"]]
            unread = {entry["id"]: entry["status"] for entry in result["sources"]
                      if entry["status"] != READ}
            if not fresh:
                raise WatchError(f"{name}: no source without a baseline could be read "
                                 f"(already accepted: {sorted(baseline['sources'])}; unread: {unread})")
            facts = {fact["id"]: fact for fact in baseline["facts"]}
            added = [fact for fact in result["facts"] if fact["source"] in fresh]
            for fact in added:
                facts[fact["id"]] = _accepted(fact, today, "first-output")
            text = (f"baseline accepted {today}: {len(added)} facts from {', '.join(fresh)}"
                    + (f"; {note}" if note else ""))
            written, reason = self.set_row(surface["catalog"], "accepted", text, surface["title"])
            if not written:
                raise WatchError(f"the profile row {surface['catalog']} could not be written: {reason}")
            baseline["sources"].update({key: today for key in fresh})
            self.write_baseline(name, baseline, facts)
            self.log("first-output", surface=name, sources=fresh, facts=len(added), note=note)
            return {"surface": name, "accepted_sources": fresh, "facts": len(added),
                    "wide": sum(1 for fact in added if is_wide(fact)), "unread": unread}

    def _open_entries(self, pending: dict, ids: list[str]) -> list[dict]:
        entries = {entry["id"]: entry for entry in pending["entries"]}
        chosen = []
        for entry_id in ids:
            entry = entries.get(entry_id)
            if entry is None:
                raise WatchError(f"no widening {entry_id}")
            if entry["status"] != "open":
                raise WatchError(f"{entry_id} is not pending: it was closed as {entry['status']}")
            chosen.append(entry)
        return chosen

    def accept(self, ids: list[str], note: str = "") -> dict:
        """Move the chosen pending widenings into the baseline, each with its profile row."""
        with Lock(self.paths.lock):
            today, pending = self.today(), self.pending_record()
            narrowings = self.narrowing_record()
            chosen = self._open_entries(pending, ids)
            baselines = {}
            for entry in chosen:
                name = entry["surface"]
                if name not in baselines:
                    baselines[name] = self.baseline(name)
                    if baselines[name] is None:
                        raise WatchError(f"{name} has no accepted baseline")
            rows = {}
            for entry in chosen:
                row = f"{self.surface(entry['surface'])['catalog']}:{row_instance(entry['fact']['id'])}"
                text = f"accepted {today}" + (f": {note}" if note else "")
                written, reason = self.set_row(row, "accepted", text, entry["text"])
                if not written:
                    raise WatchError(f"the profile row {row} could not be written: {reason}")
                rows[entry["id"]] = row
            for entry in chosen:
                baseline, fact, row = baselines[entry["surface"]], entry["fact"], rows[entry["id"]]
                facts = [old for old in baseline["facts"] if old["id"] != fact["id"]]
                if entry["kind"] == "protection-gone":
                    baseline["absent"] = [old for old in baseline["absent"] if old["id"] != fact["id"]]
                    baseline["absent"].append({"id": fact["id"], "text": fact["text"],
                                               "accepted": today, "row": row})
                else:
                    facts.append({**_accepted(fact, today, "decision"), "row": row})
                baseline["facts"] = facts
                # The decision is the fact's accepted state now, whatever was recorded before.
                narrowings["surfaces"].get(entry["surface"], {}).pop(fact["id"], None)
                entry.update(status="accepted", closed=today, note=note, row=row)
                self.log("accepted", surface=entry["surface"], id=entry["id"], text=entry["text"],
                         row=row, note=note)
            for name, baseline in baselines.items():
                self.write_baseline(name, baseline, {fact["id"]: fact for fact in baseline["facts"]})
            self.write_narrowings(narrowings)
            write_json(self.paths.pending, pending)
            return {"accepted": [{"id": entry["id"], "row": rows[entry["id"]]} for entry in chosen]}

    def close(self, ids: list[str], note: str = "", verify: bool = True) -> dict:
        """Mark the chosen pending widenings reversed, once they no longer stand."""
        with Lock(self.paths.lock):
            today, pending = self.today(), self.pending_record()
            chosen = self._open_entries(pending, ids)
            if verify:
                for name in sorted({entry["surface"] for entry in chosen}):
                    baseline = self.effective_baseline(name)
                    if baseline is None:
                        raise WatchError(f"{name} has no accepted baseline")
                    outcome = diff(baseline, self.collect(name), today,
                                   presence_based=self.presence_based(name))
                    standing = {widening_key(widening) for widening in outcome["widenings"]}
                    for entry in chosen:
                        if entry["surface"] != name:
                            continue
                        if entry["fact"]["source"] not in outcome["comparable"]:
                            raise WatchError(f"{entry['id']} cannot be checked: its source "
                                             f"{entry['fact']['source']} was not read")
                        if entry["key"] in standing:
                            raise WatchError(f"{entry['id']} still stands: {entry['text']}")
            for entry in chosen:
                entry.update(status="reversed", closed=today, note=note)
                self.log("reversed", surface=entry["surface"], id=entry["id"], text=entry["text"],
                         note=note, verified=verify)
            write_json(self.paths.pending, pending)
            return {"reversed": [entry["id"] for entry in chosen]}

    def apply_narrowings(self) -> tuple[int, dict]:
        """Move the recorded narrowings into the baseline files and mark their rows gone.

        A narrowing whose profile row cannot be marked stays recorded, and
        the command fails.
        """
        with Lock(self.paths.lock):
            narrowings = self.narrowing_record()
            applied, failures = [], []
            for name in sorted(narrowings["surfaces"]):
                recorded = narrowings["surfaces"][name]
                baseline = self.baseline(name)
                if baseline is None:
                    raise WatchError(f"{name} has recorded narrowings and no accepted baseline")
                facts = {fact["id"]: fact for fact in baseline["facts"]}
                absent = {entry["id"]: entry for entry in baseline["absent"]}
                for fact_id in sorted(recorded):
                    entry = recorded[fact_id]
                    kept = entry["fact"]
                    row = ""
                    if kept is None:
                        row = facts.get(fact_id, {}).get("row", "")
                    elif kept["polarity"] == "protection":
                        row = absent.get(fact_id, {}).get("row", "")
                    if row:
                        marked, reason = self.mark_gone(
                            row, f"gone {entry['date']}: the exposure watch no longer sees it")
                        if not marked:
                            failures.append(f"a profile row of {name} could not be marked gone: {reason}")
                            self.log("row-failure", surface=name, row=row, reason=reason)
                            continue
                    if kept is None:
                        facts.pop(fact_id, None)
                    else:
                        facts[fact_id] = kept
                        absent.pop(fact_id, None)
                    del recorded[fact_id]
                    applied.append({"surface": name, "kind": entry["kind"], "date": entry["date"],
                                    "text": entry["text"], "row": row})
                    self.log("narrowing-applied", surface=name, kind=entry["kind"], fact=fact_id,
                             text=entry["text"], row=row)
                baseline["absent"] = list(absent.values())
                self.write_baseline(name, baseline, facts)
            self.write_narrowings(narrowings)
            return (1 if failures else 0), {"applied": applied, "failures": failures}

    def accepted(self, name: str, not_seen: bool = False) -> list[dict]:
        """The surface's accepted facts; with NOT_SEEN, only those the current reading lacks."""
        self.surface(name)
        baseline = self.effective_baseline(name)
        if baseline is None:
            raise WatchError(f"{name} has no accepted baseline")
        facts = baseline["facts"]
        if not_seen:
            result = self.collect(name)
            read = {entry["id"] for entry in result["sources"] if entry["status"] == READ}
            unread = sorted({fact["source"] for fact in facts} - read)
            if unread:
                raise WatchError(f"{name} cannot be compared with a reading: {', '.join(unread)} "
                                 "was not read")
            seen = {fact["id"] for fact in result["facts"]}
            facts = [fact for fact in facts if fact["id"] not in seen]
        return [{"id": fact["id"], "text": fact["text"], "wide": is_wide(fact),
                 "accepted": fact.get("accepted"), "row": fact.get("row", "")} for fact in facts]

    def drop(self, name: str, ids: list[str], note: str = "") -> dict:
        """Remove the named accepted reach facts from the surface's baseline.

        For what a review finds is no longer wanted on a presence-based
        surface, where nothing is ever removed by a reading. A fact that is
        still there at the next reading is then a new widening.
        """
        self.surface(name)
        with Lock(self.paths.lock):
            today = self.today()
            baseline, narrowings = self.baseline(name), self.narrowing_record()
            if baseline is None:
                raise WatchError(f"{name} has no accepted baseline")
            facts = {fact["id"]: fact for fact in baseline["facts"]}
            for fact_id in ids:
                if fact_id not in facts:
                    raise WatchError(f"{name} has no accepted fact {fact_id} in its baseline file "
                                     "(run `apply-narrowings` first if it was recorded since the "
                                     "last review)")
                if facts[fact_id]["polarity"] != "reach":
                    raise WatchError(f"{fact_id} is a protection: its absence is a widening to "
                                     "accept, not a fact to drop")
            dropped, failure = [], ""
            for fact_id in ids:
                row = facts[fact_id].get("row", "")
                if row:
                    marked, reason = self.mark_gone(
                        row, f"dropped {today}: " + (note or "removed from the accepted baseline at a review"))
                    if not marked:
                        failure = f"the profile row {row} could not be marked: {reason}"
                        break
                fact = facts.pop(fact_id)
                narrowings["surfaces"].get(name, {}).pop(fact_id, None)
                dropped.append(fact_id)
                self.log("dropped", surface=name, fact=fact_id, text=fact["text"], row=row, note=note)
            self.write_baseline(name, baseline, facts)
            self.write_narrowings(narrowings)
            if failure:
                raise WatchError(failure)
            return {"surface": name, "dropped": dropped}

    def set_state(self, name: str, state: str, force: bool = False) -> dict:
        self.surface(name)
        if state not in STATES:
            raise WatchError(f"a surface is one of {', '.join(STATES)}")
        with Lock(self.paths.lock):
            activation, record = self.activation(), self.record()
            old = self.state_of(activation, name)
            if state != "off" and self.baseline(name) is None:
                raise WatchError(f"{name} has no accepted baseline; accept its first output first")
            days = len(record.get("silent", {}).get(name, {}).get("read_days", []))
            if state == "active" and not force and (old != "silent" or days < SILENT_DAYS):
                raise WatchError(
                    f"{name} has been read on {days} silent day{'' if days == 1 else 's'}, not "
                    f"{SILENT_DAYS}; turn its notices on with --force only on the owner's decision")
            activation["surfaces"][name] = {"state": state, "since": self.today()}
            record.setdefault("silent", {}).pop(name, None)
            write_json(self.paths.activation, activation)
            write_json(self.paths.record, record)
            self.log("state", surface=name, state=state, was=old, forced=force)
            return {"surface": name, "state": state, "was": old}

    def pending(self, everything: bool = False) -> list[dict]:
        entries = self.pending_record()["entries"]
        return [entry for entry in entries if everything or entry["status"] == "open"]

    def status(self) -> dict:
        activation, record = self.activation(), self.record()
        entries = self.pending_record()["entries"]
        recorded = self.narrowing_record()["surfaces"]
        last = record.get("last_run", {})
        surfaces = {}
        for name in self.surfaces:
            baseline = self.baseline(name)
            ran = last.get("surfaces", {}).get(name, {})
            days = record.get("silent", {}).get(name)
            surfaces[name] = {
                "state": self.state_of(activation, name),
                "since": activation["surfaces"].get(name, {}).get("since"),
                "baseline_facts": len(baseline["facts"]) if baseline else None,
                "baseline_sources": sorted(baseline["sources"]) if baseline else [],
                "presence_based": self.presence_based(name),
                "pending": sum(1 for entry in entries
                               if entry["surface"] == name and entry["status"] == "open"),
                "narrowings_to_apply": len(recorded.get(name, {})),
                "last_sources": ran.get("sources", {}),
                "expected_unread": ran.get("expected_unread", []),
                "awaiting_first_baseline": ran.get("unbaselined", []),
            }
            if surfaces[name]["state"] == "silent":
                days = days or {"read_days": [], "differences": 0}
                surfaces[name]["silent"] = {"days_read": len(days["read_days"]), "of": SILENT_DAYS,
                                            "differences": days["differences"]}
        return {
            "exposure": str(self.paths.exposure), "state": str(self.paths.state),
            "surfaces": surfaces,
            "last_run": {key: last.get(key) for key in ("date", "complete", "failures", "notice",
                                                        "heartbeat")} if last else None,
            "last_notice": record.get("last_notice"),
        }


def _days_between(earlier: str, later: str) -> int:
    return (datetime.date.fromisoformat(later) - datetime.date.fromisoformat(earlier)).days


# ---------------------------------------------------------------------- CLI


def configured() -> tuple[Paths, dict]:
    """The paths and settings from the skill's configuration (the one `dashboard.py` reads)."""
    dashboard = load_sibling("dashboard.py")
    try:
        config = dashboard.load_config()
    except dashboard.DashboardError as error:
        raise WatchError(str(error)) from None
    state = os.environ.get("EXPOSURE_WATCH_STATE_DIR")
    paths = Paths(dashboard.profile_path(config).parent / "exposure",
                  Path(state) if state else Path.home() / ".local/state/exposure-watch")
    settings = config.get("exposure_watch", {})
    if not isinstance(settings, dict):
        raise WatchError("`exposure_watch` in the configuration must be an object")
    return paths, settings


def counts(result: dict) -> dict:
    facts = result["facts"]
    return {"surface": result["surface"], "sources": {entry["id"]: entry["status"]
                                                     for entry in result["sources"]},
            "facts": len(facts),
            "reach": sum(1 for fact in facts if fact["polarity"] == "reach"),
            "protection": sum(1 for fact in facts if fact["polarity"] == "protection"),
            "wide": sum(1 for fact in facts if is_wide(fact))}


def facts_file(path: str | None) -> dict | None:
    if path is None:
        return None
    data = read_json(Path(path), None)
    if data is None:
        raise WatchError(f"no file {path}")
    if isinstance(data, dict) and isinstance(data.get("surfaces"), list) and len(data["surfaces"]) == 1:
        data = data["surfaces"][0]
    return data


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    commands = parser.add_subparsers(dest="command", required=True)
    collect = commands.add_parser("collect", help="print each surface's facts as JSON")
    collect.add_argument("--surface")
    collect.add_argument("--counts", action="store_true", help="print counts, no fact")
    run = commands.add_parser("run", help="the daily comparison")
    run.add_argument("--alert-client")
    run.add_argument("--monitor")
    compare = commands.add_parser("compare", help="compare one surface by hand; sends nothing")
    compare.add_argument("--surface", required=True)
    compare.add_argument("--from", dest="source_file")
    pending = commands.add_parser("pending", help="list the widenings nobody has decided on")
    pending.add_argument("--all", action="store_true", help="include the closed ones")
    accept = commands.add_parser("accept", help="move pending widenings into the baseline")
    accept.add_argument("ids", nargs="*")
    accept.add_argument("--surface")
    accept.add_argument("--first-output", action="store_true")
    accept.add_argument("--from", dest="source_file")
    accept.add_argument("--note", default="")
    close = commands.add_parser("close", help="mark pending widenings reversed")
    close.add_argument("ids", nargs="+")
    close.add_argument("--note", default="")
    close.add_argument("--unverified", action="store_true", help="do not check that it no longer stands")
    commands.add_parser("apply-narrowings",
                        help="move the recorded narrowings into the baseline and the profile")
    accepted = commands.add_parser("accepted", help="list a surface's accepted facts")
    accepted.add_argument("--surface", required=True)
    accepted.add_argument("--not-seen", action="store_true",
                          help="only those the current reading lacks")
    drop = commands.add_parser("drop", help="remove accepted reach facts from a surface's baseline")
    drop.add_argument("ids", nargs="+")
    drop.add_argument("--surface", required=True)
    drop.add_argument("--note", default="")
    state = commands.add_parser("set-state", help="turn a surface off, silent or active")
    state.add_argument("surface")
    state.add_argument("state", choices=STATES)
    state.add_argument("--force", action="store_true")
    commands.add_parser("status", help="each surface's state, without any fact")
    args = parser.parse_args(argv)

    def show(data) -> None:
        print(json.dumps(data, indent=1, ensure_ascii=False))

    try:
        if args.command == "collect":
            surfaces = default_surfaces()
            if args.surface and args.surface not in surfaces:
                raise WatchError(f"unknown surface {args.surface}; known: {', '.join(surfaces)}")
            results = [collect_surface(surfaces, name) for name in surfaces
                       if args.surface in (None, name)]
            show({"surfaces": [counts(result) if args.counts else result for result in results]})
            return 0
        paths, settings = configured()
        deliver = None
        if args.command == "run":
            deliver = client_delivery(args.alert_client or settings.get("alert_client"),
                                      args.monitor or settings.get("monitor") or DEFAULT_MONITOR)
        watch = Watch(paths, deliver=deliver)
        if args.command == "run":
            status, report = watch.run()
            show(report)
            return status
        if args.command == "compare":
            status, report = watch.compare(args.surface, facts_file(args.source_file))
            show(report)
            return status
        if args.command == "pending":
            show(watch.pending(args.all))
        elif args.command == "accept":
            if args.first_output:
                if not args.surface or args.ids:
                    raise WatchError("--first-output takes --surface and no widening")
                show(watch.accept_first_output(args.surface, args.note, facts_file(args.source_file)))
            elif not args.ids or args.surface or args.source_file:
                raise WatchError("name the widenings to accept, or use --surface S --first-output")
            else:
                show(watch.accept(args.ids, args.note))
        elif args.command == "close":
            show(watch.close(args.ids, args.note, verify=not args.unverified))
        elif args.command == "apply-narrowings":
            status, report = watch.apply_narrowings()
            show(report)
            return status
        elif args.command == "accepted":
            show(watch.accepted(args.surface, args.not_seen))
        elif args.command == "drop":
            show(watch.drop(args.surface, args.ids, args.note))
        elif args.command == "set-state":
            show(watch.set_state(args.surface, args.state, args.force))
        elif args.command == "status":
            show(watch.status())
        return 0
    except Busy:
        print(json.dumps({"status": "busy", "reason": "another exposure-watch command is running"}))
        return EXIT_BUSY
    except WatchError as error:
        print(json.dumps({"status": "error", "reason": str(error)}))
        return 2


if __name__ == "__main__":
    sys.exit(main())
