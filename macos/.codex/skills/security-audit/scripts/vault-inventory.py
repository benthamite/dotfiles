#!/usr/bin/env python3
"""Metadata-only inventory of a password manager's vault.

    vault-inventory.py managers
    vault-inventory.py status --manager NAME [--command PROGRAM [ARG ...]]
    vault-inventory.py list   --manager NAME [--database FILE] [--counts-only]
                              [--out FILE] [--command PROGRAM [ARG ...]]
    vault-inventory.py health --manager bitwarden [--check-exposed]
                              [--counts-only] [--out FILE]

This script runs the password manager's own command-line tool, reads its
output in memory and prints item titles, sign-in names, website host names
and counts. It never prints, stores or forwards a password, one-time-code
seed, note or any other field, and it never relays the tool's own output or
error text: several of these tools print every secret in the vault, which is
why the agent runs this script and never the tool's listing command itself.

It unlocks nothing. A tool that needs the owner's main password is run by
the owner in their own terminal, where the tool prompts them; `--out FILE`
then leaves the metadata in a private file (mode 0600) for the agent to
read and delete. `references/password-managers.md` says which case applies
to each manager. `--command` replaces the program run, for a setup that
reaches the tool through a wrapper.

`health` reads Bitwarden's own password report: weak and reused passwords
by item title. `--check-exposed` lets that report query Have I Been Pwned,
one request per login; without it the report makes no network request.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from collections import Counter
from pathlib import Path
from urllib.parse import urlparse

MAX_TEXT = 120


class InventoryError(Exception):
    pass


def clean(value) -> str | None:
    """A printable, bounded copy of a title or sign-in name."""
    if not isinstance(value, str):
        return None
    text = "".join(character for character in value if character.isprintable()).strip()
    return text[:MAX_TEXT] or None


def host(value) -> str | None:
    """The host name of a URL: paths and queries can carry tokens."""
    if not isinstance(value, str) or not value.strip():
        return None
    text = value.strip()
    parsed = urlparse(text if "://" in text else "//" + text)
    name = parsed.hostname
    if not name or not re.fullmatch(r"[A-Za-z0-9.-]{1,253}", name):
        return None
    return name.lower()


def entry(title, username=None, urls=(), vault=None, kind=None, one_time_code=None, passkey=None,
          changed=None) -> dict:
    hosts = sorted({name for name in (host(url) for url in urls) if name})
    return {"title": clean(title), "username": clean(username), "hosts": hosts, "vault": clean(vault),
            "kind": clean(kind), "one_time_code": one_time_code, "passkey": passkey,
            "changed": clean(changed)[:10] if clean(changed) else None}


def run(command: list[str], interactive: bool = False) -> str:
    """The tool's standard output, kept in memory. Its error text is never
    relayed; when the owner runs this at a terminal, the tool may prompt."""
    at_terminal = interactive and sys.stdin.isatty()
    try:
        result = subprocess.run(
            command, stdout=subprocess.PIPE, text=True, check=False,
            stdin=None if at_terminal else subprocess.DEVNULL,
            stderr=None if at_terminal else subprocess.DEVNULL,
            timeout=None if at_terminal else 180)
    except FileNotFoundError:
        raise InventoryError(f"{command[0]} is not installed or not on PATH") from None
    except subprocess.TimeoutExpired:
        raise InventoryError(f"{command[0]} did not answer in time (is it waiting for an unlock?)") from None
    if result.returncode != 0:
        raise InventoryError(f"{command[0]} exited with status {result.returncode}: "
                             "it is locked, signed out or refused the request")
    return result.stdout


def parse_json(text: str, tool: str):
    try:
        return json.loads(text)
    except ValueError:
        raise InventoryError(f"{tool} did not print JSON; its output was discarded") from None


def records(data, tool: str, key: str | None = None) -> list[dict]:
    if key and isinstance(data, dict):
        data = data.get(key)
    if not isinstance(data, list):
        raise InventoryError(f"{tool} printed JSON in an unexpected shape; its output was discarded")
    return [record for record in data if isinstance(record, dict)]


def first(record: dict, *keys):
    for key in keys:
        value = record.get(key)
        if isinstance(value, str) and value.strip():
            return value
    return None


# ------------------------------------------------------------- 1Password

def onepassword_status(command, _args) -> str:
    run(command + ["vault", "list", "--format", "json"])
    return "unlocked"


def onepassword_list(command, _args) -> list[dict]:
    data = records(parse_json(run(command + ["item", "list", "--format", "json"]), command[0]), command[0])
    found = []
    for record in data:
        urls = [url.get("href") for url in record.get("urls") or [] if isinstance(url, dict)]
        vault = record.get("vault") if isinstance(record.get("vault"), dict) else {}
        found.append(entry(record.get("title"), record.get("additional_information"), urls, vault.get("name"),
                           str(record.get("category") or "").lower() or None,
                           changed=record.get("updated_at")))
    return found


# ------------------------------------------------------------- Bitwarden

BITWARDEN_TYPES = {1: "login", 2: "secure note", 3: "card", 4: "identity", 5: "ssh key"}


def bitwarden_status(command, _args) -> str:
    data = parse_json(run(command + ["status"]), command[0])
    status = data.get("status") if isinstance(data, dict) else None
    if status not in ("unlocked", "locked", "unauthenticated"):
        raise InventoryError(f"{command[0]} reported a status this script does not know")
    return "signed-out" if status == "unauthenticated" else status


def bitwarden_list(command, _args) -> list[dict]:
    data = records(parse_json(run(command + ["list", "items"]), command[0]), command[0])
    found = []
    for record in data:
        login = record.get("login") if isinstance(record.get("login"), dict) else {}
        urls = [uri.get("uri") for uri in login.get("uris") or [] if isinstance(uri, dict)]
        is_login = record.get("type") == 1
        found.append(entry(
            record.get("name"), login.get("username"), urls,
            "organization" if record.get("organizationId") else "personal",
            BITWARDEN_TYPES.get(record.get("type")),
            one_time_code=bool(login.get("totp")) if is_login else None,
            passkey=bool(login.get("fido2Credentials")) if is_login else None,
            changed=login.get("passwordRevisionDate") or record.get("revisionDate")))
    return found


def bitwarden_health(command, args) -> dict:
    request = command + ["report", "password-health"]
    if not args.check_exposed:
        request.append("--no-check-exposed")
    data = records(parse_json(run(request), command[0]), command[0])
    weak, reused, exposed = [], [], []
    for record in data:
        title = clean(record.get("name"))
        strength = record.get("passwordStrength")
        if isinstance(strength, int) and strength <= 2:
            weak.append(title)
        if isinstance(record.get("reuseCount"), int) and record["reuseCount"] > 1:
            reused.append(title)
        if record.get("exposed") is True:
            exposed.append(title)
    return {"logins_with_a_password": len(data), "weak": sorted(filter(None, weak)),
            "reused": sorted(filter(None, reused)),
            "exposed": sorted(filter(None, exposed)) if args.check_exposed else None}


# -------------------------------------------------------------- Dashlane

def dashlane_status(command, _args) -> str:
    run(command + ["devices", "list"])
    return "unlocked"


def dashlane_list(command, _args) -> list[dict]:
    data = records(parse_json(run(command + ["password", "-o", "json"], interactive=True), command[0]),
                   command[0])
    return [entry(first(record, "title", "name"), first(record, "login", "email", "secondaryLogin"),
                  [first(record, "url", "useFixedUrl", "userSelectedUrl")], kind="login",
                  one_time_code=bool(first(record, "otpSecret", "otpUrl")),
                  changed=None)
            for record in data]


# ----------------------------------------------------------- Proton Pass

def proton_status(command, _args) -> str:
    run(command + ["info"])
    return "unlocked"


def proton_list(command, _args) -> list[dict]:
    data = records(parse_json(run(command + ["item", "list", "--output", "json"]), command[0]),
                   command[0], key="items")
    return [entry(first(record, "title", "name"), first(record, "username", "email"),
                  record.get("urls") if isinstance(record.get("urls"), list) else [],
                  first(record, "vault_name"), first(record, "type", "item_type"))
            for record in data]


# -------------------------------------------------------------- KeePassXC

def keepassxc_status(command, _args) -> str:
    run(command + ["--version"])
    return "installed; a database is unlocked by its owner for each read"


def keepassxc_list(command, args) -> list[dict]:
    if not args.database:
        raise InventoryError("KeePassXC needs --database FILE")
    database = os.path.expanduser(args.database)
    if not os.path.isfile(database):
        raise InventoryError("the --database file does not exist")
    text = run(command + ["ls", "-R", "-f", database], interactive=True)
    found = []
    for line in text.splitlines():
        path = line.strip()
        if not path or path.endswith("/"):
            continue
        group, _, title = path.rpartition("/")
        if group.split("/")[0] in ("Recycle Bin", "Papelera de reciclaje"):
            continue
        found.append(entry(title, vault=group or None))
    return found


MANAGERS = {
    "1password": {"name": "1Password", "program": "op", "status": onepassword_status,
                  "list": onepassword_list, "run_by": "agent"},
    "bitwarden": {"name": "Bitwarden", "program": "bw", "status": bitwarden_status,
                  "list": bitwarden_list, "health": bitwarden_health, "run_by": "owner"},
    "dashlane": {"name": "Dashlane", "program": "dcli", "status": dashlane_status,
                 "list": dashlane_list, "run_by": "agent"},
    "proton-pass": {"name": "Proton Pass", "program": "pass-cli", "status": proton_status,
                    "list": proton_list, "run_by": "agent"},
    "keepassxc": {"name": "KeePassXC", "program": "keepassxc-cli", "status": keepassxc_status,
                  "list": keepassxc_list, "run_by": "owner"},
}


def summarize(manager: str, entries: list[dict], counts_only: bool) -> dict:
    names = Counter(item["username"].lower() for item in entries if item["username"])
    kinds = Counter(item["kind"] or "unknown" for item in entries)
    known_codes = [item for item in entries if item["one_time_code"] is not None]
    report = {
        "manager": MANAGERS[manager]["name"],
        "items": len(entries),
        "by_kind": dict(sorted(kinds.items())),
        "distinct_sign_in_names": len(names),
        "items_with_a_one_time_code": (sum(1 for item in known_codes if item["one_time_code"])
                                       if known_codes else None),
        "items_with_a_passkey": (sum(1 for item in entries if item["passkey"])
                                 if any(item["passkey"] is not None for item in entries) else None),
    }
    if not counts_only:
        report["sign_in_names"] = dict(names.most_common())
        report["entries"] = entries
    return report


def emit(report: dict, out: str | None) -> None:
    text = json.dumps(report, indent=1, ensure_ascii=False) + "\n"
    if not out:
        sys.stdout.write(text)
        return
    path = Path(os.path.expanduser(out))
    temporary = path.with_name(path.name + ".tmp")
    descriptor = os.open(temporary, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(descriptor, "w") as handle:
        handle.write(text)
    os.chmod(temporary, 0o600)
    os.replace(temporary, path)
    print(json.dumps({"written": str(path), "mode": "0600"}))


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n", 1)[0])
    commands = parser.add_subparsers(dest="action", required=True)
    commands.add_parser("managers")
    for action in ("status", "list", "health"):
        sub = commands.add_parser(action)
        sub.add_argument("--manager", required=True, choices=sorted(MANAGERS))
        sub.add_argument("--command", nargs="+")
        if action != "status":
            sub.add_argument("--counts-only", action="store_true")
            sub.add_argument("--out")
        if action == "list":
            sub.add_argument("--database")
        if action == "health":
            sub.add_argument("--check-exposed", action="store_true")
    args = parser.parse_args(argv)
    try:
        if args.action == "managers":
            print(json.dumps([{"manager": key, "name": spec["name"], "program": spec["program"],
                               "run_by": spec["run_by"], "health": "health" in spec}
                              for key, spec in MANAGERS.items()], indent=1))
            return 0
        spec = MANAGERS[args.manager]
        command = list(args.command) if args.command else [spec["program"]]
        if args.action == "status":
            print(json.dumps({"manager": spec["name"], "status": spec["status"](command, args)}))
        elif args.action == "list":
            emit(summarize(args.manager, spec["list"](command, args), args.counts_only), args.out)
        else:
            if "health" not in spec:
                raise InventoryError(f"{spec['name']} has no report this script can read; "
                                     "ask the owner for the counts from the app")
            report = spec["health"](command, args)
            if args.counts_only:
                report = {key: len(value) if isinstance(value, list) else value
                          for key, value in report.items()}
            emit({"manager": spec["name"], **report}, args.out)
    except InventoryError as error:
        print(json.dumps({"error": str(error)}))
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
