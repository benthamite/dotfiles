#!/usr/bin/env python3
"""Cluster session-learning records by mechanism, and report or resolve clusters.

Run through `learning-record` (same directory), which dispatches here:

  learning-record find WORD...     clusters whose slug, title or target match
  learning-record list             open clusters, most recurrent first
  learning-record cluster SLUG     every candidate of one cluster
  learning-record check DRAFT      validate a draft record before publishing
  learning-record digest [--send]  the weekly email text; --send emails it
                                   (weekly, by com.stafforini.learning-digest)
  learning-record resolve SLUG --status implemented|rejected [--note TEXT]
                                   record the decision, archive finished records

A record is one Markdown file per session.  Each `## ` section is a candidate
with the fields Mechanism, Target, Observed, Proposed change, Evidence, Value.
Candidates that share a Mechanism slug form a cluster; a cluster's weight is
the number of distinct sessions that reported it.  Records written before
December 2026 have no Mechanism field and are ignored here.

State lives beside the inbox: `mechanisms.json` (decisions) and
`digest-state.json` (what the last email showed).
"""

import argparse
import datetime
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

FIELDS = ("Mechanism", "Target", "Observed", "Proposed change", "Evidence", "Value")
SLUG = re.compile(r"^[a-z0-9]+(-[a-z0-9]+)+$")
MAX_CANDIDATES = 2
MIN_VALUE = 60
# A single-session cluster reaches the digest only at this value.
SOLO_VALUE = 80
# A rejected mechanism is raised again after this many later sessions.
REJECTED_REOPEN = 3
DIGEST_TOP = 5
GMAIL = Path.home() / "repos/dotfiles/claude/bin/gmail.py"


def root():
    inbox = os.environ.get("SESSION_LEARNING_INBOX")
    return Path(inbox).parent if inbox else Path.home() / "repos/dotfiles/.agent-learnings"


def parse(text):
    """Return (captured date or None, list of candidate dicts) for one record."""
    captured = re.search(r"^Captured:\s*(\d{4}-\d{2}-\d{2})", text, re.M)
    candidates = []
    for section in re.split(r"^## ", text, flags=re.M)[1:]:
        title, _, body = section.partition("\n")
        fields = {}
        matches = list(re.finditer(r"^\*\*([A-Za-z ]+):\*\*[ \t]*", body, re.M))
        for i, match in enumerate(matches):
            end = matches[i + 1].start() if i + 1 < len(matches) else len(body)
            fields[match.group(1)] = body[match.end():end].strip()
        if "Mechanism" in fields:
            candidates.append({"title": title.strip(), **fields})
    return (captured.group(1) if captured else None), candidates


def records():
    """Yield (path, archived, captured, candidates) for every new-format record."""
    base = root()
    for archived, pattern in ((False, "inbox/*.md"), (True, "archive/*/*.md")):
        for path in sorted(base.glob(pattern)):
            captured, candidates = parse(path.read_text(errors="replace"))
            if candidates:
                yield path, archived, captured or "", candidates


def decisions():
    path = root() / "mechanisms.json"
    return json.loads(path.read_text()) if path.exists() else {}


def clusters():
    """Return {slug: cluster}; a cluster counts each session once."""
    decided = decisions()
    result = {}
    for path, archived, captured, candidates in records():
        for candidate in candidates:
            slug = candidate["Mechanism"].strip("` ")
            cluster = result.setdefault(slug, {"slug": slug, "items": [], "sessions": set()})
            cluster["items"].append({"path": path, "archived": archived, "captured": captured, **candidate})
            cluster["sessions"].add(path.stem)
    for slug, cluster in result.items():
        cluster["items"].sort(key=lambda item: item["captured"])
        decision = decided.get(slug)
        # Sessions that reported the mechanism after its decision was recorded.
        later = len(cluster["sessions"] - set(decision["sessions"])) if decision else 0
        if not decision:
            state, weight = "open", len(cluster["sessions"])
        elif decision["status"] == "implemented" and later:
            state, weight = "recurred after fix", later
        elif decision["status"] == "rejected" and later >= REJECTED_REOPEN:
            state, weight = "recurred after rejection", later
        else:
            state, weight = decision["status"], later
        values = [int(m.group()) for i in cluster["items"] if (m := re.match(r"\d+", i.get("Value", "")))]
        cluster.update(state=state, weight=weight, value=max(values, default=0),
                       latest=cluster["items"][-1], decision=decision)
    return result


def is_live(cluster):
    return cluster["state"] not in ("implemented", "rejected")


def ranked(live_only=True):
    found = [c for c in clusters().values() if is_live(c) or not live_only]
    return sorted(found, key=lambda c: (not c["state"].startswith("recurred"), -c["weight"], -c["value"], c["slug"]))


def line(cluster):
    latest = cluster["latest"]
    return (f"{cluster['slug']}  [{cluster['state']}, {cluster['weight']} session(s), value {cluster['value']}]"
            f"  {latest['title']}  -> {latest.get('Target', '?')}")


def command_find(args):
    words = [w.lower() for w in args.words]
    for cluster in ranked(live_only=False):
        text = " ".join([cluster["slug"]] + [f"{i['title']} {i.get('Target', '')}" for i in cluster["items"]]).lower()
        if any(word in text for word in words):
            print(line(cluster))


def command_list(args):
    for cluster in ranked(live_only=not args.all):
        print(line(cluster))


def command_cluster(args):
    cluster = clusters().get(args.slug)
    if not cluster:
        sys.exit(f"no such mechanism: {args.slug}")
    print(line(cluster))
    if cluster["decision"]:
        print(f"Decision: {json.dumps(cluster['decision'])}")
    for item in cluster["items"]:
        print(f"\n--- {item['path']} ({item['captured']})\n## {item['title']}")
        for field in FIELDS[1:]:
            print(f"**{field}:** {item.get(field, '')}")


def check(text):
    """Return a list of problems with a draft record."""
    captured, candidates = parse(text)
    problems = []
    if not captured:
        problems.append("missing 'Captured: YYYY-MM-DD' line")
    sections = len(re.findall(r"^## ", text, re.M))
    if sections != len(candidates):
        problems.append("a '## ' section has no **Mechanism:** field")
    if not candidates:
        problems.append("no candidates; publish nothing instead")
    if len(candidates) > MAX_CANDIDATES:
        problems.append(f"{len(candidates)} candidates; the limit is {MAX_CANDIDATES}: keep the most valuable")
    known = clusters()
    for candidate in candidates:
        slug = candidate["Mechanism"].strip("` ")
        for field in FIELDS:
            if not candidate.get(field):
                problems.append(f"{candidate['title']}: missing **{field}:**")
        if not SLUG.match(slug):
            problems.append(f"{candidate['title']}: mechanism '{slug}' is not a lowercase hyphenated slug")
        value = re.fullmatch(r"(\d{1,3})(/100)?", candidate.get("Value", ""))
        if not value or int(value.group(1)) > 100:
            problems.append(f"{candidate['title']}: Value must be a number from 0 to 100")
        elif int(value.group(1)) < MIN_VALUE and slug not in known:
            problems.append(f"{candidate['title']}: value below {MIN_VALUE} and the mechanism has not been "
                            "seen before; drop it")
    return problems


def command_check(args):
    problems = check(Path(args.draft).read_text())
    for problem in problems:
        print(f"learning-record: {problem}", file=sys.stderr)
    sys.exit(6 if problems else 0)


def digest_text(previous):
    """Return (markdown or None, new state).  Only clusters that are new or grew are shown."""
    live = ranked()
    eligible = [c for c in live
                if c["state"].startswith("recurred") or c["weight"] >= 2 or c["value"] >= SOLO_VALUE]
    fresh = [c for c in eligible if c["weight"] > previous.get(c["slug"], 0)]
    state = {c["slug"]: c["weight"] for c in eligible}
    if not fresh:
        return None, state
    shown = fresh[:DIGEST_TOP]
    out = [f"{len(shown)} agent-learning cluster(s) are new or grew this week. "
           "To act on them, start a session in dotfiles and run /learning-review.", ""]
    for number, cluster in enumerate(shown, 1):
        latest = cluster["latest"]
        out += [f"## {number}. {latest['title']}",
                f"- Mechanism: `{cluster['slug']}` ({cluster['state']}; {cluster['weight']} session(s); "
                f"value {cluster['value']})",
                f"- Target: {latest.get('Target', '?')}",
                f"- Observed: {latest.get('Observed', '')}",
                f"- Proposed change: {latest.get('Proposed change', '')}", ""]
    rest = len(live) - len(shown)
    if rest:
        out.append(f"{rest} other cluster(s) are open: `learning-record list`.")
    return "\n".join(out), state


def send_email(subject, text):
    command = [sys.executable, str(GMAIL), "--account", "personal"]
    address = subprocess.run([*command, "whoami"], text=True, capture_output=True, timeout=60)
    if address.returncode != 0 or "@" not in address.stdout:
        raise RuntimeError(f"digest not delivered: cannot read the address: {address.stderr.strip()[-300:]}")
    result = subprocess.run([*command, "send", "--to", address.stdout.strip(), "--subject", subject,
                             "--body", text, "--markdown", "--programmatic"],
                            text=True, capture_output=True, timeout=60)
    if result.returncode != 0:
        raise RuntimeError(f"digest not delivered: {result.stderr.strip()[-300:]}")


def command_digest(args):
    state_file = root() / "digest-state.json"
    previous = json.loads(state_file.read_text()) if state_file.exists() else {}
    text, state = digest_text(previous)
    if text is None:
        print("nothing new to report")
    elif args.send:
        send_email("Agent learnings: weekly clusters", text)
        print("digest sent")
    else:
        print(text)
    # The state advances only once the email has gone out.
    if args.send:
        state_file.write_text(json.dumps(state, indent=2, sort_keys=True) + "\n")
    if args.heartbeat:
        heartbeat = Path(args.heartbeat).expanduser()
        heartbeat.parent.mkdir(parents=True, exist_ok=True)
        heartbeat.write_text(datetime.datetime.now().isoformat() + "\n")


def command_resolve(args):
    found = clusters()
    if args.slug not in found:
        sys.exit(f"no such mechanism: {args.slug}")
    base = root()
    today = datetime.date.today().isoformat()
    decided = decisions()
    decided[args.slug] = {"status": args.status, "date": today, "note": args.note or "",
                          "sessions": sorted(found[args.slug]["sessions"])}
    (base / "mechanisms.json").write_text(json.dumps(decided, indent=2, sort_keys=True) + "\n")
    # A record leaves the inbox once every mechanism it names has a decision.
    moved = 0
    for path, archived, _captured, candidates in list(records()):
        if archived or any(c["Mechanism"].strip("` ") not in decided for c in candidates):
            continue
        target = base / "archive" / today
        target.mkdir(parents=True, exist_ok=True)
        shutil.move(str(path), str(target / path.name))
        moved += 1
    print(f"{args.slug}: {args.status}; {moved} record(s) archived")


def main():
    parser = argparse.ArgumentParser(prog="learning-record")
    sub = parser.add_subparsers(dest="command", required=True)
    find = sub.add_parser("find")
    find.add_argument("words", nargs="+")
    find.set_defaults(run=command_find)
    listing = sub.add_parser("list")
    listing.add_argument("--all", action="store_true", help="include decided clusters")
    listing.set_defaults(run=command_list)
    cluster = sub.add_parser("cluster")
    cluster.add_argument("slug")
    cluster.set_defaults(run=command_cluster)
    checker = sub.add_parser("check")
    checker.add_argument("draft")
    checker.set_defaults(run=command_check)
    digest = sub.add_parser("digest")
    digest.add_argument("--send", action="store_true")
    digest.add_argument("--heartbeat", help="file to rewrite after a successful run (launchd audit)")
    digest.set_defaults(run=command_digest)
    resolve = sub.add_parser("resolve")
    resolve.add_argument("slug")
    resolve.add_argument("--status", required=True, choices=("implemented", "rejected"))
    resolve.add_argument("--note")
    resolve.set_defaults(run=command_resolve)
    args = parser.parse_args()
    args.run(args)


if __name__ == "__main__":
    main()
