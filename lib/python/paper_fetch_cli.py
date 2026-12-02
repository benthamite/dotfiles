#!/usr/bin/env python3
"""Download a paper by DOI, URL, arXiv id, title or Anna's Archive md5.

    paper-fetch get IDENT [--out DIR] [--name STEM] [--author NAME] [--md5 MD5] [--budget-group NAME] [--json]
    paper-fetch collect JOB.json [--out DIR] [--name STEM] [--json]
    paper-fetch browse [JOB.json | JOBDIR ...] [--out DIR] [--limit N] [--retry] [--annas-search QUERY] [--preflight]
    paper-fetch book-candidates --target TARGET.json --out CANDIDATES.json [--annas-search-html FILE]
    paper-fetch book-register CANDIDATES.json --file LOCAL.pdf --source URL --out NEW.json
    paper-fetch book-stage CANDIDATES.json --md5 MD5 --out DIR [--file LOCAL.pdf] [--budget-group NAME]
    paper-fetch book-inspect LOCAL.pdf --out NEW-DIR [--pages 1,2,3,last]
    paper-fetch book-select CANDIDATES.json --reviews REVIEWS.json
    paper-fetch zlib-refresh [--dry-run | --preflight]
    paper-fetch zlib-build DUMP.jsonl.seekable.zst [--out INDEX.sqlite]
    paper-fetch zlib-status
    paper-fetch quota
    paper-fetch annas-key (--cached-for SECONDS | --preflight)
    paper-fetch hosts

`get` tries every route that works from a shell (open access, LibGen JSON ->
Anna's Archive fast-download API, SciDB) and stages the verified PDF under
--out. When the only remaining copies sit behind a browser bot challenge it
writes a browser job (JSON plus a JavaScript snippet per origin) and exits with
status `needs-browser`. `browse` runs pending jobs in paper-fetch's own headless
Chromium (never Pablo's Chrome; profile under ~/.local/state/paper-fetch/browser),
then verifies and installs each file; it reports per job ok, needs-person (a
CAPTCHA), unavailable, transient or quota (only a fast download serves the md5),
and writes JOB.browse.json beside each job. A job with an ok or unavailable record
is not run again without --retry. It spends no Anna's fast downloads.
`collect` installs files from an interactive Chrome run of the job's snippet.

Book commands return JSON. Discovery/staging/inspection require review, never
approve a book. See agents/bibliography-policy.md and docs/book-acquisition.md.
`zlib-*` maintain the local Z-Library metadata index that book-candidates
searches (~/.local/share/paper-fetch/zlib3/index.sqlite).
`get` (and `book-stage` when it downloads) reports one status: ok; quota
(Anna's fast downloads or the budget group's allowance are spent; retry later,
a browser job for the slow copy may be attached); transient (network, rate
limit or server error; retry later); blocked (membership lapsed or key missing
or invalid; Pablo must act); needs-browser; needs-person (reserved for steps
only a person can take); unavailable (every route answered, none has it: the
only status on which a caller may record a gap); error (the tool failed).
Exit codes: 0 ok, 1 error, 2 needs-browser, 3 blocked, 4 unavailable,
5 needs-review, 6 unknown (search incomplete), 7 quota, 8 transient,
9 needs-person.

Every Anna's fast download is counted in ~/.local/state/paper-fetch/ledger.json
(PAPER_FETCH_STATE overrides the directory) under an flock. With --budget-group
NAME (or PAPER_FETCH_BUDGET_GROUP), a download is refused with status `quota`
once NAME's allowance for the rolling window is spent, or while Anna's last said
none are left. Allowances live in ~/.config/paper-fetch/budgets.json
(PAPER_FETCH_BUDGETS overrides it):
    {"window_hours": 18, "groups": {"personal": 100, "corpus": 100}}
With no group, nothing is refused. `quota` prints per-group use and Anna's
last-known remaining count without spending a download.
The Anna's Archive key comes from ANNAS_SECRET_KEY or the annas-archive item in
the Tlon 1Password Automation vault, read once per process and kept in memory
only; it is never printed. A caller in a sandbox that cannot write the broker's
cache can only read an unexpired entry, so whoever starts it first runs
`annas-key --cached-for SECONDS` unsandboxed, which refreshes an entry that would
expire within SECONDS (status ok, or transient when the read fails). Shared logic lives in lib/python/paper_fetch.py.
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import os
import sqlite3
import subprocess
import sys
from pathlib import Path

sys.dont_write_bytecode = True

_LIB_FILE = Path(__file__).resolve().with_name("paper_fetch.py")
_SPEC = importlib.util.spec_from_file_location("paper_fetch", _LIB_FILE)
if _SPEC is None or _SPEC.loader is None:
    raise SystemExit(f"cannot load shared paper library: {_LIB_FILE}")
pf = importlib.util.module_from_spec(_SPEC)
sys.modules["paper_fetch"] = pf  # dataclasses resolve annotations through sys.modules
_SPEC.loader.exec_module(pf)


def zlib_module():
    """The index builder/refresher, loaded only by the zlib-* commands."""
    spec = importlib.util.spec_from_file_location("paper_fetch_zlib", _LIB_FILE.with_name("paper_fetch_zlib.py"))
    module = importlib.util.module_from_spec(spec)
    sys.modules["paper_fetch_zlib"] = module
    spec.loader.exec_module(module)
    return module

EXIT_CODES = {"ok": 0, "error": 1, "needs-browser": 2, "blocked": 3, "unavailable": 4, "mismatch": 4,
              "no-downloads": 4, "needs-review": 5, "unknown": 6, "quota": 7, "transient": 8,
              "needs-person": 9}
DEFAULT_OUT = Path(os.environ.get("PAPER_FETCH_OUT", Path.home() / "Downloads" / "paper-fetch"))
BUDGET_HELP = (f"spend Anna's fast downloads from this group's allowance (default ${{{pf.BUDGET_GROUP_ENV}}}; "
               "none: unlimited)")
DEFAULT_JOBS = Path(os.environ.get("PAPER_FETCH_JOBS", Path.home() / ".cache" / "paper-fetch" / "jobs"))


def log(message: str) -> None:
    print(message, file=sys.stderr)


def print_outcome(outcome: dict, as_json: bool) -> None:
    if as_json:
        print(json.dumps(outcome, indent=1))
        return
    work = outcome.get("work") or {}
    if work.get("title"):
        print(f"work: {work.get('title')} ({', '.join(work.get('authors') or [])[:80]}; {work.get('year')})")
    print(f"status: {outcome['status']}" + (f" ({outcome['reason']})" if outcome.get("reason") else ""))
    if outcome.get("file"):
        verification = outcome.get("verification") or {}
        print(f"file: {outcome['file']}")
        print(f"route: {outcome.get('route')}; verification: {verification.get('verdict')} "
              f"(title match {verification.get('title_match')}, doi {verification.get('doi_found')}, "
              f"{verification.get('pages')} pages)")
    for attempt in outcome.get("attempts") or []:
        print(f"  - {attempt['route']} {attempt['target']}: {attempt['result']}")
    job = outcome.get("browser_job")
    if job:
        print(f"browser job: {job['path']}")
        for group in job["origins"]:
            print(f"  origin {group['origin']}: {len(group['items'])} item(s); snippet {group['snippet']}")
        print("  Open the origin in the user's Chrome tab, run the snippet there, then:")
        print(f"  paper-fetch collect '{job['path']}'")
    if outcome.get("message"):
        print(f"note: {outcome['message']}")
    quota = outcome.get("quota") or {}
    if quota.get("annas_downloads_left") is not None:
        print(f"Anna's fast downloads left: {quota['annas_downloads_left']}"
              + (f" of {quota['annas_downloads_per_day']}" if quota.get("annas_downloads_per_day") else ""))
    if quota.get("budget_group"):
        print(f"budget group {quota['budget_group']}: {quota['group_used']} of {quota['group_allowance']} used "
              f"in the last {quota['window_hours']:g} hours")


def ledger(args: argparse.Namespace) -> pf.QuotaLedger:
    """The shared quota ledger, for ARGS's budget group if any; a bad group fails before any request."""
    return pf.QuotaLedger(getattr(args, "budget_group", None) or os.environ.get(pf.BUDGET_GROUP_ENV, ""))


def cmd_get(args: argparse.Namespace) -> int:
    http = pf.Http()
    fetcher = pf.Fetcher(http, Path(args.out), Path(args.jobs), annas_host=args.annas_host or "",
                         log=log if args.verbose else None, skip_annas=args.no_annas, ledger=ledger(args))
    outcome = fetcher.fetch(args.ident, author=args.author or "", name=args.name or "", md5=args.md5 or "")
    print_outcome(outcome.to_dict(), args.json)
    return EXIT_CODES.get(outcome.status, 1)


def cmd_collect(args: argparse.Namespace) -> int:
    job = pf.load_browser_job(Path(args.job))
    result = pf.collect_browser_downloads(job, Path(args.out), args.name or "")
    if args.json:
        print(json.dumps(result, indent=1))
    else:
        print(f"status: {result['status']}")
        if result["file"]:
            print(f"file: {result['file']}")
        for entry in result["results"]:
            verdict = entry["verification"]["verdict"]
            print(f"  - {entry['downloaded']}: {verdict}" + (f" -> {entry['installed']}" if entry.get("installed") else ""))
        if result.get("message"):
            print(f"note: {result['message']}")
    return EXIT_CODES.get(result["status"], 1)


def browse_module():
    """The automation-browser runner, loaded only by `browse` (it needs Playwright)."""
    spec = importlib.util.spec_from_file_location("paper_fetch_browse", _LIB_FILE.with_name("paper_fetch_browse.py"))
    module = importlib.util.module_from_spec(spec)
    sys.modules["paper_fetch_browse"] = module
    spec.loader.exec_module(module)
    return module


def cmd_browse(args: argparse.Namespace) -> int:
    browse = browse_module()
    if args.preflight:
        problems = browse.preflight()
        print(json.dumps({"status": "error" if problems else "ok", "problems": problems}, indent=2))
        return 1 if problems else 0
    paths = [Path(p).expanduser() for p in args.jobs] or ([Path(DEFAULT_JOBS)] if not args.annas_search else [])
    missing = [str(p) for p in paths if not p.exists()]
    if missing:
        raise pf.PaperFetchError(f"No such job file or directory: {', '.join(missing)}")
    try:
        report = browse.browse(paths, Path(args.out).expanduser(), log=log, limit=args.limit, retry=args.retry,
                               lock_wait=args.lock_wait, searches=args.annas_search or [],
                               annas_host=args.annas_host or "", name=args.name or "")
    except browse.BrowserBusy as exc:
        print(json.dumps({"status": "transient", "message": str(exc)}, indent=2))
        return EXIT_CODES["transient"]
    if args.json:
        print(json.dumps(report, indent=1))
    else:
        for entry in report["jobs"]:
            print(f"{entry['status']}: {Path(entry['job']).name} {(entry['work'].get('title') or '')[:60]}"
                  + (f" -> {entry['file']}" if entry["file"] else ""))
        for entry in report["searches"]:
            print(f"{entry['status']}: search {entry['query']!r}" + (f" -> {entry['file']}" if entry.get("file") else ""))
        print("counts: " + (", ".join(f"{k} {v}" for k, v in report.get("counts", {}).items()) or "nothing pending"))
    return 0


def cmd_quota(args: argparse.Namespace) -> int:
    print(json.dumps({"status": "ok", **pf.QuotaLedger().report()}, indent=2))
    return 0


def cmd_annas_key(args: argparse.Namespace) -> int:
    if args.preflight:
        problems = pf.annas_key_preflight()
        print(json.dumps({"status": "error" if problems else "ok", "problems": problems}, indent=2))
        return 1 if problems else 0
    try:
        pf.keep_annas_key_cached(args.cached_for)
    except pf.AnnasKeyUnavailable as exc:
        print(json.dumps({"status": "transient", "reason": f"member key read failed ({exc})"}, indent=2))
        return EXIT_CODES["transient"]
    print(json.dumps({"status": "ok", "cached_for": args.cached_for}, indent=2))
    return 0


def cmd_hosts(args: argparse.Namespace) -> int:
    hosts = pf.resolve_annas_hosts(pf.Http(), args.annas_host or "")
    print("\n".join(hosts))
    return 0


def read_json(path: str) -> dict:
    try:
        return json.loads(Path(path).read_text())
    except (OSError, ValueError) as exc:
        raise pf.PaperFetchError(f"Cannot read JSON input ({type(exc).__name__})") from None


def book_outcome(result: dict) -> int:
    print(json.dumps(result, indent=2))
    return EXIT_CODES.get(result["status"], 1)


def cmd_book_candidates(args: argparse.Namespace) -> int:
    target = pf.book_target(read_json(args.target))
    destination = Path(args.out).expanduser()
    if destination.exists():
        raise pf.PaperFetchError("Candidate manifest already exists; use a new output path")
    annas_html = None
    if args.annas_search_html:
        try:
            annas_html = Path(args.annas_search_html).expanduser().read_text(encoding="utf-8", errors="replace")
        except OSError as exc:
            raise pf.PaperFetchError(f"Cannot read the saved Anna's search page ({type(exc).__name__})") from None
    result = pf.discover_book_candidates(pf.Http(), target, annas_host=args.annas_host or "",
                                         annas_search_html=annas_html)
    destination.parent.mkdir(parents=True, exist_ok=True)
    with destination.open("x") as output:
        output.write(json.dumps(result, indent=2) + "\n")
    return book_outcome({**result, "manifest": str(destination.resolve())})


def cmd_book_stage(args: argparse.Namespace) -> int:
    manifest = pf.read_book_candidates(Path(args.candidates))
    out_dir = Path(args.out).expanduser()
    # Validate the explicit candidate before constructing a client or reading a key.
    candidate = next((item for item in manifest["candidates"] if item["md5"] == args.md5 and item.get("format") == "pdf"), None)
    if candidate is None:
        raise pf.PaperFetchError("Choose an explicit PDF candidate from the inventory")
    local_file = args.file or candidate.get("local_file")
    fetcher = None if local_file else pf.Fetcher(pf.Http(), out_dir, Path(args.jobs), annas_host=args.annas_host or "",
                                                 ledger=ledger(args))
    result = pf.stage_book_candidate(manifest, args.md5, out_dir, fetcher=fetcher,
                                     local_file=Path(local_file) if local_file else None, name=args.name or "")
    return book_outcome(result)


def cmd_book_register(args: argparse.Namespace) -> int:
    manifest = pf.read_book_candidates(Path(args.candidates))
    destination = Path(args.out).expanduser()
    if destination.exists():
        raise pf.PaperFetchError("Candidate manifest already exists; use a new output path")
    result = pf.register_book_candidate(manifest, Path(args.file), args.source)
    destination.parent.mkdir(parents=True, exist_ok=True)
    with destination.open("x") as output:
        output.write(json.dumps(result, indent=2) + "\n")
    return book_outcome({**result, "manifest": str(destination.resolve())})


def cmd_book_inspect(args: argparse.Namespace) -> int:
    return book_outcome(pf.inspect_book_pdf(Path(args.file), Path(args.out).expanduser(), args.pages))


def cmd_book_select(args: argparse.Namespace) -> int:
    manifest = pf.read_book_candidates(Path(args.candidates))
    return book_outcome(pf.select_book_candidate(manifest, read_json(args.reviews)))


def cmd_zlib_build(args: argparse.Namespace) -> int:
    zlib = zlib_module()
    out = Path(args.out).expanduser() if args.out else pf.zlib_index_path()
    with zlib.refresh_lock(out.parent):
        result = zlib.build_index(Path(args.dump), out, listed=args.listed or "", btih=args.btih or "", log=log)
    print(json.dumps({"status": "ok", **result}, indent=2))
    return 0


def cmd_zlib_refresh(args: argparse.Namespace) -> int:
    zlib = zlib_module()
    directory = Path(args.dir).expanduser()
    if args.preflight:
        problems = zlib.preflight(directory)
        print(json.dumps({"status": "error" if problems else "ok", "problems": problems}, indent=2))
        return 1 if problems else 0
    result = zlib.refresh(pf.Http(), directory, dry_run=args.dry_run, log=log)
    print(json.dumps(result, indent=2))
    return 0


def cmd_zlib_status(args: argparse.Namespace) -> int:
    index = pf.zlib_index_path()
    try:
        meta = zlib_module().index_meta(index)
    except (pf.PaperFetchError, sqlite3.Error) as exc:
        print(json.dumps({"status": "unusable", "index": str(index), "error": str(exc)}, indent=2))
        return 1
    print(json.dumps({"status": "ok" if meta else "index-missing", "index": str(index), **meta}, indent=2))
    return 0 if meta else 1


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="paper-fetch", description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--annas-host", help="Anna's Archive host override (annas-archive.XX)")
    sub = parser.add_subparsers(dest="command", required=True)

    get = sub.add_parser("get", help="resolve and download one paper")
    get.add_argument("ident", help="DOI, doi.org/publisher URL, arXiv id, md5, or title")
    get.add_argument("--author", help="author surname to disambiguate a title search")
    get.add_argument("--md5", help="Anna's Archive md5 already known for this work")
    get.add_argument("--name", help="file stem for the staged PDF (default: derived from metadata)")
    get.add_argument("--out", default=str(DEFAULT_OUT), help=f"staging directory (default {DEFAULT_OUT})")
    get.add_argument("--jobs", default=str(DEFAULT_JOBS), help="browser job directory")
    get.add_argument("--no-annas", action="store_true", help="skip LibGen/Anna's Archive routes")
    get.add_argument("--budget-group", help=BUDGET_HELP)
    get.add_argument("--json", action="store_true")
    get.add_argument("--verbose", action="store_true")
    get.set_defaults(func=cmd_get)

    collect = sub.add_parser("collect", help="verify and install files a browser job downloaded")
    collect.add_argument("job")
    collect.add_argument("--name")
    collect.add_argument("--out", default=str(DEFAULT_OUT))
    collect.add_argument("--json", action="store_true")
    collect.set_defaults(func=cmd_collect)

    browse = sub.add_parser("browse", help="run pending browser jobs in paper-fetch's own headless Chromium")
    browse.add_argument("jobs", nargs="*", help=f"job files or directories (default {DEFAULT_JOBS})")
    browse.add_argument("--out", default=str(DEFAULT_OUT), help="where verified PDFs are installed")
    browse.add_argument("--name", help="file stem for the installed PDF (one job only)")
    browse.add_argument("--limit", type=int, default=0, help="run at most N pending jobs, newest first")
    browse.add_argument("--retry", action="store_true", help="rerun jobs already recorded ok or unavailable")
    browse.add_argument("--annas-search", action="append", metavar="QUERY",
                        help="save Anna's search page for QUERY under --out (for book-candidates --annas-search-html)")
    browse.add_argument("--lock-wait", type=float, default=3600,
                        help="seconds to wait for another browse to release the profile (default 3600)")
    browse.add_argument("--preflight", action="store_true",
                        help="check the runtime, browser build and state directory only (no browser, no network)")
    browse.add_argument("--json", action="store_true")
    browse.set_defaults(func=cmd_browse)

    quota = sub.add_parser("quota", help="print fast downloads used per budget group and Anna's last-known count")
    quota.set_defaults(func=cmd_quota)

    annas_key = sub.add_parser("annas-key", help="keep the cached member key readable without a cache write "
                                                 "(for sandboxed callers); never prints the key")
    annas_key_mode = annas_key.add_mutually_exclusive_group(required=True)
    annas_key_mode.add_argument("--cached-for", type=int, metavar="SECONDS",
                                help="refresh the broker's cache entry unless it will last this long")
    annas_key_mode.add_argument("--preflight", action="store_true",
                                help="check that the broker can be run here; reads no credential")
    annas_key.set_defaults(func=cmd_annas_key)

    hosts = sub.add_parser("hosts", help="print the resolved Anna's Archive host order")
    hosts.set_defaults(func=cmd_hosts)

    candidates = sub.add_parser("book-candidates", help="inventory book files without selecting or downloading")
    candidates.add_argument("--target", required=True, help="JSON describing the exact edition")
    candidates.add_argument("--out", required=True, help="new candidate-manifest path outside Drive")
    candidates.add_argument("--annas-search-html", metavar="FILE",
                            help="Anna's search page a browser saved for the same query (Anna's has no search API)")
    candidates.set_defaults(func=cmd_book_candidates)

    register = sub.add_parser("book-register", help="register a local publisher/archive PDF for review")
    register.add_argument("candidates")
    register.add_argument("--file", required=True)
    register.add_argument("--source", required=True, help="permanent public source URL, without credentials or signed parameters")
    register.add_argument("--out", required=True, help="new candidate-manifest path outside Drive")
    register.set_defaults(func=cmd_book_register)

    stage = sub.add_parser("book-stage", help="stage one explicitly named candidate for review")
    stage.add_argument("candidates")
    stage.add_argument("--md5", required=True)
    stage.add_argument("--file", help="verify and copy an existing browser download instead of fetching")
    stage.add_argument("--name")
    stage.add_argument("--out", required=True, help="staging directory outside Drive")
    stage.add_argument("--jobs", default=str(DEFAULT_JOBS))
    stage.add_argument("--budget-group", help=BUDGET_HELP)
    stage.set_defaults(func=cmd_book_stage)

    inspect = sub.add_parser("book-inspect", help="render PDF pages and extract metadata/text for review")
    inspect.add_argument("file")
    inspect.add_argument("--out", required=True, help="new inspection directory outside Drive")
    inspect.add_argument("--pages", default="1,2,3,last")
    inspect.set_defaults(func=cmd_book_inspect)

    select = sub.add_parser("book-select", help="select the smallest explicitly reviewed eligible PDF")
    select.add_argument("candidates")
    select.add_argument("--reviews", required=True)
    select.set_defaults(func=cmd_book_select)

    zlib_build = sub.add_parser("zlib-build", help="build the Z-Library metadata index from a zlib3_records dump")
    zlib_build.add_argument("dump", help="annas_archive_meta__aacid__zlib3_records__*.jsonl.seekable.zst")
    zlib_build.add_argument("--out", help=f"index path (default {pf.zlib_index_path()})")
    zlib_build.add_argument("--listed", help="date Anna's listed the dump (recorded in the index)")
    zlib_build.add_argument("--btih", help="torrent info hash of the dump (recorded in the index)")
    zlib_build.set_defaults(func=cmd_zlib_build)

    zlib_refresh = sub.add_parser("zlib-refresh",
                                  help="download the newest seeded zlib3_records dump and rebuild the index")
    zlib_refresh.add_argument("--dir", default=str(pf.ZLIB_DIR), help="dump and index directory (never under Drive)")
    zlib_refresh.add_argument("--dry-run", action="store_true", help="report the chosen snapshot; change nothing")
    zlib_refresh.add_argument("--preflight", action="store_true",
                              help="check tools and directory only (no network, no download)")
    zlib_refresh.set_defaults(func=cmd_zlib_refresh)

    zlib_status = sub.add_parser("zlib-status", help="print the Z-Library index's snapshot and counts")
    zlib_status.set_defaults(func=cmd_zlib_status)

    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except pf.PaperFetchError as exc:
        log(f"paper-fetch: {exc}")
        return 1
    except (OSError, subprocess.SubprocessError) as exc:
        log(f"paper-fetch: local file/inspection failure ({type(exc).__name__})")
        return 1


if __name__ == "__main__":
    sys.exit(main())
