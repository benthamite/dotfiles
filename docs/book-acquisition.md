# Book acquisition interfaces

The shared [bibliography policy](../agents/bibliography-policy.md) owns edition,
metadata and attachment decisions. This document owns the `paper-fetch book-*`
command contract. The commands reuse `lib/python/paper_fetch.py`; they do not
write BibTeX or attach files to Ebib.

## Runtime

`bin/paper-fetch` uses `~/.local/share/paper-fetch/venv/bin/python`, a dedicated
Python 3.13 environment. Its complete dependency pins are in
[`paper-fetch-requirements.txt`](../lib/python/paper-fetch-requirements.txt).
Provision this environment deliberately from reviewed packages. The launcher
does not install dependencies, select ambient Python or use a uv cache path as
its runtime. Missing runtime/dependency errors are configuration failures.

For a missing environment, use an already installed Python 3.13:

```sh
uv venv --no-config --no-python-downloads --python 3.13 "$HOME/.local/share/paper-fetch/venv"
```

Once package installation and native execution meet the applicable agent policy,
install the declared wheels without build scripts or unpinned dependencies:

```sh
uv pip install --no-config --no-python-downloads --only-binary :all: --no-deps \
  --python "$HOME/.local/share/paper-fetch/venv/bin/python" \
  --requirements "$HOME/repos/dotfiles/lib/python/paper-fetch-requirements.txt"
uv pip check --no-config --python "$HOME/.local/share/paper-fetch/venv/bin/python"
```

The same install command updates an existing environment from the pins; it does
not recreate it. Verify the canonical `bin/paper-fetch` command afterward.

`paper-fetch browse` also needs Playwright's Chromium build matching the pinned
`playwright` (build 1255 for 1.65.2), installed once with
`~/.local/share/paper-fetch/venv/bin/playwright install chromium` into
`~/Library/Caches/ms-playwright`. `paper-fetch browse --preflight` checks the
import, the browser build and the state directory without launching anything.

The shared HTTP client verifies TLS with the pinned `certifi` CA bundle by
default. Explicit `REQUESTS_CA_BUNDLE`, `CURL_CA_BUNDLE`, then `SSL_CERT_FILE`
settings retain their existing precedence. This avoids silently selecting an
older platform certificate file; it does not disable certificate verification.

The Python entry point is `lib/python/paper_fetch_cli.py`. Both launcher and
entry point disable bytecode writes so invoking the tool does not create a
cache under Drive. Keep candidate manifests, staged PDFs and inspection output
outside Drive until the Ebib attachment operation installs a selected file.

## Identify and discover

`paper-fetch book-candidates --target TARGET.json --out NEW-CANDIDATES.json [--annas-search-html FILE]`

The target identifies the already chosen edition. The tool validates the input
shape; it does not choose the first edition or prove the supplied identity.
`title`, `year`, `edition` and `language` are required strings. `author`, `isbn`
and `query` are optional strings; an ISBN must contain 10 or 13 digits (a final
X is allowed in ISBN-10). The year has four digits. `author` uses the ordinary
BibLaTeX name string. A query can identify a pre-ISBN work.

```json
{
  "title": "An Example Book",
  "author": "Smith, Alice",
  "year": "1960",
  "edition": "first",
  "language": "english"
}
```

Discovery runs four routes, in this order. It reads no membership credential
and downloads no book.

- `libgen-isbn`: LibGen's JSON API, when the target has an ISBN. Editions
  listed without files (chapters, catalogue-only records) add nothing.
- `libgen-search`: LibGen's full-text search for `query`, or title plus author.
  LibGen has no JSON search, but its HTML search page is not challenged; the
  tool reads file ids from it and md5/size/scan flags from the JSON API. It
  keeps the first 100 files; `truncated: true` marks a larger hit count.
  Files attached to no edition have empty title/author/year observations.
- `zlib-index`: the local [Z-Library metadata index](#z-library-metadata-index),
  by ISBN and then by title plus first-author surname. Its attempt names the
  index `snapshot`. Without an index the attempt is `index-missing`.
- `annas-book-search`: Anna's Archive search. From the CLI this normally ends
  in `needs-browser`; see [Anna's Archive search](#annas-archive-search). When
  `zlib-index` returned a PDF candidate it is `skipped` instead, so the
  browser step is not requested.

Its output is a version-1 manifest with `target`, `query`, `candidates`,
`attempts`, `status` and `search_complete`, plus `annas_browser_search` when
Anna's search needs the browser. Each candidate has a unique `md5`, observed metadata,
`format`, optional `size_bytes`, and provider `observations`. Unknown sizes are
null. Scan/vector/OCR flags and filenames remain observations, never approval.
Provider failures and unfamiliar layouts remain explicit in `attempts`.

The output file must be new. With no candidates, a pending Anna's browser
search yields `needs-browser`; an empty recognized search yields `unavailable`;
any other incomplete empty search yields `unknown`. None means global absence.
`search_complete` is false while any route failed, is pending, was skipped, was
truncated, had no index or is marked `incomplete`.

### Z-Library metadata index

Anna's Archive publishes the whole Z-Library catalogue as `zlib3_records`
metadata dumps (about 24 GB compressed). `paper-fetch zlib-build DUMP` streams
one dump into `~/.local/share/paper-fetch/zlib3/index.sqlite` (never under
Drive). Book review accepts only PDFs, so the index keeps only PDF records with
an md5 that Z-Library has not deleted for DMCA, without the Sci-Hub articles
Z-Library mirrors. Its columns are md5, Z-Library id, title, author,
publisher, year, language, format, size, ISBNs and any non-DMCA deletion
comment, plus an ISBN-13 lookup table and an external-content FTS5 table over
title and author (no duplicated text). A Z-Library id recurs across crawls;
each field keeps its latest non-empty value. The `meta` table records the
source dump, its `snapshot` (newest record time) and the date Anna's listed
it. `paper-fetch zlib-status` prints it.

Candidates carry `source: zlib`, `zlibrary_id`, `zlib_match` (`isbn` or
`title-author`) and `zlib_snapshot`. A `spam` or `bad file` deletion comment
stays visible as `zlib_deleted`; such a PDF is offered for review but does not
replace Anna's search. The index holds no files: `book-stage` downloads a
candidate by md5 through the same member fast-download as every other
candidate. Title search keeps the first 200 matches; `truncated: true` marks
more. A skipped Anna's search keeps its browser step under `fallback` in
that attempt, for when review rejects every candidate.

`paper-fetch zlib-refresh` reads Anna's `/dyn/torrents.json` (no key), picks
the newest `zlib3_records` dump that has seeders (newer dumps without seeders
are listed in `skipped_unseeded`), downloads it through the running
Transmission daemon with a seed-ratio limit of 0 and removes the torrent once
complete, so nothing seeds. It then rebuilds the index into a temporary file
that atomically replaces the old one, and deletes superseded dumps. With the
index already on that dump it reports `up-to-date`. `--dry-run` reports the
choice only; `--preflight` checks the tools and directory without network
access. `macos/LaunchAgents/com.stafforini.paper-fetch-zlib-refresh.plist`
runs it monthly.

### Anna's Archive search

Anna's Archive has no search API. Its `/llms.txt` says so ("We don't yet have a
search API"), and its FAQ names one stable JSON API: the member
`/dyn/api/fast_download.json`, which needs an md5. The member key does not
unlock search, `/md5/…` pages or `/db/…` record JSON (those want a logged-in
browser session). `/search` sits behind DDoS-Guard and answers a CLI with a
403 challenge page on every mirror. The full derived metadata
(`aa_derived_mirror_metadata` torrents) is hundreds of gigabytes; only the
Z-Library part is indexed locally (the `zlib-index` route).

So Anna's search runs in a browser, and the CLI consumes the saved page:

1. `book-candidates` exits 2 (`needs-browser`) when nothing else was found, or
   5 with candidates from LibGen. Either way `annas_browser_search` holds `url`,
   `snippet`, `save_as` and `rerun_with`.
2. Run `paper-fetch browse --annas-search QUERY --out DIR` with the same query.
   It opens the search in paper-fetch's own headless Chromium (never Pablo's
   Chrome), waits for DDoS-Guard to clear, and saves the server HTML as
   `DIR/<save name>`; the JSON gives the file and the `--annas-search-html`
   argument. A CAPTCHA makes it report `needs-person` instead; it never solves
   one. A saved page that is neither a result list nor "no files found" makes
   the search `transient` with `result: unrecognized-page` and the saved `page`;
   the command still exits 0. It needs no TTY, so scheduled jobs can run it.
3. Rerun `book-candidates` with the same target, a new `--out`, and
   `--annas-search-html FILE`. The page must be for the same query; its
   results join the inventory as `annas-archive` observations.

When `browse` reports `needs-person`, an interactive session can still do step 2
by hand: in a new Chrome tab you created, open `url`, wait until the title ends
in "Search - Anna's Archive", and evaluate `snippet`, which saves the page as
`save_as` in `~/Downloads`. Chrome allows one automatic download per tab, so use
a fresh tab for each search. When the saved page says "No files found", Anna's
attempt carries `incomplete`: its own page warns that this can be a slow-search
artifact, and the list below it holds only partial matches. Search again before
treating the search as exhaustive.

## Register an independently obtained file

`paper-fetch book-register CANDIDATES.json --file LOCAL.pdf --source PUBLIC-URL --out NEW-CANDIDATES.json`

This adds a publisher/archive PDF that is absent from Anna/LibGen results. It
measures MD5, SHA256 and bytes, records the source URL and local path, and leaves
observed title/author/edition/year/language blank. It grants no approval and
does not change the source file or the input manifest. A matching existing MD5
gains the local source observation instead of becoming a duplicate candidate.

Use a permanent public landing or file URL. Userinfo, private/local IPs, local
hosts and credential-like fragments are rejected. Query keys are limited to
`id`, `isbn`, `doi`, `page`, `pid`, `lang` and `download`; use the canonical landing
URL when a download URL contains signed/session parameters. URL shape validation
does not prove availability or bibliographic identity.

## Stage and inspect one candidate

`paper-fetch book-stage CANDIDATES.json --md5 MD5 --out STAGING-DIR [--file LOCAL.pdf] [--name STEM]`

The MD5 must name a PDF candidate in the inventory. A registered local candidate
uses its recorded file; `--file` supplies a browser download explicitly. Local
staging copies and preserves the source, refuses destination collisions, and
checks the MD5 plus any registration SHA256. Otherwise staging uses the existing
paper downloader for exactly that MD5. It does not choose another book.

The JSON result includes `file`, `md5`, `sha256`, `size_bytes`, `target`,
`checks_required`, `attempts` and `status: needs-review`. Staging integrity is a
PDF-signature/hash check, not a decision about the document. It has no minimum
book-size heuristic. Existing remote route statuses retain their normal meaning.

A member download reads the Anna's Archive key through `op-automations cache
read`. Reading an expired cache entry writes the cache directory, which a
sandboxed caller cannot do; its stage then reports `transient` with "member key
read failed". Whoever starts a sandboxed worker first runs
`paper-fetch annas-key --cached-for SECONDS` outside the sandbox: it refreshes an
entry that would expire within SECONDS and prints a status, never the key. The
nightly PDF batch does this before each book worker. paper-fetch runs the
broker by its path in this checkout, since launchd's PATH lacks the dotfiles
bin; `paper-fetch annas-key --preflight` checks that path without reading the
key.

`paper-fetch book-inspect PDF --out NEW-INSPECTION-DIR [--pages 1,2,3,last]`

Inspection requires `pdfinfo`, `pdftotext` and `pdftoppm`. It writes metadata,
extracted text, rendered page PNGs and `inspection.json`. The default renders
pages 1–3 that exist and the last page; request additional copyright, contents
and interior pages when the review needs them. Page arguments are one-based.
Output includes exact hashes, total pages and paths to the images/text/metadata.
It remains `needs-review`: rendering is evidence for an agent to inspect.

## Review and compare

`paper-fetch book-select CANDIDATES.json --reviews REVIEWS.json`

The review is a version-1 object with the same `target` identity and a
`candidates` object keyed by inventory MD5. For an eligible file, provide its
current absolute `file`, `sha256`, and these five evidence objects:

```json
{
  "version": 1,
  "target": {"title": "An Example Book", "author": "Smith, Alice", "year": "1960", "edition": "first", "language": "english"},
  "candidates": {
    "0123456789abcdef0123456789abcdef": {
      "file": "/absolute/staging/candidate.pdf",
      "sha256": "REPLACE_WITH_INSPECTED_SHA256",
      "identity": {"status": "unknown", "evidence": ""},
      "edition": {"status": "unknown", "evidence": ""},
      "language": {"status": "unknown", "evidence": ""},
      "completeness": {"status": "unknown", "evidence": ""},
      "physical_pages": {"status": "unknown", "evidence": ""}
    }
  }
}
```

Use `verified` with actual supporting evidence after applying the shared policy.
Every check must have positive status and nonempty evidence. `rejected` with
evidence on any check excludes a candidate without requiring a download. Missing,
empty or other statuses stay pending. The tool enforces this structure; it does
not independently establish the truth of semantic evidence.

Selection checks the current MD5/SHA256 and measures current file size. Only
eligible reviewed files enter size comparison, irrespective of reported size or
filename. Unknown reported sizes cannot beat measured sizes. Output contains
`selected`, `eligible`, `pending`, `rejected`, `search_complete`, `attempts` and
`selection_scope`. The scope is the reviewed eligible pool. A selection does not
resolve pending candidates or incomplete provider searches; retain those limits
in the workflow's completion decision.

The selected file still needs the explicit Zotra/Ebib attachment operation.
Changing or OCRing bytes invalidates the review's original hashes; preserve the
operation's provenance and verify the installed document through that workflow.

## Exit statuses

| Code | Status | Meaning |
|---|---|---|
| 0 | `ok` | A reviewed eligible file was selected |
| 1 | `error` | Configuration, input or local operation failure |
| 2 | `needs-browser` | Existing downloader needs its browser route, or discovery found nothing and Anna's search needs the browser |
| 3 | `blocked` | Existing downloader reports a lapsed membership or a missing or invalid key (`reason`) |
| 4 | `unavailable` | Recognized searches/routes produced no candidate |
| 5 | `needs-review` | Normal discovery, registration, staging or inspection; or no eligible reviewed file |
| 6 | `unknown` | Search was incomplete and produced no candidates |
| 7 | `quota` | `book-stage`: Anna's fast downloads, or the `--budget-group`'s allowance, are spent; retry later |
| 8 | `transient` | `book-stage`: a network failure, rate limit or server error stopped a route; retry later |

All book commands print JSON. `get`, `collect` and their article API remain
unchanged. The website has no separate book-discovery command: its legacy
`download-missing-pdfs.py` adapter is retired. Scheduled acquisition uses
`download-missing-pdfs-batch.py` to run agent review up to a staged, reviewed
copy, without Emacs; Emacs attaches staged copies through the explicit Ebib
operation (`ebib-extras-pdf-queue-drain`, ledger lock `bin/pdf-queue-lock`). Its
`missing_pdf_inventory.py` only lists bibliography entries whose PDF is missing; papers go through `get` and `browse` with no agent. These checks do not require human approval of every
file or prohibit unattended acquisition.
