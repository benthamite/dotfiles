"""Paper acquisition core shared by ``bin/paper-fetch`` and other consumers.

One implementation of everything that used to be duplicated across
``annas-archive.el``, ``download-missing-pdfs.py``, ``annas-mcp`` and
``mentions.py``: Anna's Archive domain resolution, member fast-download API,
bot-challenge detection, and identity verification of the downloaded PDF.

Route order for a paper (DOI, URL or title):

1. Metadata: Crossref (DOI or title query) with OpenAlex as fallback, so every
   later step can verify the file it obtained is the requested work.
2. Open access: Unpaywall and OpenAlex PDF locations, arXiv, and the
   publisher/landing URL itself, fetched with a Chrome TLS fingerprint.
3. LibGen scimag JSON API (DOI -> md5) then Anna's Archive fast-download JSON
   API. Neither endpoint sits behind a JavaScript bot challenge, so this is the
   CLI route for paywalled papers. It needs an active Anna's Archive membership.
4. Anna's Archive SciDB HTML (DOI -> md5). Normally blocked by DDoS-Guard for
   non-browser clients; attempted anyway because the guard is not permanent.
5. Browser job: every URL that answered with a challenge page (PhilPapers,
   PhilArchive, Anna's Archive HTML) is written to a job file with a JavaScript
   snippet. ``paper-fetch browse`` (``paper_fetch_browse.py``) runs the job in
   paper-fetch's own headless Chromium; an interactive Chrome session can run
   the snippet instead, and ``collect`` then verifies and installs the files.

The Anna's Archive secret key is read from ``ANNAS_SECRET_KEY`` or the
``annas-archive`` item in the Tlon 1Password Automation vault once per process,
kept in memory only, never printed, and never sent to a host outside
``annas-archive.*``. Signed download URLs are not printed either.

Fast downloads are counted in a ledger shared by every process on the machine
(``QuotaLedger``), so jobs given budget groups cannot overspend the account's
rolling 18-hour quota. ``OUTCOME_STATUSES`` lists what a run can report.
"""

from __future__ import annotations

import dataclasses
import datetime
import fcntl
import hashlib
import html
import ipaddress
import json
import os
import re
import shutil
import socket
import sqlite3
import subprocess
import time
import unicodedata
import urllib.parse
from html.parser import HTMLParser
from pathlib import Path
from typing import Any, Callable, Iterable

try:  # pragma: no cover - import guard exercised by callers without curl_cffi
    import certifi as _certifi
    from curl_cffi import CurlOpt as _CurlOpt
    from curl_cffi import requests as _requests
except ImportError:  # pragma: no cover
    _certifi = None
    _CurlOpt = None
    _requests = None

VERSION = 1

ANNAS_MIRRORS = ("annas-archive.gl", "annas-archive.gd", "annas-archive.pk")
ANNAS_HOST_RE = re.compile(r"^annas-archive\.[A-Za-z0-9-]+$")
WIKIPEDIA_ANNAS_API_URL = (
    "https://en.wikipedia.org/w/api.php?action=parse&page=Anna%27s_Archive"
    "&prop=wikitext&format=json&formatversion=2"
)
FAST_DOWNLOAD_PATH = "dyn/api/fast_download.json"
LIBGEN_JSON_URL = "https://libgen.li/json.php"
LIBGEN_ADS_URL = "https://libgen.li/ads.php"
# Hosts that some ISPs block at the resolver (Orange France answers ::1 for every
# LibGen mirror, under a court order). When the system resolver gives only
# loopback addresses for one of them, Http asks Cloudflare's DNS-over-HTTPS
# resolver instead and pins the answer for that host. Approved by Pablo, 28 Oct 2026.
DOH_FALLBACK_HOSTS = {"libgen.li"}
DOH_URL = "https://cloudflare-dns.com/dns-query"
CROSSREF_WORKS_URL = "https://api.crossref.org/works"
OPENALEX_WORKS_URL = "https://api.openalex.org/works"
UNPAYWALL_URL = "https://api.unpaywall.org/v2/"
# Item in the Tlon 1Password Automation vault holding the member secret key.
ANNAS_ITEM = "annas-archive"
# Anna's counts fast downloads over a rolling window: the account page reads
# "Fast downloads used (last 18 hours)". The account's capacity changes with its
# tier, so allowances live in the budgets file, never here.
ANNAS_WINDOW_HOURS = 18
# After Anna's says no downloads are left and the ledger knows no download that
# will leave the window sooner, ask again at most this often (a refused request
# spends nothing).
ANNAS_EXHAUSTED_PROBE_SECONDS = 3600
STATE_DIR_ENV = "PAPER_FETCH_STATE"
BUDGETS_ENV = "PAPER_FETCH_BUDGETS"
BUDGET_GROUP_ENV = "PAPER_FETCH_BUDGET_GROUP"

# Hosts that serve PDFs only after a JavaScript bot challenge. Requests to them
# from a CLI are wasted; they go straight to the browser job.
CHALLENGED_HOSTS = {"philpapers.org", "philarchive.org", "www.philpapers.org"}
CHALLENGE_MARKERS = (
    "ddos-guard",
    "just a moment",
    "checking your browser",
    "attention required",
    "cf-chl",
    "js-challenge",
    "verify you are human",
    "captcha",
)
DOI_RE = re.compile(r"10\.\d{4,9}/[^\s\"'<>]+", re.IGNORECASE)
MD5_RE = re.compile(r"^[0-9a-f]{32}$")
# A file-format token in an Anna's result line ("English [en] · RTF · 2.2MB · …").
ANNAS_FORMAT_RE = re.compile(r"[A-Z][A-Z0-9]{1,5}")
ARXIV_RE = re.compile(r"(?:arxiv\.org/(?:abs|pdf)/|arxiv:\s*|^)([0-9]{4}\.[0-9]{4,5}(?:v\d+)?|[a-z-]+/[0-9]{7})(?:\.pdf)?$", re.I)
DOWNLOAD_PREFIX = "paperfetch"
DEFAULT_DOWNLOADS_DIR = Path.home() / "Downloads"
USER_AGENT = (
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 "
    "(KHTML, like Gecko) Chrome/140.0.0.0 Safari/537.36"
)


class PaperFetchError(Exception):
    """Configuration or environment problem that no route can work around."""


class AnnasSearchNeedsBrowser(PaperFetchError):
    """Anna's /search answered with its bot challenge; only a browser can run it."""


class TransientResponse(Exception):
    """A service answered with a rate limit or a server error: a later retry may work."""


# ---------------------------------------------------------------------------
# HTTP
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class Response:
    status: int
    content: bytes
    url: str
    content_type: str = ""

    @property
    def text(self) -> str:
        return self.content.decode("utf-8", "replace")

    @property
    def is_pdf(self) -> bool:
        return self.content[:5] == b"%PDF-"

    @property
    def is_challenge(self) -> bool:
        if self.is_pdf:
            return False
        head = self.content[:20000].decode("utf-8", "replace").lower()
        return any(marker in head for marker in CHALLENGE_MARKERS)


def is_transient_status(status: int) -> bool:
    return status == 429 or status >= 500


def raise_if_transient(response: Response, service: str) -> None:
    """Keep a rate limit or server error from reading as "no record"."""
    if is_transient_status(response.status):
        raise TransientResponse(f"{service} HTTP {response.status}")


class Http:
    """Thin wrapper so tests can substitute a fake transport."""

    def __init__(self, timeout: int = 60, impersonate: str = "chrome"):
        if _requests is None:
            raise PaperFetchError(
                "HTTP dependencies are not importable; provision the dedicated paper-fetch runtime "
                "from dotfiles/lib/python/paper-fetch-requirements.txt "
                "(see dotfiles/docs/book-acquisition.md)")
        self.timeout = timeout
        self.impersonate = impersonate
        # Preserve explicit CA overrides; otherwise use our pinned trust bundle
        # instead of curl_cffi's possibly stale platform-default certificate file.
        self.ca_bundle = (os.environ.get("REQUESTS_CA_BUNDLE") or os.environ.get("CURL_CA_BUNDLE")
                          or os.environ.get("SSL_CERT_FILE") or _certifi.where())
        self.session = _requests.Session(impersonate=impersonate, verify=self.ca_bundle)
        self._pinned: dict[str, Any] = {}

    def _session_for(self, url: str):
        """The shared session, or one pinned to a DoH answer for a resolver-blocked host."""
        parts = urllib.parse.urlsplit(url)
        host = (parts.hostname or "").lower()
        if host not in DOH_FALLBACK_HOSTS:
            return self.session
        if host not in self._pinned:
            self._pinned[host] = self._doh_session(host, parts.port or (80 if parts.scheme == "http" else 443))
        return self._pinned[host]

    def _doh_session(self, host: str, port: int):
        try:
            addresses = {info[4][0] for info in socket.getaddrinfo(host, port)}
        except OSError:
            addresses = set()
        if addresses and not all(ipaddress.ip_address(a.split("%")[0]).is_loopback for a in addresses):
            return self.session
        response = self.session.get(DOH_URL, params={"name": host, "type": "A"},
                                    headers={"accept": "application/dns-json"}, timeout=20)
        answers = [a.get("data") for a in (response.json().get("Answer") or []) if a.get("type") == 1]
        if not answers:
            return self.session
        return _requests.Session(impersonate=self.impersonate, verify=self.ca_bundle,
                                 curl_options={_CurlOpt.RESOLVE: [f"{host}:{port}:{answers[0]}"]})

    def get(self, url: str, *, params: dict | None = None, headers: dict | None = None,
            timeout: int | None = None) -> Response:
        response = self._session_for(url).get(url, params=params, headers=headers or {},
                                              timeout=timeout or self.timeout, allow_redirects=True)
        return Response(response.status_code, response.content, str(response.url),
                        response.headers.get("content-type", ""))

    def post(self, url: str, *, data: dict | None = None, timeout: int | None = None) -> Response:
        response = self._session_for(url).post(url, data=data, timeout=timeout or self.timeout,
                                               allow_redirects=True)
        return Response(response.status_code, response.content, str(response.url),
                        response.headers.get("content-type", ""))


def contact_email() -> str:
    """Email for the Crossref/Unpaywall/OpenAlex polite pools (their APIs ask for one)."""
    value = os.environ.get("PAPER_FETCH_EMAIL")
    if value:
        return value
    try:
        out = subprocess.run(["git", "config", "--global", "user.email"],
                             capture_output=True, text=True, timeout=10)
        if out.returncode == 0 and out.stdout.strip():
            return out.stdout.strip()
    except (OSError, subprocess.SubprocessError):
        pass
    return "paper-fetch@example.invalid"


# ---------------------------------------------------------------------------
# Identifiers and metadata
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class Work:
    doi: str = ""
    title: str = ""
    authors: list[str] = dataclasses.field(default_factory=list)
    year: str = ""
    url: str = ""
    arxiv: str = ""
    container: str = ""
    source: str = ""

    def slug(self) -> str:
        surname = ""
        if self.authors:
            first = self.authors[0]
            surname = first.split(",")[0] if "," in first else first.split()[-1]
        words = [w for w in re.findall(r"[A-Za-z0-9]+", _ascii(self.title)) if w.lower() not in _STOPWORDS][:4]
        parts = [_ascii(surname).replace(" ", ""), self.year] + [w.capitalize() for w in words]
        text = "".join(p for p in parts if p)
        return re.sub(r"[^A-Za-z0-9]", "", text) or "paper"

    def to_dict(self) -> dict[str, Any]:
        return dataclasses.asdict(self)


_STOPWORDS = {"the", "a", "an", "of", "and", "or", "in", "on", "for", "to", "with", "is", "are",
              "vs", "from", "by", "at", "as", "its", "it", "be", "we", "how", "what", "why"}


def _ascii(text: str) -> str:
    return unicodedata.normalize("NFKD", text).encode("ascii", "ignore").decode()


def normalize_doi(text: str) -> str:
    text = text.strip()
    text = re.sub(r"^(?:https?://)?(?:dx\.)?doi\.org/", "", text, flags=re.I)
    text = re.sub(r"^doi:\s*", "", text, flags=re.I)
    match = DOI_RE.search(text)
    if not match:
        return ""
    doi = match.group(0).rstrip(".,;)")
    return urllib.parse.unquote(doi).lower()


def classify_identifier(ident: str) -> tuple[str, str]:
    """Return (kind, value) where kind is doi, md5, arxiv, url or title."""
    ident = ident.strip()
    if MD5_RE.match(ident.lower()):
        return "md5", ident.lower()
    doi = normalize_doi(ident)
    if doi and (ident.lower().startswith(("10.", "doi", "http")) or "doi.org" in ident.lower()):
        return "doi", doi
    arxiv = ARXIV_RE.search(ident)
    if arxiv:
        return "arxiv", arxiv.group(1)
    if re.match(r"^https?://", ident, re.I):
        return "url", ident
    if doi:
        return "doi", doi
    return "title", ident


def crossref_lookup(http: Http, *, doi: str = "", title: str = "", author: str = "") -> Work | None:
    params = {"mailto": contact_email()}
    if doi:
        response = http.get(f"{CROSSREF_WORKS_URL}/{urllib.parse.quote(doi, safe='')}", params=params)
        raise_if_transient(response, "Crossref")
        if response.status != 200:
            return None
        message = json.loads(response.text).get("message") or {}
        return _work_from_crossref(message)
    params.update({"query.bibliographic": title, "rows": "3"})
    if author:
        params["query.author"] = author
    response = http.get(CROSSREF_WORKS_URL, params=params)
    raise_if_transient(response, "Crossref")
    if response.status != 200:
        return None
    for item in (json.loads(response.text).get("message") or {}).get("items") or []:
        work = _work_from_crossref(item)
        if work and title_similarity(title, work.title) >= 0.75:
            return work
    return None


def _work_from_crossref(item: dict) -> Work | None:
    if not item:
        return None
    titles = item.get("title") or []
    authors = []
    for person in item.get("author") or []:
        family = person.get("family") or person.get("name") or ""
        given = person.get("given") or ""
        authors.append(f"{family}, {given}".strip(", ") if family else given)
    year = ""
    for key in ("published-print", "published-online", "issued", "created"):
        parts = (item.get(key) or {}).get("date-parts") or []
        if parts and parts[0] and parts[0][0]:
            year = str(parts[0][0])
            break
    return Work(
        doi=normalize_doi(item.get("DOI") or ""),
        title=html.unescape(titles[0]) if titles else "",
        authors=authors,
        year=year,
        url=item.get("URL") or "",
        container=(item.get("container-title") or [""])[0],
        source="crossref",
    )


def openalex_lookup(http: Http, *, doi: str = "", title: str = "") -> tuple[Work | None, list[str]]:
    """Return (work, candidate PDF urls) from OpenAlex."""
    params = {"mailto": contact_email()}
    if doi:
        url = f"{OPENALEX_WORKS_URL}/doi:{urllib.parse.quote(doi, safe='')}"
    else:
        params.update({"filter": f"title.search:{_search_terms(title)}", "per-page": "3"})
        url = OPENALEX_WORKS_URL
    response = http.get(url, params=params)
    raise_if_transient(response, "OpenAlex")
    if response.status != 200:
        return None, []
    payload = json.loads(response.text)
    items = payload.get("results") if "results" in payload else [payload]
    for item in items or []:
        work = Work(
            doi=normalize_doi(item.get("doi") or ""),
            title=item.get("title") or item.get("display_name") or "",
            authors=[(a.get("author") or {}).get("display_name", "") for a in item.get("authorships") or []],
            year=str(item.get("publication_year") or ""),
            source="openalex",
        )
        if title and title_similarity(title, work.title) < 0.75:
            continue
        urls: list[str] = []
        for loc in [item.get("best_oa_location")] + (item.get("locations") or []):
            if not loc:
                continue
            for key in ("pdf_url", "landing_page_url"):
                value = loc.get(key)
                if value and value not in urls:
                    urls.append(value)
        return work, urls
    return None, []


def _search_terms(title: str) -> str:
    return re.sub(r"[^A-Za-z0-9 ]+", " ", title)[:150].strip()


def unpaywall_urls(http: Http, doi: str) -> list[str]:
    response = http.get(f"{UNPAYWALL_URL}{urllib.parse.quote(doi, safe='')}",
                        params={"email": contact_email()})
    raise_if_transient(response, "Unpaywall")
    if response.status != 200:
        return []
    payload = json.loads(response.text)
    urls: list[str] = []
    for loc in [payload.get("best_oa_location")] + (payload.get("oa_locations") or []):
        if not loc:
            continue
        for key in ("url_for_pdf", "url"):
            value = loc.get(key)
            if value and value not in urls:
                urls.append(value)
    return urls


def title_similarity(a: str, b: str) -> float:
    ta, tb = _title_tokens(a), _title_tokens(b)
    if not ta or not tb:
        return 0.0
    return len(ta & tb) / len(ta | tb)


def _title_tokens(text: str) -> set[str]:
    words = re.findall(r"[a-z0-9]+", _ascii(text).lower())
    return {w for w in words if len(w) > 2 and w not in _STOPWORDS}


# ---------------------------------------------------------------------------
# Anna's Archive
# ---------------------------------------------------------------------------


def annas_home_url_from_wikitext(wikitext: str) -> str:
    match = re.search(r"\{\{URL\s*\|\s*(https://annas-archive\.[^\]\[|{}\s]+/?)", wikitext)
    if not match:
        return ""
    url = match.group(1).rstrip("/") + "/"
    return url if re.fullmatch(r"https://annas-archive\.[A-Za-z0-9-]+/", url) else ""


def resolve_annas_hosts(http: Http | None, override: str = "") -> list[str]:
    """Ordered candidate hosts: override, Wikipedia's current domain, known mirrors."""
    hosts: list[str] = []
    override = override or os.environ.get("PAPER_FETCH_ANNAS_HOST", "")
    if override:
        host = re.sub(r"^https?://", "", override).strip("/")
        if not ANNAS_HOST_RE.match(host):
            raise PaperFetchError(f"refusing non-Anna's-Archive host override: {host}")
        hosts.append(host)
    if http is not None:
        try:
            response = http.get(WIKIPEDIA_ANNAS_API_URL, timeout=20)
            if response.status == 200:
                wikitext = (json.loads(response.text).get("parse") or {}).get("wikitext") or ""
                url = annas_home_url_from_wikitext(wikitext)
                if url:
                    host = urllib.parse.urlparse(url).netloc
                    if host not in hosts:
                        hosts.append(host)
        except Exception:  # noqa: BLE001 - Wikipedia is advisory only
            pass
    for host in ANNAS_MIRRORS:
        if host not in hosts:
            hosts.append(host)
    return hosts


ANNAS_KEY_REF = f"op://Automation/{ANNAS_ITEM}/credential"
# The nightly PDF job runs paper-fetch from launchd, whose PATH lacks the
# dotfiles bin, so the broker is addressed by its location in this checkout, as
# _gworkspace_auth.py does. Run by bare name, every read there failed with
# FileNotFoundError (2 Dec 2026).
BROKER = str(Path(__file__).resolve().parents[2] / "bin" / "op-automations")
_ANNAS_KEY_CACHE: list[str] = []  # in memory only: one broker call per process


class AnnasKeyUnavailable(Exception):
    """The 1Password read of the member key failed (network, rate limit, broker backoff).

    A temporary condition, not a missing key: the caller reports `transient`."""


def annas_secret_key() -> str:
    """The member key, read once per process through the broker's cache.

    Nightly jobs call paper-fetch once per work, and the personal 1Password account
    allows about 1,000 service-account requests a day across all its programs, so
    each process reads through `op-automations cache read` (one fresh request a day;
    secrets.md sanctions this for Automation items read unattended). On 28 Nov 2026 a
    corpus run's 70th uncached read failed and stopped the run as "no key"."""
    if _ANNAS_KEY_CACHE:
        return _ANNAS_KEY_CACHE[0]
    key = os.environ.get("ANNAS_SECRET_KEY", "").strip()
    if not key:
        try:
            out = subprocess.run([BROKER, "@personal", "cache", "read", ANNAS_KEY_REF],
                                 capture_output=True, text=True, timeout=30)
        except (OSError, subprocess.SubprocessError) as exc:
            raise AnnasKeyUnavailable(type(exc).__name__) from None
        key = out.stdout.splitlines()[0].strip() if out.returncode == 0 and out.stdout else ""
        if not key:
            raise AnnasKeyUnavailable((out.stderr or f"exit {out.returncode}").strip()[-200:])
    _ANNAS_KEY_CACHE.append(key)
    return key


BROKER_CACHE_SECONDS = 86400  # how long `op-automations cache read` serves an entry by default


def keep_annas_key_cached(seconds: int) -> None:
    """Make the broker's cached member key outlast the next SECONDS.

    A cached read whose entry has expired writes the cache directory, which a
    sandboxed caller (a nightly book worker) cannot do: on 1 Dec 2026 such a read
    failed with "mkstemp ... Operation not permitted" and failed the run. The
    unsandboxed driver calls this first, so that every read in the next SECONDS is
    served from the entry without a write. It spends a fresh request only when the
    entry is too old to last, and never returns or prints the key."""
    if os.environ.get("ANNAS_SECRET_KEY", "").strip():
        return
    if not 0 < seconds < BROKER_CACHE_SECONDS:
        raise ValueError(f"seconds must be between 1 and {BROKER_CACHE_SECONDS - 1}")
    try:
        out = subprocess.run([BROKER, "@personal", "cache", "read", "--ttl",
                              str(BROKER_CACHE_SECONDS - seconds), ANNAS_KEY_REF],
                             capture_output=True, text=True, timeout=30)
    except (OSError, subprocess.SubprocessError) as exc:
        raise AnnasKeyUnavailable(type(exc).__name__) from None
    if out.returncode or not out.stdout.strip():
        raise AnnasKeyUnavailable((out.stderr or f"exit {out.returncode}").strip()[-200:])


def annas_key_preflight() -> list[str]:
    """The problems that would stop a member-key read here; reads no credential."""
    if os.environ.get("ANNAS_SECRET_KEY", "").strip() or os.access(BROKER, os.X_OK):
        return []
    return [f"credential broker not executable: {BROKER}"]


def forget_annas_key() -> None:
    """Drop a key Anna's rejected, so the next process reads the current one."""
    _ANNAS_KEY_CACHE.clear()
    try:
        subprocess.run([BROKER, "@personal", "cache", "forget", ANNAS_KEY_REF],
                       capture_output=True, text=True, timeout=30)
    except (OSError, subprocess.SubprocessError):
        pass  # the cache entry then expires within its 24-hour TTL


@dataclasses.dataclass
class FastDownload:
    status: str  # ok | not-member | invalid-key | quota | no-file | challenge | error
    url: str = ""
    detail: str = ""
    quota: dict | None = None
    http_status: int = 0


def annas_fast_download(http: Http, host: str, md5: str, key: str, *, domain_index: int = 0,
                        path_index: int = 0) -> FastDownload:
    """Ask the member API for a signed download URL for MD5.

    DOMAIN_INDEX selects the partner server; the first one occasionally 404s for
    a file that another mirror still serves, so callers retry with the next index.
    """
    if not ANNAS_HOST_RE.match(host):
        raise PaperFetchError(f"refusing to send the Anna's Archive key to {host}")
    if not key:
        return FastDownload("invalid-key", detail="no secret key configured")
    response = http.get(f"https://{host}/{FAST_DOWNLOAD_PATH}",
                        params={"md5": md5, "key": key, "path_index": path_index,
                                "domain_index": domain_index})
    if response.is_challenge:
        return FastDownload("challenge", detail=f"HTTP {response.status} challenge page",
                            http_status=response.status)
    try:
        payload = json.loads(response.text)
    except ValueError:
        payload = None
    if not isinstance(payload, dict):
        return FastDownload("error", detail=f"HTTP {response.status} non-JSON response",
                            http_status=response.status)
    info = payload.get("account_fast_download_info")
    info = info if isinstance(info, dict) else None
    url = payload.get("download_url")
    if url:
        return FastDownload("ok", url=url, quota=info, http_status=response.status)
    error = str(payload.get("error") or f"HTTP {response.status}")
    lowered = error.lower()
    if "not a member" in lowered:
        status = "not-member"
    elif "invalid secret key" in lowered:
        status = "invalid-key"
    # The live refusal reads "No downloads left", which says neither "quota" nor "limit".
    elif ("no downloads left" in lowered or "quota" in lowered or "limit" in lowered
          or response.status == 429 or quota_remaining(info) == 0):
        status = "quota"
    elif "not found" in lowered or response.status == 404:
        status = "no-file"
    else:
        status = "error"
    return FastDownload(status, detail=error[:200], quota=info, http_status=response.status)


def quota_remaining(info: dict | None) -> int | None:
    """Fast downloads left, as the API's account_fast_download_info reports them, if it does."""
    value = (info or {}).get("downloads_left")
    return value if isinstance(value, int) and not isinstance(value, bool) else None


def libgen_md5s(http: Http, doi: str) -> list[str]:
    """DOI -> md5 list through LibGen's scimag JSON API (no bot challenge)."""
    response = http.get(LIBGEN_JSON_URL, params={"object": "e", "doi": doi}, timeout=45)
    raise_if_transient(response, "LibGen")
    if response.status != 200:
        return []
    try:
        payload = json.loads(response.text)
    except ValueError:
        return []
    md5s: list[str] = []
    if isinstance(payload, dict):
        for edition in payload.values():
            if not isinstance(edition, dict):
                continue
            raw = str(edition.get("doi") or "").strip().lower()
            edition_doi = normalize_doi(raw) or raw
            if edition_doi and edition_doi != doi.lower():
                continue
            for file_ in (edition.get("files") or {}).values():
                md5 = str(file_.get("md5") or "").lower()
                if MD5_RE.match(md5) and md5 not in md5s:
                    md5s.append(md5)
    return md5s


def libgen_download(http: Http, md5: str) -> Response | None:
    """md5 -> the PDF from LibGen's own mirror: its ads page links a one-time get.php URL.

    Tried before Anna's fast download, which spends the daily member quota and whose
    partner servers lack some files LibGen still serves."""
    page = http.get(LIBGEN_ADS_URL, params={"md5": md5}, timeout=60)
    if page.status != 200:
        return None
    link = re.search(r'href="([^"]*get\.php\?[^"]*)"', page.text)
    if not link:
        return None
    response = http.get(urllib.parse.urljoin(LIBGEN_ADS_URL, html.unescape(link.group(1))), timeout=180)
    return response if response.is_pdf else None


def libgen_isbn_files(http: Http, isbn: str, *, strict: bool = False) -> list[dict]:
    """ISBN -> LibGen file records (md5, extension, filesize, title, year, flags).

    Same unchallenged JSON API as ``libgen_md5s``; hyphens and spaces are
    stripped because the API rejects formatted ISBNs. Each record carries the
    edition's title/year plus the file's ``extension``, ``filesize`` (int) and
    the ``scanned``/``vector``/``ocr`` flags LibGen exposes as inspection hints.
    STRICT distinguishes failed/unknown responses from a recognized empty lookup.
    """
    isbn = re.sub(r"[^0-9Xx]", "", isbn)
    if len(isbn) not in (10, 13):
        if strict:
            raise PaperFetchError("Book lookup needs an ISBN-10 or ISBN-13")
        return []
    response = http.get(LIBGEN_JSON_URL, params={"object": "e", "isbn": isbn}, timeout=45)
    if response.status != 200:
        if strict:
            raise PaperFetchError(f"LibGen ISBN lookup returned HTTP {response.status}")
        return []
    try:
        editions = json.loads(response.text)
    except ValueError:
        if strict:
            raise PaperFetchError("LibGen ISBN lookup returned invalid JSON") from None
        return []
    if editions in ({}, []):
        return []
    if not isinstance(editions, dict):
        if strict:
            raise PaperFetchError("LibGen ISBN lookup returned an unknown layout")
        return []
    file_ids: dict[str, dict] = {}
    for edition in editions.values():
        if not isinstance(edition, dict):
            if strict:
                raise PaperFetchError("LibGen ISBN lookup returned a malformed edition")
            continue
        edition_files = edition.get("files")
        if edition_files in (None, [], {}):
            # LibGen lists editions that have no file (chapters, catalogue-only
            # records) and omits their "files" key; such an edition adds nothing.
            continue
        if not isinstance(edition_files, dict):
            if strict:
                raise PaperFetchError("LibGen ISBN lookup returned a malformed files object")
            continue
        for file_ in edition_files.values():
            if not isinstance(file_, dict):
                if strict:
                    raise PaperFetchError("LibGen ISBN lookup returned a malformed file reference")
                continue
            fid = str(file_.get("f_id") or "")
            if not fid and strict:
                raise PaperFetchError("LibGen ISBN lookup omitted a file identifier")
            if fid and fid not in file_ids:
                file_ids[fid] = {"title": edition.get("title") or "", "year": str(edition.get("year") or ""),
                                 "author": edition.get("author") or "", "edition": str(edition.get("edition") or ""),
                                 "language": edition.get("language") or ""}
    return _libgen_file_records(http, file_ids, strict=strict)


def _libgen_file_records(http: Http, file_ids: dict[str, dict], *, strict: bool = False) -> list[dict]:
    """LibGen file ids (mapped to their edition metadata) -> file records via ``object=f``."""
    if not file_ids:
        return []
    records: list[dict] = []
    ids = list(file_ids)
    for start in range(0, len(ids), 50):
        chunk = ids[start:start + 50]
        response = http.get(LIBGEN_JSON_URL, params={"object": "f", "ids": ",".join(chunk)}, timeout=45)
        if response.status != 200:
            if strict:
                raise PaperFetchError(f"LibGen file lookup returned HTTP {response.status}")
            continue
        try:
            files = json.loads(response.text)
        except ValueError:
            if strict:
                raise PaperFetchError("LibGen file lookup returned invalid JSON") from None
            continue
        if not isinstance(files, dict):
            if strict:
                raise PaperFetchError("LibGen file lookup returned an unknown layout")
            continue
        if strict and set(map(str, files)) != set(chunk):
            raise PaperFetchError("LibGen file lookup returned an incomplete or mismatched file set")
        for fid, info in files.items():
            if not isinstance(info, dict):
                if strict:
                    raise PaperFetchError("LibGen file lookup returned a malformed file")
                continue
            md5 = str(info.get("md5") or "").lower()
            if not MD5_RE.match(md5):
                if strict:
                    raise PaperFetchError("LibGen file lookup omitted a valid MD5")
                continue
            try:
                size = int(info.get("filesize") or 0)
            except ValueError:
                size = 0
            locator = str(info.get("locator") or "").replace("\\", "/")
            records.append({
                "md5": md5, "extension": (info.get("extension") or "").lower(), "size_bytes": size,
                "pages": info.get("pages") or "", "scanned": info.get("scanned") == "Y",
                "vector": info.get("vector") == "Y", "ocr": info.get("ocr") == "Y",
                "filename": locator.rsplit("/", 1)[-1], "source": "libgen",
                **file_ids.get(str(fid), {}),
            })
    return records


LIBGEN_SEARCH_URL = "https://libgen.li/index.php"
LIBGEN_SEARCH_LIMIT = 100


def _html_text(fragment: str) -> str:
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment))).strip()


def libgen_search_files(http: Http, query: str, *, strict: bool = False) -> tuple[list[dict], int]:
    """Free-text query -> (LibGen file records, total file hits LibGen reports).

    LibGen has no JSON search endpoint, but its HTML search page is not behind a
    bot challenge. Only the file ids and edition metadata are read from the
    results table; md5, size and scan flags come from the same ``object=f`` JSON
    API as the ISBN route. At most LIBGEN_SEARCH_LIMIT files are returned, so a
    total above the record count means the search was truncated.
    """
    response = http.get(LIBGEN_SEARCH_URL, params={"req": query, "res": str(LIBGEN_SEARCH_LIMIT), "curtab": "f"},
                        timeout=60)
    if response.is_challenge:
        raise PaperFetchError(f"LibGen search answered with a bot challenge (HTTP {response.status})")
    if response.status != 200:
        raise PaperFetchError(f"LibGen search returned HTTP {response.status}")
    page = response.text
    total = re.search(r'curtab=f[^"]*">\s*Files\s*<span[^>]*>\s*([0-9]+)\s*<', page)
    if not total:
        raise PaperFetchError("LibGen search returned an unrecognized page")
    total_files = int(total[1])
    if total_files == 0:
        return [], 0
    table = re.search(r'id="tablelibgen".*?<tbody>(.*?)</tbody>', page, re.S)
    rows = re.findall(r"<tr\b[^>]*>(.*?)</tr>", table[1], re.S) if table else []
    file_ids: dict[str, dict] = {}
    for row in rows:
        cells = re.findall(r"<td\b[^>]*>(.*?)</td>", row, re.S)
        fid = re.search(r"file\.php\?id=([0-9]+)", row)
        if fid and re.match(r"\s*<td\s+colspan=[\"']?5\b", row):
            # A file attached to no edition: one colspan=5 cell holds its
            # file name and path in place of title/author/publisher/year/language.
            # It has no edition metadata; the file record still names the file.
            file_ids.setdefault(fid[1], {"title": "", "author": "", "year": "", "edition": "", "language": ""})
            continue
        if len(cells) < 8 or not fid:
            raise PaperFetchError("LibGen search returned an unrecognized result row")
        titles = [_html_text(t) for t in re.findall(r'href="edition\.php\?id=[0-9]+"[^>]*>(.*?)</a>', cells[0], re.S)]
        title = next((t for t in titles if t and not re.fullmatch(r"[0-9X;,\s-]+", t)), "")
        file_ids.setdefault(fid[1], {"title": title, "author": _html_text(cells[1]), "year": _html_text(cells[3]),
                                     "edition": "", "language": _html_text(cells[4])})
    if not file_ids:
        raise PaperFetchError("LibGen search reported files but its result table was not recognized")
    return _libgen_file_records(http, file_ids, strict=strict), total_files


# ---------------------------------------------------------------------------
# Book candidates and explicit review
# ---------------------------------------------------------------------------

BOOK_REVIEW_CHECKS = ("identity", "edition", "language", "completeness", "physical_pages")


def book_target(value: dict) -> dict:
    """Validate the supplied edition identity, without choosing an edition.

    The shared bibliography policy owns these decisions. Discovery metadata and
    filenames are never evidence that the requested edition has been obtained.
    """
    if not isinstance(value, dict):
        raise PaperFetchError("Book target must be a JSON object")
    target = {}
    for field in ("title", "author", "year", "edition", "language", "isbn", "query"):
        item = value.get(field, "")
        if not isinstance(item, str):
            raise PaperFetchError(f"Book target {field} must be a string")
        target[field] = item.strip()
    for field in ("title", "year", "edition", "language"):
        if not target[field]:
            raise PaperFetchError(f"Book target needs an explicit {field}")
    if not re.fullmatch(r"[0-9]{4}", target["year"]):
        raise PaperFetchError("Book target year must contain four digits")
    if target["isbn"]:
        target["isbn"] = re.sub(r"[\s-]", "", target["isbn"]).upper()
        if not re.fullmatch(r"(?:[0-9]{9}[0-9X]|[0-9]{13})", target["isbn"]):
            raise PaperFetchError("Book target ISBN must be an ISBN-10 or ISBN-13")
    return target


def book_size_bytes(value: str) -> int | None:
    """Parse a provider's rounded size; unknown sizes stay unknown."""
    match = re.fullmatch(r"([0-9]+(?:\.[0-9]+)?)\s*([KMG])B", value.strip(), re.I)
    if not match:
        return None
    size = int(float(match[1]) * {"K": 1024, "M": 1024**2, "G": 1024**3}[match[2].upper()])
    return size if size > 0 else None


def parse_annas_book_results(page: str) -> list[dict]:
    """Extract book candidates using the website downloader's result format.

    These are unverified search observations, never acceptance decisions. An
    unrecognized response is an error, rather than evidence of no matching book.
    """
    page = re.sub(r"<(script|style)\b[^>]*>.*?</\1>", "", page, flags=re.I | re.S)
    positions = []
    seen = set()
    for match in re.finditer(r'href=[\"\']/md5/([0-9a-f]{32})[\"\']', page, re.I):
        md5 = match[1].lower()
        if md5 not in seen:
            seen.add(md5)
            positions.append((md5, match.start()))
    results = []
    for i, (md5, start) in enumerate(positions):
        end = positions[i + 1][1] if i + 1 < len(positions) else len(page)
        block = page[start:end]
        block = block[block.find(">") + 1:]
        lines = [line.strip() for line in html.unescape(re.sub(r"<[^>]+>", "\n", block)).splitlines()
                 if line.strip()]
        metadata = next((line for line in lines if "·" in line and
                         any(ANNAS_FORMAT_RE.fullmatch(token.strip()) for token in line.split("·"))), "")
        if not metadata:
            continue
        record = dict(md5=md5, title="", authors="", format="", size="", size_bytes=None,
                      year="", language="", source="annas-archive", filename="", edition="")
        for token in map(str.strip, metadata.split("·")):
            if book_size_bytes(token) is not None:
                record["size"], record["size_bytes"] = token, book_size_bytes(token)
            elif re.fullmatch(r"[12][0-9]{3}", token):
                record["year"] = token
            elif ANNAS_FORMAT_RE.fullmatch(token) and not record["format"]:
                record["format"] = token.lower()
            elif re.search(r"\[[a-z]{2,3}\]", token, re.I):
                record["language"] = token
        meaningful = [line for line in lines if "·" not in line and line != "*"
                      and not line.startswith(("Read more", "Save", "Show more"))]
        for line in meaningful:
            if re.search(r"\.[A-Za-z][A-Za-z0-9]{1,4}$", line):
                record["filename"] = line
                break
        meaningful = [line for line in meaningful if line != record["filename"]]
        if meaningful:
            record["title"] = meaningful[0]
        if len(meaningful) > 1:
            record["authors"] = meaningful[1]
        results.append(record)
    if positions and len(results) != len(positions):
        raise PaperFetchError("Anna's book search returned an unrecognized result layout")
    if not positions and not re.search(r"\bno (?:files|results)(?: were)? found\b", html.unescape(page), re.I):
        raise PaperFetchError("Anna's book search returned an unrecognized page")
    return results


def annas_search_url(host: str, query: str) -> str:
    return f"https://{host}/search?" + urllib.parse.urlencode({"q": query, "content": "book_any"})


def annas_search_save_name(query: str) -> str:
    """Download name for a browser-saved search page, stable per query."""
    return f"{DOWNLOAD_PREFIX}-annas-search-{hashlib.sha1(query.encode()).hexdigest()[:10]}.html"


# Runs in a tab that already shows the search results (DDoS-Guard cleared). It
# re-fetches the page so the file holds the server HTML, without the "Recent
# downloads" links the page's JavaScript injects, and saves it as a download.
ANNAS_SEARCH_SNIPPET = """
(async () => {
  const r = await fetch(location.href, {credentials: 'include'});
  const body = await r.text();
  const a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([body], {type: 'text/html'}));
  a.download = __NAME__;
  document.body.appendChild(a); a.click(); a.remove();
  return {status: r.status, bytes: body.length};
})()
""".strip()


def annas_browser_search(host: str, query: str) -> dict:
    """The browser step that replaces the challenged CLI search for QUERY."""
    name = annas_search_save_name(query)
    return {"url": annas_search_url(host, query), "save_as": str(DEFAULT_DOWNLOADS_DIR / name),
            "snippet": ANNAS_SEARCH_SNIPPET.replace("__NAME__", json.dumps(name)),
            "rerun_with": f"--annas-search-html {DEFAULT_DOWNLOADS_DIR / name}"}


def annas_search_page_query(page: str) -> str:
    """The query a saved Anna's search page was produced for ('' if absent)."""
    match = re.search(r"<input\b[^>]*\bname=[\"']q[\"'][^>]*>", page, re.I)
    value = re.search(r"\bvalue=[\"']([^\"']*)[\"']", match[0]) if match else None
    return html.unescape(value[1]).strip() if value else ""


ANNAS_NO_EXACT_MATCHES = ("Anna's page listed no exact matches; it says this can be a slow-search artifact, "
                          "so reload the search in a new tab and save it again")


def annas_page_incomplete(page: str) -> str:
    """Why a recognized Anna's search page may not list every match ('' if it does not say so)."""
    return ANNAS_NO_EXACT_MATCHES if re.search(r"\bNo files found\b", page) else ""


def search_annas_books(http: Http, query: str, base_url: str) -> list[dict]:
    """Search book metadata through the shared HTTP client; never read a key.

    Anna's Archive has no search API (its /llms.txt: "We don't yet have a search
    API"); the member key only unlocks /dyn/api/fast_download.json, which needs
    an md5. /search sits behind DDoS-Guard, so from a CLI this normally raises
    ``AnnasSearchNeedsBrowser``; ``annas_browser_search`` names the browser step.
    """
    host = resolve_annas_hosts(None, base_url)[0]
    response = http.get(f"https://{host}/search", params={"q": query, "content": "book_any"}, timeout=45)
    if response.is_challenge:
        raise AnnasSearchNeedsBrowser(
            f"Anna's Archive has no search API and DDoS-Guard challenges /search for non-browser "
            f"clients (HTTP {response.status}). Open the search in Chrome, save it with the snippet, and "
            f"rerun book-candidates with --annas-search-html (docs/book-acquisition.md, "
            f"'Anna's Archive search')")
    if response.status != 200:
        raise PaperFetchError(f"Anna's book search returned HTTP {response.status}")
    return parse_annas_book_results(response.text)


def _libgen_candidate(record: dict) -> dict:
    size = record.get("size_bytes")
    size = size if isinstance(size, int) and not isinstance(size, bool) and size > 0 else None
    return {**record, "authors": record.get("author", ""), "format": record.get("extension", ""),
            "size_bytes": size, "size": f"{size / 1024**2:.1f}MB" if size else ""}


def libgen_book_results(http: Http, isbn: str, *, strict: bool = False) -> list[dict]:
    """Expose existing ISBN file records without discarding inspection hints."""
    return [_libgen_candidate(record) for record in libgen_isbn_files(http, isbn, strict=strict)]


# ---------------------------------------------------------------------------
# Z-Library metadata index (local; built by paper_fetch_zlib.py)
# ---------------------------------------------------------------------------

ZLIB_DIR = Path.home() / ".local" / "share" / "paper-fetch" / "zlib3"
ZLIB_INDEX_ENV = "PAPER_FETCH_ZLIB_INDEX"
ZLIB_INDEX_SCHEMA = "2"
ZLIB_SEARCH_LIMIT = 200
# Title words that catalogues often replace with "&" or drop.
_ZLIB_OPTIONAL_WORDS = {"and", "et", "und"}


def zlib_index_path() -> Path:
    return Path(os.environ.get(ZLIB_INDEX_ENV) or ZLIB_DIR / "index.sqlite")


def isbn_digits(value: str) -> str:
    """ISBN without separators ('' unless it has the length of an ISBN-10 or -13)."""
    value = re.sub(r"[^0-9Xx]", "", str(value)).upper()
    return value if re.fullmatch(r"[0-9]{9}[0-9X]|[0-9]{13}", value) else ""


def isbn13(value: str) -> str:
    """Canonical ISBN-13 of an ISBN-10 or -13 ('' for anything else).

    Catalogues record either form for the same book, so lookups compare ISBN-13s.
    """
    value = isbn_digits(value)
    if len(value) == 13:
        return value
    if len(value) == 10:
        core = "978" + value[:9]
        total = sum((1 if index % 2 == 0 else 3) * int(digit) for index, digit in enumerate(core))
        return core + str((10 - total % 10) % 10)
    return ""


def _fts_tokens(text: str) -> list[str]:
    """Words as FTS5's unicode61 tokenizer sees them: letters, digits and marks.

    Marks matter: Indic vowel signs are combining characters, and splitting
    at them would turn a Hindi title into meaningless fragments.
    """
    text = unicodedata.normalize("NFC", re.sub(r"[{}\\]", "", text))
    tokens, current = [], []
    for char in text:
        if unicodedata.category(char)[0] in "LNM":
            current.append(char)
        elif current:
            tokens.append("".join(current))
            current = []
    if current:
        tokens.append("".join(current))
    return tokens


def _fts_group(tokens: list[str]) -> str:
    return "(" + " ".join('"' + token.replace('"', '""') + '"' for token in tokens) + ")"


def zlib_title_author_query(target: dict) -> str:
    """FTS5 query: main-title words in the title, first author's surname in title or author.

    The surname may sit in the title (a book about its subject) when the
    catalogue credits an editor or compiler instead. '' when the title has no
    searchable words.
    """
    main_title = re.split(r"[:;?!]|\s[-–—]\s", re.sub(r"[{}\\]", "", target["title"]), maxsplit=1)[0]
    words = [token for token in _fts_tokens(main_title)
             if len(token) > 1 and token.lower() not in _ZLIB_OPTIONAL_WORDS]
    if not words:
        return ""
    query = "title : " + _fts_group(words)
    first_author = re.split(r"\s+and\s+", target.get("author") or "", maxsplit=1)[0].strip()
    surname = first_author.split(",")[0] if "," in first_author else (first_author.split() or [""])[-1]
    surname_words = _fts_tokens(surname)
    if surname_words:
        query += " AND {title author} : " + _fts_group(surname_words)
    return query


def zlib_index_meta(connection: sqlite3.Connection) -> dict:
    meta = dict(connection.execute("SELECT key, value FROM meta").fetchall())
    if meta.get("schema") != ZLIB_INDEX_SCHEMA:
        raise PaperFetchError(f"Z-Library index has schema {meta.get('schema')!r}, expected {ZLIB_INDEX_SCHEMA}; "
                              "rebuild it with `paper-fetch zlib-build`")
    return meta


ZLIB_COLUMNS = ("zlibrary_id", "md5", "title", "author", "publisher", "year", "language", "extension",
                "filesize", "isbns", "deleted")


def _zlib_candidate(row: dict, match: str, snapshot: str) -> dict:
    size = row["filesize"] if isinstance(row["filesize"], int) and row["filesize"] > 0 else None
    record = {"md5": row["md5"], "title": row["title"] or "", "authors": row["author"] or "",
              "author": row["author"] or "", "format": (row["extension"] or "").lower(),
              "size_bytes": size, "size": f"{size / 1024**2:.1f}MB" if size else "",
              "year": row["year"] or "", "language": row["language"] or "", "edition": "",
              "publisher": row["publisher"] or "", "isbns": (row["isbns"] or "").split(), "filename": "",
              "source": "zlib", "zlibrary_id": row["zlibrary_id"], "zlib_match": match, "zlib_snapshot": snapshot}
    # Non-DMCA deletion notes ("spam", "bad file") stay visible as review hints.
    if row["deleted"]:
        record["zlib_deleted"] = row["deleted"]
    return record


def search_zlib_index(target: dict, index: Path | None = None) -> tuple[list[dict], dict]:
    """Book candidates from the local Z-Library metadata index: ISBN, then title plus author.

    Returns (candidates, attempt). A missing index is the attempt status
    ``index-missing``: the route could not run, which is not evidence of
    absence. The index holds only PDFs that Z-Library has not deleted for DMCA,
    and metadata only; files are fetched by md5 through the member
    fast-download like every other candidate.
    """
    index = index or zlib_index_path()
    if not index.is_file():
        return [], {"route": "zlib-index", "status": "index-missing", "index": str(index),
                    "error": "no local Z-Library index; build it with `paper-fetch zlib-refresh`"}
    rows: list[tuple[dict, str]] = []
    isbn = isbn13(target.get("isbn", ""))
    query = zlib_title_author_query(target)
    truncated = False
    try:
        connection = sqlite3.connect(f"{index.resolve().as_uri()}?mode=ro", uri=True)
        try:
            connection.row_factory = sqlite3.Row
            snapshot = zlib_index_meta(connection).get("snapshot", "")
            columns = ", ".join(f"b.{column}" for column in ZLIB_COLUMNS)
            if isbn:
                rows.extend((dict(row), "isbn") for row in connection.execute(
                    f"SELECT {columns} FROM isbn i JOIN books b ON b.zlibrary_id = i.zlibrary_id "
                    "WHERE i.isbn = ? ORDER BY b.zlibrary_id", (isbn,)))
            if query:
                found = connection.execute(
                    f"SELECT {columns} FROM books_fts f JOIN books b ON b.zlibrary_id = f.rowid "
                    "WHERE books_fts MATCH ? ORDER BY b.zlibrary_id LIMIT ?",
                    (query, ZLIB_SEARCH_LIMIT + 1)).fetchall()
                truncated = len(found) > ZLIB_SEARCH_LIMIT
                rows.extend((dict(row), "title-author") for row in found[:ZLIB_SEARCH_LIMIT])
        finally:
            connection.close()
    except (sqlite3.Error, PaperFetchError) as exc:
        return [], {"route": "zlib-index", "status": "unknown", "index": str(index),
                    "error": f"Z-Library index query failed ({type(exc).__name__}: {exc})"}
    candidates: list[dict] = []
    seen: set[str] = set()
    for row, match in rows:
        if row["md5"] not in seen:
            seen.add(row["md5"])
            candidates.append(_zlib_candidate(row, match, snapshot))
    attempt = {"route": "zlib-index", "status": "ok", "snapshot": snapshot, "count": len(candidates),
               "isbn": isbn, "query": query}
    if truncated:
        attempt["truncated"] = True
    return candidates, attempt


def book_text_query(target: dict) -> str:
    """Title/author query for full-text search routes (never the ISBN)."""
    return target["query"] or " ".join(filter(None, (target["title"], target["author"])))


def discover_book_candidates(http: Http, target: dict, *, annas_host: str = "",
                             annas_search_html: str | None = None, zlib_index: Path | None = None) -> dict:
    """Inventory files for an explicitly identified edition, without selecting one.

    Non-browser routes: LibGen ISBN JSON (when an ISBN is given), LibGen
    full-text search, and the local Z-Library metadata index (ZLIB_INDEX,
    default ``zlib_index_path()``). Anna's Archive search has no API and is
    challenged for a CLI; pass ANNAS_SEARCH_HTML (the page a browser saved for
    the same query) to include it. A PDF candidate from the Z-Library index
    makes that browser step unnecessary, so the live Anna's search is then
    ``skipped``. Otherwise its attempt is ``needs-browser`` and the manifest's
    ``annas_browser_search`` names the browser step.
    """
    target = book_target(target)
    query = target["query"] or target["isbn"] or " ".join(filter(None, (target["title"], target["author"])))
    attempts = []
    observations = []
    if target["isbn"]:
        try:
            records = libgen_book_results(http, target["isbn"], strict=True)
            observations.extend(records)
            attempts.append({"route": "libgen-isbn", "status": "ok", "count": len(records)})
        except PaperFetchError as exc:
            attempts.append({"route": "libgen-isbn", "status": "unknown", "error": str(exc)})
        except Exception as exc:
            attempts.append({"route": "libgen-isbn", "status": "error", "error": type(exc).__name__})
    text_query = book_text_query(target)
    try:
        records, total = libgen_search_files(http, text_query, strict=True)
        observations.extend(_libgen_candidate(record) for record in records)
        attempt = {"route": "libgen-search", "status": "ok", "query": text_query, "count": len(records),
                   "total": total}
        if total > len(records):
            attempt["truncated"] = True
        attempts.append(attempt)
    except PaperFetchError as exc:
        attempts.append({"route": "libgen-search", "status": "unknown", "query": text_query, "error": str(exc)})
    except Exception as exc:
        attempts.append({"route": "libgen-search", "status": "error", "query": text_query,
                         "error": type(exc).__name__})
    zlib_records, zlib_attempt = search_zlib_index(target, zlib_index)
    observations.extend(zlib_records)
    attempts.append(zlib_attempt)
    # Only a PDF without a deletion note stands in for Anna's search.
    zlib_pdf = any(record["format"] == "pdf" and not record.get("zlib_deleted") for record in zlib_records)
    hosts = resolve_annas_hosts(http, annas_host)
    browser_search = None
    if annas_search_html is None and zlib_pdf:
        # The browser step stays on record (not requested) in case review
        # rejects every candidate and the search has to run after all.
        attempts.append({"route": "annas-book-search", "status": "skipped", "host": hosts[0],
                         "reason": "the Z-Library index returned PDF candidates, so the browser-only "
                                   "Anna's search was not needed",
                         "fallback": annas_browser_search(hosts[0], query)})
    elif annas_search_html is not None:
        page_query = annas_search_page_query(annas_search_html)
        if " ".join(page_query.split()) != " ".join(query.split()):
            raise PaperFetchError(f"Saved Anna's search page is for {page_query!r}, not the target query {query!r}")
        records = parse_annas_book_results(annas_search_html)
        observations.extend(records)
        attempt = {"route": "annas-book-search", "status": "ok", "count": len(records), "source": "browser-html"}
        if annas_page_incomplete(annas_search_html):
            attempt["incomplete"] = annas_page_incomplete(annas_search_html)
        attempts.append(attempt)
    else:
        try:
            records = search_annas_books(http, query, hosts[0])
            observations.extend(records)
            attempts.append({"route": "annas-book-search", "status": "ok", "count": len(records), "host": hosts[0]})
        except AnnasSearchNeedsBrowser as exc:
            browser_search = annas_browser_search(hosts[0], query)
            attempts.append({"route": "annas-book-search", "status": "needs-browser", "error": str(exc),
                             "host": hosts[0]})
        except PaperFetchError as exc:
            attempts.append({"route": "annas-book-search", "status": "unknown", "error": str(exc), "host": hosts[0]})
        except Exception as exc:
            attempts.append({"route": "annas-book-search", "status": "error", "error": type(exc).__name__,
                             "host": hosts[0]})
    candidates = {}
    for record in observations:
        md5 = record["md5"]
        if md5 in candidates:
            candidates[md5]["observations"].append(record)
        else:
            candidates[md5] = {**record, "observations": [record]}
    complete = all(attempt["status"] == "ok" and not attempt.get("truncated") and not attempt.get("incomplete")
                   for attempt in attempts)
    if candidates:
        status = "needs-review"
    elif browser_search:
        status = "needs-browser"
    else:
        status = "unavailable" if complete else "unknown"
    result = {"version": 1, "target": target, "query": query, "candidates": list(candidates.values()),
              "attempts": attempts, "status": status, "search_complete": complete}
    if browser_search:
        result["annas_browser_search"] = browser_search
    return result


def read_book_candidates(path: Path) -> dict:
    """Read a candidate inventory; its metadata conveys no approval."""
    try:
        manifest = json.loads(path.read_text())
    except (OSError, ValueError) as exc:
        raise PaperFetchError(f"Cannot read book candidates ({type(exc).__name__})") from None
    if not isinstance(manifest, dict) or manifest.get("version") != 1:
        raise PaperFetchError("Unsupported book candidate manifest")
    manifest["target"] = book_target(manifest.get("target"))
    candidates = manifest.get("candidates")
    if not isinstance(candidates, list) or any(not isinstance(item, dict) for item in candidates):
        raise PaperFetchError("Book manifest candidates must be objects")
    ids = [item.get("md5") for item in candidates]
    if any(not isinstance(md5, str) or not MD5_RE.fullmatch(md5) for md5 in ids) or len(ids) != len(set(ids)):
        raise PaperFetchError("Book manifest needs unique valid candidate MD5s")
    return manifest


def book_pdf_facts(path: Path) -> dict:
    """Bind review evidence to exact PDF bytes, without declaring them eligible."""
    path = path.expanduser().resolve()
    if not path.is_file():
        raise PaperFetchError("Book PDF does not exist")
    before = path.stat()
    sha256, md5 = hashlib.sha256(), hashlib.md5()
    with path.open("rb") as stream:
        if stream.read(5) != b"%PDF-":
            raise PaperFetchError("Book candidate is not a PDF")
        stream.seek(0)
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            sha256.update(chunk)
            md5.update(chunk)
    after = path.stat()
    if (before.st_ino, before.st_size, before.st_mtime_ns) != (after.st_ino, after.st_size, after.st_mtime_ns):
        raise PaperFetchError("Book PDF changed while computing its identity")
    return {"file": str(path), "md5": md5.hexdigest(), "sha256": sha256.hexdigest(),
            "size_bytes": after.st_size}


def public_book_source_url(value: str) -> str:
    """Accept a public source reference, excluding credential/signed URL forms.

    Use a landing or permanent public file URL; download session URLs do not
    belong in an evidence manifest. This validates its form, not availability.
    """
    parsed = urllib.parse.urlsplit(value)
    host = (parsed.hostname or "").lower()
    if (parsed.scheme not in ("http", "https") or not host or parsed.username or parsed.password
            or any(char.isspace() for char in value) or "\\" in value
            or host == "localhost" or host.endswith((".localhost", ".local", ".internal"))):
        raise PaperFetchError("Book source needs a public HTTP(S) URL without credentials")
    try:
        address = ipaddress.ip_address(host)
    except ValueError:
        if "." not in host:
            raise PaperFetchError("Book source needs a public host") from None
    else:
        if not address.is_global:
            raise PaperFetchError("Book source must not use a private or local address")
    allowed_query = {"id", "isbn", "doi", "page", "pid", "lang", "download"}
    if any(name.lower() not in allowed_query for name, _ in urllib.parse.parse_qsl(parsed.query, keep_blank_values=True)):
        raise PaperFetchError("Use a permanent book source URL without signed or session query parameters")
    if re.search(r"(?:token|secret|signature|credential|password|api.?key)\s*=", parsed.fragment, re.I):
        raise PaperFetchError("Book source fragment contains credential-like parameters")
    return urllib.parse.urlunsplit(parsed)


def register_book_candidate(manifest: dict, path: Path, source_url: str) -> dict:
    """Add a local publisher/archive PDF as an unreviewed candidate.

    Measure file facts and record provenance only. In particular, never copy the
    desired target's title, author, language or edition into observed metadata.
    """
    source = public_book_source_url(source_url)
    facts = book_pdf_facts(path)
    observed = {"md5": facts["md5"], "sha256": facts["sha256"], "local_file": facts["file"],
                "format": "pdf", "size_bytes": facts["size_bytes"], "source": source,
                "filename": Path(facts["file"]).name, "title": "", "authors": "", "year": "",
                "edition": "", "language": ""}
    candidates = []
    present = False
    for item in manifest["candidates"]:
        candidate = dict(item)
        if candidate["md5"] == facts["md5"]:
            candidate.update(local_file=facts["file"], sha256=facts["sha256"], size_bytes=facts["size_bytes"])
            candidate["observations"] = list(candidate.get("observations", [dict(item)])) + [observed]
            present = True
        candidates.append(candidate)
    if not present:
        candidates.append({**observed, "observations": [observed]})
    return {**manifest, "status": "needs-review", "candidates": candidates}


def stage_book_candidate(manifest: dict, md5: str, out_dir: Path, *, fetcher: Fetcher | None = None,
                         local_file: Path | None = None, name: str = "") -> dict:
    """Stage only the named candidate for inspection, using the existing downloader.

    A local file (for example a browser download) must match the same MD5. Neither
    successful download nor file identity approves its edition or physical pages.
    """
    candidate = next((item for item in manifest["candidates"] if item["md5"] == md5), None)
    if candidate is None or candidate.get("format") != "pdf":
        raise PaperFetchError("Choose an explicit PDF candidate from the inventory")
    if local_file is None and candidate.get("local_file"):
        local_file = Path(candidate["local_file"])
    stem = name or md5
    if not re.fullmatch(r"[A-Za-z0-9_-]+", stem):
        raise PaperFetchError("Staged book name must contain only letters, digits, hyphens or underscores")
    if local_file is not None:
        facts = book_pdf_facts(local_file)
        if facts["md5"] != md5:
            raise PaperFetchError("Local book file does not match the candidate MD5")
        if candidate.get("sha256") and facts["sha256"] != candidate["sha256"]:
            raise PaperFetchError("Local book file no longer matches its registration SHA256")
        out_dir.mkdir(parents=True, exist_ok=True)
        destination = out_dir / f"{stem}.pdf"
        with destination.open("xb") as output:
            try:
                with Path(facts["file"]).open("rb") as source:
                    shutil.copyfileobj(source, output)
            except OSError:
                destination.unlink()
                raise
        facts = book_pdf_facts(destination)
        if facts["md5"] != md5:
            destination.unlink()
            raise PaperFetchError("Local book file changed during staging")
        attempts = []
    else:
        if fetcher is None:
            raise PaperFetchError("Remote book staging needs the existing paper downloader")
        if fetcher.out_dir.resolve() != out_dir.resolve():
            raise PaperFetchError("Book downloader staging directory does not match")
        outcome = fetcher.fetch(md5, name=stem)
        if outcome.status != "ok":
            return outcome.to_dict()
        facts = book_pdf_facts(Path(outcome.file))
        if facts["md5"] != md5:
            Path(outcome.file).unlink()  # Only this operation's newly staged bytes.
            raise PaperFetchError("Downloaded book does not match the candidate MD5")
        attempts = [dataclasses.asdict(attempt) for attempt in outcome.attempts]
    return {"status": "needs-review", **facts, "target": manifest["target"], "attempts": attempts,
            "checks_required": list(BOOK_REVIEW_CHECKS)}


def inspect_book_pdf(path: Path, out_dir: Path, pages: str = "1,2,3,last") -> dict:
    """Render selected pages and extract text/metadata for explicit agent review."""
    for command in ("pdfinfo", "pdftotext", "pdftoppm"):
        if not shutil.which(command):
            raise PaperFetchError(f"Book inspection needs {command}")
    facts = book_pdf_facts(path)
    info = subprocess.run(["pdfinfo", facts["file"]], capture_output=True, text=True, timeout=60)
    if info.returncode != 0:
        raise PaperFetchError("pdfinfo could not read the book PDF")
    count_match = re.search(r"^Pages:\s+([0-9]+)", info.stdout, re.M)
    if not count_match or int(count_match[1]) < 1:
        raise PaperFetchError("Book PDF has no readable pages")
    count = int(count_match[1])
    selected = []
    for item in pages.split(","):
        item = item.strip()
        if item != "last" and not item.isdecimal():
            raise PaperFetchError("Inspection pages must be comma-separated numbers or last")
        page = count if item == "last" else int(item)
        if page > count and pages == "1,2,3,last":
            continue
        if not 1 <= page <= count:
            raise PaperFetchError(f"Inspection page {page} is outside the PDF")
        if page not in selected:
            selected.append(page)
    out_dir.mkdir(parents=True, exist_ok=False)
    (out_dir / "metadata.txt").write_text(info.stdout)
    text_file = out_dir / "text.txt"
    extracted = subprocess.run(["pdftotext", "-layout", facts["file"], str(text_file)], capture_output=True, timeout=120)
    if extracted.returncode != 0:
        raise PaperFetchError("pdftotext could not inspect the book PDF")
    images = []
    for page in selected:
        prefix = out_dir / f"page-{page}"
        rendered = subprocess.run(["pdftoppm", "-f", str(page), "-l", str(page), "-scale-to", "1600",
                                   "-png", "-singlefile", facts["file"], str(prefix)],
                                  capture_output=True, timeout=120)
        image = prefix.with_suffix(".png")
        if rendered.returncode != 0 or not image.is_file():
            raise PaperFetchError(f"Could not render book page {page}")
        images.append({"page": page, "file": str(image.resolve())})
    if book_pdf_facts(Path(facts["file"])) != facts:
        raise PaperFetchError("Book PDF changed during inspection; discard this inspection")
    result = {"status": "needs-review", **facts, "pages": count, "images": images,
              "text_file": str(text_file.resolve()), "metadata_file": str((out_dir / "metadata.txt").resolve()),
              "checks_required": list(BOOK_REVIEW_CHECKS)}
    (out_dir / "inspection.json").write_text(json.dumps(result, indent=2) + "\n")
    return result


def select_book_candidate(manifest: dict, reviews: dict) -> dict:
    """Rank only explicitly reviewed, byte-bound PDFs by their measured size.

    Reviews refer to the shared bibliography policy. This function enforces the
    required evidence structure; it does not pretend to judge semantic evidence.
    """
    if not isinstance(reviews, dict) or reviews.get("version") != 1:
        raise PaperFetchError("Unsupported book review manifest")
    if book_target(reviews.get("target")) != book_target(manifest["target"]):
        raise PaperFetchError("Book review target does not match the candidate inventory")
    records = reviews.get("candidates")
    if not isinstance(records, dict):
        raise PaperFetchError("Book reviews need a candidates object keyed by MD5")
    known = {candidate["md5"] for candidate in manifest["candidates"]}
    if set(records) - known:
        raise PaperFetchError("Book reviews contain candidates outside this inventory")
    eligible, pending, rejected = [], [], []
    for candidate in manifest["candidates"]:
        md5 = candidate["md5"]
        review = records.get(md5, {})
        if not isinstance(review, dict):
            raise PaperFetchError(f"Book review for {md5} must be an object")
        if candidate.get("format") != "pdf":
            rejected.append({"md5": md5, "reason": "Candidate format is not PDF"})
            continue
        negative = next((name for name in BOOK_REVIEW_CHECKS
                         if isinstance(review.get(name), dict) and review[name].get("status") == "rejected"
                         and isinstance(review[name].get("evidence"), str) and review[name]["evidence"].strip()), None)
        if negative:
            rejected.append({"md5": md5, "reason": negative, "evidence": review[negative]["evidence"]})
            continue
        missing = [name for name in BOOK_REVIEW_CHECKS if not isinstance(review.get(name), dict)
                   or review[name].get("status") != "verified"
                   or not isinstance(review[name].get("evidence"), str) or not review[name]["evidence"].strip()]
        if missing:
            pending.append({"md5": md5, "reason": "Missing positive review evidence", "checks": missing})
            continue
        if not isinstance(review.get("file"), str) or not isinstance(review.get("sha256"), str):
            pending.append({"md5": md5, "reason": "Review needs the inspected file and SHA256"})
            continue
        try:
            facts = book_pdf_facts(Path(review["file"]))
        except (OSError, PaperFetchError) as exc:
            pending.append({"md5": md5, "reason": f"Reviewed PDF is unavailable ({type(exc).__name__})"})
            continue
        if facts["md5"] != md5 or facts["sha256"] != review["sha256"]:
            pending.append({"md5": md5, "reason": "Reviewed file bytes changed or identify another candidate"})
            continue
        eligible.append({**candidate, **facts})
    eligible.sort(key=lambda candidate: (candidate["size_bytes"], candidate["md5"]))
    return {"status": "ok" if eligible else "needs-review", "selected": eligible[0] if eligible else None,
            "eligible": eligible, "pending": pending, "rejected": rejected,
            "search_complete": manifest.get("search_complete", False), "attempts": manifest.get("attempts", []),
            "selection_scope": "smallest measured file among explicitly reviewed eligible candidates"}


def scidb_md5s_from_html(page: str, doi: str) -> list[str]:
    """md5s of result cards whose Sci-Hub filename matches DOI exactly.

    SciDB pages list related papers too; a bare ``/md5/`` scrape returns the wrong
    paper. Only cards naming ``scihub/<doi>.pdf`` are trusted.
    """
    expected = f"scihub/{doi}.pdf"
    md5s: list[str] = []
    for block in re.split(r'(?i)<div[^>]*class="[^"]*(?:h-\[|js-aarecord|aarecord)[^"]*"', page)[1:]:
        text = html.unescape(re.sub(r"<[^>]+>", " ", block)).lower()
        if expected not in text:
            continue
        for md5 in re.findall(r"/md5/([0-9a-f]{32})", block, flags=re.I):
            if md5.lower() not in md5s:
                md5s.append(md5.lower())
    if not md5s:
        # Single-record layout: the page itself is the DOI's record.
        text = html.unescape(re.sub(r"<[^>]+>", " ", page)).lower()
        found = re.findall(r"/md5/([0-9a-f]{32})", page, flags=re.I)
        if expected in text and len(set(found)) == 1:
            md5s = [found[0].lower()]
    return md5s


# ---------------------------------------------------------------------------
# PDF verification
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class Verification:
    is_pdf: bool
    size: int
    pages: int
    title_match: float
    doi_found: bool
    text_available: bool
    verdict: str  # verified | unverified-no-text | unverified-no-metadata | mismatch | not-pdf
    excerpt: str = ""
    title_phrase: bool = False  # the whole title (or its main part) appears near the start of the text
    author_found: bool = False
    md5_match: bool | None = None  # None when no md5 was expected

    def to_dict(self) -> dict[str, Any]:
        return dataclasses.asdict(self)


def pdf_text(path: Path, pages: int = 3) -> str:
    if not shutil.which("pdftotext"):
        return ""
    try:
        out = subprocess.run(["pdftotext", "-l", str(pages), str(path), "-"],
                             capture_output=True, timeout=120)
    except (OSError, subprocess.SubprocessError):
        return ""
    return out.stdout.decode("utf-8", "replace")


def pdf_pages(path: Path) -> int:
    if not shutil.which("pdfinfo"):
        return 0
    try:
        out = subprocess.run(["pdfinfo", str(path)], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return 0
    match = re.search(r"^Pages:\s+(\d+)", out.stdout, re.M)
    return int(match.group(1)) if match else 0


def file_md5(path: Path) -> str:
    digest = hashlib.md5()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _phrase_text(text: str) -> str:
    """TEXT lowercased to ASCII words separated by single spaces, line-break hyphens joined."""
    joined = re.sub(r"(\w)-\s*\n\s*(\w)", r"\1\2", _ascii(text))
    return " ".join(re.findall(r"[a-z0-9]+", joined.lower()))


# How far into the extracted text (in phrase-normalised characters) a title phrase
# counts: the title page, not a later citation of a similarly named work.
TITLE_PHRASE_WINDOW = 4000
# Share of title words that verifies a file by itself, for titles of at least
# TITLE_RATIO_MIN_WORDS significant words. Shorter titles, or a lower share, also
# need an author's surname: two common words of a three-word title matched an
# unrelated paper (28 Nov 2026: a "Nuclear Winter" news piece passed as "More
# average utilitarianisms" at 0.67).
TITLE_RATIO_ALONE = 0.85
TITLE_RATIO_MIN_WORDS = 4
TITLE_RATIO_WITH_AUTHOR = 0.6


def _title_phrase_found(title: str, text: str) -> bool:
    head = _phrase_text(text)[:TITLE_PHRASE_WINDOW]
    candidates = [_phrase_text(title)]
    main = re.split(r"[:?!.]", title, maxsplit=1)[0]
    if len(_title_tokens(main)) >= 2:
        candidates.append(_phrase_text(main))
    return any(phrase and re.search(rf"(?<![a-z0-9]){re.escape(phrase)}(?![a-z0-9])", head) for phrase in candidates)


def _author_found(authors: Iterable[str], lowered: str) -> bool:
    for author in list(authors)[:3]:
        surname = author.split(",")[0] if "," in author else (author.split() or [""])[-1]
        token = _ascii(surname).lower().strip()
        if len(token) > 2 and re.search(rf"(?<![a-z]){re.escape(token)}(?![a-z])", lowered):
            return True
    return False


def verify_pdf(path: Path, work: Work | None, md5: str = "") -> Verification:
    """Whether PATH is a PDF of WORK. With MD5 (the file Anna's or LibGen named), the file must hash to it."""
    data = b""
    if path.exists():
        with path.open("rb") as stream:
            data = stream.read(8)
    size = path.stat().st_size if path.exists() else 0
    if data[:5] != b"%PDF-" or size < 2000:
        return Verification(False, size, 0, 0.0, False, False, "not-pdf")
    md5_match = file_md5(path) == md5.lower() if md5 else None
    text = pdf_text(path)
    flat = re.sub(r"\s+", " ", text)
    text_available = len(re.findall(r"[A-Za-z]{3,}", flat)) > 40
    excerpt = flat[:240]
    if md5_match is False:
        return Verification(True, size, pdf_pages(path), 0.0, False, text_available, "mismatch", excerpt,
                            md5_match=False)
    if work is None or (not work.title and not work.doi):
        return Verification(True, size, pdf_pages(path), 0.0, False, text_available,
                            "unverified-no-metadata", excerpt, md5_match=md5_match)
    tokens = _title_tokens(work.title)
    lowered = _ascii(flat).lower()
    hits = sum(1 for tok in tokens if tok in lowered)
    ratio = hits / len(tokens) if tokens else 0.0
    doi_found = bool(work.doi) and work.doi.lower() in lowered
    phrase = bool(work.title) and _title_phrase_found(work.title, text)
    author = _author_found(work.authors or [], lowered)
    if not text_available:
        verdict = "unverified-no-text"
    elif (doi_found or phrase
          or (ratio >= TITLE_RATIO_ALONE and len(tokens) >= TITLE_RATIO_MIN_WORDS)
          or (ratio >= TITLE_RATIO_WITH_AUTHOR and author)):
        verdict = "verified"
    else:
        verdict = "mismatch"
    return Verification(True, size, pdf_pages(path), round(ratio, 2), doi_found,
                        text_available, verdict, excerpt, phrase, author, md5_match)


# ---------------------------------------------------------------------------
# Browser job (for challenged hosts)
# ---------------------------------------------------------------------------

BROWSER_SNIPPET = r"""
(async () => {
  const job = __JOB__;
  const out = [];
  for (const item of job.items) {
    if (new URL(item.url).origin !== location.origin) { out.push({i: item.i, skipped: 'other-origin'}); continue; }
    try {
      const r = await fetch(item.url, {credentials: 'include'});
      const b = await r.blob();
      const isPdf = b.type.includes('pdf') || (await b.slice(0, 5).text()) === '%PDF-';
      if (r.status === 200 && isPdf) {
        const a = document.createElement('a');
        a.href = URL.createObjectURL(b); a.download = item.name;
        document.body.appendChild(a); a.click(); a.remove();
        out.push({i: item.i, saved: item.name, bytes: b.size});
      } else if ((item.kind === 'scidb' || item.kind === 'md5') && r.status === 200) {
        // Anna's Archive: resolve the record page, then start a slow partner download.
        // Partner hosts block cross-origin reads, so a hidden iframe carries the
        // download; Chrome saves it under the partner's filename, which embeds the md5.
        let page = new DOMParser().parseFromString(await b.text(), 'text/html');
        let md5Href = null;
        if (item.kind === 'scidb') {
          if (!r.url.includes('/scidb/')) { out.push({i: item.i, result: 'no-record'}); continue; }
          const link = page.querySelector('a[href^="/md5/"]');
          md5Href = link && link.getAttribute('href').slice(0, 37);
          if (!md5Href) { out.push({i: item.i, result: 'no-md5-link'}); continue; }
          page = new DOMParser().parseFromString(await (await fetch(md5Href, {credentials: 'include'})).text(), 'text/html');
        }
        const slow = [...page.querySelectorAll('a[href*="/slow_download/"]')].map(a => a.getAttribute('href'));
        if (!slow.length) { out.push({i: item.i, result: 'no-slow-link'}); continue; }
        let started = false;
        for (const href of slow.slice(0, 3)) {
          const sp = new DOMParser().parseFromString(await (await fetch(href, {credentials: 'include'})).text(), 'text/html');
          const dl = [...sp.querySelectorAll('main a[href]')].find(a => /download now/i.test(a.textContent));
          if (!dl) continue;
          const f = document.createElement('iframe'); f.style.display = 'none'; f.src = dl.getAttribute('href');
          document.body.appendChild(f); started = true; break;
        }
        out.push({i: item.i, result: started ? 'slow-download-started' : 'no-download-link'});
      } else {
        out.push({i: item.i, status: r.status, type: b.type, bytes: b.size});
      }
    } catch (e) { out.push({i: item.i, error: String(e).slice(0, 120)}); }
    await new Promise(res => setTimeout(res, 800));
  }
  return out;
})()
""".strip()


@dataclasses.dataclass
class BrowserJob:
    token: str
    work: dict
    origins: list[dict]  # [{origin, items:[{i,url,name,kind}]}]
    downloads_dir: str
    path: str = ""

    def to_dict(self) -> dict[str, Any]:
        return dataclasses.asdict(self)


def make_browser_job(work: Work, urls: Iterable[tuple[str, str]], job_dir: Path,
                     downloads_dir: Path = DEFAULT_DOWNLOADS_DIR) -> BrowserJob:
    """Group challenged URLs by origin and write JOB.json plus one JS snippet per origin."""
    token = f"{int(time.time()):x}{os.getpid() % 1000:03d}"
    grouped: dict[str, list[dict]] = {}
    for index, (url, kind) in enumerate(urls):
        origin = "{0.scheme}://{0.netloc}".format(urllib.parse.urlparse(url))
        grouped.setdefault(origin, []).append(
            {"i": index, "url": url, "kind": kind, "name": f"{DOWNLOAD_PREFIX}-{token}-{index}.pdf"})
    job = BrowserJob(token, work.to_dict(), [{"origin": o, "items": items} for o, items in grouped.items()],
                     str(downloads_dir))
    job_dir.mkdir(parents=True, exist_ok=True)
    path = job_dir / f"{DOWNLOAD_PREFIX}-{token}.json"
    for group in job.origins:
        snippet = BROWSER_SNIPPET.replace("__JOB__", json.dumps({"items": group["items"]}))
        snippet_path = job_dir / f"{DOWNLOAD_PREFIX}-{token}-{urllib.parse.urlparse(group['origin']).netloc}.js"
        snippet_path.write_text(snippet)
        group["snippet"] = str(snippet_path)
    job.path = str(path)
    path.write_text(json.dumps(job.to_dict(), indent=1))
    return job


def load_browser_job(path: Path) -> BrowserJob:
    data = json.loads(path.read_text())
    job = BrowserJob(data["token"], data["work"], data["origins"], data["downloads_dir"], str(path))
    return job


# Anna's slow partner downloads are saved under the partner's filename, which ends
# "-- <md5> -- Anna's Archive.pdf" (curly or straight apostrophe) and names the DOI as
# "doi 10_1093_analys_42_2_65".
PARTNER_FILE_GLOB = "*Anna*Archive*.pdf"
PARTNER_MD5_RE = re.compile(r"(?<![0-9a-f])([0-9a-f]{32})(?![0-9a-f])")


def partner_file_md5(name: str) -> str:
    """The md5 an Anna's partner filename embeds ('' if none or several)."""
    found = set(PARTNER_MD5_RE.findall(name.lower()))
    return found.pop() if len(found) == 1 else ""


def _doi_token(doi: str) -> str:
    return re.sub(r"[^a-z0-9]", "_", doi.lower())


def job_item_md5(item: dict) -> str:
    """The md5 an item's URL names (an Anna's /md5/ page), or ''."""
    match = re.search(r"/md5/([0-9a-f]{32})(?:[/?#]|$)", item.get("url", ""), re.I)
    return match.group(1).lower() if item.get("kind") == "md5" and match else ""


def match_job_downloads(job: BrowserJob, downloads: Path,
                        resolved_md5s: Iterable[str] = ()) -> tuple[list[tuple[Path, str]], list[dict]]:
    """Files in DOWNLOADS that belong to JOB, each with the md5 it must hash to ('' if unknown).

    A file belongs to the job when it carries the job's token (a snippet download), or when it is
    an Anna's partner download whose embedded md5 is one the job asked for (an /md5/ item, or one a
    browser resolved from a SciDB item: RESOLVED_MD5S). A partner file that names the job's DOI but
    an md5 the job never saw is accepted only when it is the only such md5; several are refused as
    ambiguous. Modification times are never evidence: in a batch they attributed one job's file to
    another (28 Nov 2026). Returns (matches, refusals)."""
    items = {item["i"]: item for group in job.origins for item in group["items"]}
    md5s = {m for m in (job_item_md5(item) for item in items.values()) if m} | {m.lower() for m in resolved_md5s if m}
    matches: list[tuple[Path, str]] = []
    refusals: list[dict] = []
    for path in sorted(downloads.glob(f"{DOWNLOAD_PREFIX}-{job.token}-*.pdf")):
        index = re.search(rf"-{re.escape(job.token)}-(\d+)\.pdf$", path.name)
        item = items.get(int(index.group(1))) if index else None
        matches.append((path, job_item_md5(item) if item else ""))
    doi = _doi_token(job.work.get("doi") or "")
    by_doi: dict[str, list[Path]] = {}
    seen: set[str] = set()
    for path in sorted(downloads.glob(PARTNER_FILE_GLOB)):
        md5 = partner_file_md5(path.name)
        if not md5:
            continue
        if md5 in md5s:
            if md5 not in seen:  # a second copy ("... (1).pdf") of the same file adds nothing
                matches.append((path, md5))
                seen.add(md5)
        elif doi and f"doi {doi} " in path.name.lower().replace("\u2019", "'") + " ":
            by_doi.setdefault(md5, []).append(path)
    if len(by_doi) == 1:
        md5, paths = next(iter(by_doi.items()))
        matches.append((paths[0], md5))
    elif by_doi:
        for md5, paths in by_doi.items():
            refusals.append({"downloaded": str(paths[0]), "refused": "ambiguous",
                             "reason": f"{len(by_doi)} different partner files name this DOI"})
    return matches, refusals


def collect_browser_downloads(job: BrowserJob, out_dir: Path, name: str = "", *,
                              downloads: Path | None = None, resolved_md5s: Iterable[str] = ()) -> dict[str, Any]:
    """Verify and install the file the browser saved for this job (see match_job_downloads)."""
    downloads = downloads or Path(job.downloads_dir)
    work = Work(**{k: v for k, v in job.work.items() if k in Work.__dataclass_fields__})
    matches, refusals = match_job_downloads(job, downloads, resolved_md5s)
    results: list[dict] = list(refusals)
    installed = None
    for candidate, md5 in matches:
        verification = verify_pdf(candidate, work, md5=md5)
        entry = {"downloaded": str(candidate), "expected_md5": md5, "verification": verification.to_dict()}
        if verification.verdict in ("verified", "unverified-no-text", "unverified-no-metadata") and installed is None:
            installed = install_pdf(candidate, out_dir, name or work.slug())
            entry["installed"] = str(installed)
        else:
            entry["kept"] = "not installed"
        results.append(entry)
    status = "ok" if installed else ("mismatch" if results else "no-downloads")
    message = ""
    if status == "no-downloads":
        message = (f"No {DOWNLOAD_PREFIX}-{job.token}-*.pdf, and no Anna's partner file naming one of the job's md5s, "
                   f"in {downloads}. Either the browser step has not run yet, or Chrome blocked the download: it "
                   "allows one automatic download per site, then needs the 'Automatic downloads' permission for "
                   "that origin (one-time, per site).")
    elif refusals and not installed:
        message = "Several partner files name this work's DOI with different md5s; none was installed."
    return {"status": status, "file": str(installed) if installed else "", "job": job.path,
            "results": results, "message": message}


def install_pdf(source: Path, out_dir: Path, stem: str) -> Path:
    out_dir.mkdir(parents=True, exist_ok=True)
    stem = re.sub(r"[^A-Za-z0-9_-]", "", stem) or "paper"
    target = out_dir / f"{stem}.pdf"
    counter = 1
    while target.exists():
        counter += 1
        target = out_dir / f"{stem}-{counter}.pdf"
    shutil.move(str(source), str(target))
    return target


# ---------------------------------------------------------------------------
# Shared Anna's quota ledger
# ---------------------------------------------------------------------------


def state_dir() -> Path:
    return Path(os.environ.get(STATE_DIR_ENV) or Path.home() / ".local" / "state" / "paper-fetch")


def budgets_path() -> Path:
    return Path(os.environ.get(BUDGETS_ENV) or Path.home() / ".config" / "paper-fetch" / "budgets.json")


def _iso(epoch: float | None) -> str | None:
    return time.strftime("%Y-%m-%dT%H:%M:%S%z", time.localtime(epoch)) if epoch else None


@dataclasses.dataclass
class Refusal:
    reason: str  # group-allowance | annas-quota
    message: str


class QuotaLedger:
    """Anna's fast downloads spent by every paper-fetch process on this machine.

    One JSON file under ``state_dir()`` guarded by an flock. Every fast-download
    request reserves a slot first and gives it back unless Anna's handed out a
    download URL, so concurrent processes cannot overspend a group's allowance.
    A process with no budget group is recorded but never refused (the behaviour
    before the ledger); a grouped one is refused once its group's allowance for
    the rolling window is spent, or while Anna's last said no downloads are left.
    Allowances come from ``budgets_path()``:
    ``{"window_hours": 18, "groups": {"personal": 100, "corpus": 100}}``.
    """

    def __init__(self, group: str = "", *, directory: Path | None = None, config: Path | None = None,
                 clock: Callable[[], float] = time.time):
        self.group = group.strip()
        self.directory = directory or state_dir()
        self.config_path = config or budgets_path()
        self.clock = clock
        self.window_hours, self.allowances = self._read_config(required=bool(self.group))
        if self.group and self.group not in self.allowances:
            raise PaperFetchError(f"No allowance for budget group {self.group!r} in {self.config_path}")

    def _read_config(self, *, required: bool) -> tuple[float, dict[str, int]]:
        try:
            config = json.loads(self.config_path.read_text())
        except FileNotFoundError:
            if required:
                raise PaperFetchError(f"Budget groups need the allowances file {self.config_path}") from None
            return float(ANNAS_WINDOW_HOURS), {}
        except (OSError, ValueError) as exc:
            raise PaperFetchError(f"Cannot read the allowances file {self.config_path} ({type(exc).__name__})") from None
        groups = config.get("groups") if isinstance(config, dict) else None
        window = config.get("window_hours", ANNAS_WINDOW_HOURS) if isinstance(config, dict) else None
        if (not isinstance(groups, dict) or not isinstance(window, (int, float)) or isinstance(window, bool)
                or window <= 0 or not all(isinstance(v, int) and not isinstance(v, bool) and v >= 0
                                          for v in groups.values())):
            raise PaperFetchError(f"The allowances file {self.config_path} must be "
                                  '{"window_hours": N, "groups": {"NAME": WHOLE-NUMBER, ...}}')
        # Dated changes, for a membership whose quota changes on a known day:
        # "changes": [{"from": "YYYY-MM-DD", "groups": {...}}], applied from that local date on.
        today = datetime.date.fromtimestamp(self.clock())
        for change in sorted(config.get("changes") or [], key=lambda c: str(c.get("from", ""))
                             if isinstance(c, dict) else ""):
            try:
                start = datetime.date.fromisoformat(change["from"])
                new = change["groups"]
            except (TypeError, KeyError, ValueError):
                raise PaperFetchError(f"Each change in {self.config_path} must be "
                                      '{"from": "YYYY-MM-DD", "groups": {...}}') from None
            if not isinstance(new, dict) or not all(isinstance(v, int) and not isinstance(v, bool) and v >= 0
                                                    for v in new.values()):
                raise PaperFetchError(f"The change from {change['from']} in {self.config_path} has bad groups")
            if start <= today:
                groups = new
        return float(window), dict(groups)

    @property
    def window(self) -> float:
        return self.window_hours * 3600

    def _locked(self, mutate: Callable[[dict, float], Any]) -> Any:
        self.directory.mkdir(parents=True, exist_ok=True)
        path = self.directory / "ledger.json"
        with (self.directory / "ledger.lock").open("a") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            try:
                state = json.loads(path.read_text())
            except FileNotFoundError:
                state = {}
            except ValueError:
                raise PaperFetchError(f"The quota ledger {path} is not valid JSON") from None
            now = self.clock()
            state.setdefault("downloads", [])
            state.setdefault("annas", {})
            state["downloads"] = [d for d in state["downloads"] if now - d["time"] < self.window]
            result = mutate(state, now)
            temporary = path.with_name(f".ledger.{os.getpid()}.tmp")
            temporary.write_text(json.dumps(state, indent=1) + "\n")
            os.replace(temporary, path)
            return result

    def _retry_at(self, state: dict, now: float) -> float | None:
        """When Anna's might next allow a download after it last said none are left."""
        exhausted = state["annas"].get("exhausted_at")
        if not exhausted:
            return None
        earlier = [d["time"] for d in state["downloads"] if d["time"] <= exhausted]
        retry = min(earlier) + self.window if earlier else exhausted + ANNAS_EXHAUSTED_PROBE_SECONDS
        retry = min(retry, exhausted + self.window)
        return retry if now < retry else None

    def reserve(self, md5: str) -> tuple[str, Refusal | None]:
        """Take a slot for one fast download: (slot id, None), or ("", refusal)."""
        def take(state: dict, now: float):
            if self.group:
                used = sum(1 for d in state["downloads"] if d["group"] == self.group)
                if used >= self.allowances[self.group]:
                    return "", Refusal("group-allowance", (
                        f"Budget group {self.group!r} has used its {self.allowances[self.group]} fast "
                        f"downloads for the last {self.window_hours:g} hours; retry when one leaves the window"))
                retry = self._retry_at(state, now)
                if retry:
                    return "", Refusal("annas-quota", (
                        "Anna's Archive last said no fast downloads are left; not asking again before "
                        f"{_iso(retry)}"))
            slot = f"{now:.6f}-{os.getpid()}-{md5[:8]}"
            state["downloads"].append({"id": slot, "time": now, "group": self.group, "md5": md5})
            return slot, None
        return self._locked(take)

    def release(self, slot: str) -> None:
        """Give back a slot whose request spent no download."""
        def drop(state: dict, _now: float):
            state["downloads"] = [d for d in state["downloads"] if d.get("id") != slot]
        self._locked(drop)

    def observe(self, info: dict | None, *, exhausted: bool = False) -> None:
        """Record what Anna's said about the account's remaining fast downloads."""
        left = quota_remaining(info)
        if left is None and not exhausted:
            return

        def note(state: dict, now: float):
            annas = state["annas"]
            if left is not None:
                annas.update(downloads_left=left, observed_at=now)
                per_day = (info or {}).get("downloads_per_day")
                if isinstance(per_day, int) and not isinstance(per_day, bool):
                    annas["downloads_per_day"] = per_day
            if exhausted or left == 0:
                annas.update(exhausted_at=now, downloads_left=0, observed_at=now)
            elif left:
                annas.pop("exhausted_at", None)
        self._locked(note)

    def report(self) -> dict:
        """Per-group use and Anna's last-known state, without asking Anna's anything."""
        def read(state: dict, now: float):
            used: dict[str, int] = {}
            for d in state["downloads"]:
                used[d["group"] or "(none)"] = used.get(d["group"] or "(none)", 0) + 1
            groups = {}
            for name in sorted(set(self.allowances) | {g for g in used if g != "(none)"}):
                allowance = self.allowances.get(name)
                own = sorted(d["time"] for d in state["downloads"] if d["group"] == name)
                groups[name] = {"allowance": allowance, "used": used.get(name, 0),
                                "remaining": None if allowance is None else max(0, allowance - used.get(name, 0)),
                                "next_slot_frees": _iso(own[0] + self.window) if own else None}
            annas = state["annas"]
            retry = self._retry_at(state, now)
            return {"window_hours": self.window_hours, "config": str(self.config_path),
                    "ledger": str(self.directory / "ledger.json"), "groups": groups,
                    "ungrouped_used": used.get("(none)", 0), "total_used": len(state["downloads"]),
                    "annas": {"downloads_left": annas.get("downloads_left"),
                              "downloads_per_day": annas.get("downloads_per_day"),
                              "observed_at": _iso(annas.get("observed_at")),
                              "exhausted_until": _iso(retry)}}
        return self._locked(read)

    def summary(self) -> dict:
        """The part of report() that one outcome carries."""
        report = self.report()
        summary = {"annas_downloads_left": report["annas"]["downloads_left"],
                   "annas_downloads_per_day": report["annas"]["downloads_per_day"],
                   "annas_observed_at": report["annas"]["observed_at"],
                   "window_hours": report["window_hours"]}
        if self.group:
            group = report["groups"][self.group]
            summary.update(budget_group=self.group, group_allowance=group["allowance"],
                           group_used=group["used"], group_remaining=group["remaining"])
        return summary


# ---------------------------------------------------------------------------
# Orchestration
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class Attempt:
    route: str
    target: str
    result: str

    def to_dict(self) -> dict[str, str]:
        return dataclasses.asdict(self)


# The statuses `get` (and `book-stage` when it downloads) reports. Only
# `unavailable` means every route answered and none has the work, so it is the
# only status on which a caller may record a gap.
OUTCOME_STATUSES = {
    "ok": "a verified file was staged",
    "quota": "Anna's fast downloads, or this budget group's allowance, are spent; retry later "
             "(a browser job for the slow partner copy may be attached as a fallback)",
    "transient": "a network failure, timeout, rate limit or server error stopped a route; retry later",
    "blocked": "the Anna's membership lapsed or its key is missing or invalid; Pablo must act",
    "needs-browser": "only hosts behind a bot challenge remain; run the attached browser job",
    "needs-person": "a step only a person can take (a CAPTCHA, Chrome's download permission)",
    "unavailable": "every route answered and none has the work",
    "error": "the tool itself failed: a bug or a configuration problem",
}


@dataclasses.dataclass
class Outcome:
    """What one `get` produced. STATUS is one of OUTCOME_STATUSES."""

    status: str
    work: Work | None
    file: str = ""
    route: str = ""
    verification: Verification | None = None
    attempts: list[Attempt] = dataclasses.field(default_factory=list)
    browser_job: BrowserJob | None = None
    message: str = ""
    reason: str = ""  # blocked: not-member | invalid-key | no-key; quota: annas-quota | group-allowance
    quota: dict | None = None

    def to_dict(self) -> dict[str, Any]:
        return {
            "status": self.status,
            "reason": self.reason,
            "quota": self.quota,
            "work": self.work.to_dict() if self.work else None,
            "file": self.file,
            "route": self.route,
            "verification": self.verification.to_dict() if self.verification else None,
            "attempts": [a.to_dict() for a in self.attempts],
            "browser_job": self.browser_job.to_dict() if self.browser_job else None,
            "message": self.message,
        }


def _redact(url: str) -> str:
    parsed = urllib.parse.urlparse(url)
    return f"{parsed.scheme}://{parsed.netloc}{parsed.path[:60]}"


class Fetcher:
    def __init__(self, http: Http, out_dir: Path, job_dir: Path, *, annas_host: str = "",
                 key_reader: Callable[[], str] = annas_secret_key, log: Callable[[str], None] | None = None,
                 downloads_dir: Path = DEFAULT_DOWNLOADS_DIR, skip_annas: bool = False,
                 ledger: QuotaLedger | None = None):
        self.http = http
        self.out_dir = out_dir
        self.job_dir = job_dir
        self.annas_override = annas_host
        self.key_reader = key_reader
        self.log = log or (lambda _msg: None)
        self.downloads_dir = downloads_dir
        self.skip_annas = skip_annas
        self.ledger = ledger
        self._hosts: list[str] | None = None
        self._key: str | None = None
        self._reset_run()

    def _reset_run(self) -> None:
        self._transient: list[str] = []  # routes stopped by a network failure, rate limit or server error
        self._bugs: list[str] = []  # routes stopped by an unexpected exception
        self._quota: Refusal | None = None
        self._annas_info: dict | None = None

    def annas_key(self) -> str:
        if self._key is None:
            self._key = self.key_reader()
        return self._key

    # -- metadata -----------------------------------------------------------

    def resolve_work(self, ident: str, *, author: str = "") -> tuple[Work | None, list[str], str]:
        """Return (work, extra candidate urls, md5) for an identifier."""
        kind, value = classify_identifier(ident)
        urls: list[str] = []
        md5 = ""
        work: Work | None = None
        if kind == "md5":
            return Work(title="", source="md5"), [], value
        if kind == "arxiv":
            urls.append(f"https://arxiv.org/pdf/{value}")
            work = Work(arxiv=value, title=f"arXiv:{value}", source="arxiv")
            doi = f"10.48550/arxiv.{value.split('v')[0]}"
            found = self._safe(lambda: crossref_lookup(self.http, doi=doi))
            if found:
                found.arxiv = value
                work = found
            return work, urls, md5
        if kind == "url":
            landing = self._work_from_landing(value)
            if landing and landing.doi:
                work = self._safe(lambda: crossref_lookup(self.http, doi=landing.doi))
                # Publisher identity is independent evidence: an unrelated registry
                # result must not replace it or redirect acquisition to another work.
                if work and landing.title and title_similarity(landing.title, work.title) < 0.75:
                    landing.doi = ""
                    work = None
            if work is None:
                work = landing or Work(url=value, source="url")
            work.url = value
            urls.append(value)
            return work, urls, md5
        if kind == "doi":
            work = self._safe(lambda: crossref_lookup(self.http, doi=value))
            if work is None:
                work, oa = self._safe(lambda: openalex_lookup(self.http, doi=value)) or (None, [])
                urls.extend(oa)
            if work is None:
                work = Work(doi=value, source="doi")
            return work, urls, md5
        work = self._safe(lambda: crossref_lookup(self.http, title=value, author=author))
        if work is None:
            work, oa = self._safe(lambda: openalex_lookup(self.http, title=value)) or (None, [])
            urls.extend(oa)
        return work, urls, md5

    def _work_from_landing(self, url: str) -> Work | None:
        host = urllib.parse.urlparse(url).netloc.lower()
        if host in CHALLENGED_HOSTS:
            return None
        response = self._safe(lambda: self.http.get(url, timeout=40))
        if not response or response.status != 200 or response.is_challenge or response.is_pdf:
            return None

        class ArticleMeta(HTMLParser):
            def __init__(self):
                super().__init__()
                self.values: dict[str, list[str]] = {}

            def handle_starttag(self, tag, attrs):
                if tag.lower() != "meta":
                    return
                fields = dict(attrs)
                name = (fields.get("name") or "").lower()
                content = fields.get("content") or ""
                if name and content:
                    self.values.setdefault(name, []).append(content)

        parser = ArticleMeta()
        parser.feed(response.text[:200000])
        metadata = parser.values
        doi = ""
        # Do not search arbitrary DOI strings: citation_reference and page-body
        # bibliography links identify cited works, not this article.
        for name in ("citation_doi", "dc.identifier", "dc.identifier.doi"):
            for value in metadata.get(name, []):
                doi = normalize_doi(value)
                if doi:
                    break
            if doi:
                break
        return Work(
            doi=doi,
            title=(metadata.get("citation_title") or [""])[0],
            authors=metadata.get("citation_author", []),
            year=(metadata.get("citation_date") or metadata.get("citation_publication_date") or [""])[0][:4],
            container=(metadata.get("citation_journal_title") or [""])[0],
            url=url,
            source="url",
        )

    def _safe(self, fn):
        """FN's result, or None when it raised; the failure is remembered for the final status."""
        try:
            return fn()
        except (OSError, TransientResponse, ValueError) as exc:
            # curl_cffi's errors are OSErrors (connection, TLS, timeout); a ValueError
            # is a reply that was not the JSON the service promised.
            self._transient.append(str(exc)[:120] if isinstance(exc, TransientResponse) else type(exc).__name__)
            self.log(f"route error: {type(exc).__name__}")
            return None
        except Exception as exc:  # noqa: BLE001 - one failing route must not stop the others
            self._bugs.append(type(exc).__name__)
            self.log(f"route error: {type(exc).__name__}")
            return None

    # -- routes -------------------------------------------------------------

    def fetch(self, ident: str, *, author: str = "", name: str = "", md5: str = "") -> Outcome:
        self._reset_run()
        outcome = self._fetch(ident, author=author, name=name, md5=md5)
        if self.ledger is not None:
            outcome.quota = self.ledger.summary()
        elif self._annas_info is not None:
            outcome.quota = {"annas_downloads_left": quota_remaining(self._annas_info),
                             "annas_downloads_per_day": self._annas_info.get("downloads_per_day")}
        return outcome

    def _fetch(self, ident: str, *, author: str, name: str, md5: str) -> Outcome:
        work, urls, found_md5 = self.resolve_work(ident, author=author)
        md5 = md5 or found_md5
        outcome = Outcome("unavailable", work)
        self.log(f"work: {work.title[:80] if work and work.title else ident}")
        if work and work.doi:
            for url in self._safe(lambda: unpaywall_urls(self.http, work.doi)) or []:
                if url not in urls:
                    urls.append(url)
            _oa_work, oa_urls = self._safe(lambda: openalex_lookup(self.http, doi=work.doi)) or (None, [])
            for url in oa_urls:
                if url not in urls:
                    urls.append(url)
        if work and work.arxiv and f"https://arxiv.org/pdf/{work.arxiv}" not in urls:
            urls.insert(0, f"https://arxiv.org/pdf/{work.arxiv}")
        challenged: list[tuple[str, str]] = []
        for url in urls:
            host = urllib.parse.urlparse(url).netloc.lower()
            if host in CHALLENGED_HOSTS:
                if "/archive/" in url or url.endswith(".pdf"):
                    challenged.append((url, "pdf"))
                    outcome.attempts.append(Attempt("open-access", _redact(url), "challenged host; deferred to browser"))
                continue
            result = self._try_direct(url, work, name)
            outcome.attempts.append(Attempt("open-access", _redact(url), result))
            if result.startswith("ok:"):
                return self._finish(outcome, result[3:], "open-access", work)
            if result == "challenge":
                challenged.append((url, "pdf"))
        if not self.skip_annas:
            annas = self._try_annas(work, md5, name, outcome, challenged)
            if annas:
                return annas
        if challenged:
            outcome.browser_job = make_browser_job(work or Work(title=ident), challenged, self.job_dir,
                                                   self.downloads_dir)
        return self._settle(outcome)

    def _settle(self, outcome: Outcome) -> Outcome:
        """The status of a run that staged nothing, most actionable first."""
        if self._bugs:
            outcome.status = "error"
            outcome.message = (f"paper-fetch itself failed in a route ({', '.join(sorted(set(self._bugs)))}); "
                               "fix the tool before trusting this result.")
        elif self._quota:
            outcome.status = "quota"
            outcome.reason = self._quota.reason
            outcome.message = self._quota.message + (
                ". The attached browser job fetches the slow partner copy instead, which spends no fast "
                "download; run it, then `paper-fetch collect`." if outcome.browser_job else ".")
        elif outcome.browser_job:
            outcome.status = "needs-browser"
            outcome.message = ("Challenged hosts hold the only remaining copies; run the browser job "
                               "then `paper-fetch collect`.")
        elif self._transient:
            outcome.status = "transient"
            outcome.message = ("A route did not answer (" + "; ".join(dict.fromkeys(self._transient)) +
                               "); retry later before treating the work as unavailable.")
        else:
            outcome.status = "unavailable"
            outcome.message = "Every route answered and none produced the work; see attempts."
        return outcome

    def _try_direct(self, url: str, work: Work | None, name: str) -> str:
        response = self._safe(lambda: self.http.get(url, timeout=90))
        if response is None:
            return "error"
        if response.is_challenge:
            return "challenge"
        if response.status != 200:
            if is_transient_status(response.status):
                self._transient.append(f"{urllib.parse.urlparse(url).netloc} HTTP {response.status}")
            return f"http-{response.status}"
        if not response.is_pdf:
            pdf_url = self._pdf_link_from_html(response.text, response.url)
            if not pdf_url:
                return "not-pdf"
            response = self._safe(lambda: self.http.get(pdf_url, timeout=90))
            if response is None or response.status != 200 or not response.is_pdf:
                return "challenge" if response is not None and response.is_challenge else "linked-not-pdf"
        staged = self._stage(response.content, work, name)
        verification = verify_pdf(staged, work)
        if verification.verdict == "mismatch":
            staged.unlink(missing_ok=True)
            return f"mismatch(title={verification.title_match})"
        return f"ok:{staged}"

    @staticmethod
    def _pdf_link_from_html(page: str, base: str) -> str:
        for pattern in (r'name="citation_pdf_url"\s+content="([^"]+)"',
                        r'<a[^>]+href="([^"]+\.pdf(?:\?[^"]*)?)"[^>]*>',
                        r'<meta[^>]+content="([^"]+\.pdf[^"]*)"'):
            match = re.search(pattern, page[:400000], re.I)
            if match:
                return urllib.parse.urljoin(base, html.unescape(match.group(1)))
        return ""

    def _stage(self, content: bytes, work: Work | None, name: str) -> Path:
        self.out_dir.mkdir(parents=True, exist_ok=True)
        stem = re.sub(r"[^A-Za-z0-9_-]", "", name) if name else (work.slug() if work else "paper")
        target = self.out_dir / f"{stem}.pdf"
        counter = 1
        while target.exists():
            counter += 1
            target = self.out_dir / f"{stem}-{counter}.pdf"
        target.write_bytes(content)
        return target

    def _finish(self, outcome: Outcome, path: str, route: str, work: Work | None) -> Outcome:
        outcome.status = "ok"
        outcome.file = path
        outcome.route = route
        outcome.verification = verify_pdf(Path(path), work)
        return outcome

    def hosts(self) -> list[str]:
        if self._hosts is None:
            self._hosts = resolve_annas_hosts(self.http, self.annas_override)
        return self._hosts

    def _try_annas(self, work: Work | None, md5: str, name: str, outcome: Outcome,
                   challenged: list[tuple[str, str]]) -> Outcome | None:
        doi = work.doi if work else ""
        md5s = [md5] if md5 else []
        if doi and not md5s:
            md5s = self._safe(lambda: libgen_md5s(self.http, doi)) or []
            outcome.attempts.append(Attempt("libgen-json", doi, f"{len(md5s)} md5" if md5s else "no record"))
        hosts = self.hosts()
        if not md5s and doi:
            for host in hosts:
                url = f"https://{host}/scidb/{doi}"
                response = self._safe(lambda: self.http.get(url, timeout=45))
                if response is None:
                    outcome.attempts.append(Attempt("scidb-html", host, "error"))
                    continue
                if response.is_challenge or response.status in (403, 429, 503):
                    outcome.attempts.append(Attempt("scidb-html", host, f"challenge (HTTP {response.status})"))
                    challenged.append((url, "scidb"))
                    break  # one browser job for one mirror is enough
                md5s = scidb_md5s_from_html(response.text, doi)
                outcome.attempts.append(Attempt("scidb-html", host, f"{len(md5s)} md5" if md5s else "no matching card"))
                if md5s:
                    break
        if not md5s:
            return None
        for candidate in md5s[:3]:
            response = self._safe(lambda: libgen_download(self.http, candidate))
            if response is None:
                outcome.attempts.append(Attempt("libgen-download", f"md5 {candidate[:8]}…", "no PDF"))
                continue
            staged = self._stage(response.content, work, name)
            if verify_pdf(staged, work).verdict == "mismatch":
                staged.unlink(missing_ok=True)
                outcome.attempts.append(Attempt("libgen-download", f"md5 {candidate[:8]}…", "a different work"))
                continue
            outcome.attempts.append(Attempt("libgen-download", f"md5 {candidate[:8]}…", "ok"))
            return self._finish(outcome, str(staged), "libgen-download", work)
        try:
            key = self.annas_key()
        except AnnasKeyUnavailable as exc:
            outcome.attempts.append(Attempt("annas-fast-download", "-", "member key read failed"))
            self._transient.append(f"1Password read of the Anna's Archive key failed ({exc}); "
                                   f"retry later. md5 known: {md5s[0]}")
            return None
        if not key:
            outcome.attempts.append(Attempt("annas-fast-download", "-", "no member key available"))
            return self._blocked(outcome, "no-key", (
                "No Anna's Archive member key is available (ANNAS_SECRET_KEY is unset and the 1Password "
                f"read failed); fix the key, then rerun. md5 known: {md5s[0]}."))
        for candidate in md5s[:3]:
            challenged_hosts = 0
            for host in hosts:
                result = self._fast_download(host, candidate, key)
                if result is None:
                    outcome.attempts.append(Attempt("annas-fast-download", host, "error"))
                    continue
                if result.status == "budget":
                    outcome.attempts.append(Attempt("annas-fast-download", "-", f"quota: {result.detail}"))
                    # The slow partner copy spends no fast download; offer it through the browser.
                    challenged.append((f"https://{host}/md5/{candidate}", "md5"))
                    return None
                if result.status == "challenge":
                    outcome.attempts.append(Attempt("annas-fast-download", host, result.detail))
                    challenged_hosts += 1
                    continue
                if result.status == "ok":
                    response = self._safe(lambda: self.http.get(result.url, timeout=180))
                    # The first partner mirror sometimes 404s a file another mirror
                    # still serves; the API hands out a different mirror per domain_index.
                    for domain_index in (1, 2, 3):
                        if response is not None and response.is_pdf:
                            break
                        # Another mirror for an md5 just issued spends no further download.
                        alt = self._safe(lambda: annas_fast_download(self.http, host, candidate, key,
                                                                     domain_index=domain_index))
                        if alt is None or alt.status != "ok":
                            break
                        response = self._safe(lambda: self.http.get(alt.url, timeout=180))
                    if response is None or not response.is_pdf:
                        outcome.attempts.append(Attempt("annas-fast-download", host,
                                                        "download url did not return a PDF on any mirror"))
                        continue
                    staged = self._stage(response.content, work, name)
                    verification = verify_pdf(staged, work)
                    if verification.verdict == "mismatch":
                        staged.unlink(missing_ok=True)
                        outcome.attempts.append(Attempt("annas-fast-download", host,
                                                        f"md5 {candidate[:8]}… is a different work"))
                        break
                    outcome.attempts.append(Attempt("annas-fast-download", host, "ok"))
                    return self._finish(outcome, str(staged), "annas-fast-download", work)
                outcome.attempts.append(Attempt("annas-fast-download", host, f"{result.status}: {result.detail}"))
                if result.status == "quota":
                    # Slow partner downloads are unlimited and do not need the API,
                    # but their pages sit behind the bot challenge: hand the md5
                    # page to the browser job, as a fallback to retrying later.
                    challenged.append((f"https://{host}/md5/{candidate}", "md5"))
                    self._quota = Refusal("annas-quota", (
                        f"Anna's Archive answered '{result.detail}': the account's fast downloads for the "
                        f"last {ANNAS_WINDOW_HOURS} hours are spent; retry later (md5 known: {candidate})"))
                    return None
                if result.status == "not-member":
                    return self._blocked(outcome, "not-member", (
                        "Anna's Archive answered 'Not a member': the membership behind the configured member "
                        f"key has lapsed. Renew it, then rerun. md5 known: {candidate}."))
                if result.status == "invalid-key":
                    if self.key_reader is annas_secret_key:
                        forget_annas_key()
                    return self._blocked(outcome, "invalid-key", (
                        f"Anna's Archive rejected the configured member key ({result.detail}); replace it, "
                        f"then rerun. md5 known: {candidate}."))
                if result.status == "error":
                    self._transient.append(f"Anna's fast download: {result.detail}")
                break  # other mirrors share the same account state
            if hosts and challenged_hosts == len(hosts):
                # Every mirror put the API behind its bot challenge: a browser can still
                # reach the md5 page and its slow partner copy.
                challenged.append((f"https://{hosts[0]}/md5/{candidate}", "md5"))
        return None

    def _blocked(self, outcome: Outcome, reason: str, message: str) -> Outcome:
        outcome.status, outcome.reason, outcome.message = "blocked", reason, message
        return outcome

    def _fast_download(self, host: str, md5: str, key: str) -> FastDownload | None:
        """One fast-download request, within the shared ledger's allowance when there is one.

        Returns FastDownload("budget") without asking Anna's when the ledger refuses,
        and None when the request itself failed (recorded by _safe)."""
        slot = ""
        if self.ledger is not None:
            slot, refusal = self.ledger.reserve(md5)
            if refusal:
                self._quota = refusal
                return FastDownload("budget", detail=refusal.message)
        result = self._safe(lambda: annas_fast_download(self.http, host, md5, key))
        if result is not None and result.quota is not None:
            self._annas_info = result.quota
        if self.ledger is not None:
            if result is None or result.status != "ok":
                self.ledger.release(slot)  # no download URL issued, so nothing was spent
            if result is not None:
                self.ledger.observe(result.quota, exhausted=result.status == "quota")
        return result
