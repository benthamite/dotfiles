"""`paper-fetch browse`: run pending browser jobs in paper-fetch's own headless Chromium.

Never Pablo's Chrome. The browser is Playwright's full Chromium build in
new-headless mode, with its own persistent profile under
``~/.local/state/paper-fetch/browser/profile``, a normal Chrome user agent and
``--disable-blink-features=AutomationControlled``. A 28 Nov 2026 spike found
this clears DDoS-Guard (Anna's Archive) and Cloudflare (PhilPapers,
PhilArchive); Playwright's headless shell, and new-headless with its
"HeadlessChrome" user agent, met DDoS-Guard's manual-check CAPTCHA instead.
Clearance cookies persist in the profile across runs.

A visible CAPTCHA (DDoS-Guard's manual check, hCaptcha, a Turnstile or
reCAPTCHA widget) is never solved: the item becomes ``needs-person``. One
browser runs at a time (a persistent profile cannot be opened twice), under an
flock beside the profile. No step spends an Anna's fast download: Anna's items
use the free slow partner downloads or SciDB's embedded copy.

Per item kind:
- ``md5`` (an Anna's /md5/ page): open the page top-level, then each slow
  partner link in turn; wait out its countdown (12-71 s seen) and navigate to
  its "Download now" link, which starts the download. (The link opens a popup,
  ``target=_blank``, which is why clicking it produced no download event on the
  page.) The partner filename embeds the md5, and the file must hash to it.
- ``scidb`` (an Anna's /scidb/DOI page): fetch the PDF the record page embeds
  (its viewer's file, an IPFS gateway or partner URL); failing that, follow the
  record's md5 link as above.
- ``pdf`` on any other origin (PhilPapers, PhilArchive, a publisher): navigate to
  the URL top-level, which clears the origin's challenge, and take the PDF the
  navigation returns; failing that, fetch the URL from inside the cleared
  origin. A landing page with no PDF counts as no copy.

The decision logic (page classification, item and job statuses) is plain
functions so it can be tested without a browser; Playwright is imported only
when a browser is launched or the preflight runs.
"""

from __future__ import annotations

import base64
import contextlib
import fcntl
import json
import os
import re
import shutil
import time
import urllib.parse
from pathlib import Path
from typing import Any, Callable, Iterator

import paper_fetch as pf

USER_AGENT_TEMPLATE = ("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 "
                       "(KHTML, like Gecko) Chrome/{major}.0.0.0 Safari/537.36")
LAUNCH_ARGS = ["--disable-blink-features=AutomationControlled"]
CHANNEL = "chromium"  # the full build in new-headless mode; never the headless shell
CLEAR_SECONDS = 60
# Cloudflare's "Just a moment" page carries Turnstile markup while it solves itself:
# only a CAPTCHA still showing after this long is one a person must pass.
CAPTCHA_GRACE_SECONDS = 25
COUNTDOWN_SECONDS = 150
DOWNLOAD_SECONDS = 300
PDF_WAIT_SECONDS = 30
PACE_SECONDS = 6
SLOW_LINKS_TRIED = 3

# A bot challenge that clears by itself, and a CAPTCHA that only a person can pass.
CHALLENGE_RE = re.compile(r"ddos-guard|checking your browser|just a moment|ddg-|cf-chl|attention required", re.I)
CAPTCHA_RE = re.compile(r"hcaptcha|h-captcha|cf-turnstile|challenges\.cloudflare\.com/turnstile|g-recaptcha|"
                        r"are you a robot|confirm you are human|verify you are human|manual check", re.I)
CLEARANCE_COOKIES = re.compile(r"^(cf_clearance|__ddg\w*)$")

# Item results, and the job status each implies when no file was installed.
ITEM_NEEDS_PERSON = {"captcha"}
ITEM_TRANSIENT = {"stuck-challenge", "nav-error", "no-download", "error", "countdown-timeout",
                  "embedded-unreachable"}
# Only Anna's fast download serves this md5 (its page lists no slow partner link):
# the browser cannot fetch it, but `get --md5` can once the allowance permits.
ITEM_FAST_ONLY = {"no-slow-link"}
ITEM_ABSENT = {"no-record", "no-file", "no-pdf", "mismatch", "not-ready"}


def browser_dir() -> Path:
    return pf.state_dir() / "browser"


def profile_dir() -> Path:
    return browser_dir() / "profile"


def downloads_root() -> Path:
    return browser_dir() / "downloads"


# ---------------------------------------------------------------------------
# Decisions (no browser)
# ---------------------------------------------------------------------------


def classify_page(title: str, body: str) -> str:
    """'captcha', 'challenge' or 'clear' for a page with TITLE and HTML BODY.

    A CAPTCHA widget counts only when it is the page: a script name on a long real page
    (Anna's record pages mention hCaptcha in their scripts) does not."""
    head = body[:60000]
    lowered_title = title.lower()
    if CAPTCHA_RE.search(head) and (CHALLENGE_RE.search(title + head[:5000]) or len(head) < 30000
                                    or "robot" in head.lower() or "manual check" in head.lower()):
        return "captcha"
    if CHALLENGE_RE.search(lowered_title) or (len(head) < 20000 and CHALLENGE_RE.search(head)):
        return "challenge"
    return "clear"


def user_agent(browser_version: str) -> str:
    """A normal Chrome user agent naming the browser's real major version.

    The version must match the Sec-CH-UA client hints the browser sends: a UA naming
    Chrome 145 from Chromium 159 kept Cloudflare on its Turnstile page (28 Nov 2026)."""
    major = re.match(r"\d+", browser_version)
    if not major:
        raise ValueError(f"unrecognised browser version {browser_version!r}")
    return USER_AGENT_TEMPLATE.format(major=major.group(0))


def has_clearance(cookie_names: list[str]) -> bool:
    return any(CLEARANCE_COOKIES.match(name) for name in cookie_names)


def is_annas_origin(origin: str) -> bool:
    return bool(pf.ANNAS_HOST_RE.match(urllib.parse.urlparse(origin).netloc.lower()))


def countdown_link(links: list[dict]) -> str:
    """The partner URL behind a slow-download page's "Download now" link ('' until it appears)."""
    for link in links:
        if re.search(r"download now", link.get("text", ""), re.I) and link.get("href", "").startswith("http"):
            return link["href"]
    return ""


def embedded_pdf_url(page_url: str, sources: list[str]) -> str:
    """The PDF a SciDB record embeds: a viewer's ``file=`` parameter, or a direct PDF/IPFS URL."""
    for src in sources:
        if not src:
            continue
        absolute = urllib.parse.urljoin(page_url, src)
        query = urllib.parse.parse_qs(urllib.parse.urlparse(absolute).query)
        if query.get("file"):
            return urllib.parse.urljoin(page_url, query["file"][0])
        if "ipfs" in absolute.lower() or absolute.lower().split("?")[0].endswith(".pdf"):
            return absolute
    return ""


def job_status(items: list[dict], installed: bool) -> str:
    """The job's status from its item results: ok, needs-person, transient, quota or unavailable.

    Only a job whose every item answered without a copy is `unavailable`, so a
    caller may record a gap; a CAPTCHA anywhere makes it `needs-person`; a step
    that did not finish (a stuck challenge, a download that never arrived) makes
    it `transient`."""
    if installed:
        return "ok"
    results = {item.get("result", "error") for item in items}
    if results & ITEM_NEEDS_PERSON:
        return "needs-person"
    if results - ITEM_ABSENT - ITEM_FAST_ONLY:
        return "transient"
    if results & ITEM_FAST_ONLY:
        return "quota"
    return "unavailable"


def record_path(job_path: Path) -> Path:
    return job_path.with_name(job_path.stem + ".browse.json")


TERMINAL = {"ok", "unavailable"}


def pending_jobs(paths: list[Path], *, retry: bool = False) -> list[Path]:
    """Job files without a terminal browse record (ok or unavailable), newest first."""
    jobs = []
    for path in paths:
        if path.is_dir():
            jobs.extend(p for p in path.glob(f"{pf.DOWNLOAD_PREFIX}-*.json") if not p.name.endswith(".browse.json"))
        else:
            jobs.append(path)
    pending = []
    for path in sorted(set(jobs), key=lambda p: p.stat().st_mtime, reverse=True):
        record = record_path(path)
        if not retry and record.exists():
            try:
                if json.loads(record.read_text()).get("status") in TERMINAL:
                    continue
            except ValueError:
                pass
        pending.append(path)
    return pending


# ---------------------------------------------------------------------------
# Lock and preflight
# ---------------------------------------------------------------------------


class BrowserBusy(Exception):
    """Another paper-fetch browse holds the profile."""


@contextlib.contextmanager
def profile_lock(wait_seconds: float) -> Iterator[None]:
    browser_dir().mkdir(parents=True, exist_ok=True)
    with (browser_dir() / "lock").open("w") as handle:
        deadline = time.monotonic() + wait_seconds
        while True:
            try:
                fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
                break
            except BlockingIOError:
                if time.monotonic() >= deadline:
                    raise BrowserBusy("another paper-fetch browse is using the browser profile") from None
                time.sleep(5)
        try:
            yield
        finally:
            fcntl.flock(handle, fcntl.LOCK_UN)


def preflight() -> list[str]:
    """Problems that would stop `browse` from starting; [] when ready. No browser, network or credential."""
    problems = []
    try:
        from playwright.sync_api import sync_playwright
    except ImportError as exc:
        return [f"playwright is not importable in the paper-fetch runtime ({exc}); see docs/book-acquisition.md"]
    try:
        import greenlet  # noqa: F401 - playwright's sync API needs it at call time
        with sync_playwright() as playwright:
            executable = Path(playwright.chromium.executable_path)
        if not executable.exists():
            problems.append(f"Playwright's Chromium is not installed ({executable}); run `playwright install chromium`")
    except Exception as exc:  # noqa: BLE001 - any failure here means browse cannot start
        problems.append(f"Playwright driver failed to start ({type(exc).__name__}: {str(exc)[:160]})")
    base = browser_dir()
    existing = next((p for p in [base, *base.parents] if p.exists()), None)
    if existing is None or not os.access(existing, os.W_OK):
        problems.append(f"browser state directory is not writable: {base}")
    if not shutil.which("pdftotext"):
        problems.append("pdftotext is missing; collected files could not be verified")
    return problems


# ---------------------------------------------------------------------------
# The browser
# ---------------------------------------------------------------------------


class Browser:
    """One headless Chromium context on paper-fetch's own profile."""

    def __init__(self, playwright, profile: Path, log: Callable[[str], None]):
        profile.mkdir(parents=True, exist_ok=True)
        probe = playwright.chromium.launch(headless=True, channel=CHANNEL)
        version = probe.version
        probe.close()
        self.context = playwright.chromium.launch_persistent_context(
            str(profile), headless=True, channel=CHANNEL, user_agent=user_agent(version), args=LAUNCH_ARGS,
            accept_downloads=True)
        self.log = log
        self.downloads: list[Any] = []
        # Downloads from any page, popups included (Anna's "Download now" opens one).
        self.context.on("page", self._watch)
        for page in self.context.pages:
            self._watch(page)

    def _watch(self, page) -> None:
        page.on("download", lambda download: self.downloads.append(download))

    def close(self) -> None:
        self.context.close()

    def cookie_names(self, origin: str) -> list[str]:
        return [cookie["name"] for cookie in self.context.cookies(origin)]

    def state(self, page) -> tuple[str, str]:
        try:
            title, body = page.title(), page.content()
        except Exception:  # noqa: BLE001 - the page is navigating
            return "loading", ""
        return classify_page(title, body), title

    def open(self, page, url: str, ready: Callable[[Any], bool] | None = None,
             limit: float = CLEAR_SECONDS) -> str:
        """Navigate PAGE to URL and wait until it is clear (and READY), or a CAPTCHA, or LIMIT passes."""
        try:
            page.goto(url, wait_until="domcontentloaded", timeout=60000)
        except Exception as exc:  # noqa: BLE001
            if "Download is starting" in str(exc):
                return "download"
            if "net::ERR_ABORTED" not in str(exc):
                self.log(f"  navigation failed: {str(exc)[:120]}")
                return "nav-error"
        start, state = time.monotonic(), "loading"
        while time.monotonic() - start < limit:
            state, _title = self.state(page)
            if state == "captcha" and time.monotonic() - start >= CAPTCHA_GRACE_SECONDS:
                return "captcha"
            if state == "clear" and (ready is None or ready(page)):
                return "clear"
            pause(page, 1.5)
        # Clear but never READY (a landing page, not the expected one) differs from a challenge that never cleared.
        return "not-ready" if state == "clear" else "stuck-challenge"

    def wait_download(self, page, before: int, limit: float = DOWNLOAD_SECONDS):
        start = time.monotonic()
        while time.monotonic() - start < limit:
            if len(self.downloads) > before:
                return self.downloads[before]
            pause(page, 1)
        return None


def pause(page, seconds: float) -> None:
    """Wait while letting Playwright dispatch events; the sync API delivers none during time.sleep."""
    try:
        page.wait_for_timeout(seconds * 1000)
    except Exception:  # noqa: BLE001 - a closed page: nothing left to wait for
        time.sleep(seconds)


def _unfinished(state: str) -> str:
    """The item result for a page that did not become usable."""
    return state if state in ITEM_NEEDS_PERSON | ITEM_TRANSIENT else "error"


def _save_download(download, target_dir: Path) -> Path:
    name = re.sub(r"[/\x00]", "_", download.suggested_filename)[:240] or "download.pdf"
    target = target_dir / name
    download.save_as(str(target))
    return target


def run_md5(browser: Browser, page, origin: str, md5: str, target_dir: Path) -> dict:
    state = browser.open(page, f"{origin}/md5/{md5}", ready=lambda p: "anna" in p.title().lower())
    if state != "clear":
        return {"result": _unfinished(state), "md5": md5}
    if re.search(r"\b404\b|not found", page.title(), re.I):
        return {"result": "no-record", "md5": md5}
    slow = page.eval_on_selector_all('a[href*="/slow_download/"]', "els => els.map(e => e.getAttribute('href'))")
    if not slow:
        return {"result": "no-slow-link", "md5": md5}
    last = "no-download"
    for href in list(dict.fromkeys(slow))[:SLOW_LINKS_TRIED]:
        pause(page, 2)
        state = browser.open(page, urllib.parse.urljoin(origin, href), limit=CLEAR_SECONDS)
        if state == "captcha":
            return {"result": "captcha", "md5": md5}
        if state != "clear":
            last = state
            continue
        partner, start = "", time.monotonic()
        while time.monotonic() - start < COUNTDOWN_SECONDS and not partner:
            links = page.eval_on_selector_all("a[href]", "els => els.map(e => ({href: e.href, text: e.textContent}))")
            partner = countdown_link(links)
            if not partner:
                if browser.state(page)[0] == "captcha":
                    return {"result": "captcha", "md5": md5}
                pause(page, 2)
        if not partner:
            last = "countdown-timeout"
            browser.log(f"  slow link {href.rsplit('/', 2)[-2:]}: no download link after {COUNTDOWN_SECONDS}s")
            continue
        browser.log(f"  slow link {href.rsplit('/', 2)[-2:]}: partner {urllib.parse.urlparse(partner).netloc} "
                    f"after {time.monotonic() - start:.0f}s")
        before = len(browser.downloads)
        started = False
        try:
            page.goto(partner, timeout=DOWNLOAD_SECONDS * 1000)
        except Exception as exc:  # noqa: BLE001 - "Download is starting" is the expected answer
            started = "Download is starting" in str(exc)
        if not started and browser.state(page)[0] == "captcha":
            return {"result": "captcha", "md5": md5}
        # A partner that answered with a page instead of a file gets a short wait, then the next link.
        download = browser.wait_download(page, before, limit=DOWNLOAD_SECONDS if started else 30)
        if download is None:
            last = "no-download"
            browser.log(f"  partner gave no download ({'started' if started else 'answered with a page'})")
            continue
        try:
            path = _save_download(download, target_dir)
        except Exception as exc:  # noqa: BLE001 - the partner dropped the transfer
            browser.log(f"  partner download failed: {str(exc)[:120]}")
            last = "no-download"
            continue
        return {"result": "saved", "md5": md5, "file": str(path)}
    return {"result": last, "md5": md5}


def fetch_bytes(browser: Browser, url: str, referer: str = "") -> bytes | None:
    """URL's body through the browser context's network stack (shares its cookies)."""
    try:
        response = browser.context.request.get(url, headers={"Referer": referer} if referer else None,
                                               timeout=180000)
    except Exception as exc:  # noqa: BLE001
        browser.log(f"  fetch failed: {str(exc)[:120]}")
        return None
    body = response.body() if response.ok else b""
    return body if body[:5] == b"%PDF-" else None


def run_scidb(browser: Browser, page, origin: str, item: dict, target: Path) -> dict:
    state = browser.open(page, item["url"], ready=lambda p: "anna" in p.title().lower())
    if state != "clear":
        return {"result": _unfinished(state)}
    if "/scidb" not in page.url:
        return {"result": "no-record"}
    sources = page.eval_on_selector_all("iframe[src], embed[src], object[data], a[href*='ipfs']",
                                        "els => els.map(e => e.getAttribute('src') || e.getAttribute('data') || "
                                        "e.getAttribute('href'))")
    md5_link = page.eval_on_selector_all('a[href^="/md5/"]', "els => els.map(e => e.getAttribute('href'))")
    md5 = (re.search(r"/md5/([0-9a-f]{32})", md5_link[0]) or [None, ""])[1] if md5_link else ""
    embedded = embedded_pdf_url(page.url, sources)
    if embedded:
        for attempt in range(2):
            body = fetch_bytes(browser, embedded, referer=page.url)
            if body:
                target.write_bytes(body)
                return {"result": "saved", "file": str(target), "md5": md5, "via": "embedded"}
            if attempt == 0:
                pause(page, 10)
        browser.log("  embedded SciDB copy did not return a PDF")
    if md5:
        result = run_md5(browser, page, origin, md5, target.parent)
        if embedded and result.get("result") in ITEM_ABSENT | ITEM_FAST_ONLY:
            # The record has a copy (an IPFS gateway timed out, as on 28 Nov 2026): retry later, not a gap.
            return {**result, "result": "embedded-unreachable", "via": "embedded"}
        return {**result, "via": "md5"}
    return {"result": "embedded-unreachable" if embedded else "no-file"}


PAGE_FETCH = """async (url) => {
  const r = await fetch(url, {credentials: 'include'});
  const buf = new Uint8Array(await r.arrayBuffer());
  if (r.status !== 200 || String.fromCharCode(...buf.slice(0, 5)) !== '%PDF-') return {status: r.status, pdf: false};
  let s = '';
  for (let i = 0; i < buf.length; i += 0x8000) s += String.fromCharCode.apply(null, buf.subarray(i, i + 0x8000));
  return {status: r.status, pdf: true, b64: btoa(s)};
}"""


def run_pdf(browser: Browser, page, origin: str, item: dict, target: Path) -> dict:
    """A PDF URL on a challenged origin: navigate to it top-level, then fetch it in the cleared origin."""
    captured: dict[str, bytes] = {}

    def on_response(response) -> None:
        try:
            if (response.status == 200 and "body" not in captured
                    and "pdf" in (response.headers.get("content-type") or "").lower()):
                captured["body"] = response.body()
        except Exception:  # noqa: BLE001 - a response that went away
            pass

    page.on("response", on_response)
    before = len(browser.downloads)
    state = browser.open(page, item["url"], ready=lambda p: "body" in captured or len(browser.downloads) > before,
                         limit=PDF_WAIT_SECONDS)
    if state == "captcha":
        return {"result": "captcha"}
    if state == "not-ready":
        state = "clear"  # a cleared page that is not a PDF: look inside it below
    download = browser.wait_download(page, before, limit=5) if state in ("download", "clear") else None
    if download is not None:
        try:
            saved = _save_download(download, target.parent)
            saved.rename(target)
            return {"result": "saved", "file": str(target), "via": "navigation-download"}
        except Exception:  # noqa: BLE001
            pass
    body = captured.get("body", b"")
    if body[:5] == b"%PDF-":
        target.write_bytes(body)
        return {"result": "saved", "file": str(target), "via": "navigation"}
    if state not in ("clear", "download"):
        return {"result": _unfinished(state)}
    landed = "{0.scheme}://{0.netloc}".format(urllib.parse.urlparse(page.url))
    try:
        answer = page.evaluate(PAGE_FETCH, item["url"]) if landed == origin else None
    except Exception as exc:  # noqa: BLE001
        browser.log(f"  in-page fetch failed: {str(exc)[:120]}")
        answer = None
    if answer and answer.get("pdf"):
        target.write_bytes(base64.b64decode(answer["b64"]))
        return {"result": "saved", "file": str(target), "via": "page-fetch"}
    pdf_link = pf.Fetcher._pdf_link_from_html(page.content(), page.url)
    if pdf_link and pdf_link != item["url"]:
        body = fetch_bytes(browser, pdf_link, referer=page.url)
        if body:
            target.write_bytes(body)
            return {"result": "saved", "file": str(target), "via": "landing-pdf-link"}
    status = (answer or {}).get("status")
    if status and (status >= 500 or status == 429):
        return {"result": "error", "status": status}
    return {"result": "no-pdf", "landed": pf._redact(page.url), **({"status": status} if status else {})}


def run_job(browser: Browser, job: pf.BrowserJob, out_dir: Path, *, name: str = "",
            downloads: Path | None = None) -> dict:
    """Run every item of JOB in BROWSER, then verify and install its file. Returns the browse record."""
    target_dir = downloads or downloads_root() / job.token
    target_dir.mkdir(parents=True, exist_ok=True)
    items: list[dict] = []
    resolved: list[str] = []
    collected: dict = {"status": "no-downloads", "file": "", "results": []}
    for group in job.origins:
        origin = group["origin"]
        for item in group["items"]:
            target = target_dir / item["name"]
            page = browser.context.new_page()
            try:
                if item["kind"] == "md5" and is_annas_origin(origin):
                    md5 = pf.job_item_md5(item)
                    result = run_md5(browser, page, origin, md5, target_dir) if md5 else {"result": "no-record"}
                elif item["kind"] == "scidb" and is_annas_origin(origin):
                    result = run_scidb(browser, page, origin, item, target)
                else:
                    result = run_pdf(browser, page, origin, item, target)
            except Exception as exc:  # noqa: BLE001 - one broken item must not stop the job
                result = {"result": "error", "error": f"{type(exc).__name__}: {str(exc)[:160]}"}
            finally:
                with contextlib.suppress(Exception):
                    page.close()
            if result.get("md5"):
                resolved.append(result["md5"])
            entry = {"i": item["i"], "kind": item["kind"], "url": pf._redact(item["url"]), **result}
            items.append(entry)
            if result.get("result") == "saved":
                collected = pf.collect_browser_downloads(job, out_dir, name, downloads=target_dir,
                                                         resolved_md5s=resolved)
                if collected["status"] == "ok":
                    browser.log(f"  item {item['i']} {item['kind']} {entry['url']}: saved and verified")
                    return _record(job, items, collected)
                entry["result"] = "mismatch"
                entry["verification"] = next((r.get("verification") for r in collected["results"]
                                              if r.get("downloaded") == result.get("file")), None)
            browser.log(f"  item {item['i']} {item['kind']} {entry['url']}: {entry['result']}")
            time.sleep(PACE_SECONDS)
    return _record(job, items, collected)


def _record(job: pf.BrowserJob, items: list[dict], collected: dict) -> dict:
    installed = collected["status"] == "ok"
    status = job_status(items, installed)
    return {"status": status, "job": job.path, "token": job.token, "file": collected.get("file", ""),
            "at": time.strftime("%Y-%m-%dT%H:%M:%S%z"), "items": items, "collect": collected,
            "work": {k: job.work.get(k) for k in ("doi", "title", "year")}}


def run_search(browser: Browser, host: str, query: str, out_dir: Path) -> dict:
    """Save Anna's search page for QUERY (the server HTML) for `book-candidates --annas-search-html`."""
    page = browser.context.new_page()
    try:
        state = browser.open(page, pf.annas_search_url(host, query),
                             ready=lambda p: re.search(r"search - anna.s archive$", p.title(), re.I) is not None)
        if state != "clear":
            return {"status": "needs-person" if state == "captcha" else "transient", "result": state}
        body = page.evaluate("async () => (await fetch(location.href, {credentials: 'include'})).text()")
    finally:
        with contextlib.suppress(Exception):
            page.close()
    out_dir.mkdir(parents=True, exist_ok=True)
    target = out_dir / pf.annas_search_save_name(query)
    target.write_text(body)
    try:
        results = len(pf.parse_annas_book_results(body))
    except pf.PaperFetchError as exc:
        # The tab showed the search, but the page fetched again is neither a
        # result list nor "no files found" (an error or rate-limit page, a
        # changed layout). That is this search's outcome, not a browser that
        # cannot run: report it and keep the page for whoever looks into it.
        return {"status": "transient", "result": "unrecognized-page", "page": str(target),
                "message": str(exc)}
    return {"status": "ok", "file": str(target), "rerun_with": f"--annas-search-html {target}",
            "results": results, "incomplete": pf.annas_page_incomplete(body)}


@contextlib.contextmanager
def browser_session(log: Callable[[str], None], lock_wait: float) -> Iterator[Browser]:
    from playwright.sync_api import sync_playwright

    with profile_lock(lock_wait), sync_playwright() as playwright:
        browser = Browser(playwright, profile_dir(), log)
        try:
            yield browser
        finally:
            browser.close()


def browse(job_paths: list[Path], out_dir: Path, *, log: Callable[[str], None], limit: int = 0,
           retry: bool = False, lock_wait: float = 0, searches: list[str] = (), annas_host: str = "",
           name: str = "") -> dict:
    """Run pending jobs (and Anna's searches) in one browser session; write each job's record beside it."""
    pending = pending_jobs(job_paths, retry=retry) if job_paths else []
    if limit:
        pending = pending[:limit]
    # The run itself is ok when it ran; each job carries its own status.
    report: dict[str, Any] = {"status": "ok", "jobs": [], "searches": []}
    if not pending and not searches:
        return report
    with browser_session(log, lock_wait) as browser:
        host = annas_host or "annas-archive.pk"
        for query in searches:
            log(f"search {query!r}")
            report["searches"].append({"query": query, **run_search(browser, host, query, out_dir)})
            time.sleep(PACE_SECONDS)
        for path in pending:
            job = pf.load_browser_job(path)
            log(f"job {path.name}: {(job.work.get('title') or job.work.get('doi') or '')[:70]}")
            record = run_job(browser, job, out_dir, name=name if len(pending) == 1 else "")
            record_path(path).write_text(json.dumps(record, indent=1))
            report["jobs"].append(record)
            log(f"  -> {record['status']}" + (f" {record['file']}" if record["file"] else ""))
            time.sleep(PACE_SECONDS)
    entries = report["jobs"] + report["searches"]
    report["counts"] = {status: sum(1 for e in entries if e["status"] == status)
                        for status in sorted({e["status"] for e in entries})}
    return report
