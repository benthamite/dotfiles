"""Regression tests for lib/python/paper_fetch.py (no network)."""

from __future__ import annotations

import importlib.util
import hashlib
import json
import os
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
LIB = ROOT / "lib" / "python" / "paper_fetch.py"
CLI = LIB.with_name("paper_fetch_cli.py")
_SPEC = importlib.util.spec_from_file_location("paper_fetch", LIB)
pf = importlib.util.module_from_spec(_SPEC)
sys.modules["paper_fetch"] = pf
_SPEC.loader.exec_module(pf)
_ZSPEC = importlib.util.spec_from_file_location("paper_fetch_zlib", LIB.with_name("paper_fetch_zlib.py"))
zlib = importlib.util.module_from_spec(_ZSPEC)
sys.modules["paper_fetch_zlib"] = zlib
_ZSPEC.loader.exec_module(zlib)

MD5_A = "a" * 32
MD5_B = "b" * 32
MD5_C = "c" * 32
MD5_D = "d" * 32
MD5_E = "e" * 32
DUMP_NAME = "annas_archive_meta__aacid__zlib3_records__20240809T171652Z--20260706T193143Z.jsonl.seekable.zst"


def zlib_book(zid, md5, title, author, *, extension="pdf", isbns=(), year="1990", **extra):
    """A crawled zlib3 record as the dump stores it."""
    return {"zlibrary_id": zid, "date_added": "2022-08-24", "date_modified": "2023-04-05", "extension": extension,
            "filesize_reported": 1234567, "md5_reported": md5, "title": title, "author": author,
            "publisher": "Publisher", "language": "english", "series": "", "volume": "", "edition": "",
            "year": year, "pages": "300", "description": "Long blurb that the index must not keep.",
            "cover_path": "/covers/x.jpg", "isbns": list(isbns), "category_id": "", **extra}


def annabookinfo(zid, md5, *, deleted="", storage="userbooks", identifier=None, **fields):
    response = {"id": str(zid), "title": fields.get("title", ""), "author": fields.get("author", ""),
                "volume": "", "year": fields.get("year", ""), "edition": "", "publisher": "", "identifier": identifier,
                "language": "", "pages": "0", "cover": "", "storage": storage, "deleted_comment": deleted,
                "filesize": "1234567", "extension": fields.get("extension", "pdf"), "ipfs_cid": None,
                "ipfs_cid_blake2b": None, "md5": md5, "description": "", "downloadUrl": f"https://z-library.se/dl/{zid}/x"}
    return {"zlibrary_id": zid, "annabookinfo": {"errors": [], "response": response}}


def write_dump(directory, records, name=DUMP_NAME):
    """A zstd-compressed zlib3_records dump of METADATA records, in AAC (time) order."""
    lines = "".join(json.dumps({"aacid": f"aacid__zlib3_records__20240809T171652Z__{m['zlibrary_id']}__{i}",
                                "metadata": m}, ensure_ascii=True) + "\n" for i, m in enumerate(records))
    path = Path(directory) / name
    subprocess.run(["zstd", "-q", "-f", "-o", str(path)], input=lines.encode(), check=True)
    return path


_FIXTURE_DIR = tempfile.TemporaryDirectory()


def setUpModule():
    # Discovery searches the Z-Library index by default; point it at a fixture
    # holding one unrelated book so no test reads the real index.
    dump = write_dump(_FIXTURE_DIR.name, [zlib_book(1, MD5_E, "Unrelated Fixture Volume", "Nobody, A.")])
    index = Path(_FIXTURE_DIR.name) / "index.sqlite"
    zlib.build_index(dump, index)
    os.environ[pf.ZLIB_INDEX_ENV] = str(index)


def tearDownModule():
    os.environ.pop(pf.ZLIB_INDEX_ENV, None)
    _FIXTURE_DIR.cleanup()


class HttpTrustTests(unittest.TestCase):
    def test_default_uses_the_pinned_ca_bundle_with_verification_enabled(self):
        with mock.patch.object(pf, "_requests") as requests, \
             mock.patch.object(pf, "_certifi") as certifi, \
             mock.patch.dict(os.environ, {}, clear=True):
            certifi.where.return_value = "/runtime/certifi/cacert.pem"
            pf.Http()
        requests.Session.assert_called_once_with(
            impersonate="chrome", verify="/runtime/certifi/cacert.pem")

    def test_explicit_ca_overrides_keep_the_existing_precedence(self):
        cases = [
            ({"SSL_CERT_FILE": "/custom/ssl.pem"}, "/custom/ssl.pem"),
            ({"SSL_CERT_FILE": "/custom/ssl.pem", "CURL_CA_BUNDLE": "/custom/curl.pem"},
             "/custom/curl.pem"),
            ({"SSL_CERT_FILE": "/custom/ssl.pem", "CURL_CA_BUNDLE": "/custom/curl.pem",
              "REQUESTS_CA_BUNDLE": "/custom/requests.pem"}, "/custom/requests.pem"),
        ]
        for environment, expected in cases:
            with self.subTest(environment=environment), \
                 mock.patch.object(pf, "_requests") as requests, \
                 mock.patch.object(pf, "_certifi") as certifi, \
                 mock.patch.dict(os.environ, environment, clear=True):
                pf.Http()
                requests.Session.assert_called_once_with(impersonate="chrome", verify=expected)
                certifi.where.assert_not_called()


    def test_resolver_blocked_libgen_is_pinned_to_the_doh_answer(self):
        with mock.patch.object(pf, "_requests") as requests, \
             mock.patch.object(pf, "_CurlOpt") as curl_opt, \
             mock.patch.object(pf, "_certifi") as certifi, \
             mock.patch.object(pf.socket, "getaddrinfo", return_value=[(0, 0, 0, "", ("::1", 443, 0, 0))]), \
             mock.patch.dict(os.environ, {}, clear=True):
            certifi.where.return_value = "/ca.pem"
            requests.Session.return_value.get.return_value.json.return_value = {
                "Answer": [{"type": 5, "data": "alias."}, {"type": 1, "data": "179.43.167.164"}]}
            http = pf.Http()
            pinned = http._session_for("https://libgen.li/json.php")
            self.assertIs(http._session_for("https://libgen.li/ads.php"), pinned)
            self.assertIs(http._session_for("https://api.crossref.org/works"), http.session)
        self.assertEqual(requests.Session.call_args_list[1], mock.call(
            impersonate="chrome", verify="/ca.pem",
            curl_options={curl_opt.RESOLVE: ["libgen.li:443:179.43.167.164"]}))

    def test_resolvable_libgen_uses_the_shared_session(self):
        with mock.patch.object(pf, "_requests") as requests, \
             mock.patch.object(pf, "_certifi"), \
             mock.patch.object(pf.socket, "getaddrinfo", return_value=[(0, 0, 0, "", ("179.43.167.164", 443))]):
            http = pf.Http()
            self.assertIs(http._session_for("https://libgen.li/json.php"), http.session)
        requests.Session.return_value.get.assert_not_called()


class FakeHttp:
    """Routes requests by URL substring to canned responses; records calls."""

    def __init__(self, routes):
        self.routes = routes
        self.calls = []

    def _respond(self, url, params):
        self.calls.append((url, params or {}))
        for needle, response in self.routes:
            if needle in url:
                if callable(response):
                    return response(url, params or {})
                return response
        return pf.Response(404, b"", url)

    def get(self, url, *, params=None, headers=None, timeout=None):
        return self._respond(url, params)

    def post(self, url, *, data=None, timeout=None):
        return self._respond(url, data)


def html(body, status=200, url="https://x/"):
    return pf.Response(status, body.encode(), url, "text/html")


def pdf_bytes(text="Rational Moral Ignorance Zach Barnett 10.1111/phpr.12684"):
    # Minimal valid-enough PDF: header plus a text stream pdftotext can read.
    stream = f"BT /F1 12 Tf 72 720 Td ({text}) Tj ET".encode()
    body = (
        b"%PDF-1.4\n1 0 obj<</Type/Catalog/Pages 2 0 R>>endobj\n"
        b"2 0 obj<</Type/Pages/Kids[3 0 R]/Count 1>>endobj\n"
        b"3 0 obj<</Type/Page/Parent 2 0 R/MediaBox[0 0 612 792]/Contents 4 0 R"
        b"/Resources<</Font<</F1 5 0 R>>>>>>endobj\n"
        b"4 0 obj<</Length " + str(len(stream)).encode() + b">>stream\n" + stream + b"\nendstream endobj\n"
        b"5 0 obj<</Type/Font/Subtype/Type1/BaseFont/Helvetica>>endobj\n"
        b"trailer<</Root 1 0 R>>\n%%EOF\n"
    )
    return body + b" " * max(0, 2100 - len(body))


class IdentifierTests(unittest.TestCase):
    def test_classifies_each_identifier_kind(self):
        self.assertEqual(pf.classify_identifier("10.1111/phpr.12684"), ("doi", "10.1111/phpr.12684"))
        self.assertEqual(pf.classify_identifier("https://doi.org/10.1111/PHPR.12684"), ("doi", "10.1111/phpr.12684"))
        self.assertEqual(pf.classify_identifier("doi:10.1111/phpr.12684"), ("doi", "10.1111/phpr.12684"))
        self.assertEqual(pf.classify_identifier("arXiv:2402.03204"), ("arxiv", "2402.03204"))
        self.assertEqual(pf.classify_identifier("https://arxiv.org/abs/2402.03204v2"), ("arxiv", "2402.03204v2"))
        self.assertEqual(pf.classify_identifier(MD5_A), ("md5", MD5_A))
        self.assertEqual(pf.classify_identifier("https://link.springer.com/article/x")[0], "url")
        self.assertEqual(pf.classify_identifier("Expected choiceworthiness and fanaticism")[0], "title")

    def test_slug_uses_surname_year_and_title_words(self):
        work = pf.Work(title="Expected Choiceworthiness and Fanaticism", authors=["Baker, Calvin"], year="2024")
        self.assertEqual(work.slug(), "Baker2024ExpectedChoiceworthinessFanaticism")


class AnnasArchiveTests(unittest.TestCase):
    def test_wikitext_domain_extraction_validates_host(self):
        self.assertEqual(pf.annas_home_url_from_wikitext("| url = {{URL|https://annas-archive.gd/}}"),
                         "https://annas-archive.gd/")
        self.assertEqual(pf.annas_home_url_from_wikitext("| url = {{URL|https://evil.example/}}"), "")

    def test_host_order_prefers_override_then_wikipedia_then_mirrors(self):
        http = FakeHttp([("wikipedia.org", html(json.dumps({"parse": {"wikitext": "{{URL|https://annas-archive.pk/}}"}})))])
        self.assertEqual(pf.resolve_annas_hosts(http, "annas-archive.gd")[:2], ["annas-archive.gd", "annas-archive.pk"])
        self.assertEqual(pf.resolve_annas_hosts(None)[0], pf.ANNAS_MIRRORS[0])

    def test_refuses_to_send_key_to_foreign_host(self):
        with self.assertRaises(pf.PaperFetchError):
            pf.resolve_annas_hosts(None, override="evil.example")
        with self.assertRaises(pf.PaperFetchError):
            pf.annas_fast_download(FakeHttp([]), "evil.example", MD5_A, "k")

    def test_fast_download_status_taxonomy(self):
        def api(error=None, url=None, status=200):
            return pf.Response(status, json.dumps({"download_url": url, "error": error}).encode(), "u")
        cases = {
            "not-member": api("Not a member", status=403),
            "invalid-key": api("Invalid secret key", status=403),
            "quota": api("Daily quota exhausted", status=429),
            "ok": api(url="https://partner/x.pdf"),
            "no-file": api("Record not found", status=404),
        }
        for expected, response in cases.items():
            result = pf.annas_fast_download(FakeHttp([("fast_download", response)]), "annas-archive.gl", MD5_A, "k")
            self.assertEqual(result.status, expected, expected)
        # The live refusal: neither "quota" nor "limit" in the text, and not relying on HTTP 429.
        live = pf.annas_fast_download(FakeHttp([("fast_download", api("No downloads left"))]),
                                      "annas-archive.gl", MD5_A, "k")
        self.assertEqual((live.status, live.detail), ("quota", "No downloads left"))
        broken = pf.annas_fast_download(FakeHttp([("fast_download", html("<h1>Bad gateway</h1>", 502))]),
                                        "annas-archive.gl", MD5_A, "k")
        self.assertEqual((broken.status, broken.http_status), ("error", 502))
        challenge = pf.annas_fast_download(FakeHttp([("fast_download", html("<title>DDoS-Guard</title>", 403))]),
                                           "annas-archive.gl", MD5_A, "k")
        self.assertEqual(challenge.status, "challenge")

    def test_libgen_md5_lookup_filters_other_dois(self):
        payload = {"1": {"doi": "10.1/x", "files": {"9": {"md5": MD5_A}}},
                   "2": {"doi": "10.1/other", "files": {"8": {"md5": MD5_B}}}}
        http = FakeHttp([("libgen", html(json.dumps(payload)))])
        self.assertEqual(pf.libgen_md5s(http, "10.1/x"), [MD5_A])

    def test_libgen_isbn_lookup_returns_ranked_file_records(self):
        editions = {"1": {"title": "Introduction to Algorithms", "year": "2009", "author": "Cormen",
                          "files": {"9": {"f_id": "4493924", "md5": MD5_A}}}}
        files = {"4493924": {"md5": MD5_A, "extension": "pdf", "filesize": "5076764", "pages": "1313",
                             "scanned": "", "vector": "", "ocr": "Y", "locator": "L:\\bib\\Cormen.pdf"}}
        http = FakeHttp([("libgen", lambda url, params: html(json.dumps(files if params.get("object") == "f" else editions)))])
        records = pf.libgen_isbn_files(http, "978-0-262-03384-8")
        self.assertEqual(len(records), 1)
        record = records[0]
        self.assertEqual((record["md5"], record["extension"], record["size_bytes"], record["filename"]),
                         (MD5_A, "pdf", 5076764, "Cormen.pdf"))
        self.assertEqual(record["title"], "Introduction to Algorithms")
        # the API rejects formatted ISBNs, so the request must carry digits only
        self.assertEqual(http.calls[0][1]["isbn"], "9780262033848")
        self.assertEqual(pf.libgen_isbn_files(FakeHttp([("libgen", html("[]"))]), "9780199262479"), [])
        self.assertEqual(pf.libgen_isbn_files(http, "12345"), [])

    def test_scidb_parser_ignores_related_cards(self):
        page = ('<div class="js-aarecord">scihub/10.1/other.pdf <a href="/md5/' + MD5_B + '">r</a></div>'
                '<div class="js-aarecord">scihub/10.1/x.pdf <a href="/md5/' + MD5_A + '">r</a></div>')
        self.assertEqual(pf.scidb_md5s_from_html(page, "10.1/x"), [MD5_A])
        self.assertEqual(pf.scidb_md5s_from_html('<a href="/md5/' + MD5_B + '">r</a>', "10.1/x"), [])


class ChallengeDetectionTests(unittest.TestCase):
    def test_challenge_pages_are_recognised_and_pdfs_are_not(self):
        self.assertTrue(html("<title>Just a moment...</title>", 403).is_challenge)
        self.assertTrue(html("Checking your browser before accessing", 200).is_challenge)
        self.assertFalse(pf.Response(200, pdf_bytes(), "u").is_challenge)
        self.assertFalse(html("<h1>No files found.</h1>").is_challenge)


class VerificationTests(unittest.TestCase):
    def test_header_check_does_not_read_the_entire_pdf(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "book.pdf"
            path.write_bytes(pdf_bytes())
            with mock.patch.object(Path, "read_bytes", side_effect=AssertionError("unbounded read")), \
                 mock.patch.object(pf, "pdf_text", return_value=""), mock.patch.object(pf, "pdf_pages", return_value=1):
                self.assertEqual(pf.verify_pdf(path, None).verdict, "unverified-no-metadata")

    def test_verifies_by_doi_or_title_and_rejects_mismatch(self):
        work = pf.Work(doi="10.1111/phpr.12684", title="Rational Moral Ignorance", authors=["Barnett, Zach"])
        with tempfile.TemporaryDirectory() as tmp:
            good = Path(tmp) / "good.pdf"; good.write_bytes(pdf_bytes())
            bad = Path(tmp) / "bad.pdf"; bad.write_bytes(pdf_bytes("Completely Unrelated Treatise on Beekeeping " * 5))
            notpdf = Path(tmp) / "x.pdf"; notpdf.write_bytes(b"<html>challenge</html>" + b" " * 3000)
            with mock.patch.object(pf, "pdf_text", side_effect=lambda p, pages=3: p.read_bytes().decode("latin1")), \
                 mock.patch.object(pf, "pdf_pages", return_value=1):
                self.assertEqual(pf.verify_pdf(good, work).verdict, "verified")
                self.assertEqual(pf.verify_pdf(bad, work).verdict, "mismatch")
            self.assertEqual(pf.verify_pdf(notpdf, work).verdict, "not-pdf")


# Page 1 of the BioScience news piece "After Nuclear War--a Nuclear Winter" (md5
# c690dcdaac6306ffe3d21c209f7126fe), which a 28 Nov 2026 batch installed as Hurka's
# "More average utilitarianisms" at title match 0.67.
NUCLEAR_WINTER_TEXT = (
    "Features and News\nScientists are known for their prudence. In particular, they are cautious when it comes to "
    "making generalizations on important and, especially, controversial topics. It is also rare to get many "
    "scientists to agree, at least at first, on hypotheses proposed by one or just a few of their colleagues. Thus "
    "the consensus of more than 100 eminent biologists, physicists, and atmospheric scientists on conclusions "
    "presented at the recent World After Nuclear War conference was remarkable. Far more significant than the "
    "consensus itself, however, was what the scientists agreed upon: they concluded that the long-term effects of "
    "a nuclear war would be far worse than any previous studies have indicated, and worse than the average estimate.")
HURKA_MORE = pf.Work(doi="10.1093/analys/42.3.115a", title="More average utilitarianisms",
                     authors=["Hurka, T. M."], year="1982")


class VerificationRuleTests(unittest.TestCase):
    def verify(self, text, work, md5="", content=None):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "x.pdf"
            path.write_bytes(content or pdf_bytes("x"))
            with mock.patch.object(pf, "pdf_text", return_value=text), mock.patch.object(pf, "pdf_pages", return_value=4):
                return pf.verify_pdf(path, work, md5=md5)

    def test_two_common_words_of_a_short_title_no_longer_verify_a_different_paper(self):
        result = self.verify(NUCLEAR_WINTER_TEXT, HURKA_MORE)
        self.assertEqual(result.title_match, 0.67, "the real case: 'more' and 'average' occur in the wrong paper")
        self.assertEqual(result.verdict, "mismatch")

    def test_the_title_as_a_phrase_on_the_first_page_verifies(self):
        text = ("Analysis 42.3 (1982)\nMORE AVERAGE UTILI-\nTARIANISMS\nBy THOMAS HURKA\n" + NUCLEAR_WINTER_TEXT)
        self.assertTrue(self.verify(text, HURKA_MORE).title_phrase)
        self.assertEqual(self.verify(text, HURKA_MORE).verdict, "verified")

    def test_main_title_before_a_colon_counts_as_the_phrase(self):
        work = pf.Work(title="Ethics of Extinction: Humean Sentimentalism and the Value of the Human Species")
        text = "Topoi. ETHICS OF EXTINCTION\nThe value of humanity. " + NUCLEAR_WINTER_TEXT
        self.assertEqual(self.verify(text, work).verdict, "verified")

    def test_partial_title_words_verify_only_with_an_author_surname(self):
        work = pf.Work(title="Probability Theory and the Doomsday Argument", authors=["Eckhardt, William"])
        text = "Mind, Vol. 102. On probability theory and doomsday " + NUCLEAR_WINTER_TEXT
        self.assertEqual(self.verify(text, work).verdict, "mismatch")
        self.assertEqual(self.verify(text + " William Eckhardt Chicago", work).verdict, "verified")

    def test_a_long_title_with_most_words_present_verifies_alone(self):
        work = pf.Work(title="Atomically Precise Manufacturing and Responsible Innovation Value Sensitive Design")
        text = ("atomically precise manufacturing responsible innovation sensitive design value approach " +
                NUCLEAR_WINTER_TEXT)
        self.assertEqual(self.verify(text, work).verdict, "verified")

    def test_a_known_md5_must_match_the_file(self):
        content = pdf_bytes("MORE AVERAGE UTILITARIANISMS")
        right = hashlib.md5(content).hexdigest()
        text = "MORE AVERAGE UTILITARIANISMS by Thomas Hurka " + NUCLEAR_WINTER_TEXT
        wrong = self.verify(text, HURKA_MORE, md5="c690dcdaac6306ffe3d21c209f7126fe", content=content)
        self.assertEqual((wrong.verdict, wrong.md5_match), ("mismatch", False))
        good = self.verify(text, HURKA_MORE, md5=right, content=content)
        self.assertEqual((good.verdict, good.md5_match), ("verified", True))
        self.assertIsNone(self.verify(text, HURKA_MORE, content=content).md5_match)


def partner_name(title, md5, doi_token="10_1093_x"):
    return f"{title} -- Someone -- Journal -- doi {doi_token} -- {md5} -- Anna’s Archive.pdf"


class CollectMatchingTests(unittest.TestCase):
    """collect attributes partner downloads by md5 or token, never by modification time."""

    def job(self, tmp, work, urls):
        return pf.make_browser_job(work, urls, Path(tmp) / "jobs", Path(tmp) / "dl")

    def collect(self, job, tmp, text, **kwargs):
        with mock.patch.object(pf, "pdf_text", return_value=text), mock.patch.object(pf, "pdf_pages", return_value=4):
            return pf.collect_browser_downloads(job, Path(tmp) / "out", **kwargs)

    def test_a_batch_does_not_hand_one_jobs_partner_file_to_another(self):
        with tempfile.TemporaryDirectory() as tmp:
            winter = pdf_bytes("After Nuclear War")
            winter_md5 = hashlib.md5(winter).hexdigest()
            hurka = self.job(tmp, HURKA_MORE, [("https://annas-archive.pk/md5/" + "d" * 32, "md5")])
            blank = self.job(tmp, pf.Work(), [("https://philarchive.org/archive/MCPDAA", "pdf")])
            winter_job = self.job(tmp, pf.Work(title="After Nuclear War--a Nuclear Winter", authors=["Tangley, L."]),
                                  [(f"https://annas-archive.pk/md5/{winter_md5}", "md5")])
            dl = Path(tmp) / "dl"; dl.mkdir()
            (dl / partner_name("After Nuclear War--a Nuclear Winter", winter_md5)).write_bytes(winter)
            self.assertEqual(self.collect(hurka, tmp, NUCLEAR_WINTER_TEXT)["status"], "no-downloads")
            self.assertEqual(self.collect(blank, tmp, NUCLEAR_WINTER_TEXT)["status"], "no-downloads",
                             "a job without metadata must not take another job's file")
            text = "After Nuclear War--a Nuclear Winter " + NUCLEAR_WINTER_TEXT
            result = self.collect(winter_job, tmp, text)
            self.assertEqual(result["status"], "ok")
            self.assertTrue(result["results"][0]["verification"]["md5_match"])

    def test_a_partner_file_whose_content_differs_from_its_md5_is_not_installed(self):
        with tempfile.TemporaryDirectory() as tmp:
            md5 = "d" * 32
            job = self.job(tmp, HURKA_MORE, [(f"https://annas-archive.pk/md5/{md5}", "md5")])
            dl = Path(tmp) / "dl"; dl.mkdir()
            (dl / partner_name("More average utilitarianisms", md5)).write_bytes(pdf_bytes("MORE AVERAGE"))
            result = self.collect(job, tmp, "MORE AVERAGE UTILITARIANISMS Hurka " + NUCLEAR_WINTER_TEXT)
            self.assertEqual(result["status"], "mismatch")

    def test_scidb_md5_resolved_by_the_browser_attributes_the_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            content = pdf_bytes("Average utilitarianisms")
            md5 = hashlib.md5(content).hexdigest()
            work = pf.Work(doi="10.1093/analys/42.2.65", title="Average utilitarianisms", authors=["Hurka, T. M."])
            job = self.job(tmp, work, [("https://annas-archive.pk/scidb/10.1093/analys/42.2.65", "scidb")])
            dl = Path(tmp) / "dl"; dl.mkdir()
            (dl / partner_name("Average utilitarianisms", md5, "10_1093_other")).write_bytes(content)
            text = "AVERAGE UTILITARIANISMS Hurka " + NUCLEAR_WINTER_TEXT
            self.assertEqual(self.collect(job, tmp, text)["status"], "no-downloads")
            self.assertEqual(self.collect(job, tmp, text, resolved_md5s=[md5])["status"], "ok")

    def test_one_partner_file_naming_the_jobs_doi_is_taken_and_several_are_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            work = pf.Work(doi="10.1093/analys/42.2.65", title="Average utilitarianisms", authors=["Hurka, T. M."])
            job = self.job(tmp, work, [("https://annas-archive.pk/scidb/10.1093/analys/42.2.65", "scidb")])
            dl = Path(tmp) / "dl"; dl.mkdir()
            first = pdf_bytes("Average utilitarianisms one")
            (dl / partner_name("Average", hashlib.md5(first).hexdigest(), "10_1093_analys_42_2_65")).write_bytes(first)
            matches, refusals = pf.match_job_downloads(job, dl)
            self.assertEqual((len(matches), refusals), (1, []))
            second = pdf_bytes("Average utilitarianisms two")
            (dl / partner_name("Average", hashlib.md5(second).hexdigest(), "10_1093_analys_42_2_65")).write_bytes(second)
            matches, refusals = pf.match_job_downloads(job, dl)
            self.assertEqual(matches, [])
            self.assertEqual({r["refused"] for r in refusals}, {"ambiguous"})

    def test_partner_md5_parsing(self):
        name = partner_name("X", "c690dcdaac6306ffe3d21c209f7126fe")
        self.assertEqual(pf.partner_file_md5(name), "c690dcdaac6306ffe3d21c209f7126fe")
        self.assertEqual(pf.partner_file_md5("no md5 -- Anna's Archive.pdf"), "")


BOOK_TARGET = {"title": "An Example Book", "author": "Smith, Alice", "year": "1960",
               "edition": "first", "language": "english", "isbn": "9780262033848"}


def libgen_search_page(rows, total=None):
    """LibGen index.php result page in the live layout (Files tab counter + tablelibgen rows)."""
    body = "".join(
        f'<tr><td><a data-toggle="tooltip" title="ID: {fid}" href="edition.php?id=7{fid}">{title} <i></i></a>'
        f'<br><a href="edition.php?id=7{fid}"><i><font color="green"> 9780262033848; 0262033844</font></a></i> '
        f'<nobr><span class="badge badge-primary"><a title="Book">b</a></span></nobr></td>'
        f'<td>{author}</td><td>Publisher</td><td><nobr>{year}</nobr></td><td>English</td><td>300</td>'
        f'<td><nobr><a href="/file.php?id={fid}">5 MB</a></nobr></td><td>pdf</td>'
        f'<td><nobr><a title="libgen" href="/ads.php?md5={"c" * 32}"><span>1</span></a></nobr></td></tr>'
        for fid, title, author, year in rows)
    total = len(rows) if total is None else total
    return (f'<a class="nav-link active " href="/index.php?req=x&res=100&curtab=f">Files '
            f'<span class="badge badge-primary">{total}</span></a>'
            + (f'<table class="table" id="tablelibgen"><thead><tr><th>ID</th></tr></thead><tbody>{body}</tbody></table>'
               if rows else ""))


# One result card in the live Anna's Archive search layout (2026-09), with a
# format outside the old PDF/EPUB/... whitelist.
ANNAS_RESULT_CARD = f"""
<div class="flex pt-3 pb-3 border-b">
  <a href="/md5/{MD5_B}" class="custom-a block mr-2"><div class="w-20"><img src="x.jpg" alt="">
    <div class="hidden js-aarecord-list-fallback-cover"><div data-content="Pride And Prejudice"></div></div></div></a>
  <div class="max-w-full"><div>
    <div class="text-[9px] font-mono">lgli/2005\\Jane Austen - Pride And Prejudice [Rtf].rtf</div>
    <a href="/md5/{MD5_B}" class="line-clamp-[3] font-semibold text-lg">Pride And Prejudice</a>
    <a href="/search?q=Austen, Jane" class="text-sm"><span class="icon"></span> Austen, Jane</a></div>
    <div class="text-gray-800 font-semibold text-sm">English [en] · RTF · 2.2MB · 1813 · 📕&nbsp;Book (fiction) · 🚀/lgli/lgrs/zlib · <a href="#">Save</a></div>
  </div>
</div>"""


def annas_search_page(query, cards=ANNAS_RESULT_CARD):
    return (f'<html><head><title>{query} - Search</title></head><body>'
            f'<input type="search" tabindex="0" name="q" placeholder="Title, author" value="{query}" class="js">'
            f'{cards}</body></html>')


def reviewed_candidate(path, content):
    """An independently supplied review of a disposable test PDF."""
    return {"file": str(path), "sha256": hashlib.sha256(content).hexdigest(),
            "identity": {"status": "verified", "evidence": "Title and author on title page."},
            "edition": {"status": "verified", "evidence": "Copyright page: first edition, 1960."},
            "language": {"status": "verified", "evidence": "English text checked on interior pages."},
            "completeness": {"status": "verified", "evidence": "Contents and final page agree with published extent."},
            "physical_pages": {"status": "verified", "evidence": "Rendered pages match the publisher's pagination."}}


class BookCandidateTests(unittest.TestCase):
    def test_local_publisher_candidate_enters_the_same_review_workflow_unapproved(self):
        with tempfile.TemporaryDirectory() as tmp:
            source = Path(tmp) / "publisher.pdf"
            content = pdf_bytes("An Example Book")
            source.write_bytes(content)
            original = {"version": 1, "target": BOOK_TARGET, "candidates": [], "search_complete": False}
            manifest = pf.register_book_candidate(original, source, "https://publisher.example/books/example")
            self.assertEqual(original["candidates"], [])
            candidate = manifest["candidates"][0]
            self.assertEqual(candidate["title"], "")
            self.assertEqual(candidate["language"], "")
            self.assertEqual(candidate["size_bytes"], len(content))
            self.assertEqual(candidate["md5"], hashlib.md5(content).hexdigest())
            empty_reviews = {"version": 1, "target": BOOK_TARGET, "candidates": {}}
            self.assertIsNone(pf.select_book_candidate(manifest, empty_reviews)["selected"])
            staged = pf.stage_book_candidate(manifest, candidate["md5"], Path(tmp) / "stage")
            self.assertEqual(staged["status"], "needs-review")
            self.assertEqual(Path(staged["file"]).read_bytes(), content)
            reviews = {"version": 1, "target": BOOK_TARGET, "candidates": {
                candidate["md5"]: reviewed_candidate(Path(staged["file"]), content)}}
            self.assertEqual(pf.select_book_candidate(manifest, reviews)["selected"]["md5"], candidate["md5"])

    def test_registration_rejects_private_credentials_and_signed_source_urls(self):
        for url in ("file:///tmp/book.pdf", "https://alice:password@example.com/book", "http://localhost/book",
                    "http://127.0.0.1/book", "https://publisher.example/book?token=secret",
                    "https://publisher.example/book?X-Amz-Signature=secret", "https://publisher.example/book#api_key=secret"):
            with self.subTest(url=url), self.assertRaises(pf.PaperFetchError):
                pf.public_book_source_url(url)
        self.assertEqual(pf.public_book_source_url("https://books.example/books?id=123"),
                         "https://books.example/books?id=123")

    def test_discovery_retains_scan_hints_and_does_not_read_credentials(self):
        editions = {"1": {"title": "An Example Book", "year": "1960", "author": "Smith, Alice",
                          "files": {"9": {"f_id": "9", "md5": MD5_A}}}}
        files = {"9": {"md5": MD5_A, "extension": "pdf", "filesize": "", "pages": "300",
                       "scanned": "Y", "vector": "", "ocr": "Y", "locator": "scan.pdf"}}
        http = FakeHttp([
            ("libgen.li/index.php", html(libgen_search_page([]))),
            ("libgen", lambda url, params: html(json.dumps(files if params.get("object") == "f" else editions))),
            ("/search", html("<title>DDoS-Guard</title>", 403)),
        ])
        with mock.patch.object(pf, "annas_secret_key", side_effect=AssertionError("credentials not permitted")):
            result = pf.discover_book_candidates(http, BOOK_TARGET, annas_host="annas-archive.gl")
        self.assertEqual(result["status"], "needs-review")
        self.assertEqual([a["status"] for a in result["attempts"]], ["ok", "ok", "ok", "needs-browser"])
        self.assertFalse(result["search_complete"])
        self.assertTrue(result["candidates"][0]["scanned"])
        self.assertTrue(result["candidates"][0]["ocr"])
        self.assertIsNone(result["candidates"][0]["size_bytes"])
        self.assertNotIn("selected", result)

    def test_search_distinguishes_a_recognized_empty_page_from_unknown_html(self):
        self.assertEqual(pf.parse_annas_book_results("<div>No files found.</div>"), [])
        with self.assertRaises(pf.PaperFetchError):
            pf.parse_annas_book_results("<html>New site layout</html>")
        with self.assertRaises(pf.PaperFetchError):
            pf.libgen_isbn_files(FakeHttp([("libgen", html("{}", 500))]), "9780262033848", strict=True)
        for payload in ({"error": "temporarily unavailable"}, {"1": {"title": "Book", "files": "9"}},
                        {"1": {"files": {"9": {}}}}):
            with self.subTest(payload=payload), self.assertRaises(pf.PaperFetchError):
                pf.libgen_isbn_files(FakeHttp([("libgen", html(json.dumps(payload)))]), "9780262033848", strict=True)
        http = FakeHttp([("libgen", lambda url, params: html(json.dumps(
            {} if params.get("object") == "f" else {"1": {"files": {"9": {"f_id": "9"}}}})))])
        with self.assertRaises(pf.PaperFetchError):
            pf.libgen_isbn_files(http, "9780262033848", strict=True)

    def test_libgen_isbn_edition_without_files_contributes_nothing(self):
        # LibGen lists chapter and catalogue-only editions under the ISBN without a
        # "files" key (Carruthers 2005, ISBN 0195179676); strict lookup kept failing.
        editions = {"1": {"title": "The Innate Mind", "year": "2005", "files": {"7": {"f_id": "9", "md5": MD5_A}}},
                    "2": {"title": "The Innate Mind || Preface", "year": "2005"},
                    "3": {"title": "The Innate Mind || Copyright Page", "year": "2005", "files": []}}
        files = {"9": {"md5": MD5_A, "extension": "pdf", "filesize": "3266383", "locator": "innate.pdf"}}
        http = FakeHttp([("libgen", lambda url, params: html(json.dumps(files if params.get("object") == "f" else editions)))])
        records = pf.libgen_isbn_files(http, "0195179676", strict=True)
        self.assertEqual([(r["md5"], r["title"]) for r in records], [(MD5_A, "The Innate Mind")])
        only_empty = FakeHttp([("libgen", html(json.dumps({"2": {"title": "The Innate Mind || Preface"}})))])
        self.assertEqual(pf.libgen_isbn_files(only_empty, "0195179676", strict=True), [])
        self.assertEqual(len(only_empty.calls), 1, "no file lookup for editions without files")

    def test_libgen_text_search_reads_files_attached_to_no_edition(self):
        # The Jacobs 1996 "Marque jaune" search lists edition-less comic files as
        # one colspan=5 cell (file name and path) plus pages, size, format, mirrors.
        orphan = ('<tr>\n<td colspan=5>\n  <div class="row"><div class="col"><span data-toggle="tooltip" '
                  'title="Time added/Time modified : 2021-03-14 06:13:55/2023-07-01 09:48:28<br>File ID: 91091253" >'
                  'Jacobs, Edgar Pierre - 1987 - Blake et Mortimer T06 La marque jaune<br><font size=1 color="gray">'
                  'ftp\\[BD.FR] French Comics</font></span></div></div>\n</td>\n<td>72</td>\n'
                  '<td><nobr><a href="/file.php?id=91091253">20 MB</a></nobr></td>\n<td>cbz</td>\n'
                  f'<td><a title="libgen" href="/get.php?md5={MD5_B}"><span>Libgen</span></a></td>\n</tr>')
        page = libgen_search_page([("11", "La marque jaune", "Jacobs, Edgar Pierre", "1996")], total=2)
        page = page.replace("</tbody>", orphan + "</tbody>")
        files = {"11": {"md5": MD5_A, "extension": "pdf", "filesize": "5000000", "locator": "a/jaune.pdf"},
                 "91091253": {"md5": MD5_B, "extension": "cbz", "filesize": "20971520",
                              "locator": "[BD.FR] French Comics\\Blake et Mortimer T06 La marque jaune.cbz"}}
        http = FakeHttp([("libgen.li/index.php", html(page)), ("json.php", lambda url, params: html(json.dumps(files)))])
        records, total = pf.libgen_search_files(http, "La marque jaune Jacobs, Edgar Pierre", strict=True)
        self.assertEqual(total, 2)
        by_md5 = {record["md5"]: record for record in records}
        self.assertEqual(by_md5[MD5_A]["title"], "La marque jaune")
        orphan_record = by_md5[MD5_B]
        self.assertEqual((orphan_record["title"], orphan_record["author"], orphan_record["year"]), ("", "", ""))
        self.assertEqual(orphan_record["filename"], "Blake et Mortimer T06 La marque jaune.cbz")
        self.assertEqual(http.calls[-1][1]["ids"], "11,91091253")

    def test_libgen_text_search_reads_ids_from_html_and_files_from_json(self):
        files = {"11": {"md5": MD5_A, "extension": "pdf", "filesize": "5000000", "scanned": "Y", "locator": "a/b.pdf"}}
        http = FakeHttp([
            ("libgen.li/index.php", html(libgen_search_page([("11", "An Example Book", "Smith, Alice", "1960")],
                                                            total=250))),
            ("json.php", lambda url, params: html(json.dumps(files))),
        ])
        records, total = pf.libgen_search_files(http, "An Example Book Smith", strict=True)
        self.assertEqual(total, 250)
        self.assertEqual(records[0]["md5"], MD5_A)
        self.assertEqual(records[0]["title"], "An Example Book")
        self.assertEqual(records[0]["author"], "Smith, Alice")
        self.assertEqual(records[0]["year"], "1960")
        self.assertEqual(records[0]["size_bytes"], 5000000)
        self.assertEqual(http.calls[-1][1], {"object": "f", "ids": "11"})
        empty = FakeHttp([("libgen.li/index.php", html(libgen_search_page([])))])
        self.assertEqual(pf.libgen_search_files(empty, "nothing", strict=True), ([], 0))
        for page in ("<html>maintenance</html>", libgen_search_page([], total=3)):
            with self.subTest(page=page[:30]), self.assertRaises(pf.PaperFetchError):
                pf.libgen_search_files(FakeHttp([("libgen.li/index.php", html(page))]), "x", strict=True)

    def test_truncated_text_search_keeps_the_inventory_incomplete(self):
        target = {**BOOK_TARGET, "isbn": ""}
        files = {"11": {"md5": MD5_A, "extension": "pdf", "filesize": "5000000"}}
        http = FakeHttp([
            ("libgen.li/index.php", html(libgen_search_page([("11", "An Example Book", "Smith, Alice", "1960")],
                                                            total=250))),
            ("json.php", lambda url, params: html(json.dumps(files))),
        ])
        result = pf.discover_book_candidates(http, target, annas_search_html=annas_search_page(
            "An Example Book Smith, Alice"))
        self.assertEqual(result["status"], "needs-review")
        self.assertTrue(result["attempts"][0]["truncated"])
        self.assertFalse(result["search_complete"])

    def test_parser_reads_the_live_result_card_layout_with_any_format(self):
        record = pf.parse_annas_book_results(annas_search_page("Austen Pride and Prejudice"))[0]
        self.assertEqual(record["md5"], MD5_B)
        self.assertEqual(record["format"], "rtf")
        self.assertEqual(record["title"], "Pride And Prejudice")
        self.assertEqual(record["authors"], "Austen, Jane")
        self.assertEqual(record["size_bytes"], int(2.2 * 1024**2))
        self.assertEqual(record["year"], "1813")
        self.assertTrue(record["filename"].endswith("[Rtf].rtf"))

    def test_challenged_annas_search_names_the_browser_step_instead_of_failing_opaquely(self):
        target = {**BOOK_TARGET, "isbn": ""}
        http = FakeHttp([
            ("libgen.li/index.php", html(libgen_search_page([]))),
            ("/search", html("<title>DDoS-Guard</title>", 403)),
        ])
        result = pf.discover_book_candidates(http, target, annas_host="annas-archive.gl")
        self.assertEqual(result["status"], "needs-browser")
        attempt = result["attempts"][-1]
        self.assertEqual(attempt["status"], "needs-browser")
        self.assertIn("no search API", attempt["error"])
        browser = result["annas_browser_search"]
        self.assertEqual(browser["url"],
                         "https://annas-archive.gl/search?q=An+Example+Book+Smith%2C+Alice&content=book_any")
        name = pf.annas_search_save_name("An Example Book Smith, Alice")
        self.assertTrue(browser["save_as"].endswith(name))
        self.assertIn(json.dumps(name), browser["snippet"])
        self.assertIn("fetch(location.href", browser["snippet"])
        self.assertEqual(browser["rerun_with"], f"--annas-search-html {browser['save_as']}")

    def test_browser_saved_annas_page_completes_the_search_only_for_the_same_query(self):
        target = {**BOOK_TARGET, "isbn": ""}
        http = FakeHttp([("libgen.li/index.php", html(libgen_search_page([])))])
        result = pf.discover_book_candidates(http, target, annas_search_html=annas_search_page(
            "An Example  Book Smith, Alice"))
        self.assertEqual(result["status"], "needs-review")
        self.assertTrue(result["search_complete"])
        self.assertEqual(result["candidates"][0]["md5"], MD5_B)
        self.assertEqual(result["attempts"][-1]["source"], "browser-html")
        self.assertFalse(any("/search" in url for url, _ in http.calls), "saved page replaces the live search")
        self.assertNotIn("annas_browser_search", result)
        with self.assertRaises(pf.PaperFetchError):
            pf.discover_book_candidates(http, target, annas_search_html=annas_search_page("Another Book"))

    def test_saved_page_without_exact_matches_does_not_complete_the_search(self):
        # Anna's shows "No files found" (sometimes spuriously, when its search is slow)
        # above partial matches; neither the empty nor the partial list is exhaustive.
        target = {**BOOK_TARGET, "isbn": ""}
        http = FakeHttp([("libgen.li/index.php", html(libgen_search_page([])))])
        for cards in ("<div>No files found.</div>", "<div>No files found.</div>" + ANNAS_RESULT_CARD):
            with self.subTest(cards=len(cards)):
                result = pf.discover_book_candidates(http, target, annas_search_html=annas_search_page(
                    "An Example Book Smith, Alice", cards=cards))
                self.assertFalse(result["search_complete"])
                self.assertIn("slow-search", result["attempts"][-1]["incomplete"])
                self.assertEqual(result["status"], "needs-review" if "md5" in cards else "unknown")

    def test_candidate_parser_preserves_unknown_size_without_claiming_fidelity(self):
        page = (f'<a href="/md5/{MD5_A}">scan.pdf</a><div>An Example Book</div><div>Alice Smith</div>'
                '<div>English [en] · PDF · unknown · 1960 · Book</div>')
        candidates = pf.parse_annas_book_results(page)
        self.assertEqual(candidates[0]["title"], "An Example Book")
        self.assertEqual(candidates[0]["year"], "1960")
        self.assertEqual(candidates[0]["format"], "pdf")
        self.assertIsNone(candidates[0]["size_bytes"])
        self.assertNotIn("physical_pages", candidates[0])
        for size in ("5MB", "120KB", "2GB", "5.2MB"):
            parsed = pf.parse_annas_book_results(page.replace("unknown", size))[0]
            self.assertEqual(parsed["format"], "pdf")
            self.assertIsInstance(parsed["size_bytes"], int)

    def test_filename_and_filesize_never_approve_a_candidate(self):
        manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [
            {"md5": MD5_A, "format": "pdf", "filename": "publisher-scan.pdf", "size_bytes": 5000000},
        ]}
        result = pf.select_book_candidate(manifest, {"version": 1, "target": BOOK_TARGET, "candidates": {}})
        self.assertEqual(result["status"], "needs-review")
        self.assertIsNone(result["selected"])
        self.assertEqual(result["pending"][0]["checks"], list(pf.BOOK_REVIEW_CHECKS))

    def test_selects_by_measured_bytes_after_review_even_for_small_or_ebook_named_pdf(self):
        with tempfile.TemporaryDirectory() as tmp:
            smaller = pdf_bytes("An Example Book")
            larger = smaller + b" " * 5000
            small_path, big_path = Path(tmp) / "ebook.pdf", Path(tmp) / "scan.pdf"
            small_path.write_bytes(smaller)
            big_path.write_bytes(larger)
            small_md5, big_md5 = hashlib.md5(smaller).hexdigest(), hashlib.md5(larger).hexdigest()
            manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [
                {"md5": big_md5, "format": "pdf", "size_bytes": None},
                {"md5": small_md5, "format": "pdf", "filename": "ebook.pdf", "size_bytes": 9000000},
            ]}
            reviews = {"version": 1, "target": BOOK_TARGET, "candidates": {
                small_md5: reviewed_candidate(small_path, smaller), big_md5: reviewed_candidate(big_path, larger)}}
            result = pf.select_book_candidate(manifest, reviews)
            self.assertEqual(result["status"], "ok")
            self.assertFalse(result["search_complete"])
            self.assertEqual(result["selected"]["md5"], small_md5)
            self.assertEqual(result["selected"]["size_bytes"], len(smaller))
            # A wrong-edition PDF is ineligible, however small.
            reviews["candidates"][small_md5]["edition"] = {"status": "rejected", "evidence": "Second edition."}
            result = pf.select_book_candidate(manifest, reviews)
            self.assertEqual(result["selected"]["md5"], big_md5)
            self.assertEqual(result["rejected"][0]["reason"], "edition")

    def test_review_must_match_target_and_current_file_bytes(self):
        with tempfile.TemporaryDirectory() as tmp:
            content = pdf_bytes()
            path = Path(tmp) / "candidate.pdf"
            path.write_bytes(content)
            md5 = hashlib.md5(content).hexdigest()
            manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [{"md5": md5, "format": "pdf"}]}
            reviews = {"version": 1, "target": BOOK_TARGET, "candidates": {md5: reviewed_candidate(path, content)}}
            path.write_bytes(content + b"changed")
            result = pf.select_book_candidate(manifest, reviews)
            self.assertEqual(result["status"], "needs-review")
            self.assertIn("bytes changed", result["pending"][0]["reason"])
            reviews["target"] = {**BOOK_TARGET, "year": "1970"}
            with self.assertRaises(pf.PaperFetchError):
                pf.select_book_candidate(manifest, reviews)

    def test_empty_evidence_and_unrecognized_statuses_are_not_approval(self):
        review = {name: {"status": "verified", "evidence": " "} for name in pf.BOOK_REVIEW_CHECKS}
        review["physical_pages"] = {"status": True, "evidence": "Looks plausible."}
        manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [{"md5": MD5_A, "format": "pdf"}]}
        result = pf.select_book_candidate(manifest, {"version": 1, "target": BOOK_TARGET, "candidates": {MD5_A: review}})
        self.assertIsNone(result["selected"])

    def test_local_staging_is_explicit_preserves_source_and_checks_md5(self):
        with tempfile.TemporaryDirectory() as tmp:
            source = Path(tmp) / "download.pdf"
            content = pdf_bytes()
            source.write_bytes(content)
            md5 = hashlib.md5(content).hexdigest()
            manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [{"md5": md5, "format": "pdf"}]}
            result = pf.stage_book_candidate(manifest, md5, Path(tmp) / "stage", local_file=source)
            self.assertEqual(result["status"], "needs-review")
            self.assertEqual(Path(result["file"]).read_bytes(), content)
            self.assertEqual(source.read_bytes(), content)
            with self.assertRaises(pf.PaperFetchError):
                pf.stage_book_candidate(manifest, MD5_A, Path(tmp) / "other", local_file=source)
            source.write_bytes(content + b"wrong")
            with self.assertRaises(pf.PaperFetchError):
                pf.stage_book_candidate(manifest, md5, Path(tmp) / "other", local_file=source)
            self.assertFalse((Path(tmp) / "other").exists())

    def test_remote_staging_uses_existing_fetcher_and_rejects_wrong_download(self):
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp)
            downloaded = directory / "wrong.pdf"
            downloaded.write_bytes(pdf_bytes())
            fetcher = mock.Mock(out_dir=directory)
            fetcher.fetch.return_value = pf.Outcome("ok", None, file=str(downloaded))
            manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [{"md5": MD5_A, "format": "pdf"}]}
            with self.assertRaises(pf.PaperFetchError):
                pf.stage_book_candidate(manifest, MD5_A, directory, fetcher=fetcher)
            fetcher.fetch.assert_called_once_with(MD5_A, name=MD5_A)
            self.assertFalse(downloaded.exists())

    def test_book_staging_does_not_reject_a_valid_tiny_pdf_by_filesize(self):
        content = pdf_bytes().rstrip()
        self.assertLess(len(content), 2000)
        md5 = hashlib.md5(content).hexdigest()
        http = FakeHttp([
            ("fast_download", html(json.dumps({"download_url": "https://partner.example/book.pdf"}))),
            ("partner.example", pf.Response(200, content, "https://partner.example/book.pdf", "application/pdf")),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "stage"
            fetcher = pf.Fetcher(http, out, Path(tmp) / "jobs", annas_host="annas-archive.gl", key_reader=lambda: "fixture")
            manifest = {"version": 1, "target": BOOK_TARGET, "candidates": [{"md5": md5, "format": "pdf"}]}
            result = pf.stage_book_candidate(manifest, md5, out, fetcher=fetcher)
            self.assertEqual(result["status"], "needs-review")
            self.assertEqual(Path(result["file"]).read_bytes(), content)

    def test_cli_local_inspection_and_selection_need_no_network_or_credentials(self):
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp)
            source = directory / "example.pdf"
            content = pdf_bytes("An Example Book Alice Smith first edition 1960")
            source.write_bytes(content)
            md5 = hashlib.md5(content).hexdigest()
            manifest = directory / "candidates.json"
            manifest.write_text(json.dumps({"version": 1, "target": BOOK_TARGET, "candidates": []}))
            env = {**os.environ, "PYTHONDONTWRITEBYTECODE": "1"}
            registered_path = directory / "registered.json"
            registered = subprocess.run([sys.executable, str(CLI), "book-register", str(manifest),
                                         "--file", str(source), "--source", "https://publisher.example/book",
                                         "--out", str(registered_path)], capture_output=True, text=True, env=env, timeout=30)
            self.assertEqual(registered.returncode, 5, registered.stderr)
            self.assertEqual(json.loads(manifest.read_text())["candidates"], [])
            manifest = registered_path
            staged = subprocess.run([sys.executable, str(CLI), "book-stage", str(manifest),
                                     "--md5", md5, "--out", str(directory / "stage")],
                                    capture_output=True, text=True, env=env, timeout=30)
            self.assertEqual(staged.returncode, 5, staged.stderr)
            staged_path = Path(json.loads(staged.stdout)["file"])
            inspected = subprocess.run([sys.executable, str(CLI), "book-inspect", str(staged_path),
                                        "--out", str(directory / "inspection")],
                                       capture_output=True, text=True, env=env, timeout=60)
            self.assertEqual(inspected.returncode, 5, inspected.stderr)
            inspection = json.loads(inspected.stdout)
            self.assertEqual(inspection["pages"], 1)
            self.assertTrue(Path(inspection["images"][0]["file"]).read_bytes().startswith(b"\x89PNG"))
            self.assertIn("An Example Book", Path(inspection["text_file"]).read_text())
            reviews = directory / "reviews.json"
            reviews.write_text(json.dumps({"version": 1, "target": BOOK_TARGET,
                                           "candidates": {md5: reviewed_candidate(staged_path, content)}}))
            selected = subprocess.run([sys.executable, str(CLI), "book-select", str(manifest),
                                       "--reviews", str(reviews)], capture_output=True, text=True, env=env, timeout=30)
            self.assertEqual(selected.returncode, 0, selected.stderr)
            self.assertEqual(json.loads(selected.stdout)["selected"]["file"], str(staged_path))


class FetcherTests(unittest.TestCase):
    def _fetcher(self, http, tmp, key="k"):
        return pf.Fetcher(http, Path(tmp) / "out", Path(tmp) / "jobs", annas_host="annas-archive.gl",
                          key_reader=lambda: key, downloads_dir=Path(tmp) / "dl")

    def crossref(self):
        return html(json.dumps({"message": {"DOI": "10.1111/phpr.12684", "title": ["Rational Moral Ignorance"],
                                            "author": [{"family": "Barnett", "given": "Zach"}],
                                            "issued": {"date-parts": [[2021]]}, "URL": "https://doi.org/10.1111/phpr.12684"}}))

    def test_url_identity_ignores_reference_dois(self):
        url = "https://ojs.aamusicologia.ar/index.php/ram/en/article/view/472"
        title = "Italianidad, criollismo y tango en la revista Armonía de 1905"
        page = f"""<meta name='citation_title' content='{title}'>
        <meta content='María de la Paz Tagliabue' name='citation_author'/>
        <meta name='citation_date' content='2024/10/15'/>
        <meta name='citation_reference' content='https://doi.org/10.24201/hm.v72i3.4586'>
        <a href='https://doi.org/10.24201/hm.v72i3.4586'>Reference</a>
        <script>{{"doi":"10.24201/hm.v72i3.4586"}}</script>"""
        http = FakeHttp([(url, html(page))])
        with tempfile.TemporaryDirectory() as tmp:
            work, urls, _ = self._fetcher(http, tmp).resolve_work(url)
        self.assertEqual(work.title, title)
        self.assertEqual(work.authors, ["María de la Paz Tagliabue"])
        self.assertEqual(work.year, "2024")
        self.assertEqual(work.doi, "")
        self.assertEqual(urls, [url])
        self.assertEqual(len(http.calls), 1)

    def test_url_explicit_doi_handles_attribute_order_and_case(self):
        url = "https://publisher.example/article"
        for name in ("citation_doi", "DC.Identifier", "DC.Identifier.DOI"):
            with self.subTest(name=name), tempfile.TemporaryDirectory() as tmp:
                http = FakeHttp([(url, html(f"<meta content='10.1111/phpr.12684' name='{name}'>")),
                                 ("api.crossref.org", self.crossref())])
                work, _, _ = self._fetcher(http, tmp).resolve_work(url)
                self.assertEqual(work.title, "Rational Moral Ignorance")
                self.assertEqual(work.url, url)

    def test_url_rejects_registry_title_conflict(self):
        url = "https://publisher.example/article"
        http = FakeHttp([(url, html("<meta name='citation_title' content='An entirely different paper'>"
                                   "<meta name='citation_doi' content='10.1111/phpr.12684'>")),
                         ("api.crossref.org", self.crossref())])
        with tempfile.TemporaryDirectory() as tmp:
            work, _, _ = self._fetcher(http, tmp).resolve_work(url)
        self.assertEqual(work.title, "An entirely different paper")
        self.assertEqual(work.source, "url")
        self.assertEqual(work.doi, "")

    def test_paywalled_doi_goes_libgen_then_fast_download(self):
        http = FakeHttp([
            ("api.crossref.org", self.crossref()),
            ("unpaywall", html("{}", 404)),
            ("openalex", html("{}", 404)),
            ("doi.org/10.1111", html("<title>Just a moment...</title>", 403)),
            ("libgen", html(json.dumps({"1": {"doi": "10.1111/phpr.12684", "files": {"9": {"md5": MD5_A}}}}))),
            ("fast_download", html(json.dumps({"download_url": "https://partner.example/f.pdf"}))),
            ("partner.example", pf.Response(200, pdf_bytes(), "https://partner.example/f.pdf", "application/pdf")),
        ])
        with tempfile.TemporaryDirectory() as tmp, \
             mock.patch.object(pf, "pdf_text", side_effect=lambda p, pages=3: p.read_bytes().decode("latin1")), \
             mock.patch.object(pf, "pdf_pages", return_value=20):
            outcome = self._fetcher(http, tmp).fetch("10.1111/phpr.12684", name="Barnett2021RationalMoralIgnorance")
            self.assertEqual(outcome.status, "ok")
            self.assertEqual(outcome.route, "annas-fast-download")
            self.assertTrue(outcome.file.endswith("Barnett2021RationalMoralIgnorance.pdf"))
            self.assertEqual(outcome.verification.verdict, "verified")
            key_params = [p for u, p in http.calls if "fast_download" in u]
            self.assertEqual(key_params[0]["key"], "k")
            self.assertTrue(all("annas-archive" in u for u, p in http.calls if p.get("key")))

    def test_libgen_mirror_serves_the_file_before_fast_download(self):
        http = FakeHttp([
            ("api.crossref.org", self.crossref()),
            ("doi.org/10.1111", html("<title>Just a moment...</title>", 403)),
            ("ads.php", html('<a href="get.php?md5=x&amp;key=ONE"><h2>GET</h2></a>')),
            ("get.php", pf.Response(200, pdf_bytes(), "https://cdn.example/f.pdf", "application/octet-stream")),
            ("libgen", html(json.dumps({"1": {"doi": "10.1111/phpr.12684", "files": {"9": {"md5": MD5_A}}}}))),
        ])
        with tempfile.TemporaryDirectory() as tmp, \
             mock.patch.object(pf, "pdf_text", side_effect=lambda p, pages=3: p.read_bytes().decode("latin1")), \
             mock.patch.object(pf, "pdf_pages", return_value=20):
            outcome = self._fetcher(http, tmp).fetch("10.1111/phpr.12684")
            self.assertEqual(outcome.status, "ok")
            self.assertEqual(outcome.route, "libgen-download")
        self.assertIn(("https://libgen.li/get.php?md5=x&key=ONE", {}), http.calls)
        self.assertFalse(any("fast_download" in u for u, _ in http.calls), "no Anna's quota spent")

    def test_not_member_is_reported_with_md5_and_stops(self):
        http = FakeHttp([
            ("api.crossref.org", self.crossref()),
            ("doi.org/10.1111", html("<title>Just a moment...</title>", 403)),
            ("libgen", html(json.dumps({"1": {"doi": "10.1111/phpr.12684", "files": {"9": {"md5": MD5_A}}}}))),
            ("fast_download", html(json.dumps({"download_url": None, "error": "Not a member"}), 403)),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            outcome = self._fetcher(http, tmp).fetch("10.1111/phpr.12684")
        self.assertEqual((outcome.status, outcome.reason), ("blocked", "not-member"))
        self.assertIn(MD5_A, outcome.message)
        self.assertEqual(sum(1 for u, _ in http.calls if "fast_download" in u), 1)

    # -- statuses -------------------------------------------------------------

    def paywalled(self, fast_download=None, libgen=None):
        """A DOI with no open copy whose LibGen record names MD5_A, which LibGen's mirror lacks."""
        routes = [("api.crossref.org", self.crossref()),
                  ("ads.php", html("<p>no get link</p>")),
                  ("libgen", libgen or html(json.dumps({"1": {"doi": "10.1111/phpr.12684",
                                                              "files": {"9": {"md5": MD5_A}}}})))]
        if fast_download is not None:
            routes.append(("fast_download", fast_download))
        routes.append(("partner.example", pf.Response(200, pdf_bytes(), "https://partner.example/f.pdf",
                                                      "application/pdf")))
        return FakeHttp(routes)

    @staticmethod
    def api(status=200, **payload):
        return html(json.dumps({"download_url": None, **payload}), status)

    def ledger(self, tmp, allowance, clock=None):
        config = Path(tmp) / "budgets.json"
        config.write_text(json.dumps({"window_hours": 18, "groups": {"corpus": allowance, "personal": 5}}))
        return pf.QuotaLedger("corpus", directory=Path(tmp) / "state", config=config,
                              **({"clock": clock} if clock else {}))

    def test_spent_annas_quota_reports_quota_with_the_slow_copy_as_fallback(self):
        http = self.paywalled(self.api(error="No downloads left"))
        with tempfile.TemporaryDirectory() as tmp:
            outcome = self._fetcher(http, tmp).fetch("10.1111/phpr.12684")
        self.assertEqual((outcome.status, outcome.reason), ("quota", "annas-quota"))
        self.assertIn("No downloads left", outcome.message)
        self.assertIn("slow partner copy", outcome.message)
        items = [item for group in outcome.browser_job.origins for item in group["items"]]
        self.assertEqual([item["kind"] for item in items], ["md5"])
        self.assertIn(MD5_A, items[0]["url"])

    def test_every_route_answering_without_the_work_is_unavailable(self):
        http = self.paywalled(libgen=html("{}"))
        with tempfile.TemporaryDirectory() as tmp:
            outcome = self._fetcher(http, tmp).fetch("10.1111/phpr.12684")
        self.assertEqual(outcome.status, "unavailable")
        self.assertIsNone(outcome.browser_job)

    def test_a_server_error_or_network_failure_is_transient_not_unavailable(self):
        for name, libgen in (("http 502", html("<h1>Bad gateway</h1>", 502)),
                             ("rate limit", html("slow down", 429))):
            with self.subTest(name), tempfile.TemporaryDirectory() as tmp:
                outcome = self._fetcher(self.paywalled(libgen=libgen), tmp).fetch("10.1111/phpr.12684")
                self.assertEqual(outcome.status, "transient")
                self.assertIn("LibGen HTTP", outcome.message)
        with tempfile.TemporaryDirectory() as tmp, \
             mock.patch.object(pf, "libgen_md5s", side_effect=TimeoutError("timed out")):
            outcome = self._fetcher(self.paywalled(), tmp).fetch("10.1111/phpr.12684")
        self.assertEqual(outcome.status, "transient")
        with tempfile.TemporaryDirectory() as tmp:
            outcome = self._fetcher(self.paywalled(html("<h1>Bad gateway</h1>", 502)), tmp).fetch("10.1111/phpr.12684")
        self.assertEqual(outcome.status, "transient")

    def test_a_bug_in_a_route_is_an_error_not_unavailable(self):
        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(pf, "libgen_md5s", side_effect=KeyError("x")):
            outcome = self._fetcher(self.paywalled(), tmp).fetch("10.1111/phpr.12684")
        self.assertEqual(outcome.status, "error")
        self.assertIn("KeyError", outcome.message)

    def test_blocked_is_never_unavailable(self):
        cases = {"not-member": (self.api(403, error="Not a member"), "k"),
                 "invalid-key": (self.api(403, error="Invalid secret key"), "k"),
                 "no-key": (self.api(error="unused"), "")}
        for reason, (response, key) in cases.items():
            with self.subTest(reason), tempfile.TemporaryDirectory() as tmp:
                http = self.paywalled(response)
                outcome = self._fetcher(http, tmp, key=key).fetch("10.1111/phpr.12684")
                self.assertEqual((outcome.status, outcome.reason), ("blocked", reason))
                self.assertIn(MD5_A, outcome.message)
                self.assertIn("member key", outcome.message)  # the scheduled batch's systemic-failure rule
                if not key:
                    self.assertFalse(any("fast_download" in u for u, _ in http.calls))

    def test_a_failed_key_read_is_transient_not_blocked(self):
        def unavailable():
            raise pf.AnnasKeyUnavailable("rate limit exceeded")
        http = self.paywalled(self.api(error="unused"))
        with tempfile.TemporaryDirectory() as tmp:
            fetcher = pf.Fetcher(http, Path(tmp) / "out", Path(tmp) / "jobs", annas_host="annas-archive.gl",
                                 key_reader=unavailable, downloads_dir=Path(tmp) / "dl")
            outcome = fetcher.fetch("10.1111/phpr.12684")
        self.assertEqual(outcome.status, "transient")
        self.assertIn(MD5_A, outcome.message)
        self.assertFalse(any("fast_download" in u for u, _ in http.calls))

    def test_the_key_is_read_only_when_a_fast_download_needs_it(self):
        reads = []
        http = self.paywalled(libgen=html("{}"))
        with tempfile.TemporaryDirectory() as tmp:
            fetcher = pf.Fetcher(http, Path(tmp) / "out", Path(tmp) / "jobs", annas_host="annas-archive.gl",
                                 key_reader=lambda: reads.append(1) or "k", downloads_dir=Path(tmp) / "dl")
            fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual(reads, [])
            fetcher.http = self.paywalled(self.api(error="No downloads left"))
            fetcher.fetch("10.1111/phpr.12684")
            fetcher.fetch("10.1111/phpr.12684")
        self.assertEqual(reads, [1])

    def test_ledger_counts_a_download_reports_remaining_and_refuses_past_the_allowance(self):
        info = {"downloads_left": 224, "downloads_per_day": 225, "recently_downloaded_md5s": [MD5_A]}
        ok = html(json.dumps({"download_url": "https://partner.example/f.pdf", "account_fast_download_info": info}))
        with tempfile.TemporaryDirectory() as tmp, \
             mock.patch.object(pf, "pdf_text", side_effect=lambda p, pages=3: p.read_bytes().decode("latin1")), \
             mock.patch.object(pf, "pdf_pages", return_value=20):
            ledger = self.ledger(tmp, 1)
            http = self.paywalled(ok)
            fetcher = pf.Fetcher(http, Path(tmp) / "out", Path(tmp) / "jobs", annas_host="annas-archive.gl",
                                 key_reader=lambda: "k", downloads_dir=Path(tmp) / "dl", ledger=ledger)
            first = fetcher.fetch("10.1111/phpr.12684").to_dict()
            self.assertEqual(first["status"], "ok")
            self.assertEqual(first["quota"]["annas_downloads_left"], 224)
            self.assertEqual(first["quota"]["annas_downloads_per_day"], 225)
            self.assertEqual((first["quota"]["group_used"], first["quota"]["group_remaining"]), (1, 0))
            self.assertNotIn("recently_downloaded_md5s", json.dumps(first))
            calls = sum(1 for u, _ in http.calls if "fast_download" in u)
            second = fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual((second.status, second.reason), ("quota", "group-allowance"))
            self.assertEqual(sum(1 for u, _ in http.calls if "fast_download" in u), calls, "refused locally")
            self.assertIsNotNone(second.browser_job)

    def test_a_request_that_spends_nothing_gives_its_slot_back(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = self.ledger(tmp, 1)
            fetcher = pf.Fetcher(self.paywalled(self.api(404, error="Record not found")), Path(tmp) / "out",
                                 Path(tmp) / "jobs", annas_host="annas-archive.gl", key_reader=lambda: "k",
                                 downloads_dir=Path(tmp) / "dl", ledger=ledger)
            outcome = fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual(outcome.status, "unavailable")
            self.assertEqual(outcome.quota["group_used"], 0)

    def test_a_spent_annas_quota_stops_grouped_requests_until_a_probe_is_due(self):
        now = [1_800_000_000.0]
        with tempfile.TemporaryDirectory() as tmp:
            ledger = self.ledger(tmp, 10, clock=lambda: now[0])
            http = self.paywalled(self.api(429, error="No downloads left"))
            fetcher = pf.Fetcher(http, Path(tmp) / "out", Path(tmp) / "jobs", annas_host="annas-archive.gl",
                                 key_reader=lambda: "k", downloads_dir=Path(tmp) / "dl", ledger=ledger)
            self.assertEqual(fetcher.fetch("10.1111/phpr.12684").reason, "annas-quota")
            asked = sum(1 for u, _ in http.calls if "fast_download" in u)
            refused = fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual((refused.status, refused.reason), ("quota", "annas-quota"))
            self.assertEqual(refused.quota["annas_downloads_left"], 0)
            self.assertEqual(sum(1 for u, _ in http.calls if "fast_download" in u), asked)
            now[0] += pf.ANNAS_EXHAUSTED_PROBE_SECONDS + 1
            fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual(sum(1 for u, _ in http.calls if "fast_download" in u), asked + 1)
            self.assertEqual(ledger.report()["groups"]["corpus"]["used"], 0)

    def test_challenged_only_sources_produce_a_browser_job(self):
        http = FakeHttp([
            ("api.crossref.org", self.crossref()),
            ("unpaywall", html(json.dumps({"best_oa_location": {"url_for_pdf": "https://philpapers.org/archive/BARRMI.pdf"}}))),
            ("doi.org/10.1111", html("<html>landing, no pdf</html>")),
            ("libgen", html("{}")),
            ("scidb", html("<title>DDoS-Guard</title>", 403)),
        ])
        with tempfile.TemporaryDirectory() as tmp:
            fetcher = self._fetcher(http, tmp)
            outcome = fetcher.fetch("10.1111/phpr.12684")
            self.assertEqual(outcome.status, "needs-browser")
            job = outcome.browser_job
            origins = {g["origin"] for g in job.origins}
            self.assertEqual(origins, {"https://philpapers.org", "https://annas-archive.gl"})
            self.assertFalse(any("philpapers.org" in u for u, _ in http.calls), "challenged host must not be fetched from the CLI")
            snippet = Path(next(g["snippet"] for g in job.origins if "philpapers" in g["origin"])).read_text()
            self.assertIn("paperfetch-" + job.token + "-0.pdf", snippet)
            # collect: verified download is installed, no downloads reported clearly
            dl = Path(job.downloads_dir); dl.mkdir()
            self.assertEqual(pf.collect_browser_downloads(job, Path(tmp) / "out")["status"], "no-downloads")
            (dl / f"paperfetch-{job.token}-0.pdf").write_bytes(pdf_bytes())
            with mock.patch.object(pf, "pdf_text", side_effect=lambda p, pages=3: p.read_bytes().decode("latin1")), \
                 mock.patch.object(pf, "pdf_pages", return_value=1):
                result = pf.collect_browser_downloads(pf.load_browser_job(Path(job.path)), Path(tmp) / "out")
            self.assertEqual(result["status"], "ok")
            self.assertTrue(Path(result["file"]).exists())
            self.assertFalse((dl / f"paperfetch-{job.token}-0.pdf").exists(), "installed file is moved out of Downloads")


class QuotaLedgerTests(unittest.TestCase):
    PROCESS = """
import importlib.util, sys
from pathlib import Path
spec = importlib.util.spec_from_file_location("paper_fetch", sys.argv[1])
pf = importlib.util.module_from_spec(spec)
sys.modules["paper_fetch"] = pf
spec.loader.exec_module(pf)
ledger = pf.QuotaLedger("corpus", directory=Path(sys.argv[2]), config=Path(sys.argv[3]))
print(sum(1 for i in range(int(sys.argv[4])) if not ledger.reserve(f"{i:032x}")[1]))
"""

    def test_two_processes_share_one_allowance(self):
        with tempfile.TemporaryDirectory() as tmp:
            state, config = Path(tmp) / "state", Path(tmp) / "budgets.json"
            config.write_text(json.dumps({"window_hours": 18, "groups": {"corpus": 25, "personal": 3}}))
            processes = [subprocess.Popen([sys.executable, "-B", "-c", self.PROCESS, str(LIB), str(state),
                                           str(config), "40"], stdout=subprocess.PIPE, text=True)
                         for _ in range(2)]
            granted = [int(p.communicate(timeout=120)[0]) for p in processes]
            self.assertEqual(sum(granted), 25, granted)
            downloads = json.loads((state / "ledger.json").read_text())["downloads"]
            self.assertEqual(len({d["id"] for d in downloads}), 25)
            env = {**os.environ, pf.STATE_DIR_ENV: str(state), pf.BUDGETS_ENV: str(config)}
            env.pop(pf.BUDGET_GROUP_ENV, None)
            report = subprocess.run([sys.executable, "-B", str(CLI), "quota"], env=env, capture_output=True,
                                    text=True, check=True)
            groups = json.loads(report.stdout)["groups"]
            self.assertEqual((groups["corpus"]["used"], groups["corpus"]["remaining"]), (25, 0))
            self.assertEqual((groups["personal"]["used"], groups["personal"]["remaining"]), (0, 3))

    def test_ungrouped_use_is_recorded_but_never_refused_and_old_use_leaves_the_window(self):
        now = [1_800_000_000.0]
        with tempfile.TemporaryDirectory() as tmp:
            config = Path(tmp) / "budgets.json"
            config.write_text(json.dumps({"groups": {"corpus": 1}}))
            free = pf.QuotaLedger(directory=Path(tmp), config=config, clock=lambda: now[0])
            free.observe(None, exhausted=True)
            self.assertIsNone(free.reserve(MD5_A)[1])
            grouped = pf.QuotaLedger("corpus", directory=Path(tmp), config=config, clock=lambda: now[0])
            self.assertEqual(grouped.reserve(MD5_B)[1].reason, "annas-quota")
            free.observe({"downloads_left": 3})
            self.assertIsNone(grouped.reserve(MD5_B)[1])
            self.assertEqual(grouped.reserve(MD5_C)[1].reason, "group-allowance")
            now[0] += 18 * 3600 + 1
            self.assertIsNone(grouped.reserve(MD5_C)[1])
            self.assertEqual(grouped.report()["ungrouped_used"], 0)

    def test_a_group_without_an_allowance_fails_before_any_request(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(pf.PaperFetchError):
                pf.QuotaLedger("corpus", directory=Path(tmp), config=Path(tmp) / "missing.json")
            config = Path(tmp) / "budgets.json"
            config.write_text(json.dumps({"groups": {"personal": 2}}))
            with self.assertRaises(pf.PaperFetchError):
                pf.QuotaLedger("corpus", directory=Path(tmp), config=config)
            config.write_text(json.dumps({"groups": {"corpus": "lots"}}))
            with self.assertRaises(pf.PaperFetchError):
                pf.QuotaLedger("corpus", directory=Path(tmp), config=config)
            self.assertEqual(pf.QuotaLedger(directory=Path(tmp), config=Path(tmp) / "missing.json").allowances, {})


class DatedAllowanceTests(unittest.TestCase):
    def test_a_dated_change_applies_from_its_local_date(self):
        import datetime as dt
        with tempfile.TemporaryDirectory() as tmp:
            config = Path(tmp) / "budgets.json"
            config.write_text(json.dumps({"window_hours": 18, "groups": {"corpus": 140, "personal": 75},
                                          "changes": [{"from": "2026-12-01", "groups": {"corpus": 10, "personal": 5}}]}))
            before = dt.datetime(2026, 11, 30, 23, 0).timestamp()
            after = dt.datetime(2026, 12, 1, 0, 1).timestamp()
            self.assertEqual(pf.QuotaLedger("corpus", directory=Path(tmp), config=config,
                                            clock=lambda: before).allowances, {"corpus": 140, "personal": 75})
            self.assertEqual(pf.QuotaLedger("corpus", directory=Path(tmp), config=config,
                                            clock=lambda: after).allowances, {"corpus": 10, "personal": 5})
            config.write_text(json.dumps({"groups": {"corpus": 1}, "changes": [{"from": "soon", "groups": {}}]}))
            with self.assertRaises(pf.PaperFetchError):
                pf.QuotaLedger("corpus", directory=Path(tmp), config=config)


class AnnasKeyTests(unittest.TestCase):
    def test_key_is_read_once_per_process_and_kept_in_memory(self):
        reply = subprocess.CompletedProcess([], 0, stdout="secret-value\n", stderr="")
        with mock.patch.object(pf, "_ANNAS_KEY_CACHE", []), \
             mock.patch.dict(os.environ, {"ANNAS_SECRET_KEY": ""}), \
             mock.patch.object(pf.subprocess, "run", return_value=reply) as run:
            self.assertEqual(pf.annas_secret_key(), "secret-value")
            self.assertEqual(pf.annas_secret_key(), "secret-value")
        self.assertEqual(run.call_count, 1)
        self.assertEqual(run.call_args.args[0][:4], [pf.BROKER, "@personal", "cache", "read"])

    def test_failed_read_is_unavailable_not_empty_and_not_remembered(self):
        failed = subprocess.CompletedProcess([], 1, stdout="", stderr="rate limit exceeded")
        ok = subprocess.CompletedProcess([], 0, stdout="secret-value\n", stderr="")
        with mock.patch.object(pf, "_ANNAS_KEY_CACHE", []), \
             mock.patch.dict(os.environ, {"ANNAS_SECRET_KEY": ""}), \
             mock.patch.object(pf.subprocess, "run", side_effect=[failed, ok]):
            with self.assertRaises(pf.AnnasKeyUnavailable):
                pf.annas_secret_key()
            self.assertEqual(pf.annas_secret_key(), "secret-value")

    def test_keeping_the_key_cached_asks_the_broker_for_an_entry_that_lasts(self):
        reply = subprocess.CompletedProcess([], 0, stdout="secret-value\n", stderr="")
        with mock.patch.dict(os.environ, {"ANNAS_SECRET_KEY": ""}), \
             mock.patch.object(pf.subprocess, "run", return_value=reply) as run:
            self.assertIsNone(pf.keep_annas_key_cached(3 * 3600))
        self.assertEqual(run.call_args.args[0],
                         [pf.BROKER, "@personal", "cache", "read", "--ttl", str(21 * 3600), pf.ANNAS_KEY_REF])

    def test_keeping_the_key_cached_reports_a_failed_read(self):
        failed = subprocess.CompletedProcess([], 1, stdout="", stderr="rate limit exceeded")
        with mock.patch.dict(os.environ, {"ANNAS_SECRET_KEY": ""}), \
             mock.patch.object(pf.subprocess, "run", return_value=failed):
            with self.assertRaisesRegex(pf.AnnasKeyUnavailable, "rate limit"):
                pf.keep_annas_key_cached(3600)
            with self.assertRaises(ValueError):
                pf.keep_annas_key_cached(pf.BROKER_CACHE_SECONDS)

    def test_broker_is_run_by_path_not_looked_up_on_path(self):
        # launchd's PATH lacks the dotfiles bin (2 Dec 2026).
        self.assertTrue(os.path.isabs(pf.BROKER))
        with mock.patch.dict(os.environ, {"ANNAS_SECRET_KEY": "", "PATH": "/usr/bin:/bin"}):
            self.assertEqual(pf.annas_key_preflight(), [])
            with mock.patch.object(pf, "BROKER", "/nonexistent/broker"):
                self.assertEqual(len(pf.annas_key_preflight()), 1)


class ZlibIndexTests(unittest.TestCase):
    def build(self, tmp, records, name=DUMP_NAME):
        index = Path(tmp) / "index.sqlite"
        meta = zlib.build_index(write_dump(tmp, records, name), index, listed="2026-07-07")
        return index, meta

    def target(self, **fields):
        return pf.book_target({"title": "Games and Decisions", "author": "Luce, R. Duncan and Raiffa, Howard",
                               "year": "1957", "edition": "first", "language": "english", **fields})

    def test_build_merges_records_per_id_and_keeps_only_book_search_fields(self):
        records = [
            zlib_book(10, MD5_A, "Games and decisions", "Luce, R. Duncan", isbns=["0-486-65943-7"]),
            {"zlibrary_id": 11, "missing": 1},
            annabookinfo(10, MD5_A, storage="internet-archive", title="Games and decisions : introduction",
                         identifier="9780486659435,0486659437"),
            # A later crawl with an empty title must not erase the known one.
            zlib_book(10, MD5_A, "", "Luce, R. Duncan", year="1957"),
            # An annabookinfo-only record carries all the metadata there is.
            annabookinfo(12, MD5_B, title="Hermits", author="France, Peter", year="1996", extension="epub"),
            zlib_book(13, MD5_C, "A Paper on Proteins", "Lab, A.", isbns=[]),
            annabookinfo(13, MD5_C, storage="scimag"),
            zlib_book(14, "", "No file", "Nobody"),
            # A PDF that a later record reveals as DMCA-deleted, and one whose
            # DMCA deletion a later lookup lifted.
            zlib_book(15, MD5_D, "Taken down", "X"),
            annabookinfo(15, MD5_D, deleted="DMCA"),
            annabookinfo(16, MD5_E, deleted="DMCA", title="Restored", extension="pdf"),
            annabookinfo(16, MD5_E, deleted="", title="Restored", extension="pdf"),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            index, meta = self.build(tmp, records)
            self.assertEqual((meta["snapshot"], meta["listed"], meta["books"]), ("2026-07-06T19:31:43Z", "2026-07-07", "2"))
            self.assertEqual(meta["dump"], DUMP_NAME)
            import sqlite3
            connection = sqlite3.connect(index)
            rows = {row[0]: row for row in connection.execute(
                "SELECT zlibrary_id, md5, title, year, isbns, extension, filesize FROM books")}
            self.assertEqual(set(rows), {10, 16}, "missing, non-PDF, scimag, DMCA and md5-less records are dropped")
            # Each field keeps its latest non-empty value, whichever record supplied it.
            self.assertEqual(rows[10][1:], (MD5_A, "Games and decisions : introduction", "1957",
                                            "9780486659435 0486659437", "pdf", 1234567))
            self.assertEqual(rows[16][2], "Restored")
            self.assertEqual(connection.execute("SELECT isbn FROM isbn").fetchall(), [("9780486659435",)])
            columns = {row[1] for row in connection.execute("PRAGMA table_info(books)")}
            self.assertEqual(columns, {"zlibrary_id", "md5", "title", "author", "publisher", "year", "language",
                                       "extension", "filesize", "isbns", "deleted"})
            self.assertEqual(dict(connection.execute("SELECT key, value FROM meta"))["schema"], pf.ZLIB_INDEX_SCHEMA)
            connection.close()

    def test_search_matches_isbn_forms_then_title_and_surname_and_skips_dmca(self):
        records = [
            zlib_book(20, MD5_A, "Games and decisions : introduction and critical survey",
                      "Luce, R. Duncan (Robert Duncan), Raiffa, Howard"),
            zlib_book(21, MD5_B, "Games & Decisions", "R. Duncan Luce", isbns=["0486659437"]),
            zlib_book(25, "f" * 32, "Games and decisions", "Luce", extension="djvu"),
            zlib_book(22, MD5_C, "Games and decisions", "Luce, R. Duncan"),
            annabookinfo(22, MD5_C, deleted="DMCA"),
            zlib_book(23, MD5_D, "Games and decisions", "Luce", removed=1,
                      removalReason="On your request nothing has been found"),
            annabookinfo(23, MD5_D, deleted="spam"),
            zlib_book(24, MD5_E, "Games People Play", "Berne, Eric"),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            index, _ = self.build(tmp, records)
            candidates, attempt = pf.search_zlib_index(self.target(isbn="978-0-486-65943-5"), index)
        self.assertEqual(attempt["status"], "ok")
        self.assertEqual(attempt["snapshot"], "2026-07-06T19:31:43Z")
        self.assertEqual([(c["md5"], c["zlib_match"]) for c in candidates],
                         [(MD5_B, "isbn"), (MD5_A, "title-author"), (MD5_D, "title-author")])
        first = candidates[1]
        self.assertEqual((first["format"], first["size_bytes"], first["source"], first["zlibrary_id"]),
                         ("pdf", 1234567, "zlib", 20))
        self.assertEqual(candidates[2]["zlib_deleted"], "spam")
        self.assertNotIn("zlib_deleted", first)

    def test_search_folds_diacritics_and_finds_the_surname_in_the_title(self):
        records = [
            # Decomposed accent, as some Z-Library titles store it.
            zlib_book(30, MD5_A, "El he\u0301roe de las mujeres", "Bioy Casares, Adolfo", year="1978"),
            # A compiled volume credits its compiler; the subject's name is in the title.
            zlib_book(31, MD5_B, "ABC de Adolfo Bioy Casares : reflexiones", "Martino, Daniel, 1961-"),
            zlib_book(32, MD5_C, "Gentlemen : a novel", "Östergren, Klas, 1955-"),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            index, _ = self.build(tmp, records)
            hero = pf.search_zlib_index(self.target(title="El héroe de las mujeres", author="Bioy Casares, Adolfo"), index)
            abc = pf.search_zlib_index(self.target(title="{ABC} de Adolfo Bioy Casares: reflexiones y observaciones",
                                                   author="Bioy Casares, Adolfo"), index)
            gentlemen = pf.search_zlib_index(self.target(title="Gentlemen", author="Ostergren, Klas and Nunnally, Tiina"),
                                             index)
        self.assertEqual([c["md5"] for c in hero[0]], [MD5_A])
        self.assertEqual([c["md5"] for c in abc[0]], [MD5_B])
        self.assertEqual([c["md5"] for c in gentlemen[0]], [MD5_C])

    def test_missing_index_is_a_recorded_attempt_not_a_crash(self):
        with tempfile.TemporaryDirectory() as tmp:
            candidates, attempt = pf.search_zlib_index(self.target(), Path(tmp) / "absent.sqlite")
        self.assertEqual(candidates, [])
        self.assertEqual(attempt["status"], "index-missing")
        target = {**BOOK_TARGET, "isbn": ""}
        http = FakeHttp([("libgen.li/index.php", html(libgen_search_page([]))),
                         ("/search", html("<title>DDoS-Guard</title>", 403))])
        with mock.patch.dict(os.environ, {pf.ZLIB_INDEX_ENV: "/nonexistent/index.sqlite"}):
            result = pf.discover_book_candidates(http, target, annas_host="annas-archive.gl")
        self.assertEqual([a["status"] for a in result["attempts"]], ["ok", "index-missing", "needs-browser"])
        self.assertEqual(result["status"], "needs-browser")
        self.assertFalse(result["search_complete"])

    def test_zlib_pdf_hit_feeds_review_and_avoids_the_browser_search(self):
        target = {**BOOK_TARGET, "isbn": "", "title": "Games and Decisions", "author": "Luce, R. Duncan"}
        http = FakeHttp([("libgen.li/index.php", html(libgen_search_page([]))),
                         ("/search", html("<title>DDoS-Guard</title>", 403))])
        with tempfile.TemporaryDirectory() as tmp:
            index, _ = self.build(tmp, [zlib_book(40, MD5_A, "Games and decisions", "Luce, R. Duncan")])
            with mock.patch.object(pf, "annas_secret_key", side_effect=AssertionError("credentials not permitted")):
                result = pf.discover_book_candidates(http, target, annas_host="annas-archive.gl", zlib_index=index)
            epub_index = Path(tmp) / "epub"
            epub_index.mkdir()
            epub_index, _ = self.build(epub_index, [
                zlib_book(41, MD5_B, "Games and decisions", "Luce, R. Duncan", extension="epub"),
                zlib_book(42, MD5_C, "Games and decisions", "Luce, R. Duncan"),
                annabookinfo(42, MD5_C, deleted="spam")])
            epub_only = pf.discover_book_candidates(http, target, annas_host="annas-archive.gl", zlib_index=epub_index)
        self.assertEqual(result["status"], "needs-review")
        self.assertNotIn("annas_browser_search", result)
        self.assertFalse(any("/search" in url for url, _ in http.calls[:2]))
        zlib_attempt, annas_attempt = result["attempts"][1:]
        self.assertEqual((zlib_attempt["route"], zlib_attempt["snapshot"]), ("zlib-index", "2026-07-06T19:31:43Z"))
        self.assertEqual(annas_attempt["status"], "skipped")
        self.assertIn("snippet", annas_attempt["fallback"], "the skipped browser step stays on record")
        self.assertFalse(result["search_complete"])
        candidate = result["candidates"][0]
        self.assertEqual((candidate["md5"], candidate["format"]), (MD5_A, "pdf"))
        self.assertEqual(candidate["observations"][0]["source"], "zlib")
        # The manifest is a normal inventory: the review path reads it and stages by md5.
        with tempfile.TemporaryDirectory() as tmp:
            manifest = Path(tmp) / "candidates.json"
            manifest.write_text(json.dumps(result))
            self.assertEqual(pf.read_book_candidates(manifest)["candidates"][0]["md5"], MD5_A)
        # EPUBs are not indexed, and a PDF Z-Library flagged as spam does not
        # replace Anna's search (it is still offered for review).
        self.assertEqual([c["md5"] for c in epub_only["candidates"]], [MD5_C])
        self.assertEqual(epub_only["status"], "needs-review")
        self.assertEqual(epub_only["attempts"][-1]["status"], "needs-browser")
        self.assertIn("annas_browser_search", epub_only)

    def test_failed_build_keeps_the_previous_index(self):
        with tempfile.TemporaryDirectory() as tmp:
            index, _ = self.build(tmp, [zlib_book(50, MD5_A, "Games and decisions", "Luce")])
            before = index.read_bytes()
            bad = Path(tmp) / "bad"
            bad.mkdir()
            dump = write_dump(bad, [zlib_book(51, MD5_B, "Other", "X")])
            dump.write_bytes(dump.read_bytes()[:-8])  # truncated download
            with self.assertRaises(zlib.ZlibError):
                zlib.build_index(dump, index)
            self.assertEqual(index.read_bytes(), before)
            self.assertEqual(sorted(p.name for p in Path(tmp).iterdir()), sorted([DUMP_NAME, "bad", "index.sqlite"]))
            with self.assertRaises(zlib.ZlibError):
                zlib.build_index(Path(tmp) / DUMP_NAME, Path.home() / "My Drive" / "index.sqlite")

    def test_refresh_picks_the_newest_seeded_snapshot(self):
        def entry(name, seeders, listed):
            return {"display_name": name + ".torrent", "btih": "0" * 40, "seeders": seeders,
                    "url": f"https://annas-archive.gl/dyn/small_file/torrents/{name}.torrent",
                    "added_to_torrents_list_at": listed, "data_size": 1}
        old = "annas_archive_meta__aacid__zlib3_records__20240809T171652Z--20260626T054841Z.jsonl.seekable.zst"
        seeded = DUMP_NAME
        newer = "annas_archive_meta__aacid__zlib3_records__20240809T171652Z--20260821T041731Z.jsonl.seekable.zst"
        newest = "annas_archive_meta__aacid__zlib3_records__20260913T213218Z--20260916T162622Z.jsonl.seekable.zst"
        entries = [entry(old, 3, "2026-06-26"), entry(newest, 0, "2026-09-16"), entry(seeded, 43, "2026-07-07"),
                   entry(newer, 0, "2026-08-22"), {"display_name": "annas_archive_data__aacid__other.torrent"}]
        chosen, skipped = zlib.choose_snapshot(entries)
        self.assertEqual(chosen["file_name"], seeded)
        self.assertEqual([item["file_name"] for item in skipped], [newest, newer])
        with self.assertRaises(zlib.ZlibError):
            zlib.choose_snapshot([entry(newest, 0, "2026-09-16")])
        # A dump listed twice must not break the ordering.
        self.assertEqual(zlib.choose_snapshot([entry(seeded, 1, "x"), entry(seeded, 2, "x")])[0]["file_name"], seeded)

    def test_refresh_never_steps_back_and_deletes_only_older_dumps(self):
        older = "annas_archive_meta__aacid__zlib3_records__20240809T171652Z--20260626T054841Z.jsonl.seekable.zst"
        newer = "annas_archive_meta__aacid__zlib3_records__20240809T171652Z--20260821T041731Z.jsonl.seekable.zst"
        torrents = [{"display_name": older + ".torrent", "btih": "0" * 40, "seeders": 5, "data_size": 1,
                     "url": "https://annas-archive.gl/x.torrent", "added_to_torrents_list_at": "2026-06-26"}]
        http = FakeHttp([("torrents.json", html(json.dumps(torrents)))])
        with tempfile.TemporaryDirectory() as tmp:
            self.build(tmp, [zlib_book(70, MD5_A, "Games and decisions", "Luce")])  # index on DUMP_NAME (July)
            with mock.patch.object(zlib, "transmission", side_effect=AssertionError("no download expected")):
                self.assertEqual(zlib.refresh(http, Path(tmp))["status"], "up-to-date")
            for name in (older, newer):
                (Path(tmp) / name).write_bytes(b"x")
            with mock.patch.object(zlib, "transmission", return_value={"torrents": []}):
                removed = zlib._remove_superseded(Path(tmp), Path(tmp) / DUMP_NAME, lambda _m: None)
            self.assertEqual(removed, [older])
            self.assertTrue((Path(tmp) / newer).exists() and (Path(tmp) / DUMP_NAME).exists())

    def test_refresh_rebuilds_an_index_with_an_old_schema(self):
        import sqlite3
        torrents = [{"display_name": DUMP_NAME + ".torrent", "btih": "0" * 40, "seeders": 5, "data_size": 1,
                     "url": "https://annas-archive.gl/x.torrent", "added_to_torrents_list_at": "2026-07-07"}]
        http = FakeHttp([("torrents.json", html(json.dumps(torrents)))])
        with tempfile.TemporaryDirectory() as tmp:
            index, _ = self.build(tmp, [zlib_book(80, MD5_A, "Games and decisions", "Luce")])
            connection = sqlite3.connect(index)
            connection.execute("UPDATE meta SET value = '0' WHERE key = 'schema'")
            connection.commit()
            connection.close()
            self.assertEqual(zlib.refresh(http, Path(tmp), dry_run=True)["status"], "dry-run")

    def test_query_keeps_indic_words_whole(self):
        query = pf.zlib_title_author_query({"title": "हिन्दी साहित्य का इतिहास", "author": "शुक्ल, रामचन्द्र"})
        self.assertEqual(query, 'title : ("हिन्दी" "साहित्य" "का" "इतिहास") AND {title author} : ("शुक्ल")')

    def test_refresh_is_a_no_op_when_the_index_already_has_the_chosen_snapshot(self):
        torrents = [{"display_name": DUMP_NAME + ".torrent", "btih": "0" * 40, "seeders": 5, "data_size": 1,
                     "url": "https://annas-archive.gl/x.torrent", "added_to_torrents_list_at": "2026-07-07"}]
        http = FakeHttp([("torrents.json", html(json.dumps(torrents)))])
        with tempfile.TemporaryDirectory() as tmp:
            self.build(tmp, [zlib_book(60, MD5_A, "Games and decisions", "Luce")])
            with mock.patch.object(zlib, "transmission", side_effect=AssertionError("no download expected")):
                result = zlib.refresh(http, Path(tmp))
        self.assertEqual(result["status"], "up-to-date")
        self.assertTrue(all("annas-archive" in url or "wikipedia" in url for url, _ in http.calls))


_BSPEC = importlib.util.spec_from_file_location("paper_fetch_browse", LIB.with_name("paper_fetch_browse.py"))
browse = importlib.util.module_from_spec(_BSPEC)
sys.modules["paper_fetch_browse"] = browse
_BSPEC.loader.exec_module(browse)

# The DDoS-Guard page Playwright's headless shell met on 28 Nov 2026 (trimmed).
DDG_MANUAL_CHECK = (
    '<!DOCTYPE html><html><head><title>DDOS-GUARD</title><link rel="stylesheet" '
    'href="/.well-known/ddos-guard/ddg-captcha-page/index.css"></head><body><div class="container"><div class="top">'
    '<h1 id="title">Checking your browser before accessing annas-archive.pk</h1><p id="description">Sorry, we could '
    'not verify your browser automatically. Complete the manual check to continue </p><div id="ddg-captcha" '
    'data-callback="ddgCaptchaCallback"></div></div></div></body></html>')
DDG_AUTO = ('<html><head><title>DDOS-GUARD</title></head><body><h1>Checking your browser before accessing '
            'annas-archive.pk</h1><script src="/.well-known/ddos-guard/js-challenge/index.js"></script></body></html>')
CF_WAIT = '<html><head><title>Just a moment...</title></head><body><div id="cf-chl-widget"></div></body></html>'
CF_TURNSTILE = ('<html><head><title>Just a moment...</title></head><body><div class="cf-turnstile"></div>'
                '<script src="https://challenges.cloudflare.com/turnstile/v0/api.js"></script></body></html>')
ANNAS_RECORD = ("<html><head><title>Average utilitarianisms - Anna’s Archive</title>"
                "<script>/* hcaptcha sitekey for the donation form */</script></head><body>"
                + "<p>record details</p>" * 3000 + "</body></html>")


class BrowseDecisionTests(unittest.TestCase):
    def test_page_classification(self):
        self.assertEqual(browse.classify_page("DDOS-GUARD", DDG_MANUAL_CHECK), "captcha")
        self.assertEqual(browse.classify_page("DDOS-GUARD", DDG_AUTO), "challenge")
        self.assertEqual(browse.classify_page("Just a moment...", CF_WAIT), "challenge")
        self.assertEqual(browse.classify_page("Just a moment...", CF_TURNSTILE), "captcha")
        self.assertEqual(browse.classify_page("Average utilitarianisms - Anna’s Archive", ANNAS_RECORD), "clear")

    def test_user_agent_names_the_real_major_version(self):
        ua = browse.user_agent("159.0.7779.3")
        self.assertIn("Chrome/159.0.0.0", ua)
        self.assertNotIn("Headless", ua)
        with self.assertRaises(ValueError):
            browse.user_agent("")

    def test_clearance_cookies(self):
        self.assertTrue(browse.has_clearance(["session", "cf_clearance"]))
        self.assertTrue(browse.has_clearance(["__ddg1_", "x"]))
        self.assertFalse(browse.has_clearance(["session"]))

    def test_countdown_link_appears_only_with_download_now(self):
        waiting = [{"href": "https://annas-archive.pk/", "text": "Please wait 42 seconds"}]
        self.assertEqual(browse.countdown_link(waiting), "")
        ready = waiting + [{"href": "https://wbsg8v.xyz/d4/y/x.pdf", "text": " Download now "}]
        self.assertEqual(browse.countdown_link(ready), "https://wbsg8v.xyz/d4/y/x.pdf")

    def test_embedded_scidb_pdf(self):
        page = "https://annas-archive.pk/scidb/10.1/x"
        viewer = "/pdfjs/web/viewer.html?file=https%3A//ipfs.filebase.io/ipfs/bafy123"
        self.assertEqual(browse.embedded_pdf_url(page, ["", viewer]), "https://ipfs.filebase.io/ipfs/bafy123")
        self.assertEqual(browse.embedded_pdf_url(page, ["https://ipfs.filebase.io/ipfs/bafy9"]),
                         "https://ipfs.filebase.io/ipfs/bafy9")
        self.assertEqual(browse.embedded_pdf_url(page, ["/ads/banner.html"]), "")

    def test_job_status_from_item_results(self):
        status = browse.job_status
        self.assertEqual(status([{"result": "no-pdf"}], installed=True), "ok")
        self.assertEqual(status([{"result": "no-pdf"}, {"result": "no-record"}], installed=False), "unavailable")
        self.assertEqual(status([{"result": "no-pdf"}, {"result": "captcha"}], installed=False), "needs-person")
        self.assertEqual(status([{"result": "no-pdf"}, {"result": "stuck-challenge"}], installed=False), "transient")
        self.assertEqual(status([{"result": "no-download"}], installed=False), "transient")
        self.assertEqual(status([{"result": "no-slow-link"}], installed=False), "quota",
                         "an md5 only the fast download serves is not a gap")
        self.assertEqual(status([{"result": "mismatch"}], installed=False), "unavailable")
        self.assertEqual(status([{"result": "embedded-unreachable"}], installed=False), "transient",
                         "a SciDB copy whose gateway timed out is not a gap")
        self.assertEqual(status([{"result": "something-new"}], installed=False), "transient",
                         "an unknown result never becomes a gap")

    def test_pending_jobs_skip_terminal_records(self):
        with tempfile.TemporaryDirectory() as tmp:
            jobs = Path(tmp)
            job = pf.make_browser_job(pf.Work(title="A"), [("https://philpapers.org/archive/A.pdf", "pdf")], jobs)
            done = Path(job.path)
            waiting = done.with_name("paperfetch-1.json"); waiting.write_text(done.read_text())
            fresh = done.with_name("paperfetch-2.json"); fresh.write_text(done.read_text())
            browse.record_path(done).write_text(json.dumps({"status": "unavailable"}))
            browse.record_path(waiting).write_text(json.dumps({"status": "needs-person"}))
            names = {p.name for p in browse.pending_jobs([jobs])}
            self.assertEqual(names, {waiting.name, fresh.name})
            self.assertIn(done.name, {p.name for p in browse.pending_jobs([jobs], retry=True)})

    def test_profile_lock_refuses_a_second_holder(self):
        with tempfile.TemporaryDirectory() as tmp, mock.patch.dict(os.environ, {pf.STATE_DIR_ENV: tmp}):
            with browse.profile_lock(0):
                code = ("import fcntl,sys; h=open(sys.argv[1],'w')\n"
                        "try: fcntl.flock(h, fcntl.LOCK_EX|fcntl.LOCK_NB); print('got')\n"
                        "except BlockingIOError: print('busy')")
                out = subprocess.run([sys.executable, "-c", code, str(Path(tmp) / "browser" / "lock")],
                                     capture_output=True, text=True).stdout.strip()
                self.assertEqual(out, "busy")
                with self.assertRaises(browse.BrowserBusy):
                    with browse.profile_lock(0):
                        pass

    def test_search_page_that_is_not_a_result_list_is_that_searchs_outcome(self):
        class Page:
            def __init__(self, body):
                self.body = body

            def evaluate(self, _script):
                return self.body

            def close(self):
                pass

        def searcher(body):
            return mock.Mock(context=mock.Mock(new_page=lambda: Page(body)), open=lambda *a, **k: "clear")

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            odd = browse.run_search(searcher("<html><body>Too many requests</body></html>"),
                                    "annas-archive.pk", "9780813334349", out)
            self.assertEqual((odd["status"], odd["result"]), ("transient", "unrecognized-page"))
            self.assertIn("Too many requests", Path(odd["page"]).read_text())
            self.assertNotIn("file", odd)
            empty = browse.run_search(searcher("<html><body>No files found.</body></html>"),
                                      "annas-archive.pk", "9780813334349", out)
            self.assertEqual((empty["status"], empty["results"]), ("ok", 0))

    def test_module_loads_without_playwright(self):
        self.assertNotIn("playwright", sys.modules.get("paper_fetch_browse").__dict__)


class CliTests(unittest.TestCase):
    def test_cli_loads_shared_library_and_maps_exit_codes(self):
        spec = importlib.util.spec_from_loader("paper_fetch_cli", loader=None)
        module = importlib.util.module_from_spec(spec)
        module.__file__ = str(CLI)
        code = CLI.read_text()
        exec(compile(code, "paper-fetch", "exec"), module.__dict__)
        self.assertIs(module.pf, sys.modules["paper_fetch"])
        expected = {"ok": 0, "error": 1, "needs-browser": 2, "blocked": 3, "unavailable": 4, "quota": 7,
                    "transient": 8, "needs-person": 9}
        self.assertEqual({status: module.EXIT_CODES[status] for status in pf.OUTCOME_STATUSES}, expected)
        self.assertEqual(module.EXIT_CODES["needs-review"], 5)
        self.assertEqual(module.EXIT_CODES["unknown"], 6)


if __name__ == "__main__":
    unittest.main()
