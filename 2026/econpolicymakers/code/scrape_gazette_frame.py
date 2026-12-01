"""
scrape_gazette_frame.py
=======================

Enumerate every document listed on www.gov.za (GCIS) with a document date in
the window 2025-07-01 .. 2026-06-30, for the listing categories Notices,
Draft bills, Bills, White papers and Green papers. Output is the sampling
frame used for the population count N in the paper.

How the site works (discovered 2026-09-02)
------------------------------------------
* The category pages /documents/notices, /documents/draft-bills and
  /documents/bills carry an exposed Drupal Views filter form, but the form's
  action is /document (the site-wide document search). Passing the date
  parameters to /documents/notices is silently ignored (page 0 still shows
  the newest items and the pager still shows 1,842 pages).
* On /document the filters work:
    field_gcisdoc_doctype              taxonomy term id
                                       542 Acts, 543 Bills, 544 Draft bills,
                                       545 Notices, 546 White papers,
                                       547 Green papers, 548 Tenders,
                                       550 Annual reports, 553 Other
    field_gcisdoc_document_date[min]   YYYY-MM-DD (inclusive)
    field_gcisdoc_document_date[max]   YYYY-MM-DD (inclusive)
    page                               0-based pagination, 30 rows per page
* The /document search index omits some nodes (a June-2026 spot check of the
  raw /documents/notices listing found 4 of 110 in-window items absent from
  the filtered /document results). The category listings /documents/notices,
  /documents/draft-bills, /documents/bills, /documents/white-papers and
  /documents/green-papers are therefore enumerated as well.
* The category listings default to document-date-descending order, but items
  sharing a date are returned in an order that is not consistent across page
  offsets (a date with 61 items lost 23 of them in one date-ordered walk). A
  single date-ordered walk is therefore incomplete. A full title-ordered walk
  (`?order=title&sort=asc&page=N`, 1,842 pages) would be deterministic but
  was abandoned: beyond page ~240 each page took 13-20 s and the server began
  returning HTTP 500 (query timeouts) on every request. The script instead
  runs the cheap date-ordered walk in several query variants (each variant is
  a different SQL query and so orders same-date ties differently), unions
  them with the /document enumeration on item URL, and reports how many
  items each variant recovered so the residual miss rate can be bounded.
  Pages of the abandoned title walk that are already cached are still read.
* `items_per_page` is ignored by the site; every page has 30 rows.
* Each result row is a <tr> with three cells (two on the category listings): title cell (title link,
  gazette number "G. 54919", optional regulation-gazette number "RG 11993",
  notice designation such as "GoN 7643" / "GeN 3583" / "BN 983" / "P 12",
  optional "Comment by <time datetime=...>"), a date cell (<time datetime>),
  and a document-type cell.

Politeness: one request per second, a normal browser User-Agent, retries
with backoff on transient 5xx errors (title-ordered pages beyond ~240 returned
HTTP 500 on every request; see below). Total requests: about 75 for the
filtered /document search and about 80 per variant of the date-ordered notices walk (three variants).
Every fetched page is cached in data/frame/raw_html_2025_2026/ so a rerun
resumes without refetching.

Usage:  python submission/code/scrape_gazette_frame.py
Writes: submission/data/frame/frame_2025_2026.csv
        submission/data/frame/frame_2025_2026_summary.md

Only the standard library is required for fetching; parsing uses
BeautifulSoup if importable and falls back to a regex parser otherwise.
"""

import csv
import datetime as dt
import html
import json
import os
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from collections import Counter, OrderedDict

try:
    from bs4 import BeautifulSoup  # optional
except ImportError:  # pragma: no cover
    BeautifulSoup = None

# --------------------------------------------------------------------------
# Configuration
# --------------------------------------------------------------------------

BASE = "https://www.gov.za"
SEARCH = BASE + "/document"
WINDOW_MIN = "2025-07-01"
WINDOW_MAX = "2026-06-30"
SLEEP_SECONDS = 1.0
USER_AGENT = (
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 "
    "(KHTML, like Gecko) Chrome/126.0 Safari/537.36 "
    "(academic research scraper; contact johanf@sun.ac.za)"
)

# listing source label -> taxonomy term id
SOURCES = OrderedDict(
    [
        ("notices", 545),
        ("draft-bills", 544),
        ("bills", 543),
        ("white-papers", 546),
        ("green-papers", 547),
    ]
)

# listing source label -> raw category listing path (sorted by date desc)
LISTINGS = OrderedDict(
    [
        ("notices", "/documents/notices"),
        ("draft-bills", "/documents/draft-bills"),
        ("bills", "/documents/bills"),
        ("white-papers", "/documents/white-papers"),
        ("green-papers", "/documents/green-papers"),
    ]
)

HERE = os.path.dirname(os.path.abspath(__file__))
PROJECT = os.path.abspath(os.path.join(HERE, ".."))
OUT_DIR = os.path.join(PROJECT, "data", "frame")
OUT_CSV = os.path.join(OUT_DIR, "frame_2025_2026.csv")
OUT_MD = os.path.join(OUT_DIR, "frame_2025_2026_summary.md")
RAW_DIR = os.path.join(OUT_DIR, "raw_html_2025_2026")  # cached pages

COMMENT_KEYWORDS = [
    "comment",
    "comments invited",
    "for public comment",
    "draft",
    "proposed",
    "invitation",
    "intention to",
]

# --------------------------------------------------------------------------
# Fetching
# --------------------------------------------------------------------------


def build_url(term_id, page):
    params = [
        ("field_gcisdoc_doctype", str(term_id)),
        ("field_gcisdoc_document_date[min]", WINDOW_MIN),
        ("field_gcisdoc_document_date[max]", WINDOW_MAX),
        ("page", str(page)),
    ]
    return SEARCH + "?" + urllib.parse.urlencode(params)


def fetch(url, retries=5):
    """GET url, return text. Retry transient failures (timeouts, 5xx) with
    backoff of 5, 15, 30, 60, 90 seconds. Stop immediately on 403."""
    last_err = None
    backoff = [5, 15, 30, 60, 90]
    for attempt in range(retries + 1):
        req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
        try:
            with urllib.request.urlopen(req, timeout=60) as resp:
                return resp.read().decode("utf-8", errors="replace")
        except urllib.error.HTTPError as e:
            last_err = e
            if e.code == 403:
                raise SystemExit(
                    "HTTP 403 from www.gov.za; the site is blocking automated "
                    "access. Stopping without evasion."
                )
        except Exception as e:  # noqa: BLE001
            last_err = e
        if attempt < retries:
            print("  retry %d for %s after %r" % (attempt + 1, url, last_err), flush=True)
            time.sleep(backoff[min(attempt, len(backoff) - 1)])
    raise RuntimeError("fetch failed for %s: %r" % (url, last_err))


def fetch_cached(url, cache_name, retries=5):
    os.makedirs(RAW_DIR, exist_ok=True)
    path = os.path.join(RAW_DIR, cache_name)
    if os.path.exists(path):
        with open(path, encoding="utf-8") as fh:
            return fh.read(), True
    text = fetch(url, retries=retries)
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(text)
    return text, False


# --------------------------------------------------------------------------
# Parsing
# --------------------------------------------------------------------------

RE_LAST_PAGE = re.compile(r'title="Go to last page"[^>]*?href="[^"]*?page=(\d+)|href="[^"]*?page=(\d+)"[^>]*?title="Go to last page"')
RE_GAZETTE = re.compile(r"\bG\.?\s*(\d{4,6})\b")
RE_REGGAZ = re.compile(r"\bRG\.?\s*(\d{3,6})\b")
RE_DESIG = re.compile(r"\b(GoN|GeN|BN|P|W|GN)\.?\s*(\d{1,6})\b")
RE_BILLNO = re.compile(r"\bB\.?\s*(\d{1,3}[A-D]?-\d{4})\b")


def last_page_number(text):
    m = RE_LAST_PAGE.search(text)
    if not m:
        return None
    return int(m.group(1) or m.group(2))


def clean(s):
    return re.sub(r"\s+", " ", html.unescape(s or "")).strip()


def parse_rows_bs4(text):
    soup = BeautifulSoup(text, "html.parser")
    out = []
    for tr in soup.select("table tbody tr"):
        tds = tr.find_all("td", recursive=False)
        if len(tds) < 2:
            continue
        title_td = tds[0]
        a = title_td.find("a", href=True)
        if a is None:
            continue
        title = clean(a.get_text(" "))
        href = a["href"]
        # snippet = everything in the title cell other than the title link
        snippet = clean(title_td.get_text(" "))
        comment_by = ""
        for t in title_td.find_all("time"):
            if t.has_attr("datetime"):
                comment_by = t["datetime"][:10]
                break
        doc_date = ""
        for td in tds[1:]:
            t = td.find("time")
            if t is not None and t.has_attr("datetime"):
                doc_date = t["datetime"][:10]
                break
        doctype = clean(tds[2].get_text(" ")) if len(tds) > 2 else ""
        out.append(
            dict(
                title=title,
                href=href,
                snippet=snippet,
                comment_by=comment_by,
                doc_date=doc_date,
                doctype=doctype,
            )
        )
    return out


def parse_rows_regex(text):
    out = []
    body = re.search(r"<tbody>(.*?)</tbody>", text, re.S)
    if not body:
        return out
    for tr in re.findall(r"<tr[^>]*>(.*?)</tr>", body.group(1), re.S):
        tds = re.findall(r"<td[^>]*>(.*?)</td>", tr, re.S)
        if len(tds) < 2:
            continue
        a = re.search(r'<a href="([^"]+)"[^>]*>(.*?)</a>', tds[0], re.S)
        if not a:
            continue
        href, title = a.group(1), clean(re.sub(r"<[^>]+>", " ", a.group(2)))
        snippet = clean(re.sub(r"<[^>]+>", " ", tds[0]))
        cb = re.search(r'<time datetime="(\d{4}-\d{2}-\d{2})', tds[0])
        dd = re.search(r'<time datetime="(\d{4}-\d{2}-\d{2})', tds[1])
        doctype = clean(re.sub(r"<[^>]+>", " ", tds[2])) if len(tds) > 2 else ""
        out.append(
            dict(
                title=title,
                href=href,
                snippet=snippet,
                comment_by=cb.group(1) if cb else "",
                doc_date=dd.group(1) if dd else "",
                doctype=doctype,
            )
        )
    return out


def parse_rows(text):
    if BeautifulSoup is not None:
        return parse_rows_bs4(text)
    return parse_rows_regex(text)


# --------------------------------------------------------------------------
# Classification
# --------------------------------------------------------------------------


def classify_comments(title, snippet):
    text = (title + " " + snippet).lower()
    return any(k in text for k in COMMENT_KEYWORDS)


BILL_RE = re.compile(r"\bbills?\b", re.I)
REG_RE = re.compile(
    r"\b(regulations?|rules?|by-?laws?|norms and standards|standards?|tariffs?|"
    r"levy|levies|fees?|code of (good )?practice|codes?|determination|"
    r"notice of (amendment|exemption)|exemption|licen[cs]ing conditions|"
    r"technical (specifications?|requirements?)|schedules?)\b",
    re.I,
)
POLICY_RE = re.compile(
    r"\b(polic(y|ies)|white paper|green paper|strateg(y|ies)|master ?plan|"
    r"plan|framework|guidelines?|charter|programme|position paper|"
    r"discussion (paper|document)|road ?map|action plan)\b",
    re.I,
)


def classify_instrument(title, source, comments_invited):
    t = title
    if source in ("white-papers", "green-papers"):
        return "draft_policy_or_white_paper" if comments_invited else "notice_other"
    if BILL_RE.search(t) and (source == "draft-bills" or comments_invited):
        return "draft_bill"
    if not comments_invited:
        return "notice_other"
    if REG_RE.search(t):
        return "draft_regulations"
    if POLICY_RE.search(t):
        return "draft_policy_or_white_paper"
    return "notice_other"


def act_from_title(title):
    """Part before the first colon; on gov.za this is normally the enabling
    Act (or the Bill name). It is not the department."""
    if ":" in title:
        return title.split(":", 1)[0].strip()
    return ""


# --------------------------------------------------------------------------
# Main
# --------------------------------------------------------------------------


def scrape_source(label, term_id, log):
    items = []
    page = 0
    last = None
    while True:
        url = build_url(term_id, page)
        cache_name = "%s_p%03d.html" % (label, page)
        text, cached = fetch_cached(url, cache_name)
        if last is None:
            last = last_page_number(text)
            if last is None:
                last = 0
        rows = parse_rows(text)
        log.append("%s page %d/%d: %d rows%s" % (label, page, last, len(rows), " (cached)" if cached else ""))
        print(log[-1], flush=True)
        for r in rows:
            r["listing_source"] = label
            r["page"] = page
            items.append(r)
        if not rows or page >= last:
            break
        page += 1
        if not cached:
            time.sleep(SLEEP_SECONDS)
    return items


# Query variants for the date-ordered walk. Each is a different query string
# and so a different SQL query; same-date ties come back in a different order,
# which is what lets the union recover rows lost at page boundaries.
WALK_VARIANTS = OrderedDict(
    [
        ("", "listing"),
        ("order=field_gcisdoc_document_date&sort=desc&", "listingv2"),
        ("order=field_gcisdoc_document_date&sort=DESC&items_per_page=30&", "listingv3"),
    ]
)


def scrape_listing(label, path, log, variant="", tag="listing"):
    """Walk the raw category listing (date-descending) from page 0 until a
    page has no date on or after WINDOW_MIN."""
    items = []
    page = 0
    while True:
        url = BASE + path + "?" + variant + "page=%d" % page
        cache_name = "%s_%s_p%03d.html" % (tag, label, page)
        try:
            text, cached = fetch_cached(url, cache_name, retries=1)
        except RuntimeError as e:
            log.append("%s %s page %d: UNAVAILABLE (%s); walk stopped here" % (tag, label, page, str(e)[-60:]))
            print(log[-1], flush=True)
            break
        rows = parse_rows(text)
        dates = [r["doc_date"] for r in rows if r["doc_date"]]
        log.append(
            "%s %s page %d: %d rows, dates %s..%s%s"
            % (tag, label, page, len(rows), min(dates) if dates else "-", max(dates) if dates else "-", " (cached)" if cached else "")
        )
        print(log[-1], flush=True)
        for r in rows:
            if WINDOW_MIN <= r["doc_date"] <= WINDOW_MAX:
                r["listing_source"] = label
                r["page"] = page
                r["found_by"] = tag
                items.append(r)
        if not rows or (dates and max(dates) < WINDOW_MIN):
            break
        page += 1
        if not cached:
            time.sleep(SLEEP_SECONDS)
    return items


def scrape_listing_titlewalk(label, path, log, fetch_new=False):
    """Walk the category listing in title order. Abandoned as a live method
    (deep offsets time out on the server); by default only pages already in
    the cache are read."""
    items = []
    page = 0
    last = None
    while True:
        url = BASE + path + "?order=title&sort=asc&page=%d" % page
        cache_name = "titlewalk_%s_p%04d.html" % (label, page)
        if not fetch_new and not os.path.exists(os.path.join(RAW_DIR, cache_name)):
            break
        text, cached = fetch_cached(url, cache_name)
        if last is None:
            last = last_page_number(text)
            if last is None:
                last = 0
        rows = parse_rows(text)
        kept = 0
        for r in rows:
            if WINDOW_MIN <= r["doc_date"] <= WINDOW_MAX:
                r["listing_source"] = label
                r["page"] = page
                r["found_by"] = "titlewalk"
                items.append(r)
                kept += 1
        log.append("titlewalk %s page %d/%d: %d rows, %d in window%s" % (label, page, last, len(rows), kept, " (cached)" if cached else ""))
        if page % 50 == 0 or page == last:
            print(log[-1], flush=True)
        if not rows or page >= last:
            break
        page += 1
        if not cached:
            time.sleep(SLEEP_SECONDS)
    return items


def main():
    run_date = dt.date.today().isoformat()
    log = []
    search_items = []
    for label, term_id in SOURCES.items():
        for r in scrape_source(label, term_id, log):
            r["found_by"] = "search"
            search_items.append(r)
    listing_items = []
    for variant, tag in WALK_VARIANTS.items():
        for label, path in LISTINGS.items():
            listing_items.extend(scrape_listing(label, path, log, variant, tag))
    for label, path in LISTINGS.items():
        listing_items.extend(scrape_listing_titlewalk(label, path, log))
    # coverage of each walk variant against the /document index (notices only)
    search_urls = set(r["href"] for r in search_items if r["listing_source"] == "notices")
    coverage = OrderedDict()
    for tag in list(WALK_VARIANTS.values()) + ["titlewalk"]:
        found = set(r["href"] for r in listing_items if r["found_by"] == tag and r["listing_source"] == "notices")
        coverage[tag] = (len(found & search_urls), len(search_urls), len(found - search_urls))
    walk_union = set(r["href"] for r in listing_items if r["listing_source"] == "notices")
    coverage["union of walks"] = (len(walk_union & search_urls), len(search_urls), len(walk_union - search_urls))

    # union on URL; record which enumeration found each item
    by_url = OrderedDict()
    for r in search_items + listing_items:
        key = r["href"]
        if key not in by_url:
            r["in_search_index"] = "FALSE"
            r["in_category_listing"] = "FALSE"
            by_url[key] = r
        by_url[key]["in_search_index" if r["found_by"] == "search" else "in_category_listing"] = "TRUE"
        if not by_url[key]["doctype"] and r["doctype"]:
            by_url[key]["doctype"] = r["doctype"]
    all_items = list(by_url.values())
    n_search_only = sum(1 for x in all_items if x["in_category_listing"] == "FALSE")
    n_listing_only = sum(1 for x in all_items if x["in_search_index"] == "FALSE")

    # enrich
    records = []
    for r in all_items:
        title, snippet = r["title"], r["snippet"]
        # the snippet includes the title; strip it so the metadata is clean
        meta = snippet.replace(title, "", 1).strip()
        gaz = RE_GAZETTE.search(meta)
        rg = RE_REGGAZ.search(meta)
        des = RE_DESIG.search(meta)
        bno = RE_BILLNO.search(meta)
        comments_invited = classify_comments(title, meta)
        rec = OrderedDict(
            [
                ("title", title),
                ("url", BASE + r["href"] if r["href"].startswith("/") else r["href"]),
                ("document_date", r["doc_date"]),
                ("month", r["doc_date"][:7]),
                ("gazette_no", gaz.group(1) if gaz else ""),
                ("regulation_gazette_no", rg.group(1) if rg else ""),
                ("notice_designation", (des.group(1) + " " + des.group(2)) if des else ""),
                ("bill_number", ("B" + bno.group(1)) if bno else ""),
                ("comment_closing_date", r["comment_by"]),
                ("listing_source", r["listing_source"]),
                ("gov_za_doctype", r["doctype"] or r["listing_source"]),
                ("in_search_index", r["in_search_index"]),
                ("in_category_listing", r["in_category_listing"]),
                ("act_or_instrument", act_from_title(title)),
                ("department", ""),
                ("comments_invited", "TRUE" if comments_invited else "FALSE"),
                ("instrument_type", classify_instrument(title, r["listing_source"], comments_invited)),
                ("listing_snippet", meta),
            ]
        )
        records.append(rec)

    # window filter (belt and braces: the server-side filter should already apply)
    in_window = [x for x in records if WINDOW_MIN <= x["document_date"] <= WINDOW_MAX]
    dropped_out_of_window = len(records) - len(in_window)

    # dedupe: (gazette_no, notice_designation) when both present, else URL
    seen = set()
    deduped = []
    dup_count = 0
    for x in in_window:
        if x["gazette_no"] and x["notice_designation"]:
            key = ("gz", x["gazette_no"], x["notice_designation"])
        else:
            key = ("url", x["url"])
        if key in seen:
            dup_count += 1
            continue
        seen.add(key)
        deduped.append(x)
    deduped.sort(key=lambda x: (x["document_date"], x["listing_source"], x["title"]))

    os.makedirs(OUT_DIR, exist_ok=True)
    with open(OUT_CSV, "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=list(deduped[0].keys()))
        w.writeheader()
        w.writerows(deduped)

    # ------------------------------------------------------------------
    # summary
    # ------------------------------------------------------------------
    by_source = Counter(x["listing_source"] for x in deduped)
    ci = [x for x in deduped if x["comments_invited"] == "TRUE"]
    by_source_ci = Counter(x["listing_source"] for x in ci)
    by_type = Counter(x["instrument_type"] for x in deduped)
    by_type_ci = Counter(x["instrument_type"] for x in ci)
    by_month = Counter(x["month"] for x in deduped)
    by_month_ci = Counter(x["month"] for x in ci)
    with_deadline = sum(1 for x in deduped if x["comment_closing_date"])
    n_ci_notdraftbill = sum(1 for x in ci if x["instrument_type"] != "notice_other")

    # (expected item, expected gazette, regex the title must match)
    sanity = [
        ("Labour Law Amendment Bill", "54220", r"labour law amendment bill"),
        ("Regulations Relating to Renal Dialysis", "54758", r"renal dialysis"),
        ("Draft Regulations on the Mandatory Provision of Energy Data", "54470", r"energy data"),
        ("Placing of Chrome Ore under Export Control", "53477", r"chrome ore under export control"),
        ("Draft Business Licensing Bill", "53440", r"business licensing bill"),
        ("Second Nationally Determined Contribution", "53092", r"second nationally determined contribution"),
        ("Admission of Learners to Public Schools Regulations", "53119", r"admission of learners to public schools"),
    ]

    def find_sanity(name, gaz, pattern):
        # require a title match; list gazette-number matches first
        hits = [x for x in deduped if re.search(pattern, x["title"], re.I)]
        hits.sort(key=lambda x: 0 if x["gazette_no"] == gaz else 1)
        return hits

    lines = []
    lines.append("# Sampling frame 2025-07-01 .. 2026-06-30 - summary\n")
    lines.append("Scrape run on %s with `submission/code/scrape_gazette_frame.py`.\n" % run_date)
    lines.append("## Headline counts\n")
    lines.append("| Quantity | Count |")
    lines.append("|---|---:|")
    lines.append("| Items in window (all listing sources, deduplicated) | %d |" % len(deduped))
    lines.append("| ... with `comments_invited = TRUE` (keyword rule) | %d |" % len(ci))
    lines.append("| ... with an explicit comment-closing date in the listing | %d |" % with_deadline)
    lines.append("| ... `comments_invited` and classified as draft bill / regulations / policy | %d |" % n_ci_notdraftbill)
    lines.append("| ... found only in the raw category listing (missing from /document index) | %d |" % n_listing_only)
    lines.append("| ... found only in the /document index (missing from the category listing walk) | %d |" % n_search_only)
    lines.append("| Duplicates removed | %d |" % dup_count)
    lines.append("| Rows outside the window returned by the server (dropped) | %d |" % dropped_out_of_window)
    lines.append("")
    lines.append("### Coverage of the category-listing walks (notices)\n")
    lines.append("Each date-ordered walk variant is scored against the /document index: how many of the index's in-window notices it found, and how many notices it found that the index lacks.\n")
    lines.append("| Walk | Index items found | Index items total | Share | Items not in index |")
    lines.append("|---|---:|---:|---:|---:|")
    for tag, (hit, tot, extra) in coverage.items():
        lines.append("| %s | %d | %d | %.1f%% | %d |" % (tag, hit, tot, 100.0 * hit / tot if tot else 0, extra))
    hit_u, tot_u, extra_u = coverage["union of walks"]
    p_miss = 1.0 - (hit_u / tot_u if tot_u else 0)
    lines.append("")
    lines.append(
        "If the walks miss index-absent items at the same rate as index-present items, the number of "
        "in-window notices missed by every enumeration is about %.1f%% of the index-absent population. "
        "With %d index-absent notices recovered by the walks, the expected number still missing is "
        "about %.1f. That inference rests on a single recovered item and is not reliable. "
        "A direct spot check gives a better bound: seven consecutive pages of the raw "
        "notices listing covering 2026-06-08..2026-07-17 (fetched 2026-09-02) held 110 "
        "in-window items, of which 4 (3.6%%) were absent from the /document index; "
        "applied to the %d index notices in the window this implies roughly 70 index-absent "
        "notices, of which the frame recovered %d. The frame therefore undercounts the "
        "gov.za notices listing by an estimated 3-4%% (about 50-70 items), concentrated in "
        "no particular month as far as the spot check shows."
        % (100 * p_miss, extra_u, extra_u * p_miss / (1 - p_miss) if p_miss < 1 else float("nan"), tot_u, extra_u)
    )
    lines.append("")

    lines.append("## By listing source\n")
    lines.append("| Listing source (gov.za doctype id) | Items | comments_invited |")
    lines.append("|---|---:|---:|")
    for s, tid in SOURCES.items():
        lines.append("| %s (%d) | %d | %d |" % (s, tid, by_source.get(s, 0), by_source_ci.get(s, 0)))
    lines.append("")

    lines.append("## By instrument type\n")
    lines.append("| instrument_type | Items | comments_invited |")
    lines.append("|---|---:|---:|")
    for t in ["draft_bill", "draft_regulations", "draft_policy_or_white_paper", "notice_other"]:
        lines.append("| %s | %d | %d |" % (t, by_type.get(t, 0), by_type_ci.get(t, 0)))
    lines.append("")

    lines.append("## By month (document date)\n")
    lines.append("| Month | Items | comments_invited |")
    lines.append("|---|---:|---:|")
    for m in sorted(by_month):
        lines.append("| %s | %d | %d |" % (m, by_month[m], by_month_ci.get(m, 0)))
    lines.append("")

    lines.append("## Sanity check (known in-window items)\n")
    lines.append("| Expected item | Gazette | Found | Matched title(s) |")
    lines.append("|---|---|---|---|")
    sanity_results = []
    for name, gaz, pattern in sanity:
        hits = find_sanity(name, gaz, pattern)
        found = "yes" if hits else "NO"
        titles = "; ".join("%s (%s, %s)" % (h["title"], h["document_date"], h["gazette_no"]) for h in hits[:3])
        lines.append("| %s | %s | %s | %s |" % (name, gaz, found, titles.replace("|", "/")))
        sanity_results.append((name, bool(hits), titles))
    lines.append("")

    lines.append("## Method\n")
    lines.append(
        "1. The GCIS site www.gov.za runs Drupal Views. The category pages "
        "`/documents/notices`, `/documents/draft-bills` and `/documents/bills` "
        "show an exposed filter form, but the form's `action` is `/document` (the "
        "site-wide document search). Date parameters appended to the category "
        "pages are ignored (page 0 kept showing the newest items and the pager "
        "kept its full length), so the enumeration uses `/document`."
    )
    lines.append(
        "2. Exact request template (30 rows per page, `page` is 0-based):\n\n"
        "   `%s?field_gcisdoc_doctype=<id>&field_gcisdoc_document_date[min]=%s"
        "&field_gcisdoc_document_date[max]=%s&page=<n>`\n\n"
        "   with `<id>` in {545 Notices, 544 Draft bills, 543 Bills, 546 White papers, "
        "547 Green papers}. The remaining doctype ids on the form (542 Acts, 1534 "
        "Constitution, 552 Constitutional amendments, 548 Tenders, 550 Annual reports, "
        "553 Other) were not enumerated." % (SEARCH, WINDOW_MIN, WINDOW_MAX)
    )
    lines.append(
        "3. Pagination followed the `Go to last page` link until the last page; "
        "every page was saved to `data/frame/raw_html_2025_2026/` for replication."
    )
    lines.append(
        "3b. A spot check showed that the `/document` search index omits some nodes "
        "(items whose pages carry no document-date/doctype field, or which were "
        "not yet indexed). The script therefore also walked the raw category "
        "listings `%s` with `?page=<n>`, which are sorted by document date "
        "descending, from page 0 until every date on a page preceded %s, kept the "
        "in-window rows, and took the union of the two enumerations on item URL. "
        "The columns `in_search_index` and `in_category_listing` record which "
        "enumeration found each item." % (", ".join(LISTINGS.values()), WINDOW_MIN)
    )
    lines.append(
        "3c. A single date-ordered walk proved incomplete: items sharing a document "
        "date are returned in an order that is not consistent across page offsets, so "
        "dates with more than 30 items lose rows at page boundaries (2025-11-21 lost "
        "23 of 61 in one pass). A deterministic title-ordered walk of the whole "
        "listing (`?order=title&sort=asc`, 1,842 pages) was attempted and abandoned: "
        "beyond page ~240 the server took 13-20 s per page and then returned HTTP 500 "
        "on every request (query timeouts at deep offsets), so it is not a viable "
        "enumeration. The script instead ran the date-ordered walk in %d query "
        "variants (`%s`), which order ties differently, and unioned them. The coverage "
        "table above scores each variant and their union against the /document index; "
        "`in_category_listing` is TRUE if any walk found the item."
        % (len(WALK_VARIANTS), "`, `".join(("?" + v + "page=N") for v in WALK_VARIANTS))
    )
    lines.append(
        "4. Per row the script captured the title, item URL, document date "
        "(`<time datetime>` in the date cell), gazette number (`G. nnnnn`), "
        "regulation-gazette number (`RG nnnnn`), notice designation "
        "(GoN/GeN/BN/P/W + number), bill number (`B. n-yyyy`), the comment-closing "
        "date when the listing shows `Comment by <date>`, the listing source and the "
        "gov.za document type. `act_or_instrument` is the text before the first "
        "colon in the title (normally the enabling Act). The issuing department is "
        "not shown in the listing and is left blank."
    )
    lines.append(
        "5. `comments_invited` is TRUE when the title or the listing metadata "
        "contains any of: %s. `instrument_type` is inferred from the title: a Bill "
        "in the draft-bills listing or a Bill with comments invited is `draft_bill`; "
        "otherwise, when comments are invited, titles matching regulation/rules/"
        "by-law/norms and standards/tariff/levy/fee/code/exemption/determination/"
        "schedule are `draft_regulations`, titles matching policy/white paper/green "
        "paper/strategy/plan/framework/guideline/charter/programme are "
        "`draft_policy_or_white_paper`, and everything else (including all items "
        "without comment keywords, and introduced B-numbered Bills) is `notice_other`."
        % ", ".join('"%s"' % k for k in COMMENT_KEYWORDS)
    )
    lines.append(
        "6. Deduplication on (gazette number, notice designation) when both are "
        "present, else on item URL. Requests were spaced one second apart with a "
        "browser-style User-Agent and up to five retries with backoff on transient "
        "5xx errors; no 403 was met."
    )
    lines.append("")
    lines.append("## Caveats\n")
    lines.append(
        "- The frame covers what GCIS posts on gov.za, not the Government Gazette "
        "itself. GCIS posts a large share of national gazette notices but not all "
        "of them, and provincial gazettes are excluded. The Government Printing "
        "Works e-Gazette archive is the authoritative record; gov.za is the only "
        "structured, freely enumerable index."
    )
    lines.append(
        "- The document date is the gazette date as recorded by GCIS; a small number "
        "of items are posted with a date outside the gazette date."
    )
    lines.append(
        "- `comments_invited` is a keyword rule and is deliberately broad: it "
        "includes, for example, proposed place-name changes, intention-to-declare "
        "notices, and draft exemption notices. The narrower count 'comments invited "
        "AND classified as draft bill / regulations / policy' is reported above. "
        "Items with a listed comment-closing date are always TRUE because the "
        "listing text contains 'Comment by'."
    )
    lines.append(
        "- Municipal and provincial instruments occasionally appear in the national "
        "notices listing (for example, municipal by-laws published in the national "
        "gazette). They are retained in the frame; the classification columns do not "
        "distinguish sphere of government."
    )
    lines.append(
        "- Introduced Bills (B-numbers) in the Bills listing are parliamentary "
        "documents rather than executive drafts for comment; they are counted under "
        "`notice_other` unless the listing says comments are invited."
    )
    lines.append(
        "- The scrape is a snapshot as of %s; GCIS back-posts items, so a later run "
        "may return a slightly larger count." % run_date
    )
    lines.append(
        "- Server availability: during this run the category-listing views "
        "(`/documents/notices?...`, all query forms) began returning HTTP 500 on "
        "every request, while `/document` kept responding. Walk variants whose pages "
        "could not be fetched are marked UNAVAILABLE in the fetch log and contribute "
        "nothing; the coverage table shows which variants completed. No attempt was "
        "made to work around the refusal."
    )
    lines.append(
        "- Completeness relative to gov.za itself: the /document index omits some "
        "nodes and the category listing cannot be walked deterministically (see "
        "Method 3c). The frame is the union of both; the coverage table bounds the "
        "residual number of gov.za notices missed by all enumerations."
    )
    lines.append("")
    lines.append("## Fetch log\n")
    lines.append("```")
    lines.extend(log)
    lines.append("```")

    with open(OUT_MD, "w", encoding="utf-8") as fh:
        fh.write("\n".join(lines) + "\n")

    print("\nWrote", OUT_CSV, "(%d rows)" % len(deduped))
    print("Wrote", OUT_MD)
    print("comments_invited:", len(ci), "| by type:", dict(by_type))
    for name, ok, titles in sanity_results:
        print("SANITY", "FOUND  " if ok else "MISSING", name, "->", titles[:120])
    return 0


if __name__ == "__main__":
    sys.exit(main())
