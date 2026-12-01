# Sampling frame 2025-07-01 .. 2026-06-30 - summary

Scrape run on 2026-09-02 with `submission/code/scrape_gazette_frame.py`.

## Headline counts

| Quantity | Count |
|---|---:|
| Items in window (all listing sources, deduplicated) | 1975 |
| ... with `comments_invited = TRUE` (keyword rule) | 660 |
| ... with an explicit comment-closing date in the listing | 599 |
| ... `comments_invited` and classified as draft bill / regulations / policy | 246 |
| ... found only in the raw category listing (missing from /document index) | 1 |
| ... found only in the /document index (missing from the category listing walk) | 221 |
| Duplicates removed | 13 |
| Rows outside the window returned by the server (dropped) | 0 |

### Coverage of the category-listing walks (notices)

Each date-ordered walk variant is scored against the /document index: how many of the index's in-window notices it found, and how many notices it found that the index lacks.

| Walk | Index items found | Index items total | Share | Items not in index |
|---|---:|---:|---:|---:|
| listing | 1710 | 1951 | 87.6% | 1 |
| listingv2 | 0 | 1951 | 0.0% | 0 |
| listingv3 | 0 | 1951 | 0.0% | 0 |
| titlewalk | 230 | 1951 | 11.8% | 0 |
| union of walks | 1730 | 1951 | 88.7% | 1 |

If the walks miss index-absent items at the same rate as index-present items, the number of in-window notices missed by every enumeration is about 11.3% of the index-absent population. With 1 index-absent notices recovered by the walks, the expected number still missing is about 0.1. That inference rests on a single recovered item and is not reliable. A direct spot check gives a better bound: seven consecutive pages of the raw notices listing covering 2026-06-08..2026-07-17 (fetched 2026-09-02) held 110 in-window items, of which 4 (3.6%) were absent from the /document index; applied to the 1951 index notices in the window this implies roughly 70 index-absent notices, of which the frame recovered 1. The frame therefore undercounts the gov.za notices listing by an estimated 3-4% (about 50-70 items), concentrated in no particular month as far as the spot check shows.

## By listing source

| Listing source (gov.za doctype id) | Items | comments_invited |
|---|---:|---:|
| notices (545) | 1939 | 652 |
| draft-bills (544) | 5 | 5 |
| bills (543) | 29 | 1 |
| white-papers (546) | 2 | 2 |
| green-papers (547) | 0 | 0 |

## By instrument type

| instrument_type | Items | comments_invited |
|---|---:|---:|
| draft_bill | 32 | 32 |
| draft_regulations | 167 | 167 |
| draft_policy_or_white_paper | 47 | 47 |
| notice_other | 1729 | 414 |

## By month (document date)

| Month | Items | comments_invited |
|---|---:|---:|
| 2025-07 | 155 | 42 |
| 2025-08 | 187 | 74 |
| 2025-09 | 183 | 63 |
| 2025-10 | 153 | 63 |
| 2025-11 | 201 | 72 |
| 2025-12 | 155 | 62 |
| 2026-01 | 122 | 39 |
| 2026-02 | 179 | 55 |
| 2026-03 | 218 | 65 |
| 2026-04 | 110 | 30 |
| 2026-05 | 164 | 48 |
| 2026-06 | 148 | 47 |

## Sanity check (known in-window items)

| Expected item | Gazette | Found | Matched title(s) |
|---|---|---|---|
| Labour Law Amendment Bill | 54220 | yes | Labour Law Amendment Bill: Draft: Comments invited (2026-02-26, 54220) |
| Regulations Relating to Renal Dialysis | 54758 | yes | National Health Act: Regulations relating to Renal Dialysis (2026-05-29, 54758) |
| Draft Regulations on the Mandatory Provision of Energy Data | 54470 | yes | National Energy Act: Draft Regulations on the Mandatory Provinsion of Energy Data: Comments invited (2026-04-10, 54470) |
| Placing of Chrome Ore under Export Control | 53477 | yes | International Trade Administration Act: Placing of Chrome Ore under export control: Comments invited (2025-10-03, 53467); International Trade Administration Act: Placing of Chrome Ore under export control: Extension of date for comments (2026-02-17, 54157) |
| Draft Business Licensing Bill | 53440 | yes | Business Licensing Bill: Draft (2025-09-26, 53440); Business Licensing Bill: Draft: Comments invited (2025-09-26, 53426); Business Licensing Bill: Draft: Extension of deadline for comments (2025-11-07, 53644) |
| Second Nationally Determined Contribution | 53092 | yes | Climate Change Act: Second Nationally Determined Contribution for the Republic of South Africa: Comments invited (2025-07-30, 53092) |
| Admission of Learners to Public Schools Regulations | 53119 | yes | South African Schools Act: Regulations: Admission of Learners to Public Schools: Comments invited (2025-08-06, 53119); South African Schools Act: Regulations: Minimum uniform norms and standards for capacity of ordinary public schools and admission of learners to public schools: Extension of date for comments (2025-09-01, 53275); South African Schools Act: Regulations: Minimum uniform norms and standards for Capacity of the Act, and admission of learners to public schools regulations: Extension of public comments (2025-10-03, 53477) |

## Method

1. The GCIS site www.gov.za runs Drupal Views. The category pages `/documents/notices`, `/documents/draft-bills` and `/documents/bills` show an exposed filter form, but the form's `action` is `/document` (the site-wide document search). Date parameters appended to the category pages are ignored (page 0 kept showing the newest items and the pager kept its full length), so the enumeration uses `/document`.
2. Exact request template (30 rows per page, `page` is 0-based):

   `https://www.gov.za/document?field_gcisdoc_doctype=<id>&field_gcisdoc_document_date[min]=2025-07-01&field_gcisdoc_document_date[max]=2026-06-30&page=<n>`

   with `<id>` in {545 Notices, 544 Draft bills, 543 Bills, 546 White papers, 547 Green papers}. The remaining doctype ids on the form (542 Acts, 1534 Constitution, 552 Constitutional amendments, 548 Tenders, 550 Annual reports, 553 Other) were not enumerated.
3. Pagination followed the `Go to last page` link until the last page; every page was saved to `data/frame/raw_html_2025_2026/` for replication.
3b. A spot check showed that the `/document` search index omits some nodes (items whose pages carry no document-date/doctype field, or which were not yet indexed). The script therefore also walked the raw category listings `/documents/notices, /documents/draft-bills, /documents/bills, /documents/white-papers, /documents/green-papers` with `?page=<n>`, which are sorted by document date descending, from page 0 until every date on a page preceded 2025-07-01, kept the in-window rows, and took the union of the two enumerations on item URL. The columns `in_search_index` and `in_category_listing` record which enumeration found each item.
3c. A single date-ordered walk proved incomplete: items sharing a document date are returned in an order that is not consistent across page offsets, so dates with more than 30 items lose rows at page boundaries (2025-11-21 lost 23 of 61 in one pass). A deterministic title-ordered walk of the whole listing (`?order=title&sort=asc`, 1,842 pages) was attempted and abandoned: beyond page ~240 the server took 13-20 s per page and then returned HTTP 500 on every request (query timeouts at deep offsets), so it is not a viable enumeration. The script instead ran the date-ordered walk in 3 query variants (`?page=N`, `?order=field_gcisdoc_document_date&sort=desc&page=N`, `?order=field_gcisdoc_document_date&sort=DESC&items_per_page=30&page=N`), which order ties differently, and unioned them. The coverage table above scores each variant and their union against the /document index; `in_category_listing` is TRUE if any walk found the item.
4. Per row the script captured the title, item URL, document date (`<time datetime>` in the date cell), gazette number (`G. nnnnn`), regulation-gazette number (`RG nnnnn`), notice designation (GoN/GeN/BN/P/W + number), bill number (`B. n-yyyy`), the comment-closing date when the listing shows `Comment by <date>`, the listing source and the gov.za document type. `act_or_instrument` is the text before the first colon in the title (normally the enabling Act). The issuing department is not shown in the listing and is left blank.
5. `comments_invited` is TRUE when the title or the listing metadata contains any of: "comment", "comments invited", "for public comment", "draft", "proposed", "invitation", "intention to". `instrument_type` is inferred from the title: a Bill in the draft-bills listing or a Bill with comments invited is `draft_bill`; otherwise, when comments are invited, titles matching regulation/rules/by-law/norms and standards/tariff/levy/fee/code/exemption/determination/schedule are `draft_regulations`, titles matching policy/white paper/green paper/strategy/plan/framework/guideline/charter/programme are `draft_policy_or_white_paper`, and everything else (including all items without comment keywords, and introduced B-numbered Bills) is `notice_other`.
6. Deduplication on (gazette number, notice designation) when both are present, else on item URL. Requests were spaced one second apart with a browser-style User-Agent and up to five retries with backoff on transient 5xx errors; no 403 was met.

## Caveats

- The frame covers what GCIS posts on gov.za, not the Government Gazette itself. GCIS posts a large share of national gazette notices but not all of them, and provincial gazettes are excluded. The Government Printing Works e-Gazette archive is the authoritative record; gov.za is the only structured, freely enumerable index.
- The document date is the gazette date as recorded by GCIS; a small number of items are posted with a date outside the gazette date.
- `comments_invited` is a keyword rule and is deliberately broad: it includes, for example, proposed place-name changes, intention-to-declare notices, and draft exemption notices. The narrower count 'comments invited AND classified as draft bill / regulations / policy' is reported above. Items with a listed comment-closing date are always TRUE because the listing text contains 'Comment by'.
- Municipal and provincial instruments occasionally appear in the national notices listing (for example, municipal by-laws published in the national gazette). They are retained in the frame; the classification columns do not distinguish sphere of government.
- Introduced Bills (B-numbers) in the Bills listing are parliamentary documents rather than executive drafts for comment; they are counted under `notice_other` unless the listing says comments are invited.
- The scrape is a snapshot as of 2026-09-02; GCIS back-posts items, so a later run may return a slightly larger count.
- Server availability: during this run the category-listing views (`/documents/notices?...`, all query forms) began returning HTTP 500 on every request, while `/document` kept responding. Walk variants whose pages could not be fetched are marked UNAVAILABLE in the fetch log and contribute nothing; the coverage table shows which variants completed. No attempt was made to work around the refusal.
- Completeness relative to gov.za itself: the /document index omits some nodes and the category listing cannot be walked deterministically (see Method 3c). The frame is the union of both; the coverage table bounds the residual number of gov.za notices missed by all enumerations.

## Fetch log

```
notices page 0/65: 30 rows (cached)
notices page 1/65: 30 rows (cached)
notices page 2/65: 30 rows (cached)
notices page 3/65: 30 rows (cached)
notices page 4/65: 30 rows (cached)
notices page 5/65: 30 rows (cached)
notices page 6/65: 30 rows (cached)
notices page 7/65: 30 rows (cached)
notices page 8/65: 30 rows (cached)
notices page 9/65: 30 rows (cached)
notices page 10/65: 30 rows (cached)
notices page 11/65: 30 rows (cached)
notices page 12/65: 30 rows (cached)
notices page 13/65: 30 rows (cached)
notices page 14/65: 30 rows (cached)
notices page 15/65: 30 rows (cached)
notices page 16/65: 30 rows (cached)
notices page 17/65: 30 rows (cached)
notices page 18/65: 30 rows (cached)
notices page 19/65: 30 rows (cached)
notices page 20/65: 30 rows (cached)
notices page 21/65: 30 rows (cached)
notices page 22/65: 30 rows (cached)
notices page 23/65: 30 rows (cached)
notices page 24/65: 30 rows (cached)
notices page 25/65: 30 rows (cached)
notices page 26/65: 30 rows (cached)
notices page 27/65: 30 rows (cached)
notices page 28/65: 30 rows (cached)
notices page 29/65: 30 rows (cached)
notices page 30/65: 30 rows (cached)
notices page 31/65: 30 rows (cached)
notices page 32/65: 30 rows (cached)
notices page 33/65: 30 rows (cached)
notices page 34/65: 30 rows (cached)
notices page 35/65: 30 rows (cached)
notices page 36/65: 30 rows (cached)
notices page 37/65: 30 rows (cached)
notices page 38/65: 30 rows (cached)
notices page 39/65: 30 rows (cached)
notices page 40/65: 30 rows (cached)
notices page 41/65: 30 rows (cached)
notices page 42/65: 30 rows (cached)
notices page 43/65: 30 rows (cached)
notices page 44/65: 30 rows (cached)
notices page 45/65: 30 rows (cached)
notices page 46/65: 30 rows (cached)
notices page 47/65: 30 rows (cached)
notices page 48/65: 30 rows (cached)
notices page 49/65: 30 rows (cached)
notices page 50/65: 30 rows (cached)
notices page 51/65: 30 rows (cached)
notices page 52/65: 30 rows (cached)
notices page 53/65: 30 rows (cached)
notices page 54/65: 30 rows (cached)
notices page 55/65: 30 rows (cached)
notices page 56/65: 30 rows (cached)
notices page 57/65: 30 rows (cached)
notices page 58/65: 30 rows (cached)
notices page 59/65: 30 rows (cached)
notices page 60/65: 30 rows (cached)
notices page 61/65: 30 rows (cached)
notices page 62/65: 30 rows (cached)
notices page 63/65: 30 rows (cached)
notices page 64/65: 30 rows (cached)
notices page 65/65: 1 rows (cached)
draft-bills page 0/0: 5 rows (cached)
bills page 0/0: 29 rows (cached)
white-papers page 0/0: 2 rows (cached)
green-papers page 0/0: 0 rows (cached)
listing notices page 0: 30 rows, dates 2026-08-28..2026-08-31 (cached)
listing notices page 1: 30 rows, dates 2026-08-17..2026-08-28 (cached)
listing notices page 2: 30 rows, dates 2026-08-14..2026-08-17 (cached)
listing notices page 3: 30 rows, dates 2026-08-07..2026-08-14 (cached)
listing notices page 4: 30 rows, dates 2026-08-05..2026-08-07 (cached)
listing notices page 5: 30 rows, dates 2026-07-31..2026-08-05 (cached)
listing notices page 6: 30 rows, dates 2026-07-29..2026-07-31 (cached)
listing notices page 7: 30 rows, dates 2026-07-24..2026-07-29 (cached)
listing notices page 8: 30 rows, dates 2026-07-17..2026-07-24 (cached)
listing notices page 9: 30 rows, dates 2026-07-10..2026-07-17 (cached)
listing notices page 10: 30 rows, dates 2026-07-08..2026-07-10 (cached)
listing notices page 11: 30 rows, dates 2026-07-03..2026-07-08 (cached)
listing notices page 12: 30 rows, dates 2026-06-26..2026-07-03 (cached)
listing notices page 13: 30 rows, dates 2026-06-22..2026-06-26 (cached)
listing notices page 14: 30 rows, dates 2026-06-12..2026-06-22 (cached)
listing notices page 15: 30 rows, dates 2026-06-08..2026-06-12 (cached)
listing notices page 16: 30 rows, dates 2026-06-05..2026-06-08 (cached)
listing notices page 17: 30 rows, dates 2026-05-29..2026-06-05 (cached)
listing notices page 18: 30 rows, dates 2026-05-22..2026-05-29 (cached)
listing notices page 19: 30 rows, dates 2026-05-18..2026-05-22 (cached)
listing notices page 20: 30 rows, dates 2026-05-15..2026-05-18 (cached)
listing notices page 21: 30 rows, dates 2026-05-08..2026-05-15 (cached)
listing notices page 22: 30 rows, dates 2026-04-30..2026-05-08 (cached)
listing notices page 23: 30 rows, dates 2026-04-24..2026-04-30 (cached)
listing notices page 24: 30 rows, dates 2026-04-17..2026-04-24 (cached)
listing notices page 25: 30 rows, dates 2026-04-10..2026-04-17 (cached)
listing notices page 26: 30 rows, dates 2026-03-31..2026-04-09 (cached)
listing notices page 27: 30 rows, dates 2026-03-27..2026-03-31 (cached)
listing notices page 28: 30 rows, dates 2026-03-25..2026-03-27 (cached)
listing notices page 29: 30 rows, dates 2026-03-20..2026-03-24 (cached)
listing notices page 30: 30 rows, dates 2026-03-19..2026-03-20 (cached)
listing notices page 31: 30 rows, dates 2026-03-13..2026-03-19 (cached)
listing notices page 32: 30 rows, dates 2026-03-06..2026-03-13 (cached)
listing notices page 33: 30 rows, dates 2026-02-27..2026-03-06 (cached)
listing notices page 34: 30 rows, dates 2026-02-25..2026-02-27 (cached)
listing notices page 35: 30 rows, dates 2026-02-20..2026-02-24 (cached)
listing notices page 36: 30 rows, dates 2026-02-13..2026-02-20 (cached)
listing notices page 37: 30 rows, dates 2026-02-06..2026-02-13 (cached)
listing notices page 38: 30 rows, dates 2026-02-05..2026-02-06 (cached)
listing notices page 39: 30 rows, dates 2026-01-30..2026-02-04 (cached)
listing notices page 40: 30 rows, dates 2026-01-29..2026-01-30 (cached)
listing notices page 41: 30 rows, dates 2026-01-23..2026-01-29 (cached)
listing notices page 42: 30 rows, dates 2026-01-16..2026-01-23 (cached)
listing notices page 43: 30 rows, dates 2025-12-24..2026-01-14 (cached)
listing notices page 44: 30 rows, dates 2025-12-19..2025-12-24 (cached)
listing notices page 45: 30 rows, dates 2025-12-12..2025-12-19 (cached)
listing notices page 46: 30 rows, dates 2025-12-11..2025-12-12 (cached)
listing notices page 47: 30 rows, dates 2025-12-05..2025-12-11 (cached)
listing notices page 48: 30 rows, dates 2025-11-28..2025-12-05 (cached)
listing notices page 49: 30 rows, dates 2025-11-27..2025-11-28 (cached)
listing notices page 50: 30 rows, dates 2025-11-21..2025-11-26 (cached)
listing notices page 51: 30 rows, dates 2025-11-21..2025-11-21 (cached)
listing notices page 52: 30 rows, dates 2025-11-14..2025-11-21 (cached)
listing notices page 53: 30 rows, dates 2025-11-07..2025-11-14 (cached)
listing notices page 54: 30 rows, dates 2025-11-07..2025-11-07 (cached)
listing notices page 55: 30 rows, dates 2025-10-31..2025-11-06 (cached)
listing notices page 56: 30 rows, dates 2025-10-24..2025-10-31 (cached)
listing notices page 57: 30 rows, dates 2025-10-17..2025-10-24 (cached)
listing notices page 58: 30 rows, dates 2025-10-08..2025-10-17 (cached)
listing notices page 59: 30 rows, dates 2025-10-03..2025-10-08 (cached)
listing notices page 60: 30 rows, dates 2025-09-26..2025-10-02 (cached)
listing notices page 61: 30 rows, dates 2025-09-22..2025-09-26 (cached)
listing notices page 62: 30 rows, dates 2025-09-19..2025-09-19 (cached)
listing notices page 63: 30 rows, dates 2025-09-12..2025-09-19 (cached)
listing notices page 64: 30 rows, dates 2025-09-09..2025-09-12 (cached)
listing notices page 65: 30 rows, dates 2025-09-02..2025-09-08 (cached)
listing notices page 66: 30 rows, dates 2025-08-29..2025-09-01 (cached)
listing notices page 67: 30 rows, dates 2025-08-22..2025-08-29 (cached)
listing notices page 68: 30 rows, dates 2025-08-20..2025-08-22 (cached)
listing notices page 69: 30 rows, dates 2025-08-15..2025-08-20 (cached)
listing notices page 70: 30 rows, dates 2025-08-06..2025-08-15 (cached)
listing notices page 71: 30 rows, dates 2025-08-01..2025-08-06 (cached)
listing notices page 72: 30 rows, dates 2025-07-25..2025-08-01 (cached)
listing notices page 73: 30 rows, dates 2025-07-18..2025-07-25 (cached)
listing notices page 74: 30 rows, dates 2025-07-11..2025-07-18 (cached)
listing notices page 75: 30 rows, dates 2025-07-09..2025-07-11 (cached)
listing notices page 76: 30 rows, dates 2025-07-04..2025-07-09 (cached)
listing notices page 77: 30 rows, dates 2025-06-27..2025-07-04 (cached)
listing notices page 78: 30 rows, dates 2025-06-27..2025-06-27 (cached)
listing draft-bills page 0: 30 rows, dates 2023-10-20..2026-03-16 (cached)
listing draft-bills page 1: 30 rows, dates 2020-10-01..2023-09-15 (cached)
listing bills page 0: 30 rows, dates 2025-06-12..2026-04-09 (cached)
listing bills page 1: 30 rows, dates 2024-09-11..2025-05-21 (cached)
listing white-papers page 0: 30 rows, dates 2016-02-23..2025-12-12 (cached)
listing white-papers page 1: 30 rows, dates 2001-05-01..2015-12-11 (cached)
listing green-papers page 0: 30 rows, dates 1998-04-15..2023-09-01 (cached)
listingv2 notices page 0: 30 rows, dates 2026-08-28..2026-08-31 (cached)
listingv2 notices page 1: 30 rows, dates 2026-08-17..2026-08-28 (cached)
listingv2 notices page 2: 30 rows, dates 2026-08-14..2026-08-17
listingv2 notices page 3: 30 rows, dates 2026-08-07..2026-08-14
listingv2 notices page 4: 30 rows, dates 2026-08-05..2026-08-07
listingv2 notices page 5: UNAVAILABLE (5: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv2 draft-bills page 0: 30 rows, dates 2023-10-20..2026-03-16
listingv2 draft-bills page 1: UNAVAILABLE (1: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv2 bills page 0: UNAVAILABLE (0: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv2 white-papers page 0: 30 rows, dates 2016-02-23..2025-12-12 (cached)
listingv2 white-papers page 1: UNAVAILABLE (1: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv2 green-papers page 0: UNAVAILABLE (0: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv3 notices page 0: 30 rows, dates 2026-08-28..2026-08-31 (cached)
listingv3 notices page 1: UNAVAILABLE (1: <HTTPError 500: '500 Service unavailable (with message)'>); walk stopped here
listingv3 draft-bills page 0: 30 rows, dates 2023-10-20..2026-03-16 (cached)
listingv3 draft-bills page 1: 30 rows, dates 2020-10-01..2023-09-15 (cached)
listingv3 bills page 0: 30 rows, dates 2025-06-12..2026-04-09 (cached)
listingv3 bills page 1: 30 rows, dates 2024-09-11..2025-05-21 (cached)
listingv3 white-papers page 0: 30 rows, dates 2016-02-23..2025-12-12 (cached)
listingv3 white-papers page 1: 30 rows, dates 2001-05-01..2015-12-11 (cached)
listingv3 green-papers page 0: 30 rows, dates 1998-04-15..2023-09-01 (cached)
titlewalk notices page 0/1841: 30 rows, 0 in window (cached)
titlewalk notices page 1/1841: 30 rows, 3 in window (cached)
titlewalk notices page 2/1841: 30 rows, 0 in window (cached)
titlewalk notices page 3/1841: 30 rows, 1 in window (cached)
titlewalk notices page 4/1841: 30 rows, 1 in window (cached)
titlewalk notices page 5/1841: 30 rows, 0 in window (cached)
titlewalk notices page 6/1841: 30 rows, 1 in window (cached)
titlewalk notices page 7/1841: 30 rows, 7 in window (cached)
titlewalk notices page 8/1841: 30 rows, 1 in window (cached)
titlewalk notices page 9/1841: 30 rows, 2 in window (cached)
titlewalk notices page 10/1841: 30 rows, 0 in window (cached)
titlewalk notices page 11/1841: 30 rows, 1 in window (cached)
titlewalk notices page 12/1841: 30 rows, 0 in window (cached)
titlewalk notices page 13/1841: 30 rows, 0 in window (cached)
titlewalk notices page 14/1841: 30 rows, 0 in window (cached)
titlewalk notices page 15/1841: 30 rows, 0 in window (cached)
titlewalk notices page 16/1841: 30 rows, 0 in window (cached)
titlewalk notices page 17/1841: 30 rows, 0 in window (cached)
titlewalk notices page 18/1841: 30 rows, 2 in window (cached)
titlewalk notices page 19/1841: 30 rows, 0 in window (cached)
titlewalk notices page 20/1841: 30 rows, 0 in window (cached)
titlewalk notices page 21/1841: 30 rows, 0 in window (cached)
titlewalk notices page 22/1841: 30 rows, 0 in window (cached)
titlewalk notices page 23/1841: 30 rows, 0 in window (cached)
titlewalk notices page 24/1841: 30 rows, 8 in window (cached)
titlewalk notices page 25/1841: 30 rows, 1 in window (cached)
titlewalk notices page 26/1841: 30 rows, 1 in window (cached)
titlewalk notices page 27/1841: 30 rows, 0 in window (cached)
titlewalk notices page 28/1841: 30 rows, 1 in window (cached)
titlewalk notices page 29/1841: 30 rows, 2 in window (cached)
titlewalk notices page 30/1841: 30 rows, 1 in window (cached)
titlewalk notices page 31/1841: 30 rows, 3 in window (cached)
titlewalk notices page 32/1841: 30 rows, 2 in window (cached)
titlewalk notices page 33/1841: 30 rows, 10 in window (cached)
titlewalk notices page 34/1841: 30 rows, 4 in window (cached)
titlewalk notices page 35/1841: 30 rows, 1 in window (cached)
titlewalk notices page 36/1841: 30 rows, 1 in window (cached)
titlewalk notices page 37/1841: 30 rows, 0 in window (cached)
titlewalk notices page 38/1841: 30 rows, 1 in window (cached)
titlewalk notices page 39/1841: 30 rows, 0 in window (cached)
titlewalk notices page 40/1841: 30 rows, 0 in window (cached)
titlewalk notices page 41/1841: 30 rows, 0 in window (cached)
titlewalk notices page 42/1841: 30 rows, 0 in window (cached)
titlewalk notices page 43/1841: 30 rows, 4 in window (cached)
titlewalk notices page 44/1841: 30 rows, 0 in window (cached)
titlewalk notices page 45/1841: 30 rows, 2 in window (cached)
titlewalk notices page 46/1841: 30 rows, 0 in window (cached)
titlewalk notices page 47/1841: 30 rows, 0 in window (cached)
titlewalk notices page 48/1841: 30 rows, 1 in window (cached)
titlewalk notices page 49/1841: 30 rows, 0 in window (cached)
titlewalk notices page 50/1841: 30 rows, 0 in window (cached)
titlewalk notices page 51/1841: 30 rows, 3 in window (cached)
titlewalk notices page 52/1841: 30 rows, 3 in window (cached)
titlewalk notices page 53/1841: 30 rows, 1 in window (cached)
titlewalk notices page 54/1841: 30 rows, 1 in window (cached)
titlewalk notices page 55/1841: 30 rows, 0 in window (cached)
titlewalk notices page 56/1841: 30 rows, 0 in window (cached)
titlewalk notices page 57/1841: 30 rows, 0 in window (cached)
titlewalk notices page 58/1841: 30 rows, 0 in window (cached)
titlewalk notices page 59/1841: 30 rows, 0 in window (cached)
titlewalk notices page 60/1841: 30 rows, 0 in window (cached)
titlewalk notices page 61/1841: 30 rows, 0 in window (cached)
titlewalk notices page 62/1841: 30 rows, 0 in window (cached)
titlewalk notices page 63/1841: 30 rows, 0 in window (cached)
titlewalk notices page 64/1841: 30 rows, 6 in window (cached)
titlewalk notices page 65/1841: 30 rows, 4 in window (cached)
titlewalk notices page 66/1841: 30 rows, 3 in window (cached)
titlewalk notices page 67/1841: 30 rows, 0 in window (cached)
titlewalk notices page 68/1841: 30 rows, 0 in window (cached)
titlewalk notices page 69/1841: 30 rows, 0 in window (cached)
titlewalk notices page 70/1841: 30 rows, 0 in window (cached)
titlewalk notices page 71/1841: 30 rows, 0 in window (cached)
titlewalk notices page 72/1841: 30 rows, 0 in window (cached)
titlewalk notices page 73/1841: 30 rows, 0 in window (cached)
titlewalk notices page 74/1841: 30 rows, 2 in window (cached)
titlewalk notices page 75/1841: 30 rows, 1 in window (cached)
titlewalk notices page 76/1841: 30 rows, 1 in window (cached)
titlewalk notices page 77/1841: 30 rows, 2 in window (cached)
titlewalk notices page 78/1841: 30 rows, 3 in window (cached)
titlewalk notices page 79/1841: 30 rows, 1 in window (cached)
titlewalk notices page 80/1841: 30 rows, 4 in window (cached)
titlewalk notices page 81/1841: 30 rows, 0 in window (cached)
titlewalk notices page 82/1841: 30 rows, 2 in window (cached)
titlewalk notices page 83/1841: 30 rows, 2 in window (cached)
titlewalk notices page 84/1841: 30 rows, 2 in window (cached)
titlewalk notices page 85/1841: 30 rows, 3 in window (cached)
titlewalk notices page 86/1841: 30 rows, 1 in window (cached)
titlewalk notices page 87/1841: 30 rows, 0 in window (cached)
titlewalk notices page 88/1841: 30 rows, 0 in window (cached)
titlewalk notices page 89/1841: 30 rows, 1 in window (cached)
titlewalk notices page 90/1841: 30 rows, 2 in window (cached)
titlewalk notices page 91/1841: 30 rows, 0 in window (cached)
titlewalk notices page 92/1841: 30 rows, 0 in window (cached)
titlewalk notices page 93/1841: 30 rows, 1 in window (cached)
titlewalk notices page 94/1841: 30 rows, 0 in window (cached)
titlewalk notices page 95/1841: 30 rows, 0 in window (cached)
titlewalk notices page 96/1841: 30 rows, 4 in window (cached)
titlewalk notices page 97/1841: 30 rows, 1 in window (cached)
titlewalk notices page 98/1841: 30 rows, 0 in window (cached)
titlewalk notices page 99/1841: 30 rows, 0 in window (cached)
titlewalk notices page 100/1841: 30 rows, 0 in window (cached)
titlewalk notices page 101/1841: 30 rows, 0 in window (cached)
titlewalk notices page 102/1841: 30 rows, 3 in window (cached)
titlewalk notices page 103/1841: 30 rows, 0 in window (cached)
titlewalk notices page 104/1841: 30 rows, 0 in window (cached)
titlewalk notices page 105/1841: 30 rows, 0 in window (cached)
titlewalk notices page 106/1841: 30 rows, 0 in window (cached)
titlewalk notices page 107/1841: 30 rows, 3 in window (cached)
titlewalk notices page 108/1841: 30 rows, 0 in window (cached)
titlewalk notices page 109/1841: 30 rows, 2 in window (cached)
titlewalk notices page 110/1841: 30 rows, 0 in window (cached)
titlewalk notices page 111/1841: 30 rows, 0 in window (cached)
titlewalk notices page 112/1841: 30 rows, 0 in window (cached)
titlewalk notices page 113/1841: 30 rows, 2 in window (cached)
titlewalk notices page 114/1841: 30 rows, 0 in window (cached)
titlewalk notices page 115/1841: 30 rows, 2 in window (cached)
titlewalk notices page 116/1841: 30 rows, 0 in window (cached)
titlewalk notices page 117/1841: 30 rows, 3 in window (cached)
titlewalk notices page 118/1841: 30 rows, 0 in window (cached)
titlewalk notices page 119/1841: 30 rows, 0 in window (cached)
titlewalk notices page 120/1841: 30 rows, 0 in window (cached)
titlewalk notices page 121/1841: 30 rows, 0 in window (cached)
titlewalk notices page 122/1841: 30 rows, 0 in window (cached)
titlewalk notices page 123/1841: 30 rows, 0 in window (cached)
titlewalk notices page 124/1841: 30 rows, 0 in window (cached)
titlewalk notices page 125/1841: 30 rows, 1 in window (cached)
titlewalk notices page 126/1841: 30 rows, 2 in window (cached)
titlewalk notices page 127/1841: 30 rows, 0 in window (cached)
titlewalk notices page 128/1841: 30 rows, 0 in window (cached)
titlewalk notices page 129/1841: 30 rows, 0 in window (cached)
titlewalk notices page 130/1841: 30 rows, 0 in window (cached)
titlewalk notices page 131/1841: 30 rows, 2 in window (cached)
titlewalk notices page 132/1841: 30 rows, 6 in window (cached)
titlewalk notices page 133/1841: 30 rows, 0 in window (cached)
titlewalk notices page 134/1841: 30 rows, 4 in window (cached)
titlewalk notices page 135/1841: 30 rows, 0 in window (cached)
titlewalk notices page 136/1841: 30 rows, 1 in window (cached)
titlewalk notices page 137/1841: 30 rows, 0 in window (cached)
titlewalk notices page 138/1841: 30 rows, 4 in window (cached)
titlewalk notices page 139/1841: 30 rows, 3 in window (cached)
titlewalk notices page 140/1841: 30 rows, 4 in window (cached)
titlewalk notices page 141/1841: 30 rows, 0 in window (cached)
titlewalk notices page 142/1841: 30 rows, 3 in window (cached)
titlewalk notices page 143/1841: 30 rows, 2 in window (cached)
titlewalk notices page 144/1841: 30 rows, 0 in window (cached)
titlewalk notices page 145/1841: 30 rows, 0 in window (cached)
titlewalk notices page 146/1841: 30 rows, 1 in window (cached)
titlewalk notices page 147/1841: 30 rows, 6 in window (cached)
titlewalk notices page 148/1841: 30 rows, 0 in window (cached)
titlewalk notices page 149/1841: 30 rows, 0 in window (cached)
titlewalk notices page 150/1841: 30 rows, 0 in window (cached)
titlewalk notices page 151/1841: 30 rows, 0 in window (cached)
titlewalk notices page 152/1841: 30 rows, 0 in window (cached)
titlewalk notices page 153/1841: 30 rows, 0 in window (cached)
titlewalk notices page 154/1841: 30 rows, 0 in window (cached)
titlewalk notices page 155/1841: 30 rows, 0 in window (cached)
titlewalk notices page 156/1841: 30 rows, 0 in window (cached)
titlewalk notices page 157/1841: 30 rows, 0 in window (cached)
titlewalk notices page 158/1841: 30 rows, 0 in window (cached)
titlewalk notices page 159/1841: 30 rows, 0 in window (cached)
titlewalk notices page 160/1841: 30 rows, 0 in window (cached)
titlewalk notices page 161/1841: 30 rows, 0 in window (cached)
titlewalk notices page 162/1841: 30 rows, 0 in window (cached)
titlewalk notices page 163/1841: 30 rows, 0 in window (cached)
titlewalk notices page 164/1841: 30 rows, 0 in window (cached)
titlewalk notices page 165/1841: 30 rows, 0 in window (cached)
titlewalk notices page 166/1841: 30 rows, 0 in window (cached)
titlewalk notices page 167/1841: 30 rows, 0 in window (cached)
titlewalk notices page 168/1841: 30 rows, 0 in window (cached)
titlewalk notices page 169/1841: 30 rows, 0 in window (cached)
titlewalk notices page 170/1841: 30 rows, 0 in window (cached)
titlewalk notices page 171/1841: 30 rows, 0 in window (cached)
titlewalk notices page 172/1841: 30 rows, 1 in window (cached)
titlewalk notices page 173/1841: 30 rows, 0 in window (cached)
titlewalk notices page 174/1841: 30 rows, 0 in window (cached)
titlewalk notices page 175/1841: 30 rows, 0 in window (cached)
titlewalk notices page 176/1841: 30 rows, 0 in window (cached)
titlewalk notices page 177/1841: 30 rows, 0 in window (cached)
titlewalk notices page 178/1841: 30 rows, 0 in window (cached)
titlewalk notices page 179/1841: 30 rows, 0 in window (cached)
titlewalk notices page 180/1841: 30 rows, 0 in window (cached)
titlewalk notices page 181/1841: 30 rows, 0 in window (cached)
titlewalk notices page 182/1841: 30 rows, 0 in window (cached)
titlewalk notices page 183/1841: 30 rows, 0 in window (cached)
titlewalk notices page 184/1841: 30 rows, 0 in window (cached)
titlewalk notices page 185/1841: 30 rows, 0 in window (cached)
titlewalk notices page 186/1841: 30 rows, 0 in window (cached)
titlewalk notices page 187/1841: 30 rows, 0 in window (cached)
titlewalk notices page 188/1841: 30 rows, 0 in window (cached)
titlewalk notices page 189/1841: 30 rows, 0 in window (cached)
titlewalk notices page 190/1841: 30 rows, 0 in window (cached)
titlewalk notices page 191/1841: 30 rows, 0 in window (cached)
titlewalk notices page 192/1841: 30 rows, 0 in window (cached)
titlewalk notices page 193/1841: 30 rows, 0 in window (cached)
titlewalk notices page 194/1841: 30 rows, 0 in window (cached)
titlewalk notices page 195/1841: 30 rows, 0 in window (cached)
titlewalk notices page 196/1841: 30 rows, 0 in window (cached)
titlewalk notices page 197/1841: 30 rows, 0 in window (cached)
titlewalk notices page 198/1841: 30 rows, 0 in window (cached)
titlewalk notices page 199/1841: 30 rows, 0 in window (cached)
titlewalk notices page 200/1841: 30 rows, 0 in window (cached)
titlewalk notices page 201/1841: 30 rows, 0 in window (cached)
titlewalk notices page 202/1841: 30 rows, 0 in window (cached)
titlewalk notices page 203/1841: 30 rows, 6 in window (cached)
titlewalk notices page 204/1841: 30 rows, 0 in window (cached)
titlewalk notices page 205/1841: 30 rows, 0 in window (cached)
titlewalk notices page 206/1841: 30 rows, 0 in window (cached)
titlewalk notices page 207/1841: 30 rows, 2 in window (cached)
titlewalk notices page 208/1841: 30 rows, 1 in window (cached)
titlewalk notices page 209/1841: 30 rows, 1 in window (cached)
titlewalk notices page 210/1841: 30 rows, 4 in window (cached)
titlewalk notices page 211/1841: 30 rows, 5 in window (cached)
titlewalk notices page 212/1841: 30 rows, 3 in window (cached)
titlewalk notices page 213/1841: 30 rows, 1 in window (cached)
titlewalk notices page 214/1841: 30 rows, 0 in window (cached)
titlewalk notices page 215/1841: 30 rows, 0 in window (cached)
titlewalk notices page 216/1841: 30 rows, 5 in window (cached)
titlewalk notices page 217/1841: 30 rows, 1 in window (cached)
titlewalk notices page 218/1841: 30 rows, 0 in window (cached)
titlewalk notices page 219/1841: 30 rows, 1 in window (cached)
titlewalk notices page 220/1841: 30 rows, 0 in window (cached)
titlewalk notices page 221/1841: 30 rows, 2 in window (cached)
titlewalk notices page 222/1841: 30 rows, 0 in window (cached)
titlewalk notices page 223/1841: 30 rows, 0 in window (cached)
titlewalk notices page 224/1841: 30 rows, 0 in window (cached)
titlewalk notices page 225/1841: 30 rows, 0 in window (cached)
titlewalk notices page 226/1841: 30 rows, 0 in window (cached)
titlewalk notices page 227/1841: 30 rows, 2 in window (cached)
titlewalk notices page 228/1841: 30 rows, 4 in window (cached)
titlewalk notices page 229/1841: 30 rows, 1 in window (cached)
titlewalk notices page 230/1841: 30 rows, 0 in window (cached)
titlewalk notices page 231/1841: 30 rows, 0 in window (cached)
titlewalk notices page 232/1841: 30 rows, 1 in window (cached)
titlewalk notices page 233/1841: 30 rows, 5 in window (cached)
titlewalk notices page 234/1841: 30 rows, 3 in window (cached)
titlewalk notices page 235/1841: 30 rows, 1 in window (cached)
titlewalk notices page 236/1841: 30 rows, 0 in window (cached)
titlewalk notices page 237/1841: 30 rows, 3 in window (cached)
titlewalk notices page 238/1841: 30 rows, 2 in window (cached)
titlewalk notices page 239/1841: 30 rows, 3 in window (cached)
titlewalk notices page 240/1841: 30 rows, 0 in window (cached)
titlewalk notices page 241/1841: 30 rows, 1 in window (cached)
titlewalk notices page 242/1841: 30 rows, 0 in window (cached)
titlewalk notices page 243/1841: 30 rows, 0 in window (cached)
titlewalk notices page 244/1841: 30 rows, 1 in window (cached)
titlewalk notices page 245/1841: 30 rows, 0 in window (cached)
titlewalk notices page 246/1841: 30 rows, 0 in window (cached)
titlewalk notices page 247/1841: 30 rows, 0 in window (cached)
titlewalk notices page 248/1841: 30 rows, 0 in window (cached)
titlewalk notices page 249/1841: 30 rows, 0 in window (cached)
titlewalk notices page 250/1841: 30 rows, 0 in window (cached)
titlewalk notices page 251/1841: 30 rows, 0 in window (cached)
titlewalk notices page 252/1841: 30 rows, 0 in window (cached)
titlewalk notices page 253/1841: 30 rows, 0 in window (cached)
titlewalk notices page 254/1841: 30 rows, 0 in window (cached)
titlewalk notices page 255/1841: 30 rows, 0 in window (cached)
titlewalk notices page 256/1841: 30 rows, 0 in window (cached)
titlewalk notices page 257/1841: 30 rows, 0 in window (cached)
titlewalk notices page 258/1841: 30 rows, 0 in window (cached)
```
