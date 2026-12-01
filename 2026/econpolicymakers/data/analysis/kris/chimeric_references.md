# Confirmed CHIMERIC references

These references map to a real paper, but the .bib metadata is wrong (mismatched title, authors, year, or DOI). Fix the entry; do not delete.

### `blume1984` — _The Taking of Land: When Should Compensation Be Paid?_
`ref_0013` · final verdict: **CHIMERIC**  (AGREE_CHIMERIC)

**Claude initial** (CHIMERIC, conf=0.7)
- **crossref_title** — `https://api.crossref.org/works?query.title=The%20Taking%20of%20Land%3A%20When%20Should%20Compensation%20Be%20Paid%3F&rows=5` → status [200]; best match title='The Taking of Land: When Should Compensation be Paid?', year=1984, doi=10.2307/1885721  _(metric: title_jaccard=1.0, author_overlap=0.667)_
- **openalex_title** — `https://api.openalex.org/works?search=The%20Taking%20of%20Land%3A%20When%20Should%20Compensation%20Be%20Paid%3F&per-page=5` → status [400]; no match (HTTP 400 from OpenAlex, probably the '?' in the title)  _(metric: n/a)_
- **semantic_scholar_title** — `https://api.semanticscholar.org/graph/v1/paper/search?query=The%20Taking%20of%20Land%3A%20When%20Should%20Compensation%20Be%20Paid%3F&limit=5&fields=title,authors,year,venue,externalIds,citationCount` → status [429, 429, 429]; no match (rate-limited 429 on all attempts)  _(metric: n/a)_
- **crossref_title_best_match** — `https://api.crossref.org/works?query.title=The%20Taking%20of%20Land%3A%20When%20Should%20Compensation%20Be%20Paid%3F&rows=5` → best match 'The Taking of Land: When Should Compensation be Paid?', authors=['Lawrence Blume','Daniel L. Rubinfeld','Perry Shapiro'], year=1984, doi=10.2307/1885721 (QJE). Bib lists third author as 'Shavell, Steven'; CrossRef lists Perry Shapiro. No CrossRef candidate for this title carries Shavell.  _(metric: title_jaccard=1.0, author_overlap=0.667 (2 of 3 last names))_

**Codex initial** (CHIMERIC, conf=0.99)
- **doi_resolution** — `https://academic.oup.com/qje/article-abstract/99/1/71/1903459` → 200 OK; publisher page for DOI 10.2307/1885721 matches title/year/pages but names Perry Shapiro, not Steven Shavell.
  > Lawrence Blume, Daniel L. Rubinfeld, Perry Shapiro
- **venue_plausibility** — `https://www.econbiz.de/Record/the-taking-of-land-when-should-compensation-be-paid-blume-lawrence/10003665477` → 200 OK; ZBW catalogue independently confirms the actual third author and complete volume/issue/pages.
  > Lawrence Blume; Daniel L. Rubinfeld; Perry Shapiro
- **reverse_search** — `https://papers.ssrn.com/sol3/papers.cfm?abstract_id=1024978` → Additional re-check: a Steven Shavell paper cites the target work and lists its actual authors.
  > Lawrence Blume , Daniel L Rubinfeld , Perry Shapiro
- **retraction_watch** — `https://retractionwatch.com/?s=10.2307%2F1885721` → No indexed Retraction Watch result found in title- or DOI-specific searches.

---

### `flagcite046` — _Grzybowski, L. (2005). 'Regulation of mobile telecommunications markets in Europe: Framework and empirical evidence.' Communications & Strategies, and related work on MVNO entry effects on prices._
`ref_0078` · final verdict: **CHIMERIC**  (FINAL_CHIMERIC_CLAUDE_CONCEDED)

**Claude initial** (FAKE, conf=0.55)
- **crossref_title** — `https://api.crossref.org/works?query.title=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&rows=5` → HTTP 200; helper best_title_match='Dynamic Regulation and Entry in Telecommunications Markets: A Policy Framework' (2005, doi=10.2139/ssrn.870263)  _(metric: title_jaccard=0.238, author_overlap=0.0)_
- **openalex_title** — `https://api.openalex.org/works?search=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&per-page=5` → HTTP 200; helper best_title_match='Essays on Competition and Regulation in the Telecommunications Industry' (2014, doi=)  _(metric: title_jaccard=0.091, author_overlap=0.0)_
- **semantic_scholar_title** — `https://api.semanticscholar.org/graph/v1/paper/search?query=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&limit=5&fields=title,authors,year,venue,externalIds,citationCount` → HTTP 429; no candidate matched  _(metric: none)_
- **arxiv_title** → skipped by helper (not a preprint-type entry)  _(metric: n/a)_

**Codex initial** (CHIMERIC, conf=0.97)
- **reverse_search** — `https://ideas.repec.org/a/kap/regeco/v28y2005i1p47-67.html` → Exact-title and author-fragment searches did not locate the claimed title; the matching 2005 Grzybowski work has a different title and venue.
  > Regulation of Mobile Telephony across the European Union: An Empirical Analysis
- **venue_plausibility** — `https://ideas.repec.org/a/kap/regeco/v28y2005i1p47-67.html` → Bibliographic record identifies the real 2005 publication as Journal of Regulatory Economics 28(1), pages 47-67, DOI 10.1007/s11149-005-2355-x—not Communications & Strategies.
  > Journal of Regulatory Economics, Springer, vol. 28(1), pages 47-67, July
- **author_existence** — `https://sites.google.com/view/lukaszgrzybowski/home` → Required re-check: the author's own publication list confirms the real 2005 title and venue and contains no claimed Communications & Strategies item.
  > Regulation of mobile telephony across the European Union: an empirical analysis

**Claude challenge response** (CONCEDE; final=CHIMERIC)
- **refetch_codex_url** — `https://ideas.repec.org/a/kap/regeco/v28y2005i1p47-67.html` → HTTP 200; record matches Codex's quote; page does not mention 'Communications & Strategies' or 'Framework and empirical evidence'
  > Regulation of Mobile Telephony across the European Union: An Empirical Analysis; Lukasz Grzybowski; Journal of Regulatory Economics, vol. 28(1), pages 47-67, 2005; DOI 10.1007/s11149-005-2355-x
- **refetch_codex_url** — `https://sites.google.com/view/lukaszgrzybowski/home` → HTTP 200; Lukasz Grzybowski's personal site (University of Warsaw / University of Cape Town); only 2005 item is the JRE paper; no Communications & Strategies item; no MVNO-entry-and-prices item
  > Regulation of mobile telephony across the European Union: an empirical analysis (2005)
- **doi_resolution** — `https://api.crossref.org/works/10.1007/s11149-005-2355-x` → HTTP 200; DOI resolves to the real JRE paper, not to the claimed title/venue
  > Regulation of Mobile Telephony across the European Union: An Empirical Analysis; Lukasz Grzybowski; Journal of Regulatory Economics; 28(1); 47-67; 2005
- **crossref_bibliographic_search** — `https://api.crossref.org/works?query.bibliographic=Grzybowski%20Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%20Framework%20and%20empirical%20evidence&rows=10` → HTTP 200; 10 results, none with the claimed title and none by Grzybowski in Communications & Strategies
  > closest Grzybowski hits: 'Fixed-to-mobile substitution in the European Union' (Telecommunications Policy, 2014); 'The role of network effects and consumer heterogeneity in the adoption of mobile phones: Evidence from South Africa' (Telecommunications Policy, 2015)
- **openalex_author_filter** — `https://api.openalex.org/works?filter=author.display_name.search:Grzybowski,publication_year:2004-2007&per-page=50&select=title,publication_year,primary_location` → HTTP 429 Too Many Requests; not retrieved; not relied upon

**Codex challenge response** (REFUTE; final=CHIMERIC)
- **refetch_claude_url** — `https://api.crossref.org/works?query.title=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&rows=5` → HTTP 200. Claude's named helper candidate is present, but it is an unrelated de Bijl/Peitz work; the five returned records contain no Grzybowski item, so this noisy-query miss cannot support the FAKE-versus-CHIMERIC threshold call.
  > "title":["Dynamic Regulation and Entry in Telecommunications Markets: A Policy Framework"] ... "author":[{"given":"Paul W.J.","family":"de Bijl"},{"given":"Martin","family":"Peitz"}] ... "DOI":"10.2139/ssrn.870263"
- **refetch_claude_url** — `https://api.openalex.org/works?search=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&per-page=5` → Refetch failed because the API's daily budget was exhausted; Claude's earlier HTTP-200 payload could not be independently reproduced from this endpoint now.
  > {"error":"Rate limit exceeded","message":"Insufficient budget. This request costs $0.001 but you only have $0 remaining. Resets at midnight UTC."}
- **refetch_claude_url** — `https://api.semanticscholar.org/graph/v1/paper/search?query=Grzybowski%2C%20L.%20%282005%29.%20%27Regulation%20of%20mobile%20telecommunications%20markets%20in%20Europe%3A%20Framework%20and%20empirical%20evidence.%27%20Communications%20%26%20Strategies%2C%20and%20related%20work%20on%20MVNO%20entry%20effects%20on%20prices.&limit=5&fields=title,authors,year,venue,externalIds,citationCount` → HTTP 429, reproducing Claude's reported failure; it supplies no candidate evidence for either FAKE or CHIMERIC.
  > {"message": "Too Many Requests. Please wait and try again or apply for a key for higher rate limits. https://www.semanticscholar.org/product/api#api-key-form", "code": "429"}
- **alternative_signal** — `https://api.crossref.org/works/10.1007/s11149-005-2355-x` → HTTP 200. The authoritative DOI metadata confirms the real 2005 Grzybowski source whose author, year, topic, and substantial title wording were altered and combined with a wrong venue in the disputed reference.
  > "title":["Regulation of Mobile Telephony across the European Union: An Empirical Analysis"] ... "author":[{"given":"Lukasz","family":"Grzybowski"}] ... "container-title":["Journal of Regulatory Economics"] ... "published-print":{"date-parts":[[2005,7]]}

---
