# Replication guide

## From inputs to results

Run [reproduce.R](reproduce.R) from the project directory. Files ending in `.csv.gz` are gzip-compressed CSVs and can be read directly by R's `readr::read_csv`. All files use UTF-8. Years are inclusive. A blank country indicates an unresolved affiliation. Country codes follow the two-letter labels in [countries.csv](data/countries.csv).

| Tables | Starting point | Calculation |
|---|---|---|
| 1, 2, 4 | Regular articles, author positions and journal membership | [Journal panels](scripts/journals.R) count distinct papers and sum fractional credit. [Main tables](scripts/main.R) join the different sets. |
| 3, S36 | Accepted country–article pairs | Average domestic, foreign and unresolved shares over papers, each of weight one. |
| 5, S25, S27–S29 | National records, thresholds and incidence flags | [Citations](scripts/citations.R) computes weighted shares, country ranks and 499-draw intervals for the specified periods. |
| S1–S4 | Journal rules, original affiliation coverage, final review decisions and before/after totals | [Basic appendix tables](scripts/appendix_basics.R) tabulate journal eligibility, coverage, the two decision panels and the change in South African counts. |
| S5–S6 | Earlier sample flow and missingness summaries | [Earlier comparisons](scripts/legacy.R) preserves the original printed precision. These two descriptive tables use the earlier sample. |
| S7–S9 | QS subject scores, ranks and bands | [Rankings](scripts/rankings.R) counts institutions. The basic appendix script estimates subject weights by regression without an intercept and computes medians. |
| S10–S13, S22–S24, S26 | Portfolio labels, weights, validation samples and macroeconomic covariates | [Accuracy](scripts/accuracy.R), [field mix](scripts/field_mix.R), [model](scripts/model.R) and [correction](scripts/correction.R). S10 is the classification rubric, supplied verbatim. |
| S14–S17, S33–S34, S40 | Education, doctoral destinations, concentration, repeat counts and cohort-matched draws | [Panel tables](scripts/appendix_panels.R) and journal panels. Individual career histories are held out. The 999 draw-level counts reproduce the Chilean intervals. |
| S18–S20, S35 | Doctoral counts and journal-by-period network cells | Weight both groups by South Africa's distribution over the 12 shared cells. Distinct author counts are supplied separately because authors repeat across cells. |
| S21, S41 | Period and topic totals, country–article shares | Pool periods by article count. Assign unresolved addresses first abroad and then at home for the domestic-share bounds. |
| S30–S32, S37–S38 | First countries before and after review, journals and years | Use fixed high-coverage sets for growth. Replace RDE with WBER for the alternative development comparison and recalculate the rank bounds. |
| S39 | Matched authors and fractional contribution by definition | Divide matched totals by the corresponding population. The journal breakdown also supports the exclusion of JAE. |
| S42 | Annual country panel, 2008–2024 | [Firm research](scripts/firms.R) fits the fixed effects, event study, synthetic control and placebo comparisons. |
| S43 | Coded paragraphs and earlier research shares | [Policy comparison](scripts/policy.R) first averages paragraphs within a speech, then gives each speech equal weight. |

[Appendix formatting](scripts/appendix_models.R) and [shared formatting](scripts/format.R) turn estimates into LaTeX. The [table index](data/tables.csv) records the order and numeric fingerprints of all files. The [Python checker](scripts/verify.py) compares ordered numeric tokens in ampersand-delimited rows. It also reconstructs majority decisions for the single-choice validation labels.

## Units, joins and weights

### Journal and authorship records

- `articles.csv.gz` contains one regular article per `work`, a journal `key` and publication year. Join `journals.csv` on `key`. The journal rule in `journal_rule.csv` uses the October 2026 RePEc ranking and coverage checks. The Top 50 definition includes 44 eligible journals. JDE belongs to both the headline and development panels.
- `affiliations.csv.gz` is keyed by `work, slot`. A slot is a position within the article. Use `first_cc` for the final first workplace and `original_first_cc` for metadata before adjudication. Credit per slot is 1 divided by `n_authors`, including unresolved positions. The global article denominator comes from the article file.
- `decisions.csv` records the mechanical suggestion and final decision for 224 original and 230 additional positions. In `affiliation_votes.csv`, panels 1 and 2 correspond to panels A and B. The slot key joins the work identifier and position with two colons. The three outcomes distinguish South Africa first, South Africa listed later, and no South African affiliation.
- `study_articles.csv` gives the three location shares for each included study and target country. An author's workplace is separate from the country being studied. The five comparator screens' agreement counts are in `summary/A9_coder_agreement.csv`.

### National portfolio and validation

- `portfolio.csv.gz` holds 139,291 main classifications and 200 pilot records. A record represents a country and article. The same article can enter more than one national portfolio. `rec_id` links validation labels. `doc_id` identifies the publication. `bin` is a five-year period with 2025 recorded separately.
- Apply `in_scope`, positive `w` and `econ_status == "core"` to retain 7,264 South African and 65,596 comparator observations. The comparator weight combines the sampling expansion factor and the domestic first-affiliation fraction. South Africa uses the domestic fraction alone. `retrieval.csv` supplies pre-classification population and retrieval counts.
- `jel_primary` and `method_primary` are single-choice codes. Semicolons separate multiple subfields and data types. See [S10](data/fixed/tab_codebook.tex) for definitions. `headline.csv` selects the 21 validation comparisons. `wdi.csv` supplies World Development Indicators GDP per capita at constant purchasing power and population for the period averages.
- Each validation round includes 100 South African and 200 comparator records. `validation_votes.csv` gives each model's labels. `fm_val_consensus.csv` and `fm_val2_consensus.csv` contain the agreed labels. The analysis retains the published convention of a zero numerator correction when there is no primary-label majority. The core denominator is adjusted separately.
- `estimates/` contains the model summaries used in the fast run. A1 is the full sample, A3 excludes finance and A4b applies the two-sided correction. Bootstrap intervals use fixed seeds, 73 for field and method estimates and 7405 for joint validation and country resampling.

### Citations and sources

- `national.csv.gz` supplies national article weights, country, year and citation count through 2020. `thresholds.csv` gives the yearly world citation cutoffs. Count papers at or above each cutoff. The calculation includes uncited papers in national output.
- `incidence.csv.gz` is restricted to cited papers from 2011–2020. `wid` is the short OpenAlex work identifier. `core_cited` means a paper has at least one Top 30 citation. `noncore` excludes papers themselves published in that set. The finance sensitivity uses only records with a matched primary JEL code.
- `citing_counts.csv` supplies the 98 South African batches for the 52.4% citing-field calculation. Counts deduplicate within each batch. The historical batch comparison assigns bins beginning in 2010 or later to the later period. Table 5 instead uses each cited paper's publication year.

### Other inputs and interpretation

- `summary/` holds aggregate inputs for the panels identified above. `legacy_*.csv` preserves S5–S6. The header files and `policy_counts.tex` keep the earlier table layout and sample labels.
- `doctorates.csv` limits origin to school or undergraduate education. The broader S14 education census also counts other education stages. The network files give counts of earlier ties under two publication-history definitions. `draws.csv` gives counts of repeat entrants by scope and draw. `overlap.csv` and `development_overlap.csv` supply the research overlap denominators and journal totals.
- The QS subject extracts retain the scores needed for S7–S9 and names used in the tables. The two university CSVs contain overall QS and Times Higher Education counts and South African campus ranks. **S9 sensitivity** — the submitted Economics median includes 164 comparator institutions. Matching Türkiye to Turkey adds 11. The script also writes `build/S9_all_peers.csv` with 175 institutions. The academic reputation median changes from 51.5 to 51.9 and the citations-per-paper median still rounds to 73.5. The comparisons in the main text are unchanged.
- `firm_panel.csv` contains country-year topic shares. `policy.csv.gz` holds 7,496 paragraph classifications from 65 addresses. `policy_research.csv` supplies the three earlier research benchmarks. `demographics.csv` contains only the published 19-journal aggregate.
- The records derive from OpenAlex and Crossref, the RePEc journal ranking, QS and Times Higher Education, World Development Indicators, South African government addresses and the author's coded research data. The release provides replication inputs at the level used in the tables. It omits source documents, provider credentials and person-level demographic information.
