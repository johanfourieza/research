# Economics for policymakers: replication and data package

Replication data and code for:

> Fourie, J. and Welker, Z. (2026). Economics for policymakers: How AI can strengthen policymaking in South Africa. Manuscript submitted to Development Southern Africa.

Repository: https://github.com/johanfourieza/research/tree/main/2026/econpolicymakers

The paper runs a structured economic review of 16 South African draft policies published for public comment between 1 July 2025 and 30 June 2026. A large language model convenes a panel of economic subfield specialists for each policy, each specialist reviews the full policy text independently, and an aggregation step merges their concerns. A blind panel of 25 South African economists then rated a sample of the resulting concerns alongside concerns written by four human economists and positive and negative controls. This package contains the sampling frame, the policy manifest, every model output, the citation audits, the anonymised ratings, the analysis datasets, the frozen review instrument, the code, and the tables and figures.

## Contents

```
econpolicymakers/
├── README.md                     this file
├── LICENSE                       CC BY 4.0
├── scripts/
│   ├── build_release.R           rebuilds this package from the authors' working folder
│   └── load_data.R               loads every CSV and the final reviews into R
├── instrument/                   frozen review instrument (v2, frozen 2026-08-05)
│   ├── instrument.md             overview of the panel-of-specialists design
│   ├── subfields.md, methods.md  subfield palette (JEL-anchored) and the eight economic methods
│   ├── scoping_prompt.md, specialist_prompt.md, aggregation_prompt.md
│   ├── specialist_schema.json, aggregated_schema.json
│   ├── run_config.md             model, settings, dates, costs and amendments log
│   └── pilot_findings.md, v2_pilot_findings_2026-08-05.md
├── data/
│   ├── frame/                    sampling frame
│   │   ├── frame_2025_2026.csv   gov.za document-index enumeration (1,975 rows)
│   │   ├── frame_2025_2026_summary.md
│   │   ├── frame.csv, frame_notes.md   preliminary hand-built frame (historical)
│   ├── raw/policies/
│   │   ├── source_manifest.csv   the 17 reviewed instruments: title, department, publication
│   │   │                         date, gazette and notice numbers, comment deadline, source URLs
│   │   └── policy_metadata_overrides.json
│   ├── reviews/                  model outputs
│   │   ├── expanded/             final aggregated review per policy (16 JSON files)
│   │   ├── expanded_benchmark/   final review of the procurement recall benchmark
│   │   ├── expanded_raw/<policy>/        scoping output and one parsed file per specialist
│   │   ├── expanded_raw_benchmark/       the same for the procurement benchmark
│   │   ├── expanded_run/, expanded_run_benchmark/   Message Batches API results (JSONL),
│   │   │                         run state, batch ids, token counts and ingestion logs
│   │   ├── second_provider/      GPT specialist re-run on three policies: parsed JSON,
│   │   │                         raw final message, prompts, run_log.csv, run_record.md
│   │   ├── pilot_v2/, pie_2026/  instrument pilot outputs (2026-08-05 and earlier)
│   │   ├── aipolicy_review.json, pie_2026_review.json   superseded v1/v2 pilot reviews
│   │   ├── citation_audit.csv    final verdict per audited citation
│   │   ├── expanded_flag_audit.csv, release_sample_source_check.csv   audit of the 180 retained
│   │   │                         flags and of the source anchors of the 46 rated flags
│   ├── ratings/
│   │   ├── controls.json         positive and negative control concerns
│   │   ├── ai_presentation_overrides.json
│   │   └── human_flags/          concerns written by four economists (econ_1, 2, 4, 5),
│   │                             presentation edits applied for blinding, JSON template
│   └── analysis/                 analysis-ready datasets
│       ├── ratings_long.csv      one row per rater x concern x rating dimension (1,500)
│       ├── ratings_wide.csv      one row per rater x concern (300) with recodes
│       ├── raters.csv            one row per rater (25): form, field, engagement
│       ├── freetext_coding.csv   category codes of open answers (no text)
│       ├── flags_all.csv, panels_all.csv, evidence_all.csv   flattened reviews
│       ├── recall_*.csv, recall_*_extra.txt   coverage of prior expert critiques
│       ├── second_provider_match.csv, second_provider_only_gpt.txt
│       ├── kris_all.bib, rated_flag_citations.bib   references put through the citation audit
│       ├── kris/                 two-model citation-verification report, scorecard,
│       │                         adjudication, chimeric references, full reconciliation
│       └── evidence_audit_2026_09_09/   citation-support ledger and human-comparison audit
├── survey/
│   ├── survey_questionnaire.pdf  the rating instrument
│   ├── consent_form_v2.pdf       the electronic informed-consent statement
│   └── expanded_flags_for_rating.csv   item key: survey item id -> concern, policy, source
├── docs/
│   ├── protocol.md               pre-specified design
│   ├── protocol_amendment_2026-08-04.md, protocol_amendment_2026-08-05_five_pool_release.md
│   ├── CODEBOOK.md               variable definitions
│   └── recall_benchmarks/        pre-coded expert-critique checklists
├── code/                         analysis code (R) and model runners (Node.js, Python)
├── paper/figures/                TikZ sources of the diagram figures
└── output/
    ├── tables/                   every table (CSV and LaTeX) and val_params.csv
    └── figures/                  every figure (PDF and PNG)
```

Variable definitions are in `docs/CODEBOOK.md`. The codebook refers in places to `survey/responses/`, which is not part of this package (see Ethics and anonymity below).

## Models and versions

| Role | Model | Access | Date |
|---|---|---|---|
| Primary reviewer (scoping, 128 specialist reviews, aggregation; 16 policies) | Claude Opus 4.8 (`claude-opus-4-8`), Anthropic | Message Batches API, API version 2023-06-01; sampling parameters omitted; adaptive thinking disabled; no tools | 2026-08-05 |
| Recall benchmark run (procurement regulations) | Claude Opus 4.8 (`claude-opus-4-8`) | Message Batches API, same settings | 2026-09-02 |
| Second provider (specialist stage only; capital_flow_2026, pie_2026, renal_dialysis_2026) | OpenAI `gpt-5.6-sol`, reasoning effort high | Codex CLI 0.152.0, `codex exec`, read-only sandbox | 2026-09-02 |

Token limits, costs, batch ids and every deviation are recorded in `instrument/run_config.md`, `data/reviews/expanded_run/state.json` and `data/reviews/second_provider/run_record.md`. The second-provider run record refers to per-call event streams (`*.events.jsonl`) and stderr files; these are not included, because `run_log.csv` already holds the thread ids and token counts they contain.

## How the files map to the paper

| Paper element | Output file | Produced by | Main inputs |
|---|---|---|---|
| Study design diagram | `output/figures/fig_study_design.pdf` | `paper/figures/fig_study_design.tex` | count macros in `output/tables/fig_counts_*.tex` |
| Policy process diagram | `output/figures/fig_policy_process.pdf` | `paper/figures/fig_policy_process.tex` | none |
| Screening model schema (appendix) | `output/figures/fig1_schema.pdf` | `paper/figures/fig1_schema.tex` | none |
| Sample construction flow (appendix) | `output/figures/fig2_study_flow.pdf` | `paper/figures/fig2_study_flow.tex` | `output/tables/fig_counts_*.tex` |
| Validity by source of concern | `output/figures/fig3_validity_by_source.pdf` | `code/02_validation.R` | `data/analysis/ratings_wide.csv` |
| Validity by policy | `output/figures/fig4_validity_by_policy.pdf` | `code/02_validation.R` | `data/analysis/ratings_wide.csv` |
| Coverage of expert critiques and cross-model agreement | `output/figures/fig5_recall.pdf` | `code/02_validation.R` | `data/analysis/recall_aipolicy_v2.csv`, `recall_procurement_v2.csv`, `second_provider_match.csv` |
| Composition of the rating forms | `output/figures/figA2_rating_forms.pdf` | `code/02_validation.R` | `survey/expanded_flags_for_rating.csv` |
| Specialist fields by policy | `output/figures/figA1_panel_heatmap.pdf` | `code/01_reviews.R` | `data/reviews/expanded/*.json` |
| Table: policy sample and review outputs | `output/tables/tab_policies.tex` | `code/01_reviews.R` | `data/raw/policies/source_manifest.csv`, `data/reviews/expanded/` |
| Table: blind-panel validity by source | `output/tables/tab_validation_headline.tex` | `code/02_validation.R` | `data/analysis/ratings_wide.csv` |
| Table: machine concerns by analytical method | `output/tables/tab_validation_by_method.tex` | `code/02_validation.R` | `data/analysis/ratings_wide.csv` |
| Table: overlap with the 16 economist entries on the eviction bill | typeset in the manuscript | `code/prepare_source_documents.R`, `code/finish_evidence_audit.R` | `data/analysis/evidence_audit_2026_09_09/human_coverage.csv` |
| Every validation statistic quoted in the text | `output/tables/val_params.csv` | `code/02_validation.R` | `data/analysis/ratings_wide.csv` |
| Citation verification | `data/reviews/citation_audit.csv`, `data/analysis/kris/REPORT.md` | two-model audit (`code/build_kris_*.py`) | `data/analysis/kris_all.bib` |
| Illustrative calibration | `output/tables/tab_calibration.tex` | `code/calibration.R` | none |

Figures are identified by file name because figure and table numbers change between manuscript versions.

## Running the code

R 4.5 with tidyverse, jsonlite, kableExtra and modelsummary. From the package root:

```r
source("scripts/load_data.R")   # loads every CSV and the 17 final reviews
```

`code/00_run.R` runs the full pipeline in the authors' working folder. Two of its inputs are not in this package:

1. `code/02_validation.R` starts from the raw Google Forms exports (`survey/responses/set_A.csv` to `set_E.csv`), which contain submission timestamps and are withheld. The files the script derives from those exports (`data/analysis/ratings_long.csv`, `ratings_wide.csv`, `raters.csv`, `freetext_coding.csv`) are included. All later steps of the script (from the section headed "1. Headline precision") use the objects `wide`, `long_all`, `raters` and `comments`, which correspond to `ratings_wide.csv`, `ratings_long.csv`, `raters.csv` and the `comment` rows of `ratings_long.csv`, together with the item key, policy manifest and controls built in the script's first section from files that are included. The released files contain no respondent free text (see below), so the script's coding of open answers cannot be re-run from them; the released `freetext_coding.csv` holds the script's category codes. The script also requires the R packages fixest and irr.
2. `code/01_reviews.R` counts words in the converted policy texts. The policy documents are not redistributed; `data/raw/policies/source_manifest.csv` gives the gov.za URL of each document.

The model runners (`code/run_expanded_reviews.mjs`, `code/run_benchmark_review.mjs`, `code/run_codex_second_provider.py`) read an API key from a local file that is not included. Re-running them produces new model outputs, not the archived ones; the archived outputs are in `data/reviews/`.

## Ethics and anonymity

The blind rating survey received ethics clearance from Stellenbosch University (Project ID 37197). Participation was voluntary and anonymous. The survey collected no names, email addresses, institutions or IP addresses. Respondents are identified only by a form letter and an index (for example `B3`).

The following changes were made to the survey-derived files before release:

The consent form states that the public dataset contains only the ratings and the broad field of economics. The survey-derived files are reduced accordingly:

- `data/analysis/raters.csv`: the submission timestamp, the raw primary-field text, the secondary field and both open answers ("What is missing?" and "What do you think this study is trying to find out?") are removed. The cleaned primary field is kept.
- `data/analysis/ratings_long.csv`: the optional per-concern comment rows are removed; the five rating dimensions remain.
- `data/analysis/freetext_coding.csv`: the verbatim text is removed. Each row keeps the rater id, field, question, concern id and four binary category codes (`code_burden`, `code_onesided`, `code_ideology`, `code_commonsense`).
- `docs/CODEBOOK.md` describes the authors' working files, which also contain `comment`, `missing_text`, `purpose_text` and `text` columns; these columns are not in this package.
- The raw Google Forms exports and the Google Forms links are not released.

The four economists who wrote the human comparison concerns are identified only as `econ1`, `econ2`, `econ4` and `econ5`. None is an author or a survey rater.

## Licence

Creative Commons Attribution 4.0 International (CC BY 4.0). See `LICENSE`. The policy documents listed in the manifest are South African government publications and are not covered by this licence.

## Citation

Fourie, J. and Welker, Z. (2026). Economics for policymakers: How AI can strengthen policymaking in South Africa. Manuscript submitted to Development Southern Africa.
