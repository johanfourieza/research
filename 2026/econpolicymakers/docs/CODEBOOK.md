# Codebook

All files are UTF-8 encoded CSV with a single header row. Missing values are empty strings.

## data/frame/frame.csv

The Government Gazette sampling frame. One row per draft policy published for public comment in the window (1 July 2025 – 30 June 2026).

| Variable | Type | Description |
|---|---|---|
| `frame_id` | string | Unique id for the frame entry. |
| `gazette_no` | string | Government Gazette number. |
| `gazette_date` | date | Date of publication (YYYY-MM-DD). |
| `department` | string | Issuing national department or entity. |
| `title` | string | Short title of the draft policy/bill/regulation. |
| `comment_close` | date | Closing date for public comment. |
| `pages` | integer | Length of the gazetted document. |
| `stakes_band` | string | Ex-ante stakes tier (see protocol §2). |
| `stakes_note` | string | Basis for the stakes band (rand figure or scope). |
| `economic_visibility` | string | "direct", "sectoral", or "not_obvious" — how visibly the policy's subject is labelled economic (protocol §1). Not a stakes measure. |
| `selected` | integer | 1 if drawn into the reviewed sample, else 0. |
| `benchmark` | string | "procurement", "aipolicy", or empty. |

## data/reviews/<policy_id>/ (panel outputs)

The panel review of one sampled policy produces, per policy:
- `scoping.json` — the scoping output: policy summary and the panel (subfields convened, with reasons). Conforms to the panel block of `aggregated_schema.json`.
- `<subfield>.json` — one file per convened specialist, conforming to `instrument/specialist_schema.json`.
- `../<policy_id>_review.json` — the aggregated review, conforming to `instrument/aggregated_schema.json`.

## data/reviews/<policy_id>_flags.csv

The aggregated flags flattened by `pipeline.R`. One row per flag.

| Variable | Type | Description |
|---|---|---|
| `flag_id` | string | Unique id for the flag. |
| `policy_id` | string | Links to `frame.csv` (`frame_id`). |
| `provision` | string | The clause/section flagged. |
| `subfields` | string | Semicolon-separated palette ids of the specialists that raised it. |
| `method` | string | One of the eight economic methods (see `instrument/methods.md`). |
| `claim` | string | The economic concern, one sentence. |
| `mechanism` | string | Why the concern follows. |
| `evidence` | string | Supporting literature (full citations; empty if theoretical). |
| `evidence_strength` | string | strong / moderate / suggestive / theoretical. |
| `disagreement` | string | Where economists would reasonably differ. |
| `direction` | string | Over- or under-provision implied. |
| `n_subfields` | integer | Number of independent specialists that raised the flag. |

## data/reviews/<policy_id>_disagreements.csv

Provisions on which the panel reached opposing conclusions (the most valued output). One row per position.

| Variable | Type | Description |
|---|---|---|
| `policy_id` | string | Links to `frame.csv`. |
| `provision` | string | The contested provision. |
| `subfield` | string | Palette id holding the position. |
| `position` | string | The position, one or two sentences. |

## data/reviews/citation_audit.csv

Citation verification log (protocol §4). One row per citation appearing in any review.

| Variable | Type | Description |
|---|---|---|
| `flag_id` | string | Flag the citation supports. |
| `citation` | string | The cited work as it appears in the review. |
| `resolves` | string | yes / no — does the work exist as cited. |
| `claim_supported` | string | yes / no / partial — does it support the flag's claim. |
| `action` | string | Resolution taken (kept / corrected / flag removed). |

## data/ratings/ratings_long.csv

Blind panel ratings (protocol §5). One row per flag × rater.

| Variable | Type | Description |
|---|---|---|
| `flag_id` | string | Links to the review. |
| `rater_id` | string | Anonymised rater id. |
| `rater_field` | string | micro / macro / public / development. |
| `valid` | string | yes / partly / no. |
| `important` | string | yes / minor / no. |
| `novel` | string | yes / no / unsure. |
| `note` | string | Optional free text. |

## data/analysis/*.csv

Analysis-ready datasets built by `pipeline.R` from the above (validation metrics, recall checklist, calibration inputs). Documented inline in the pipeline.

## Files added 2026-09-02 (survey results and revision)

### survey/responses/set_[A-E].csv
Raw Google Forms exports, one per pool (25 rows in total). Columns: Timestamp; consent; primary and secondary field; comprehension check; then for each of the 12 items `EFnn (1)`..`EFnn (6)` = validity (Valid / Not supported / Outside scope / Can't judge), confidence (High / Moderate / Low), mechanism (Yes / Partly / No / Can't judge), importance (Should address / Minor / Not worth addressing / N/A), method-required (Yes / No / Unsure), optional comment; then the open "What is missing?" and "What do you think this study is trying to find out?" items. No identifying data.

### data/analysis/ratings_wide.csv
One row per rater x concern (300 rows). `rater_id` (pool letter + index), `flag_id` (logical EFnn), `source` (ai / human / control_pos / control_neg), `policy_id`, `method`, `economic_visibility`, the five ratings, binary recodes (`valid_bin`, `cant_bin`, `scope_bin`, `notsup_bin`, `mech_yes`, `should_bin`, `method_bin`), `conf_num`, `field` (cleaned rater field), `disengaged` (>= 10 of 12 Can't judge).

### data/analysis/raters.csv
One row per rater: pool, timestamp, raw and cleaned fields, comprehension pass, free text, `n_cant`, `share_valid`, control answers, `disengaged`.

### data/analysis/flags_all.csv, panels_all.csv, evidence_all.csv
Flattened aggregated reviews of the 16 policies: one row per retained flag (`flag_key` = policy_id:index, 1-based), per convened specialist, and per attached citation (`rated` marks the 46 survey flags).

### data/analysis/recall_aipolicy_v2.csv, recall_procurement_v2.csv
Coding of the panel-run outputs against the pre-coded expert-critique checklists (`surfaced` = yes / partial / no, with the matched flags and a note). `*_extra.txt` list concerns the panel raised that the critique did not.

### data/analysis/second_provider_match.csv
For each of the 26 Opus merged flags on capital_flow_2026, pie_2026 and renal_dialysis_2026: whether the GPT-5.6 specialists raised the same concern (`match` = full / partial / none) and which GPT flags (subfield:index).

### data/reviews/citation_audit.csv
Final verdict per audited citation (32 bibliography entries + 81 distinct citations attached to rated flags) from the two-method /kris audit, with human adjudication notes. Detailed evidence in `data/analysis/kris/`.

### data/frame/frame_2025_2026.csv
gov.za document-index enumeration, 1 July 2025 to 30 June 2026 (1,975 rows): title, item URL, document date, gazette and notice numbers, comment-closing date, listing source, `comments_invited` (keyword rule), `instrument_type` (draft_bill / draft_regulations / draft_policy_or_white_paper / notice_other). Method and caveats in `frame_2025_2026_summary.md`.

### output/tables/val_params.csv
Every headline validation statistic used in the manuscript (name, value), written by `code/02_validation.R`.
