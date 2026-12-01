# Proof-of-concept protocol (pre-specified)

This document fixes the empirical design before the reviews are run and before any ratings are collected. Its purpose is to make the proof of concept defensible against three objections: that the policies were cherry-picked, that the outputs were graded by their own authors, and that the reviews contain fabricated evidence. The design is recorded here so that the sampling frame, the selection rule, the review instrument, and the validation procedure are all fixed in advance and archived in the replication package.

Status: **draft protocol — to be frozen at the end of Phase 3** (after the instrument is piloted on the two benchmark policies and before the full sample is drawn). Once frozen, this file is not edited; changes are recorded in a dated amendments log at the bottom.

---

## 1. Sampling frame

**Population.** Every draft policy, bill, or set of regulations published for public comment in the South African Government Gazette in the window **1 July 2025 – 30 June 2026**.

**Source of the frame.** Government Gazette notices (gov.za and the Government Printing Works gazette listings), cross-checked against departmental "invitation for public comment" notices. Each frame entry records: gazette number and date, issuing department, short title, comment-closing date, document length (pages), a stakes proxy (see §2), and an economic-visibility tag (see below).

**Economic-visibility tag.** Each entry is tagged, from its subject alone, as directly economic (for example the Draft Capital Flow Management Regulations), sectorally economic (for example public procurement regulations), or not obviously economic (for example the Prevention of Illegal Eviction and Unlawful Occupation of Land Amendment Bill, immigration regulations). The tag is not a stakes measure; it records how visibly the policy's subject is labelled economic. The paper's claim is that economic *method* adds value across all three categories, because economists reason about incentives, incidence, general-equilibrium effects, and evidence even where the policy's subject is not labelled economic. The sample is drawn to span the three categories so that this claim is demonstrated rather than asserted.

**Frame completeness.** The full enumerated frame is stored at `data/frame/frame.csv`. The count of the frame (the realised value of N over the window) is itself a reported quantity — it is the empirical anchor for the calibration's N.

## 2. Selection rule

The rule, not the authors, selects which policies are reviewed.

- **Stakes proxy.** For each frame entry, assign an ex-ante stakes tier from the policy text alone (before any review): the value of resources the policy directs, reallocates, or governs, banded (e.g. > R10bn/year; R1–10bn; < R1bn; not readily quantifiable). Where a rand figure is not stated, classify by scope (economy-wide / sector-wide / narrow). A policy can be high-stakes without being directly economic: an eviction or immigration rule governs large flows of people, housing, and labour.
- **Selection.** Take **all** frame entries in the top stakes tier. Then stratify the remainder by (issuing department × economic-visibility tag) and draw to reach a target of **10–15 reviewed policies**, with the draw seeded and recorded (`set.seed` value in `pipeline.R`). The stratification on the visibility tag guarantees that the not-obviously-economic category is represented, not crowded out by the fiscal cases.
- **Illustrative spread (subject to the frame and the draw).** The intended breadth spans, for example: the Draft Capital Flow Management Regulations (directly economic — open-economy macro, monetary, finance); public procurement regulations (sectorally economic — procurement, IO, regulation); B-BBEE-related instruments (industrial policy, labour, IO); the PIE eviction amendment (housing, urban, law-and-economics, property rights); immigration regulations (migration, labour, public finance); and land-tenure or expropriation instruments (land, agricultural, development). The final list is whatever the frame and the seeded draw produce; these are the kinds of policy the breadth is meant to reach.
- **Benchmark policies.** The 2026 draft Public Procurement Regulations and the 2026 draft National AI Policy enter automatically if they fall in the window; each has a published expert critique and serves as a recall benchmark (§5). If either falls outside the window it is added as a labelled out-of-frame benchmark and reported separately.

## 3. Review instrument

One structured instrument, applied identically to every sampled policy. Frozen text lives in `instrument/`. It specifies:

- **Economic lenses** (fixed set): allocative efficiency; incentives and behavioural responses; second-order / general-equilibrium effects; distributional incidence; fiscal cost and sustainability; implementation and state capacity; quality of the evidence base.
- **Flag schema.** Every flag is a record with fields: `provision` (the specific clause or section flagged), `lens`, `claim` (the economic concern, one sentence), `mechanism` (why it follows), `evidence` (supporting literature, with full verifiable citations), `evidence_strength` (strong / moderate / suggestive / theoretical), `disagreement` (where economists would reasonably differ), `direction` (does the concern imply the policy over- or under-does something).
- **Fixed configuration.** Exact model name and version, temperature/settings, retrieval configuration, and date of run are recorded in `instrument/run_config.md` and repeated in `data/reviews/` per policy. All prompts and raw outputs are archived verbatim.
- **Model-version discipline.** The paper's claims are about the cost structure and the measured output quality of a *representative frontier model at a fixed date*, not about any model's ceiling. The run config is reported so the exercise is reproducible and datable.

## 4. Citation verification

Every citation in every review is checked before ratings are collected. A citation is valid only if the cited work exists, the authors and year are correct, and the cited claim is actually supported by the work. Verification uses `/kris` plus manual resolution of any flagged item. The verification log (`data/reviews/citation_audit.csv`) records, per citation: review id, cited work, resolves (yes/no), claim-supported (yes/no/partial), action taken. **Any flag whose sole supporting citation fails verification is marked and reported; the hallucination rate is a headline reported number, not a footnote.**

## 5. Validation by blind panel

This section was revised on 2026-07-22, after ethics clearance, to strengthen how δ_A is
identified (amendment logged in §9). The revision follows two literature reads: Willner &
Yanagizawa-Drott (2026), "Verifying the Verifiers", on measuring the reliability of AI policy
evaluation, and the survey-methods literature anchored on Haaland, Roth & Wohlfart (2023).

**What the panel identifies, and what it cannot.** The panel rates only flags the instrument
*emitted*, so it measures the **precision** side of δ_A. It structurally cannot measure recall —
a rater scoring emitted flags can never reveal a flag that should have been raised but was not
(Willner & Yanagizawa-Drott are explicit). Recall is addressed separately (§6, plus the light
"what's missing?" item below), and the paper reports precision and recall as distinct quantities.

**Panel.** At least 24 South African economists (target 30; recruited by Johan; none a co-author,
none a writer of the human-benchmark flags below), spread across microeconomics, macroeconomics,
public economics, and development. Primary and (optional) secondary field are recorded per rater
for the heterogeneity analysis and for field-matched weighting.

**Human-benchmark arm (δ_H).** Four South African economists (non-authors, non-raters), chosen for
applied-policy judgement rather than rank alone, each independently reviewed the PIE eviction Bill
and wrote four flags in the same schema (provision / claim / mechanism). The original target was
five writers; four returned completed forms and the fifth response will not arrive (deviation logged
in §9). The achieved arm contains 16 flags, exactly matching the 16 merged AI flags for the PIE Bill,
and exceeds the two or three writer-clusters initially contemplated. Each writer's anonymised
seniority and field are recorded in the replication package so δ_H is interpretable. The human flags
are presentation-normalised to the same template and blind-mixed with the AI flags, so the same
panel rates both without knowing which is which. The share of human flags rated valid is **δ_H**;
the paper reports δ_A, δ_H and the ratio δ_A/δ_H (the quantity the coverage/scarcity propositions
turn on), the comparison being within-subject because every rater rates both.

**Controls.** Six control items are embedded and excluded from δ_A/δ_H: three **positive** controls
(established-valid economic concerns drawn from the published procurement critique, a policy not in
the rating set) and three **negative** controls (economically incorrect but plausible-sounding
"flags"). One of each appears in every block. The accept-rate on positive versus negative controls
calibrates rater stringency and lets a reader interpret the level of δ_A; the negative controls also
serve as attention checks.

**Administration.** Flags are split across **three content blocks** (each ~20–25 minutes; each block
contains AI, human-benchmark and control flags so the δ_A-vs-δ_H comparison holds within a block).
Each rater completes one block; raters are split evenly across the three, so each flag receives
about ten ratings.
Policy identifiers are stripped from the provision text so raters are blind to which policy a flag
concerns and that any flag came from an AI tool; raters are blind to each other's responses and to
the flags' self-reported evidence-strength and confidence. Each block opens with anchored
definitions, a worked exemplar, and a comprehension check (raters failing it are screened out in
analysis), and closes — after the ratings are locked — with one open "are there important economic
concerns missing?" item (revealing only the policy titles, not the AI origin) and an optional
perceived-purpose item to bound experimenter-demand effects. Built and analysed by
`submission/survey/` (`generate_survey.py`, `build_survey.gs`, `analyze_responses.R`).

**Rating items.** For each flag, the rater records:
- (a) **Validity (4-way)** — Valid / Not-supported (reasoning wrong or overstated) / Outside
  economic-review scope / Can't-judge-from-what's-shown. **δ_A = share "Valid"** (conservative: the
  other three all count against, following Willner & Yanagizawa-Drott's treatment of "unclear").
- (b) **Confidence** — High / Moderate / Low (separates "judged invalid" from "outside my
  expertise"; used to expertise-weight).
- (c) **Mechanism-correct** — is the economic mechanism the concern relies on the right one? Yes /
  Partly / No / Can't-judge. Captures "detection without attribution", their largest failure mode.
- (d) **Importance** (conditional; N/A option for flags not judged valid) — if correct, how much
  should a competent draft address it? Should-address / Minor / Not-worth-addressing.
- (e) **Method-required** — would spotting the concern require economic reasoning rather than
  general policy knowledge? Yes / No / Unsure. Replaces the pilot's "non-obvious" item (which is
  prone to hindsight and ceiling effects) and maps directly to the paper's "method, not facts"
  claim.
- plus an optional free-text note.

**Reported metrics.**
- Precision (δ_A): flag-level share rated valid, with a rater-cluster bootstrap 95% CI. δ_H and
  δ_A/δ_H likewise.
- Control accept-rates (positive vs negative).
- Importance-weighted precision; share of valid flags a competent draft should address.
- Mechanism-correct rate among valid flags (attribution); confidence-vs-validity (whether stated
  confidence predicts validity); method-required share.
- Inter-rater agreement: Krippendorff's α on the 4-way validity label; mean pairwise agreement as a
  fallback/robustness check.
- Field heterogeneity: variation in ratings by rater field — tests whether the instrument's
  `disagreement` field correctly anticipates where economists differ. Reported descriptively (the
  rater count is far below the power needed for between-field inference).
- Per-method breakdown of precision and importance.
- Inference: standard errors clustered on rater and flag; bootstrap CIs; exact tests for thin cells.

## 6. Recall benchmark

For the two benchmark policies (§2), the issues raised in the published expert critiques (`draft.md` for procurement; `post.md` for AI policy) are coded ex ante into a checklist, before the LLM reviews are read. Recall is the share of expert-identified issues that the LLM review independently surfaces. Misses are listed and discussed. This measures whether the tool reaches an expert's coverage, not only whether its individual flags are valid.

## 7. Novelty benchmark (conditional)

Where the public comments actually submitted on a policy are obtainable, check whether the LLM review surfaces economic issues absent from the submitted comments. If comments are not obtainable for a policy, this benchmark is dropped for that policy without substitution.

## 8. Ethics

The panel is a minimal-risk, anonymous expert elicitation that gathers no personal information (raters supply only economic ratings and their broad subfield, identified only by an anonymised rater id). **Stellenbosch University ethics clearance is required before the survey is distributed.** The application was submitted on 2026-07-13. The Economics DESC/FESC classified it as low risk and granted approval to begin recruitment and data collection on 2026-07-21: **Project ID 37197** (`Letter.pdf`). The PI confirms that this approval is sufficient for the study to proceed.

- **Ethics identifier:** Project ID **37197**. It is recorded in the live consent statement (`survey/generate_survey.py` `CONSENT_TEXT`), the ethics materials, and the paper.
- **The instrument was revised on 2026-07-22** (§5, logged in §9) after clearance. The revision does not change the risk profile — the study remains an anonymous, minimal-risk expert elicitation that collects no personal information; the added rating items and the four human-benchmark flag-writers (giving professional judgements only) fall within the cleared scope. The PI has determined that no separate REC amendment is required.
- **Distribution is authorised.** Project ID 37197 is inserted in the consent text; no ethics placeholder remains.
- **Electronic informed consent:** an information-and-consent statement precedes the survey, and a required tick box gates submission (the form cannot be submitted unless the participant consents). Template: `submission/ethics/consent_form.{tex,pdf}`; built into the form by `survey/build_survey.gs` (or added to the existing form by `survey/add_consent.gs`).
- **Withdrawal:** before submitting, a participant may withdraw at any time by closing the form, in which case no data are recorded. Once submitted, responses are anonymous and cannot be linked to an individual, so they cannot be individually withdrawn or deleted. Participants are told this in the consent statement. No identifying data are stored.
- **Paper record:** the proof-of-concept section reports ethics clearance under Project ID 37197.
- **Submission materials** are in `submission/ethics/`: `REC_summary.txt`, `proposal.{tex,pdf}`, `recruitment_email.{tex,pdf,txt}`, `consent_form.{tex,pdf}`, and `survey_questionnaire.{tex,pdf}`. The approval letter is the root `Letter.pdf`.

### Survey record (created 2026-07-13; not yet distributed)

- Live/response link (for raters, once cleared): [Google Forms link withheld from the public release]
- Edit link (author): [Google Forms link withheld from the public release]

## 9. Deviations

Any departure from this protocol after freezing is logged below with a date and a reason. Silent deviation is not permitted.

### Amendments log

- **2026-07-22 — Validation instrument revised (§5).** After ethics clearance, and following two
  literature reads (Willner & Yanagizawa-Drott 2026 on measuring AI-policy-evaluation reliability;
  Haaland et al. 2023 on elicitation design), the blind-panel instrument was strengthened before any
  responses were collected. Changes: (i) validity is now a 4-way label with δ_A = share "Valid"
  (conservative), replacing the binary; (ii) added per-flag confidence, mechanism-correct, and a
  method-required item replacing "non-obvious"; (iii) added a human-benchmark (δ_H) arm and report
  δ_A/δ_H; (iv) added 3 positive + 3 negative embedded controls (one of each per block); (v) added anchored definitions, a
  worked exemplar, a comprehension screen, and a light end-of-block recall item; (vi) three content
  blocks, target ~30 raters, inference clustered on rater and flag with bootstrap CIs. Reason: to
  identify δ_A defensibly and pre-empt the "how good versus a human?" objection. No responses had
  been collected, so nothing is revised after the fact.

- **2026-08-04 — Human-benchmark writers reduced from five to four (§5).** Four economists returned
  completed forms; the fifth response will not arrive. The project proceeds with the four available
  independent writers. They supplied 16 complete flags, equal in count to the 16 merged AI PIE flags
  and more writer-clusters than the two or three initially contemplated. This change was made before
  the rating survey was distributed and before any rating responses were collected. The lower number
  of independent human writers is reported as a limitation; no returned flag was selected or dropped.

- **2026-08-04 — Validation corpus and survey estimand redesigned before data collection.** The
  two-policy, 46-concern forms were not distributed and are superseded. The main validation corpus
  now purposively spans 15 in-window national instruments across labour, education, health,
  telecommunications, energy, trade and industrial policy, finance, migration, transport, maritime
  safety and recreational water sport, business regulation, climate, creative-industry employment,
  AI and land/housing. Procurement remains an external recall benchmark and positive-control source;
  its flags are excluded from the rating sample to preserve control independence. One
  pre-window NHI governance instrument is a labelled supplement and is reported separately. The
  primary estimand becomes policy-balanced AI-flag precision: three deterministically selected AI
  flags per core policy, rather than allowing policies with more generated flags to dominate. Four
  human PIE flags, one per retired economist, are retained as a small descriptive benchmark; they
  are not treated as a representative human-performance estimate. Exact source anchors are separated
  from self-contained respondent-facing provision descriptions. Full rationale and implementation
  rules: `protocol_amendment_2026-08-04.md`.

- **2026-08-05 — Rail source replaced by port tariff methodology before review and data collection.**
  The official rail stakeholder platform yielded only an application shell, not a stable substantive
  plan suitable for provision-anchored review. It was replaced by the Ports Regulator of South
  Africa's complete Review of the Port Tariff Methodology for tariff periods 2027/28–2029/30,
  published for comments on 24 November 2025. This official statutory-regulator consultation falls
  inside the date window but was not gazetted; the exception is explicit because the revised corpus
  is purposive and sector-balanced. No policy review or survey response had been collected.

- **2026-08-05 — Rating burden reduced to five 12-item pools before distribution.** The three
  20-item forms were replaced before recruitment and before any response was collected. The release
  design uses 46 AI concerns, four human concerns and ten control placements across Sets A-E. The
  target is 50 completed raters, with 40 as the operational minimum, preserving approximately eight
  to ten ratings per concern while limiting the stated respondent burden to 20 minutes. Every set
  contains one positive and one negative control; four controls repeat as a connected cross-form
  anchor chain and retain one logical identifier. Source-anchor and presentation checks gate survey
  release. Citation verification is deferred because citations are not displayed, but remains
  mandatory before final analysis, evidentiary use or publication. Full specification:
  `protocol_amendment_2026-08-05_five_pool_release.md`.

- **2026-09-02 — Survey closed with 25 completed raters (§5).** Invitations went to 125 South African
  economists (25 per set, drawn mainly from the IDEAS/RePEc South Africa ranking); 25 completed a form
  (Set A 4, B 8, C 4, D 5, E 4), a 20 percent response rate, against the pre-specified target of 50 and
  operational minimum of 40. The survey was kept open to 2 September 2026 rather than closed on 18 August
  to allow late responses. Each AI concern therefore carries 4 to 8 ratings (mean 5.0) rather than the
  planned 8 to 10. All 25 raters passed the comprehension screen. Two raters did not engage with the
  rating task (one answered "Can't judge" to all 12 items; one answered "Can't judge" to 10 of 12 and
  wrote that they were stopping). Because the protocol pre-specified only the comprehension screen as an
  exclusion rule, the primary analysis retains all 25; a sensitivity analysis drops these two and is
  reported alongside. The smaller panel widens all confidence intervals and is reported as a limitation.
  No rating was altered or removed.
