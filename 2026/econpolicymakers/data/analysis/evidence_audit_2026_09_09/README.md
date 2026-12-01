# Existing-evidence audit

Authorisation: on 9 September 2026 Johan selected only the existing-evidence improvements. No textbook experiment, new survey, provider contest or information-acquisition experiment is authorised as part of this revision.

Scope: the 46 sampled machine concerns, their 85 citation attachments (81 distinct citation strings, **not necessarily 81 distinct works**), and the 16 original concerns supplied by four economists about the eviction bill. Saved model and survey inputs are immutable. Follow-up corrections and judgements belong here, not in the frozen outputs.

The audit separates four questions: whether the cited work exists; whether it supports the proposition attributed to it; whether its setting and assumptions support application to this provision; and whether the provision has been read accurately. A general theoretical mechanism is not an estimated South African policy effect. Unavailable source content is unresolved, not a failed source or a verified claim.

This is an AI-assisted editorial audit, not a second independent human-rating exercise. No independent recoding by the authors has yet been recorded. Any manuscript description must preserve that distinction. The original survey estimates are not revised by changing frozen concerns after rating.

The human comparison records substantive overlap rather than treating the human entries as ground truth. Full coverage requires the core mechanism; partial coverage means a stated component or a narrower/broader version is present; nearby subject matter alone is insufficient. A proposed remedy is not assumed correct. Exact output locations and qualifications accompany every judgement. Shared writers, one common policy and overlapping issues preclude treating entries as independent observations.

The original brief's P6 omits private landowners from the temporary-accommodation period. The actual bill's proposed s4(13)(b), Gazette p14, includes another landowner. Preserve H1_2 as an input discrepancy; do not count it as a substantive model omission in the checked denominator.

The detailed source-support check is targeted: eight attachments across eight rated concerns, selected during editorial reading to examine strong attributions, transfers across settings and a comparatively well-supported mechanism. It is not a representative sample or an exhaustive support audit. `source_support_checks.csv` records the eight decisions; `citation_support_ledger.csv` explicitly marks the remaining 77 attachments as not assessed. Primary sources were consulted on 9 September 2026. Abstract-only checks are labelled as such. They establish the reported result or research design, not the absence of every possible discussion elsewhere in a paper.

Extraction: `submission/code/prepare_source_documents.R` produces the 46 concern records, 85 attachment records and 16 original human entries. `submission/code/finish_evidence_audit.R` joins the support checks, checks the counts and extracts every matched human-comparison passage. Run both from the project root. Neither script performs new model calls or independently generates audit judgements.

Human counts are entry-level: three full, three partial, nine absent and one input discrepancy, with the same counts in specialist and retained outputs. Three pairs share an issue; there is no claim that the sixteen entries are independent or that a proposed remedy is correct. The nine absences are descriptive omissions from this comparison, not nine independently validated economic defects.

See `submission/docs/existing_evidence_revision_2026-09-09.md` for the findings, primary-source links and supplementary check of the unrated deterrence flag. The original reviews and ratings remain unchanged.
