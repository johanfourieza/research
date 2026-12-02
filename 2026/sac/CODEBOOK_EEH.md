# Codebook: `data/sac_eeh_spells.csv` / `.rds` (EEH version)

Analysis file for "From Commando to Constable: Fixed Pay and Unequal Terms after the South African War". It has 10,399 rows (one per enlistment spell, 8,842 persons) and 124 variables.

The file contains every variable of `data/sac_clean.csv` (described in `CODEBOOK.md`) except the identifying fields `id`, `row`, `surname`, `names_orig` and `img`. It adds the 39 derived variables listed below. The authors built it with `build_sac(original = TRUE)` in `scripts/eeh/10_setup.R`. That function needs three private inputs, which are not distributed: the raw register transcription, the authors' name-level review of southern-origin spells, and the place maps. The public scripts read this file directly.

Missing values are empty strings in the CSV and `NA` in the RDS.

## Persons and Boer classification

| Variable | Description |
|---|---|
| `person` | Person key. Spells share a key only when the register identifier carries a single surname and a single set of given names across all its spells; every other spell has its own key. |
| `verified` | TRUE when the spell's identifier passed that name check. |
| `unresolved_repeat` | TRUE when an identifier appears more than once but its names disagree, so its spells are not linked. |
| `spell` | Original spell-level Afrikaner classification (`afrikaans_reviewed` in `sac_clean`). |
| `afr` | **Definition A.** 1 if the person is classified Afrikaner on any spell. |
| `afr_j` | **Definition B (main definition in the paper).** Definition A, plus persons identified as Boer in the authors' manual review of southern-origin and Dutch Reformed spells outside A. |
| `boer` | **Definition C.** Definition B, plus every person with a spell of southern African origin and Dutch Reformed religion. |
| `review_positive` | TRUE for spells classified Boer in the manual review. |
| `southern` | Country or region of origin in southern Africa. |
| `drc` | Religion recorded as Dutch Reformed Church. |

## Fields linked from the raw register

| Variable | Description |
|---|---|
| `linked` | Spell linked to the raw register transcription (10,379 of 10,399). |
| `served_rule` | Classification of the raw "Served in Army" answer: yes, unit named, no, blank/dot, unclassified reply, unlinked. |
| `served_army_raw` | 1 for yes or a named unit, 0 for no, otherwise missing. |
| `war_service` | Raw "Serve in the South African War" answer: 1 for yes or a date, 0 for no. |
| `scout_yeomanry_mention` | The army-service answer names scouts or yeomanry. |
| `lang_recorded` | A language answer is recorded. |
| `dutch_mention`, `english_mention` | The language answer mentions Dutch (or Taal or Flemish), or English. |
| `short_form` | Riding, shooting, swimming and language questions all blank, which indicates the shorter attestation form. |
| `belongs_army` | Copy of `prior_army`, set to missing where the raw "Belong to Army" answer is blank. |

## Places

| Variable | Description |
|---|---|
| `place_key` | Signing place as transcribed. |
| `signed_std`, `signed_region` | Standardised signing place and its region (Transvaal, Orange River Colony, Swaziland, Cape/Natal/other, Overseas). |
| `site` | Standardised signing place, with "Missing place" where none is recorded. |
| `sign_area`, `signed_map_status` | Coarse signing area and the status of the place mapping. |
| `recruit_area` | Recruitment channel: Southern Africa, Overseas, Unknown or Missing. |
| `recruit_fallback`, `recruit_map_status` | Placeholder for unmapped recruitment places, and the mapping status. |

## Timing, pay and later spells

| Variable | Description |
|---|---|
| `week` | Monday of the week of enlistment. |
| `very_good_or_exemplary` | Character rating Very Good or Exemplary (`character_score` of 6 or 7). |
| `schedule_rate`, `rate_n` | Modal daily pay (shillings) in the spell's enlistment-month-by-term cell, and the number of spells with pay in that cell. |
| `date_order` | Order of this enlistment date among the person's dates. |
| `first` | The person's first dated spell. |
| `later` | The person has a later spell. |
| `next_entry_date`, `next_term`, `next_wage`, `next_schedule` | Date, term, daily pay and cell modal pay of the person's next spell (filled on first spells only). |
