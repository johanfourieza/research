# Sampling frame — notes

**Status: retained historical frame, not the source list for the replacement survey.** The sector-balanced validation corpus approved on 4 August 2026 is recorded in `../raw/policies/source_manifest.csv` and explained in `../../docs/protocol_amendment_2026-08-04.md`. This preliminary enumeration remains useful for population accounting, but its old `selected` field must not drive the replacement forms.

## Completing the frame (before the draw is finalised)

1. Enumerate systematically from the Government Printing Works gazette archive and gov.za "invitation for public comment" notices across the window, not only from press coverage. The count of the completed frame is the realised N for the calibration.
2. Fill every `verify` cell (gazette number, date, comment-closing date, page length) from the gazette.
3. Confirm or drop each `candidate_verify` row.
4. Assign the `stakes_band` and `economic_visibility` from the policy text alone, before any review (protocol §2).
5. Apply the pre-specified selection rule (protocol §2) with a recorded seed. The `selected` column here reflects the confirmed high-stakes and benchmark policies only; the stratified draw over the remainder is run once the frame is complete.

## Confirmed in-window policies (sourced)

- **Draft Capital Flow Management Regulations, 2026** — National Treasury, gazetted 17 April 2026, comment extended to 30 June 2026. Replaces the Exchange Control Regulations of 1961. The directly-economic pole of the sample (open-economy macro, exchange control, crypto assets).
- **Draft General Public Procurement Regulations, 2026** — National Treasury, 17 April 2026. Recall benchmark.
- **Draft National AI Policy, 2026** — DCDT, Gazette 54477, 10 April 2026, comment to 10 June 2026, withdrawn 12 June 2026. Recall benchmark.
- **PIE Amendment Bill, 2026** — Department of Human Settlements, gazetted April 2026, comment to ~15 June 2026. The v2 panel demonstration policy (not-obviously-economic pole).
- **Revised White Paper on Citizenship, Immigration and Refugee Protection** — Department of Home Affairs, 12 December 2025, comment to 15 February 2026.
- **2025 Draft Taxation Laws Amendment Bill and Tax Administration Laws Amendment Bill** — National Treasury / SARS, 2025.

## The economic-visibility spread

The confirmed set already spans the three categories the paper's argument requires: directly economic (Capital Flow Management, tax bills), sectorally economic (procurement, AI policy), and not obviously economic (PIE eviction, immigration). This is what demonstrates the claim that economic method adds value across the whole range of government policy, not only the fiscal cases.
