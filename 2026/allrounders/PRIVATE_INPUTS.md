# Private inputs for licensed reconstruction

The aggregate command needs only this package. Licensed commands require data obtained separately under the provider terms. No provider rows or player keys are distributed.

Run from the package root. The prepared-input route requires `revision/data/analysis/analysis_tests.rds`, `analysis_odis.rds`, `analysis_t20is.rds`, `analysis_county.rds`, `analysis_sheffield.rds` and `promotion.rds`.
The analysis objects contain `career`, `pm` and the source-specific fields read by the production scripts. Also supply `forecast_{competition}.rds` for each competition, `player_match_tests.rds`, and the corrected `source_county.rds` and `source_sheffield.rds` under `revision/data/corrected/`. Promotion uses the risk and landmark histories. These are private analytical inputs, not aggregate data.

The source route requires the 35 original DAFT CSVs under `data/raw/daft/`, adjacent to `revision/`, using the prefixes and directories in `revision/scripts/revision_common.R`. The source dictionary must be at `raw/daft/dd.csv` under `ALLROUNDERS_AUDIT_ARCHIVE`. Independent Cricsheet inputs need `raw/cricsheet/all_json.zip` and the match manifest at that archive root. County source pages are downloaded or read from the local source cache.
The source route also depends on separately held source adjudications and mortality evidence. Its inputs and network availability must be supplied by a licensed replicator. No claim is made that these private source assets can be reconstructed from the public aggregates.

Figures 2 and 3 require private per-player posterior objects; their plotting scripts are supplied. Appendix Tables A5, A8 and A26 are supplied as displayed aggregates; their underlying records are excluded. The aggregate renderer preserves these three tables; the licensed stage regenerates them.

Run the source stage before the licensed stage when starting with raw files. Long simulations use seed 2412 and deterministic per-replication seeds, 50 Test samples and 30 per other competition across six scenarios, 30 inner block draws, and the selected NPMLE supports. Allow several hours. No packages are installed by these commands.

Generated private outputs must remain local. Only the maintainer whitelist is suitable for a public package.

The classification checks also require corrected `revision/data/corrected/source_odis.rds` and the source-audit outputs under `revision/audit/execution/`: `cricsheet_pilot_frame.csv`, `cricsheet_team_comparison.csv`, `cricsheet_batting_comparison.csv`, `cricsheet_bowling_comparison.csv`, their `corrected_` counterparts, `identity_quarantine.csv`, `player_competition_register.csv`, `analysis_gate_coverage.csv`, and `registry_appearances_{competition}.csv`.
The transition checks require `player_match_county.rds` and `player_match_sheffield.rds` in `revision/data/analysis/`, as well as the prepared inputs above. Classification checks consume the completed private marginal probabilities and forecast predictions from the preceding licensed stages.
Private diagnostic outputs created during licensed execution, including individual classifications, identity exclusions, individual tail calculations and detailed support cells, are not public release inputs.
