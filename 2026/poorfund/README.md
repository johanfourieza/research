# Lending without foreclosure: the Cape Town poor fund, 1686–1825

Replication package for Johan Fourie and Jacques Theron, *Lending without foreclosure: the Cape Town poor fund, 1686–1825*, under revision at *Financial History Review*.

The Cape Town deaconry invested poor-relief funds in loans. This package follows debts across annual accounts and changes of debtor, measures collection and booked losses, and relates the ledger evidence to probate inventories and household tax returns.

## Contents

| Location | Contents |
|---|---|
| `data/` | Debtor account-years, spells, debt chains, register classifications, collection, loss and return measures, deflated series, probate and census links |
| `replication/results/` | Frozen verification tables, household comparison summaries, deflated figure inputs and cross-checks |
| `replication/R/` | Exhibit scripts, shared routines and the public runner |
| `replication/R/pipeline/` | Historical build from restricted inputs, with its own directory layout |
| `scripts/load_data.R` | CSV loader and schema checks |
| `docs/` | File inventory, variable definitions, exhibit and number map, tested software versions |
| `CODEBOOK.md` | Units, keys, observation periods and interpretation |

## Quick start

From the package directory, run:

```sh
Rscript --vanilla replication/R/run_all.R
```

Use R with dplyr, ggplot2, jsonlite, magick, patchwork, purrr, readr, stringr, survival, tibble and tidyr installed. Versions used for the public build are in `docs/package_versions.csv`. The command writes LaTeX tables, figure captions, PDF and PNG figures, and cell-level CSV logs to `replication/output/`. It can be run offline.

To load the distributed CSV files in an R session, run `source("scripts/load_data.R")` from the package directory. The named list `poorfund` uses package-relative paths as keys, including the `.csv.gz` suffix for compressed tables.

## Replicating the paper

The runner builds Tables 1–3, Figures 1–3, Tables A1–A11, Figures A1–A3 and supporting text values. Use `docs/output_map.csv` to trace a printed value to its exhibit, script, source and field. The map identifies fixed readings taken from the manuscript or historical verification reports. Numerical figure inputs and the cell logs are regenerated alongside the exhibits. Use manuscript exhibit names when looking up figures: the original scripts retain their development numbers.

Figure 3 uses the distributed deflated capital and relief series by default. To recompute the price bands, supply the path to the Cape prices package or its data directory:

```sh
Rscript --vanilla replication/R/run_all.R "../capecolonyprices"
```

This option reads `annual_inflation_1700_1834.csv` and `annual_index_joint_draws.csv.gz` from the same directory. The historical real-series pipeline also uses `commodity_price_summaries.csv` for wheat equivalents. The annual price observations and index draws are distributed separately. [Fourie (2026), *Inflation in the long eighteenth-century Cape Colony*](https://github.com/johanfourieza/research/tree/main/2026/capecolonyprices).

## Data sources and citation

- **Ledger and loan register.** The ledger transcriptions (Tracing History Trust, 2022) and the loan register are held by the authors and the DRC Archive, Stellenbosch, and are available from the authors on request. The raw transcription extract, workbook, source documents and Council of Policy transcription are withheld. The distributed account panel retains posting sides, codes and amounts for arrears calculations. Table A3 uses the short quotations printed in the paper.
- **Probate.** Cape Archives MOOC8 transcriptions are public. The unpublished Stellenbosch inventory copies (1 STB 18) come from a separate project and are available from the authors on request. Public line-level claims and inventory links use MOOC8 records. The combined probate summaries include eligible Stellenbosch records. [Cape Historical Data](https://github.com/leapstellenbosch/cape-historical-data) · [Archival data DOI](https://doi.org/10.5281/zenodo.23397436).
- **Census.** The linked household measures use the Stellenbosch–Drakenstein opgaafrolle. The package includes the derived link decisions, crosswalk and timing sample. [Cape Historical Data](https://github.com/leapstellenbosch/cape-historical-data).

The public runner starts with derived observations. Rebuilding register classifications and ledger accounts from transcription, reconstructing private archive-to-census links, and reclassifying the full mixed-source probate corpus require restricted inputs. Some manually adjudicated estimates and household-model results enter as frozen tables. The historical scripts also expect the original frozen linkage intermediates, verifier targets and build snapshots. See `replication/R/pipeline/DATA_INPUTS.md` for their historical layout.

Please cite Fourie and Theron, *Lending without foreclosure: the Cape Town poor fund, 1686–1825*, and identify this replication package and the version or repository commit used. Cite the underlying data publications when reusing their material.

## Licence

The authors’ distributed data are licensed under CC BY 4.0 and their code under the MIT License. See [LICENSE](LICENSE).

