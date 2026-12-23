# Biplots for Historical Household Data: Evidence from Cape Tax Records

Code and aggregate results for:

> Fourie, Johan, Sugnet Lubbe, Johané Nienkemper-Swanepoel, and Dieter von
> Fintel. 2026. "Biplots for historical household data: Evidence from Cape tax
> records." *Historical Methods: A Journal of Quantitative and
> Interdisciplinary History*, forthcoming.
> https://doi.org/10.1080/01615440.2026.2776067

The article has been accepted and is in production. The DOI will work once it
is published online.

## Overview

Historical tax lists, inventories and censuses record many quantities for each
household, but historians usually summarise them one quantity at a time. The
paper is a practical guide to principal component analysis (PCA) biplots for
such records. It uses 20,913 household-year returns from the Stellenbosch and
Drakenstein tax censuses (*opgaafrollen*), in eligible years within 1804–1825,
as a worked example. Two dimensions retain 70.1% of the standardised,
log-transformed variation. The paper shows how source decisions and
transformations shape the display, how to read calibrated axes, and how to
test whether the picture can be trusted.

## What this release contains, and what it cannot

**We are not permitted to redistribute the underlying transcriptions.** The
raw tax-census files, household links and household-level extracts are held by
their custodians, and access requires their permission. This release contains:

1. **Analysis code** (`code/`): the pipeline from the raw transcriptions to
   the tables, figures and numbers in the paper.
2. **Aggregate results** (`data/results/`): the summary tables the pipeline
   produces, as CSV.
3. **Figures** (`docs/figures/`) in PDF and 300 dpi PNG.
4. **Documentation** (`CODEBOOK.md`, `docs/`): variable definitions, SHA-256
   hashes of the two required input files, and R package versions.

The CSV files hold the numbers behind the tables, with these exceptions:

- **Table A5** (the worked calibration example) comes from one household's
  return, so its file is withheld.
- **The points in Figures 2, 4, A1, A2 and A3** are household-level scores.
  The figures are included; the scores are not available as data.
- Files that contain record references or source-cell text are withheld.

## Which file is which figure

The file names follow an earlier order, so some numbers differ from the paper.

| Figure in the paper | File in `docs/figures/` |
|---|---|
| Figure 1 | `fig1_availability` |
| Figure 2 | `fig2_D_biplot` |
| Figure 3 | `fig4_transformations` |
| Figure 4 | `fig3_temporal` |
| Figure 5 | `fig5_distribution` |
| Figure A1 | `figA1_colony_biplot` |
| Figure A2 | `figA3_nonlinear` |
| Figure A3 | `figA2_cva` |

## Reproducing the analysis

This requires authorised access to the transcriptions.

1. Obtain `stellenbosch_temp.csv` and `1825 series.xlsx` from their custodians
   and place them in `data/raw/`. The hashes in `docs/input_manifest.csv`
   identify the exact versions used.
2. Install R and the packages named near the top of `code/00_run.R`.
   `docs/dependency_manifest.csv` records the versions installed on the
   authors' computer; it also lists packages that this project does not use.
3. From this folder, run:

```
Rscript code/00_run.R --verify --analysis-only
```

This runs `01_clean.R`, `02_analysis.R` and `03_figures.R` twice in fresh
processes and checks that all CSV and RDS outputs agree to within 1e-8. Omit
`--verify` to run the pipeline once. Random seeds are fixed in the scripts.
Results are written to `output/`.

Keep the `--analysis-only` option: without it, the runner also tries to build
the manuscript, which is not part of this release. Where the scripts mention
`HM_revision`, they mean this folder. `00_explore.R` is an exploratory script
and is not needed for the results.

The pipeline writes household-level files to `data/analysis/` and `output/`.
The `.gitignore` in this folder keeps them out of version control. Please do
not publish them.

## Authors

- **Johan Fourie**, LEAP, Department of Economics, Stellenbosch University
  (johanf@sun.ac.za)
- **Sugnet Lubbe**, MuViSU, Department of Statistics and Actuarial Science,
  Stellenbosch University; National Institute for Theoretical and
  Computational Sciences (NITheCS)
- **Johané Nienkemper-Swanepoel**, MuViSU, Department of Statistics and
  Actuarial Science, Stellenbosch University
- **Dieter von Fintel**, LEAP, Department of Economics, Stellenbosch University

## Funding

Riksbankens Jubileumsfond, Cape of Good Hope Panel grant (M20-0041).

## License

Code and aggregate results are released under CC BY 4.0 (see `LICENSE`). The
licence does not extend to the restricted source transcriptions.
