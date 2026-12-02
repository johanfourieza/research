# From Commando to Constable: Fixed Pay and Unequal Terms after the South African War

Replication data and code for Fourie, Inwood and Mariotti (2026), submitted to
*Explorations in Economic History*.

## Overview

This package contains the cleaned analysis dataset and the full analysis code
for "From Commando to Constable: Fixed Pay and Unequal Terms after the South African War."
The paper uses personnel
records from the South African Constabulary (SAC), a mounted police force
that employed Afrikaner recruits alongside British, colonial and other
workers in the decade after the Anglo-Boer War.

Daily pay in the SAC was fixed by the engagement, so contract length was the
margin on which the terms of different recruits could differ. The paper
shows that in July to September 1902 most Boer recruits signed one-year
engagements while other recruits signed three-year engagements, and tests
four explanations for the difference.

An earlier version of the paper circulated as "Discrimination After Hiring: Within-Firm Sorting, Slow Employer Learning, and the Cost to the Sorted Worker"
(submitted to *Labour Economics*). The data and code in this package were
first released with that version.

## Citation

> Fourie, J., Inwood, K. and Mariotti, M. (2026). *From Commando to
> Constable: Fixed Pay and Unequal Terms after the South African War.*
> Submitted to Explorations in Economic History.

The underlying archival transcriptions of the SAC enlistment registers were
originally compiled for:

> Fourie, J., Grundlingh, A. and Mariotti, M. (2017). "'Poor South Africa!
> Will no nice English people ever come out here?' The South African
> Constabulary of the Anglo-Boer War." *Journal of Imperial and Commonwealth
> History* 45 (4): 580–606.

Please cite both works if you use the data.

## Principal investigators

- **Johan Fourie**, LEAP, Department of Economics, Stellenbosch University
  (johanf@sun.ac.za) — corresponding author
- **Kris Inwood**, Department of Economics, University of Guelph
  (kinwood@uoguelph.ca)
- **Martine Mariotti**, Research School of Economics, Australian National
  University (martine.mariotti@anu.edu.au)

## Data

All data are plain UTF-8 CSV. Missing values are empty strings.

| File | Rows | Description |
|---|---|---|
| [`data/sac_clean.csv`](data/sac_clean.csv) | 10,399 | Cleaned, analysis-ready dataset of SAC recruits enlisted between 1900 and 1908 (with a small tail running into 1909). One row per recruit-spell. 89 variables. This is the file that powers every table and figure in the paper. |
| [`data/afrikaner_manual_review.csv`](data/afrikaner_manual_review.csv) | — | Row-level manual review of the Afrikaner classification on disputed cases. The cleaning script merges this back into the analysis dataset by `row + id` to produce the reviewed-baseline indicator (`afrikaans_reviewed`). |

### What is *not* included

The underlying archival transcriptions of the South African Constabulary
enlistment registers (`SAC final.xlsx`, `BoerSurnames.xlsx`) are held subject
to the National Archives of South Africa's conditions on reuse and are not
redistributed here. They are available from the authors on request. The
cleaning script in `scripts/01_clean_data.R` documents the transformation
from raw to cleaned for transparency, but it requires access to those raw
inputs to run end-to-end.

The full analysis script `scripts/paper2_analysis.R` operates on
`data/sac_clean.csv` and reproduces every table and figure in the paper
without needing the raw inputs.

## Universe and sample

Unit of analysis: one row per recruit-spell. 8,831 unique recruit ids; some
recruits enlisted more than once and contribute multiple spells.

The cleaned sample contains 10,399 records. Under the reviewed-baseline
Afrikaner classification (`afrikaans_reviewed`), 354 recruits are classified
as Afrikaner. Of these, 300 enlisted after the Treaty of Vereeniging
(31 May 1902); the post-treaty subsample is the basis for the cost
calculation in the paper.

## Loading the data in R

```r
library(readr)
sac <- read_csv("data/sac_clean.csv")
```

A helper script that handles type coercion (numeric and date columns) and
sets the reviewed Afrikaner indicator as the working `afrikaans` column,
matching the conventions used inside `paper2_analysis.R`, is provided at
[`scripts/load_data.R`](scripts/load_data.R).

## Reproducing the paper (EEH version)

The current version of the paper uses the files below. They reproduce every
estimate, table and figure in the submitted manuscript.

| Path | Content |
|---|---|
| [`data/sac_eeh_spells.csv`](data/sac_eeh_spells.csv) (and `.rds`) | Analysis file: 10,399 spells, 8,842 persons, 124 variables, with names and register identifiers removed. Adds the three definitions of Boer recruits (A, B, C), standardised signing places, recruitment channels and next-spell links. See [`CODEBOOK_EEH.md`](CODEBOOK_EEH.md). |
| [`scripts/eeh/`](scripts/eeh/) | Analysis code. `23_final_exhibits.R` is the master build; `22_definitions.R` estimates the gap under each definition; `10_setup.R` holds shared functions. |
| [`scripts/eeh/figures/`](scripts/eeh/figures/) | Figures (ggplot2) and LaTeX tables built from the exhibit CSVs. |
| [`output_eeh/`](output_eeh/) | The outputs as published: exhibit CSVs (`csv/final_*.csv`), LaTeX tables (`paper_tables/`) and figures (`figures/`). |

To rebuild everything (about 30 minutes, because the wild cluster bootstrap
uses 99,999 draws):

```
cd scripts/eeh
Rscript run_all.R
```

Required R packages: dplyr, readr, tidyr, clubSandwich, survival, ggplot2,
scales and patchwork. The seed is fixed (190208). A full run from this
package reproduces the published exhibit CSVs and LaTeX tables exactly.

`build_sac()` in `scripts/eeh/10_setup.R` documents how the analysis file was
made. It needs the raw register transcription, the authors' name-level review
of southern-origin spells and the place maps, which are not distributed.

## Reproducing the earlier version

The earlier version of the paper used the pipeline below:

```r
# From the package root, with sac_clean.csv already in data/:
source("scripts/load_data.R")        # loads sac as a tibble
source("scripts/paper2_analysis.R")  # produces every table and figure
```

`paper2_analysis.R` writes its outputs into sibling `tables/`, `figures/`
and `models/` folders that the script creates if they do not already exist.

To reproduce the cleaning step from raw, you also need the raw inputs and
must run:

```r
source("scripts/01_clean_data.R")    # raw .xlsx -> sac_clean.rds
```

## Documentation

Variable definitions are in [`CODEBOOK.md`](CODEBOOK.md) and, in
machine-readable form, in
[`docs/variable_definitions.csv`](docs/variable_definitions.csv).

## License

The data and code in this subfolder are released under the Creative Commons
Attribution 4.0 International License (CC BY 4.0). See [`LICENSE`](LICENSE).

## Funding

This research did not receive any specific grant from funding agencies in
the public, commercial, or not-for-profit sectors.

## Contact

Johan Fourie, Stellenbosch University: johanf@sun.ac.za
