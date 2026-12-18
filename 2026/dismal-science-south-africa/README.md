# The Dismal State of the Dismal Science in South Africa

**Johan Fourie · Stellenbosch University**

Accepted on 25 November 2026 by the *South African Journal of Economics* · [DOI 10.1111/saje.70050](https://doi.org/10.1111/saje.70050)

This package reproduces the five main tables and Tables S1–S43 of the accepted manuscript. The study compares South Africa with 25 other countries over 1990–2025. It measures where economists publish, who writes about South Africa and how research methods and citations differ across countries.

[Data guide](CODEBOOK.md) · [Table index](data/tables.csv) · [R entry point](reproduce.R) · [Verification script](scripts/verify.py)

## Reproduce the paper

Run the commands from this directory. To download only this project from the larger research repository, use a sparse checkout.

```sh
git clone --depth 1 --filter=blob:none --sparse https://github.com/johanfourieza/research.git
cd research
git sparse-checkout set 2026/dismal-science-south-africa
cd 2026/dismal-science-south-africa
```

Install the R packages once. The last two are used only for figures.

```r
install.packages(c("tidyverse", "fixest", "quadprog", "kableExtra", "patchwork", "ggrepel"))
```

Then run the following commands in a terminal. All calculations run offline.

```sh
Rscript reproduce.R
python scripts/verify.py
Rscript scripts/figures.R
```

- **Tables** appear in `build/tables/` as LaTeX files. Some appendix files contain rows for a longer table. The [index](data/tables.csv) maps each number to its filename. Main tables are also available as `build/Table_1.csv` through `build/Table_5.csv`. No TeX installation is needed.
- **Verification** uses only the Python standard library. It checks the order and numeric content of all 48 table bodies against fingerprints made from the submitted LaTeX, plus the model votes, sample sizes and citation field share. It excludes captions and notes.
- **Figures** are optional. The script redraws Figures 1–3 and S1–S2 in PDF with portable styling. Journal typography and label placement may differ.

### Refit the models

The default run uses four saved estimate files for the computationally intensive results in S13, S24 and S26. To refit the fractional logits and repeat the 999-draw bootstrap calculations, run the following **instead of** the default build, then verify the result.

```sh
Rscript reproduce.R --refit
python scripts/verify.py
```

Allow several minutes for estimation. Both modes write only to `build/`. The scripts set their random seeds. The checked environment used R 4.5.2, tidyverse 2.0.0, dplyr 1.2.0, ggplot2 4.0.2, fixest 0.13.2, quadprog 1.5-8, kableExtra 1.4.0, patchwork 1.3.2, ggrepel 0.9.7 and Python 3.13.

## What the release contains

The starting point is the frozen analytical data used for the accepted paper. The files include article identifiers, journal membership, first-affiliation countries, review decisions, national sampling weights, abstract classifications, both validation rounds, citation indicators and counts, ranking extracts and classified speech paragraphs. The [codebook](CODEBOOK.md) explains which results use article records and which use aggregate inputs.

For example, Table 2 counts a paper once per country represented on its byline. A separate calculation divides one unit of credit equally among all its authors. The two measures yield **36 articles** and **15.7 fractional article equivalents** for South Africa in the Top 30.

The release excludes publication and speech texts, raw address strings, author biographies and individual race and gender classifications. The only demographic statistic supplied is the published aggregate. Cells below five people are suppressed in demographic reporting. The scripts start after data collection, identity resolution and classification. They require no provider accounts, model access or API keys.

## Version and attribution

This version supersedes the [original submission package](https://github.com/johanfourieza/research/tree/b3fc1762dcda1501b777cae5605189a290e05349/2026/dismal-science-south-africa). It follows the accepted manuscript and Online Appendix, including their original numbering. See the data guide for a sensitivity check on the comparison group in S9.

Please cite Johan Fourie, “The Dismal State of the Dismal Science in South Africa”, *South African Journal of Economics*, accepted for publication, [doi:10.1111/saje.70050](https://doi.org/10.1111/saje.70050).

Original materials are available under [CC BY 4.0](LICENSE). Third-party sources retain their respective terms.
