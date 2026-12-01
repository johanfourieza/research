# Verification

Verification used an isolated copy of this package. Original paper files and result files were fingerprinted and remained unchanged.

Commands completed:

```text
Rscript revision/scripts/run_replication.R aggregate
Rscript revision/scripts/49_marginal_model_validation.R summary
```

The aggregate run parsed 55 R scripts and checked all 63 exhibit mappings and driver paths. All 116 released source-result CSVs retained every numeric column, row count and column count. The currency-category extract additionally drops only the identity-list column.
All 52 comparable existing table bodies preserved their ordered displayed numeric tokens, including captions and notes. The two conceptual tables were extracted without changing their definitions. Tables A3, A5 and A23 retain their supplied aggregate displays because their underlying records are private.
All seven aggregate figures regenerated to byte-identical PNG files. PDF byte hashes are not used for this comparison because PDF creation metadata can change.
Synthetic checks exercise clipping, composition, probability bounds, survival boundaries, weighted competing-risk incidence and the production REML/posterior and NPMLE functions. The aggregate audit checks headline counts, model ranges, simulation completeness and the matched wicket decomposition.
The summary command was checked with separately held private model fits and aggregate simulation samples placed only in the isolated workspace. Model counts, model envelopes and balanced simulation summaries agreed numerically to tolerance 1e-12 after sorting their identifying columns. Only macro definitions used by the paper are released; their names and formatted values match the originals exactly.

Full licensed estimation and the raw-source reconstruction were not rerun for this package. Their production estimators are supplied; they require separately licensed inputs and can take hours. SESSION_INFO.txt records the local environment; startup locale warnings did not prevent the checks.

The build scanner rejects provider keys, local user paths, email addresses, prohibited naming, task suffixes and private-result schemas. Negative fixtures confirmed each rejection. Existing LaTeX command names are preserved exactly as required by the paper interface; only exact pre-existing command tokens are exempt from incidental substring matches. Values and comments remain scanned. The package manifest excludes itself to avoid a circular hash.

## Release maintenance verification

The aggregate route and the private-fit summary were rerun after the path and documentation changes. All 116 aggregate CSV comparisons, all 52 comparable table numerical displays, seven PNG byte comparisons and three model/simulation summary comparisons passed. Both supplied macro files remain byte-identical. All 55 analytical R modules and the synthetic-check script parse; the 63-exhibit map and execution order resolve.
Every script now lists its input and output files, analytical purpose, exhibit links and execution order. Runtime headers distinguish recorded timings from estimates where completion logs contain no elapsed timer. Recorded timings use Windows x86-64, an Intel Core i9-10900X at 3.70 GHz and R 4.5.2. No full licensed re-estimation was needed for these naming and comment changes.
The scanner also rejects review-round naming in both file contents and paths, including empty directories. Negative fixtures cover each added naming pattern in both locations, while exact existing manuscript macro command tokens remain allowed. Header and comment edits were checked for identical parsed R expressions; renaming was checked separately, including table selection and generated filenames.
