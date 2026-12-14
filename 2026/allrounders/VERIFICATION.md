# Verification

The 14 December 2026 local checks used R 4.5.2 and seed 2412. Run the aggregate command from a fresh package copy.

```text
Rscript revision/scripts/run_replication.R aggregate
```

The aggregate workflow checks 59 analytical scripts, all declared dependencies, 74 numbered exhibits and 14 numerical assertions. It also runs synthetic checks on clipping, composition, survival and weighted incidence, and numerical checks on REML, posterior calculations and mixture fitting.

- All 134 aggregate CSVs are compared numerically to the working results. The currency count extract omits the identity column. Aggregate input hashes are checked before and after regeneration.
- There are 60 full source-backed table files, two conceptual tables and two labelled placeholders for licensed displays. The two withheld displays were also regenerated privately with script 54 and their numeric tokens checked against the paper. All 64 table labels and all six released macro files are checked. Commands reporting individual candidate results are withheld.
- The eight aggregate PNGs are compared byte for byte against the paper. Creation metadata can vary in PDFs. Two further figures require licensed inputs.
- The unchanged scanner runs on staging and the final package. Sixteen negative fixtures and one allowed fixed command test its rules. The whitelist, file catalogue, byte lengths and SHA-256 hashes are verified against the curated source and built files. The manifest excludes itself.

## Separate private checks

The working analysis rebuilt the entry histories, refitted the Cox models and recalculated landmark risks, differences and intervals with one million county draws and 462 weighted Shield allocations. All eight complete groups agree with their observed fractions. The five Shield bowling comparisons use the same anniversary endpoint as the descriptive risks.

The public summary was tested with private saved fits and diagnostics in a separate directory. All four county resume checks found no pending fits. An additional obsolete unsplit sample and diagnostic file were ignored. Classification counts, envelopes and balanced simulation summaries agree with the working results to tolerance 1e-12 after key alignment. Paired-block bounds agree with the joint frequencies. The private inputs for identity corrections reproduced the five corrected competition objects and the mortality dates.

The full licensed pipeline, raw-source acquisition, long simulations and manuscript PDF compilation were outside these checks. No packages were installed. Locale startup warnings and numeric type promotion during summary reshaping did not prevent verification.
