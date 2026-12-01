# Check that the two supplied conceptual table bodies are present. Their definitions describe
# the measurement framework and evidence scope, so they require no estimated quantities or
# licensed data.
# Paper exhibits: Verify the fixed definitions in Table 9 and Appendix Table A45.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - paper/tables/definitions.tex
#   - paper/tables/evidence_scope.tex
# Outputs (private intermediate records are produced only in licensed execution):
#   - Console assertions only; no files are written.
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
stopifnot(all(file.exists(file.path(revision_dir,'paper/tables',c('definitions.tex','evidence_scope.tex')))))
cat('Table 9 and Appendix Table A45: fixed conceptual definitions supplied.\n')
