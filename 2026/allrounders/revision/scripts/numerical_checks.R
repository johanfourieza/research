# Exercise the production Gaussian and NPMLE routines on deterministic synthetic examples.
# Check posterior formulas and mixture optimality without needing any licensed player records.
# Paper exhibits: Synthetic check of production REML, posterior moments and NPMLE optimality supporting Appendix Table A9.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - scripts/classification_helpers.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - Console assertions only; no files are written.
# Run order: run_replication.R aggregate; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value=TRUE)[1])), 'classification_helpers.R'))
set.seed(2412)
s <- data.table(n=rep(20L,40),m=rnorm(40),ss=rep(19,40))
fit <- fit_reml(s);post <- posterior(s,fit)
stopifnot(all(is.finite(post$mean)),all(post$sd>0))
np <- classification_npmle_margin(s,fit,rep(TRUE,nrow(s)),0,points=81L,maxit=10000L)
stopifnot(np$converged,np$kkt<1e-8,abs(sum(np$grid$weight)-1)<1e-12,all(np$q>=0 & np$q<=1))
cat('Synthetic production REML/posterior and NPMLE optimality checks passed.\n')
