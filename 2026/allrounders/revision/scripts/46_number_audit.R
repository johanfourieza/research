# Check the headline numerical claims directly against the released aggregate files. Assert
# model counts, currency comparisons, complete simulation cells and the equality between
# matched decomposition and the regression contrast.
# Paper exhibits: Audit headline counts, model ranges, simulation completeness and matched decomposition in Tables 2-8.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/matched_decomposition.csv
#   - results/extended/promotion_landmark_risks.csv
#   - results/extended/rarity_reference.csv
#   - results/extended/role_contrasts.csv
#   - results/extended/simulation_balanced_summary.csv
#   - results/extended/table2_exhibit_data.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - Console assertions only; no files are written.
# Run order: run_replication.R aggregate; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

args <- commandArgs(FALSE)
revision_dir <- dirname(dirname(normalizePath(sub('^--file=', '', args[grepl('^--file=', args)]))))
suppressPackageStartupMessages(library(data.table))
# Read one aggregate CSV relative to results/ and return its data table for the numerical
# assertions.
get <- function(f)fread(file.path(revision_dir,'results',f))
# Append a named pass/fail assertion to the audit collection; any false result will fail the
# script.
checks <- list();check <- function(n,x)checks[[length(checks)+1L]] <<- data.table(check=n,passed=isTRUE(x))
r <- get('extended/rarity_reference.csv');x <- r[comp=='tests' & variant=='Stratified' & type=='Raw means' & floor_quantile==.5]
check('Test raw count and re-pairing reference',nrow(x)==1L && x$observed==1L && round(x$null_mean,1)==45.6)
m <- get('extended/marginal_counts.csv');e <- get('extended/marginal_envelope.csv')[comp=='tests']
check('Seven models per competition',nrow(m)==35L && all(m[,.N,by=comp]$N==7L))
check('Test sensitivity range',e$model_count_min==0 && e$model_count_max==3 && round(e$posterior_expected_min,2)==2.37 && round(e$posterior_expected_max,2)==4.83)
t <- get('extended/table2_exhibit_data.csv')
check('Test evaluable denominator',t[comp=='tests',eligible]==677L)
check('Containment and wicket counts',identical(as.integer(t[match(c('odis','t20is'),comp),independent]),c(10L,22L)) && identical(as.integer(t[match(c('odis','t20is'),comp),native_wicket_count]),c(3L,4L)))
r <- get('extended/promotion_landmark_risks.csv')
check('Domestic landmark risks',all(round(100*r[role=='All-round role'][match(c('county','sheffield'),comp),estimate],1)==c(15.9,35.0)) && all(round(100*r[role=='Batting role'][match(c('county','sheffield'),comp),estimate],1)==c(7.0,19.8)))
s <- get('extended/simulation_balanced_summary.csv')
check('Balanced simulation cells',nrow(s)==5L*6L*7L*3L*10L && all(s[comp=='tests',replications]==50L) && all(s[comp!='tests',replications]==30L))
g <- get('extended/role_contrasts.csv');d <- get('extended/matched_decomposition.csv')
gap <- d[weighting=='Matched player' & measure=='gap'];comparison <- merge(gap,g[discipline=='bowl'],by=c('comp','cohort'))
check('Matched coefficient decomposition',nrow(comparison)>0L && all(abs(comparison$estimate-comparison$difference)<1e-8))
out <- rbindlist(checks);print(out);stopifnot(all(out$passed))
cat('Aggregate number audit passed. PDF documents are not inputs to this public audit.\n')
