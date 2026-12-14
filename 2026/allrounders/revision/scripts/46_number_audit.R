# Check the headline numerical claims directly against the released aggregate files. Assert
# model counts, currency comparisons, complete simulation cells and the equality between
# matched decomposition and the regression contrast.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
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
e<-get('extended/marginal_envelope.csv')[match(c('tests','odis','t20is','county','sheffield'),comp)]
check('Corrected envelope endpoints',all(e$certain==c(0,6,16,6,2))&&all(e$possible==c(5,17,33,17,3))&&
 all(round(e$expected_lower,2)==c(1.04,6.30,17.60,7.80,2.18))&&all(round(e$expected_upper,2)==c(8.77,20.59,40.72,24.98,7.14)))
x<-get('checks/rate_floors.csv')[comp=='tests'][match(c('match_match','innings_match','match_ball','innings_ball'),cell)]
check('Fixed-scale Test denominator comparisons',all(x$observed==c(1,6,13,17))&&all(round(x$null_mean,1)==c(45.6,49.8,49.7,53.3)))
x<-get('checks/rarity_references.csv')[comp=='tests'&population=='within dual']
check('Within-role Test reference',nrow(x)==1&&x$N==154&&x$observed==1&&round(x$null_mean,1)==5.0)
x<-get('checks/fig_transition_comparisons.csv')
sh <- x[competition=='sheffield' & comparator=='Bowling role']
check('Shield bowling anniversary endpoint',nrow(sh)==5L &&
  round(100*sh[specification=='raw',comparator_risk],3)==21.610 &&
  abs(sh[specification=='complete_followup',comparator_risk]-35/159)<1e-12)
check('Complete transition contrasts and volume intervals',nrow(x)==20L&&all(x$supported)&&
 all(x[specification=='volume',difference_lower]<0)&&all(x[specification=='volume',difference_upper]>0))
x<-get('checks/transition_period_ratio.csv')
check('Paired period contrast remains inconclusive',all(round(x$late_to_early_ratio,3)==.565)&&all(x$lower<1)&all(x$upper>1))
out <- rbindlist(checks);print(out);stopifnot(all(out$passed))
cat('Aggregate number audit passed. PDF documents are not inputs to this public audit.\n')
