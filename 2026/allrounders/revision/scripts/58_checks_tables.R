# Render classification and transition tables from public aggregate summaries.
# Inputs: results/checks/*.csv listed below and the rendering expressions in
# 55_classification_checks.R and 56_transition_checks.R. No licensed inputs are read.
# Outputs: paper/tables/checks_*.tex; approximately one second.
# Run order: after 51_aggregate_tables.R in the aggregate route.
# Licence: CC BY 4.0 code; provider records are not distributed.
source(file.path(dirname(sub('^--file=', '', grep('^--file=',commandArgs(FALSE),value=TRUE)[1])), 'classification_helpers.R'))
read_checks <- function(n)fread(file.path(revision_dir,'results/checks',paste0(n,'.csv')))
expressions <- parse(file.path(revision_dir,'scripts/55_classification_checks.R'))
# Load only named presentation helpers, never the enclosing analysis.
for(e in expressions)if(is.call(e)&&identical(e[[1]],as.name('<-'))&&
  as.character(e[[2]])[1]%in%c('fmtI','roleI','tabI'))eval(e)
crossI<-read_checks('workload_benchmark');rarityI<-read_checks('rarity_references')
ratesI<-read_checks('rate_floors');gatesI<-read_checks('eligibility_gates')
sharesI<-read_checks('share_scale');identityI<-read_checks('identity_exclusions')
coverageI<-read_checks('validation_coverage');discrepanciesI<-read_checks('validation_discrepancies')
fsummaryI<-read_checks('forecast_entry_teams')
# The validation display joins two aggregate summaries; it contains no raw comparisons.
for(e in expressions)if(is.call(e)&&identical(e[[1]],as.name('<-'))&&identical(e[[2]],as.name('vaI')))eval(e)
for(e in expressions) {
 if(is.call(e)&&identical(e[[1]],as.name('tabI')))eval(e)
 if(is.call(e)&&identical(e[[1]],as.name('for'))&&identical(e[[2]],as.name('meas')))eval(e)
}
results<-read_checks('fig_transition_comparisons')
period_results<-read_checks('transition_period_ratio')
competitions<-c('county','sheffield')
fmt<-function(x,d=1)ifelse(is.finite(x),classification_fmt(x,d),'--')
ci<-function(l,u,d=1)paste0('[',fmt(l,d),', ',fmt(u,d),']')
expressions<-parse(file.path(revision_dir,'scripts/56_transition_checks.R'))
active<-FALSE
for(e in expressions) {
 if(is.call(e)&&identical(e[[1]],as.name('<-'))&&identical(e[[2]],as.name('spec_labels')))active<-TRUE
 if(active)eval(e)
 if(active&&is.call(e)&&identical(e[[1]],as.name('write_panels')))break
}
cat('Aggregate classification and transition tables rendered.\n')
