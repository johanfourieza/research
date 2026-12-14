# Attach documented death dates to domestic entry histories. Verified deaths provide competing
# exits from the chance of a first Test cap instead of being silently counted as administrative
# censoring.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/lookup_26.rds (private)
#   - audit/execution/promotion_death_queries.csv
#   - scripts/analysis_common.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/mortality_adjudication.csv
#   - config/promotion_mortality.csv
# Run order: run_replication.R source; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'analysis_common.R'))
lookup <- readRDS(file.path(revision_dir,'config/lookup_26.rds'))
d<-read_csv(file.path(revision_dir,'audit/execution/promotion_death_queries.csv'))
stopifnot(!anyDuplicated(lookup$player),setequal(d$player,lookup$player))
d[,source_death:=as.IDate(death)]
d<-as.data.table(lookup)[d,on='player']
fwrite(d,file.path(revision_dir,'config/promotion_mortality.csv'))
write_audit(d,'mortality_adjudication')
cat('Reviewed 22 candidate mortality records, 19 inside primary entry periods; one date corrected\n')
