# Assemble domestic entry and first-Test dates and flag boundary entries, simultaneous starts
# and deaths requiring verification. These checks determine which histories can enter the
# descriptive transition analysis.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/player_match_county.rds
#   - data/analysis/player_match_sheffield.rds
#   - data/analysis/player_match_tests.rds
#   - data/corrected/source_county.rds
#   - data/corrected/source_sheffield.rds
#   - scripts/analysis_common.R
#   - scripts/promotion_helpers.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/promotion_boundary_entries.csv
#   - audit/execution/promotion_death_queries.csv
#   - audit/execution/promotion_entry_ties.csv
# Run order: run_replication.R source; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'analysis_common.R'))
require_data_gate('domestic-to-Test observed transitions')
dd<-rbindlist(lapply(c('county','sheffield'),function(co){z<-readRDS(file.path(revision_dir,'data/analysis',paste0('player_match_',co,'.rds')));z[,comp:=co];z}),fill=TRUE)
setorder(dd,player,start_date,comp,match_id)
entry<-dd[,.(entry=min(start_date),entry_comp=comp[1],entry_team=team[1],last_end=max(end_date),tie=uniqueN(comp[start_date==min(start_date)])>1),by=player]
tt<-readRDS(file.path(revision_dir,'data/analysis/player_match_tests.rds'))[,.(test=min(start_date)),by=player]
entry<-merge(entry,tt,by='player',all.x=TRUE)
source(file.path(revision_dir,'scripts/promotion_helpers.R'))
entry[,limit:=pmin(add_years(entry,5),cutoff)]
meta<-rbindlist(lapply(c('county','sheffield'),function(co)readRDS(file.path(revision_dir,'data/corrected',paste0('source_',co,'.rds')))$players))
dm<-unique(meta[,.(player,death=as.IDate(death_date))])[!is.na(death)&death<as.IDate('2026-01-01')]
entry<-merge(entry,dm,by='player',all.x=TRUE,allow.cartesian=TRUE)
write_audit(entry[!is.na(death)&death>=entry & death<=limit & (is.na(test)|death<test)],'promotion_death_queries')
write_audit(entry[tie==TRUE],'promotion_entry_ties')
write_audit(entry[entry_comp=='county'&entry<as.IDate('1950-01-01')|entry_comp=='sheffield'&entry<as.IDate('1897-01-01')],'promotion_boundary_entries')
cat('Death and entry-date audit completed\n')
