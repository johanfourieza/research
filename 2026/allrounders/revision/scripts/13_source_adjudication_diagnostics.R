# Record independently documented miscounted overs in the scorecard sample. These exceptions
# explain differences between nominal over lengths and actual legal-ball counts without
# treating every discrepancy as an error.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - scripts/revision_common.R
#   - sources/cricsheet/64013.json
#   - sources/cricsheet/573007.json
#   - sources/cricsheet/1153693.json
#   - sources/cricsheet/1272379.json
#   - sources/cricsheet/1233450.json
#   - sources/cricsheet/1444511.json
# Outputs (private intermediate records are produced only in licensed execution):
#   - audit/execution/cricsheet_miscounted_over_adjudications.csv
# Run order: run_replication.R source; position and arguments are fixed in config/run_order.csv.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub("^--file=", "", commandArgs(FALSE)[grepl("^--file=", commandArgs(FALSE))])), "revision_common.R"))
setDTthreads(1)
rows<-list()
for(id in c(64013,573007,1153693,1272379,1233450,1444511)) {
 card<-jsonlite::fromJSON(file.path(revision_dir,"sources/cricsheet",paste0(id,".json")),simplifyVector=FALSE)
 for(j in seq_along(card$innings)) {
  inn<-card$innings[[j]]
  if(length(inn$miscounted_overs))for(no in names(inn$miscounted_overs)) {
   ov<-Filter(function(z)z$over==as.integer(no),inn$overs)[[1]]
   bowler<-unique(vapply(ov$deliveries,function(d)d$bowler,character(1)))
   legal<-sum(vapply(ov$deliveries,function(d)is.null(d$extras$wides)&is.null(d$extras$noballs),logical(1)))
   rows[[length(rows)+1L]]<-data.table(cricsheet_id=id,absolute_innings=j,team=inn$team,over=as.integer(no),bowler=paste(bowler,collapse=";"),legal_deliveries=legal,registered_count=inn$miscounted_overs[[no]]$balls,scorecard_adjustment=6L-legal)
  }
 }
}
write_audit(rbindlist(rows),"cricsheet_miscounted_over_adjudications")
print(rbindlist(rows))
