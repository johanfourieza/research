local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_finalize_pipeline_manifest_v3.R -- write PIPELINE_MANIFEST_v3.csv and final status
# =====================================================================================
# Purpose. Run last (run_order 12), sourced inside 76_run_ledger_pipeline_v3.R after the
# eleven stages. It turns the JSON I/O log into one manifest row per (stage, script
# sourced within it, output file), with the MD5 of each script and output; checks that
# every logged write was in the authorised scope; pools the build acceptance checks of
# stages 8, 9 and 11; rewrites two sentences of COLLECTION_REPORT.md and appends the
# "Pipeline verification status" section; and stops if any check or stage failed.
#
# Inputs (output/data/v3/): ledger_pipeline_io_v3.jsonl, ledger_pipeline_run_status_v3
# .csv, the driver's PIPELINE_MANIFEST_v3.csv, ledger_all_rounds_regression_summary_v3
# .csv, ledger_round3_acceptance_checks_v3.csv, fund_collection_acceptance_checks_v3.csv,
# ledger_revision_validation_v3.csv, fund_lifetime_stockflow_bounds_v3.csv,
# COLLECTION_REPORT.md.
# Outputs: PIPELINE_MANIFEST_v3.csv, ledger_pipeline_output_scope_checks_v3.csv,
# ledger_pipeline_acceptance_checks_v3.csv, COLLECTION_REPORT.md (edited in place).
# Not meant to be run on its own: it needs the files the driver has just written.
#
# Manifest conventions. output_md5 is the hash of the file as it stands at the end of
# the run; a later stage may have overwritten an output an earlier stage wrote (e.g.
# LEDGER_BUILD_REPORT.md is written by stages 3, 5, 6, 7 and 8). Published paths are
# project-relative or external-input aliases. The manifest's own hash is excluded.
# producer_stage_md5 retains the earlier producer hash when recorded; output_md5
# always describes the final file after report assembly.
# =====================================================================================
# Finalise the observed I/O manifest with final and available producer-stage hashes.
suppressPackageStartupMessages(library(tidyverse))
out<-'output/data/v3'
# Read the I/O log, the stage status and the driver's provisional manifest.
io<-map_dfr(readLines(file.path(out,'ledger_pipeline_io_v3.jsonl'),warn=FALSE),~as_tibble(jsonlite::fromJSON(.x))) |> mutate(event_order=row_number())
status<-read_csv(file.path(out,'ledger_pipeline_run_status_v3.csv'),show_col_types=FALSE)
old<-read_csv(file.path(out,'PIPELINE_MANIFEST_v3.csv'),show_col_types=FALSE)
norm<-function(p)normalizePath(p,winslash='/',mustWork=FALSE)
allowed<-function(p)startsWith(norm(p),paste0(norm(out),'/')) & !grepl('/verification/|/updates/|/probate_|linkage',norm(p),ignore.case=TRUE)
# Every traced write must lie in the authorised ledger output scope.
outputs<-unique(io$path[io$kind=='output'])
stopifnot(all(vapply(outputs,allowed,logical(1))))
# One manifest row per stage x sourced script x output; helper scripts with no output
# get one row with output NA. inputs = files read plus scripts sourced, excluding R
# library metadata (/Meta/).
manifest<-map_dfr(seq_len(nrow(status)),function(i){
 st<-status$script[i];z<-io |> filter(stage==st)
 sources<-bind_rows(tibble(script=st,source_event_order=min(z$event_order)),z |> filter(kind=='source') |> transmute(script=path,source_event_order=event_order))
 map_dfr(seq_len(nrow(sources)),function(j){
  sc<-sources$script[j];a<-z |> filter(script==sc)
  inp<-sort(unique(c(a$path[a$kind=='input' & !grepl('/Meta/',a$path)],a$path[a$kind=='source'])))
  op<-unique(a$path[a$kind=='output']);if(!length(op))op<-NA_character_
  map_dfr(op,function(p){prior<-old |> filter(run_order==i,script==sc,output==p)
   tibble(run_order=i,source_order=j,source_event_order=sources$source_event_order[j],entrypoint=st,script=sc,
    script_md5=if(file.exists(sc))unname(tools::md5sum(sc)) else NA_character_,
    inputs=paste(inp,collapse=';'),output=p,
    output_md5=if(!is.na(p)&&file.exists(p))unname(tools::md5sum(p)) else NA_character_,
    producer_stage_md5=if(nrow(prior))prior$output_md5[1] else NA_character_,
    exit_code=status$exit_code[i],
    note=if(is.na(p))'Definitions/helper or no direct output; calls execute under entrypoint' else 'output_md5 is the final file; later stages may overwrite a shared output path')
  })
 })
})
write_csv(manifest,file.path(out,'PIPELINE_MANIFEST_v3.csv'))
guard<-tibble(output=outputs,authorised_path=vapply(outputs,allowed,logical(1)))
write_csv(guard,file.path(out,'ledger_pipeline_output_scope_checks_v3.csv'))
# Pool the build acceptance checks: 76_round3_assertions (stage 8), 77 collection
# checks (stage 11) and the build-invariant rows of 76_validate_revision (stage 9).
# Independent-verifier agreement rows are deliberately not pooled here: a disagreement
# with a verifier sample is reported, not treated as a build failure.
source('src/R/verifier_agreement_both_v3.R')
paired_agreement<-if(v3_has_verifiers('ledger'))agreement_both_v3() else tibble(sample='Optional verifier comparisons skipped',rows=NA_integer_,agree=NA_integer_)
if(!v3_has_verifiers('ledger'))write_csv(paired_agreement,file.path(out,'ledger_all_rounds_regression_summary_v3.csv'))
reg<-read_csv(file.path(out,'ledger_all_rounds_regression_summary_v3.csv'),show_col_types=FALSE)
build<-bind_rows(
 read_csv(file.path(out,'ledger_round3_acceptance_checks_v3.csv'),show_col_types=FALSE) |> select(check,pass),
 read_csv(file.path(out,'fund_collection_acceptance_checks_v3.csv'),show_col_types=FALSE) |> select(check,pass),
 read_csv(file.path(out,'ledger_revision_validation_v3.csv'),show_col_types=FALSE) |> filter(scope=='build invariant') |> transmute(check,pass=passed))
write_csv(build,file.path(out,'ledger_pipeline_acceptance_checks_v3.csv'))
# Refresh the stock-flow envelope sentence of COLLECTION_REPORT.md from the final
# fund_lifetime_stockflow_bounds_v3.csv, fix the wording of the 25-shortfall sentence,
# and replace any earlier "Pipeline verification status" section.
# LIMITATION: the envelope (about 96.9-99.3 per cent, 1719-1825) is conditional on
# inferred 6% principal, coverage scaling and interpolated gap-year charges; it is not
# an identified cash-collection interval (COLLECTION_REPORT.md).
report<-file.path(out,'COLLECTION_REPORT.md');txt<-readLines(report,encoding='UTF-8')
rr<-read_csv(file.path(out,'fund_lifetime_stockflow_bounds_v3.csv'),show_col_types=FALSE) |> filter(period=='1719-1825')
txt[startsWith(txt,'The conditional fund stock-flow envelope is')]<-paste('The conditional fund stock-flow envelope is',paste(round(100*rr$conditional_cash_lower,2),round(100*rr$conditional_eventual_upper,2),sep=' to '),'%. This is not a sharp identified cash-collection interval: its upper endpoint credits surviving claims and its lower endpoint depends on inferred principal, coverage scaling and gap-charge interpolation.')
txt[startsWith(txt,'These 50/26/12/10/2-type shares')]<-'These 50/26/12/10/2-type shares describe the selected verifier sample, not a newly identified population decomposition. The row-by-row trace file retains the evidence and rebuilt lifetime amounts; successor transfer alone does not prove later payment.'
marker<-which(txt=='Pipeline verification status:');if(length(marker))txt<-head(txt,marker[1]-1)
md<-function(x)c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(as.data.frame(x),1,function(r)paste('|',paste(r,collapse=' | '),'|')))
# Append the status section: stage exit codes, pooled acceptance checks and the
# independent sample agreement table.
# LIMITATION: sample agreement is partial in several rounds (e.g. round-1 accounts 23 of
# 30, round-2 accounts 23 of 40, round-3 concentration 2 of 6); see the table itself.
txt<-c(txt,'','Pipeline verification status:','',paste(sum(status$exit_code==0),'of',nrow(status),'entrypoint scripts exited successfully;',sum(build$pass),'of',nrow(build),'build acceptance checks pass. Independent sample agreement is separate:'),'',md(reg),'',
 'Round-two monetary fields are distinguished from the redefined unpaid_interest_current measure in ledger_round2_account_recheck_v3.csv. That verifier used contemporaneous shortfall; the rebuilt measure uses prior-year interest due and excludes unassessable entry/gap years. Legacy comparisons remain alongside current values. Concentration benchmarks also change when institutional accounts are removed. These definition/scope differences remain visible rather than silently passed.',
 'Posting-level build corrections: ledger_round4_closing_reclassifications_v3.csv lists every reclassified closing; ledger_round4_restored_advances_v3.csv lists restored advances; ledger_round4_institutional_exclusions_v3.csv lists excluded institutional account-years. The 61 unknown-exit audit, including the 47 verifier candidates, is ledger_round4_47_relink_recheck_v3.csv.',
 'Every observed write path is inside the authorised ledger output directory; no verification, probate, linkage or updates path was written. Full I/O events are in ledger_pipeline_io_v3.jsonl. Manifest output hashes refer to final files; shared output paths may be overwritten by later stages. Cache RDS files embed source signatures, so comment changes can alter cache hashes while analytical CSV hashes remain unchanged.')
writeLines(enc2utf8(txt),report,useBytes=TRUE)
ledger_report<-file.path(out,'LEDGER_BUILD_REPORT.md')
lt<-readLines(ledger_report,encoding='UTF-8')
if(!v3_has_verifiers('ledger'))lt<-c(lt,'','Optional verifier comparisons skipped.')
if(v3_has_verifiers('ledger'))lt<-c(lt,'','## Original and amended verifier expectations','',md(paired_agreement),'','Both sets are compared with the final panel. Field-level amendments and raw posting evidence are in ledger_round1_expectation_audit_v3.csv and ledger_round2_expectation_audit_v3.csv. Original means the verifier numeric columns as written; round-two narrative corrections are a separate amended comparison.')
writeLines(enc2utf8(lt),ledger_report,useBytes=TRUE)
# The report was just finalised: refresh its final hash, never hash the manifest
# into itself. Include finalizer-created products as a final pipeline stage.
manifest$output_md5[manifest$output==report | endsWith(coalesce(manifest$output,''),'/COLLECTION_REPORT.md')]<-unname(tools::md5sum(report))
made<-c(report,ledger_report,if(v3_has_verifiers('ledger'))file.path(out,c('ledger_original_and_amended_agreement_v3.csv','ledger_original_and_amended_field_rechecks_v3.csv')) else character(),file.path(out,'ledger_all_rounds_regression_summary_v3.csv'),file.path(out,'ledger_pipeline_output_scope_checks_v3.csv'),file.path(out,'ledger_pipeline_acceptance_checks_v3.csv'))
manifest<-bind_rows(manifest,tibble(run_order=nrow(status)+1L,source_order=1L,source_event_order=max(io$event_order)+1L,
 entrypoint='src/R/76_finalize_pipeline_manifest_v3.R',script='src/R/76_finalize_pipeline_manifest_v3.R',
 script_md5=unname(tools::md5sum('src/R/76_finalize_pipeline_manifest_v3.R')),
 inputs=paste(file.path(out,c('ledger_pipeline_io_v3.jsonl','ledger_pipeline_run_status_v3.csv','ledger_all_rounds_regression_summary_v3.csv','ledger_round3_acceptance_checks_v3.csv','fund_collection_acceptance_checks_v3.csv','ledger_revision_validation_v3.csv','fund_lifetime_stockflow_bounds_v3.csv','COLLECTION_REPORT.md')),collapse=';'),
 output=made,output_md5=unname(tools::md5sum(made)),producer_stage_md5=unname(tools::md5sum(made)),exit_code=0,
 note='Final manifest/report assembly; manifest excludes its own recursive hash'))
# Add a run_order 0 row for the driver itself and its logs.
driver_outputs<-c(file.path(out,status$log),file.path(out,'ledger_pipeline_io_v3.jsonl'),file.path(out,'ledger_pipeline_run_status_v3.csv'),file.path(out,'ledger_protected_files_check_v3.csv'))
driver_outputs<-driver_outputs[file.exists(driver_outputs)]
manifest<-bind_rows(manifest,tibble(run_order=0L,source_order=1L,source_event_order=0L,
 entrypoint='src/R/76_run_ledger_pipeline_v3.R',script='src/R/76_run_ledger_pipeline_v3.R',
 script_md5=unname(tools::md5sum('src/R/76_run_ledger_pipeline_v3.R')),inputs=paste(status$script,collapse=';'),
 output=driver_outputs,output_md5=unname(tools::md5sum(driver_outputs)),producer_stage_md5=unname(tools::md5sum(driver_outputs)),exit_code=0,
 note='Driver orchestration and runtime logs; log hashes can change without analytical results changing')) |> arrange(run_order,source_order)
# Reports and paired-agreement tables are finalizer outputs; refresh every final hash.
manifest$output_md5<-vapply(manifest$output,function(p)if(!is.na(p)&&file.exists(p))unname(tools::md5sum(p)) else NA_character_,character(1))
manifest$script<-v3_relative(manifest$script);manifest$output<-v3_relative(manifest$output)
manifest$inputs<-vapply(strsplit(manifest$inputs,';',fixed=TRUE),function(p)paste(v3_relative(p),collapse=';'),character(1))
write_csv(manifest,file.path(out,'PIPELINE_MANIFEST_v3.csv'))
# Stop if any pooled acceptance check or any stage failed. The files above have already
# been written by then.
print(reg);print(build |> filter(!pass));stopifnot(all(build$pass),all(status$exit_code==0))
