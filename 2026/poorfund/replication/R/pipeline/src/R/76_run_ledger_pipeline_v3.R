local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_run_ledger_pipeline_v3.R -- top-level driver for the v3 church-ledger build
# =====================================================================================
# Purpose. Rebuilds every ledger product used in the paper (fund series, debtor panel,
# spells and debt chains, real series, collection and loss) in one fixed order, each
# stage in a fresh Rscript process, and records what every stage read and wrote.
#
# Historical source. Cape Town Dutch Reformed Church deaconry account books, GEM-K
# 1341-1365, DRC Archive, Stellenbosch, read from the transcribed rows in
# output/data/archive_v2/church_archive_docx_rows_v2.csv.gz (with the document
# inventory), and the loan register Loans.xlsx. Amounts are guilders:stuivers:
# penningen (g + s/20 + p/320). The ledger guilder is 1/3 rixdollar before 1 January
# 1744 and 1/2.4 from then (proven from debtor/probate pairs, round-2 verification
# section 6). Transcribed amounts are never altered: corrections live in *_checked
# columns with their evidence. Missing ledger years are never interpolated.
#
# Run order (run_order in PIPELINE_MANIFEST_v3.csv; every stage is given --overwrite):
#    1  71_inventory_ledger_geometry_v3.R  geometry of the books (documents, folios)
#    2  72_build_fund_series_v3.R          parse the books; capital/interest/alms series
#    3  73_build_debtor_panel_v3.R         debtor account-years, spells, round-1/2 checks
#    4  76_build_real_series_v3.R          deflated capital, yields, register loan sizes
#    5  73_rebuild_round3_v3.R             checked postings, links, register classes,
#                                          products, real series, round-3 checks
#    6  76_round2_validation_v3.R          round-2 sample comparisons (repeat)
#    7  76_round3_validation_v3.R          round-3 comparisons AND duration sensitivity
#    8  76_round3_assertions_v3.R          raw-preservation and acceptance checks
#    9  76_validate_revision_v3.R          build invariants against hard-coded targets
#   10  76_lending_audit_v3.R              before/after audit against a frozen snapshot
#   11  77_collection_and_loss_v3.R        collection, losses, IRRs; sources
#                                          77_lifetime_collection, 77_interest_tracing
#                                          and 76_round4_validation
#   12  76_finalize_pipeline_manifest_v3.R sourced in this session at the end
# Stage 5 sources the scripts of stages 6-8 itself, so 6-8 repeat that work. The repeat
# is deterministic but order-sensitive: stage 6 rewrites LEDGER_BUILD_REPORT.md with the
# round-2 text, and only stages 7 and 8 restore the final round-3 report.
#
# Usage, from the project root (relative paths below assume it is the working dir):
#   Rscript src/R/76_run_ledger_pipeline_v3.R                  clean rebuild
#   Rscript src/R/76_run_ledger_pipeline_v3.R --resume-from=k  restart at stage k (1-11),
#       keeping earlier stages' status rows, I/O log lines and manifest rows; the three
#       caches are deleted only when k = 1.
# Runtime: roughly half an hour on the authors' Windows machine (log timestamps of
# 19 November 2026; stage 5 is the longest). The manifest of that date records a full
# run that stopped at stage 11 and a resume from stage 5 that completed.
#
# Inputs besides the scripts: the archive_v2 transcriptions; Loans.xlsx; the price
# series of the separate price project (resolved through config_v3.R); optional
# independent verifier files under output/data/v3/verification/ (validation only);
# the frozen duration_baseline_spells_v3.csv outside that directory; and
# two frozen snapshots that no stage of this driver creates:
# collection_before_panel_v3.rds (76_lending_audit_v3.R --snapshot) and
# ledger_round4_before_panel_v3.rds (76_round4_inspect_v3.R). Both must exist.
#
# Outputs: the ledger products in output/data/v3/ (never probate_*, linkage* or
# verification/), stage logs ledger_pipeline_NN_v3.log, ledger_pipeline_io_v3.jsonl
# (one JSON line per traced read, write or source call), ledger_pipeline_run_status_v3
# .csv, ledger_protected_files_check_v3.csv and PIPELINE_MANIFEST_v3.csv.
#
# Hashes. Script MD5s are written to the manifest and also form the cache signatures in
# 72_build_fund_series_v3.R. Any edit to a script, comments included, changes
# script_md5 in the manifest and invalidates ledger_parsed_cache_v3.rds and
# ledger_build_cache_v3.rds, forcing a full re-parse. Analytical CSV outputs do not
# depend on comments; cache RDS and log hashes do change.
#
# Platform and packages: Portable Rscript executable. tidyverse
# (readr, dplyr, purrr, tibble) and jsonlite here; stages also need readxl, survival.
# =====================================================================================
# Clean rebuild: discard only the three derived caches, never reference snapshots.
# Other existing outputs are overwritten by their producers, not used as caches.
suppressPackageStartupMessages(library(tidyverse))
# All paths are relative to the working directory, which must be the project root.
root<-normalizePath(getwd(),winslash='/');out<-file.path(root,'output/data/v3')
resume<-grep('^--resume-from=',commandArgs(TRUE),value=TRUE)
start_at<-if(length(resume))as.integer(sub('.*=','',resume[1])) else 1L
stopifnot(start_at>=1,start_at<=11)
stopifnot(file.exists(file.path(root,'src/R/71_inventory_ledger_geometry_v3.R')))
# Guard: hash every verifier, probate and linkage output and scripts 74/75 before the
# run. The same files are hashed again at the end and the build stops if any changed.
protected<-c(list.files(file.path(out,'verification'),recursive=TRUE,full.names=TRUE),
 list.files(out,pattern='probate|linkage',full.names=TRUE),list.files('src/R',pattern='^7[45]',full.names=TRUE))
protected<-protected[!file.info(protected)$isdir]
protected_md5<-tools::md5sum(protected)
# allowed(): paths the driver may delete -- inside output/data/v3 but outside
# verification/, updates/, probate_* and linkage*.
allowed<-function(p)startsWith(normalizePath(p,winslash='/',mustWork=FALSE),paste0(out,'/')) && !grepl('/verification/|/updates/|/probate_|linkage',p,ignore.case=TRUE)
# A clean rebuild deletes only the three source-signature caches. The two frozen
# before-snapshots (*_before_panel_v3.rds) are reference inputs, not caches, and stay.
if(start_at==1)for(n in c('ledger_parsed_cache_v3.rds','ledger_build_cache_v3.rds','debtor_repaired_panel_cache_v3.rds')) {
 p<-file.path(out,n);stopifnot(allowed(p));if(file.exists(p))unlink(p)
}
# The eleven entrypoints; position i is run_order in the manifest.
scripts<-c('71_inventory_ledger_geometry_v3.R','72_build_fund_series_v3.R','73_build_debtor_panel_v3.R',
 '76_build_real_series_v3.R','73_rebuild_round3_v3.R','76_round2_validation_v3.R',
 '76_round3_validation_v3.R','76_round3_assertions_v3.R','76_validate_revision_v3.R',
 '76_lending_audit_v3.R','77_collection_and_loss_v3.R')
# Start a fresh I/O log, or on a resume keep only the lines of stages before start_at.
iofile<-file.path(out,'ledger_pipeline_io_v3.jsonl')
if(start_at==1)writeLines(character(),iofile) else {
 lines<-readLines(iofile,warn=FALSE);keep<-vapply(lines,function(x)jsonlite::fromJSON(x)$stage %in% paste0('src/R/',head(scripts,start_at-1)),logical(1))
 writeLines(lines[keep],iofile)
}
# Each child Rscript loads 76_pipeline_profile_v3.R as its user profile. The profile
# traces readr/readxl/base I/O, appends one JSON line per event to LEDGER_IO_LOG and
# stops any write outside output/data/v3. LEDGER_STAGE names the running stage.
profile<-file.path(root,'src/R/76_pipeline_profile_v3.R')
Sys.setenv(R_PROFILE_USER=profile,LEDGER_IO_LOG=iofile)
# On a resume, carry forward status and manifest rows of the stages already run.
status<-list();records<-list()
if(start_at>1) {
 prior<-read_csv(file.path(out,'ledger_pipeline_run_status_v3.csv'),show_col_types=FALSE) |> filter(run_order<start_at)
 status<-split(prior,seq_len(nrow(prior)))
 records<-list(read_csv(file.path(out,'PIPELINE_MANIFEST_v3.csv'),show_col_types=FALSE) |> filter(run_order>0,run_order<start_at))
}
for(i in seq.int(start_at,length(scripts))) {
 script<-paste0('src/R/',scripts[i]);current_entry<-script;Sys.setenv(LEDGER_STAGE=script)
 log<-file.path(out,paste0('ledger_pipeline_',sprintf('%02d',i),'_v3.log'))
 message('Running ',i,'/',length(scripts),': ',script)
 # Rscript in the installed R bin directory is portable across supported platforms.
 code<-system2(v3_rscript(),c(shQuote(script),'--overwrite'),stdout=log,stderr=log)
 status[[i]]<-tibble(run_order=i,script,exit_code=code,log=basename(log))
 # Hash each producer's outputs immediately, before subsequent stages overwrite.
 lines<-readLines(iofile,warn=FALSE)
 rr<-map_dfr(lines,~as_tibble(jsonlite::fromJSON(.x))) |> filter(stage==script)
 for(sc in unique(c(script,rr$script,rr$path[rr$kind=='source']))) {
  z<-rr |> filter(script==sc);inputs<-paste(sort(unique(z$path[z$kind=='input' & !grepl('/Meta/',z$path)])),collapse=';')
  outputs<-unique(z$path[z$kind=='output']);if(!length(outputs))outputs<-NA_character_
  for(p in outputs)records[[length(records)+1]]<-tibble(run_order=i,script=sc,entrypoint=current_entry,
    inputs,output=p,output_md5=if(!is.na(p)&&file.exists(p))unname(tools::md5sum(p)) else NA_character_,
    script_md5=if(file.exists(sc))unname(tools::md5sum(sc)) else NA_character_,exit_code=code)
 }
 write_csv(bind_rows(records),file.path(out,'PIPELINE_MANIFEST_v3.csv'))
 write_csv(bind_rows(status),file.path(out,'ledger_pipeline_run_status_v3.csv'))
 # A non-zero exit from 76_validate_revision or 76_lending_audit does not stop the run.
 # It surfaces only at the end, when the finaliser and the last stopifnot() fail.
 # Historical verifier disagreements do not stop later evidence production.
 if(code!=0 && !scripts[i] %in% c('76_validate_revision_v3.R','76_lending_audit_v3.R'))stop('Build failed: ',script,'; see ',log)
}
# Driver-level manifest with final hashes; 76_finalize_pipeline_manifest_v3.R rewrites it.
manifest<-bind_rows(records) |> mutate(final_output_md5=map_chr(output,~if(!is.na(.x)&&file.exists(.x))unname(tools::md5sum(.x)) else NA_character_))
write_csv(manifest,file.path(out,'PIPELINE_MANIFEST_v3.csv'))
guard<-tibble(path=names(protected_md5),before_md5=unname(protected_md5),after_md5=unname(tools::md5sum(protected)),unchanged=before_md5==after_md5)
write_csv(guard,file.path(out,'ledger_protected_files_check_v3.csv'))
stopifnot(all(guard$unchanged))
# The finaliser runs in this session, so its own reads and writes are not traced.
print(bind_rows(status));source('src/R/76_finalize_pipeline_manifest_v3.R')
stopifnot(all(bind_rows(status)$exit_code==0))
