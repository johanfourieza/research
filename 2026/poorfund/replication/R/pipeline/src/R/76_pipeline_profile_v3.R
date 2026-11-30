local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_pipeline_profile_v3.R -- R startup profile that logs every stage's file I/O
# =====================================================================================
# Purpose. 76_run_ledger_pipeline_v3.R sets R_PROFILE_USER to this file, so each child
# Rscript loads it before running its stage. It traces the common readers and writers,
# appends one JSON line {stage, script, kind, path} per call to the file named in
# LEDGER_IO_LOG, and stops the stage if it tries to write outside output/data/v3 or into
# verification/, updates/, probate_* or linkage*. The JSON log is the raw material of
# PIPELINE_MANIFEST_v3.csv. Without LEDGER_IO_LOG set the file does nothing.
# Not run directly. Needs jsonlite, readr and readxl installed (loaded at start-up).
#
# LIMITATION: only the functions traced below are logged and guarded: readr::read_csv
# and write_csv, readxl::read_excel, base readRDS, saveRDS, readLines, writeLines and
# source. Reads or writes through other functions (base read.csv, cat(file=),
# file.copy, Rprof, tools::md5sum, readr::write_rds) leave no manifest row and are not
# checked against the output scope. Manifest inputs and outputs are therefore a lower
# bound on what a stage touches.
# The output scope uses the relative path 'output/data/v3': the working directory must
# be the project root.
# =====================================================================================
# Optional R startup profile, active only in the authorised ledger driver.
if(nzchar(Sys.getenv('LEDGER_IO_LOG'))) {
 # Record one I/O event. The 'ledger.recording' option stops recursion when the tracer
 # itself reads or writes (for example jsonlite or cat below).
 .ledger_record <- function(kind,path) {
  if(isTRUE(getOption('ledger.recording')))return(invisible(NULL))
  options(ledger.recording=TRUE);on.exit(options(ledger.recording=FALSE))
  if(!is.character(path)||!length(path))return(invisible(NULL))
  path<-path[1];if(!nzchar(path))return(invisible(NULL))
  if(kind=='input' && Sys.getenv('V3_SKIP_VERIFICATION')=='1' && grepl('/verification/',gsub('\\','/',path,fixed=TRUE),fixed=TRUE))stop('Verifier read attempted while validation is disabled: ',path)
  if(kind=='output') {
   resolved<-normalizePath(path,winslash='/',mustWork=FALSE)
   permitted<-paste0(normalizePath('output/data/v3',winslash='/'),'/')
   if(!startsWith(resolved,permitted)||grepl('/verification/|/updates/|/probate_|linkage',resolved,ignore.case=TRUE))stop('Ledger build attempted an unauthorised output: ',path)
  }
  # Name the innermost file being source()d: base::source() keeps it in a local
  # variable 'ofile'. That is an internal detail of base R and could change between
  # R versions; if absent, the stage name is used.
  frames<-sys.frames();ss<-character()
  for(fr in frames)if(exists('ofile',envir=fr,inherits=FALSE)) {
   f<-get('ofile',envir=fr);if(is.character(f)&&length(f)==1)ss<-c(ss,f)
  }
  script<-if(length(ss))tail(ss,1) else Sys.getenv('LEDGER_STAGE')
  row<-jsonlite::toJSON(list(stage=Sys.getenv('LEDGER_STAGE'),script=script,kind=kind,path=path),auto_unbox=TRUE)
  cat(row,'\n',file=Sys.getenv('LEDGER_IO_LOG'),append=TRUE)
 }
 # Install the tracers. The argument names (file, path, con) are those of each function.
 suppressPackageStartupMessages(loadNamespace('readr'))
 suppressPackageStartupMessages(loadNamespace('readxl'))
 trace('read_csv',where=asNamespace('readr'),tracer=quote(.ledger_record('input',file)),print=FALSE)
 trace('write_csv',where=asNamespace('readr'),tracer=quote(.ledger_record('output',file)),print=FALSE)
 trace('read_excel',where=asNamespace('readxl'),tracer=quote(.ledger_record('input',path)),print=FALSE)
 trace('readRDS',where=baseenv(),tracer=quote(.ledger_record('input',file)),print=FALSE)
 trace('saveRDS',where=baseenv(),tracer=quote(.ledger_record('output',file)),print=FALSE)
 trace('readLines',where=baseenv(),tracer=quote(.ledger_record('input',con)),print=FALSE)
 trace('writeLines',where=baseenv(),tracer=quote(.ledger_record('output',con)),print=FALSE)
 trace('source',where=baseenv(),tracer=quote(.ledger_record('source',file)),print=FALSE)
}
