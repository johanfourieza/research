# Trace release input provenance and enforce the same output boundary for probate/linkage.
if(nzchar(Sys.getenv('V3_RELEASE_IO_LOG'))) {
 .v3_io<-function(kind,path) {
  if(isTRUE(getOption('v3.recording'))||!is.character(path)||length(path)!=1||!nzchar(path))return(invisible(NULL))
  options(v3.recording=TRUE);on.exit(options(v3.recording=FALSE))
  p<-normalizePath(path,winslash='/',mustWork=FALSE)
  if(kind=='input' && Sys.getenv('V3_SKIP_VERIFICATION')=='1' && grepl('/verification/',p,fixed=TRUE))stop('Verifier read attempted while validation is disabled: ',p)
  if(kind=='output') {
   allowed<-paste0(normalizePath('output/data/v3',winslash='/'),'/')
   if(!startsWith(p,allowed)||grepl('/verification/',p,fixed=TRUE))stop('Release write outside output scope: ',p)
  }
  cat(jsonlite::toJSON(list(stage=Sys.getenv('V3_RELEASE_STAGE'),kind=kind,path=p),auto_unbox=TRUE),'\n',file=Sys.getenv('V3_RELEASE_IO_LOG'),append=TRUE)
 }
 suppressPackageStartupMessages(loadNamespace('readr'));suppressPackageStartupMessages(loadNamespace('readxl'))
 for(fun in c('read_csv','write_csv'))local({f<-fun;k<-if(f=='read_csv')'input' else 'output';trace(f,where=asNamespace('readr'),tracer=substitute(.v3_io(K,file),list(K=k)),print=FALSE)})
 trace('read_excel',where=asNamespace('readxl'),tracer=quote(.v3_io('input',path)),print=FALSE)
 trace('readRDS',where=baseenv(),tracer=quote(.v3_io('input',file)),print=FALSE)
 trace('readLines',where=baseenv(),tracer=quote(.v3_io('input',con)),print=FALSE)
 trace('writeLines',where=baseenv(),tracer=quote(.v3_io('output',con)),print=FALSE)
 trace('source',where=baseenv(),tracer=quote(.v3_io('input',file)),print=FALSE)
}
