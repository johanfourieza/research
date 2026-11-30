# Portable release entry point. Inputs are frozen; only derived caches are cleaned.
argv<-commandArgs(FALSE);self<-sub('^--file=','',argv[grepl('^--file=',argv)][1])
source(file.path(dirname(normalizePath(self,winslash='/',mustWork=TRUE)),'src/R/config_v3.R'))
args<-commandArgs(TRUE);from<-args[grepl('^--from=',args)]
if('--from' %in% args) {
 i<-match('--from',args);if(i==length(args))stop('--from requires a stage name.')
 from<-paste0('--from=',args[i+1])
}
start<-if(length(from))sub('^--from=','',from[1]) else 'ledger'
stages<-c(ledger='src/R/76_run_ledger_pipeline_v3.R',probate='src/R/74_build_probate_credit_v3.R',linkage='src/R/75_describe_linkage_scope_v3.R')
if(start %in% as.character(1:3))start<-names(stages)[as.integer(start)]
if(!start %in% names(stages))stop('--from must be ledger, probate, linkage, or 1, 2, 3.')
out<-file.path(v3_root,'output/data/v3');dir.create(out,recursive=TRUE,showWarnings=FALSE)
started<-Sys.time();status<-list()
for(i in seq.int(match(start,names(stages)),length(stages))) {
 message('Release stage ',names(stages)[i]);t<-Sys.time()
 flag<-if(names(stages)[i]=='linkage')'--refresh-created-v3' else '--overwrite'
 log<-file.path(out,paste0('release_',names(stages)[i],'_v3.log'))
 if(i>=2) {
  iolog<-file.path(out,paste0('release_',names(stages)[i],'_io_v3.jsonl'));writeLines(character(),iolog)
  Sys.setenv(R_PROFILE_USER=file.path(v3_root,'src/R/release_io_profile_v3.R'),V3_RELEASE_STAGE=names(stages)[i],V3_RELEASE_IO_LOG=iolog)
 }
 code<-system2(v3_rscript(),c(shQuote(stages[i]),flag),stdout=log,stderr=log)
 status[[length(status)+1]]<-data.frame(stage=names(stages)[i],exit_code=code,seconds=as.numeric(difftime(Sys.time(),t,units='secs')),verification_disabled=Sys.getenv('V3_SKIP_VERIFICATION')=='1',log=basename(log))
 write.csv(do.call(rbind,status),file.path(out,'RELEASE_RUN_STATUS_v3.csv'),row.names=FALSE)
 if(code!=0)stop('Release stage failed: ',names(stages)[i],'. See ',log)
}
Sys.unsetenv(c('R_PROFILE_USER','V3_RELEASE_STAGE','V3_RELEASE_IO_LOG'))
if(start=='ledger')file.copy(file.path(out,'RELEASE_RUN_STATUS_v3.csv'),file.path(out,'RELEASE_FULL_RUN_STATUS_v3.csv'),overwrite=TRUE)
writeLines(c(capture.output(sessionInfo()),'',capture.output(stringi::stri_info())),file.path(out,'SESSION_INFO_v3.txt'))
pk<-installed.packages();write.csv(pk[,intersect(c('Package','Version','Built'),colnames(pk)),drop=FALSE],file.path(out,'PACKAGE_VERSIONS_v3.csv'),row.names=FALSE)
source('src/R/release_manifest_v3.R')
message('Release completed in ',round(as.numeric(difftime(Sys.time(),started,units='mins')),1),' minutes.')
