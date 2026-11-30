# One path configuration for the release. External data are read only, never copied.
v3_find_root<-function() {
 configured<-Sys.getenv('CHURCH_CREDIT_ROOT')
 if(nzchar(configured)) {
  if(!file.exists(file.path(configured,'src/R/71_inventory_ledger_geometry_v3.R')))stop('CHURCH_CREDIT_ROOT is not a Church Credit project root: ',configured)
  return(normalizePath(configured,winslash='/',mustWork=TRUE))
 }
 argv<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 frames<-vapply(sys.frames(),function(f)if(exists('ofile',f,inherits=FALSE)&&is.character(f$ofile))f$ofile[1] else '',character(1))
 starts<-c(dirname(sub('^--file=','',argv)),dirname(frames[nzchar(frames)]),getwd())
 for(start in starts) {
  p<-normalizePath(start,winslash='/',mustWork=FALSE)
  repeat {
   if(file.exists(file.path(p,'src/R/71_inventory_ledger_geometry_v3.R')))return(p)
   parent<-dirname(p);if(identical(parent,p))break;p<-parent
  }
 }
 stop('Cannot locate project root. Set CHURCH_CREDIT_ROOT or run a release script from its installed location.')
}
v3_root<-v3_find_root()
v3_external<-function(kind) {
 env<-switch(kind,prices='CHURCH_CREDIT_PRICES',probate='CHURCH_CREDIT_PROBATE',stop('Unknown external input: ',kind))
 p<-Sys.getenv(env,unset=file.path(v3_root,'external',kind))
 if(!dir.exists(p))stop('Missing ',kind,' input directory: ',p,'. Set ',env,' to the existing read-only data project; see DATA_INPUTS.md.')
 normalizePath(p,winslash='/',mustWork=TRUE)
}
v3_price_data<-function() {
 p<-v3_external('prices');candidates<-c(p,file.path(p,'data'),file.path(p,'paper/v2/data'))
 found<-candidates[file.exists(file.path(candidates,'annual_inflation_1700_1834.csv'))]
 if(!length(found))stop('CHURCH_CREDIT_PRICES must contain annual_inflation_1700_1834.csv directly or under paper/v2/data.')
 found[1]
}
v3_verification_available<-function(paths=character()) {
 ok<-Sys.getenv('V3_SKIP_VERIFICATION')!='1' && all(file.exists(paths))
 if(!ok)message('Skipping optional verifier comparison: disabled or required verifier files absent.')
 ok
}
v3_rscript<-function()file.path(R.home('bin'),'Rscript')
v3_has_verifiers<-function(component='ledger') {
 requirements<-read.csv(file.path(v3_root,'src/R/verification_requirements_v3.csv'),stringsAsFactors=FALSE)
 v3_verification_available(file.path(v3_root,requirements$path[requirements$component==component]))
}
v3_relative<-function(p) {
 p<-gsub('\\','/',p,fixed=TRUE);prefix<-paste0(v3_root,'/')
 result<-ifelse(startsWith(p,prefix),substring(p,nchar(prefix)+1),p)
 for(kind in c('PROBATE','PRICES')) {
  configured<-Sys.getenv(paste0('CHURCH_CREDIT_',kind))
  if(nzchar(configured)) {
   configured<-paste0(normalizePath(configured,winslash='/',mustWork=FALSE),'/')
   result<-ifelse(startsWith(p,configured),paste0('@',kind,'/',substring(p,nchar(configured)+1)),result)
  }
 }
 result
}
# Sources in the historical scripts are project-relative.
setwd(v3_root)
# C collation is available on every supported platform; no OS-specific locale name is used.
invisible(Sys.setlocale('LC_COLLATE','C'))
options(readr.num_threads=1)
