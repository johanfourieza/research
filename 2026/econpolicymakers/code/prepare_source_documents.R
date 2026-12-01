# Extract saved documents for the evidence audit; no new model generation.
suppressPackageStartupMessages(library(jsonlite))
out <- 'submission/data/analysis/evidence_audit_2026_09_09'
dir.create(out,recursive=TRUE,showWarnings=FALSE)
sample <- read.csv('submission/survey/expanded_flags_for_rating.csv',stringsAsFactors=FALSE)
sample <- sample[sample$source_admin=='ai',]
sample <- sample[!duplicated(sample$source_flag_admin),]
sample <- sample[order(sample$policy_id_admin,sample$source_flag_admin),]
rows <- list(); refs <- list(); lines <- character()
for(i in seq_len(nrow(sample))){
 s <- sample[i,]; p<-s$policy_id_admin
 x<-fromJSON(paste0('submission/data/reviews/expanded/',p,'_review.json'),simplifyVector=FALSE)
 ix<-as.integer(sub('.*:','',s$source_flag_admin)); f<-x$flags[[ix]]
 anchor<-if(is.null(f$provision_anchor)) f$provision else f$provision_anchor
 rows[[i]]<-data.frame(policy_id=p,source_flag=ix,rating_id=s$flag_id,anchor=anchor,claim=f$claim,mechanism=f$mechanism)
 elines<-character()
 for(j in seq_along(f$evidence)){
  e<-f$evidence[[j]]; support<-if(is.null(e$supports)) '' else e$supports
  refs[[length(refs)+1L]]<-data.frame(policy_id=p,source_flag=ix,rating_id=s$flag_id,citation_index=j,citation=e$citation,support_claim=support,anchor=anchor,claim=f$claim)
  elines<-c(elines,paste0('SOURCE: ',e$citation,'\nATTRIBUTED: ',support))
 }
 lines<-c(lines,paste0('## ',p,':',ix,' (',s$flag_id,')\nANCHOR: ',anchor,'\nCLAIM: ',f$claim,'\nMECHANISM: ',f$mechanism,'\n',paste(elines,collapse='\n'),'\n'))
}
write.csv(do.call(rbind,rows),paste0(out,'/rated_claims.csv'),row.names=FALSE,fileEncoding='UTF-8')
write.csv(do.call(rbind,refs),paste0(out,'/citation_claim_pairs.csv'),row.names=FALSE,fileEncoding='UTF-8')
writeLines(lines,paste0(out,'/rated_claims_readable.md'),useBytes=TRUE)
human<-list()
for(i in c(1,2,4,5)){
 x<-fromJSON(paste0('submission/data/ratings/human_flags/econ_',i,'.json'),simplifyVector=FALSE)
 for(j in seq_along(x$flags)) {f<-x$flags[[j]];human[[length(human)+1L]]<-data.frame(human_id=paste0('H',i,'_',j),writer=paste0('econ',i),entry=j,provision=f$provision,claim=f$claim,mechanism=f$mechanism)}
}
write.csv(do.call(rbind,human),paste0(out,'/human_entries.csv'),row.names=FALSE,fileEncoding='UTF-8')
cat(length(rows),'rated concerns;',length(refs),'citation attachments;',length(human),'human entries\n')
