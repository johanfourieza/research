# Run from the project root, after prepare_source_documents.R.
# Summarises explicit editorial judgements; does not infer correctness or call models.
suppressPackageStartupMessages(library(jsonlite))
suppressPackageStartupMessages(library(dplyr))
audit_dir <- 'submission/data/analysis/evidence_audit_2026_09_09'
read_audit <- function(name) read.csv(file.path(audit_dir,name),stringsAsFactors=FALSE,fileEncoding='UTF-8')
pairs <- read_audit('citation_claim_pairs.csv')
checks <- read_audit('source_support_checks.csv')
humans <- read_audit('human_coverage.csv')
stopifnot(nrow(pairs)==85L,n_distinct(pairs$citation)==81L,nrow(checks)==8L,nrow(humans)==16L)
keys <- c('policy_id','source_flag','citation_index')
stopifnot(!anyDuplicated(checks[keys]),nrow(anti_join(checks,pairs,by=keys))==0L)
support <- left_join(pairs,checks,by=keys) %>%
 mutate(support_check_status=if_else(is.na(assessment),'not_assessed_in_targeted_audit','source_checked'))
write.csv(support,file.path(audit_dir,'citation_support_ledger.csv'),row.names=FALSE,fileEncoding='UTF-8')
counts <- humans %>% count(raw_coverage,final_coverage,name='entries')
write.csv(counts,file.path(audit_dir,'human_coverage_counts.csv'),row.names=FALSE)
stopifnot(sum(humans$final_coverage=='full')==3L,
          sum(humans$final_coverage=='partial')==3L,
          sum(humans$final_coverage=='none')==9L,
          sum(humans$final_coverage=='not_applicable')==1L,
          all(humans$raw_coverage==humans$final_coverage))
raw_dir <- 'submission/data/reviews/expanded_raw/pie_2026/specialists'
raw_files <- list.files(raw_dir,pattern='[.]json$',full.names=TRUE)
raw <- setNames(lapply(raw_files,function(p) fromJSON(p,simplifyVector=FALSE)),
                sub('[.]json$','',basename(raw_files)))
final <- fromJSON('submission/data/reviews/expanded/pie_2026_review.json',simplifyVector=FALSE)
passages <- list()
for(i in seq_len(nrow(humans))){
 h <- humans[i,]
 for(stage in c('raw','final')){
  matches <- as.character(h[[paste0(stage,'_matches')]])
  if(is.na(matches)||!nzchar(matches)) next
  for(m in strsplit(matches,';',fixed=TRUE)[[1]]){
   if(stage=='raw'){
    field <- sub('\\[.*','',m); index <- as.integer(sub('.*\\[([0-9]+)\\]','\\1',m))
    f <- raw[[field]]$flags[[index]]
   } else f <- final$flags[[as.integer(m)]]
   stopifnot(!is.null(f),!is.null(f$claim),!is.null(f$mechanism))
   passages[[length(passages)+1L]] <- data.frame(human_id=h$human_id,stage=stage,
    location=m,claim=f$claim,mechanism=f$mechanism,stringsAsFactors=FALSE)
  }
 }
}
write.csv(bind_rows(passages),file.path(audit_dir,'human_matched_passages.csv'),row.names=FALSE,fileEncoding='UTF-8')
cat('85 citation attachments: 8 targeted support checks, 77 not assessed.\n')
print(counts)
cat('All human matches resolve to saved output passages. No new API calls.\n')
