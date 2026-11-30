# Called after all release stages. Extend the ledger manifest with the two independent builds.
out<-file.path(v3_root,'output/data/v3')
m<-readr::read_csv(file.path(out,'PIPELINE_MANIFEST_v3.csv'),show_col_types=FALSE,num_threads=1)
extra<-c(list.files(out,pattern='^probate_.*[.](csv|rds)$',full.names=TRUE),file.path(out,c('PROBATE_CREDIT_REPORT.md','LINKAGE_SCOPE_REPORT.md','linkage_scope_comparison_v3.csv','timing_rule_attrition_v3.csv','index_construction_v3.csv','recipient_farm_profile_v3.csv','traced_household_candidates_v3.csv')))
extra<-extra[!basename(extra) %in% c('probate_hand_adjudication_v3.csv','probate_prior_assessed_line_ids_v3.csv')]
extra<-extra[file.exists(extra)]
iofiles<-list.files(out,pattern='^release_(probate|linkage)_io_v3[.]jsonl$',full.names=TRUE)
if(length(iofiles)==2) {
 io<-purrr::map_dfr(iofiles,function(p)purrr::map_dfr(readLines(p,warn=FALSE),function(z)if(nzchar(trimws(z)))as.data.frame(jsonlite::fromJSON(z)) else NULL))
 extra<-intersect(extra,unique(io$path[io$kind=='output']))
}
rows<-lapply(extra,function(p){probate<-grepl('probate|PROBATE',basename(p));script<-if(probate)'src/R/74_build_probate_credit_v3.R' else 'src/R/75_describe_linkage_scope_v3.R';data.frame(run_order=if(probate)13L else 14L,source_order=1L,source_event_order=NA_integer_,entrypoint=script,script=script,script_md5=unname(tools::md5sum(script)),inputs='See DATA_INPUTS.md and RELEASE_INPUT_INVENTORY_v3.csv',output=v3_relative(p),output_md5=unname(tools::md5sum(p)),exit_code=0,note='Independent release build; frozen inputs excluded')})
m<-m[!m$entrypoint %in% c('src/R/74_build_probate_credit_v3.R','src/R/75_describe_linkage_scope_v3.R'),]
m<-dplyr::bind_rows(m,dplyr::bind_rows(rows));m$output<-v3_relative(m$output);m$script<-v3_relative(m$script)
readr::write_csv(m,file.path(out,'PIPELINE_MANIFEST_v3.csv'))
baseline<-file.path(out,'STAGE2_OUTPUT_HASHES_v3.csv')
if(file.exists(baseline)) {
 b<-readr::read_csv(baseline,show_col_types=FALSE,num_threads=1)
 b$hash_after<-unname(tools::md5sum(file.path(out,b$file)));b$identical<-!is.na(b$hash_after)&b$hash_before==b$hash_after
 b$reason<-ifelse(b$identical,'Byte-identical Stage 2 and release outputs','Requires inspection; not automatically waived')
 readr::write_csv(b,file.path(out,'STAGE3_HASH_CHECK_v3.csv'))
 message('Stage-2/release comparison: ',sum(b$identical),' identical; ',sum(!b$identical),' different.')
}
