# Seal the completed round-nine release after the report has been reviewed.
source('src/R/config_v3.R')
suppressPackageStartupMessages(library(tidyverse))
out<-'output/data/v3'
m<-read_csv(file.path(out,'PIPELINE_MANIFEST_v3.csv'),show_col_types=FALSE) |>
 filter(entrypoint!='src/R/76_round9_finish_v3.R')
made<-c(list.files(out,pattern='^ROUND9_.*[.](csv|md)$',full.names=TRUE),list.files(out,pattern='^headline_.*[.]csv$',full.names=TRUE))
made<-made[!basename(made) %in% c('ROUND9_FINAL_ARTIFACT_HASHES_v3.csv','ROUND9_MANIFEST_HASH_CHECK_v3.csv')]
extra<-tibble(run_order=15L,source_order=1L,source_event_order=NA_integer_,entrypoint='src/R/76_round9_finish_v3.R',script='src/R/76_round9_finish_v3.R',script_md5=unname(tools::md5sum('src/R/76_round9_finish_v3.R')),inputs='output/data/v3/round9_baseline;output/data/v3/verification;output/data/v3/PIPELINE_MANIFEST_v3_pre_round9.csv',output=made,output_md5=unname(tools::md5sum(made)),exit_code=0,note='Round-nine correction register, full headline comparison and row-level sample regressions')
helpers<-c('src/R/76_round9_validate_v3.R','src/R/76_round9_report_v3.R','src/R/76_round9_seal_v3.R')
m<-bind_rows(m,extra,tibble(run_order=15L,source_order=seq_along(helpers)+1L,entrypoint='src/R/76_round9_finish_v3.R',script=helpers,script_md5=unname(tools::md5sum(helpers)),output=NA_character_,output_md5=NA_character_,exit_code=0,note='Round-nine reporting and validation helpers'))
m$output_md5<-vapply(m$output,function(p)if(!is.na(p)&&file.exists(p))unname(tools::md5sum(p)) else NA_character_,character(1))
write_csv(m,file.path(out,'PIPELINE_MANIFEST_v3.csv'))
check<-m |> filter(!is.na(output)) |> mutate(actual_md5=unname(tools::md5sum(output)),pass=actual_md5==output_md5)
write_csv(check,file.path(out,'ROUND9_MANIFEST_HASH_CHECK_v3.csv'))
paths<-list.files(out,full.names=TRUE);paths<-paths[!file.info(paths)$isdir & basename(paths)!='ROUND9_FINAL_ARTIFACT_HASHES_v3.csv']
write_csv(tibble(file=basename(paths),md5=unname(tools::md5sum(paths))),file.path(out,'ROUND9_FINAL_ARTIFACT_HASHES_v3.csv'))
stopifnot(all(check$pass))
