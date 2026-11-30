source('src/R/config_v3.R')
source('src/R/wording_rules_v3.R')
suppressPackageStartupMessages(library(tidyverse))
out<-'output/data/v3';base<-file.path(out,'round5_baseline')
rd<-function(n,dir=out)read_csv(file.path(dir,n),show_col_types=FALSE,guess_max=Inf)
wr<-function(x,n)write_csv(x,file.path(out,n))
checks<-list();add<-function(check,pass,evidence='')checks[[length(checks)+1]]<<-tibble(check,pass=isTRUE(pass),evidence)
d<-rd('debtor_account_years_v3.csv');old<-rd('debtor_account_years_v3.csv',base);a<-rd('fund_collection_year_audit_v3.csv')
add('Full clean release completed',all(rd('RELEASE_FULL_RUN_STATUS_v3.csv')$exit_code==0))
add('All ledger stages completed',nrow(rd('ledger_pipeline_run_status_v3.csv'))==11 && all(rd('ledger_pipeline_run_status_v3.csv')$exit_code==0))
add('All pooled acceptance checks pass',all(rd('ledger_pipeline_acceptance_checks_v3.csv')$pass))
add('Final dependent ledger replay completed',all(rd('ROUND5_DEPENDENT_REPLAY_STATUS_v3.csv')$exit_code==0))
add('Replay preserved verifier, transcription and pre-annotation inputs',all(rd('ROUND5_REPLAY_PROTECTED_CHECK_v3.csv')$unchanged))
add('Verifier comparisons enabled',!any(rd('RELEASE_FULL_RUN_STATUS_v3.csv')$verification_disabled))
add('All protected ledger files unchanged',all(rd('ledger_protected_files_check_v3.csv')$unchanged))
add('Same account-year membership',setequal(d$account_id,old$account_id))
ix<-match(d$account_id,old$account_id)
add('Every transcribed posting JSON unchanged',identical(d$parsed_lines_transcribed_json,old$parsed_lines_transcribed_json[ix]))
add('2059-name key regression',nrow(rd('ROUND5_2059_NAME_KEYS_v3.csv'))==2059 && all(rd('ROUND5_2059_NAME_KEYS_v3.csv')$pass))
add('Fraction duration examples',all(rd('ROUND5_DURATION_TEST_v3.csv')$pass))
add('Nine fraction-only annual allocation changes enumerated',nrow(rd('ROUND5_FRACTION_ONLY_ANNUAL_CHANGES_v3.csv'))==9)
cases<-tribble(~account_id,~field,~expected,~tolerance,
 'kas_doc_0075:1:273','interest',110,1e-8,
 'kas_doc_0076:1:248','interest',70,1e-8,
 'kas_doc_0069:1:222','interest',32,1e-8,
 'kas_doc_0075:1:273','interest_reconstructed',110,1e-8,
 'kas_doc_0085:1:210','interest_reconstructed',360,1e-8,
 'kas_doc_0084:1:324','interest_reconstructed',44.8/2.4,1e-8,
 'kas_doc_0071:1:217','interest',40,1e-8,
 'kas_doc_0071:1:217','interest_reconstructed',40,1e-8,
 'kas_doc_0055:1:197','interest_reconstructed',62.5,.2,
 'kas_doc_0058:1:291','interest_reconstructed',60,.2,
 'kas_doc_0079:1:152','interest_reconstructed',350,.2,
 'kas_doc_0080:1:285','interest_reconstructed',123.375,1e-8)
cases$actual<-map2_dbl(cases$account_id,cases$field,~a[[.y]][match(.x,a$account_id)])
cases$expectation_source<-ifelse(cases$account_id %in% c('kas_doc_0084:1:324','kas_doc_0071:1:217'),'Coder reading of raw advances or explicit repayment component; not an independent-verifier target','Round-five verifier reading, with exact fractions where supplied amounts identify them')
cases$pass<-abs(cases$actual-cases$expected)<=cases$tolerance
wr(cases,'ROUND5_NAMED_VERIFIER_CASES_v3.csv')
add('All round-five named allocation readings',all(cases$pass),'ROUND5_NAMED_VERIFIER_CASES_v3.csv')
# The full original pool of 12 posting traces in verifier a7 is retained,
# including cases with no new expected numeric value.
sample_ids<-c('kas_doc_0069:1:222','kas_doc_0085:1:210','kas_doc_0075:1:273','kas_doc_0076:1:248','kas_doc_0038:1:136','kas_doc_0037:1:103','kas_doc_0055:1:197','kas_doc_0079:1:152','kas_doc_0080:1:285','kas_doc_0031:1:72','kas_doc_0058:1:291','kas_doc_0069:1:216')
wr(a |> filter(account_id %in% sample_ids),'ROUND5_VERIFIER_POSTING_SAMPLE_v3.csv')
add('All 12 verifier posting traces retained',all(sample_ids %in% a$account_id))
est<-readLines('src/R/73_round2_products_v3.R',encoding='UTF-8');eval(parse(text=trimws(est[grepl('^ estate<-',est)])))
source('src/R/71_inventory_ledger_geometry_v3.R')
add('Estate plurals and surname boundaries',all(estate(c('De Executeuren des boedels van Charles van Cahman','De executeurs des boedels','wed:e Smit','boedel Smit'))) && !any(estate(c('Sweed','Zweed','Wedeman'))))
add('Estate succession events unchanged',nrow(rd('ROUND5_SUCCESSION_CHANGES_v3.csv'))==0)
g<-rd('fund_initial_shortfall_outcomes_v3.csv')
add('Gap categories separated',all(c('gap censored: charged in last year before gap','gap censored: already overdue at gap') %in% g$mechanism) && !any(grepl('unresolved gap,',g$mechanism)))
dec<-rd('fund_deaconry_share_by_decade_v3.csv');odec<-rd('fund_deaconry_share_by_decade_v3.csv',base)
add('Renamed decade mean preserves values',identical(dec$mean_annual_known_book_share,odec$mean_known_book_upper_bound) && !'mean_known_book_upper_bound' %in% names(dec))
identity<-rd('ROUND5_IDENTITY_UNRESOLVED_v3.csv')
marais<-identity |> filter(grepl('Marr?ais',raw_debtor_name,ignore.case=TRUE),between(year,1750,1759))
add('Marais remains one debt with two identity segments',n_distinct(marais$debt_chain_id)==1 && n_distinct(marais$spell_id)==1 && n_distinct(marais$identity_segment_id)==2)
rel<-rd('ledger_round4_47_relink_recheck_v3.csv');rel<-rel |> filter(grepl('Marr?ais',name,ignore.case=TRUE),year==1755)
add('Marais no longer asserted same person',nrow(rel)==1 && rel$recovered && !rel$same_debtor_continuation && rel$status=='Rule recovered same debt; identity unresolved')
add('Financial spell count unchanged',nrow(rd('debtor_spells_v3.csv'))==nrow(rd('debtor_spells_v3.csv',base)))
identity_cash<-rd('ROUND5_IDENTITY_CASH_ATTRIBUTION_v3.csv')
add('Cash crossing unresolved identity is flagged, not asserted same person',nrow(identity_cash)==4 && all(identity_cash$amount_rd[identity_cash$outcome=='cash paid later']==10) && all(identity_cash$amount_rd[identity_cash$outcome=='cash by next annual due']==12) && 'paid within same debt; payer identity unresolved' %in% g$mechanism)
add('Private borrower counts and loan books unchanged',!any(rd('ROUND5_HEADLINE_COMPARISON_v3.csv') |> filter(grepl('headline_private_book',file),grepl('private_debtors|private_book',quantity)) |> pull(changed)))
# Preserve every existing sample recheck, original/amended expectation comparison,
# and probate regression. Field-level differences include disagreement rather
# than treating successful execution as numerical agreement.
files<-list.files(base,pattern='(recheck|regression|requested_checks|expectation_audit|original_and_amended|comparison|sample|precision|reconciliation|reference).*\\.csv$')
files<-files[file.exists(file.path(out,files))]
iofiles<-file.path(out,c('ledger_pipeline_io_v3.jsonl','release_probate_io_v3.jsonl','release_linkage_io_v3.jsonl'))
io<-map_dfr(iofiles,function(p){con<-file(p,open='r');on.exit(close(con));as_tibble(jsonlite::stream_in(con,verbose=FALSE))})
fresh_files<-unique(basename(io$path[io$kind=='output']))
# Finalizer writes occur in the driver after child-process I/O tracing ends;
# its manifest rows provide their build provenance.
manifest<-rd('PIPELINE_MANIFEST_v3.csv')
fresh_files<-unique(c(fresh_files,basename(manifest$output[manifest$entrypoint=='src/R/76_finalize_pipeline_manifest_v3.R'])))
summary<-list();fields<-list()
for(n in files) {
 x<-rd(n,base);y<-rd(n)
 flags<-intersect(names(x),names(y));flags<-flags[grepl('agree|pass|match|within_tol',flags)]
 flags<-flags[vapply(flags,function(v)is.logical(x[[v]])&&is.logical(y[[v]]),logical(1))]
 if(length(flags))for(v in flags)summary[[length(summary)+1]]<-tibble(file=n,measure=v,old_rows=nrow(x),new_rows=nrow(y),old_pass=sum(x[[v]],na.rm=TRUE),new_pass=sum(y[[v]],na.rm=TRUE),old_unassessed=sum(is.na(x[[v]])),new_unassessed=sum(is.na(y[[v]])))
 else summary[[length(summary)+1]]<-tibble(file=n,measure='No Boolean verdict column; full field comparison',old_rows=nrow(x),new_rows=nrow(y),old_pass=NA_integer_,new_pass=NA_integer_,old_unassessed=NA_integer_,new_unassessed=NA_integer_)
 keys<-intersect(c('original_spell_id','account_id','source_row_id','line_id','record_id','spell_id','year','side','field','sample','scenario','period','decade','measure'),intersect(names(x),names(y)))
 if(!length(keys)||anyDuplicated(x[keys])||anyDuplicated(y[keys])){x$.row<-seq_len(nrow(x));y$.row<-seq_len(nrow(y));keys<-'.row'}
 make<-function(z){z$key<-apply(as.data.frame(z[keys]),1,function(a)paste(paste(keys,a,sep='='),collapse=';'));z |> mutate(across(everything(),as.character)) |> select(-all_of(keys)) |> pivot_longer(-key,names_to='field',values_to='value')}
 cmp<-full_join(make(x) |> rename(old=value),make(y) |> rename(new=value),by=c('key','field')) |> filter(coalesce(old,'<NA>')!=coalesce(new,'<NA>')) |> mutate(file=n)
 fields[[length(fields)+1]]<-cmp
}
wr(bind_rows(summary) |> mutate(regenerated_in_clean_run=file %in% fresh_files),'ROUND5_SAMPLE_REGRESSION_SUMMARY_v3.csv');wr(bind_rows(fields),'ROUND5_SAMPLE_FIELD_CHANGES_v3.csv')
reg<-full_join(rd('ledger_all_rounds_regression_summary_v3.csv',base) |> rename(old_rows=rows,old_agree=agree),rd('ledger_all_rounds_regression_summary_v3.csv') |> rename(new_rows=rows,new_agree=agree),by='sample')
wr(reg,'ROUND5_LEDGER_SAMPLE_AGREEMENT_v3.csv')
ans<-bind_rows(checks);wr(ans,'ROUND5_ACCEPTANCE_CHECKS_v3.csv');print(ans,n=Inf,width=150)
stopifnot(all(ans$pass))
