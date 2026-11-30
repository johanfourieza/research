source('src/R/config_v3.R')
suppressPackageStartupMessages(library(tidyverse))
out<-'output/data/v3';base<-file.path(out,'round6_baseline')
rd<-function(n,dir=out)read_csv(file.path(dir,n),show_col_types=FALSE,guess_max=Inf,num_threads=1)
wr<-function(x,n)write_csv(x,file.path(out,n))
checks<-list();add<-function(check,pass,evidence='')checks[[length(checks)+1]]<<-tibble(check,pass=isTRUE(pass),evidence)
add('Full clean release completed with verification enabled',all(rd('RELEASE_FULL_RUN_STATUS_v3.csv')$exit_code==0) && !any(rd('RELEASE_FULL_RUN_STATUS_v3.csv')$verification_disabled))
add('All eleven ledger stages completed',nrow(rd('ledger_pipeline_run_status_v3.csv'))==11 && all(rd('ledger_pipeline_run_status_v3.csv')$exit_code==0))
add('Final parser and dependent ledger replay completed',all(rd('ROUND6_DEPENDENT_REPLAY_STATUS_v3.csv')$exit_code==0))
add('All pipeline acceptance checks pass',all(rd('ledger_pipeline_acceptance_checks_v3.csv')$pass))
add('Protected verifier files unchanged',all(rd('ledger_protected_files_check_v3.csv')$unchanged))
add('External input hashes match the preceding release',all(rd('ROUND6_EXTERNAL_INPUT_CHECK_v3.csv')$pass))
add('Pre-round-six manifest preserved exactly',unname(tools::md5sum(file.path(out,'PIPELINE_MANIFEST_v3_pre_round6.csv')))==unname(tools::md5sum(file.path(base,'PIPELINE_MANIFEST_v3.csv'))))
add('No transcribed amounts or wording changed',nrow(rd('ROUND6_TRANSCRIPTION_DIFFERENCES_v3.csv'))==0)
d<-rd('debtor_account_years_v3.csv');o<-rd('debtor_account_years_v3.csv',base)
add('Account-year membership unchanged',setequal(d$account_id,o$account_id))
add('All name keys unchanged',identical(d$normalised_name_key,o$normalised_name_key[match(d$account_id,o$account_id)]))
add('Duration examples pass',all(rd('ROUND6_DURATION_TESTS_v3.csv')$pass))
a<-rd('fund_collection_year_audit_v3.csv')
# Retest every previous named numeric expectation, without rewriting round-5 files.
s<-readLines('src/R/validate_round5_release_v3.R',encoding='UTF-8')
aa<-grep('^cases<-tribble',s);bb<-grep("^wr\\(cases,",s)
eval(parse(text=s[aa:(bb-1)]))
wr(cases,'ROUND6_PRIOR_NAMED_VERIFIER_CASES_v3.csv')
add('Round-five named allocation regressions',all(cases$pass))
add('Unread year abbreviation cannot become a months-only settlement',abs(a$interest_reconstructed[a$account_id=='kas_doc_0070:1:263']-106/2.4)<1e-8)
gap<-rd('fund_initial_shortfall_outcomes_v3.csv')
add('Gap lots remain split and unresolved-identity cash is explicit',all(c('gap censored: charged in last year before gap','gap censored: already overdue at gap','paid within same debt; payer identity unresolved') %in% gap$mechanism))
dec<-rd('fund_deaconry_share_by_decade_v3.csv')
add('Deaconry column retains corrected name','mean_annual_known_book_share' %in% names(dec) && !'mean_known_book_upper_bound' %in% names(dec))
rel<-rd('ledger_round4_47_relink_recheck_v3.csv') |> filter(grepl('Marr?ais',name,ignore.case=TRUE),year==1755)
add('Marais remains financial continuity with unresolved identity',nrow(rel)==1 && rel$recovered && !rel$same_debtor_continuation && rel$status=='Rule recovered same debt; identity unresolved')
cases6<-tribble(~account_id,~expected,~reason,
 'kas_doc_0094:1:124',150,'Herbst: two explicit term receipts, f240 plus f120; separate capital closing.',
 'kas_doc_0094:1:112',448.55/2.4,'Schonke: f848.55 cash less explicitly stated f400 capital repayment.',
 'kas_doc_0080:1:318',190/2.4,'de Beer: f144 explicit arrears interest plus f46 in the f846 settlement. Its 11.5-month term independently identifies f800 principal; annual interest f190.',
 'kas_doc_0100:1:86',204/2.4,'Eksteen: f204 cash equals annual charge; separate capital closing preserves principal.',
 'kas_doc_0098:1:158',NA_real_,'Horak: cash settlement, not closing; opening f2833.60 includes f33.60 inherited interest above the f2800 advance. Current charge f120.40 is not all interest received. Strict annual split remains unassessed; reconstructed interest (f2954-f2800)/2.4.',
 'kas_doc_0098:1:196',NA_real_,'Le Roux: cash settlement, not closing; f339.20 opening includes f19.20 above the f320 principal inferred from preceding full-year charges. Current charge f0.30 is not all interest received. Strict annual split remains unassessed; reconstructed interest (f339.50-f320)/2.4.')
cases6<-cases6 |> mutate(expected_reconstructed=case_when(account_id=='kas_doc_0098:1:158'~154/2.4,account_id=='kas_doc_0098:1:196'~19.5/2.4,TRUE~expected),actual=a$interest[match(account_id,a$account_id)],reconstructed=a$interest_reconstructed[match(account_id,a$account_id)],pass=((is.na(actual)&is.na(expected)) | (!is.na(actual)&!is.na(expected)&abs(actual-expected)<1e-8)) & abs(reconstructed-expected_reconstructed)<1e-8)
wr(cases6,'ROUND6_SIX_NAMED_CASES_v3.csv');add('All six round-six readings',all(cases6$pass))
guards<-rd('ROUND6_CASSA_CLOSING_DECISIONS_v3.csv') |> filter(grepl('Lakenberg|Rossouw|Bernhardi$|Philips|Bijleveld|van Schalkwijk|Jacobus Johannes Smuts|Christoffel Coetzee',raw_debtor_name) | grepl('capitael der arme',description_raw,ignore.case=TRUE))
wr(guards,'ROUND6_TRUE_CLOSING_REGRESSION_v3.csv');add('Twelve true cash-labelled carry-forwards retained, including early capital-account closings',nrow(guards)==12 && all(guards$new_category=='closing'))
reg<-full_join(rd('ledger_all_rounds_regression_summary_v3.csv',base) |> rename(old_rows=rows,old_agree=agree),rd('ledger_all_rounds_regression_summary_v3.csv') |> rename(new_rows=rows,new_agree=agree),by='sample')
wr(reg,'ROUND6_LEDGER_SAMPLE_AGREEMENT_v3.csv')
files<-list.files(base,pattern='(recheck|regression|requested_checks|expectation_audit|original_and_amended|comparison|sample|precision|reconciliation|reference).*\\.csv$')
files<-files[grepl('^[a-z]',files) & file.exists(file.path(out,files))]
summary<-list();fields<-list()
for(n in files) {
 x<-rd(n,base);y<-rd(n)
 flags<-intersect(names(x),names(y));flags<-flags[grepl('agree|pass|match|within_tol',flags)]
 flags<-flags[vapply(flags,function(v)is.logical(x[[v]])&&is.logical(y[[v]]),logical(1))]
 if(length(flags))for(v in flags)summary[[length(summary)+1]]<-tibble(file=n,measure=v,old_rows=nrow(x),new_rows=nrow(y),old_pass=sum(x[[v]],na.rm=TRUE),new_pass=sum(y[[v]],na.rm=TRUE),old_unassessed=sum(is.na(x[[v]])),new_unassessed=sum(is.na(y[[v]])))
 else summary[[length(summary)+1]]<-tibble(file=n,measure='Full field comparison',old_rows=nrow(x),new_rows=nrow(y),old_pass=NA_integer_,new_pass=NA_integer_,old_unassessed=NA_integer_,new_unassessed=NA_integer_)
 keys<-intersect(c('original_spell_id','account_id','source_row_id','line_id','record_id','spell_id','year','side','field','sample','scenario','period','decade','measure'),intersect(names(x),names(y)))
 if(!length(keys)||anyDuplicated(x[keys])||anyDuplicated(y[keys])){x$.row<-seq_len(nrow(x));y$.row<-seq_len(nrow(y));keys<-'.row'}
 make<-function(z){z$key<-apply(as.data.frame(z[keys]),1,function(a)paste(paste(keys,a,sep='='),collapse=';'));z |> mutate(across(everything(),as.character)) |> select(-all_of(keys)) |> pivot_longer(-key,names_to='field',values_to='value')}
 fields[[length(fields)+1]]<-full_join(make(x) |> rename(old=value),make(y) |> rename(new=value),by=c('key','field')) |> filter(coalesce(old,'<NA>')!=coalesce(new,'<NA>')) |> mutate(file=n)
}
wr(bind_rows(summary),'ROUND6_SAMPLE_REGRESSION_SUMMARY_v3.csv');wr(bind_rows(fields),'ROUND6_SAMPLE_FIELD_CHANGES_v3.csv')
ans<-bind_rows(checks);wr(ans,'ROUND6_ACCEPTANCE_CHECKS_v3.csv');print(ans,n=Inf,width=160)
stopifnot(all(ans$pass))
