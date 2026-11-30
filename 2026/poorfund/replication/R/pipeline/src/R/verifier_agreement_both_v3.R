# Recompute both target sets on the final panel; amendments never replace originals.
agreement_both_v3<-function() {
 out<-'output/data/v3';read<-function(n)readr::read_csv(file.path(out,n),show_col_types=FALSE,num_threads=1)
 d<-read('debtor_account_years_v3.csv')
 all<-purrr::map_dfr(1:2,function(r){
  a<-read(paste0('ledger_round',r,'_expectation_audit_v3.csv'))
  purrr::map_dfr(c('original','amended'),function(target){
   z<-a;z$target<-target;z$expected<-z[[target]]
   z$actual<-vapply(seq_len(nrow(z)),function(i){
    f<-z$field[i];if(paste0(f,'_checked')%in%names(d))f<-paste0(f,'_checked')
    d[[f]][match(z$account_id[i],d$account_id)]
   },numeric(1))
   z$agreement<-ifelse(is.na(z$expected),if(r==1)is.na(z$actual) else NA,!is.na(z$actual)&abs(z$expected-z$actual)<.01)
   z
  })
 })
 readr::write_csv(all,file.path(out,'ledger_original_and_amended_field_rechecks_v3.csv'))
 summary<-all |> dplyr::group_by(round,target,account_id) |> dplyr::summarise(agree=all(is.na(agreement)|agreement),.groups='drop') |>
  dplyr::group_by(round,target) |> dplyr::summarise(rows=dplyr::n(),agree=sum(agree),.groups='drop') |>
  dplyr::mutate(sample=paste0('round',round,' accounts: ',target,' expectations'),rate=agree/rows)
 readr::write_csv(summary,file.path(out,'ledger_original_and_amended_agreement_v3.csv'))
 reg<-read('ledger_all_rounds_regression_summary_v3.csv') |> dplyr::filter(!grepl('^round[12] accounts',sample))
 readr::write_csv(dplyr::bind_rows(reg,summary |> dplyr::select(sample,rows,agree)),file.path(out,'ledger_all_rounds_regression_summary_v3.csv'))
 summary
}
