# Validation targets retain both the verifier's columns and each coder amendment.
expectation_audit_v3<-function(original,amended,fields,panel,round) {
 rows<-purrr::map_dfr(seq_len(nrow(original)),function(i)purrr::map_dfr(fields,function(f){
  a<-original[[f]][i];b<-amended[[f]][i];j<-match(original$account_id[i],panel$account_id)
  tibble::tibble(round=round,account_id=original$account_id[i],field=f,original=a,amended=b,
   changed=!(is.na(a)&&is.na(b)) && (is.na(a)||is.na(b)||abs(a-b)>1e-10),
   verifier_evidence=if('raw_reading'%in%names(original))original$raw_reading[i] else '',
   coder_evidence=paste(panel$own_total_evidence[j],panel$receipt_allocation_reason[j],panel$balance_check_note[j]),
   raw_postings=panel$parsed_lines_transcribed_json[j])
 }))
 write_new_v3(rows,paste0('ledger_round',round,'_expectation_audit_v3.csv'))
 invisible(rows)
}
expectation_rates_v3<-function(rows,panel,round) {
 setNames(vapply(c('original','amended'),function(target){
  agree<-vapply(seq_len(nrow(rows)),function(i){
   f<-rows$field[i];if(paste0(f,'_checked')%in%names(panel))f<-paste0(f,'_checked')
   a<-rows[[target]][i];b<-panel[[f]][match(rows$account_id[i],panel$account_id)]
   if(is.na(a))if(round==1)is.na(b) else TRUE else !is.na(b)&&abs(a-b)<.01
  },logical(1))
  sum(vapply(split(agree,rows$account_id),all,logical(1)))
 },integer(1)),c('original','amended'))
}
