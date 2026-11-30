suppressPackageStartupMessages({library(dplyr);library(tidyr);library(purrr);library(readr)})
out<-'output/data/v3';base<-file.path(out,'annotation_baseline')
rd<-function(dir,n)read_csv(file.path(dir,n),show_col_types=FALSE,num_threads=1,guess_max=Inf)
period<-function(y)ifelse(y<1750,'1686-1749',ifelse(y<1795,'1750-1794','1795-1825'))
md<-function(x){x<-as.data.frame(x);x[]<-lapply(x,function(z)if(is.numeric(z))format(signif(z,7),trim=TRUE) else as.character(z));c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(z)paste('|',paste(gsub('|','/',z,fixed=TRUE),collapse=' | '),'|')))}
derive<-function(dir) {
 d<-rd(dir,'debtor_account_years_v3.csv') |> filter(!institutional_debtor,year>=1686,year<=1825,year!=1687)
 annual<-d |> group_by(year) |> summarise(private_debtors=n(),private_book_rd=sum(closing_balance_checked_rixdollars,na.rm=TRUE),missing_closings=sum(is.na(closing_balance_checked_rixdollars)),.groups='drop')
 fund<-rd(dir,'fund_series_real_v3.csv')
 book<-annual |> left_join(fund |> select(year,nominal_yield_capital,nominal_yield_interest_bearing),by='year') |> mutate(period=period(year)) |> group_by(period) |> summarise(years=n(),across(c(private_debtors,private_book_rd,nominal_yield_capital,nominal_yield_interest_bearing),~mean(.x,na.rm=TRUE)),missing_closings=sum(missing_closings),.groups='drop')
 overdue<-rd(dir,'fund_overdue_before_exit_detail_v3.csv') |> mutate(period=period(year))
 ov<-overdue |> group_by(period,mode) |> summarise(n=sum(!is.na(overdue_years)),mean_years=mean(overdue_years,na.rm=TRUE),median_years=median(overdue_years,na.rm=TRUE),.groups='drop')
 tests<-overdue |> group_by(period) |> group_modify(~{a<-.x$overdue_years[.x$mode=='taken over'];b<-.x$overdue_years[.x$mode=='repaid in cash'];a<-a[is.finite(a)];b<-b[is.finite(b)];tibble(takeover_n=length(a),cash_n=length(b),mean_difference=mean(a)-mean(b),wilcoxon_p=if(length(a)&&length(b))wilcox.test(a,b,exact=FALSE)$p.value else NA_real_,welch_p=if(length(a)>1&&length(b)>1)tryCatch(t.test(a,b)$p.value,error=function(e)NA_real_) else NA_real_)}) |> ungroup()
 lending<-rd(dir,'fund_new_lending_by_year_v3.csv') |> filter(year>=1686,year<=1825) |> mutate(period=period(year)) |> group_by(period) |> summarise(across(c(new_n,takeover_n,new_rixdollars,takeover_rixdollars),sum),new_lending_share_book=mean(new_lending_share_book),.groups='drop')
 register<-rd(dir,'register_entry_classification_v3.csv') |> filter(year>=1686,year<=1825) |> mutate(period=period(year)) |> group_by(period) |> summarise(new_n=sum(classification=='new advance'),takeover_n=sum(classification=='takeover of an existing debt'),new_rd=sum(amount_rixdollars[classification=='new advance'],na.rm=TRUE),takeover_rd=sum(amount_rixdollars[classification=='takeover of an existing debt'],na.rm=TRUE),.groups='drop') |> mutate(takeover_share_n=takeover_n/(new_n+takeover_n),takeover_share_value=takeover_rd/(new_rd+takeover_rd))
 sizes<-rd(dir,'loans_real_v3.csv') |> filter(year>=1686,year<=1825) |> mutate(period=period(year)) |> group_by(period) |> summarise(loans=n(),known_nominal=sum(!is.na(amount_rixdollars)),known_real=sum(!is.na(amount_real_rixdollars)),nominal_median_rd=median(amount_rixdollars,na.rm=TRUE),real_median_rd=median(amount_real_rixdollars,na.rm=TRUE),.groups='drop')
 losses<-rd(dir,'fund_loss_rates_v3.csv') |> filter(period!='before 1719') |> summarise(period='1719-1825',observed_years=sum(observed_years),calendar_years=107,book_years_rd=sum(book_years_rd),principal_advanced_rd=sum(principal_advanced_rd),net_loss_rd=sum(net_loss_rd)) |> mutate(loss_per_observed_book_year=net_loss_rd/book_years_rd,annual_loss_over_average_book=net_loss_rd/calendar_years/(book_years_rd/observed_years),loss_over_advances=net_loss_rd/principal_advanced_rd)
 w<-rd(dir,'fund_writeoffs_v3.csv') |> filter(count_in_loss_total,amount_checked_rixdollars>0) |> mutate(period=case_when(year<1719~'before 1719',year<1750~'1719-1749',year<1795~'1750-1794',TRUE~'1795-1825'))
 writeoffs<-bind_rows(w |> group_by(period) |> summarise(positive_writeoffs=n(),gross_written_off_rd=sum(amount_checked_rixdollars),.groups='drop'),w |> filter(year>=1719,year<=1825) |> summarise(period='1719-1825',positive_writeoffs=n(),gross_written_off_rd=sum(amount_checked_rixdollars)),w |> summarise(period='all years',positive_writeoffs=n(),gross_written_off_rd=sum(amount_checked_rixdollars)))
 deacon<-rd(dir,'fund_deaconry_loans_v3.csv') |> group_by(year) |> summarise(known_share=sum(share_of_known_loan_book,na.rm=TRUE),complete=all(missing_closings==0),.groups='drop') |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(years=n(),complete_years=sum(complete),mean_known_share=mean(known_share),mean_complete_share=if(any(complete))mean(known_share[complete]) else NA_real_,.groups='drop')
 real<-fund |> filter(year %in% c(1795,1825)) |> select(year,capital_real_rixdollars,capital_nominal_rixdollars)
 draws<-rd(dir,'fund_real_change_draws_v3.csv') |> group_by(metric,start_year,end_year) |> summarise(q05=quantile(change_pct,.05),median=median(change_pct),q95=quantile(change_pct,.95),.groups='drop')
 change_point<-tibble(metric='opening real capital',start_year=1795,end_year=1825,change_pct=100*(real$capital_real_rixdollars[real$year==1825]/real$capital_real_rixdollars[real$year==1795]-1))
 list(headline_private_book_and_yields_v3.csv=book,headline_overdue_exit_by_period_v3.csv=ov,headline_overdue_exit_tests_v3.csv=tests,headline_new_lending_by_period_v3.csv=lending,headline_register_takeover_shares_v3.csv=register,headline_loan_size_by_period_v3.csv=sizes,headline_pooled_loss_rates_v3.csv=losses,headline_writeoffs_by_period_v3.csv=writeoffs,headline_deaconry_decades_v3.csv=deacon,headline_real_capital_endpoints_v3.csv=real,headline_real_capital_change_point_v3.csv=change_point,headline_real_capital_change_band_v3.csv=draws)
}
old_derived<-derive(base);new_derived<-derive(out)
iwalk(new_derived,~write_csv(.x,file.path(out,.y)))
files<-c('fund_annual_payment_measures_v3.csv','fund_lifetime_stockflow_bounds_v3.csv','fund_loss_rates_v3.csv','fund_loss_upper_bounds_v3.csv','fund_realised_irr_summary_v3.csv','fund_irr_face_value_summary_v3.csv','fund_new_lending_by_decade_v3.csv','ledger_register_counts_by_period_v3.csv','debtor_exits_by_period_v3.csv','debtor_duration_sensitivity_v3.csv','debtor_duration_by_decade_v3.csv','loans_real_by_period_v3.csv','fund_series_real_by_regime_v3.csv','fund_lifetime_cash_trace_bounds_v3.csv','fund_initial_shortfall_outcomes_v3.csv','debtor_arrears_by_period_v3.csv','fund_annual_shortfall_return_rates_v3.csv')
flatten<-function(x,name){
 keys<-intersect(c('period','entry_period','entry_decade','entry_group','group_type','decade','year','regime','variant','unit','unit_treatment','metric','measure','bound','scenario','mechanism','mode','exit_mode','definition','institution','period_type','unit_regime','qualified_cash','right_censored','classification','start_year','end_year'),names(x))
 x$key<-if(length(keys))apply(as.data.frame(x[keys]),1,function(z)paste(paste(keys,z,sep='='),collapse='; ')) else as.character(seq_len(nrow(x)))
 fields<-setdiff(names(x)[vapply(x,is.numeric,logical(1))],keys)
 x |> select(key,all_of(fields)) |> pivot_longer(-key,names_to='quantity',values_to='value') |> mutate(file=name)
}
allnames<-c(names(new_derived),files)
changes<-map_dfr(allnames,function(n){a<-if(n %in% names(old_derived))old_derived[[n]] else rd(base,n);b<-if(n %in% names(new_derived))new_derived[[n]] else rd(out,n)
 full_join(flatten(a,n) |> rename(old=value),flatten(b,n) |> rename(new=value),by=c('file','key','quantity')) |> mutate(changed=!(is.na(old)&is.na(new)) & (is.na(old)|is.na(new)|abs(old-new)>1e-10))})
if(anyDuplicated(changes[c('file','key','quantity')])) {
 print(changes |> count(file,key,quantity) |> filter(n>1) |> distinct(file,key),n=30)
 stop('Headline keys must be unique before old/new comparison.')
}
write_csv(changes,file.path(out,'DEFECT_FIX_HEADLINE_CHANGES_v3.csv'))
old<-rd(base,'debtor_account_years_v3.csv');new<-rd(out,'debtor_account_years_v3.csv')
restored<-new |> anti_join(old,by='account_id') |> select(account_id,year,raw_debtor_name,opening_balance_checked,closing_balance_checked,interest_charged,own_total_evidence)
write_csv(restored,file.path(out,'DEFECT_RESTORED_ACCOUNTS_v3.csv'))
excluded<-rd(out,'debtor_excluded_nonloan_accounts_v3.csv');write_csv(excluded |> select(account_id,year,raw_debtor_name,exclusion_reason),file.path(out,'DEFECT_REMAINING_EXCLUSIONS_v3.csv'))
events<-function(dir)rd(dir,'debtor_takeover_events_v3.csv') |> filter(type=='taken over by widow, heirs or estate')
oe<-events(base);ne<-events(out);keys<-intersect(c('year','from_account','to_account'),names(ne))
succ<-bind_rows(anti_join(oe,ne,by=keys) |> mutate(change='lost'),anti_join(ne,oe,by=keys) |> mutate(change='gained'))
write_csv(succ,file.path(out,'DEFECT_SUCCESSION_CHANGES_v3.csv'))
manifest<-read.csv(file.path(out,'PIPELINE_MANIFEST_v3_pre_fix.csv'));m<-unique(manifest[!is.na(manifest$output),c('output','output_md5')]);m$after_md5<-unname(tools::md5sum(m$output));m$changed<-m$output_md5!=m$after_md5
write_csv(m,file.path(out,'DEFECT_OUTPUT_HASH_CHANGES_v3.csv'))
fixes<-c('1. Anchored marriage-fee headings retain married borrowers. Every newly retained account is listed below; no transcribed amount changes.',
'2. A capital liability signal excludes only accounts without debit-side charged-interest or obligation evidence. The full rule audit lists retained and excluded signals; remaining exclusions have explicit reasons.',
'3. Nominal and real takeover figures are readable-amount subtotals, with missing counts and names. Bam is not assigned an invented amount; the 1810s real subtotal no longer disappears.',
'4. Hand-read shares are in fund_shortfall_trace25_hand_reading_v3.csv. Rebuilt charge-lot decompositions for the same sample and all accounts are separate. Their denominators and unresolved categories differ; transfers do not prove successor payment.',
'5. Capital abbreviations cap:l, cap:t, capit:l and capt: are recognised. Zero cash overrides literal allocations; thereafter the first identified annual rule wins. Reconstructed annual ratios and FIFO scenarios are reported below, separately from the stock-flow envelope.',
'6. Gap-closed lots enter initial shortfalls as censored at ledger gap, including charges from the last observed year. They are neither assumed cash nor defaults.',
'7. Estate/widow terms have word boundaries. DEFECT_SUCCESSION_CHANGES_v3.csv lists every gained/lost event by immutable source IDs.',
'8. Deaconry shares disclose the known-book upper bound and complete-closing estimate; 1740s loan sizes are labelled 1740-43/1744-49; posting checks sort chronologically by source; ICU transliteration passes the C-locale audit.',
'9. Both original and amended verifier columns are tested on the final panel. Amendment files retain original/amended values, verifier text, coder evidence and raw postings. Numerical agreement is not presented as independent confirmation of an amendment.')
report<-c('# Defect-fix impact v3','',fixes,'',
'The comparisons below are the combined rebuilt release versus the frozen pre-fix outputs. Related rule changes interact through links and spell boundaries; these are not isolated causal estimates for one patch. DEFECT_OUTPUT_HASH_CHANGES_v3.csv enumerates changed outputs; DEFECT_FIX_HEADLINE_CHANGES_v3.csv includes every requested headline cell, including unchanged values. Monetary values are rixdollars unless a field explicitly names another unit; yields/rates are fractions.','',
'## Restored accounts','',md(restored),'','## Succession events gained or lost','',md(succ |> select(any_of(c('change','year','from_account','to_account','type')))),
'','## Original versus amended agreement','',md(rd(out,'ledger_original_and_amended_agreement_v3.csv')),'',
'## Hand reading versus independently rebuilt shortfall decomposition','',
'Before: the following hand-read sample shares were copied into the rebuilt column. They remain hand readings; they are not an automated estimate.','',md(rd(base,'fund_shortfall_trace25_decomposition_v3.csv')),'',
'After: independently attributed panel charge lots for the same sampled source accounts. Different denominators and extra unresolved/censored categories preclude a forced one-to-one match with the five hand-read classes.','',md(rd(out,'fund_shortfall_trace25_decomposition_v3.csv')),'',
'Separately, the full private-account population:','',md(rd(out,'fund_shortfall_all_accounts_decomposition_v3.csv')),'',
'## Headline quantities: old -> new','')
for(n in allnames){z<-changes |> filter(file==n);report<-c(report,paste0('### ',n),'',md(z |> select(key,quantity,old,new,changed)),'')}
writeLines(enc2utf8(report),file.path(out,'DEFECT_FIX_IMPACT_v3.md'),useBytes=TRUE)
cat(nrow(restored),'restored accounts;',nrow(succ),'changed succession events;',sum(changes$changed),'changed headline cells.\n')
