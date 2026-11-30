source('src/R/config_v3.R')
source('src/R/wording_rules_v3.R')
suppressPackageStartupMessages(library(tidyverse))
out<-'output/data/v3';base<-file.path(out,'round9_baseline')
rd<-function(n,dir=out)read_csv(file.path(dir,n),show_col_types=FALSE,guess_max=Inf)
wr<-function(x,n)write_csv(x,file.path(out,n))
different<-function(a,b)xor(is.na(a),is.na(b)) | (!is.na(a)&!is.na(b)&a!=b)
md<-function(x){x<-as.data.frame(x);x[]<-lapply(x,function(v)if(is.numeric(v))format(v,digits=17,trim=TRUE) else as.character(v));c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(z)paste('|',paste(gsub('|','/',z,fixed=TRUE),collapse=' | '),'|')))}
# Use the same established headline definitions on both snapshots, without
# running the old report's writes or changing its historical comparison.
txt<-readLines('src/R/report_defect_impact_v3.R',encoding='UTF-8')
aa<-which(startsWith(txt,'derive<-function'));bb<-which(startsWith(txt,'old_derived<-'))
period<-function(y)ifelse(y<1750,'1686-1749',ifelse(y<1795,'1750-1794','1795-1825'))
oldrd<-rd
rd<-function(dir,n)oldrd(n,dir)
eval(parse(text=txt[aa:(bb-1)]))
old_derived<-derive(base);new_derived<-derive(out)
rd<-oldrd
decades<-function(dir) {
 d<-rd('debtor_account_years_v3.csv',dir) |> filter(!institutional_debtor,year!=1687,between(year,1686,1825))
 a<-d |> group_by(year) |> summarise(private_debtors=n(),private_book_rd=sum(closing_balance_checked_rixdollars,na.rm=TRUE),missing_closings=sum(is.na(closing_balance_checked_rixdollars)),.groups='drop')
 a |> left_join(rd('fund_series_real_v3.csv',dir) |> select(year,nominal_yield_capital,nominal_yield_interest_bearing),by='year') |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(years=n(),across(c(private_debtors,private_book_rd,nominal_yield_capital,nominal_yield_interest_bearing),~mean(.x,na.rm=TRUE)),missing_closings=sum(missing_closings),.groups='drop')
}
old_derived$headline_private_book_and_yields_by_decade_v3.csv<-decades(base)
new_derived$headline_private_book_and_yields_by_decade_v3.csv<-decades(out)
files<-c('fund_arrears_episode_summary_v3.csv','fund_collection_by_cohort_v3.csv','debtor_coverage_by_decade_v3.csv','fund_series_real_v3.csv','fund_concentration_v3.csv','fund_annual_payment_measures_v3.csv','fund_annual_identified_cash_charge_ratios_v3.csv','fund_lifetime_stockflow_bounds_v3.csv','fund_loss_rates_v3.csv','fund_loss_upper_bounds_v3.csv','fund_realised_irr_summary_v3.csv','fund_irr_face_value_summary_v3.csv','fund_irr_selection_v3.csv','fund_new_lending_by_decade_v3.csv','ledger_register_counts_by_period_v3.csv','debtor_exits_by_period_v3.csv','debtor_duration_sensitivity_v3.csv','debtor_duration_by_decade_v3.csv','loans_real_by_period_v3.csv','fund_series_real_by_regime_v3.csv','fund_lifetime_cash_trace_bounds_v3.csv','fund_initial_shortfall_outcomes_v3.csv','debtor_arrears_by_period_v3.csv','fund_annual_shortfall_return_rates_v3.csv','fund_yield_decomposition_by_decade_v3.csv','fund_deaconry_share_by_decade_v3.csv','fund_lifetime_by_entry_period_v3.csv')
flatten<-function(x,name){
 # Categorical dimensions distinguish every cell, including arrears cross-tabs.
 keys<-intersect(c('period','entry_period','entry_decade','entry_group','group_type','group','decade','year','regime','variant','unit','unit_treatment','metric','measure','bound','scenario','mechanism','outcome','mode','exit_mode','definition','institution','period_type','unit_regime','qualified_cash','right_censored','classification','start_year','end_year','eligible'),names(x))
 keys<-union(keys,intersect(c('status','takeover','arrears','interest_bin'),names(x)))
 # A field called eligible is a Boolean dimension in IRR selection, but a
 # numeric count in duration summaries. Counts must remain compared quantities.
 flags<-intersect(c('eligible','qualified_cash','right_censored'),keys)
 keys<-setdiff(keys,flags[vapply(x[flags],is.numeric,logical(1))])
 x$key<-if(length(keys))apply(as.data.frame(x[keys]),1,function(z)paste(paste(keys,z,sep='='),collapse='; ')) else as.character(seq_len(nrow(x)))
 fields<-setdiff(names(x)[vapply(x,is.numeric,logical(1))],keys)
 x |> select(key,all_of(fields)) |> pivot_longer(-key,names_to='quantity',values_to='value') |> mutate(file=name)
}
supplement<-function(dir) {
 d<-rd('debtor_account_years_v3.csv',dir);s<-rd('debtor_spells_v3.csv',dir)
 r<-rd('ledger_round4_47_relink_recheck_v3.csv',dir)
 v<-read_csv(file.path(out,'verification/round4_collection/vanished_balances_last_observation.csv'),show_col_types=FALSE)
 links<-s |> separate_rows(source_account_ids,sep=';') |> select(account_id=source_account_ids,last_year,exit_mode)
 still<-v |> select(account_id,year,closing_balance_checked_rixdollars) |> left_join(links,by='account_id') |>
  filter(year==last_year,exit_mode %in% c('unknown','censored (gap)','censored (end of data)'))
 counts<-tibble(metric=c('account years','financial spells','R4 recovered candidates','R4 unresolved candidates','R4 vanished balances remaining','R4 vanished balances remaining rd'),
  value=c(nrow(d),nrow(s),sum(r$recovered & r$verifier_candidate,na.rm=TRUE),sum(!r$recovered & r$verifier_candidate,na.rm=TRUE),nrow(still),sum(still$closing_balance_checked_rixdollars)))
 countfiles<-c('fund_realised_irr_spells_v3.csv','fund_principal_recovery_spells_v3.csv','fund_lifetime_spell_outcomes_v3.csv','fund_lifetime_chain_outcomes_v3.csv','debtor_takeover_events_v3.csv')
 counts<-bind_rows(counts,map_dfr(countfiles,function(n)tibble(metric=paste(n,'rows'),value=nrow(rd(n,dir)))))
 list(headline_round7_counts_v3.csv=counts)
}
old_derived<-c(old_derived,supplement(base));new_derived<-c(new_derived,supplement(out))
# Discover every headline table, rather than relying solely on a curated list.
files<-unique(c(files,setdiff(union(list.files(out,pattern='^headline_.*[.]csv$'),list.files(base,pattern='^headline_.*[.]csv$')),names(new_derived))))
files<-unique(c(files,'fund_accrued_interest_stock_v3.csv','fund_collection_rates_v3.csv',
 'fund_arrears_takeover_crosstab_v3.csv','fund_arrears_takeover_test_v3.csv','fund_arrears_takeover_three_year_crosstab_v3.csv',
 'fund_at_risk_by_decade_v3.csv','fund_interest_lifetime_attribution_by_period_v3.csv','fund_interest_lifetime_distribution_v3.csv',
 'fund_overdue_before_exit_v3.csv','fund_shortfall_all_accounts_decomposition_v3.csv','fund_shortfall_trace25_decomposition_v3.csv','fund_turnover_by_decade_v3.csv'))
extra9<-function(dir) {
 co<-rd('fund_concentration_v3.csv',dir) |> mutate(period=period(year),decade=10*floor(year/10))
 cp<-co |> group_by(period) |> summarise(years=n(),private_debtors=mean(private_debtors),private_book_rd=mean(total_rixdollars),.groups='drop')
 cd<-co |> group_by(decade) |> summarise(years=n(),private_debtors=mean(private_debtors),private_book_rd=mean(total_rixdollars),.groups='drop')
 de<-rd('fund_deaconry_loans_v3.csv',dir) |> group_by(year) |> summarise(share=sum(share_of_known_loan_book,na.rm=TRUE),.groups='drop') |> mutate(period=period(year)) |> group_by(period) |> summarise(share_percent=100*mean(share),.groups='drop')
 ov<-rd('fund_overdue_before_exit_detail_v3.csv',dir) |> mutate(period=period(year)) |> group_by(period,mode) |> summarise(n=sum(is.finite(overdue_years)),tail_gt1=sum(overdue_years>1,na.rm=TRUE),tail_gt3=sum(overdue_years>3,na.rm=TRUE),tail_gt5=sum(overdue_years>5,na.rm=TRUE),tail_gt10=sum(overdue_years>10,na.rm=TRUE),.groups='drop')
 list(headline_deaconry_periods_round9_v3.csv=de,headline_overdue_tails_round9_v3.csv=ov,headline_positive_book_by_period_round9_v3.csv=cp,headline_positive_book_by_decade_round9_v3.csv=cd)
}
old_derived<-c(old_derived,extra9(base));new_derived<-c(new_derived,extra9(out))
files<-setdiff(files,names(new_derived))
iwalk(new_derived,~wr(.x,.y))
changes<-map_dfr(c(names(new_derived),files),function(n){
 a<-if(n %in% names(old_derived))old_derived[[n]] else if(file.exists(file.path(base,n)))rd(n,base) else NULL
 b<-if(n %in% names(new_derived))new_derived[[n]] else if(file.exists(file.path(out,n)))rd(n) else NULL
 if(is.null(a)&&is.null(b))stop('Headline input absent from both releases: ',n)
 if(is.null(a))a<-b[0,];if(is.null(b))b<-a[0,]
 
 full_join(flatten(a,n) |> rename(old=value),flatten(b,n) |> rename(new=value),by=c('file','key','quantity')) |> mutate(changed=different(old,new))})
stopifnot(!anyDuplicated(changes[c('file','key','quantity')]))
wr(changes |> group_by(file) |> summarise(cells=n(),changed_cells=sum(changed),.groups='drop'),'ROUND9_HEADLINE_COVERAGE_v3.csv')
changes<-changes |> mutate(rate=grepl('ratio|share|yield|irr|rate|coverage|conditional_cash|conditional_eventual|loss_per|loss_over|loss_bound|within_one_share',quantity) | quantity %in% c('aligned_excluding_initial','reconstructed_excluding_entry','lower_if_unread_gap_claims_all_interest') | (grepl('irr',file)&grepl('^(nominal|real)_(median|q25|q75)$',quantity)),
 old_print=ifelse(rate,round(100*old,1),round(old)),new_print=ifelse(rate,round(100*new,1),round(new)),changed_at_print=different(old_print,new_print),
 old_whole_percent=ifelse(rate,round(100*old),NA_real_),new_whole_percent=ifelse(rate,round(100*new),NA_real_))
wr(changes,'ROUND9_HEADLINE_COMPARISON_v3.csv')
wr(filter(changes,changed_at_print),'ROUND9_PRINT_CHANGES_v3.csv')

# Preserve the established extra precision for the reported lifetime envelope,
# overdue years and inferential diagnostics. Rates elsewhere show one decimal pp.
changes<-changes |> mutate(rate=(rate | grepl('^s(10|20)_(surv|lower|upper)$',quantity)) & !quantity %in% c('odds_ratio','share_percent') & !grepl('duration',quantity),print_digits=case_when(
 quantity=='share_percent'~4L,
 grepl('conditional_cash_lower|conditional_eventual_upper',quantity)~2L,
 quantity %in% c('mean_years','median_years','mean_difference','mean_years_overdue')~2L,
 quantity=='odds_ratio'~2L,
 grepl('duration',quantity)~1L,
 grepl('_p$|^p_value$',quantity)~5L,
 grepl('change_pct|mean_known_share|mean_complete_share',quantity)~1L,
 rate~1L,TRUE~0L),
 old_print=map2_dbl(ifelse(rate,100*old,old),print_digits,round),
 new_print=map2_dbl(ifelse(rate,100*new,new),print_digits,round),
 old_whole_percent=ifelse(rate,round(100*old),NA_real_),new_whole_percent=ifelse(rate,round(100*new),NA_real_),
 changed_at_print=different(old_print,new_print))
wr(changes,'ROUND9_HEADLINE_COMPARISON_v3.csv')
wr(filter(changes,changed_at_print),'ROUND9_PRINT_CHANGES_v3.csv')
stopifnot(all(c('conditional_cash_lower','conditional_eventual_upper') %in% changes$quantity),
 all(c('A','B') %in% rd('fund_loss_upper_bounds_v3.csv')$bound))
wr(filter(changes,changed),'ROUND9_CHANGED_HEADLINES_v3.csv')
