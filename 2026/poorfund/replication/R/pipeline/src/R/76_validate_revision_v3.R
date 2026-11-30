local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_validate_revision_v3.R -- regression tests of the rebuilt ledger outputs
# =====================================================================================
# Purpose. Read-only checks that the final outputs keep the corrections established in
# verification rounds 1-3 and the unit and deflation identities. Most checks compare
# with hard-coded target values, so this is a regression test of the present data and
# rules: a legitimate change to either will fail it until the targets are updated.
# Rows scoped 'build invariant' stop the script on failure; the two round-2 agreement
# rows are reported only.
#
# Pipeline position. Stage 9 of 76_run_ledger_pipeline_v3.R, after all products. The
# driver tolerates a non-zero exit from this stage; 76_finalize_pipeline_manifest_v3.R
# then reads ledger_revision_validation_v3.csv and stops the build if any invariant
# failed. If this script crashed before writing, the finaliser would read the previous
# run's file.
# Run: Rscript src/R/76_validate_revision_v3.R [--overwrite]
# Inputs (output/data/v3/): fund_series_annual_v3.csv, debtor_account_years_v3.csv,
# debtor_spells_v3.csv, fund_series_real_v3.csv, fund_capital_controls_v3.csv,
# debtor_continuity_links_v3.csv, ledger_verifier_*_recheck_v3.csv,
# ledger_pilot_comparisons_v3.csv, ledger_pilot_changes_v3.csv, debtor_transfers_v3.csv,
# loans_real_v3.csv, fund_real_change_draws_v3.csv, register_entry_classification_v3
# .csv, debtor_duration_by_decade_v3.csv, fund_writeoffs_v3.csv,
# ledger_remaining_balance_breaks_v3.csv, ledger_round2_*_recheck_v3.csv.
# Output: ledger_revision_validation_v3.csv.
# =====================================================================================
# Read-only validation of rebuilt outputs; writes only a ledger-prefixed audit.
source('src/R/71_inventory_ledger_geometry_v3.R')
f<-read_csv_v3(file.path(ledger_out,'fund_series_annual_v3.csv'))
d<-read_csv_v3(file.path(ledger_out,'debtor_account_years_v3.csv'))
s<-read_csv_v3(file.path(ledger_out,'debtor_spells_v3.csv'))
r<-read_csv_v3(file.path(ledger_out,'fund_series_real_v3.csv'))
# add(): one named check; passes only if the expression is exactly TRUE.
checks<-list();add<-function(name,ok,detail='')checks[[length(checks)+1]]<<-tibble(check=name,passed=isTRUE(ok),detail=detail)
# Fund series: one row per calendar year 1685-1829 (145 years, gaps included as rows).
add('unique fund years',!anyDuplicated(f$year)&&nrow(f)==145)
add('unique debtor account years',!anyDuplicated(d$account_id))
# Capital-chain targets. Each is the value read from the account's own stated total
# (Somma) and the neighbouring year, as established by the verifiers: 1722 closing
# 110556.0625; 1750 opening 221283.6 (the 1750 pilot reading); stated debit totals 1795 and
# 1804 (rounded published totals 357660 and 386008); 1756 closing 234884.25 (missing,
# round-2 fix list); 1724 opening 116618.125 (transcribed 11618, a dropped digit) and
# 1824 opening 574662.625 (transcribed 3,000 short), round-1 fix list; 1732 and 1738
# closings. All values in transcribed guilders of the dated unit.
add('1722 checked Council capital target',abs(f$capital_closing_checked[f$year==1722]-110556.0625)<1e-7)
add('1750 pilot capital opening',abs(f$capital_opening_checked[f$year==1750]-221283.6)<1e-7)
for(y in c(1795,1804))add(paste(y,'published rounded account-total target'),abs(f$capital_stated_debit_total[f$year==y]-if(y==1795)357660 else 386008)<.5)
add('1756 explicit closing restored',abs(f$capital_closing_checked[f$year==1756]-234884.25)<1e-7)
# The 1711 book survives in three copies; only kas_doc_0038 may be used.
add('single 1711 source',identical(unique(d$document_id[d$year==1711]),'kas_doc_0038'))
add('all debtors assigned to spells',all(d$spell_id %in% s$spell_id))
for(y in c(1724,1824))add(paste(y,'checked opening'),abs(f$capital_opening_checked[f$year==y]-if(y==1724)116618.125 else 574662.625)<1e-7)
for(y in c(1732,1738))add(paste(y,'checked closing'),abs(f$capital_closing_checked[f$year==y]-if(y==1732)161893.75 else 207102.875)<1e-7)
# 1766 profit-and-loss (51329 transcribed) is a loss on a house sale, a non-loan asset
# (round-1 verification, section 7); it is kept raw but excluded from checked income.
add('1766 bad profit-loss excluded',is.na(f$income_profit_loss_checked[f$year==1766])&&f$income_profit_loss[f$year==1766]==51329)
# Every changed capital value must be corroborated twice: by the neighbouring year's
# stock and by the account's own stated total.
 controls<-read_csv_v3(file.path(ledger_out,'fund_capital_controls_v3.csv'))
 changed<-controls |> filter(!is.na(transcribed_parsed),!is.na(checked),abs(checked-transcribed_parsed)>1e-7)
 add('each capital correction has exact independent corroboration',all(abs(changed$checked-changed$neighbor_stock)<1e-7 & abs(changed$checked-changed$implied_by_total)<1e-7))
# Unit identities: constant post-1744 guilders = transcribed x 0.8 before 1744, x 1
# from 1744 (the ledger guilder was 1/3 rixdollar before 1 January 1744, 1/2.4 after).
add('constant-unit identity',all(abs(f$capital_opening_checked_const_unit-f$capital_opening_checked*ifelse(f$year<1744,.8,1))<1e-7,na.rm=TRUE))
 cols<-grep('_const_unit$',names(f),value=TRUE);cols<-cols[!grepl('yield',cols)]
 add('all fund monetary constant-unit identities',all(vapply(cols,function(n){base<-sub('_const_unit$','',n);all(abs(f[[n]]-f[[base]]*f$constant_unit_factor)<1e-7,na.rm=TRUE)},logical(1))))
# Deflation identities: opening capital uses index(t-1), closing capital index(t). The
# 1795-1825 real change of opening capital must be -45.79 per cent (+/- 0.03).
# LIMITATION: real values are conditional on the fitted price path of the
# Fourie_Households price project, which has no price quotes for 1796-1814.
add('opening deflator t-1 identity',all(abs(r$capital_real-r$capital_opening_checked*100/r$index_lag)<1e-7,na.rm=TRUE))
add('closing deflator t identity',all(abs(r$capital_closing_real-r$capital_closing_checked*100/r$index_point)<1e-7,na.rm=TRUE))
add('1795-1825 timing sensitivity',abs(100*(r$capital_real[r$year==1825]/r$capital_real[r$year==1795]-1)+45.7916)<.03)
# Spells ending at a ledger gap or at the end of the data are right-censored.
add('gap and end-of-data censoring',all(s$right_censored[s$exit_mode %in% c('censored (gap)','censored (end of data)')]))
# Spelling-variant links must carry the balance exactly (< 0.01 guilder) and no
# predecessor may link to two successors.
links<-read_csv_v3(file.path(ledger_out,'debtor_continuity_links_v3.csv'))
add('spelling links have balance continuity',all(abs(links$difference[grepl('spelling',links$link_basis)])<.01))
add('no shared predecessor links',!anyDuplicated(links$previous_account_id))
# Principal and accrued-arrears stocks are split only where the arrears stock is known.
add('conservative principal/arrears stock',all(is.na(d$opening_principal_checked[is.na(d$opening_arrears_stock_checked)])))
# The round-1 samples (30 account-years, 15 spells) are all rechecked and every
# disagreement carries a written reason.
# LIMITATION: only 23 of the 30 round-1 account-years agree in the final run.
if (v3_has_verifiers('ledger')) {
v<-read_csv_v3(file.path(ledger_out,'ledger_verifier_account_recheck_v3.csv'))
add('all account sample rows checked',nrow(v)==30&&!anyDuplicated(v$account_id))
add('sample differences explicitly recorded',all(nzchar(v$remaining_differences[!v$agrees])))
vs<-read_csv_v3(file.path(ledger_out,'ledger_verifier_spell_recheck_v3.csv'))
add('all spell sample rows checked',nrow(vs)==15&&!anyDuplicated(vs$old_spell_id))

} else {

}
# 3268 field comparisons with the 1722 and 1750 pilot parse (pilot_*_accounts_v3.csv,
# made by 70_pilot_ledger_parser_v3.R, which is not in the run order); every non-match
# is listed in ledger_pilot_changes_v3.csv.
pilot<-read_csv_v3(file.path(ledger_out,'ledger_pilot_comparisons_v3.csv'));changes<-read_csv_v3(file.path(ledger_out,'ledger_pilot_changes_v3.csv'))
add('3268 pilot comparisons accounted for',sum(pilot$values_compared)==3268 && sum(pilot$values_compared-pilot$exact_matches)==nrow(changes))
tr<-read_csv_v3(file.path(ledger_out,'debtor_transfers_v3.csv'))
add('matched transfer endpoints exist',all(tr$matched_account_id[!is.na(tr$pair_id)] %in% d$account_id | grepl(';',tr$matched_account_id[!is.na(tr$pair_id)])))
# Register loans: rixdollars = register guilders / 3 before 1744 and / 2.4 from 1744,
# then deflated by index(t).
loans<-read_csv_v3(file.path(ledger_out,'loans_real_v3.csv'))
add('every loan converted to dated-unit rixdollars',all(abs(loans$amount_rixdollars-loans$amount_nominal/ifelse(loans$year<1744,3,2.4))<1e-8,na.rm=TRUE))
add('loan deflation follows rixdollar conversion',all(abs(loans$amount_real_rixdollars-loans$amount_rixdollars*100/loans$index_point)<1e-8,na.rm=TRUE))
# The paired price draws behind the 5/50/95 band: 3000 rows, each change recomputable.
draws<-read_csv_v3(file.path(ledger_out,'fund_real_change_draws_v3.csv'))
add('all endpoint draws exported and reproducible',nrow(draws)==3000 && all(abs(draws$change_pct-100*(draws$end_value/draws$start_value-1))<1e-8))
# Register classification uses exactly the four classes.
reg<-read_csv_v3(file.path(ledger_out,'register_entry_classification_v3.csv'))
add('800 entries in four requested classes',nrow(reg)==800 && all(reg$classification %in% c('new advance','takeover of an existing debt','opening balance carried from an earlier book','unclear')))
km<-read_csv_v3(file.path(ledger_out,'debtor_duration_by_decade_v3.csv'))
add('KM estimates exist for spells and chains',nrow(km)>0 && all(c('debtor spell','debt chain') %in% km$unit))
# delayed_entry is 0 for every eligible spell in the current build; this only checks
# the intervals are valid.
add('delayed entry has valid observation intervals',all(s$delayed_entry[s$duration_eligible]>=0 & s$duration_end[s$duration_eligible]>s$delayed_entry[s$duration_eligible]))
# 1687 is a fragment and counts as a missing ledger year.
add('1687 fragment is missing ledger coverage',f$quality[f$year==1687]=='missing')
# Sixteen positive write-offs, net of dated recoveries, total 3701.04 rixdollars.
loss<-read_csv_v3(file.path(ledger_out,'fund_writeoffs_v3.csv'))
add('sixteen writeoffs net of dated recoveries reconcile',sum(loss$count_in_loss_total & loss$amount_checked>0,na.rm=TRUE)==16 && abs(sum(loss$amount_checked_rixdollars[loss$count_in_loss_total],na.rm=TRUE)-sum(loss$recovered_checked_rixdollars[loss$count_in_loss_total],na.rm=TRUE)-3701.04166666667)<.01)
# No unlinked exact-balance continuation may remain (76_round2_validation_v3.R).
if (v3_has_verifiers('ledger')) {
breaks<-read_csv_v3(file.path(ledger_out,'ledger_remaining_balance_breaks_v3.csv'))
add('zero residual exact compatible balance breaks',nrow(breaks)==0)
# Round-2 verifier agreement: reported, not a build invariant.
fresh<-read_csv_v3(file.path(ledger_out,'ledger_round2_account_recheck_v3.csv'))
add('round2 specified numeric expectations agree',!any(fresh$agreement %in% FALSE))
fresh_spells<-read_csv_v3(file.path(ledger_out,'ledger_round2_spell_recheck_v3.csv'))
add('round2 identified spell defects resolved',!any(fresh_spells$agreement %in% FALSE))

} else {

}
ans<-bind_rows(checks) |> mutate(scope=ifelse(grepl('round2 specified|round2 identified',check),'independent verification agreement','build invariant'))
write_new_v3(ans,'ledger_revision_validation_v3.csv');print(ans,n=50,width=140)
if(any(!ans$passed & ans$scope=='build invariant'))stop('Revision build invariant failed; inspect ledger_revision_validation_v3.csv')
