local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_build_real_series_v3.R -- real (price-deflated) fund series and register loan sizes
#
# Purpose. Deflates the checked nominal capital, interest income and relief spending of
# the Cape Town deaconry fund, and the amounts in the loan register, by an external Cape
# provisioning-cost index (1770-1779 = 100). Reports regime means with paired-draw
# uncertainty bands and the 1795-1825 real change in capital. Writes
# REAL_SERIES_REPORT.md.
#
# Pipeline position. Run order 4 in PIPELINE_MANIFEST_v3.csv (after
# 73_build_debtor_panel_v3.R). It is sourced a second time inside
# 73_rebuild_round3_v3.R (run order 5), after the round-three products; that second run
# overwrites the first, so the files left on disk come from run order 5.
# Driver: 76_run_ledger_pipeline_v3.R.
#
# Inputs (working directory = project root):
#   output/data/v3/fund_series_annual_v3.csv        checked annual fund series (72/73)
#   output/data/v3/register_entry_classification_v3.csv  register entries matched to
#                                                    ledger account-years (73)
#   output/data/v3/debtor_account_years_v3.csv      debtor panel (73)
#   output/data/v3/fund_yield_decomposition_by_decade_v3.csv  (73; report table only)
#   Loans.xlsx, sheet 'Loans to Individuals (Alph.)'  the loan register, 800 entries
#   External, read only: price project Fourie_Households/prices/paper/v2/data/
#     annual_inflation_1700_1834.csv   point index and marginal quantiles, a single
#                                      variant (v2_nominal_basic9_1795_offsets)
#     annual_index_joint_draws.csv.gz  1,000 joint draws x 135 years (1700-1834)
#     commodity_price_summaries.csv    fitted commodity prices; only wheat is used
# Outputs (output/data/v3/): fund_series_real_v3.csv, fund_series_real_by_regime_v3.csv,
#   fund_series_real_timing_sensitivity_v3.csv, fund_real_change_draws_v3.csv,
#   loans_real_v3.csv, loans_real_by_period_v3.csv, ledger_register_unit_check_v3.csv,
#   REAL_SERIES_REPORT.md.
#
# Run: Rscript src/R/76_build_real_series_v3.R --overwrite   (from the project root)
#   write_new_v3() (script 71) refuses to replace an existing file without --overwrite;
#   with --check nothing is written. No random numbers are drawn: the price draws are
#   read from file, so the run is deterministic.
# Packages: tidyverse (readr, dplyr, tidyr, purrr, stringr, tibble), readxl.
#
# Units and conventions.
#   Ledger and register amounts are in ledger guilders: guilders:stuivers:penningen,
#   g + s/20 + p/320, already converted to decimals upstream. One rixdollar = 3 ledger
#   guilders before 1 January 1744 and 2.4 from then. This is a change in the unit of
#   account, not a loss: debtor balances carried across 1743/44 fall by exactly x0.8,
#   and ledger/probate pairs give ledger = probate guilders before 1744 and
#   0.8 x probate guilders after (verification/round2, section 6).
#   Hence _rixdollars = amount / 3 (pre-1744) or / 2.4, and _const_unit (constant
#   post-1744 guilders) = amount x 0.8 (pre-1744) or x 1; both from unit_columns_v3()
#   in 72_repair_controls_v3.R. Unsuffixed columns are transcribed units: audit only,
#   never to be compared across 1744.
#   The index is normalised to 1770-1779 = 100, so real values are in 1770s prices.
#   Transcribed amounts are never altered; missing ledger years are never interpolated
#   and no price is extrapolated before 1700 or after 1834.
#
# LIMITATION: every real value is conditional on the price project's fitted path
#   (v2_nominal_basic9_1795_offsets). The price source has no quotes for 1796-1814,
#   so real levels and changes across the British occupations rest on the model's
#   smoothing. The 5/50/95 bands are price-model uncertainty only; they do not cover
#   ledger, classification or unit uncertainty.
# =====================================================================================
# Checked capital, explicit parallel unit treatments and stock-date sensitivity.
suppressPackageStartupMessages(library(tidyverse))
source('src/R/71_inventory_ledger_geometry_v3.R')
source('src/R/72_repair_controls_v3.R')
# ledger_out (= output/data/v3) is defined in 71_inventory_ledger_geometry_v3.R.
out<-ledger_out
# RELEASE: config_v3 resolves the external, read-only price project.
# Set CHURCH_CREDIT_PRICES or supply the documented external/prices folder.
p<-v3_price_data()
# Helpers: rd() reads a CSV with full type guessing; avg() and qs() return NA rather
# than NaN or an error when every value is missing; qs() gives the 5/50/95 quantiles;
# md() formats a data frame as a Markdown table for the report.
rd<-function(x) read_csv(x,show_col_types=FALSE,guess_max=Inf)
avg<-function(x) if(all(is.na(x)))NA_real_ else mean(x,na.rm=TRUE)
qs<-function(x) if(all(is.na(x)))rep(NA_real_,3) else unname(quantile(x,c(.05,.5,.95),na.rm=TRUE))
md<-function(x) {x<-as.data.frame(x);x[]<-lapply(x,function(v)if(is.numeric(v))format(round(v,3),trim=TRUE) else as.character(v));c(paste('|',paste(names(x),collapse=' | '),'|'),paste('|',paste(rep('---',ncol(x)),collapse=' | '),'|'),apply(x,1,function(v)paste('|',paste(v,collapse=' | '),'|')))}
# Point price path: index_point (1770-79 = 100) and inflation_pct by year. index_lag
# is the previous year's index. It deflates opening (1 January) stocks, which were
# accumulated at year t-1 prices. 1700 has no lag, so the 1700 opening has no real
# value (asserted below).
price<-rd(file.path(p,'annual_inflation_1700_1834.csv')) |> arrange(year) |> mutate(index_lag=lag(index_point))
# Joint draws: 1,000 complete price paths x 135 years (1700-1834) = 135,000 rows.
# The lag and inflation are computed within draw_id, so every multi-year comparison
# uses one coherent path, as the price project's DATA_USE.txt requires. Marginal
# quantiles of different years must never be combined.
draw<-rd(file.path(p,'annual_index_joint_draws.csv.gz')) |> arrange(draw_id,year) |> group_by(draw_id) |> mutate(index_lag=lag(index),inflation=index/index_lag-1) |> ungroup()
stopifnot(!anyDuplicated(draw[c('year','draw_id')]),all(draw$index>0),nrow(draw)==135000)
# Point real series. Opening stocks (1 January) use index(t-1), the primary timing;
# capital_real_t uses index(t) as a timing sensitivity. Closing stocks (31 December)
# and flows during the year (interest, relief) use index(t). Yields are within-year
# ratios in one unit and need no unit conversion.
# Real return = (1 + nominal yield) / (1 + inflation) - 1.
# LIMITATION: interest income is interest posted (accrued), not cash collected, so
# these yields are not portfolio returns (see COLLECTION_REPORT.md).
f<-rd(file.path(out,'fund_series_annual_v3.csv')) |> left_join(price,by='year')
f$capital_nominal<-f$capital_opening_checked
f$capital_real<-f$capital_opening_checked*100/f$index_lag
f$capital_real_t<-f$capital_opening_checked*100/f$index_point
f$capital_closing_real<-f$capital_closing_checked*100/f$index_point
f$nominal_yield_capital<-f$income_interest/f$capital_opening_checked
f$nominal_yield_interest_bearing<-f$income_interest/f$interest_bearing_loans_opening
f$real_return_capital<-(1+f$nominal_yield_capital)/(1+f$inflation_pct/100)-1
f$real_return_interest_bearing<-(1+f$nominal_yield_interest_bearing)/(1+f$inflation_pct/100)-1
f$interest_income_real<-f$income_interest*100/f$index_point
f$relief_spending_real<-f$relief_spending*100/f$index_point
f$private_loans_real<-f$private_debtor_loans_opening*100/f$index_lag
f$interest_bearing_loans_real<-f$interest_bearing_loans_opening*100/f$index_lag
# Add _const_unit and _rixdollars versions of every money column (see header).
moneycols<-c('capital_nominal','capital_real','capital_real_t','capital_closing_real','interest_income_real','relief_spending_real','private_loans_real','interest_bearing_loans_real')
f<-unit_columns_v3(f,moneycols)
# Ratios are unit-free, so their _const_unit copies equal the transcribed values.
for(n in c('nominal_yield_capital','nominal_yield_interest_bearing','real_return_capital','real_return_interest_bearing'))f[[paste0(n,'_const_unit')]]<-f[[n]]
f$opening_deflator_timing<-'year t-1 (primary)';f$closing_deflator_timing<-'year t'
# The same calculations on every price draw, for the uncertainty bands.
paths<-draw |> left_join(f |> select(year,capital_opening_checked,capital_closing_checked,constant_unit_factor,nominal_yield_capital,nominal_yield_interest_bearing,income_interest,relief_spending),by='year') |>
 mutate(capital_real=capital_opening_checked*100/index_lag,capital_real_t=capital_opening_checked*100/index,capital_closing_real=capital_closing_checked*100/index,interest_income_real=income_interest*100/index,relief_spending_real=relief_spending*100/index,real_return_capital=(1+nominal_yield_capital)/(1+inflation)-1,real_return_interest_bearing=(1+nominal_yield_interest_bearing)/(1+inflation)-1)
for(n in intersect(moneycols,names(paths)))paths[[paste0(n,'_const_unit')]]<-paths[[n]]*paths$constant_unit_factor
for(n in c('nominal_yield_capital','nominal_yield_interest_bearing','real_return_capital','real_return_interest_bearing'))paths[[paste0(n,'_const_unit')]]<-paths[[n]]
# Year-by-year 5/50/95 bands across draws, attached to the point series. Money bands
# are converted to constant units with the same 0.8 / 1 factor.
uncertain<-c('capital_real','capital_real_t','capital_closing_real','interest_income_real','relief_spending_real','real_return_capital','real_return_interest_bearing')
for(n in uncertain) {
 z<-paths |> group_by(year) |> summarise(q05=qs(.data[[n]])[1],q50=qs(.data[[n]])[2],q95=qs(.data[[n]])[3],.groups='drop')
 for(q in c('q05','q50','q95')) {f[[paste0(n,'_',q)]]<-z[[q]][match(f$year,z$year)];f[[paste0(n,'_',q,'_const_unit')]]<-f[[paste0(n,'_',q)]]*if(n %in% moneycols)f$constant_unit_factor else 1}
}
# Political regimes used in the paper: VOC rule to 1794 (with three sub-periods),
# First British occupation 1795-1802, Batavian Republic 1803-1805, British 1806-1825
# (1825 is the last ledger year in scope).
regimes<-tribble(~regime,~start,~end,'VOC',1700,1794,'VOC_1700_1749',1700,1749,'VOC_1750_1779',1750,1779,'VOC_1780_1794',1780,1794,'First_British',1795,1802,'Batavian',1803,1805,'British',1806,1825)
metrics<-c(moneycols,'nominal_yield_capital','nominal_yield_interest_bearing','real_return_capital','real_return_interest_bearing')
# Regime means. point = mean of the point series over the years available; n_years
# is metric-specific because missing ledger years are skipped, never filled. The band
# averages each draw over the regime, then takes quantiles across draws. Nominal yields
# carry no price uncertainty, so their bands collapse to the point. Metrics not
# computed on the draws (capital_nominal, private and interest-bearing loans) get NA
# bands. The transcribed_units rows are audit only: money metrics in regimes that span
# 1744 mix two units.
# LIMITATION: pre-1750 yield means depend on the checked capital digits; correcting the
# 1724 opening alone moved the 1700-1749 nominal mean from 5.11% to 3.86%
# (verification/LEDGER_VERIFICATION.md, check 5).
regout<-pmap_dfr(regimes,function(regime,start,end){
 map_dfr(c('transcribed_units','constant_post1744_units'),function(treatment){
  map_dfr(metrics,function(metric){
   nm<-if(treatment=='constant_post1744_units')paste0(metric,'_const_unit') else metric
   z<-f[f$year>=start & f$year<=end,];q<-rep(NA_real_,3)
   if(nm %in% names(paths))q<-qs((paths |> filter(between(year,start,end)) |> group_by(draw_id) |> summarise(v=avg(.data[[nm]])))$v)
   tibble(regime,start,end,unit_treatment=treatment,metric,point=avg(z[[nm]]),n_years=sum(!is.na(z[[nm]])),q05=q[1],q50=q[2],q95=q[3])
  })
 })
})
# Headline real change in opening capital, 1795 to 1825 (the paper's c. -46%): the
# percentage change is computed within each draw and quantiles are taken across draws.
# Both years are post-1744, so transcribed units equal constant units here.
# Paired-draw endpoint sensitivity, never divide independent marginal bounds.
sensitivity<-map_dfr(c('capital_real','capital_real_t','capital_closing_real'),function(metric){
 x<-paths |> filter(year %in% c(1795,1825)) |> select(draw_id,year,all_of(metric)) |> pivot_wider(names_from=year,values_from=all_of(metric))
 q<-qs(100*(x$`1825`/x$`1795`-1))
 tibble(metric,start=f[[metric]][f$year==1795],end=f[[metric]][f$year==1825],change_pct=100*(end/start-1),q05=q[1],q50=q[2],q95=q[3])
})
write_new_v3(sensitivity,'fund_series_real_timing_sensitivity_v3.csv')
# Publish every draw's numerator, denominator and change so the band can be checked.
change_draws<-map_dfr(c('capital_real','capital_real_t','capital_closing_real'),function(metric){
 paths |> filter(year %in% c(1795,1825)) |> select(draw_id,year,all_of(metric)) |> pivot_wider(names_from=year,values_from=all_of(metric)) |>
  transmute(draw_id,metric,start_year=1795,end_year=1825,start_value=`1795`,end_value=`1825`,change_pct=100*(end_value/start_value-1),source_file=file.path(p,'annual_index_joint_draws.csv.gz'),source_columns='draw_id, year, index; lag within draw_id for opening stock')
})
write_new_v3(change_draws,'fund_real_change_draws_v3.csv')
# Loan register (Loans.xlsx, a compilation of the deaconry's loan register; one row per
# entry, 800 rows). Every cell is read as text so that no source string is coerced.
loans<-readxl::read_excel('Loans.xlsx',sheet='Loans to Individuals (Alph.)',col_types='text',.name_repair='unique')
# parse_amount(): converts the 'AMOUNT (f)' text to a number. Accepted forms: a plain
# number ('1600', '448.8'); a sum of two parts ('1000 + 600' -> 1600); a number with a
# leading asterisk ('*800') or a bracketed word ('800 (ca.)'). Anything else becomes
# NA and stays visible in loans_real_v3.csv; the raw text is kept unchanged.
parse_amount<-function(x){if(is.na(x))return(NA_real_);if(grepl('^[0-9]+(\\.[0-9]+)?$',x))return(as.numeric(x));if(grepl('^[0-9]+ \\+ [0-9]+$',x))return(sum(as.numeric(strsplit(x,' + ',fixed=TRUE)[[1]])));if(grepl('^\\* ?[0-9]+$|^[0-9]+ \\([A-Za-z]+\\.?\\)$',x))return(as.numeric(stringr::str_extract(x,'[0-9]+')));NA_real_}
# year = first four digits of YEAR; a '?' marks an uncertain year (flag kept, not
# used to drop entries). Register amounts are in ledger guilders: /3 before 1744 and
# /2.4 from 1744 give rixdollars. Real amounts use the same-year index(t), because an
# entry is a flow in year t. amount_real is constant post-1744 guilders (rd x 2.4)
# at 1770s prices.
loans<-loans |> mutate(register_entry_id=row_number(),year=as.integer(str_extract(YEAR,'^[0-9]{4}')),year_uncertain=str_detect(coalesce(YEAR,''),'\\?'),amount_nominal=vapply(`AMOUNT (f)`,parse_amount,numeric(1))) |> left_join(price,by='year') |> mutate(amount_rixdollars=amount_nominal/ifelse(year<1744,3,2.4),amount_real_rixdollars=amount_rixdollars*100/index_point,amount_real=amount_rixdollars*2.4*100/index_point)
loans<-unit_columns_v3(loans,c('amount_nominal'))
loans$amount_real_const_unit<-loans$amount_real
# Wheat equivalents: amounts in rixdollars divided by the fitted median wheat price
# (rixdollars per the price project's standard wheat unit) in the same year.
# LIMITATION: fitted wheat prices are model-dependent; the report lists wheat
# equivalents under 'not to be used'.
wheat<-rd(file.path(p,'commodity_price_summaries.csv')) |> filter(tolower(commodity)=='wheat') |> select(year,wheat_price_rixdollars=price_median)
loans<-left_join(loans,wheat,by='year') |> mutate(wheat_equivalent=amount_rixdollars/wheat_price_rixdollars)
f<-left_join(f,wheat,by='year') |> mutate(capital_wheat_equivalent=capital_opening_checked_rixdollars/wheat_price_rixdollars)
# Register loan sizes by decade within 1685-1829 (this drops the transcribed year 1916
# and the undated entries). Grouping by unit_regime splits the 1740s into a pre-1744
# and a from-1744 row. Paper source: amount_rixdollars_median, period_type = 'decade'.
# LIMITATION: after 1800 most register entries are takeovers of existing debts, so
# 'loan size' then mostly measures debts changing hands, not new cash lending.
loanout<-loans |> filter(between(year,1685,1829)) |> mutate(decade=10*floor(year/10)) |> group_by(decade,unit_regime) |> summarise(n=n(),amounts_known=sum(!is.na(amount_nominal)),across(c(amount_nominal,amount_nominal_const_unit,amount_rixdollars,amount_real,amount_real_rixdollars),list(mean=avg,median=~if(all(is.na(.x)))NA_real_ else median(.x,na.rm=TRUE))),.groups='drop')
loanout<-loanout |> mutate(period_type='decade',period=if_else(decade==1740,if_else(grepl('pre|before',unit_regime),'1740-43','1744-49'),paste0(decade,'s')))
# The same summaries by political regime (overlapping VOC sub-periods; no unit split,
# so only the _rixdollars and _const_unit columns are comparable across 1744).
loanreg<-pmap_dfr(regimes,function(regime,start,end) {
 loans |> filter(between(year,start,end)) |> summarise(period_type='regime',period=regime,n=n(),amounts_known=sum(!is.na(amount_nominal)),across(c(amount_nominal,amount_nominal_const_unit,amount_rixdollars,amount_real,amount_real_rixdollars),list(mean=avg,median=~if(all(is.na(.x)))NA_real_ else median(.x,na.rm=TRUE))))
})
loanout<-bind_rows(loanout,loanreg)
loanout<-loanout |> relocate(matches('const_unit|rixdollars'),.after=amounts_known)
regout<-regout |> arrange(match(unit_treatment,c('constant_post1744_units','transcribed_units')),start,metric)
# 1744 unit check: compares each 1742-1745 register amount with the matched ledger
# account-year (opening, new advance, transfer in). A ratio of 1 means register and
# ledger record the amount in the same unit. A diagnostic only: amount agreement was
# used to match the entries, so it is not independent evidence on the unit.
# Register timing is an event-year flow. It is not a repeated annual balance panel.
reg<-rd(file.path(out,'register_entry_classification_v3.csv'))
rcheck<-reg |> mutate(register_amount=suppressWarnings(as.numeric(amount_raw))) |> left_join(rd(file.path(out,'debtor_account_years_v3.csv')) |> select(account_id,opening_balance_checked,new_advance,transferred_in,additional_capital_postings),by=c('matched_account_id'='account_id')) |> filter(year %in% 1742:1745) |> mutate(ratio_to_opening=ifelse(opening_balance_checked>0,register_amount/opening_balance_checked,NA_real_),ratio_to_advance=ifelse(new_advance>0,register_amount/new_advance,NA_real_),ratio_to_transfer=ifelse(transferred_in>0,register_amount/transferred_in,NA_real_))
write_new_v3(rcheck,'ledger_register_unit_check_v3.csv')
# Write the CSVs (skipped under --check; refused without --overwrite).
write_new_v3(f,'fund_series_real_v3.csv');write_new_v3(regout,'fund_series_real_by_regime_v3.csv');write_new_v3(loans,'loans_real_v3.csv');write_new_v3(loanout,'loans_real_by_period_v3.csv')
# Assertions: 145 unique fund years (1685-1829), all 800 register rows, the
# opening-deflation identity, and no real opening value for 1700 or earlier.
stopifnot(nrow(f)==145,nrow(loans)==800,!anyDuplicated(f$year),all(abs(f$capital_real-f$capital_opening_checked*100/f$index_lag)<1e-7,na.rm=TRUE),all(is.na(f$capital_real[f$year<=1700])))
# Report. The capital benchmark years are a fixed choice of the authors.
bench<-f |> filter(year %in% c(1722,1750,1780,1795,1804,1815,1822,1825)) |> select(year,capital_opening_checked_const_unit,capital_opening_checked_rixdollars,capital_real_const_unit,capital_real_rixdollars,capital_real_t_const_unit,capital_closing_real_const_unit)
results<-regout |> filter(unit_treatment=='constant_post1744_units',metric %in% c('nominal_yield_capital','real_return_capital','relief_spending_real')) |>
 mutate(across(c(point,q05,q50,q95),~ifelse(metric=='relief_spending_real',.x,100*.x)))
# Report text. Narrative sentences, the verifier's benchmark figures and the 1744
# register examples are typed in, not computed: re-check them if any input changes.
report<-c('# Real series v3: checked results','',
 'Results are in rixdollars and constant post-1744 guilders. Real levels use 1770s purchasing power.','',
 md(bench |> select(year,capital_opening_checked_rixdollars,capital_opening_checked_const_unit,capital_real_rixdollars,capital_real_const_unit)),'',
 paste('Primary opening-stock deflation uses t-1. Real opening capital changes',round(sensitivity$change_pct[1],2),'percent from 1795 to 1825; paired-draw 5/50/95 percent:',paste(round(unlist(sensitivity[1,c('q05','q50','q95')]),2),collapse=' / '),'.'),'',
 '## Safe','', 'Checked nominal capital and nominal register-size arithmetic in the stated units; within-year ratios with matched denominators.','',
 '## Qualified','', 'Real levels and changes condition on the supplied fitted price path, including the 1796–1814 quote gap. Register sizes after 1800 largely describe debts changing hands. The price intervals do not cover ledger or classification uncertainty.','',
 '## Not to be used','',
 '- Wheat equivalents use ledger amounts divided by 3 before 1744 and by 2.4 from 1744; fitted wheat prices are model-dependent.',
 '- Unchecked capital digits, apparent cross-1744 capital losses, or original 1700-1749 yield means.',
 '- Conditional income yields as total portfolio returns; interest transferred is accrued, not cash collected.',
 '- Incomplete loan-book subtotals as complete portfolios, or conditional 6% accrued-interest estimates as observed arrears.',
 '- Price bands as encompassing ledger errors or unit uncertainty: they condition on the supplied fitted price paths. The price source has no quotes in 1796-1814.','',
 'Rixdollars (_rixdollars) and constant post-1744 guilders (_const_unit) are the presentation units; transcribed-unit levels are audit only. Pre-1744 amounts are multiplied by 0.8 for constant guilders, or divided by 3 for rixdollars. From 1744 divide by 2.4 for rixdollars. Within-year yields are invariant when numerator and denominator use the same factor.','',
 '## Capital levels and timing sensitivity','',md(bench),'',md(sensitivity),'',
 'capital_real is checked opening capital times 100/index(t-1); capital_real_t is the sensitivity using index(t); capital_closing_real is checked closing capital times 100/index(t). Flows use index(t). No interpolation or price backcast; 1700 opening real value is missing because no 1699 index is provided.','',
 '## Regime means under both unit treatments','','Yields and returns in this table are percentages; relief is in 1770s units. CSV yield and return fields remain fractions.','',md(results),'',
 'Regime means use available years; n_years is metric-specific. Returns are (1 + interest/checked opening capital)/(1 + annual inflation) - 1. Fractions, not percentages, in yield/return columns. The repaired early parsing restores previously missing years, so means need not equal a calculation that fixes only 1724 and retains the old coverage.','',
 '## Yield decomposition by decade','',md(rd(file.path(out,'fund_yield_decomposition_by_decade_v3.csv'))),'',
 'Non-earning assets, interest-free claims, conditional accrued-interest balances and part-year/new-loan timing are separated; an unreconciled residual is retained. Annual decomposition includes parallel constant-unit amounts and coverage. No residual is forced into unpaid interest.','',
 '## Register amounts and the unit break','',md(loans |> filter(year %in% 1742:1745) |> group_by(year) |> summarise(entries=n(),known=sum(!is.na(amount_nominal)),mean=avg(amount_nominal),mean_const_unit=avg(amount_nominal_const_unit),.groups='drop')),'',md(rcheck |> select(year,raw_name,amount_raw,opening_balance_checked,new_advance,transferred_in,additional_capital_postings,ratio_to_opening,ratio_to_advance,ratio_to_transfer)),'',
 'Loans.xlsx is a register of entries, not annual carryovers. There are no 1743 register entries, so it cannot independently reproduce the 1743-close/1744-opening test. The matched 1744 David de Villiers transfer (3360) and Gerrit Mostert additional capital posting (960) follow the amounts in that year\'s ledger; they are not January carryovers. Cross-sectional changes in average size do not identify an exchange factor. Matched ledger comparisons are listed in ledger_register_unit_check_v3.csv; amount agreement used during classification is not independent unit evidence. The settled unit conversion is applied to every loan before deflation. Nominal rixdollar and constant-unit medians are reported by decade and regime. Uncertain years are flagged; the written 1916 is retained and excluded from in-scope summaries.','',
 '## PAPER NUMBERS','',
 'Nominal register medians: loans_real_by_period_v3.csv, amount_rixdollars_median (period_type = decade). Conditional real medians: amount_real_rixdollars_median. The verifier cleared approximately 667 nominal rd in the 1730s–1750s, 1,333 in the 1760s–1770s, a real peak around 1,650 rd in the 1780s and about 510 in the 1820s. Capital levels: fund_series_real_v3.csv, capital_opening_checked_rixdollars and capital_real_rixdollars; the latter is conditional, not independently observed purchasing power.','',
 '## Reproduction and validation','',paste('Read-only price input:',p),
 'Rscript src/R/76_build_real_series_v3.R --overwrite. Assertions: 145 unique fund years, 800 register rows, 135000 unique positive joint draw indices, opening-deflation identity and no pre-1701 opening deflation. The 5/50/95 bands use matched complete draw paths. No source, verifier, pilot, probate or price file is written.',paste('Built','reproducible build; see PIPELINE_MANIFEST_v3.csv'))
report<-c(report,'',paste('Joint-draw source:',file.path(p,'annual_index_joint_draws.csv.gz')),
 'Columns: draw_id, year, index. Sort by draw_id and year, compute lag(index) within each draw; divide checked opening by lag(index)/100. Pair 1795 and 1825 within draw_id. fund_real_change_draws_v3.csv publishes every numerator, denominator and percentage change. annual_inflation_1700_1834.csv contains only marginal quantiles and cannot reproduce this band.',
 'Wheat equivalents use commodity_price_summaries.csv, commodity == Wheat, price_median, joined by year; amounts are in rixdollars before division. No interpolation is performed here. These are conditional fitted-price equivalents.',
 'Safe: checked capital in constant post-1744 units and rixdollars; within-year yields; documented real-series arithmetic. Qualification: fitted price paths, especially the 1796-1814 quote gap, and incomplete panel components. Must not be used: transcribed-unit cross-1744 levels; marginal-price bounds as paired-draw change intervals.')
# REAL_SERIES_REPORT.md is written only when --check is absent.
if(!'--check' %in% commandArgs(TRUE))writeLines(enc2utf8(report),file.path(out,'REAL_SERIES_REPORT.md'),useBytes=TRUE)
print(sensitivity)
