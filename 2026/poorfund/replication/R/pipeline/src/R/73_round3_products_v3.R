local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# ======================================================================================
# 73_round3_products_v3.R -- third-round ledger products: the 1770 journal, write-offs,
#   checked arrears, concentration, new lending and the arithmetic audit
#
# Purpose. Takes the debtor panel, spells and register classes just written by
# 73_round2_products_v3.R and adds the products of the third revision: the 1 January
# 1770 journal openings, the two journal write-offs and the 1758 Debits interest
# write-off, the checked arrears measure (charge posted at the end of t-1 against cash
# received in t) with spell-bootstrap intervals, the concentration table, annual and
# decadal new lending and takeovers, and the account-years that fail their own totals.
#
# Pipeline position. Sourced, not run on its own, by 73_rebuild_round3_v3.R (stage 5 of
# 76_run_ledger_pipeline_v3.R), after round2_products_v3() and before
# 76_build_real_series_v3.R, 76_round3_validation_v3.R and 76_round3_assertions_v3.R.
# It needs fund_series_real_v3.csv from the stage-4 run of 76_build_real_series_v3.R,
# so it cannot run on a clean output folder by itself. 77_collection_and_loss_v3.R
# (stage 11) later reads fund_writeoffs_v3.csv and
# fund_new_lending_by_decade_v3.csv; their final versions are written by
# this script's.
#
# Inputs (output/data/v3/ unless stated):
#   debtor_account_years_v3.csv, debtor_spells_v3.csv, debtor_debt_chains_v3.csv,
#     register_entry_classification_v3.csv (73_round2_products_v3.R, same stage);
#     debtor_spells and debtor_debt_chains are read but not used.
#   fund_writeoffs_v3.csv (73_revision_report_v3.R, stage 3);
#   fund_series_annual_v3.csv; fund_series_real_v3.csv (76_build_real_series_v3.R).
#   output/data/archive_v2/church_archive_docx_rows_v2.csv.gz via load_rows_v3(): the
#     transcribed rows of the Cape Town Dutch Reformed Church deaconry account books
#     (GEM-K 1341-1365, DRC Archive, Stellenbosch). The 1770 journal is kas_doc_0088.
# Outputs (output/data/v3/): ledger_1770_openings, ledger_1770_schedule_controls,
#   ledger_1770_balance_links, fund_writeoffs, fund_writeoff_reconciliation,
#   debtor_arrears_by_year, debtor_arrears_by_period, debtor_arrears_runs,
#   debtor_arrears_run_distribution, debtor_arrears_run_summary, debtor_account_years
#   (rewritten with the checked arrears and 1770 columns), fund_series_annual
#   (rewritten), fund_concentration, fund_new_lending_by_year,
#   fund_new_lending_by_decade, ledger_remaining_arithmetic_failures,
#   ledger_arithmetic_failure_counts (all *_v3.csv).
# Flags. All writes go through write_new_v3() (71_inventory_ledger_geometry_v3.R):
#   it refuses to overwrite an existing file without --overwrite and writes nothing
#   under --check. Packages: tidyverse, jsonlite.
# Seed. set.seed(20261119) fixes the 2,000 spell-bootstrap draws behind the arrears
#   intervals in debtor_arrears_by_period_v3.csv; nothing else here is random.
#
# Conventions. Amounts are ledger guilders:stuivers:penningen, g + s/20 + p/320. The
# ledger guilder is 1/3 rixdollar before 1 January 1744 and 1/2.4 from then, proven
# from debtor/probate pairs (verification/round2/LEDGER_VERIFICATION_ROUND2.md, check
# 5); a pre-1744 amount x 0.8 is in constant post-1744 guilders. unit_columns_v3()
# adds the _rixdollars and _const_unit columns. Transcribed amounts are never altered:
# corrections live in *_checked columns with their evidence. Missing ledger years are
# never interpolated.
# ======================================================================================
# Reproducible round-three products. Verification inputs are read only AFTER
# constructing results, and never determine classifications or amounts.
suppressPackageStartupMessages(library(tidyverse))
source('src/R/73_build_debtor_panel_v3.R')
source('src/R/72_repair_controls_v3.R')
source('src/R/73_round2_products_v3.R')
source('src/R/73_checked_postings_v3.R')
# rd(): read one v3 output table from output/data/v3/.
rd<-function(n)read_csv_v3(file.path(ledger_out,n))
d<-rd('debtor_account_years_v3.csv');s<-rd('debtor_spells_v3.csv')
reg<-rd('register_entry_classification_v3.csv');chains<-rd('debtor_debt_chains_v3.csv')

# Read the January 1770 journal schedule; never infer a December balance.
# kas_doc_0088 is the journal of 1 January 1770, one row per account with four cells:
# folio, description (the account name), principal, balance. It fills part of the
# 1768-70 gap in the surviving books, but with January stocks only.
raw<-load_rows_v3();jr<-raw |> filter(document_id=='kas_doc_0088')
# money3(x): parse one transcribed amount "g:s:p" into decimal guilders.
#   Accepts e.g. "1258:3:-" or "Somma 88721:8:12", with or without the florin
#   sign (f or U+0192). Dash variants become '-', and a '-' in a position means zero;
#   "g:s" gets p = 0; "Somma" (stated total) and spaces are dropped. Returns NA for any
#   other shape and for s >= 20 or p >= 16, which cannot be stuivers or penningen.
money3<-function(x) {
 x<-gsub('[\u2012\u2013\u2014\u2212]','-',x)
 x<-gsub('[\u0192fF[:space:]]','',x);x<-gsub('Somma','',x,ignore.case=TRUE)
 x<-gsub('([0-9])-:','\\1:',x);x<-sub(':$','',x)
 if(!grepl('^([0-9]+|-)(:([0-9]+|-)){1,2}$',x))return(NA_real_)
 p<-strsplit(x,':',fixed=TRUE)[[1]];p[p=='-']<-'0';v<-as.numeric(p)
 if(length(v)==2)v<-c(v,0)
 if(v[2]>=20||v[3]>=16)return(NA_real_)
 sum(v/c(1,20,320))
}
# Flatten the journal; rows that do not have exactly four cells (headings) are skipped.
j<-map_dfr(seq_len(nrow(jr)),function(i){c<-jsonlite::fromJSON(jr$cells_json[i]);if(length(c)!=4)return(NULL);tibble(source_row_id=jr$source_row_id[i],row_index=jr$row_index[i],folio=c[1],description_raw=c[2],principal_raw=c[3],balance_raw=c[4])})
# The opening schedule ends at the first folio cell reading "ultimo januarij" (the end
# of January); rows after it are January postings, not openings.
end<-min(j$row_index[grepl('ultimo januar',key_v3(j$folio))])
# Debtor openings: numeric folio, a principal and a description (the debtor's name).
# opening_balance_checked is the stated balance, principal plus any accrued interest.
jo<-j |> filter(row_index<end,grepl('^[0-9]+$',folio),nzchar(principal_raw),nzchar(description_raw)) |>
 transmute(year=1770L,account_id=source_row_id,source_row_id,raw_debtor_name=description_raw,folio,principal_raw,opening_balance_raw=balance_raw,
 opening_principal_checked=map_dbl(principal_raw,money3),opening_balance_checked=map_dbl(balance_raw,money3),
 observation_date='1770-01-01',closing_balance_checked=NA_real_,coverage='Journal opening only; no year-end stock or annual interest imputed') |>
 unit_columns_v3(c('opening_principal_checked','opening_balance_checked'))
write_new_v3(jo,'ledger_1770_openings_v3.csv')
# Control: debtor openings plus the other openings (a balance but no principal: cash,
# church ornaments) against the schedule's last "Somma". LEDGER_BUILD_REPORT.md
# reports 83,576.83 rd of debtor openings and 88,721.44 rd with cash and ornaments.
schedule_total<-j |> filter(row_index<end,grepl('somma',balance_raw,ignore.case=TRUE)) |> slice_tail(n=1)
other_open<-j |> filter(row_index<end,grepl('^[0-9]+$',folio),!nzchar(principal_raw),nzchar(balance_raw))
jcontrol<-tibble(year=1770L,debtor_openings_checked=sum(jo$opening_balance_checked),other_openings_checked=sum(map_dbl(other_open$balance_raw,money3)),schedule_total_checked=money3(schedule_total$balance_raw),difference=debtor_openings_checked+other_openings_checked-schedule_total_checked,evidence=paste(schedule_total$source_row_id,paste(other_open$source_row_id,collapse=';'))) |> unit_columns_v3(c('debtor_openings_checked','other_openings_checked','schedule_total_checked','difference'))
write_new_v3(jcontrol,'ledger_1770_schedule_controls_v3.csv')
# Evidence links to the schedule are auxiliary observations, not a complete ledger year.
# Link each journal opening to the same debtor in the nearest surviving books, 1767
# and 1771: normalised edit distance <= 0.2, and only if exactly one account in that
# year qualifies. Both years are after 1744, so no unit factor is needed.
jn<-name_key_v3(jo$raw_debtor_name)
jl<-map_dfr(seq_len(nrow(jo)),function(i){
 pool<-which(d$year %in% c(1767,1771));dist<-as.numeric(adist(jn[i],name_key_v3(d$raw_debtor_name[pool])))/pmax(nchar(jn[i]),nchar(name_key_v3(d$raw_debtor_name[pool])))
 pool<-pool[dist<=.2]
 map_dfr(split(pool,d$year[pool]),function(ix){if(length(ix)!=1)return(NULL);z<-d[ix,];tibble(journal_account_id=jo$account_id[i],account_id=z$account_id,year=z$year,spell_id=z$spell_id,opening_1770=jo$opening_balance_checked[i],observed_balance=if(z$year<1770)z$closing_balance_checked else z$opening_balance_checked,evidence='Unique compatible name in adjacent surviving ledger; amounts retained, no gap flows inferred')})
})
write_new_v3(jl,'ledger_1770_balance_links_v3.csv')
d$journal_1770_source_row<-jl$journal_account_id[match(d$account_id,jl$account_id)]
d$journal_1770_opening_checked<-jl$opening_1770[match(d$account_id,jl$account_id)]
# 1770 is after 1744: ledger guilders / 2.4 = rixdollars.
d$journal_1770_opening_rixdollars<-d$journal_1770_opening_checked/2.4
d$journal_1770_evidence<-ifelse(is.na(d$journal_1770_source_row),NA_character_,'Independent January 1770 opening observation in the intervening journal; no flows or closing balance interpolated')
# Write-offs. Start from the list built by 73_revision_report_v3.R and drop rows from
# kas_doc_0088, so that a rerun does not add the journal write-offs twice.
loss<-rd('fund_writeoffs_v3.csv') |> filter(!grepl('kas_doc_0088',coalesce(source_row_id,'')))
# Authors' reading of two rows of the 1770 journal (row_index 729 and 733):
#   729: the estate of Diederik Mulder. The text says the debt was "afgeschreven"
#     (written off) and gives two amounts in the form "f631:4:-": the first is the sum
#     recovered in 1770 (f546:6), the second the sum written off, dated 1768 (f631:4).
#     The recovery came through a court ranking of creditors of the insolvent estate.
#   733: Mattheus Wigt, written off in 1770 (f216, the row's balance cell).
# The stopifnot() below pins the two write-offs at 847.2 guilders, so a change in the
# transcription or in the row numbering stops the build.
add<-map_dfr(c(729L,733L),function(row){q<-j[j$row_index==row,];txt<-q$description_raw
 values<-str_extract_all(txt,'[\u0192]([0-9]+:[0-9\u2013\u2012-]+:[\u2013\u2012-]+)')[[1]]
 nums<-map_dbl(values,money3)
 mulder<-grepl('afgeschreven',txt) && length(nums)>=2
 amt<-if(mulder)nums[2] else money3(q$balance_raw)
 tibble(year=if(mulder)1768L else 1770L,source_row_id=q$source_row_id,raw_name=if(mulder)'Diederik Mulder estate' else 'Mattheus Wigt',amount_raw=if(mulder)values[2] else q$balance_raw,amount=amt,amount_checked=amt,count_in_loss_total=TRUE,loss_type='booked loan write-off',recovery_year=if(mulder)1770L else NA_integer_,recovered_checked=if(mulder)nums[1] else 0,net_loss_checked=amt-if(mulder)nums[1] else 0,note=txt,raw_text=txt)
}) |> unit_columns_v3(c('amount','amount_checked','recovered_checked','net_loss_checked'))
stopifnot(nrow(jo)>40,all(!is.na(jo$opening_balance_checked)),abs(sum(add$amount_checked)-847.2)<.001)
loss<-bind_rows(loss,add)
# Winst en Verlies debit against interest: distinct from the following
# Debits principal/claim write-off. Preserve the source amount and text.
# Authors' reading of kas_doc_0082:1:115 (1758): a Winst en Verlies (profit and loss)
# debit "aan intresten" (to interest) of f132:16 = 132.8 guilders = 55.33 rd, the
# interest of the Debits account written off through the interest account. It is
# counted once in the loss total; the next debit, Debits' principal, is separate.
deb<-raw |> filter(source_row_id=='kas_doc_0082:1:115')
cc<-jsonlite::fromJSON(deb$cells_json)
stopifnot(grepl('aan intresten',cc[4]),grepl('Winst en Verlies',cc[2]))
da<-money3(cc[6])
stopifnot(abs(da-132.8)<.001)
loss<-loss |> mutate(count_in_loss_total=if_else(source_row_id=='kas_doc_0082:1:115' & side=='debit',TRUE,count_in_loss_total),
 loss_type=if_else(source_row_id=='kas_doc_0082:1:115' & side=='debit','Debits interest written off through interest account',loss_type),
 note=if_else(source_row_id=='kas_doc_0082:1:115' & side=='debit','Winst en Verlies debit aan intresten; adjacent Debits debit is separate. Raw 132:16 guilders / 2.4 = 55.333333 rd.',note))
stopifnot(any(loss$source_row_id=='kas_doc_0082:1:115' & loss$count_in_loss_total))
write_new_v3(loss,'fund_writeoffs_v3.csv')
# Loss reconciliation: positive booked write-offs, recoveries already entered as
# negative amounts, recoveries recorded separately (Mulder) and the net, in constant
# post-1744 guilders; / 2.4 gives rixdollars.
loss_summary<-loss |> filter(count_in_loss_total) |> summarise(booked_positive_writeoffs_const_unit=sum(pmax(amount_checked_const_unit,0),na.rm=TRUE),previously_signed_recoveries_const_unit=-sum(pmin(amount_checked_const_unit,0),na.rm=TRUE),separately_recorded_recoveries_const_unit=sum(recovered_checked_const_unit,na.rm=TRUE),net_loss_const_unit=sum(amount_checked_const_unit,na.rm=TRUE)-sum(recovered_checked_const_unit,na.rm=TRUE))
for(n in names(loss_summary))loss_summary[[sub('_const_unit$','_rixdollars',n)]]<-loss_summary[[n]]/2.4
write_new_v3(loss_summary,'fund_writeoff_reconciliation_v3.csv')

# Cash paid in t is compared with the charge due from t-1. Raw amounts and
# legacy allocation columns remain intact; this is a separate checked measure.
# cash_received_checked: all cash credited in the year (interest, mixed repayments,
# unallocated receipts and principal repaid); NA if any of these amounts is unreadable.
# LIMITATION: principal repaid counts as cash here, so a debtor who repaid principal
# but no interest may not be flagged; large cash settlements can include principal.
d$cash_received_checked<-map_dbl(d$checked_lines_json,function(js){e<-read_entries_v3(js);ix<-e$side=='credit' & e$category %in% c('interest_paid','mixed_repayment','unallocated_receipt','principal_repaid');if(anyNA(e$amount[ix]))NA_real_ else sum(e$amount[ix])})
# Within each spell: the previous observed year, its charge, opening and new funding.
d<-d |> arrange(spell_id,year) |> group_by(spell_id) |> mutate(previous_observed_year=lag(year),previous_interest_charge=lag(interest_charged),previous_opening=lag(opening_balance_checked),previous_funding=lag(new_advance+transferred_in),first_observation=row_number()==1L) |> ungroup()
# part_year_due: last year's charge fell on a loan first funded that year (opening 0),
# so it covers only part of a year.
d$part_year_due<-coalesce(d$previous_funding>0 & d$previous_opening==0,FALSE)
# An account-year is assessable only if: year >= 1719; a private debtor; not the
# spell's first observation; the ledger for t-1 survives; interest was charged in t-1
# and in t; the t-1 charge was not a part-year first charge; cash is readable; and it
# is not a transfer out without cash (< 0.5 guilder). The denominator therefore need
# not equal the round-3 verifier's.
# LIMITATION: no arrears measure before 1719; earlier interest postings are not
# reliable enough (round-3 verification, item 4).
d$arrears_assessable<-coalesce(d$year>=1719 & !d$institutional_debtor & !d$first_observation & d$year==d$previous_observed_year+1 & d$previous_interest_charge>0 & d$interest_charged>0 & !d$part_year_due & !is.na(d$cash_received_checked) & !(d$transferred_out>0 & d$cash_received_checked<.5),FALSE)
# Due in t = the charge posted at 31 December t-1. For t = 1744 that charge is in
# pre-1744 guilders and is multiplied by 0.8 to compare with 1744 cash.
d$interest_due_checked<-ifelse(d$arrears_assessable,d$previous_interest_charge*ifelse(d$year==1744,.8,1),NA_real_)
# arrears_flag: cash short of the due by more than 0.5 guilder ("paid less than a full
# year"); missed_whole_year_flag: less than 0.5 guilder of cash ("paid nothing").
# The 0.5-guilder tolerance is the coder's choice, not a source convention.
d$arrears_flag<-ifelse(d$arrears_assessable,d$cash_received_checked<d$interest_due_checked-.5,NA)
d$missed_whole_year_flag<-ifelse(d$arrears_assessable,d$cash_received_checked<.5,NA)
d$arrears_basis<-'Interest charged on 31 December t-1, tested against cash received in t; first observations, first partial-year charges, no-interest and unobserved prior years excluded; transfer without cash unassessable'
# Keep the earlier contemporaneous-shortfall measure as *_legacy, for audit only.
# This assumes debtor_account_years_v3.csv was just rewritten by round2_products_v3();
# rerun alone on its own output, the legacy column would receive the checked values.
d$unpaid_interest_current_legacy<-d$unpaid_interest_current
d$unpaid_interest_current<-ifelse(d$arrears_assessable,pmax(0,d$interest_due_checked-d$cash_received_checked),NA_real_)
# Annual shares of assessable accounts.
ar<-d |> group_by(year) |> summarise(accounts_assessable=sum(arrears_assessable),accounts_missed=sum(missed_whole_year_flag,na.rm=TRUE),accounts_short=sum(arrears_flag,na.rm=TRUE),share_missed=accounts_missed/accounts_assessable,share_short=accounts_short/accounts_assessable,.groups='drop')
write_new_v3(ar,'debtor_arrears_by_year_v3.csv')
# Period shares with 95% intervals: cluster bootstrap over spells (2,000 draws of
# whole spells with replacement), percentile interval. The draws follow the seed in
# the order periods x measures, so the intervals are reproducible.
set.seed(20261119)
ap<-map_dfr(split(d[d$arrears_assessable,],period_v3(d$year[d$arrears_assessable])),function(z){map_dfr(c('missed_whole_year_flag','arrears_flag'),function(measure){g<-z |> group_by(spell_id) |> summarise(n=n(),events=sum(.data[[measure]]),.groups='drop');bs<-replicate(2000,{q<-g[sample.int(nrow(g),nrow(g),TRUE),];sum(q$events)/sum(q$n)});tibble(period=period_v3(z$year[1]),measure,accounts=nrow(z),share=sum(g$events)/sum(g$n),lower95=quantile(bs,.025),upper95=quantile(bs,.975))})})
write_new_v3(ap,'debtor_arrears_by_period_v3.csv')
# Runs: consecutive flagged years within a spell. A run breaks at an unflagged or
# unassessable year, at a missing ledger year, or at a new spell.
runs<-map_dfr(c('missed_whole_year_flag','arrears_flag'),function(measure){
 z<-d |> select(spell_id,year,raw_debtor_name,all_of(measure)) |> arrange(spell_id,year)
 flag<-coalesce(z[[measure]],FALSE)
 z$run_group<-cumsum(!flag | !lag(flag,default=FALSE) | z$year!=lag(z$year,default=z$year[1]-1)+1 | z$spell_id!=lag(z$spell_id,default=''))
 z[flag,] |> group_by(spell_id,run_group) |> summarise(raw_name=first(raw_debtor_name),start_year=min(year),end_year=max(year),run_length=n(),.groups='drop') |> mutate(measure)
})
# How a run ended: cash received in the year after it, or a gap/spell end (no cash
# observed). next_cash == 0 can only mean that the next year was not assessable.
runs<-runs |> rowwise() |> mutate(next_cash={v<-d$cash_received_checked[d$spell_id==spell_id & d$year==end_year+1];if(length(v))v[1] else NA_real_},ended_by=ifelse(is.na(next_cash),'gap or spell boundary',ifelse(next_cash>0,'cash receipt in following year','not assessable'))) |> ungroup()
# lump_cash_settlement: next year's cash exceeds one annual charge (+0.5 guilder);
# explicit_interest_catch_up: next year's posted interest exceeds it. The 0.8 converts
# a 1743 charge into 1744 units.
runs<-runs |> rowwise() |> mutate(last_annual_charge={v<-d$interest_charged[d$spell_id==spell_id & d$year==end_year];if(length(v))v[1] else NA_real_},next_interest_paid={v<-d$interest_paid_checked[d$spell_id==spell_id & d$year==end_year+1];if(length(v))v[1] else NA_real_},lump_cash_settlement=coalesce(next_cash>last_annual_charge*ifelse(end_year==1743,.8,1)+.5,FALSE),explicit_interest_catch_up=coalesce(next_interest_paid>last_annual_charge*ifelse(end_year==1743,.8,1)+.5,FALSE)) |> ungroup()
write_new_v3(runs,'debtor_arrears_runs_v3.csv');write_new_v3(count(runs,measure,run_length,ended_by),'debtor_arrears_run_distribution_v3.csv')
write_new_v3(runs |> group_by(measure) |> summarise(episodes=n(),episodes_3plus=sum(run_length>=3),share_3plus=mean(run_length>=3),longest=max(run_length),long_runs_large_cash=sum(run_length>=3 & lump_cash_settlement),long_runs_explicit_interest_catch_up=sum(run_length>=3 & explicit_interest_catch_up),.groups='drop'),'debtor_arrears_run_summary_v3.csv')
# Rewrite the panel with the checked arrears and 1770 journal columns.
write_new_v3(d,'debtor_account_years_v3.csv')
# Refresh the loan-book subtotals in the annual fund series from the final panel.
# complete_sum_v3() is NA when any closing is missing, so these subtotals are either
# complete or absent; known_debtor_subtotal and both opening subtotals omit missing values.
fund<-rd('fund_series_annual_v3.csv')
for(y in unique(d$year)) {
 ix<-which(fund$year==y);z<-d[d$year==y,]
 fund$known_debtor_subtotal[ix]<-sum(z$closing_balance_checked,na.rm=TRUE)
 fund$loan_book_noninstitutional_sum[ix]<-complete_sum_v3(z$closing_balance_checked[!z$institutional_debtor])
 fund$loan_book_institutional_sum[ix]<-complete_sum_v3(z$closing_balance_checked[z$institutional_debtor])
 fund$private_debtor_loans_opening[ix]<-sum(z$opening_balance_checked[!z$institutional_debtor],na.rm=TRUE)
 fund$interest_bearing_loans_opening[ix]<-sum(z$opening_balance_checked[z$interest_bearing %in% TRUE],na.rm=TRUE)
}
fund<-unit_columns_v3(fund,c('known_debtor_subtotal','loan_book_noninstitutional_sum','loan_book_institutional_sum','private_debtor_loans_opening','interest_bearing_loans_opening'))
write_new_v3(fund,'fund_series_annual_v3.csv')

# Concentration uses positive private closing balances, aggregated by debtor.
# 1687 is a near-empty fragment and is excluded. Several accounts of one name in a
# year count as one debtor.
# LIMITATION: aggregation by normalised name merges namesakes and splits spelling
# variants. The round-3 verifier checked six years; only those (top ten hold 32-52% of
# the private book) are independently cleared, and the rebuilt values agree in 2 of
# the 6 after institutional accounts were removed. The other years are qualified.
conc<-d |> filter(year!=1687,!institutional_debtor,closing_balance_checked_rixdollars>0) |> mutate(concentration_name=key_v3(raw_debtor_name)) |> group_by(year,concentration_name) |> summarise(balance=sum(closing_balance_checked_rixdollars),.groups='drop') |> group_by(year) |> summarise(private_debtors=n(),total_rixdollars=sum(balance),mean_rixdollars=mean(balance),median_rixdollars=median(balance),top5_share=sum(head(sort(balance,decreasing=TRUE),5))/sum(balance),top10_share=sum(head(sort(balance,decreasing=TRUE),10))/sum(balance),.groups='drop') |> mutate(total_const_unit=total_rixdollars*2.4,mean_const_unit=mean_rixdollars*2.4,median_const_unit=median_rixdollars*2.4)
write_new_v3(conc,'fund_concentration_v3.csv')
# Real values: the price index (100 = 1770s) in fund_series_real_v3.csv; amounts are
# multiplied by 100 / index of the same year. Years without an index give NA.
price<-rd('fund_series_real_v3.csv') |> select(year,index_point)
# Annual new lending (new_advance > 0) and takeovers (transferred_in > 0) by private
# debtors, nominal and real, and gross new lending as a share of the private book.
# Readable nominal and real amounts are subtotals; missing amounts and names are exported separately.
# FIX 3: unread transfers are listed; nominal and real figures are readable-amount subtotals.
write_new_v3(d |> filter(year!=1687,!institutional_debtor,is.na(transferred_in_rixdollars)) |> select(account_id,year,raw_debtor_name,transferred_in,checked_lines_json),'fund_takeover_unread_amounts_v3.csv')
flows<-d |> filter(year!=1687,!institutional_debtor) |> left_join(price,by='year') |> group_by(year) |>
 summarise(unread_takeover_n=sum(is.na(transferred_in_rixdollars)),unread_takeover_names=paste(raw_debtor_name[is.na(transferred_in_rixdollars)],collapse='; '),new_n=sum(new_advance>0,na.rm=TRUE),takeover_n=sum(transferred_in>0,na.rm=TRUE),new_rixdollars=sum(new_advance_rixdollars,na.rm=TRUE),takeover_rixdollars=sum(transferred_in_rixdollars,na.rm=TRUE),new_real_rixdollars=if(all(is.na(index_point)))NA_real_ else sum(new_advance_rixdollars*100/index_point,na.rm=TRUE),takeover_real_rixdollars=if(all(is.na(index_point)))NA_real_ else sum(transferred_in_rixdollars*100/index_point,na.rm=TRUE),private_book_rixdollars=sum(closing_balance_checked_rixdollars,na.rm=TRUE),.groups='drop') |> mutate(new_lending_share_book=new_rixdollars/private_book_rixdollars,decade=10*floor(year/10))
write_new_v3(flows,'fund_new_lending_by_year_v3.csv')
# Register (Loans.xlsx) counts and values by decade. Takeover shares are taken over
# new advances plus takeovers; 'unclear' entries and carried balances are excluded.
regs<-reg |> mutate(decade=10*floor(year/10)) |> group_by(decade) |> summarise(register_new_n=sum(classification=='new advance'),register_takeover_n=sum(classification=='takeover of an existing debt'),register_unclear_n=sum(classification=='unclear'),register_new_rixdollars=sum(amount_rixdollars[classification=='new advance'],na.rm=TRUE),register_takeover_rixdollars=sum(amount_rixdollars[classification=='takeover of an existing debt'],na.rm=TRUE),.groups='drop') |> mutate(register_takeover_share_n=register_takeover_n/(register_new_n+register_takeover_n),register_takeover_share_value=register_takeover_rixdollars/(register_new_rixdollars+register_takeover_rixdollars))
# Decade table: sums over surviving ledger years (ledger_years counts them; missing
# years are not filled) and the mean of the annual new-lending/book ratios.
# LIMITATION: the 1700s are marked UNRELIABLE (advance parsing not independently
# cleared) and must not be used; other decades cover surviving years only, and their
# real values are conditional on the fitted price path (no price quotes 1796-1814).
dec<-flows |> group_by(decade) |> summarise(ledger_years=n(),unread_takeover_n=sum(unread_takeover_n),unread_takeover_names=paste(unread_takeover_names[nzchar(unread_takeover_names)],collapse='; '),across(c(new_n,takeover_n,new_rixdollars,takeover_rixdollars),sum),across(c(new_real_rixdollars,takeover_real_rixdollars),~if(anyNA(.x))NA_real_ else sum(.x)),new_lending_share_book=mean(new_lending_share_book),.groups='drop') |> left_join(regs,by='decade') |> mutate(new_const_unit=new_rixdollars*2.4,takeover_const_unit=takeover_rixdollars*2.4,quality=ifelse(decade==1700,'UNRELIABLE: advance parsing not independently cleared','Qualified: surviving ledger years only; real values conditional on price path'))
write_new_v3(dec,'fund_new_lending_by_decade_v3.csv')
# Arithmetic audit: account-years whose postings fail their own stated totals, or
# whose debits and credits differ, at 0.01 guilder (counts also at 0.5 guilder). The
# rows are listed for review, not corrected.
fail<-d |> mutate(own_total_failure=coalesce(abs(own_total_debit_residual)>.01,FALSE)|coalesce(abs(own_total_credit_residual)>.01,FALSE),debit_credit_failure=coalesce(abs(debit_credit_difference)>.01,FALSE)) |> filter(own_total_failure|debit_credit_failure) |> select(account_id,year,raw_debtor_name,own_total_failure,debit_credit_failure,own_total_debit_residual,own_total_credit_residual,debit_credit_difference,own_total_evidence,checked_lines_json)
write_new_v3(fail,'ledger_remaining_arithmetic_failures_v3.csv')
failure_counts<-map_dfr(c(.01,.5),function(tol)tibble(tolerance_guilders=tol,own_total_failures=sum(abs(d$own_total_debit_residual)>tol | abs(d$own_total_credit_residual)>tol,na.rm=TRUE),debit_credit_failures=sum(abs(d$debit_credit_difference)>tol,na.rm=TRUE),debit_credit_unassessable=sum(is.na(d$debit_credit_difference))))
write_new_v3(failure_counts,'ledger_arithmetic_failure_counts_v3.csv')
message('Round-three core products complete: ',nrow(jo),' journal openings; ',sum(fail$own_total_failure),' own-total failures; ',sum(fail$debit_credit_failure),' debit-credit failures')
