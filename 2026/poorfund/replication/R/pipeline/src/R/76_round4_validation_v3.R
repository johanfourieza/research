local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
if(v3_has_verifiers('ledger')) {
local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 76_round4_validation_v3.R -- comparison with the round-4 collection verifier
# =====================================================================================
# Not run on its own: sourced at the end of 77_lifetime_collection_v3.R (pipeline
# stage 11), after all collection products exist; uses the session's objects.
# Compares rebuilt results with the independent round-4 verification, writes the
# recheck files, the build acceptance checks (fund_collection_acceptance_checks_v3
# .csv), the headline comparison and COLLECTION_REPORT.md, and stops if any
# acceptance check fails. 76_finalize_pipeline_manifest_v3.R later appends the
# pipeline status to COLLECTION_REPORT.md.
# Verifier inputs, read only, in output/data/v3/verification/round4_collection/:
# sample60_verdicts.csv, unknown_exit_balance_matches.csv,
# unknown_exit_fuzzy_matches.csv, trace25_classified.csv,
# accrued_interest_stock_by_year.csv, irr_bound_all_cash_origin_spells.csv.
# Frozen snapshot input: output/data/v3/ledger_round4_before_panel_v3.rds, the debtor
# panel as it stood before the round-4 corrections, saved once by
# 76_round4_inspect_v3.R (not in the run order). The pipeline cannot recreate it, so
# it must ship with the release or this script fails.
# Apart from the trace-25 decomposition (below), no output here is computed from a
# verifier file; verifier values appear only as comparison columns.
# LIMITATION: the acceptance checks hard-code expected values taken from the verifier
# (16 positive losses; 3645.708 + 55.333 rd; named account-years), so they guard
# against regression rather than test independently.
#
# Read-only verification inputs; never supplies production classifications.
# Sourced after the collection products have been constructed.
vroot<-'verification/round4_collection/'
# The 60 debtor-years hand-read by the verifier (set.seed(20261124) in its own
# script; 20 per period, half identified and half unidentified years). The charge
# must agree within 0.001 rd and readable interest within 0.025 rd (about one
# post-1744 stuiver, 1/48 rd). Rows the verifier could not split are never 'agree'.
v<-rd(paste0(vroot,'sample60_verdicts.csv'))
cmp<-v |> select(S,account_id,year,expected_charge=my_charge_rd,expected_interest=my_interest_cash_rd,verdict,note) |>
 left_join(d |> select(account_id,actual_charge=charge,actual_interest=interest_reconstructed,cash,allocation_basis),by='account_id') |>
 mutate(charge_agrees=abs(actual_charge-expected_charge)<.001,
 interest_agrees=if_else(is.na(expected_interest),NA,coalesce(abs(actual_interest-expected_interest)<.025,FALSE)),
 status=case_when(is.na(expected_interest)~'Verifier did not identify split',interest_agrees & charge_agrees~'agree',TRUE~'unresolved disagreement'))
wr(cmp,'ledger_round4_sample60_recheck_v3.csv')
# The 61 positive-balance 'unknown' exits of the pre-round-4 panel, with the
# verifier's exact-balance and fuzzy-name successor candidates (47 of 61). For each,
# test whether the rebuilt panel now continues the debt under the same debtor or
# through an accepted chain link; a candidate is never accepted on the verifier's
# word, since an exact balance can belong to an unrelated borrower.
before<-readRDS(file.path(out,'ledger_round4_before_panel_v3.rds'))
u<-rd(paste0(vroot,'unknown_exit_balance_matches.csv')) |> filter(exit_mode=='unknown',closing_rd>.5)
f<-rd(paste0(vroot,'unknown_exit_fuzzy_matches.csv'))
u<-u |> left_join(f |> select(spell_id,nf,fuzzy),by='spell_id') |> mutate(verifier_candidate=matches>0|coalesce(nf>0,FALSE))
dd<-rd('debtor_account_years_v3.csv')
relink<-map_dfr(seq_len(nrow(u)),function(i){
 # This first assignment of z is overwritten on the next line (dead code).
 old<-before |> filter(spell_id==u$spell_id[i],year==u$year[i]);z<-d |> filter(account_id %in% old$account_id)
 z<-dd |> filter(account_id %in% old$account_id)
 same_debtor<-dd |> filter(spell_id %in% z$spell_id,year>u$year[i])
 continuation<-dd |> filter(debt_chain_id %in% z$debt_chain_id,year>u$year[i])
 terminal_successor<-any(events$from_account %in% z$account_id & events$chain_link_accepted %in% TRUE)
 if(!nrow(same_debtor) && !terminal_successor)continuation<-continuation[0,]
 tibble(original_spell_id=u$spell_id[i],year=u$year[i],name=u$name[i],verifier_candidate=u$verifier_candidate[i],
  verifier_exact_matches=u$matches[i],verifier_fuzzy_matches=u$nf[i],
  recovered=nrow(continuation)>0,same_debtor_continuation=nrow(same_debtor)>0 && !any(dd$identity_link_status[dd$spell_id %in% z$spell_id]=='Same debt, identity unresolved'),institutional=any(z$institutional_debtor),
  current_spell=paste(unique(z$spell_id),collapse=';'),continued_to=if(nrow(continuation))max(continuation$year) else NA_real_,
  continuation_evidence=if(nrow(continuation))paste(continuation$account_id[1],continuation$link_basis[1]) else '',
  status=if(nrow(same_debtor) && any(dd$identity_link_status[dd$spell_id %in% z$spell_id]=='Same debt, identity unresolved'))'Rule recovered same debt; identity unresolved' else if(nrow(same_debtor))'Rule recovered same-debtor continuation' else if(nrow(continuation))'Rule recovered debt-chain continuation through successor' else if(any(z$institutional_debtor))'Excluded institutional account' else 'Unresolved: candidate balance/name evidence insufficient',
  original_candidates=paste(coalesce(u$match[i],''),coalesce(u$fuzzy[i],'')))
})
wr(relink,'ledger_round4_47_relink_recheck_v3.csv')
# Posting-level changes between the snapshot and the rebuilt panel: year-end credits
# now read as closings (carry-forwards to the next book, not cash) and debits
# restored as new cash advances. Amounts converted at 3 or 2.4 guilders per rd.
flat<-function(z) map_dfr(seq_len(nrow(z)),function(i)as_tibble(jsonlite::fromJSON(z$checked_lines_json[i])) |> mutate(account_id=z$account_id[i],year=z$year[i],raw_debtor_name=z$raw_debtor_name[i]))
bp<-flat(before);ap<-flat(rd('debtor_account_years_v3.csv'))
changes<-bp |> select(account_id,source_row_id,side,category_before=category,amount_before=amount) |>
 inner_join(ap,by=c('account_id','source_row_id','side')) |> filter(category_before!=category) |>
 mutate(amount_rd=amount/if_else(year<1744,3,2.4),reason=case_when(category=='closing'~'Year-end balance transfer; not cash',category=='new_advance'~'Fresh cash funding; no continuing prior balance',TRUE~'See checked posting evidence'))
wr(changes |> filter(side=='credit',category=='closing'),'ledger_round4_closing_reclassifications_v3.csv')
wr(changes |> filter(side=='debit',category=='new_advance'),'ledger_round4_restored_advances_v3.csv')

# Trace sample is a hand-read classification, not an automated population result.
# FIX 4: hand readings and independent panel-lot decompositions have separate outputs.
# Sample membership is matched through immutable account IDs; no hand amount or class enters rebuilt shares.
trace<-rd(paste0(vroot,'trace25_classified.csv'))
tracecheck<-map_dfr(seq_len(nrow(trace)),function(i){
 ids<-before$account_id[before$spell_id==trace$spell_id[i]];x<-d |> filter(account_id %in% ids)
 ls<-lifesp |> filter(spell_id %in% x$spell_id)
 tibble(original_spell_id=trace$spell_id[i],name=trace$name[i],verifier_class=trace$class[i],verifier_evidence=trace$note[i],
  original_shortfall_rd=trace$identified_shortfall_rd[i],current_spells=paste(ls$spell_id,collapse=';'),
  current_charge_rd=sum(ls$charge_observed_rd),current_cash_interest_lower_rd=sum(ls$cash_interest_lower_rd),
  current_cash_interest_upper_rd=safe_sum(ls$cash_interest_upper_rd),
  evidence_status='Hand-read verifier mechanism retained; automatic cash attribution not assumed from transfer alone')
})
wr(tracecheck,'ledger_round4_trace25_recheck_v3.csv')
trace_summary<-tracecheck |> group_by(verifier_class) |> summarise(spells=n(),shortfall_rd=sum(original_shortfall_rd),.groups='drop') |> mutate(share=shortfall_rd/sum(shortfall_rd),basis='Independent verifier hand-read sample, not a population decomposition')
wr(trace_summary,'fund_shortfall_trace25_hand_reading_v3.csv')
# FIX 4: select sample membership only; outcomes and amounts come from rebuilt charge lots.
source('src/R/rebuilt_trace_decomposition_v3.R')
# Accrued/overdue stock shares in five benchmark years against the verifier's.
vstock<-rd(paste0(vroot,'accrued_interest_stock_by_year.csv'))
stockcmp<-stock |> filter(year %in% c(1750,1775,1795,1810,1825)) |> left_join(vstock |> select(year,verifier_accrued=accrued_share,verifier_overdue=overdue_share),by='year') |>
 mutate(accrued_difference=accrued_share-verifier_accrued,overdue_difference=overdue_share-verifier_overdue)
wr(stockcmp,'ledger_round4_stock_recheck_v3.csv')
# Face-value IRRs against the verifier's bound for all cash-origin spells
# (agreement within 0.0001).
virr<-rd(paste0(vroot,'irr_bound_all_cash_origin_spells.csv'))
irrcmp<-virr |> left_join(face |> select(spell_id,current_nominal_irr=nominal_irr),by='spell_id') |>
 mutate(difference=current_nominal_irr-irr,agreement=coalesce(abs(difference)<.0001,FALSE))
wr(irrcmp,'ledger_round4_face_irr_recheck_v3.csv')
# Regression summary across all verification rounds; round-4 rows are replaced.
oldsummary<-rd('ledger_all_rounds_regression_summary_v3.csv') |> filter(!str_detect(sample,'^round4'))
wr(bind_rows(oldsummary,tibble(sample=c('round4 sample60 charges','round4 readable interest (0.025 rd tolerance)','round4 face-value IRR'),
 rows=c(nrow(cmp),sum(!is.na(cmp$expected_interest)),nrow(irrcmp)),
 agree=c(sum(cmp$charge_agrees,na.rm=TRUE),sum(cmp$interest_agrees,na.rm=TRUE),sum(irrcmp$agreement,na.rm=TRUE)))),
 'ledger_all_rounds_regression_summary_v3.csv')

# Headline comparison table for COLLECTION_REPORT.md: verifier figure (typed in as
# text) against the rebuilt figure (computed). Period vectors are in sort order
# 1719-1749, 1750-1794, 1795-1825.
headline<-bind_rows(
 tibble(metric='Lifetime collection envelope, fund',verifier='97-99%; lower 96.6%',rebuilt=paste(round(100*reconciliation$conditional_cash_lower[reconciliation$period=='1719-1825'],2),round(100*reconciliation$conditional_eventual_upper[reconciliation$period=='1719-1825'],2),sep=' to '),explanation='Conditional stock-flow envelope; unmatched endpoints and institutional exclusions revised; upper includes live claims, not cash.'),
 tibble(metric='Annual shortfall share',verifier='26 / 25 / 16%',rebuilt=paste(round(100*annual_measures$shortfall_share,2),collapse=' / '),explanation='Prior-year due; initial partial charges excluded; changed links affect eligibility.'),
 tibble(metric='Charge t versus receipts t+1',verifier='87 / 91 / 95%',rebuilt=paste(round(100*annual_measures$aligned_ratio,2),collapse=' / '),explanation='Consecutive originally identified years; annual timing ratio, not lifetime collection.'),
 tibble(metric='Episode returns / within one year',verifier='89/74/84%; 64/60/73%',rebuilt=paste(paste(round(100*episode_rates$return_share,1),collapse='/'),paste(round(100*episode_rates$within_one_share,1),collapse='/'),sep='; '),explanation='Returns to paying annual due; not proof all arrears cured.'),
 tibble(metric='Recognised signed net losses, all years',verifier='3645.7083 rd before Debits; sixteen positives expected',rebuilt=paste(round(sum(lossflows$loss_rd),4),'rd;',sum(loss$amount_checked_rixdollars>0),'positive entries'),explanation='Adds 55.333333 rd once; retains dated recoveries.'),
 tibble(metric='Loss upper bounds A / B, book-year',verifier='0.09% / 0.17%',rebuilt=paste(round(100*lossbounds$loss_per_book_year[lossbounds$period=='1719-1825' & lossbounds$bound!='recognised'],3),collapse=' / '),explanation='Recomputed endpoint screen after relinking; not fitted to verifier totals.'),
 tibble(metric='Loss upper bounds A / B, advances',verifier='1.6% / 2.9%',rebuilt=paste(round(100*lossbounds$loss_per_advance[lossbounds$period=='1719-1825' & lossbounds$bound!='recognised'],2),collapse=' / '),explanation='Observed advances denominator; missing years remain unobserved.'),
 tibble(metric='Overdue at exit, takeover / cash',verifier='0.40 / 0.60 years',rebuilt=paste(round(overdue_exit$mean_years_overdue[match(c('taken over','repaid in cash'),overdue_exit$mode)],3),collapse=' / '),explanation='Last pre-exit observed year with stable principal estimate; revised spells.'),
 tibble(metric='Cash-repaid nominal IRR medians',verifier='5.9 / 5.7 / 6.2%; n=102',rebuilt=paste(paste(round(100*irrsum$nominal_median[irrsum$entry_period!='before 1719'],2),collapse=' / '),'; n=',sum(irrs$eligible)),explanation='Annual cash grid; stricter balanced complete cash-origin sample.'),
 tibble(metric='Real IRRs',verifier='Not independently verified',rebuilt=paste(round(100*irrsum$real_median[irrsum$entry_period!='before 1719'],2),collapse=' / '),explanation='Conditional on fitted v2_nominal_basic9_1795_offsets price path; annual timing and sample selection.'),
 tibble(metric='Initially missed interest, selected 25',verifier='50 / 26 / 12 / 10 / 2%',rebuilt='Independent lower/upper charge-lot decomposition in fund_shortfall_trace25_decomposition_v3.csv',explanation='Verifier percentages are hand readings. Rebuilt amounts use observed charge lots for these same accounts; denominators and unresolved/censored categories differ and are not forced to agree.'),
 tibble(metric='Additional face-value nominal IRR medians',verifier='5.8 / 6.1 / 5.9%; n=95',rebuilt=paste(round(100*facesum$nominal_median[!facesum$qualified_cash & facesum$entry_period!='before 1719'],2),collapse=' / '),explanation='Face-value terminal claims and takeovers; not realised cash returns.'),
 tibble(metric='1770s new lending',verifier='61366.8 rd; 9.8% per year',rebuilt=paste(round(lending$new_rixdollars[lending$decade==1770],2),'rd;',round(100*lending$new_lending_share_book[lending$decade==1770],2),'%'),explanation='Restored cash origins and revised private-book denominator.'),
 tibble(metric='Verifier 47 candidate continuations',verifier='47 of 61',rebuilt=paste(sum(relink$recovered & relink$verifier_candidate),'recovered;',sum(relink$institutional & relink$verifier_candidate & !relink$recovered),'institutional;',sum(relink$verifier_candidate & !relink$recovered & !relink$institutional),'unresolved'),explanation='Exact balance candidates can be unrelated borrowers; only compatible name and balance links accepted.'),
 stockcmp |> transmute(metric=paste('Accrued / overdue',year),verifier=paste(round(100*verifier_accrued,2),round(100*verifier_overdue,2),sep=' / '),rebuilt=paste(round(100*accrued_share,2),round(100*overdue_share,2),sep=' / '),explanation='Percent of covered book; whole-book extrapolation reported separately.'))
wr(headline,'ledger_round4_headline_comparison_v3.csv')
# Acceptance checks; all must pass or the stopifnot() at the end halts stage 11.
#  - Exactly 16 positive recognised losses; signed total = the verifier's 3645.70833
#    rd plus Debits' 55.33333 rd written off through the interest account in 1758
#    (kas_doc_0082:1:115, 'aan intresten'), within 0.001 rd.
#  - No December credit worded like "p:r 't capitaal omme te sluijten" (by capital,
#    to close [the account]) is classed as anything but a closing: it is the year-end
#    carry-forward to the next year's book, not cash. Regex 'capit.*om.*slu' on the
#    description; 'dec' or 'xb' (Xber, December) in the date.
#  - Rijkvoet 1759 (kas_doc_0083:1:144) has zero cash: its 459.6 rd credit is that
#    carry-forward and the account continues in 1763-64 (authors' and verifier's
#    reading of the source).
#  - Serteijn 1772 (kas_doc_0090:1:277, 'p:mo Jannuarij aan cassa', 1 January, to
#    cash, 4,000 g) and Persoon 1776 (kas_doc_0094:1:280, '6 Maart aan cassa',
#    2,400 g) are new cash advances, not carried openings (authors' and verifier's
#    reading).
#  - All 60 sample years are present; every spell and chain has a lifetime row;
#    reconstructed interest never exceeds cash by more than 0.5 rd; FIFO tracing
#    conserves the observed charges within 0.01 rd in both scenarios.
checks<-tibble(check=c('Sixteen positive recognised losses','Signed losses include 55.333333 rd exactly once',
 'No explicit year-end capital closing classified as cash','Rijkvoet 1759 cash zero','Serteijn and Persoon advances restored',
 'All 60 verifier years present','Every spell and chain represented','Interest allocations do not exceed cash','Charge attribution conserves observed amounts'),
 pass=c(sum(loss$amount_checked_rixdollars>0)==16,abs(sum(lossflows$loss_rd)-(3645.70833333333+55.33333333333))<.001,
 !any(ap$side=='credit' & str_detect(tolower(ap$description_raw),'capit.*om.*slu') & str_detect(tolower(ap$date_raw),'dec|xb') & ap$category!='closing'),
 isTRUE(d$cash[match('kas_doc_0083:1:144',d$account_id)]==0),
 all(c('kas_doc_0090:1:277','kas_doc_0094:1:280') %in% d$account_id[d$advance>0]),
 nrow(cmp)==60 && all(!is.na(cmp$actual_charge)),nrow(lifesp)==n_distinct(d$spell_id) && nrow(lifech)==n_distinct(d$debt_chain_id),
 all(d$interest_reconstructed<=d$cash+.5,na.rm=TRUE),
 all(vapply(split(traceflows,traceflows$scenario),function(x)abs(sum(x$amount_rd[!is.na(x$origin_year)])-sum(d$charge,na.rm=TRUE))<.01,logical(1)))))
wr(checks,'fund_collection_acceptance_checks_v3.csv')
# COLLECTION_REPORT.md. The safe / qualified / not-to-be-used statements are part
# of the result and must travel with any number taken from it.
report<-c('# Collection and loss: rebuilt ledger results','',
 'Lifetime collection is the headline estimand. The old 78-84% identified-year cash/charge ratio is an annual timing measure and must not be cited as collection. Every private spell and strict debt chain now has a lifetime audit, including unresolved histories. Cash, transfers at face value, write-offs, terminal balances and ledger gaps are separate.',
 paste('The conditional fund stock-flow envelope is',paste(round(100*reconciliation$conditional_cash_lower[reconciliation$period=='1719-1825'],2),round(100*reconciliation$conditional_eventual_upper[reconciliation$period=='1719-1825'],2),sep=' to '),'%. This is not a sharp identified cash-collection interval: its upper endpoint credits surviving claims and its lower endpoint depends on inferred principal, coverage scaling and gap-charge interpolation.'),
 paste('Recognised signed losses are',round(sum(lossflows$loss_rd),2),'rd in',sum(loss$amount_checked_rixdollars>0),'positive entries, net of recoveries. The added Debits interest is 55.333333 rd.'),
 paste(sum(cmp$interest_agrees,na.rm=TRUE),'of',sum(!is.na(cmp$expected_interest)),'readable sample interest amounts agree; all unresolved rows are retained in ledger_round4_sample60_recheck_v3.csv.'),'',
 'All amounts are ledger guilders / 3 before 1744 and / 2.4 thereafter. Transcribed amounts remain unchanged. The table below compares rebuilt outputs with the independent verifier; differences are not marked as passes.','',
 md(headline),'',
 'Safe to use: recognised loss entries and their raw evidence; corrected carry-forward versus cash classifications; annual shortfall/return-to-paying measures with their stated denominators. No enforcement vocabulary in these summary ledgers does not establish that enforcement never occurred. Mulder and Wigt recoveries involved court preference judgments.','',
 'Qualified: the lifetime stock-flow envelope; stable 6% principal estimates; annual settlement allocations; the selected cash IRR sample; face-value takeover returns; and real IRRs, which depend on the fitted price path. Missing-ledger charge interpolation is a sensitivity assumption, never an observed posting. A transfer is a surviving claim, not demonstrated payment by its successor.','',
 'Not to be used: 78-84% as a collection rate; treating unidentified cash as unpaid interest; interpreting returns to paying as complete cure; treating all 47 candidate balance matches as proven identity; treating a terminal claim or imputed gap flow as observed cash. Sharp fund-wide lifetime cash attribution and a complete successor-payment decomposition remain qualified where links or principal cannot be read.','',
 'Lifetime audits and conditional stock-flow reconciliation:','',md(reconciliation),'',md(lifeperiod),'',
 'Observed-charge cash tracing through matched successors (conditional FIFO attribution):','',md(cashtrace),'',
 'fund_interest_lifetime_attribution_v3.csv retains every charge lot and its cash payer, year and outcome. Lower/upper scenarios vary unread cash allocation and inherited interest reserves. They do not impute gap cash; those lots remain unresolved. Interest-first allocations on mixed transfers and dated-charge principal inferences are assumptions, so these are scenario bounds rather than sharp nonparametric bounds. The stock-flow envelope additionally interpolates missing-year charges and scales accrued stocks; it is a different estimand.','',
 'Annual payment measures (not collection rates):','',md(annual_measures),'',md(episode_rates),'',
 'Accrued and overdue stock benchmarks:','',md(stockcmp |> select(year,book_rd,coverage,accrued_share,overdue_share)),'',
 'Recognised and suspected-loss bounds:','',md(lossbounds),'',
 'The suspected cases and their screen evidence are in fund_suspected_losses_v3.csv. Bound A adds endpoints with at least two overdue years or poverty wording; B also adds stopped-interest endpoints. As in the verifier screen, possible later balance matches are excluded from these scenarios, but they remain unproven identity links. Unknown principal is not set to zero. These are sensitivity scenarios, not findings that the debts were lost.','',
 'Takeover versus arrears:','',md(overdue_exit),'',
 'Nominal and real returns:','',md(irrsum),'',md(facesum),'',
 'Independent hand-read decomposition of the 25 largest original shortfalls:','',md(trace_summary),'',
 'Rebuilt outcomes of overdue charges and gap-censored charges (including current charges in the last year before a gap):','',md(initial_shortfalls),'',
 'Note: paid within same debt; payer identity unresolved records observed cash settling an overdue charge on a financially continuous debt whose personal identity changes are unresolved. The 10 rd Marais lot is collected cash, but cannot be assigned to the original debtor or a proven successor. It is separate from gap censoring and from unpaid unresolved principal splits.','',
 'These 50/26/12/10/2-type shares describe the selected verifier sample, not a newly identified population decomposition. The row-by-row trace file retains the evidence and rebuilt lifetime amounts; successor transfer alone does not prove later payment.','',
 'Build acceptance checks:','',md(checks),'',
 'Reproduction: Rscript src/R/76_run_ledger_pipeline_v3.R. PIPELINE_MANIFEST_v3.csv records script order, observed input/output paths and output MD5 hashes. Verification folders and probate/linkage products are read-only and excluded from the build.')
writeLines(enc2utf8(report),file.path(out,'COLLECTION_REPORT.md'),useBytes=TRUE)
print(checks);print(headline,width=180)
stopifnot(all(checks$pass))
} else source('src/R/collection_production_checks_v3.R')
