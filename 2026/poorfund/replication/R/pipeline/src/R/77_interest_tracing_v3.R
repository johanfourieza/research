local({
 a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
 p<-if(length(a))dirname(normalizePath(sub('^--file=','',a[1]),winslash='/',mustWork=FALSE)) else getwd()
 candidates<-c(file.path(Sys.getenv('CHURCH_CREDIT_ROOT'),'src/R/config_v3.R'),file.path(p,'config_v3.R'),file.path(p,'src/R/config_v3.R'),file.path(getwd(),'src/R/config_v3.R'))
 hit<-candidates[file.exists(candidates)];if(!length(hit))stop('Cannot find config_v3.R; set CHURCH_CREDIT_ROOT.')
 source(hit[1],local=.GlobalEnv)
})
# =====================================================================================
# 77_interest_tracing_v3.R -- FIFO tracing of observed interest charges
# =====================================================================================
# Not run on its own: sourced by 77_lifetime_collection_v3.R (pipeline stage 11);
# uses d, s, loss, lifesp, period, rd and wr from the session.
# Inputs: output/data/v3/debtor_transfers_v3.csv, debtor_takeover_events_v3.csv.
# Outputs: fund_interest_successor_edges_v3.csv, fund_interest_lifetime_attribution_v3
# .csv (every lot), fund_interest_lifetime_attribution_by_period_v3.csv,
# fund_lifetime_cash_trace_bounds_v3.csv, fund_initial_shortfall_outcomes_v3.csv and
# fund_lifetime_{spell,chain}_outcomes_v3.csv.
# Method. Each year's observed charge becomes a lot in its spell's queue. Cash
# identified as interest (lower or upper allocation from 77_lifetime_collection_v3.R)
# pays the oldest lots first (first in, first out). At an explicit transfer or a
# widow/heir succession, part of the queue moves to the successor spell in proportion
# to the transferred claim; at a ledger gap the queue is closed as unresolved;
# booked write-offs consume lots; lots left at the end are 'still owing' (1825) or
# unresolved. Charges in missing ledger years are not invented.
# LIMITATION: FIFO order and interest-first allocation at transfers are assumptions;
# lower/upper are attribution scenarios, not sharp lifetime bounds, and a transfer
# does not prove that the successor paid.
#
# Annual FIFO attribution of OBSERVED interest charges through matched transfers.
# Bounds concern unread cash allocation; missing-year charges are not invented.
# Transferred lots retain their origin debtor/year; cash and allocated write-offs consume them; gaps close them unresolved.
# Successor edges: explicit transfers out with a matched receiving account, and
# recorded takeovers by widow, heirs or estate (claim = the predecessor's closing
# balance), restricted to pairs of different spells within the private panel.
tr<-rd('debtor_transfers_v3.csv') |> filter(category=='transfer_out',!is.na(matched_account_id))
events<-rd('debtor_takeover_events_v3.csv')
edges<-tr |> transmute(from=account_id,to=matched_account_id,claim_rd=amount_checked_rixdollars,
 evidence=paste(source_row_id,pair_basis),edge_type='explicit transfer') |> filter(from %in% d$account_id,to %in% d$account_id)
wid<-events |> filter(type=='taken over by widow, heirs or estate',from_account %in% d$account_id,to_account %in% d$account_id) |>
 transmute(from=from_account,to=to_account,claim_rd=d$book[match(from_account,d$account_id)],evidence,edge_type='succession')
edges<-bind_rows(edges,wid) |> distinct(from,to,.keep_all=TRUE) |>
 filter(from!=to,d$spell_id[match(from,d$account_id)]!=d$spell_id[match(to,d$account_id)])
wr(edges,'fund_interest_successor_edges_v3.csv')
# run_trace(scenario). 'lower': cash interest = interest_cash_lower, and an unknown
# opening stock is reserved as inherited interest (if P is unknown the whole opening
# is reserved). 'upper': interest_cash_upper; unreadable cash pays every queued lot;
# inferred positive opening interest is reserved in either scenario; only the unknown-principal fallback is lower-only. Returns lot/outcome amounts in rd.
# Queues are held per spell in an environment; lots under 1e-8 rd are dropped.
run_trace<-function(scenario) {
 queues<-new.env(parent=emptyenv());records<-list();seen<-character()
 blank<-tibble(origin_account=character(),origin_spell=character(),origin_year=double(),amount=double())
 getq<-function(sp)if(exists(sp,envir=queues,inherits=FALSE))get(sp,envir=queues) else blank
 putq<-function(sp,q)assign(sp,q[q$amount>1e-8,],envir=queues)
 record<-function(q,amount,outcome,receiver,year,evidence) {
  if(!nrow(q)||amount<=1e-8)return(invisible(NULL))
  remaining<-amount
  for(j in seq_len(nrow(q))) {
   take<-min(remaining,q$amount[j]);if(take<=1e-8)next
   records[[length(records)+1]]<<-tibble(origin_account=q$origin_account[j],origin_spell=q$origin_spell[j],origin_year=q$origin_year[j],amount_rd=take,outcome,receiving_spell=receiver,year,evidence,scenario)
   remaining<-remaining-take;if(remaining<=1e-8)break
  }
 }
 consume<-function(q,amt){if(!nrow(q)||amt<=0)return(q);used<-pmin(q$amount,pmax(0,amt-c(0,head(cumsum(q$amount),-1))));q$amount<-q$amount-used;q[q$amount>1e-8,]}
 # Within a year, order sender before receiver where explicit edges require it.
 for(y in sort(unique(d$year))) {
  todo<-which(d$year==y)
  while(length(todo)) {
   blocked<-edges$to[edges$from %in% d$account_id[todo]]
   ready<-todo[!d$account_id[todo] %in% blocked];if(!length(ready))ready<-head(todo,1)
   i<-ready[1];todo<-setdiff(todo,i);z<-d[i,];spid<-z$spell_id;q<-getq(spid)
   if(!spid %in% seen) {
    # An unknown initial stock can contain inherited interest. Reserve it in
    # lower attribution; upper attribution credits current observed charges.
    pp<-coalesce(z$P,z$Pnext)
    initial<-if(isTRUE(z$opening_balance_checked_rixdollars==0))0 else if(is.finite(pp) && is.finite(z$opening_balance_checked_rixdollars))pmax(0,z$opening_balance_checked_rixdollars-pp) else if(scenario=='lower')coalesce(z$opening_balance_checked_rixdollars,0) else 0
    if(initial>0 && !nrow(q))q<-bind_rows(q,tibble(origin_account=NA_character_,origin_spell=spid,origin_year=NA_real_,amount=initial))
    seen<-c(seen,spid)
   }
   # Unknown payments inside a ledger gap cannot be called observed cash.
   if(!is.na(z$prev_year) && z$year>z$prev_year+1 && nrow(q)) {
    record(q,sum(q$amount),'unresolved at ledger gap',spid,z$prev_year,'Unobserved years interrupt cash attribution')
    q<-blank
   }
   if(is.finite(z$charge) && z$charge>0)q<-bind_rows(q,tibble(origin_account=z$account_id,origin_spell=spid,origin_year=z$year,amount=z$charge))
   cashint<-if(scenario=='lower')z$interest_cash_lower else z$interest_cash_upper
   if(!is.finite(cashint))cashint<-if(scenario=='upper')sum(q$amount) else 0
   # Complete cash identity certifies total interest even where annual splits
   # are unreadable. The final residual is attributed to settlement, not earlier.
   cert<-lifesp$exact_cash_identity[match(spid,lifesp$spell_id)]
   if(isTRUE(cert) && z$year==z$last_year)cashint<-sum(q$amount)
   if(cashint>0 && nrow(q)) {
    for(j in seq_len(nrow(q))) {
     take<-min(q$amount[j],cashint);if(take<=1e-8)next
     mode<-if(q$origin_spell[j]!=spid)'cash paid by successor' else if(z$year==z$last_year && isTRUE(z$book==0))'cash in final settlement' else if(!is.na(q$origin_year[j]) && z$year>q$origin_year[j]+1)'cash paid later' else 'cash by next annual due'
     record(q[j,],take,mode,spid,z$year,z$allocation_basis)
     q$amount[j]<-q$amount[j]-take;cashint<-cashint-take
    }
    q<-q[q$amount>1e-8,]
   }
   # Named debtor-side write-offs only. Fund-side losses lacking a debtor link
   # remain in the fund loss reconciliation, never arbitrarily assigned here.
   wl<-sum(loss$amount_checked_rixdollars[!is.na(loss$account_id) & loss$account_id==z$account_id],na.rm=TRUE)
   if(wl>0 && nrow(q)){amt<-min(wl,sum(q$amount));record(q,amt,'recognised claim write-off; interest-first upper allocation',spid,y,'Named debtor-side posting');q<-consume(q,amt)}
   ee<-edges |> filter(from==z$account_id)
   if(nrow(ee) && nrow(q)) {
    # Interest-first at transfer gives a documented conditional attribution.
    # For split transfers, allocate proportionally to transferred claim values.
    transfer<-sum(ee$claim_rd,na.rm=TRUE)
    denominator<-if(all(ee$edge_type=='succession'))transfer else max(transfer,coalesce(z$transferred_out_rixdollars,0))+pmax(0,coalesce(z$book,0))
    amount<-min(sum(q$amount)*transfer/denominator,transfer)
    if(amount>0) {
     moved<-q;moved$amount<-pmin(q$amount,pmax(0,amount-c(0,head(cumsum(q$amount),-1))))
     for(j in seq_len(nrow(ee))) {
      recv<-d$spell_id[match(ee$to[j],d$account_id)];part<-moved;part$amount<-part$amount*ee$claim_rd[j]/transfer
      if(recv!=spid)putq(recv,bind_rows(getq(recv),part))
     }
     q<-consume(q,amount)
    }
   }
   putq(spid,q)
  }
 }
 # Lots still queued after the last year are classified by how the spell ended.
 for(spid in ls(queues)) {
  q<-getq(spid);if(!nrow(q))next
  z<-d |> filter(spell_id==spid) |> slice_max(year,n=1,with_ties=FALSE)
  mode<-s$exit_mode[match(spid,s$spell_id)]
  outcome<-if(z$year==1825)'still owing at end of data' else if(str_detect(mode,'taken over'))'unmatched successor; cash outcome unknown' else if(mode=='written off')'write-off endpoint; amount attribution unresolved' else 'unresolved endpoint or principal split'
  record(q,sum(q$amount),outcome,spid,z$year,'Remaining observed-charge lots; not treated as cash')
 }
 bind_rows(records)
}
# Both scenarios. Shares are by the period of the charge's origin year (1719 on);
# inherited lots without an origin year are excluded from the shares.
traceflows<-bind_rows(run_trace('lower'),run_trace('upper'))
# A continuous financial spell need not establish one person's identity. Keep
# cash amounts and debt attribution intact while identifying payments crossing
# an unresolved junior/senior heading transition.
traceflows<-traceflows |> mutate(
 origin_identity_segment=d$identity_segment_id[match(origin_account,d$account_id)],
 receiving_identity_segment=d$identity_segment_id[match(paste(receiving_spell,year),paste(d$spell_id,d$year))],
 payer_identity_unresolved=coalesce(str_detect(outcome,'^cash') & origin_spell==receiving_spell & origin_identity_segment!=receiving_identity_segment,FALSE))
wr(traceflows,'fund_interest_lifetime_attribution_v3.csv')
attribution<-traceflows |> filter(!is.na(origin_year),origin_year>=1719) |> mutate(period=period(origin_year)) |>
 group_by(scenario,period,outcome) |> summarise(interest_rd=sum(amount_rd),.groups='drop') |>
 group_by(scenario,period) |> mutate(total_attributed_charge_rd=sum(interest_rd),share=interest_rd/total_attributed_charge_rd) |> ungroup()
wr(attribution,'fund_interest_lifetime_attribution_by_period_v3.csv')
cashtrace<-attribution |> group_by(scenario,period) |> summarise(charge_rd=sum(interest_rd),cash_collected_rd=sum(interest_rd[str_detect(outcome,'^cash')]),
 observed_cash_attribution_share=cash_collected_rd/charge_rd,
 unresolved_or_still_claimed_rd=sum(interest_rd[!str_detect(outcome,'^cash|write-off|recognised claim write-off')]),
 possible_eventual_share_excluding_allocated_claim_writeoffs=(cash_collected_rd+unresolved_or_still_claimed_rd)/charge_rd,
 .groups='drop') |> mutate(qualification='Observed cash attribution scenarios, not sharp lifetime bounds. Unresolved gaps/claims could pay; claim write-offs are not necessarily interest losses.')
wr(cashtrace,'fund_lifetime_cash_trace_bounds_v3.csv')
# Initial shortfalls: lots not paid by the next annual due (cash more than a year
# after the charge, or a non-cash outcome a year or more later), by how they ended.
# FIX 6: a gap closes lots as censored even when the last observed charge is current.
# Their own category prevents treating an unobserved payment interval as payment or default.
initial_shortfalls<-traceflows |> filter(!is.na(origin_year),origin_year>=1719,
 outcome=='unresolved at ledger gap' | (str_detect(outcome,'^cash') & year>origin_year+1)|(!str_detect(outcome,'^cash') & year>=origin_year+1)) |>
 mutate(period=period(origin_year),mechanism=case_when(
  payer_identity_unresolved~'paid within same debt; payer identity unresolved',
  outcome=='unresolved at ledger gap' & year==origin_year~'gap censored: charged in last year before gap',
  outcome=='unresolved at ledger gap'~'gap censored: already overdue at gap',outcome=='cash paid by successor'~'paid by successor',outcome=='cash in final settlement'~'final cash settlement',
  str_detect(outcome,'^cash')~'paid later by same debtor',str_detect(outcome,'write-off')~'written off or write-off endpoint',
  outcome=='still owing at end of data'~'still owing at end of data',TRUE~'unresolved successor or principal split')) |>
 group_by(scenario,period,mechanism) |> summarise(interest_rd=sum(amount_rd),.groups='drop') |>
 group_by(scenario,period) |> mutate(total_initial_shortfall_rd=sum(interest_rd),share=interest_rd/total_initial_shortfall_rd) |> ungroup()
wr(initial_shortfalls,'fund_initial_shortfall_outcomes_v3.csv')
# Outcomes per origin spell and per origin debt chain.
for(key in c('spell','chain')) {
 z<-traceflows |> filter(!is.na(origin_account)) |>
  mutate(origin_id=if(key=='spell')origin_spell else d$debt_chain_id[match(origin_account,d$account_id)]) |>
  group_by(origin_id,scenario,outcome) |> summarise(interest_rd=sum(amount_rd),.groups='drop')
 wr(z,paste0('fund_lifetime_',key,'_outcomes_v3.csv'))
}
