# The verifier supplies sample identities only, never rebuilt classes or amounts.
selected_ids<-if(exists('before',inherits=FALSE)&&exists('trace',inherits=FALSE))before$account_id[before$spell_id %in% trace$spell_id] else character()
trace_lots<-traceflows |> filter(!is.na(origin_year),origin_year>=1719,
 outcome=='unresolved at ledger gap' | (str_detect(outcome,'^cash') & year>origin_year+1) |
 (!str_detect(outcome,'^cash') & year>=origin_year+1)) |>
 mutate(mechanism=case_when(payer_identity_unresolved~'paid within same debt; payer identity unresolved',
 outcome=='unresolved at ledger gap' & year==origin_year~'gap censored: charged in last year before gap',
 outcome=='unresolved at ledger gap'~'gap censored: already overdue at gap',
 outcome=='cash paid by successor'~'paid by successor',outcome=='cash in final settlement'~'final cash settlement',
 str_detect(outcome,'^cash')~'paid later by same debtor',str_detect(outcome,'write-off')~'written off or write-off endpoint',
 outcome=='still owing at end of data'~'still owing at end of data',TRUE~'unresolved successor or principal split'))
summarise_trace<-function(z,scope) z |> group_by(scenario,mechanism) |>
 summarise(accounts=n_distinct(origin_account),shortfall_rd=sum(amount_rd),.groups='drop') |>
 group_by(scenario) |> mutate(share=shortfall_rd/sum(shortfall_rd),scope=scope,
 basis='Rebuilt panel charge lots; conditional lower/upper attribution; gaps censored') |> ungroup()
if(length(selected_ids))wr(summarise_trace(filter(trace_lots,origin_account %in% selected_ids),'same 25 original sampled spells'),'fund_shortfall_trace25_decomposition_v3.csv')
wr(summarise_trace(trace_lots,'all private accounts, origins 1719-1825'),'fund_shortfall_all_accounts_decomposition_v3.csv')
if(length(selected_ids))wr(trace_lots |> filter(origin_account %in% selected_ids),'fund_shortfall_trace25_lots_v3.csv')
