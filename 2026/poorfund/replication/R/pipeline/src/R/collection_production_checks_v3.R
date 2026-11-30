# Production checks do not read sample identities or expectations.
flat<-function(z)map_dfr(seq_len(nrow(z)),function(i)as_tibble(jsonlite::fromJSON(z$checked_lines_json[i])) |> mutate(account_id=z$account_id[i],year=z$year[i],raw_debtor_name=z$raw_debtor_name[i]))
ap<-flat(rd('debtor_account_years_v3.csv'))
source('src/R/rebuilt_trace_decomposition_v3.R')
checks<-tibble(check=c('Sixteen positive recognised losses','Signed losses include 55.333333 rd exactly once',
 'No explicit year-end capital closing classified as cash','Rijkvoet 1759 cash zero','Serteijn and Persoon advances restored',
 'Every spell and chain represented','Interest allocations do not exceed cash','Charge attribution conserves observed amounts'),
 pass=c(sum(loss$amount_checked_rixdollars>0)==16,abs(sum(lossflows$loss_rd)-(3645.70833333333+55.33333333333))<.001,
 !any(ap$side=='credit' & str_detect(tolower(ap$description_raw),'capit.*om.*slu') & str_detect(tolower(ap$date_raw),'dec|xb') & ap$category!='closing'),
 isTRUE(d$cash[match('kas_doc_0083:1:144',d$account_id)]==0),
 all(c('kas_doc_0090:1:277','kas_doc_0094:1:280') %in% d$account_id[d$advance>0]),
 nrow(lifesp)==n_distinct(d$spell_id) && nrow(lifech)==n_distinct(d$debt_chain_id),
 all(d$interest_reconstructed<=d$cash+.5,na.rm=TRUE),
 all(vapply(split(traceflows,traceflows$scenario),function(x)abs(sum(x$amount_rd[!is.na(x$origin_year)])-sum(d$charge,na.rm=TRUE))<.01,logical(1)))))
wr(checks,'fund_collection_acceptance_checks_v3.csv')

writeLines(c('# Collection and loss: rebuilt results','','Optional verifier comparisons skipped. No sample agreement is claimed.',
 'The conditional stock-flow envelope depends on inferred principal, coverage scaling and gap-charge interpolation; it is not a sharp identified cash-collection interval. Transfers preserve claims and do not establish successor payment. Annual cash/charge ratios measure payment timing, not lifetime collection.',
 'Cash-attribution scenarios retain unresolved endpoints and gaps. Missing principal is not zero. Loss sensitivity bounds are not findings that suspected debts were lost. Selected-spell IRRs and real returns remain conditional on eligibility and the fitted price path.',
 '',md(reconciliation),'',md(annual_measures),'',md(cashtrace),'',md(lossbounds),'',md(irrsum),'',md(facesum),'',md(checks)),file.path(out,'COLLECTION_REPORT.md'))
stopifnot(all(checks$pass))

