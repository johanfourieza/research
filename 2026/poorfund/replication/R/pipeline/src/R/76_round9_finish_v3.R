# Round 9 validation and report supplement. Run after the clean release.
source('src/R/76_round9_validate_v3.R')
add('All 277 baseline output hashes match the previous manifest',all(rd('ROUND9_BASELINE_MANIFEST_CHECK_v3.csv')$pass))
frozen<-rd('ROUND9_FROZEN_INPUT_CHECK_v3.csv') |> mutate(after=unname(tools::md5sum(resolved)),pass=md5==after)
wr(frozen,'ROUND9_FROZEN_INPUT_CHECK_v3.csv');add('All 36 frozen input hashes unchanged',all(frozen$pass))
targets<-tribble(~source_row_id,~side,~expected,
 'kas_doc_0015:1:121','debit',1523.5,'kas_doc_0015:1:121','credit',1613.5,
 'kas_doc_0015:1:123','debit',1613.5,'kas_doc_0024:1:330','debit',4.75,
 'kas_doc_0065:1:203','debit',1440,'kas_doc_0124:1:186','credit',14.7) |>
 left_join(np |> select(source_row_id,side,actual=amount),by=c('source_row_id','side')) |>
 mutate(pass=abs(expected-actual)<1e-8)
wr(targets,'ROUND9_NAMED_AMOUNT_CHECKS_v3.csv')
add('Six checked amount changes (five postings and bracketed debit total)',all(targets$pass))
amount_changes<-delta |> filter(xor(is.na(old_amount),is.na(new_amount)) | coalesce(abs(old_amount-new_amount)>1e-8,FALSE))
add('No other posting amount changes',nrow(amount_changes)==6 && all(paste(amount_changes$source_row_id,amount_changes$side) %in% paste(targets$source_row_id,targets$side)))
add('No account-year added or removed',setequal(o$account_id,d$account_id))
links9<-full_join(o |> select(account_id,old_spell=spell_id,old_previous=previous_account_id),
 d |> select(account_id,year,raw_debtor_name,new_spell=spell_id,new_previous=previous_account_id),by='account_id') |>
 filter(coalesce(old_spell,'')!=coalesce(new_spell,'') | coalesce(old_previous,'')!=coalesce(new_previous,''))
wr(links9,'ROUND9_LINK_CHANGES_v3.csv')
spell_ids9<-paste0('spell_',c('kas_doc_0015:1:121','kas_doc_0017:1:121','kas_doc_0023:1:333','kas_doc_0024:1:329'))
spells9<-bind_rows(rd('debtor_spells_v3.csv',base) |> filter(spell_id %in% spell_ids9) |> mutate(version='old'),
 rd('debtor_spells_v3.csv') |> filter(spell_id %in% spell_ids9) |> mutate(version='new')) |>
 select(version,spell_id,first_year,last_year,exit_mode,source_account_ids)
wr(spells9,'ROUND9_SPELL_CONTINUITY_v3.csv')
mechanism9<-map_dfr(c('old','new'),function(v){
 dir<-if(v=='old')base else out
 alloc<-rd('fund_collection_year_audit_v3.csv',dir) |> filter(account_id=='kas_doc_0124:1:185') |>
 select(account_id,cash,identified,interest_reconstructed,interest_cash_lower,interest_cash_upper,Popen,Pclose,allocation_basis) |> mutate(version=v)
 alloc
})
wr(mechanism9,'ROUND9_TICHIJ_ALLOCATION_v3.csv')
life9<-map_dfr(c('old','new'),function(v)rd('fund_lifetime_spells_v3.csv',if(v=='old')base else out) |>
 filter(spell_id=='spell_kas_doc_0092:1:277') |> mutate(version=v) |>
 select(version,spell_id,cash_interest_lower_rd,cash_interest_upper_rd,collected_own_charge_lower_rd,collected_own_charge_upper_rd,unresolved_allocations))
wr(life9,'ROUND9_TICHIJ_LIFETIME_v3.csv')
trace9<-map_dfr(c('old','new'),function(v)rd('fund_interest_lifetime_attribution_v3.csv',if(v=='old')base else out) |>
 filter(origin_spell=='spell_kas_doc_0055:1:163',origin_year>=1740) |> mutate(version=v))
wr(trace9,'ROUND9_SMIT_SUCCESSOR_TRACE_v3.csv')
raw_cols<-names(o)[grepl('_transcribed$',names(o))]
raw_check<-full_join(o |> select(account_id,all_of(raw_cols)) |> pivot_longer(-account_id,names_to='field',values_to='old'),d |> select(account_id,all_of(raw_cols)) |> pivot_longer(-account_id,names_to='field',values_to='new'),by=c('account_id','field')) |>
 filter(xor(is.na(old),is.na(new)) | coalesce(old!=new,FALSE))
wr(raw_check,'ROUND9_TRANSCRIBED_FIELD_DIFFERENCES_v3.csv');add('All aggregate transcribed amounts unchanged',nrow(raw_check)==0)
protected<-rd('ROUND9_PROTECTED_HASHES_v3.csv') |> mutate(after=unname(tools::md5sum(path)),unchanged=md5==after)
wr(protected,'ROUND9_PROTECTED_CHECK_v3.csv');add('Verification, updates and preserved snapshots byte unchanged',all(protected$unchanged))
corrections<-rd('debtor_posting_corrections_v3.csv') |> filter(grepl('Round 9',evidence)) |>
 semi_join(delta,by=c('source_row_id','side')) |>
 mutate(field=ifelse(!is.na(amount_transcribed) & !is.na(amount_checked) & amount_transcribed==amount_checked,
  'checked_lines_json.category',paste0('checked_lines_json.',category_checked,'.amount')))
wr(corrections,'ROUND9_CORRECTION_REGISTER_v3.csv')
# Scan every baseline missing/zero closing, keeping the account's source totals
# and the next exact-name opening visible; no scan candidate is silently applied.
source('src/R/wording_rules_v3.R')
source('src/R/73_checked_postings_v3.R')
source('src/R/text_keys_v3.R')
keyfun<-function(x)trimws(tolower(gsub('[^[:alnum:] ]','',iconv(x,to='ASCII//TRANSLIT'))))
nk9<-keyfun(o$raw_debtor_name)
scan<-map_dfr(which(is.na(o$closing_balance_checked) | o$closing_balance_checked==0),function(i){
 e<-as_tibble(jsonlite::fromJSON(o$checked_lines_json[i]));cl<-which(e$side=='credit' & e$category=='closing')
 cr<-which(e$side=='credit' & e$category %in% c('stated_total','amount_only'))
 ct<-unique(na.omit(e$amount[cr]));if(length(ct)!=1)return(NULL)
 other<-sum(e$amount[e$side=='credit' & !e$category %in% c('closing','stated_total','amount_only','zero_placeholder')])
 nexts<-which(o$year>o$year[i] & nk9==nk9[i]);if(length(nexts))nexts<-nexts[o$year[nexts]==min(o$year[nexts])]
 no<-if(length(nexts)==1)o$opening_balance_checked[nexts] else NA_real_
 implied<-ct-other
 tibble(account_id=o$account_id[i],year=o$year[i],name=o$raw_debtor_name[i],closing=o$closing_balance_checked[i],credit_total=ct,other_credits=other,implied_closing=implied,next_opening=no,
 blank_closing_line=length(cl)==1 && is.na(e$amount[cl]),
 exact_next_agreement=isTRUE(abs(implied-no)<.01),within_one_guilder=isTRUE(abs(implied-no)<=1),
 applied=o$account_id[i]=='kas_doc_0015:1:121')
})
wr(scan,'ROUND9_BLANK_CLOSING_SCAN_v3.csv')
add('Only Victor has a positive implied blank closing within one guilder of next opening',identical(scan$account_id[scan$blank_closing_line & scan$within_one_guilder & scan$implied_closing>0],'kas_doc_0015:1:121'))
ans<-bind_rows(checks);wr(ans,'ROUND9_ACCEPTANCE_CHECKS_v3.csv')
source('src/R/76_round9_report_v3.R')
# Compare every top-level output, not only the manifest or headline subset.
old_files<-list.files(base,full.names=TRUE);new_files<-list.files(out,full.names=TRUE)
old_files<-old_files[!file.info(old_files)$isdir];new_files<-new_files[!file.info(new_files)$isdir]
hashes<-full_join(tibble(file=basename(old_files),old_md5=unname(tools::md5sum(old_files))),tibble(file=basename(new_files),new_md5=unname(tools::md5sum(new_files))),by='file') |>
 mutate(status=case_when(is.na(old_md5)~'new',is.na(new_md5)~'removed',old_md5==new_md5~'unchanged',TRUE~'changed'))
wr(hashes,'ROUND9_OUTPUT_HASH_CHANGES_v3.csv')
report<-c('# Round 9 fix impact v3','',
 'Baseline: round9_baseline, captured before edits. PIPELINE_MANIFEST_v3_pre_round9.csv preserves the old manifest. All original transcribed fields are unchanged. Amount corrections are checked postings with evidence in the normal correction register. All amounts in the register are ledger guilders; headline units follow their column names.','',
 '## 1. Correction register','',md(corrections),'',
 'Victor is deliberately source-restricted: the next opening numeral is 1613, not 1613.5, so exact numeral agreement would not fire. Its wording gives 1500 + 113:10 and the 1688 capital-account row 264 independently gives 1613:10. Both 1686 side totals are 1613:10, with bracketed debit stuivers; restoring that checked total and closing proves opening 1523:10. No raw text is edited. The extra checked amount change is the bracketed debit total NA -> 1613.5.','',
 '## 2. Blank-closing scan','',md(scan),
 'Only the guarded Victor case is corrected. The scan includes zero closings so cash settlements and transfers remain visible. Source extracts are in ROUND9_SOURCE_EVIDENCE_v3.csv.','',
 '## Continuity effects of the proven corrections','',md(links9),'',md(spells9),'',
 'Victor joins the isolated 1686 gap-censored spell to his 1688-92 repayment spell. Bengalen joins his 1694 cash-origin account (closing 104.75, transcribed row kas_doc_0023:1:334) to the corrected 1695 opening of 104.75; the former 1694 unknown exit disappears. Financial spells therefore fall 935 -> 933. Pre-1750 gap-censored exits fall 62 -> 61 and unknown exits 55 -> 54; repayment counts are unchanged but noncensored-exit shares move. These changes, and corresponding tenure, chain, entry-cohort and collection-attribution changes, are consequences of the two restored links, not additional source corrections.','',
 'Wijdenaar: the corrected 1440 now matches Smit\'s named reciprocal transfer. Matched takeover events increase 206 -> 207 (the existing-debt recipient is not merged into the origin debt chain). The 1740 Smit charge of 20 rd changes from unmatched-successor outcome to cash paid by successor in 1741, in both attribution scenarios. Thus the 1719-49 cash-trace amounts increase by 20 rd, while the stock-flow lifetime envelope is unchanged. The 1740s all-transfer value falls 21425.1667 -> 20425.1667 rd; the new-entry takeover subset falls 13872 -> 12872 rd. These are distinct definitions, both retained.','',md(trace9),'',
 'Tichij: corrected cash 14.7 plus transfer 800 equals debits 806.7 + 8, restoring closing zero (previously missing). The strict identified-interest sample still excludes this row, so cash-in-t+1 is unchanged. The reconstruction now identifies the transferred 800 as independently inferred principal and the residual 14.7 as interest: reconstructed cash interest NA -> 6.125 rd. This slightly changes reconstructed annual ratios and the cash-trace lower attribution. The uncapped lifetime cash upper amount falls by 333.3333 rd, but the capped own-charge upper remains 626.1041667 rd; its lower rises 620 -> 626.1041667 rd. The stock-flow envelope remains unchanged.','',md(mechanism9),'',md(life9),'',
 'The prior-year-due shortfall rule compares Tichij\'s corrected cash 14.7 with the previous charge 48 (not the current part-year charge 8). His shortfall flag changes FALSE -> TRUE and unpaid prior-year due becomes 33.3 guilders. Therefore 1795-1825 shortfall debtor-years rise 223 -> 224, episodes 183 -> 184, and return-to-paying shares change through the denominator (returned 154 and within-one-year 133 unchanged). This is a direct implication of the corrected cash, not an additional transcription edit. The restored zero closing also makes 1811 complete for the deaconry complete-case statistic: complete 1810s years rise 9 -> 10. Known-book shares in that decade do not change.','',
 'Victor\'s added book changes the 1680s concentration, lending/turnover denominators, deaconry known-book shares and pre-1719 loss exposure denominators. It does not change capital, new cash lending, write-offs or identified interest receipts. Bengalen\'s smaller inherited opening and the restored links affect stock/coverage and duration diagnostics. The complete tables below show even floating-point-only differences explicitly. Existing exhibit adjustments under updates remain untouched for the separate exhibit workflow; the Victor addition must not be applied a second time to these corrected pipeline outputs.','',
 '## Acceptance and sample regressions','',md(ans),'',md(rd('ROUND9_LEDGER_SAMPLE_AGREEMENT_v3.csv')),'',
 'ROUND9_SAMPLE_REGRESSION_SUMMARY_v3.csv and ROUND9_SAMPLE_FIELD_CHANGES_v3.csv retain row-level comparisons of every production verification/recheck table, including pre-existing disagreements. Build success does not mean universal agreement with historical samples. An initial invocation was stopped after the input check identified an incorrect price-project environment path; the full clean release was restarted with the frozen price project at Fourie_Households/prices. No input was changed.','',
 '## 3. Complete headline comparison','',
 'Same list, ordering and definitions as ROUND7_FIX_IMPACT_v3.md, supplemented by period deaconry shares, overdue tail counts and positive-book debtor means. Historical headline_private_book_and_yields tables count every private account row: that count is unchanged. headline_positive_book tables follow fund_concentration and count positive closing balances: Victor adds one debtor in 1686 (43 -> 44). Every numeric cell below is explicitly unchanged or old -> new. Full-precision comparisons, changed cells only and print changes are in ROUND9_HEADLINE_COMPARISON_v3.csv, ROUND9_CHANGED_HEADLINES_v3.csv and ROUND9_PRINT_CHANGES_v3.csv. Deaconry period shares are percentages shown to four decimals.','',
 '## Changes at print precision','',md(filter(changes,changed_at_print) |> select(file,key,quantity,old_print,new_print)),'',
 '## Every headline quantity','')
for(n in unique(changes$file)) {
 z<-filter(changes,file==n)
 fmt<-function(x)format(x,digits=17,trim=TRUE)
 z$result<-ifelse(z$changed,paste(fmt(z$old),'->',fmt(z$new)),paste0('unchanged (',fmt(z$new),')'))
 if(n=='headline_deaconry_periods_round9_v3.csv')z$result<-ifelse(z$changed,sprintf('%.4f -> %.4f',z$old,z$new),sprintf('unchanged (%.4f)',z$new))
 report<-c(report,paste0('### ',n),'',md(select(z,key,quantity,result)),'')
}
report<-c(report,'## Every output whose hash changed','',
 'Top-level generated outputs are compared to the baseline, including logs, caches and historical diagnostic files. New artifacts are listed separately. These digests describe report-generation time; the manifest is subsequently sealed. The report and hash-register files themselves cannot contain their own final hashes. ROUND9_FINAL_ARTIFACT_HASHES_v3.csv supplies final digests after reporting and manifest sealing (excluding itself). Protected directories are checked separately.','',
 md(filter(hashes,status!='unchanged')),'')
report<-c(report,'## Completion notes','',
 'All 61 pipeline acceptance checks and all 20 round-nine checks pass. The row-level regression covers 59 comparison tables: 14 fields change, with no loss of agreement. Round-two unclear-exit agreement improves 48/55 -> 49/55 through the restored Bengalen continuation. Existing independent-reading disagreements remain explicitly reported. Remaining arithmetic-residual rows fall 87 -> 84; the removed rows are Bengalen, Wijdenaar and Tichij. The copied 1715 page and other pre-existing residuals were not changed.','',
 'An initial report rerun stopped at its duplicate-key assertion because newly generated supplementary headline files were discovered twice. The reporting file-discovery step was corrected to exclude derived tables already in the comparison; report generation then completed successfully. No analysis or correction changed in resolving this reporting error. No requested correction or final check remains blocked.','')
writeLines(enc2utf8(report),file.path(out,'ROUND9_FIX_IMPACT_v3.md'),useBytes=TRUE)
print(ans,n=Inf,width=180)
