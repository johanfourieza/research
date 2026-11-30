# Frozen pre-revision spells are a production input, not a verifier score.
baseline<-rd('duration_baseline_spells_v3.csv')
km<-function(z,variant,unit){map_dfr(split(z,z$entry_period),function(x){x<-x |> filter(duration_eligible,!is.na(duration_end),duration_end>delayed_entry);if(!nrow(x))return(NULL);fit<-survival::survfit(survival::Surv(delayed_entry,duration_end,event_observed)~1,data=x,conf.type='log-log');q<-quantile(fit,probs=c(.25,.5,.75),conf.int=TRUE);out<-tibble(variant,unit,entry_period=x$entry_period[1],n=nrow(x),events=sum(x$event_observed),delayed_entries=sum(x$delayed_entry>0),q25=unname(q$quantile[1]),median=unname(q$quantile[2]),median_lower95=unname(q$lower[2]),median_upper95=unname(q$upper[2]),q75=unname(q$quantile[3]));if(unit=='debt chain' && is.na(out$median_upper95))out$median<-NA_real_;for(t in c(10,20)){a<-if(max(x$duration_end)>=t)summary(fit,times=t) else NULL;for(n in c('surv','lower','upper'))out[[paste0('s',t,'_',n)]]<-if(!is.null(a)&&length(a[[n]]))a[[n]] else NA_real_};out})}
b<-baseline
# V0-V3: the verifier's frozen pre-revision spells (b = r3_km_input_spells.csv);
# V4, V4b, V5: current spells s. Definitions are written to
# ledger_duration_variant_definitions_v3.csv below.
variants<-list(V0=b,V1=mutate(b,duration_eligible=duration_eligible & !carried_register),V2=mutate(b,event_observed=event_observed & exit_mode!='unknown'),V3=mutate(b,duration_eligible=TRUE,delayed_entry=0,duration_end=last_year-first_year+1),V4=s,V4b=mutate(s,event_observed=event_observed & exit_mode!='unknown'),V5=mutate(s,duration_eligible=TRUE,delayed_entry=0,duration_end=last_year-first_year+1))
# V6 collapses succession only, leaving unrelated takeovers as debtor boundaries.
# Takeover-link check for the sampled takeovers (diagnostic; round 3 found 6 of 21
# sampled takeovers unlinked).
events<-rd('debtor_takeover_events_v3.csv');parent<-setNames(s$spell_id,s$spell_id)
# Union-find over accepted widow/heir/estate successions: every spell in a succession
# group takes the id of the group's first spell; V6 then times each group as one debt.
for(i in which(events$type=='taken over by widow, heirs or estate')){ids<-parent[c(events$from_spell[i],events$to_spell[i])];if(!anyNA(ids))parent[parent %in% ids]<-ids[1]}
sx<-s |> mutate(succession_id=unname(parent[spell_id]))
v6<-map_dfr(split(sx,sx$succession_id),function(x){a<-x[which.min(x$first_year),];z<-x[which.max(x$last_year),];a$last_year<-z$last_year;a$duration_end<-z$last_year-a$start_year_identified+1;a$event_observed<-z$event_observed;a$exit_mode<-z$exit_mode;a})
variants$V6<-v6
dur<-imap_dfr(variants,~km(.x,.y,'debtor spell'))
# Current strict debt chains from debtor_debt_chains_v3.csv.
ch<-rd('debtor_debt_chains_v3.csv')
dur<-bind_rows(dur,km(ch,'current strict chain','debt chain'))
# Apply each definition to its own (baseline or revised) chain membership.
for(n in names(variants)) {
 cx<-map_dfr(split(variants[[n]],variants[[n]]$debt_chain_id),function(x){
  a<-x[which.min(x$first_year),];zz<-x[x$last_year==max(x$last_year),]
  a$last_year<-max(x$last_year)
  a$duration_end<-a$last_year-if(n %in% c('V3','V5'))a$first_year-1 else a$start_year_identified-1
  a$duration_eligible<-a$duration_eligible && (n %in% c('V3','V5') || isTRUE(a$debt_origin_identified))
  a$event_observed<-all(zz$exit_mode %in% c('repaid in full','written off')) && !any(x$exit_mode=='unknown' | grepl('^censored',x$exit_mode))
  a
 })
 dur<-bind_rows(dur,km(cx,paste(n,'chains'),'debt chain'))
 if(n=='V0')dur<-bind_rows(dur,km(cx,'C0 baseline','debt chain'))
 if(n=='V1')dur<-bind_rows(dur,km(cx,'C1 baseline drop carried','debt chain'))
}
write_new_v3(dur,'debtor_duration_sensitivity_v3.csv')
write_new_v3(tribble(~variant,~definition,
 'V0','Frozen pre-revision panel, original origin convention',
 'V1','Frozen panel, exclude carried-register origins',
 'V2','Frozen panel, unknown exits censored',
 'V3','Frozen panel, all spells timed from first observation; lower bound',
 'V4','Revised links and strict identified origins',
 'V4b','V4 with unknown exits censored',
 'V5','Revised links, all spells timed from first observation; lower bound',
 'V6','V4 with widow/estate successions continued in all periods',
 'C0','Frozen baseline chains',
 'C1','Frozen chains with carried origins excluded'), 'ledger_duration_variant_definitions_v3.csv')
# Exit shares by period with succession counted as an exit or as a continuation.
# Shares exclude gap and end-of-data censoring from the denominator but keep 'unknown'.
exit_table<-function(x,definition)x |> mutate(period=period_v3(last_year)) |> count(period,exit_mode,name='spells') |> group_by(period) |> mutate(share_excluding_censored=ifelse(grepl('^censored',exit_mode),NA_real_,spells/sum(spells[!grepl('^censored',exit_mode)])),definition=definition) |> ungroup()
write_new_v3(bind_rows(exit_table(s,'succession counts as exit'),exit_table(v6,'succession continues debt')),'debtor_exits_succession_sensitivity_v3.csv')

