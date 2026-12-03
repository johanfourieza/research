# Compare who exceeds both specialist floors when bowling output is containment or wickets.
# Rebuild the country-restricted reference population and summarise category profiles so
# currency sensitivity is visible rather than hidden in one count.
# Paper exhibits: Appendix Table A31
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - scripts/30_whiteball_reference_checks.R
#   - scripts/classification_helpers.R
#   - scripts/table_style.R
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_t20is.rds
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/macros_classification.tex
#   - paper/tables/whiteball_currency.tex
#   - results/extended/fig_whiteball_profiles.csv
#   - results/extended/macros_currency.tex
#   - results/extended/whiteball_cross_tab.csv
#   - results/extended/whiteball_currency_reference.csv
#   - results/extended/whiteball_icc.csv
#   - results/extended/whiteball_player_profiles.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: The completed log records both country pools for ODIs and T20Is but no elapsed timer; allow a few minutes (estimate).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'classification_helpers.R'))
options(extended.functions.only=TRUE)
source(file.path(revision_dir,'scripts/30_whiteball_reference_checks.R'))
source(file.path(revision_dir,'scripts/table_style.R'))
options(extended.functions.only=NULL)
set.seed(2412)
players <- list(); iccs <- list(); refs <- list()
for(comp in c('odis','t20is'))for(pool in c('All countries','Fixed twelve-country subset')) {
  a <- rebuild_whiteball_reference(comp,pool,.75); c <- a$career; base <- classification_base(a)
  sn <- classification_suff(a$pm,'y_wickets',c$player); fn <- fit_reml(sn[c$prior_eligible]); pn <- posterior(sn,fn)
  nf <- safe_q(sn$m[c$role=='Bowling role']); qn <- pnorm((pn$mean-nf)/pn$sd)
  yes_c <- base$q$q_both>=.5; yes_w <- base$q$q_bat*qn>=.5
  category <- ifelse(yes_c & yes_w,'Both',ifelse(yes_c,'Containment only',ifelse(yes_w,'Wickets only','Neither')))
  pos <- a$batting[,.(mean_batting_position=mean(actual_position,na.rm=TRUE)),by=player]
  out <- data.table(comp,pool,player=c$player,evaluable=c$evaluable,category,
    q_containment=base$q$q_both,q_wickets=base$q$q_bat*qn,matches=c$matches,
    balls_per_match=c$scorecard_balls/c$matches,economy=6*c$runs_conceded/pmax(1,c$scorecard_balls),
    wickets_per_ball=c$wickets/pmax(1,c$scorecard_balls),modal_batting_position=c$actual_modal_position)
  out <- merge(out,pos,by='player',all.x=TRUE)
  players[[length(players)+1L]] <- out[evaluable==TRUE]
  for(d in c('Batting','Containment','Wickets')) {
    f <- switch(d,Batting=base$fb,Containment=base$fw,Wickets=fn)
    iccs[[length(iccs)+1L]] <- data.table(comp,pool,discipline=d,mu=f$mu,sigma2=f$sigma2,tau2=f$tau2,
      ICC=f$tau2/(f$tau2+f$sigma2),prior_players=sum(c$prior_eligible))
  }
  rr <- a$reference; refs[[length(refs)+1L]] <- rr
  cat(comp,pool,'currency comparison complete\n')
}
z <- rbindlist(players); icc <- rbindlist(iccs)
cross <- z[,.(players=.N,names=paste(player,collapse='; ')),by=.(comp,pool,category)]
complete <- CJ(comp=c('odis','t20is'),pool=c('All countries','Fixed twelve-country subset'),
  category=c('Containment only','Wickets only','Both','Neither'))
cross <- merge(complete,cross,all.x=TRUE);cross[is.na(players),`:=`(players=0L,names='')]
profile <- melt(z,id.vars=c('comp','pool','player','category'),
  measure.vars=c('balls_per_match','economy','wickets_per_ball','mean_batting_position'),
  variable.name='measure',value.name='value')[is.finite(value),.(players=.N,mean=mean(value),
    median=median(value),q25=as.numeric(quantile(value,.25)),q75=as.numeric(quantile(value,.75))),
    by=.(comp,pool,category,measure)]
classification_put(z,'whiteball_player_profiles');classification_put(cross,'whiteball_cross_tab');classification_put(icc,'whiteball_icc')
classification_put(profile,'fig_whiteball_profiles');classification_put(rbindlist(refs),'whiteball_currency_reference')
tab <- dcast(cross,comp+pool~category,value.var='players')
tex_table(tab[,.(Format=unname(comp_labels[comp]),Pool=ifelse(pool=='All countries','All','Twelve'),
  `Containment only`=`Containment only`,`Wickets only`=`Wickets only`,Both,Neither)],
  'whiteball_currency','Bowling currency changes the selected players','tab:extendedcurrency',
  'Counts concern joint batting and bowling exceedance probabilities at cutoff 0.5. Both currencies use the same batting marginal and eligible players. The twelve-country reference rebuilds era scales, specialist floors and priors. Profiles use equal player weights; scorecards do not identify bowling phase.')
mac <- list()
for(co in c('odis','t20is'))for(po in unique(cross$pool)) {
  tag <- paste0(if(co=='odis')'ODI' else 'Ttwenty',if(po=='All countries')'All' else 'Twelve')
  x <- cross[comp==co & pool==po]
  for(cat in x$category)mac[[paste0('Currency',tag,gsub(' ','',cat))]] <- as.character(x[category==cat,players])
  mac[[paste0('Currency',tag,'ContainmentCount')]] <- as.character(x[category %in% c('Both','Containment only'),sum(players)])
  mac[[paste0('Currency',tag,'WicketCount')]] <- as.character(x[category %in% c('Both','Wickets only'),sum(players)])
  for(di in c('Containment','Wickets'))mac[[paste0('Currency',tag,di,'ICC')]] <- classification_fmt(icc[comp==co & pool==po & discipline==di,ICC],3)
}
classification_macro(mac,'currency')
