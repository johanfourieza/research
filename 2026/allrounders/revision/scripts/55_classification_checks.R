# Classification definitions, re-pairing references and validation coverage.
# Paper exhibits: Main Figure 4; Appendix Table A1; Appendix Table A2; Appendix Table A6; Appendix Table A27; Appendix Table A28; Appendix Table A29; Appendix Table A30; Appendix Table A33
# Paths relative to revision/. Braces enumerate literal filename alternatives.
# Inputs (private inputs require the licensed route):
#   - scripts/classification_helpers.R; scripts/30_whiteball_reference_checks.R; scripts/table_style.R
#   - data/analysis/analysis_{tests,odis,t20is,county,sheffield}.rds
#   - data/analysis/forecast_{tests,odis,t20is,county,sheffield}.rds; data/corrected/source_odis.rds
#   - results/extended/marginal_player_probabilities.csv; results/extended/rarity_rate_floors.csv; results/extended/rarity_reference.csv
#   - results/extended/forecast_inference.csv; results/extended/forecast_predictions.csv
#   - audit/execution/{corrected_,}cricsheet_{pilot_frame,team_comparison,batting_comparison,bowling_comparison}.csv
#   - audit/execution/identity_quarantine.csv; audit/execution/player_competition_register.csv; audit/execution/analysis_gate_coverage.csv
#   - audit/execution/registry_appearances_{tests,odis,t20is,county,sheffield}.csv
# Outputs (PRIVATE entries stay local and are excluded from distribution):
#   - results/checks/{workload_benchmark,rarity_references,fig_rarity_populations,rate_floors,eligibility_gates,share_scale}.csv
#   - results/checks/{validation_coverage,validation_discrepancies,validation_fields,identity_exclusions,containment_divisors,test_bowling_variance,forecast_entry_teams}.csv
#   - paper/tables/checks_{workload_raw,workload_posterior,rarity,rate_floors,eligibility_gates,share_scale,validation_audit,identity_exclusions,forecast_teams}.tex
#   - paper/macros_classification_checks.tex; results/checks/{macro_provenance,verification}.csv
#   - PRIVATE: results/checks/{workload_benchmark_players,rate_floor_changes,share_qualifiers,identity_exclusion_players,individual_tail_diagnostic,forecast_entry_team_sizes}.csv
# Run order: config/run_order.csv; requires preceding estimation outputs for licensed execution.
# Runtime: approximately 13 seconds from licensed prepared inputs.
# Licence: CC BY 4.0 code; licensed player and match records are never distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'classification_helpers.R'))
options(extended.functions.only=TRUE)
source(file.path(revision_dir,'scripts/30_whiteball_reference_checks.R'))
options(extended.functions.only=NULL)
source(file.path(revision_dir,'scripts/table_style.R'))
set.seed(2412)
outdir <- file.path(revision_dir,'results/checks')
dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
putI <- function(x,name) fwrite(x,file.path(outdir,paste0(name,'.csv')))
read_extended <- function(name) fread(file.path(classification_dir,paste0(name,'.csv')))
auditI <- function(name) fread(file.path(revision_dir,'audit/execution',paste0(name,'.csv')))
fmtI <- function(x,d=2) ifelse(is.finite(x),formatC(x,format='f',digits=d),'--')
roleI <- function(x) sub('All-round role','Dual role',as.character(x),fixed=TRUE)
tabI <- function(x,name,caption,notes) {
  for(j in names(x))if(is.character(x[[j]]) || is.factor(x[[j]]))set(x,j=j,value=roleI(x[[j]]))
  if('Competition' %in% names(x)) {
    x[Competition=='County first-class',Competition:='County']
    x[Competition=='Sheffield Shield',Competition:='Shield']
    notes <- paste(notes,'County denotes county first-class; Shield denotes Sheffield Shield.')
  }
  if('Currency' %in% names(x))x[,Currency:=sub('Wicket price','Wickets',Currency,fixed=TRUE)]
  align <- paste(ifelse(vapply(x,is.character,logical(1)) & names(x) %in%
    c('Competition','Role','Status','Currency','Population','Batting','Bowling','Pool','Measure','Era','Variant','Split','Sample'),'l','r'),collapse='')
  # Keep the production ten-point table style, but wrap long headers so the
  # appendix tables do not need a smaller font to accommodate the new fields.
  headers <- c('Per cent of eligible'='\\shortstack{Per cent of\\\\eligible}',
    'Share quartiles'='\\shortstack{Share\\\\quartiles}',
    '95 per cent range'='\\shortstack{95 per cent\\\\range}',
    'Pool share'='\\shortstack{Pool\\\\share}',
    'RCA share band'='\\shortstack{RCA share\\\\band}',
    'Qualifier shares'='\\shortstack{Qualifier\\\\shares}',
    'Dual role at one'='\\shortstack{Dual role\\\\at one}',
    'Or 20 wickets'='\\shortstack{Or 20\\\\wickets}',
    'Batting discrepancies'='\\shortstack{Batting\\\\discrepancies}',
    'Bowling discrepancies'='\\shortstack{Bowling\\\\discrepancies}',
    'Largest per cent'='\\shortstack{Largest\\\\per cent}',Independent='Indep.',Observed='Joint',Expected='Mean')
  at <- match(names(x),names(headers));setnames(x,names(x)[!is.na(at)],unname(headers[at[!is.na(at)]]))
  tex_table(x,paste0('checks_',name),caption,paste0('tab:checks',gsub('_','',name)),notes,align)
}
macI <- list(); provenanceI <- list()
macroI <- function(name,value,digits,source,quantity) {
  key <- paste0('RthreeCChecks',name);stopifnot(grepl('^[A-Za-z]+$',key),length(value)==1L)
  macI[[key]] <<- fmtI(value,digits)
  provenanceI[[length(provenanceI)+1L]] <<- data.table(command=paste0('\\',key),value,formatted=fmtI(value,digits),source,quantity)
}
tagI <- c(tests='Tests',odis='ODI',t20is='Ttwenty',county='County',sheffield='Shield')

# Re-pairing a binary bowling-floor indicator within a stratum has a
# hypergeometric intersection with the fixed batting-floor indicator. Drawing
# that intersection directly is exactly the permutation-count distribution,
# not an approximation or a new fitted model. Independent strata are summed.
# Resetting the seed makes each comparison reproducible on its own.
repairI <- function(c,bat,bowl,eligible,bf,wf) {
  stopifnot(length(bat)==nrow(c),length(bowl)==nrow(c),is.finite(bf),is.finite(wf))
  z <- c[which(eligible),.(player,entry_decade,matches)]
  z[,`:=`(u=bat[eligible]>=bf,v=bowl[eligible]>=wf)]
  stopifnot(nrow(z)>0L,!anyNA(z))
  z[,stratum:=paste(entry_decade,cut(matches,c(0,25,50,100,200,Inf),right=FALSE),sep=':')]
  g <- z[,.(n=.N,nb=sum(u),nw=sum(v)),by=stratum][order(stratum)]
  set.seed(2412);null <- numeric(5000L)
  for(i in seq_len(nrow(g)))null <- null+rhyper(5000L,g$nw[i],g$n[i]-g$nw[i],g$nb[i])
  observed <- sum(z$u & z$v);exact <- sum(g$nb*g$nw/g$n)
  stopifnot(all(null>=0),all(null<=min(sum(z$u),sum(z$v))),abs(mean(null)-exact)<6*sd(null)/sqrt(5000)+1e-10)
  data.table(N=nrow(z),bat_floor=bf,bowl_floor=wf,n_bat=sum(z$u),n_bowl=sum(z$v),observed,
    independence=sum(z$u)*sum(z$v)/nrow(z),null_mean=mean(null),null_exact_mean=exact,
    null_lower=as.numeric(quantile(null,.025)),null_upper=as.numeric(quantile(null,.975)),
    lower_tail_p=(1+sum(null<=observed))/5001,mean_mcse=sd(null)/sqrt(5000),
    p_mcse=sqrt(((1+sum(null<=observed))/5001)*(1-(1+sum(null<=observed))/5001)/5000),
    strata=nrow(g),singleton_players=sum(g$n==1),draws=5000L,seed=2412L)
}
modelsI <- setNames(lapply(names(configs),classification_load),names(configs))
basesI <- lapply(modelsI,classification_base)
cat('Loaded production records and Gaussian baselines.\n');flush.console()

crossI <- playersI <- list()
for(co in names(configs)) {
  a <- modelsI[[co]];b <- basesI[[co]];c <- a$career
  saved <- read_extended('marginal_player_probabilities')[comp==co & model=='Gaussian baseline']
  stopifnot(max(abs(b$q$q_both-saved$q_both[match(c$player,saved$player)]))<1e-10)
  z <- data.table(comp=co,player=c$player,role=roleI(c$role),evaluable=c$evaluable,
    share=c$batting_share,raw=b$sb$m>=b$bf & b$sw$m>=b$wf,posterior=b$q$q_both>=.5,q_both=b$q$q_both)
  playersI[[co]] <- z[evaluable==TRUE]
  for(measure in c('raw','posterior'))for(rr in roleI(levels(c$role)))for(status in c(FALSE,TRUE)) {
    cc <- z[evaluable==TRUE & role==rr & get(measure)==status];s <- cc$share[is.finite(cc$share)]
    qq <- if(length(s))quantile(s,c(.25,.5,.75),names=FALSE) else rep(NA_real_,3)
    nr <- z[evaluable==TRUE & role==rr,.N];ns <- z[evaluable==TRUE & get(measure)==status,.N];N <- sum(c$evaluable)
    crossI[[length(crossI)+1L]] <- data.table(comp=co,measure,role=rr,status,players=nrow(cc),N,
      percent_evaluable=100*nrow(cc)/N,role_N=nr,percent_within_role=if(nr)100*nrow(cc)/nr else NA_real_,
      status_N=ns,percent_within_status=if(ns)100*nrow(cc)/ns else NA_real_,
      share_q25=qq[1],share_median=qq[2],share_q75=qq[3],share_undefined=sum(!is.finite(cc$share)),
      share_zero=sum(cc$share==0,na.rm=TRUE),share_one=sum(cc$share==1,na.rm=TRUE))
  }
}
crossI <- rbindlist(crossI);putI(crossI,'workload_benchmark');putI(rbindlist(playersI),'workload_benchmark_players')
for(meas in c('raw','posterior'))tabI(crossI[measure==meas,.(Competition=unname(comp_labels[comp]),Role=role,
  Status=ifelse(status,'Clears','Below'),N=players,`Per cent of eligible`=fmtI(percent_evaluable,1),
  `Share quartiles`=paste(fmtI(share_q25),fmtI(share_median),fmtI(share_q75),sep=' / '),
  Undefined=share_undefined,Zero=share_zero,One=share_one)],paste0('workload_',meas),
  paste('Workload role and',if(meas=='raw')'raw dual-floor status' else 'baseline posterior status'),
  'All evaluable players; specialist median floors. Posterior status uses independent Gaussian marginals at 0.5. Shares use the baseline currency; no balance cutoff. Zero cells are explicit. Quartiles exclude undefined shares.')

# retains appearances for those teams, including matches against associates.
rarityI <- list();whiteI <- list();divisorsI <- list()
addRarityI <- function(a,pool,currency,bat,bowl) {
  c <- a$career;bf <- safe_q(bat[c$role=='Batting role']);wf <- safe_q(bowl[c$role=='Bowling role'])
  for(pop in c('full','within dual')) {
    ok <- c$evaluable & (pop=='full' | c$role=='All-round role')
    rarityI[[length(rarityI)+1L]] <<- cbind(data.table(comp=a$comp,pool,currency,population=pop),repairI(c,bat,bowl,ok,bf,wf))
  }
}
for(co in names(configs)) {
  a <- modelsI[[co]];b <- basesI[[co]]
  addRarityI(a,'All countries',if(co %in% c('odis','t20is'))'Containment' else 'Wickets',b$sb$m,b$sw$m)
}
for(co in c('odis','t20is'))for(pool in c('All countries','Fixed twelve-country subset'))for(q in c(.65,.75,.85)) {
  a <- rebuild_whiteball_reference(co,pool,q);whiteI[[paste(co,pool,q)]] <- a
  rr <- copy(a$reference)
  rr[,c('divisor','matches','appearances'):= {
    p <- a$pm[decade>=lo & decade<=hi];list(mean(e*p$scorecard_balls/6-p$runs_conceded),uniqueN(p$match_id),nrow(p))
  },by=seq_len(nrow(rr))]
  rr[,variant:='Economy percentile and country pool'];divisorsI[[length(divisorsI)+1L]] <- rr
  if(q==.75) {
    c <- a$career;bat <- classification_suff(a$pm,'y_bat',c$player)$m
    for(currency in c('Containment','Wickets')) {
      bowl <- classification_suff(a$pm,if(currency=='Containment')'y_bowl' else 'y_wickets',c$player)$m
      if(pool!='All countries' || currency!='Containment')addRarityI(a,pool,currency,bat,bowl)
    }
    if(pool=='All countries')stopifnot(identical(c$player,modelsI[[co]]$career$player),
      max(abs(bat-basesI[[co]]$sb$m))<1e-12,
      max(abs(classification_suff(a$pm,'y_bowl',c$player)$m-basesI[[co]]$sw$m))<1e-10)
  }
}
rarityI <- rbindlist(rarityI);putI(rarityI,'rarity_references');putI(rarityI,'fig_rarity_populations')
tabI(rarityI[,.(Competition=unname(comp_labels[comp]),Pool=ifelse(pool=='All countries','All','Twelve'),
  Currency=currency,Population=ifelse(population=='full','All evaluable','Dual role only'),N,Observed=observed,Expected=fmtI(null_mean,1),
  `95 per cent range`=paste(null_lower,null_upper,sep='--'),p=fmtI(lower_tail_p,4))],
  'rarity','Observed dual-floor counts and re-pairing references',
  'Median specialist floors, rebuilt within each country pool and currency. The twelve-country pool retains matches against associates. Dual role only rows use the same specialist floors as all evaluable players. Entry-decade and career-appearance strata; 5,000 exact permutation-count draws. The p-value is the lower tail, with a plus-one correction.')
cat('Workload cells and currency/population re-pairing complete.\n');flush.console()

# time. Role pools, candidate eligibility, and era scales never change here.
ratesI <- changesI <- list()
for(co in names(configs)) {
  a <- modelsI[[co]];c <- a$career;p <- a$pm
  ss <- p[,.(bat_total=sum(y_bat),wicket_total=sum(y_wickets)),by=player][c$player,on='player']
  bm <- ss$bat_total/c$matches;wm <- ss$wicket_total/c$matches
  basehit <- bm>=safe_q(bm[c$role=='Batting role']) & wm>=safe_q(wm[c$role=='Bowling role'])
  for(cell in c('match_match','innings_match','match_ball','innings_ball','native_rate')) {
    native <- cell=='native_rate';bi <- cell %in% c('innings_match','innings_ball','native_rate');wb <- cell %in% c('match_ball','innings_ball','native_rate')
    bat <- if(native)c$bat_runs/pmax(1,c$innings_batted) else ss$bat_total/if(bi)pmax(1,c$innings_batted) else c$matches
    bowl <- if(native)c$wickets/pmax(1,c$scorecard_balls) else ss$wicket_total/if(wb)pmax(1,c$scorecard_balls) else c$matches
    bf <- safe_q(bat[c$role=='Batting role']);wf <- safe_q(bowl[c$role=='Bowling role'])
    hit <- bat>=bf & bowl>=wf
    res <- repairI(c,bat,bowl,c$evaluable,bf,wf)
    ratesI[[length(ratesI)+1L]] <- cbind(data.table(comp=co,cell,era_normalisation=if(native)'None (reference native rates)' else 'Fixed baseline',
      batting_denominator=if(bi)'innings' else 'match',bowling_denominator=if(wb)'ball' else 'match',
      entrants=sum(c$evaluable & hit & !basehit),exits=sum(c$evaluable & !hit & basehit),
      batting_pool=sum(c$role=='Batting role'),bowling_pool=sum(c$role=='Bowling role')),res)
    ii <- which(c$evaluable & hit!=basehit)
    if(length(ii))changesI[[length(changesI)+1L]] <- data.table(comp=co,cell,player=c$player[ii],
      change=ifelse(hit[ii],'entrant','exit'),bat=bat[ii],bowl=bowl[ii],bat_floor=bf,bowl_floor=wf)
  }
}
ratesI <- rbindlist(ratesI);putI(ratesI,'rate_floors');putI(rbindlist(changesI),'rate_floor_changes')
native_old <- read_extended('rarity_rate_floors')
stopifnot(identical(ratesI[cell=='native_rate',observed],native_old$raw_both[match(ratesI[cell=='native_rate',comp],native_old$comp)]))
tabI(ratesI[,.(Competition=unname(comp_labels[comp]),Batting=ifelse(cell=='native_rate','innings, no era scale',batting_denominator),
  Bowling=bowling_denominator,Bat=n_bat,Bowl=n_bowl,Joint=observed,In=entrants,Out=exits,
  Independent=fmtI(independence,1),Expected=fmtI(null_mean,1),`95 per cent range`=paste(null_lower,null_upper,sep='--'))],
  'rate_floors','One denominator at a time, with fixed era scales',
  'The first four rows in each competition use sums of the same era-normalised runs and wickets; only denominators and their median specialist floors change. Candidates and role pools are fixed. Native rates omit era normalisation and are shown for comparison. In and Out compare with match/match. In limited overs all these rows use wickets. Re-pairing uses 5,000 draws in the existing strata.')

gatesI <- list()
for(co in names(configs)) {
  a <- modelsI[[co]];c <- a$career;b <- basesI[[co]]
  for(fraction in c(.25,.5,1))for(alternative in c(TRUE,FALSE)) {
    minimum <- ball_min[[co]]*fraction
    ok <- c$innings_batted>=20 & (c$scorecard_balls>=minimum | (alternative & c$wickets>=20))
    gatesI[[length(gatesI)+1L]] <- cbind(data.table(comp=co,currency=if(co %in% c('odis','t20is'))'Containment' else 'Wickets',
      fraction,ball_gate=minimum,wicket_alternative=alternative,innings_gate=20L),repairI(c,b$sb$m,b$sw$m,ok,b$bf,b$wf))
  }
}
gatesI <- rbindlist(gatesI);putI(gatesI,'eligibility_gates')
tabI(gatesI[,.(Competition=unname(comp_labels[comp]),Balls=ball_gate,`Or 20 wickets`=ifelse(wicket_alternative,'Yes','No'),
  N,Observed=observed,Expected=fmtI(null_mean,1),`95 per cent range`=paste(null_lower,null_upper,sep='--'),p=fmtI(lower_tail_p,4))],
  'eligibility_gates','Format-scaled candidate eligibility',
  'Twenty batting innings throughout. Ball gates are one quarter, one half and the full workload minimum. The wicket route is optional. Baseline roles, specialist floors and era normalisation are fixed. Limited overs use containment. Re-pairing uses the existing strata and 5,000 draws; p is the lower tail with a plus-one correction.')

# raw and baseline posterior qualifier sets, because the prose uses both.
sharesI <- shareplayersI <- list()
for(co in names(configs)) {
  a <- modelsI[[co]];c <- a$career;b <- basesI[[co]];long <- !co %in% c('odis','t20is')
  variants <- if(long)c('Wicket price x0.8','Wicket price x1','Wicket price x1.2') else c('Containment p75','Containment p85','Era-priced wickets')
  for(variant in variants) {
    if(long)vol <- c$bowling_volume*as.numeric(sub('Wicket price x','',variant,fixed=TRUE)) else {
      if(variant=='Era-priced wickets')vol <- a$pm[,.(vol=sum(wickets*wicket_price)),by=player][c$player,on='player']$vol else {
        wa <- whiteI[[paste(co,'All countries',if(variant=='Containment p75').75 else .85)]]
        vol <- wa$pm[,.(vol=sum(bowl_value)),by=player][c$player,on='player']$vol
      }
    }
    share <- ifelse(c$bat_runs+pmax(0,vol)>0,c$bat_runs/(c$bat_runs+pmax(0,vol)),NA_real_)
    S <- sum(c$bat_runs)/(sum(c$bat_runs)+sum(pmax(0,vol)))
    dual <- c$evaluable & c$role=='All-round role'
    for(qualifier in c('raw','posterior')) {
      ok <- c$evaluable & if(qualifier=='raw')b$sb$m>=b$bf & b$sw$m>=b$wf else b$q$q_both>=.5
      s <- share[ok];finite <- s[is.finite(s)]
      sharesI[[length(sharesI)+1L]] <- data.table(comp=co,currency=variant,qualifier,pool_players=nrow(c),pool_batting_share=S,
        rca_lower=.6*S,rca_upper_unclipped=5*S/3,rca_upper=min(1,5*S/3),qualifiers=sum(ok),
        qualifier_undefined=sum(!is.finite(s)),qualifier_share_min=if(length(finite))min(finite) else NA_real_,
        qualifier_share_max=if(length(finite))max(finite) else NA_real_,evaluable_dual=sum(dual),
        dual_share_one_nonpositive=sum(dual & c$scorecard_balls>0 & vol<=0 & share==1,na.rm=TRUE))
      if(any(ok))shareplayersI[[length(shareplayersI)+1L]] <- data.table(comp=co,currency=variant,qualifier,player=c$player[ok],share=share[ok])
    }
  }
}
sharesI <- rbindlist(sharesI);putI(sharesI,'share_scale');putI(rbindlist(shareplayersI),'share_qualifiers')
tabI(sharesI[qualifier=='posterior',.(Competition=unname(comp_labels[comp]),Currency=currency,
  `Pool share`=fmtI(pool_batting_share,3),`RCA share band`=paste(fmtI(rca_lower,3),fmtI(rca_upper,3),sep='--'),
  N=qualifiers,`Qualifier shares`=paste(fmtI(qualifier_share_min,3),fmtI(qualifier_share_max,3),sep='--'),
  `Dual role at one`=dual_share_one_nonpositive)],'share_scale','Output shares depend on the accounting currency',
  'All accepted players form the output-weighted reference pool. The baseline posterior qualifier identities are fixed at cutoff 0.5; raw qualifiers are also supplied in the CSV. RCA bands use the symmetric batting index within plus or minus 0.25. Negative career containment is set to zero after summing. The final column counts evaluable dual-role players who bowled but have share one because net containment is nonpositive.')
cat('Rate floors, eligibility gates and share scales complete.\n');flush.console()

# comparisons are separately labelled, so repairs are not confused with the
# decision to adjudicate the remaining discrepancies.
coverageI <- discrepanciesI <- fieldchecksI <- list()
for(stage in c('Original pilot','Corrected-source pilot')) {
  prefix <- if(stage=='Original pilot')'' else 'corrected_'
  frame <- auditI(paste0(prefix,'cricsheet_pilot_frame'))
  teams <- auditI(paste0(prefix,'cricsheet_team_comparison'))
  for(co in names(configs)) {
    f <- frame[comp==co];t <- teams[comp==co]
    coverageI[[length(coverageI)+1L]] <- data.table(comp=co,stage,matches=uniqueN(f$match_id),
      first_year=min(f$year),last_year=max(f$year),years=paste(sort(unique(f$year)),collapse=';'),
      seeded_matches=sum(f$selection=='seeded_temporal_quartile'),targeted_matches=sum(f$selection=='targeted_known_anomaly'),
      innings=nrow(t),team_run_discrepancies=sum(t$runs_cs!=t$runs_daft,na.rm=TRUE),
      team_wicket_discrepancies=sum(t$wickets_cs!=t$wickets_daft,na.rm=TRUE),
      source=paste0('audit/execution/',prefix,'cricsheet_pilot_frame.csv; ',prefix,'cricsheet_team_comparison.csv'))
  }
  for(discipline in c('batting','bowling')) {
    x <- auditI(paste0(prefix,'cricsheet_',discipline,'_comparison'))
    for(co in names(configs)) {
      z <- x[comp==co]
      discrepanciesI[[length(discrepanciesI)+1L]] <- data.table(comp=co,stage,discipline,player_innings_rows=nrow(z),
        unique_players=uniqueN(z$player,na.rm=TRUE),matches=uniqueN(z$match_id),discrepant_rows=sum(z$status!='agree'),
        percent=100*sum(z$status!='agree')/nrow(z),value_mismatch=sum(z$status=='value_mismatch'),
        unresolved_identity=sum(z$status=='identity_unresolved'),missing_rows=sum(grepl('^missing_',z$status)),
        source=paste0('audit/execution/',prefix,'cricsheet_',discipline,'_comparison.csv'))
      for(field in if(discipline=='batting')c('score','out') else c('balls','conceded','wickets')) {
        cs <- z[[paste0(field,'_cs')]];da <- z[[paste0(field,'_daft')]];ok <- is.finite(cs)&is.finite(da)
        fieldchecksI[[length(fieldchecksI)+1L]] <- data.table(comp=co,stage,discipline,field,rows=nrow(z),comparable_rows=sum(ok),
          missing_one_or_both=sum(!ok),discrepancies=sum(cs[ok]!=da[ok]),percent=100*sum(cs[ok]!=da[ok])/sum(ok))
      }
    }
  }
}
coverageI <- rbindlist(coverageI);discrepanciesI <- rbindlist(discrepanciesI)
putI(coverageI,'validation_coverage');putI(discrepanciesI,'validation_discrepancies');putI(rbindlist(fieldchecksI),'validation_fields')
vaI <- merge(coverageI[stage=='Original pilot'],dcast(discrepanciesI[stage=='Original pilot',
  .(comp,discipline,value=paste0(discrepant_rows,'/',player_innings_rows,' (',fmtI(percent,1),'%)'))],comp~discipline,value.var='value'),by='comp')
tabI(vaI[,.(Competition=unname(comp_labels[comp]),Matches=matches,Years=paste(first_year,last_year,sep='--'),
  Innings=innings,`Batting discrepancies`=batting,`Bowling discrepancies`=bowling)],'validation_audit',
  'Independent-record comparison before adjudication',
  'Saved Cricsheet pilot, including targeted anomaly matches. Player denominators are player-innings rows, not people or appearances; any non-agree status counts as a discrepancy. The separate CSV reports comparable-field denominators, missing rows and corrected-source comparisons. Coverage does not establish historical error rates or independently validate workload labels.')

# The audit career register gives all excluded-player totals but not a complete
# dated appearance ledger. Use exact single-decade career totals, observed
# registry appearances for spanning careers, and an explicit unallocated rest.
quarantineI <- auditI('identity_quarantine');registerI <- auditI('player_competition_register')
gateI <- auditI('analysis_gate_coverage');excludedI <- registerI[player %in% quarantineI$player]
excludedI[,`:=`(first_year=as.integer(substr(first_date,1,4)),last_year=as.integer(substr(last_date,1,4)))]
excludedI[,`:=`(first_decade=10L*(first_year%/%10L),last_decade=10L*(last_year%/%10L))]
identityI <- identityplayersI <- list()
for(co in names(configs)) {
  z <- excludedI[comp==co];aggregate <- gateI[comp==co & exclusion_reason=='unresolved identity',sum(player_matches)]
  stopifnot(sum(z$matches)==aggregate)
  registry <- auditI(paste0('registry_appearances_',co))
  dated <- unique(registry[player %in% z$player & !is.na(player),.(player,match_id,date)])
  dated[,decade:=10L*(as.integer(substr(date,1,4))%/%10L)]
  for(i in seq_len(nrow(z))) {
    zz <- z[i];known <- dated[player==zz$player]
    if(zz$first_decade==zz$last_decade) {
      identityplayersI[[length(identityplayersI)+1L]] <- data.table(comp=co,player=zz$player,era=as.character(zz$first_decade),
        appearances=zz$matches,basis='Exact career total: first and last appearance in same decade')
    } else {
      stopifnot(nrow(known)<=zz$matches)
      if(nrow(known))identityplayersI[[length(identityplayersI)+1L]] <- known[,.(comp=co,player=zz$player,era=as.character(decade),
        appearances=.N,basis='Dated registry audit appearances; partial coverage'),by=decade][,decade:=NULL]
      if(zz$matches>nrow(known))identityplayersI[[length(identityplayersI)+1L]] <- data.table(comp=co,player=zz$player,
        era='Unallocated decade',appearances=zz$matches-nrow(known),basis=paste0('Career spans ',zz$first_year,'--',zz$last_year,'; missing dated appearances in audit'))
    }
  }
  # A coarser era split is fully identified from career dates for this audit.
  stopifnot(all(z$first_year>=2000 | z$last_year<2000))
  for(era in c('Before 2000','2000--2025'))identityI[[length(identityI)+1L]] <- data.table(comp=co,resolution='Broad era',era,
    appearances=sum(z$matches[if(era=='Before 2000')z$last_year<2000 else z$first_year>=2000]),
    basis='Exact excluded-player career totals; reconciliation to analysis_gate_coverage')
}
identityplayersI <- rbindlist(identityplayersI)
identityI <- rbindlist(c(identityI,list(identityplayersI[,.(appearances=sum(appearances),
  basis='Exact same-decade careers plus dated registry rows; other appearances explicitly unallocated'),by=.(comp,era)][,resolution:='Decade'])),fill=TRUE)
putI(identityI,'identity_exclusions');putI(identityplayersI,'identity_exclusion_players')
tabI(identityI[resolution=='Broad era',.(Competition=unname(comp_labels[comp]),Era=era,Appearances=appearances)],
  'identity_exclusions','Appearances excluded for unresolved identity',
  'Exact broad-era counts from quarantined-player career totals, reconciled to the saved gate audit. These are exclusions, not estimated error rates. The CSV gives the supported decade allocations and the number left unallocated; the audit files do not contain a complete dated ledger for spanning careers.')
cat('Validation coverage, discrepancies and identity exclusions audited.\n');flush.console()

# Include the ODI extras-harmonisation sensitivity in the divisor audit too.
# These are the accounting and reference-window operations of script 39;
# no probabilities, bootstrap draws or simulation models are refitted here.
sourceODI <- readRDS(file.path(revision_dir,'data/corrected/source_odis.rds'))
pmODI <- modelsI$odis$pm;idsODI <- unique(pmODI$match_id)
tmODI <- as.data.table(sourceODI$teams)[match_id %in% idsODI]
bwODI <- as.data.table(sourceODI$bowling)[match_id %in% idsODI]
bwODI[,`:=`(teams=as.integer(teams),balls=overs*balls_per_over+extraballs)]
biODI <- bwODI[,.(bowler_runs=sum(runs),tb=sum(balls)),by=.(match_id,innings,teams)]
flODI <- merge(biODI,tmODI[,.(match_id,innings,teams=3L-as.integer(teams),runs,wides,noballs,byes,legbyes,penalties)],by=c('match_id','innings','teams'))
for(v in c('wides','noballs','byes','legbyes','penalties'))set(flODI,which(is.na(flODI[[v]])),v,0)
flODI[,uncharged:=bowler_runs!=runs-byes-legbyes-penalties & bowler_runs==runs-byes-legbyes-penalties-wides-noballs]
allocODI <- merge(bwODI[,.(match_id,innings,teams,player=bowler,balls)],
  flODI[,.(match_id,innings,teams,tb,extra=fifelse(uncharged,wides+noballs,0))],by=c('match_id','innings','teams'))
allocODI <- allocODI[,.(added=sum(fifelse(tb>0,extra*balls/tb,0))),by=.(match_id,player)]
harmODI <- merge(copy(pmODI),allocODI,by=c('match_id','player'),all.x=TRUE)
harmODI[is.na(added),added:=0];harmODI[,runs_conceded:=runs_conceded+added]
decsODI <- sort(unique(harmODI$decade))
for(dec in decsODI) {
  lo <- hi <- dec;ref <- harmODI[decade==dec]
  while(uniqueN(ref$match_id)<100 && lo>min(decsODI)){lo <- lo-10L;ref <- harmODI[decade>=lo & decade<=hi]}
  while(uniqueN(ref$match_id)<100 && hi<max(decsODI)){hi <- hi+10L;ref <- harmODI[decade>=lo & decade<=hi]}
  econ <- function(p)p[,.(balls=sum(scorecard_balls),runs=sum(runs_conceded)),by=player][balls>=ball_min[['odis']],6*runs/balls]
  ec <- econ(ref)
  while(length(ec)<30 && lo>min(decsODI)){lo <- lo-10L;ref <- harmODI[decade>=lo & decade<=hi];ec <- econ(ref)}
  while(length(ec)<30 && hi<max(decsODI)){hi <- hi+10L;ref <- harmODI[decade>=lo & decade<=hi];ec <- econ(ref)}
  e <- as.numeric(quantile(ec,.75))
  divisorsI[[length(divisorsI)+1L]] <- data.table(comp='odis',pool='All countries',percentile=.75,decade=dec,lo,hi,e,
    players=length(ec),divisor=mean(e*ref$scorecard_balls/6-ref$runs_conceded),matches=uniqueN(ref$match_id),
    appearances=nrow(ref),variant='ODI extras harmonised')
}
divisorsI <- rbindlist(divisorsI);stopifnot(all(is.finite(divisorsI$divisor)),all(divisorsI$divisor>0))
divisorsI[,source:=ifelse(variant=='ODI extras harmonised','scripts/39_exposure_and_threshold_checks.R:187-232','scripts/30_whiteball_reference_checks.R:5-25')]
putI(divisorsI,'containment_divisors')
for(co in c('odis','t20is'))macroI(paste0(tagI[[co]],'MinimumDivisor'),divisorsI[comp==co,min(divisor)],3,
  'results/checks/containment_divisors.csv',paste(co,'minimum across all career reference windows, percentiles, country pools and applicable extras sensitivity'))
macroI('MinimumDivisor',min(divisorsI$divisor),3,'results/checks/containment_divisors.csv','Minimum signed containment normalising divisor across audited career variants')

a <- modelsI$tests;b <- basesI$tests;c <- a$career;s <- b$sw
groupsI <- list('Union prior pool'=c$prior_eligible,'Regular bowlers (2000 balls)'=c$scorecard_balls>=2000,
  'Bowling specialists'=c$role=='Bowling role',
  'Regular bowlers within 20 per cent of floor'=c$scorecard_balls>=2000 & s$m>=.8*b$wf & s$m<=1.2*b$wf)
varianceI <- rbindlist(lapply(names(groupsI),function(nm) {
  ok <- groupsI[[nm]];df <- pmax(0,s$n[ok]-1);samplevar <- s$ss[ok]/ifelse(df>0,df,NA_real_)
  fit <- fit_reml(s[ok])
  data.table(comp='tests',pool=nm,players=sum(ok),appearances=sum(s$n[ok]),residual_df=sum(df),
    within_player_variance=sum(s$ss[ok])/sum(df),median_player_variance=median(samplevar,na.rm=TRUE),
    q25_player_variance=as.numeric(quantile(samplevar,.25,na.rm=TRUE)),q75_player_variance=as.numeric(quantile(samplevar,.75,na.rm=TRUE)),
    reml_sigma2=fit$sigma2,floor=b$wf,source='data/analysis/analysis_tests.rds; scripts/analysis_common.R:38-74; scripts/classification_helpers.R:36-49')
}))
varianceI[,ratio_to_union:=within_player_variance/within_player_variance[pool=='Union prior pool']]
putI(varianceI,'test_bowling_variance')
macroI('TestsPooledWithinVariance',varianceI[pool=='Union prior pool',within_player_variance],3,
  'results/checks/test_bowling_variance.csv','sum within-player squares / sum(n-1), union prior pool')
macroI('TestsRegularWithinVariance',varianceI[pool=='Regular bowlers (2000 balls)',within_player_variance],3,
  'results/checks/test_bowling_variance.csv','sum within-player squares / sum(n-1), career balls >= 2000')
macroI('TestsRegularVarianceRatio',varianceI[pool=='Regular bowlers (2000 balls)',ratio_to_union],2,
  'results/checks/test_bowling_variance.csv','Regular / union pooled within-player variance')
macroI('TestsPooledRemlVariance',varianceI[pool=='Union prior pool',reml_sigma2],3,
  'results/checks/test_bowling_variance.csv','Baseline Gaussian REML sigma squared')
macroI('TestsRegularRemlVariance',varianceI[pool=='Regular bowlers (2000 balls)',reml_sigma2],3,
  'results/checks/test_bowling_variance.csv','Regular-bowler Gaussian REML sigma squared')

shakibindexI <- grep('Shakib Al Hasan',c$player,fixed=TRUE);stopifnot(length(shakibindexI)==1L)
shakibI <- rbindlist(lapply(c('Baseline posterior','No shrinkage, pooled residual SE','No shrinkage, own residual SE'),function(method) {
  i <- shakibindexI
  if(method=='Baseline posterior'){u <- b$q$q_bat[i];v <- b$q$q_bowl[i];sebat <- b$pb$sd[i];sebowl <- b$pw$sd[i]} else {
    sebat <- if(method=='No shrinkage, pooled residual SE')sqrt(b$fb$sigma2/b$sb$n[i]) else sqrt(b$sb$ss[i]/(b$sb$n[i]-1)/b$sb$n[i])
    sebowl <- if(method=='No shrinkage, pooled residual SE')sqrt(b$fw$sigma2/b$sw$n[i]) else sqrt(b$sw$ss[i]/(b$sw$n[i]-1)/b$sw$n[i])
    u <- pnorm((b$sb$m[i]-b$bf)/sebat);v <- pnorm((b$sw$m[i]-b$wf)/sebowl)
  }
  data.table(comp='tests',player=c$player[i],method,q_bat=u,q_bowl=v,q_both=u*v,lower=max(0,u+v-1),upper=min(u,v),
    se_bat=sebat,se_bowl=sebowl,observed_bat=b$sb$m[i],observed_bowl=b$sw$m[i],bat_floor=b$bf,bowl_floor=b$wf,
    source='results/extended/candidate_decomposition.csv; data/analysis/analysis_tests.rds; classification_base; Normal tails at fixed floors')
}))
putI(shakibI,'individual_tail_diagnostic')
for(methodName in c('No shrinkage, pooled residual SE','No shrinkage, own residual SE'))for(field in c('q_bowl','lower')) {
  macroI(paste0('Shakib',if(grepl('pooled',methodName))'NoShrink' else 'OwnVarianceNoShrink',if(field=='q_bowl')'Bowling' else 'Lower'),
    shakibI[method==methodName][[field]],3,'results/checks/individual_tail_diagnostic.csv',paste(methodName,field))
}

forecastI <- read_extended('forecast_inference');predictionI <- read_extended('forecast_predictions')
fsummaryI <- fteamsI <- list()
for(co in names(configs)) {
  fc <- readRDS(file.path(revision_dir,'data/analysis',paste0('forecast_',co,'.rds')))
  for(sp in unique(forecastI[comp==co,split])) {
    date <- as.IDate(if(co=='t20is'){if(sp=='Baseline')'2019-01-01' else '2016-01-01'}else{if(sp=='Baseline')'2010-01-01' else '2000-01-01'})
    for(sample in c('training','held out')) {
      z <- if(sample=='training')fc[horizon<date] else fc[landmark>=date]
      expected <- unique(forecastI[comp==co & split==sp,if(sample=='training')n_train else n_test])
      stopifnot(length(expected)==1L,nrow(z)==expected)
      if(sample=='held out') {
        saved <- unique(predictionI[comp==co & split==sp,.(player,entry_team)])
        stopifnot(setequal(z$player,saved$player),all(z$first_team==saved$entry_team[match(z$player,saved$player)]))
      }
      sizes <- z[,.(players=.N),by=.(entry_team=first_team)]
      fteamsI[[length(fteamsI)+1L]] <- cbind(data.table(comp=co,split=sp,sample),sizes)
      fsummaryI[[length(fsummaryI)+1L]] <- data.table(comp=co,split=sp,sample,players=nrow(z),teams=nrow(sizes),
        minimum=min(sizes$players),q25=as.numeric(quantile(sizes$players,.25)),median=median(sizes$players),
        q75=as.numeric(quantile(sizes$players,.75)),maximum=max(sizes$players),largest_share=max(sizes$players)/nrow(z),
        effective_teams=1/sum((sizes$players/nrow(z))^2),source=paste0('data/analysis/forecast_',co,'.rds; results/extended/forecast_predictions.csv; forecast_inference.csv'))
    }
  }
}
fsummaryI <- rbindlist(fsummaryI);fteamsI <- rbindlist(fteamsI)
putI(fsummaryI,'forecast_entry_teams');putI(fteamsI,'forecast_entry_team_sizes')
tabI(fsummaryI[,.(Competition=unname(comp_labels[comp]),Split=split,Sample=sample,N=players,Teams=teams,
  Smallest=minimum,Median=fmtI(median,1),Largest=maximum,`Largest per cent`=fmtI(100*largest_share,1))],
  'forecast_teams','Entry-team support in forecast samples',
  'Counts refer to the common forecast samples and are verified against saved inference and prediction files. Team size counts players. The CSV also reports the inverse sum of squared team shares. No few-cluster inference correction is implied by these descriptive counts.')
for(co in names(configs))for(sp in unique(fsummaryI[comp==co,split])) {
  x <- fsummaryI[comp==co & split==sp & sample=='held out']
  for(field in c('teams','minimum','maximum'))macroI(paste0(tagI[[co]],sp,'Forecast',switch(field,teams='Teams',minimum='SmallestTeam',maximum='LargestTeam')),
    x[[field]],0,'results/checks/forecast_entry_teams.csv',paste(co,sp,'held out',field))
}
cat('Text clarification quantities computed and traced.\n');flush.console()

# A compact set of additional prose macros; no row-by-row macro dump.
for(co in names(configs))for(pop in c('full','within dual')) {
  x <- rarityI[comp==co & pool=='All countries' & population==pop & currency==if(co %in% c('odis','t20is'))'Containment' else 'Wickets']
  for(field in c('observed','null_mean'))macroI(paste0(tagI[[co]],if(pop=='full')'Full' else 'Dual',if(field=='observed')'Raw' else 'RepairMean'),
    x[[field]],if(field=='observed')0 else 1,'results/checks/rarity_references.csv',paste(co,pop,'baseline currency',field))
}
for(co in c('odis','t20is')) {
  x <- rarityI[comp==co & pool=='All countries' & population=='full' & currency=='Wickets']
  for(field in c('observed','null_mean','lower_tail_p'))macroI(paste0(tagI[[co]],'Wickets',switch(field,observed='Raw',null_mean='RepairMean',lower_tail_p='P')),
    x[[field]],switch(field,observed=0,null_mean=1,lower_tail_p=4),'results/checks/rarity_references.csv',paste(co,'full wickets',field))
  x <- sharesI[comp==co & currency=='Containment p75' & qualifier=='posterior']
  macroI(paste0(tagI[[co]],'DualShareOne'),x$dual_share_one_nonpositive,0,'results/checks/share_scale.csv',paste(co,'evaluable dual-role share one from nonpositive net containment'))
}
for(cellName in c('match_match','innings_match','match_ball','innings_ball')) {
  x <- ratesI[comp=='tests' & cell==cellName]
  for(field in c('observed','null_mean'))macroI(paste0('TestsRate',gsub('_','',cellName),if(field=='observed')'Raw' else 'RepairMean'),
    x[[field]],if(field=='observed')0 else 1,'results/checks/rate_floors.csv',paste('tests',cellName,field))
}
stopifnot(length(macI)<150L,!anyDuplicated(names(macI)))
writeLines(sprintf('\\newcommand{\\%s}{%s}',names(macI),unlist(macI)),file.path(revision_dir,'paper/macros_classification_checks.tex'))
putI(rbindlist(provenanceI),'macro_provenance')

# Final inspection: reconcile partitions and production baselines, and check the
# generated table labels and current paired-block endpoints.
stopifnot(all(crossI[,sum(players)==unique(N),by=.(comp,measure)]$V1),
  all(crossI[,abs(sum(percent_evaluable)-100)<1e-10,by=.(comp,measure)]$V1),
  nrow(rarityI)==22L,nrow(ratesI)==25L,nrow(gatesI)==30L,nrow(sharesI)==30L,
  all(ratesI[order(comp,cell),observed-entrants+exits]==ratesI[cell=='match_match',observed][match(ratesI[order(comp,cell),comp],ratesI[cell=='match_match',comp])]),
  coverageI[stage=='Original pilot',sum(matches)]==63L,coverageI[stage=='Original pilot',sum(innings)]==190L,
  all(coverageI$team_run_discrepancies==0),all(coverageI$team_wicket_discrepancies==0))
baselineRarityI <- read_extended('rarity_reference')[variant=='Stratified' & type=='Raw means']
baselineNowI <- rarityI[pool=='All countries' & population=='full' &
  ((comp %in% c('odis','t20is') & currency=='Containment') | (!comp %in% c('odis','t20is') & currency=='Wickets'))]
stopifnot(all(baselineNowI$observed==baselineRarityI$observed[match(baselineNowI$comp,baselineRarityI$comp)]))
ownTablesI <- c('workload_raw','workload_posterior','rarity','rate_floors','eligibility_gates','share_scale','validation_audit','identity_exclusions','forecast_teams')
for(nm in ownTablesI) {
  lines <- readLines(file.path(revision_dir,'paper/tables',paste0('checks_',nm,'.tex')))
  stopifnot(!any(grepl('All-round role',lines,fixed=TRUE)),sum(grepl('\\begin{table}',lines,fixed=TRUE))==1,
    sum(grepl('\\end{table}',lines,fixed=TRUE))==1)
}
pairedI <- read_extended('marginal_player_probabilities')[grepl('^Paired block ',model)]
stopifnot(nrow(pairedI)>0L,all(pairedI$lower==pairedI$q_both),all(pairedI$upper==pairedI$q_both))
checksI <- data.table(check=c('Baseline Gaussian posterior reproduced','Complete workload partitions',
  'Native rates reproduce existing appendix','Reference means within six Monte Carlo SEs of exact expectations',
  'Fixed-rate entrants and exits reconcile','Original pilot totals reconcile','Identity totals reconcile to gate',
  'All containment divisors strictly positive','Paired endpoints equal direct joint frequencies',
  'Forecast sample sizes and held-out identities reproduced','New macro names letters only and fewer than 150',
  'New tables use Dual role'),status='PASS')
putI(checksI,'verification')
