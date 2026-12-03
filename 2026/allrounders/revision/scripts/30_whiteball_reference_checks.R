# Rebuild limited-overs containment scales under alternative economy percentiles and
# reference-country pools. Refit the specialist floors and priors as well as the currency so
# the comparison uses a coherent reference population.
# Paper exhibits: Main Table 2; Appendix Table A23
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_t20is.rds
#   - scripts/analysis_common.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - results/whiteball_reference_cells.csv
#   - results/whiteball_reference_sensitivity.csv
# Run order: run_replication.R source / licensed; position and arguments are fixed in config/run_order.csv.
# Run time: No elapsed timer is retained for this source-stage module; allow several minutes from local prepared inputs (estimate).
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'analysis_common.R'))
require_data_gate('output uncertainty')
countries<-c('Afghanistan','Australia','Bangladesh','England','India','Ireland','New Zealand','Pakistan','South Africa','Sri Lanka','West Indies','Zimbabwe')
# Rebuild competition and country-pool economy references, era scales, specialist floors and
# posteriors at the supplied percentile.
rebuild_whiteball_reference <- function(comp,pool='All countries',q=.75) {
 refs<-list()
 a<-readRDS(file.path(revision_dir,'data/analysis',paste0('analysis_',comp,'.rds')));p<-a$pm
 if(pool!='All countries')p<-p[team%in%countries]
 b<-merge(a$batting,p[,.(player,match_id)],by=c('player','match_id'))
 c<-career_summary(p,b);c[,role:=roles(.SD,bmin=ball_min[[comp]])];c[,`:=`(evaluable=innings_batted>=20 &(wickets>=20|scorecard_balls>=500),prior_eligible=innings_batted>=20|scorecard_balls>=ball_min[[comp]])]
 decs<-sort(unique(p$decade))
 # Build each decade reference from enough matches and exposed bowlers, extending to neighbouring
 # decades when the local pool is too small.
 for(dec in decs) {
  lo<-hi<-dec;z<-p[decade==dec]
  ec<-z[,.(balls=sum(scorecard_balls),runs=sum(runs_conceded)),by=player][balls>=ball_min[[comp]],6*runs/balls]
  while((uniqueN(z$match_id)<100|length(ec)<30)&lo>min(decs)){lo<-lo-10;z<-p[decade>=lo&decade<=hi];ec<-z[,.(balls=sum(scorecard_balls),runs=sum(runs_conceded)),by=player][balls>=ball_min[[comp]],6*runs/balls]}
  while((uniqueN(z$match_id)<100|length(ec)<30)&hi<max(decs)){hi<-hi+10;z<-p[decade>=lo&decade<=hi];ec<-z[,.(balls=sum(scorecard_balls),runs=sum(runs_conceded)),by=player][balls>=ball_min[[comp]],6*runs/balls]}
  e<-as.numeric(quantile(ec,q));mb<-mean(z$bat_runs);mw<-mean(e*z$scorecard_balls/6-z$runs_conceded)
  stopifnot(mw>0,mb>0)
  wicket_scale<-mean(z$wickets)
  p[decade==dec,`:=`(y_bat=bat_runs/mb,y_bowl=(e*scorecard_balls/6-runs_conceded)/mw,y_wickets=wickets/wicket_scale,bowl_value=e*scorecard_balls/6-runs_conceded)]
  refs[[length(refs)+1L]]<-data.table(comp,pool,percentile=q,decade=dec,lo,hi,e,players=length(ec))
 }
 means<-p[,.(bat_standardised=mean(y_bat),bowl_standardised=mean(y_bowl)),by=player];c<-merge(c,means,by='player')
 setkey(c,player)
 list(pm=p,career=c,batting=b,comp=comp,reference=rbindlist(refs))
}
if(!isTRUE(getOption('extended.functions.only'))) {
out<-list();refs<-list()
for(comp in c('odis','t20is'))for(pool in c('All countries','Fixed twelve-country subset'))for(q in c(.65,.75,.85)) {
 a<-rebuild_whiteball_reference(comp,pool,q);p<-a$pm;c<-a$career
 refs[[length(refs)+1L]]<-a$reference
 sb<-suff(p,'y_bat');sw<-suff(p,'y_bowl');setkey(c,player);setkey(sb,player);setkey(sw,player)
 fb<-fit_reml(sb[c$prior_eligible]);fw<-fit_reml(sw[c$prior_eligible]);pb<-posterior(sb,fb);pw<-posterior(sw,fw)
 bf<-safe_q(c[role=='Batting role',bat_standardised]);wf<-safe_q(c[role=='Bowling role',bowl_standardised]);u<-pnorm((pb$mean-bf)/pb$sd);v<-pnorm((pw$mean-wf)/pw$sd)
 out[[length(out)+1L]]<-data.table(comp,pool,percentile=q,players=nrow(c),evaluable=sum(c$evaluable),workload=sum(c$role=='All-round role'),independent=sum(c$evaluable &u*v>=.5),certain=sum(c$evaluable&pmax(0,u+v-1)>=.5),possible=sum(c$evaluable&pmin(u,v)>=.5),expected=sum((u*v)[c$evaluable]),bat_floor=bf,bowl_floor=wf)
 cat(comp,pool,q,'recomputed\n')
}
put(rbindlist(out),'whiteball_reference_sensitivity');put(rbindlist(refs),'whiteball_reference_cells')
}
