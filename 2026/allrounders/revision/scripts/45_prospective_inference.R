# Measure forecast-error differences with paired entry-team resampling and training-sample
# refits. Estimate decade-adjusted later-output contrasts and decompose the wicket gap with
# exactly the same player weights, separating participation, bowling volume and wickets per
# ball.
# Paper exhibits: Main Table 5; Main Table 6; Main Figure 6; Main Figure 7; Appendix Table A35; Appendix Table A36; Appendix Table A37; Appendix Figure A2; Appendix Table A38; Appendix Table A39; Appendix Table A40; Appendix Table A43; Appendix Table A44
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - data/analysis/analysis_county.rds
#   - data/analysis/analysis_odis.rds
#   - data/analysis/analysis_sheffield.rds
#   - data/analysis/analysis_t20is.rds
#   - data/analysis/analysis_tests.rds
#   - data/analysis/forecast_county.rds
#   - data/analysis/forecast_odis.rds
#   - data/analysis/forecast_sheffield.rds
#   - data/analysis/forecast_t20is.rds
#   - data/analysis/forecast_tests.rds
#   - results/extended/appearance_margins.csv
#   - results/extended/forecast_inference.csv
#   - results/extended/matched_decomposition.csv
#   - results/extended/role_contrasts.csv
#   - scripts/25_prospective_comparisons.R
#   - scripts/table_style.R
#   - config/data_gate.json
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/appearance_margins.tex
#   - paper/tables/decomposition.tex
#   - paper/tables/decomposition_all.tex
#   - paper/tables/forecast_alternative.tex
#   - paper/tables/forecast_baseline.tex
#   - paper/tables/forecast_inference.tex
#   - paper/tables/matched_wicket_ratios.tex
#   - paper/tables/matched_wicket_ratios_all.tex
#   - paper/tables/predictive_brier.tex
#   - paper/tables/role_contrasts.tex
#   - results/extended/appearance_margins.csv
#   - results/extended/cohort_flow.csv
#   - results/extended/fig_forecast_differences.csv
#   - results/extended/fig_wicket_decomposition.csv
#   - results/extended/forecast_equivalence.csv
#   - results/extended/forecast_inference.csv
#   - results/extended/forecast_outer_bootstrap.csv
#   - results/extended/forecast_predictions.csv
#   - results/extended/forecast_warnings.csv
#   - results/extended/matched_decomposition.csv
#   - results/extended/matched_player_weights.csv
#   - results/extended/missing_average_audit.csv
#   - results/extended/role_cells.csv
#   - results/extended/role_contrasts.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: 480.78 seconds (8.0 minutes), recorded full run: 2,000 cluster draws, 399 training refits and 4,999 permutations. Display-only mode: under a minute.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

options(extended.functions.only=TRUE)
source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), '25_prospective_comparisons.R'))
options(extended.functions.only=NULL)
source(file.path(revision_dir,'scripts/table_style.R'))
set.seed(2412)
extended_results_dir<-file.path(results_dir,'extended');dir.create(extended_results_dir,showWarnings=FALSE)
# Write the supplied table as a named CSV in results/extended/; the caller determines whether it
# contains private rows.
out<-function(x,n)fwrite(x,file.path(extended_results_dir,paste0(n,'.csv')))
B<-2000L;Bouter<-399L;Rperm<-4999L
started<-proc.time()[3]
predictions<-losses<-outerrows<-changes<-missingrows<-equivalence<-list()
warning_counts<-integer()
gaps<-cells<-weights<-decomps<-marginrows<-indices<-cohortflow<-list()

# All feature transformations, including imputation and spline knots, are fitted
# anew to training records. The binary outcome floors remain the original target
# in the outer bootstrap, so refits compare predictions of the same event.
# Fit imputation and spline transformations on training players and apply those same
# transformations to held-out players.
prepare<-function(train,test) {
 S<-sum(train$bat_runs)/(sum(train$bat_runs)+sum(train$volume_bowl))
 med<-median(train$bat_average-train$bowling_average,na.rm=TRUE)
 # Apply training-fitted imputation and composition scaling to the supplied cohort and retain
 # separate missing-average indicators.
 clean<-function(d){d<-copy(d);raw<-d$bat_average-d$bowling_average
  d[,`:=`(rca=share/S,traditional_diff=ifelse(is.finite(raw),raw,med),
    average_missing=as.integer(!is.finite(raw)),bat_average_missing=as.integer(!is.finite(bat_average)),
    bowl_average_missing=as.integer(!is.finite(bowling_average)))];d}
 train<-clean(train);test<-clean(test);bd<-range(train$share);kn<-bd[1]+diff(bd)*c(1/3,2/3)
 list(train=train,test=test,S=S,bd=bd,kn=kn)
}
# Fit the requested forecast specifications on training records and return aligned held-out
# predictions, recording failed refits when allowed.
predict_models<-function(train,test,outcome,expo=TRUE,split_missing=TRUE,models=NULL,tolerant=FALSE) {
 z<-prepare(train,test);train<-z$train;test<-z$test;S<-z$S;bd<-z$bd;kn<-z$kn
 forms<-forecast_forms(kn,bd,S,split_missing)
 if(is.null(models))models<-c('training_mean',names(forms))
 failures<-setNames(rep('',length(models)),models)
 ans<-lapply(models,function(m)tryCatch(withCallingHandlers({
  if(m=='training_mean')return(rep(mean(train[[outcome]]),nrow(test)))
  f<-as.formula(paste(outcome,'~',forms[[m]],if(expo)forecast_exposure else ''))
  if(outcome=='future_dual')ridge_forecast(f,train,test) else as.numeric(predict(lm(f,data=train),newdata=test))
 },warning=function(w){
  key<-paste(outcome,m,conditionMessage(w),sep=' | ')
  warning_counts[key]<<-if(key%in%names(warning_counts))warning_counts[key]+1L else 1L
  invokeRestart('muffleWarning')
 }),error=function(e){if(!tolerant)stop(e);failures[m]<<-conditionMessage(e);rep(NA_real_,nrow(test))}));names(ans)<-models
 attr(ans,'failures')<-failures;ans
}
# Draw multinomial entry-team multiplicities with the supplied seed; return the ordered teams and
# resampling-weight matrix.
cluster_weights<-function(g,B,seed) {
 set.seed(seed);lev<-sort(unique(g));w<-rmultinom(B,length(lev),rep(1/length(lev),length(lev)))
 list(groups=lev,w=w)
}
# Aggregate squared errors by entry team and divide weighted error totals by weighted player
# counts for each resample.
weighted_loss<-function(errors,groups,w) {
 sums<-vapply(seq_len(ncol(errors)),function(j)as.numeric(rowsum(errors[,j],factor(groups,levels=sort(unique(groups))),reorder=TRUE)),numeric(nrow(w)))
 counts<-tabulate(match(groups,sort(unique(groups))),nrow(w))
 t(crossprod(sums,w))/as.vector(crossprod(counts,w))
}
# Return the 2.5th and 97.5th percentiles of finite resampled values; return missing limits when
# no draw is valid.
qci<-function(x)if(any(is.finite(x)))quantile(x[is.finite(x)],c(.025,.975),names=FALSE)else c(NA_real_,NA_real_)

# Exact OLS decade weights; single-role decades have zero identifying weight.
# Return player weights proportional to n1*n0/(n1+n0) within decade so the weighted role gap
# equals decade-adjusted OLS.
matched_weights<-function(d,mult=rep(1,nrow(d))) {
 z<-data.table(dec=d$index_decade,g=d$ar,m=mult)
 nn<-z[,.(n=sum(m)),by=.(dec,g)]
 wide<-dcast(nn,dec~g,value.var='n',fill=0)
 if(!all(c('0','1')%in%names(wide)))return(rep(NA_real_,nrow(d)))
 # Overlap decades receive weight n1*n0/(n1+n0); dividing by each role cell size reproduces the
 # adjusted OLS coefficient.
 wide[,h:=ifelse(`0`+`1`>0,`0`*`1`/(`0`+`1`),0)]
 if(sum(wide$h)<=0)return(rep(NA_real_,nrow(d)))
 h<-wide$h[match(d$index_decade,wide$dec)]/sum(wide$h)
 ng<-nn$n[match(paste(d$index_decade,d$ar),paste(nn$dec,nn$g))]
 ifelse(ng>0,h*mult/ng,0)
}
orders<-rbind(c(1,2,3),c(1,3,2),c(2,1,3),c(2,3,1),c(3,1,2),c(3,2,1))
# Return each margin's contribution to the product difference by averaging all six replacement
# orders between the two groups.
shapley<-function(a,b){v<-numeric(3)
 for(j in seq_len(6)){x<-b;for(k in orders[j,]){before<-prod(x);x[k]<-a[k];v[k]<-v[k]+(prod(x)-before)/6}}
 v
}
# Use matched-player or pooled-appearance weights to factor the wicket gap into participation,
# conditional balls and wickets per ball.
decompose<-function(d,mult=rep(1,nrow(d)),weighting='Matched player') {
 aw<-if(weighting=='Matched player')matched_weights(d,mult)else mult*d$future_matches
 if(any(!is.finite(aw)))return(rep(NA_real_,14))
 f<-lapply(0:1,function(g){ii<-d$ar==g;w<-aw[ii];x<-d[ii]
  if(sum(w)<=0)return(rep(NA_real_,3))
  w<-w/sum(w);p<-sum(w*x$future_bowl_matches/x$future_matches)
  balls<-sum(w*x$future_ball/x$future_matches);q<-sum(w*x$future_wickets/x$future_matches)
  c(p,balls/p,q/balls)})
 delta<-prod(f[[2]])-prod(f[[1]]);s<-shapley(f[[2]],f[[1]])
 c(delta,s,workload_share=sum(s[1:2])/delta,f[[2]]/f[[1]],f[[2]],f[[1]])
}
dn<-c('gap','participation_contribution','balls_contribution','rate_contribution','workload_share',
 'participation_ratio','balls_ratio','rate_ratio','dual_participation','dual_balls','dual_rate',
 'reference_participation','reference_balls','reference_rate')

if (!identical(Sys.getenv('ALLROUNDERS_EXHIBITS_ONLY'),'1')) {
# Apply the same analysis to each competition, retaining its own population and specialist
# reference groups.
for(co in names(configs)) {
 cat(co,'loading and verifying inputs\n');flush.console()
 a<-readRDS(file.path(revision_dir,'data/analysis',paste0('analysis_',co,'.rds')))
 fc<-readRDS(file.path(revision_dir,'data/analysis',paste0('forecast_',co,'.rds')))
 allc<-prospective_landmarks(a,co)
 chk<-merge(allc,fc,by='player',suffixes=c('_all','_cached'))
 for(v in c('future_matches','future_runs','future_wickets','future_ball','future_bowl_matches'))
  stopifnot(all(chk[[paste0(v,'_all')]]==chk[[paste0(v,'_cached')]]))
 stopifnot(all(as.character(chk$role_all)==as.character(chk$role_cached)))
 p<-copy(a$pm);setorder(p,player,start_date,match_id);p[,seq30:=seq_len(.N),by=player]
 ex<-merge(p[seq30<=30,.(player,start_date)],fc[,.(player,landmark)],by='player')[,.(recent_apps=sum(start_date>landmark-365L)),by=player]
 if('recent_apps'%in%names(fc))fc[,recent_apps:=NULL]
 fc<-merge(fc,ex,by='player');fc[,days_to_landmark:=as.numeric(landmark-first_date)+1]
 fc[,`:=`(early_runs_annual=bat_runs/(pmax(days_to_landmark,365.25)/365.25),early_wkts_annual=wickets/(pmax(days_to_landmark,365.25)/365.25))]
 raw<-fc$bat_average-fc$bowling_average
 missingrows[[co]]<-fc[,.(n=.N),by=.(partition,bat_missing=!is.finite(bat_average),bowl_missing=!is.finite(bowling_average))][,comp:=co]
 # Use both chronological cutoffs to check whether forecast comparisons depend on a particular
 # training/evaluation split.
 for(sp in c('Baseline','Alternative')) {
  date<-as.IDate(if(co=='t20is'){if(sp=='Baseline')'2019-01-01'else'2016-01-01'}else{if(sp=='Baseline')'2010-01-01'else'2000-01-01'})
  tr<-copy(fc[horizon<date]);te<-copy(fc[landmark>=date])
  if(nrow(tr)<40 || nrow(te)<30)next
  stopifnot(max(tr$horizon)<min(te$landmark))
  bf<-safe_q(tr[role=='Batting role',future_bat_annual]);wf<-safe_q(tr[role=='Bowling role',future_bowl_annual])
  binary<-is.finite(bf)&&is.finite(wf)&&bf>0&&wf>0
  if(binary){tr[,future_dual:=as.integer(future_bat_annual>=bf & future_bowl_annual>=wf)];te[,future_dual:=as.integer(future_bat_annual>=bf & future_bowl_annual>=wf)]}
  for(oc in c('future_bat_annual','future_bowl_annual',if(binary)'future_dual')) {
   pr<-predict_models(tr,te,oc);mat<-do.call(cbind,pr);err<-(mat-te[[oc]])^2
   stopifnot(all(is.finite(mat)),max(abs(pr$share-pr$rca))<1e-6)
   equivalence[[length(equivalence)+1L]]<-data.table(comp=co,split=sp,outcome=oc,max_difference=max(abs(pr$share-pr$rca)))
   base<-which(colnames(mat)=='exposure_only');mse<-colMeans(err);rmse<-sqrt(mse)
   # Resample the same held-out entry teams for every model so uncertainty concerns paired losses
   # on identical players.
   cw<-cluster_weights(te$first_team,B,2412L+match(co,names(configs))*100L+match(sp,c('Baseline','Alternative')))
   bs<-weighted_loss(err,te$first_team,cw$w)
   for(m in names(pr)) {
    j<-match(m,names(pr));delta<-sqrt(bs[,j])-sqrt(bs[,base]);pct<-100*delta/sqrt(bs[,base]);ld<-bs[,j]-bs[,base]
    obs<-mse[j]-mse[base]
    # Two-sided, null-centred paired cluster bootstrap of mean loss difference.
    pv<-if(m=='exposure_only')NA_real_ else (1+sum(abs(ld-obs)>=abs(obs)))/(B+1)
    losses[[length(losses)+1L]]<-data.table(comp=co,split=sp,outcome=oc,model=m,n_train=nrow(tr),n_test=nrow(te),clusters=length(cw$groups),
     rmse=rmse[j],brier=if(oc=='future_dual')mse[j]else NA_real_,delta_rmse=rmse[j]-rmse[base],lower=qci(delta)[1],upper=qci(delta)[2],
     pct_delta=100*(rmse[j]/rmse[base]-1),pct_lower=qci(pct)[1],pct_upper=qci(pct)[2],loss_difference=obs,loss_lower=qci(ld)[1],loss_upper=qci(ld)[2],
     p=pv,p_mc_se=if(is.finite(pv))sqrt(pv*(1-pv)/(B+1))else NA_real_,replicates=B,bat_floor=if(oc=='future_dual')bf else NA_real_,bowl_floor=if(oc=='future_dual')wf else NA_real_)
    predictions[[length(predictions)+1L]]<-data.table(comp=co,split=sp,outcome=oc,model=m,player=te$player,entry_team=te$first_team,
     landmark=te$landmark,observed=te[[oc]],prediction=pr[[m]],squared_error=err[,j],paired_loss=err[,j]-err[,base])
   }
   # Outer sensitivity refits on resampled training entry teams and independently
   # resamples test entry teams. This is uncertainty in the fitted forecast too.
   if(sp=='Baseline') {
    mods<-setdiff(names(pr),'rca');ob<-matrix(NA_real_,Bouter,length(mods));colnames(ob)<-mods
    teams<-sort(unique(tr$first_team));fail<-matrix('',Bouter,length(mods),dimnames=list(NULL,mods))
    for(b in seq_len(Bouter)) {
     set.seed(2412L+100000L*match(co,names(configs))+b)
     sampled<-sample(teams,length(teams),TRUE);trb<-tr[unlist(lapply(sampled,function(g)which(tr$first_team==g)))]
     tw<-tabulate(sample.int(length(cw$groups),length(cw$groups),TRUE),length(cw$groups))[match(te$first_team,cw$groups)]
     pb<-predict_models(trb,te,oc,models=mods,tolerant=TRUE);fail[b,]<-attr(pb,'failures')
     eb<-(do.call(cbind,pb)-te[[oc]])^2;v<-sqrt(colSums(eb*tw)/sum(tw));ob[b,]<-v-v['exposure_only']
    }
    for(m in mods)outerrows[[length(outerrows)+1L]]<-data.table(comp=co,outcome=oc,model=m,delta_rmse=rmse[m]-rmse['exposure_only'],lower=qci(ob[,m])[1],upper=qci(ob[,m])[2],replicates=Bouter,valid=sum(is.finite(ob[,m])),failed_fits=sum(nzchar(fail[,m])),failure_reason=paste(unique(fail[nzchar(fail[,m]),m]),collapse=' | '),tail_probability_mc_se=sqrt(.025*.975/sum(is.finite(ob[,m]))))
   }
   cat(co,sp,oc,'forecast inference complete\n');flush.console()
  }
 }

 # Table 4 and appendix margins: all completed landmarks need no currency inputs.
 # Compare held-out and all completed landmarks; condition rate comparisons on subsequent play in
 # each cohort.
 for(cohort in c('Held-out','All completed')) {
  d<-if(cohort=='Held-out')copy(fc[partition=='test' & future_matches>0])else copy(allc[future_matches>0])
  d[,`:=`(index_decade=10L*(index_year%/%10L),bat_future_per_match=future_runs/future_matches,bowl_future_per_match=future_wickets/future_matches)]
  cohortflow[[length(cohortflow)+1L]]<-data.table(comp=co,cohort,completed_landmarks=if(cohort=='Held-out')nrow(fc[partition=='test'])else nrow(allc),with_later_play=nrow(d),dual_with_later_play=sum(d$role=='All-round role'),currency_excluded=if(cohort=='All completed')nrow(allc)-nrow(fc)else 0)
  for(disc in c('bat','bowl')) {
   ref<-if(disc=='bat')'Batting role'else'Bowling role';oc<-paste0(disc,'_future_per_match')
   dd<-copy(d[role%in%c('All-round role',ref)]);dd[,ar:=as.integer(role=='All-round role')]
   cells[[length(cells)+1L]]<-dd[,.(n=.N,mean=mean(get(oc))),by=.(index_decade,role)][,`:=`(comp=co,cohort=cohort,discipline=disc)]
   f<-lm(as.formula(paste(oc,'~ ar + factor(index_decade)')),data=dd)
   ct<-as.data.table(clubSandwich::coef_test(f,vcov='CR2',cluster=dd$first_team,test='Satterthwaite'))[Coef=='ar']
   aw<-matched_weights(dd);contrast<-sum(aw*dd[[oc]]*ifelse(dd$ar==1,1,-1))
   stopifnot(abs(contrast-coef(f)['ar'])<1e-8)
   loo<-vapply(dd[ar==1,player],function(pl)coef(lm(formula(f),data=dd[player!=pl]))['ar'],numeric(1))
   # Exact coefficient after within-decade permutation: residualise both variables.
   decrows<-split(seq_len(nrow(dd)),dd$index_decade);arres<-dd$ar-ave(dd$ar,dd$index_decade)
   yr<-dd[[oc]]-ave(dd[[oc]],dd$index_decade);den<-sum(arres^2)
   perm<-vapply(seq_len(Rperm),function(b){set.seed(2412L+b);ap<-dd$ar
    for(ii in decrows)ap[ii]<-dd$ar[ii][sample.int(length(ii))]
    sum(ap*yr)/den},numeric(1))
   rp<-(1+sum(abs(perm)>=abs(contrast)))/(Rperm+1)
   crit<-qt(.975,ct$df_Satt)
   # Return two-sided noncentral-t rejection probability at the fitted degrees of freedom for a
   # proposed standardised effect.
   power<-function(ncp)pt(-crit,ct$df_Satt,ncp=ncp)+pt(crit,ct$df_Satt,ncp=ncp,lower.tail=FALSE)
   mde<-uniroot(function(ncp)power(ncp)-.8,c(0,100))$root*ct$SE
   gaps[[length(gaps)+1L]]<-data.table(comp=co,cohort,discipline=disc,n=nrow(dd),dual_n=sum(dd$ar),reference_n=sum(dd$ar==0),clusters=uniqueN(dd$first_team),
    difference=contrast,se=ct$SE,df=ct$df_Satt,lower=ct$beta-crit*ct$SE,upper=ct$beta+crit*ct$SE,p=ct$p_Satt,
    loo_min=min(loo),loo_max=max(loo),randomisation_p=rp,randomisation_mc_se=sqrt(rp*(1-rp)/(Rperm+1)),permutations=Rperm,mde_eighty=mde,
    planned_estimable=sum(dd$ar)>=5 && sum(dd$ar==0)>=5,matching_error=abs(contrast-coef(f)['ar']))
   if(disc!='bowl')next
   weights[[length(weights)+1L]]<-dd[,.(comp=co,cohort,player,entry_team=first_team,index_decade,role,weight=aw,rate=get(oc))]
   # Resample first teams, then recompute identifying decade and player weights.
   cw<-cluster_weights(dd$first_team,B,2412L+match(co,names(configs))*10L+match(cohort,c('Held-out','All completed')))
   # Recompute both weighting schemes in every team resample. Only matched weights reproduce the
   # decade-adjusted role contrast.
   for(wt in c('Matched player','Appearance-pooled')) {
    est<-decompose(dd,weighting=wt);names(est)<-dn
    stopifnot(abs(sum(est[2:4])-est[1])<1e-10)
    if(wt=='Matched player')stopifnot(abs(est[1]-contrast)<1e-8)
    bs<-vapply(seq_len(B),function(b)decompose(dd,cw$w[match(dd$first_team,cw$groups),b],wt),numeric(14))
    for(k in seq_along(dn))decomps[[length(decomps)+1L]]<-data.table(comp=co,cohort,weighting=wt,measure=dn[k],estimate=est[k],lower=qci(bs[k,])[1],upper=qci(bs[k,])[2],valid=sum(is.finite(bs[k,])),replicates=B)
   }
  }
  for(rr in c('All-round role','Batting role','Bowling role')) {
   x<-d[role==rr]
   marginrows[[length(marginrows)+1L]]<-data.table(comp=co,cohort,role=rr,n=nrow(x),participation=sum(x$future_bowl_matches)/sum(x$future_matches),balls_conditional=sum(x$future_ball)/sum(x$future_bowl_matches),wickets_per_ball=sum(x$future_wickets)/sum(x$future_ball),wickets_per_match=sum(x$future_wickets)/sum(x$future_matches),bat_per_match=sum(x$future_runs)/sum(x$future_matches))
  }
  cat(co,cohort,'role contrasts and matched decomposition complete\n');flush.console()
 }
}

# Collect the comparisons and adjust the specified hypothesis families; equivalent share and RCA
# predictions count once.
loss<-rbindlist(losses);loss[,p_holm:=NA_real_]
# Share and RCA are one specification. Training mean is a benchmark, not a label.
loss[model%in%c('workload','traditional','share','continuous'),p_holm:=p.adjust(p,'holm'),by=.(comp,split,outcome)]
loss[model=='rca',p_holm:=loss[model=='share',p_holm]]
gap<-rbindlist(gaps);gap[,p_holm:=p.adjust(ifelse(planned_estimable,p,NA_real_),'holm',n=10),by=cohort]
gap[,randomisation_holm:=p.adjust(randomisation_p,'holm',n=10),by=cohort]
dc<-rbindlist(decomps);mr<-rbindlist(marginrows)
out(rbindlist(predictions),'forecast_predictions');out(loss,'forecast_inference');out(rbindlist(outerrows),'forecast_outer_bootstrap')
out(rbindlist(missingrows),'missing_average_audit');out(rbindlist(equivalence),'forecast_equivalence')
out(gap,'role_contrasts');out(rbindlist(cells),'role_cells');out(rbindlist(weights),'matched_player_weights')
out(dc,'matched_decomposition');out(mr,'appearance_margins');out(rbindlist(cohortflow),'cohort_flow')
out(data.table(warning=names(warning_counts),count=as.integer(warning_counts)),'forecast_warnings')
out(loss[model%in%c('workload','traditional','share','continuous')],'fig_forecast_differences')
out(dc[measure%in%dn[2:4]],'fig_wicket_decomposition')
} else {
 loss<-read_csv(file.path(extended_results_dir,'forecast_inference.csv'));gap<-read_csv(file.path(extended_results_dir,'role_contrasts.csv'))
 dc<-read_csv(file.path(extended_results_dir,'matched_decomposition.csv'));mr<-read_csv(file.path(extended_results_dir,'appearance_margins.csv'))
}

# Format input numbers at the requested display precision without changing the stored estimates.
fmt<-function(x,d=2)ifelse(is.finite(x),formatC(x,format='f',digits=d),'--')
# Format a p-value to three decimals, displaying values below 0.001 with an inequality.
fp<-function(x)ifelse(is.finite(x)&x<.001,'$<0.001$',fmt(x,3))
# Format lower and upper limits as a bracketed interval at the requested decimal precision.
ci<-function(l,u,d=2)paste0('[',fmt(l,d),', ',fmt(u,d),']')
# Use both chronological cutoffs to check whether forecast comparisons depend on a particular
# training/evaluation split.
for(sp in c('Baseline','Alternative')) {
 tab<-dcast(loss[split==sp & outcome!='future_dual'],comp+outcome~model,value.var='rmse')
 tab[,competition_order:=match(comp,names(configs))];setorder(tab,competition_order,outcome)
 tex_table(tab[,.(Competition=comp_labels[comp],Outcome=ifelse(outcome=='future_bat_annual','Runs/year','Wickets/year'),Mean=fmt(training_mean,1),Exposure=fmt(exposure_only,1),Role=fmt(workload,1),Average=fmt(traditional,1),Share=fmt(share,1),Separate=fmt(continuous,1))],paste0('forecast_',tolower(sp)),paste(sp,'chronological forecast errors'),paste0('tab:extendedforecast',tolower(sp)),
  'Root mean squared errors. Mean is the training mean. Other specifications include the four common exposure predictors. Average models have separate batting- and bowling-average missing flags. Share and RCA predictions coincide.')
}
tex_table(loss[split=='Baseline' & model%in%c('workload','traditional','share','continuous') & outcome!='future_dual',.(Competition=comp_labels[comp],Outcome=ifelse(outcome=='future_bat_annual','Runs','Wickets'),Model=model,Change=fmt(pct_delta,2),`95% interval`=ci(pct_lower,pct_upper),`Holm p`=fp(p_holm))],
 'forecast_inference','Paired changes in held-out forecast error','tab:extendedforecastinference','Percentage RMSE change relative to exposure alone; negative favours the added predictors. Intervals use 2,000 entry-team resamples of paired errors. Two-sided null-centred bootstrap p-values concern squared-error differences; Holm adjustment is within format, outcome and split across four distinct competing specifications.')
tab<-dcast(loss[split=='Baseline' & outcome=='future_dual'],comp~model,value.var='brier')
 tab<-tab[match(intersect(names(configs),tab$comp),comp)]
tex_table(tab[,.(Competition=comp_labels[comp],Mean=fmt(training_mean,3),Exposure=fmt(exposure_only,3),Role=fmt(workload,3),Average=fmt(traditional,3),Share=fmt(share,3),Separate=fmt(continuous,3))],'predictive_brier','Future dual-output Brier scores with shared exposure predictors','tab:extendedbrier','Training-only target floors and ridge penalty one. T20I specialist training pools are too small. All slopes except the intercept are standardised and penalised.')
tex_table(gap[,.(Competition=comp_labels[comp],Cohort=cohort,Outcome=discipline,Dual=dual_n,Reference=reference_n,Gap=fmt(difference),`95% CI`=ci(lower,upper),`RI p`=fp(randomisation_p),MDE=fmt(mde_eighty))],'role_contrasts','Later output at all completed and held-out landmarks','tab:extendedgaps','Completed appearance landmarks with subsequent play; dual role relative to batting specialists for runs and bowling specialists for wickets. Outcomes are per match. Decade-adjusted OLS with CR2 entry-team intervals. RI permutes roles within landmark decade (4,999 draws); its exchangeability null is descriptive, not causal. MDE is the minimum detectable effect at two-sided 80 per cent power and 5 per cent size under a noncentral t approximation using the fitted CR2 standard error and degrees of freedom. Held-out T20Is have only three dual players. The permutations shuffle players individually and do not preserve entry-team clusters. Holm adjustment applies to the CR2 p-values, with family size ten.')
tex_table(mr[role%in%c('All-round role','Bowling role'),.(Competition=comp_labels[comp],Cohort=cohort,Role=sub('All-round role','Dual role',as.character(role),fixed=TRUE),N=n,Participation=fmt(participation),Balls=fmt(balls_conditional,1),`Wickets/ball`=fmt(wickets_per_ball,3),`Wickets/match`=fmt(wickets_per_match))],'appearance_margins','Appearance-pooled later bowling margins','tab:extendedmargins','Sensitivity weighting: ratios of group totals, conditional on subsequent play. These are not the weights of the decade-adjusted role contrast.')
for(cc in c('Held-out','All completed')) {
 suffix<-if(cc=='Held-out')''else'_all'
 labels<-setNames(c('Wicket gap','Participation','Balls per used match','Wickets per ball','Workload share'),dn[1:5])
 tex_table(dc[cohort==cc & weighting=='Matched player' & measure%in%dn[1:5],.(Competition=comp_labels[comp],Measure=labels[measure],Estimate=fmt(estimate,3),`95% CI`=ci(lower,upper,3),Valid=valid)],paste0('decomposition',suffix),paste(cc,'matched-weight Shapley decomposition'),paste0('tab:extendeddecomposition',gsub('_','',suffix)),'The gap equals the decade-adjusted wickets coefficient. Contributions average the six orders of replacing participation, balls per bowled match and wickets per ball. Workload share is the sum of the first two contributions divided by the gap. Entry-team resampling recomputes the decade weights; invalid draws are excluded and counted.')
 tex_table(dc[cohort==cc & measure%in%c('participation_ratio','balls_ratio','rate_ratio'),.(Competition=comp_labels[comp],Weighting=ifelse(weighting=='Matched player','Matched','Pooled'),Margin=sub('_ratio','',measure),Ratio=fmt(estimate),`95% CI`=ci(lower,upper),Valid=valid)],paste0('matched_wicket_ratios',suffix),paste(cc,'dual-to-bowling-role ratios'),paste0('tab:extendedratios',gsub('_','',suffix)),'Two thousand entry-team resamples. Ratios use matched decade/player weights or pooled appearances as labelled. Players must have subsequent play; the held-out T20I dual group has three players.')
}

