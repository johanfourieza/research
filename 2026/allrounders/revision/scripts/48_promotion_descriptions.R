# Estimate first-Test cumulative incidence among entrants still uncapped at the two-year
# landmark. Use the same entry-team resamples for role-specific risks and their difference, and
# retain overlap and proportional-hazards checks as descriptive diagnostics.
# Paper exhibits: Main Table 7; Main Table 8; Appendix Table A45; Appendix Table A46; Appendix Table A47; Appendix Table A48; Appendix Table A49; Appendix Table A50
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - config/data_gate.json
#   - data/analysis/player_match_tests.rds
#   - data/analysis/promotion.rds
#   - data/corrected/source_county.rds
#   - data/corrected/source_sheffield.rds
#   - results/promotion_adjustment_sequence.csv
#   - results/promotion_cox.csv
#   - results/promotion_ph_diagnostics.csv
#   - results/sensitivity_transition_support_refit.csv
#   - scripts/27_promotion_analysis.R
#   - scripts/analysis_common.R
#   - scripts/promotion_helpers.R
#   - scripts/table_style.R
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/promotion_adjustment.tex
#   - paper/tables/promotion_cox_diagnostic.tex
#   - paper/tables/promotion_descriptive.tex
#   - paper/tables/promotion_overlap.tex
#   - paper/tables/promotion_overlap_limits.tex
#   - paper/tables/promotion_periods.tex
#   - paper/tables/promotion_ph.tex
#   - paper/tables/promotion_support.tex
#   - results/extended/fig_promotion_landmark_risks.csv
#   - results/extended/fig_promotion_overlap.csv
#   - results/extended/promotion_adjustment_diagnostic.csv
#   - results/extended/promotion_cox_diagnostic.csv
#   - results/extended/promotion_destination_sensitivity.csv
#   - results/extended/promotion_extended_mortality_audit.csv
#   - results/extended/promotion_landmark_differences.csv
#   - results/extended/promotion_landmark_risks.csv
#   - results/extended/promotion_overlap.csv
#   - results/extended/promotion_overlap_limits.csv
#   - results/extended/promotion_overlap_margins.csv
#   - results/extended/promotion_overlap_medians.csv
#   - results/extended/promotion_period_hazards.csv
#   - results/extended/promotion_period_mortality_sensitivity.csv
#   - results/extended/promotion_ph_diagnostic.csv
#   - results/extended/promotion_reproduction.csv
#   - results/extended/promotion_support_diagnostic.csv
# Run order: run_replication.R licensed; position and arguments are fixed in config/run_order.csv.
# Run time: 79.57 seconds (1.3 minutes), recorded full run including 1,000,000 county landmark draws and 20,000 destination-sensitivity draws.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

source(file.path(dirname(sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))])), 'analysis_common.R'))
source(file.path(revision_dir,'scripts/promotion_helpers.R'))
source(file.path(revision_dir,'scripts/table_style.R'))
suppressPackageStartupMessages(library(survival))
require_data_gate('domestic-to-Test observed transitions');set.seed(2412)
extended_results_dir<-file.path(results_dir,'extended');dir.create(extended_results_dir,showWarnings=FALSE)
# Write the supplied table as a named CSV in results/extended/; the caller determines whether it
# contains private rows.
out<-function(x,n)fwrite(x,file.path(extended_results_dir,paste0(n,'.csv')))
started<-proc.time()[3]
pm<-readRDS(file.path(revision_dir,'data/analysis/promotion.rds'))
risk<-copy(pm$risk);land<-copy(pm$landmark);entry<-copy(pm$entry)
risk[,len:=elapsed_stop-tstart]
stopifnot(all(land$follow==anniversary_time(land$landmark,land$end,land$horizon,1096)))
# Load the actual production Cox and calendar functions without executing their
# data-writing top-level analyses. Nothing is refitted with a substitute model.
# Parse a named production script and evaluate exactly one requested function definition without
# executing its analysis blocks.
load_function<-function(script,name) {
 ee<-parse(file.path(revision_dir,'scripts',script))
 ix<-vapply(ee,function(e)is.call(e)&&identical(e[[1]],as.name('<-'))&&identical(e[[2]],as.name(name)),logical(1))
 stopifnot(sum(ix)==1L);eval(ee[[which(ix)]],envir=.GlobalEnv)
}
# add_years and anniversary_time come from promotion_helpers.R.
load_function('27_promotion_analysis.R','fit_one')
load_function('27_promotion_analysis.R','cif')

# Marginal 5th--95th percentile boxes reproduce 39; they pool intervals in time,
# and therefore do not establish joint overlap within individual risk sets.
covs<-c('past_matches','bat_rate','wicket_rate');boxes<-overlap<-medians<-marginal_overlap<-list()
# Return whether each history lies inside every marginal support limit; this is a box diagnostic
# rather than joint risk-set overlap.
inside<-function(x,box)Reduce(`&`,lapply(covs,function(v)x[[v]]>=box[1,v]&x[[v]]<=box[2,v]))
trim<-list()
for(co in c('county','sheffield')) {
 r<-risk[entry_comp==co]
 for(ref in c('Batting role','Bowling role')) {
  box<-sapply(covs,function(v)quantile(r[role==ref][[v]],c(.05,.95),names=FALSE))
  boxes[[length(boxes)+1L]]<-data.table(comp=co,reference_role=ref,covariate=covs,lower=box[1,],upper=box[2,])
  for(rr in c('All-round role',ref)) {
   x<-r[role==rr];ins<-inside(x,box)
   for(v in covs) {
    yes<-x[[v]]>=box[1,v]&x[[v]]<=box[2,v]
    marginal_overlap[[length(marginal_overlap)+1L]]<-data.table(comp=co,reference_role=ref,role=rr,covariate=v,
     time_retained=sum(x$len[yes])/sum(x$len),events_before=sum(x$event),events_after=sum(x$event[yes]))
   }
   overlap[[length(overlap)+1L]]<-data.table(comp=co,reference_role=ref,role=rr,
    intervals_before=nrow(x),intervals_after=sum(ins),players_before=uniqueN(x$player),players_after=uniqueN(x$player[ins]),
    events_before=sum(x$event),events_after=sum(x$event[ins]),person_years_before=sum(x$len)/365.25,person_years_after=sum(x$len[ins])/365.25,
    time_retained=sum(x$len[ins])/sum(x$len),events_retained=sum(x$event[ins])/sum(x$event))
  }
  if(ref=='Batting role')trim[[co]]<-r[inside(r,box)|role%in%c('Bowling role','Insufficient/other')]
 }
 for(rr in c('All-round role','Batting role','Bowling role'))for(v in covs)
  medians[[length(medians)+1L]]<-data.table(comp=co,role=rr,covariate=v,median=median(r[role==rr][[v]]))
}
ov<-rbindlist(overlap);bx<-rbindlist(boxes);md<-rbindlist(medians)
out(ov,'promotion_overlap');out(bx,'promotion_overlap_limits');out(md,'promotion_overlap_medians')
out(rbindlist(marginal_overlap),'promotion_overlap_margins')
out(ov,'fig_promotion_overlap')

# Same entry-team bootstrap for all group risks and their paired difference.
# Estimate Aalen-Johansen landmark risk with death competing and administrative censoring; reuse
# team draws for both roles and their gap.
rr<-diffs<-changes<-list()
for(co in c('county','sheffield')) {
 z<-land[entry_comp==co];joint<-landmark_joint_intervals(z,exact=co=='sheffield')
 for(role_name in levels(z$role)) {
  x<-z[role==role_name];ci<-joint[measure==role_name]
  stopifnot(abs(cif(x)-ci$estimate)<1e-12)
  rr[[length(rr)+1L]]<-cbind(data.table(comp=co,role=role_name,n=nrow(x),events=sum(x$status==1),deaths=sum(x$status==2),
   censored=sum(x$status==0 & !x$complete),person_years=sum(as.numeric(x$end-x$landmark))/365.25,event_fraction=mean(x$status==1),complete_n=sum(x$complete)),ci[,!'measure'])
 }
 di<-joint[measure=='difference'];diffs[[co]]<-cbind(data.table(comp=co),di[,!'measure'])
 # Weighted percentile endpoints use the cumulative probability of the team
 # multiplicity distribution, matching the paired group-risk calculation.
 cat(co,'joint landmark intervals complete\n');flush.console()
}
rr<-rbindlist(rr);df<-rbindlist(diffs)
out(rr,'promotion_landmark_risks');out(df,'promotion_landmark_differences')
out(rr,'fig_promotion_landmark_risks')

# The reported periods are AFTER the two-year landmark, not after domestic debut.
# Existing main risks stop three years after landmark. For the 2--5 year period
# we extend follow-up to seven years after entry using recorded Test/death dates.
extended<-merge(land,entry[,.(player,test,death)],by='player')
extended[,`:=`(period_two=add_years(landmark,2),period_five=add_years(landmark,5))]
extended[,end_extended:=pmin(period_five,cutoff,test,death,na.rm=TRUE)]
extended[,status_extended:=fcase(!is.na(test)&test==end_extended,1L,!is.na(death)&death==end_extended,2L,default=0L)]
# source dates in the added two years and report their use only as a sensitivity.
meta<-rbindlist(lapply(c('county','sheffield'),function(co)readRDS(file.path(revision_dir,'data/corrected',paste0('source_',co,'.rds')))$players))
sd<-unique(meta[,.(player,source_death=as.IDate(death_date))])[!is.na(source_death)]
sd<-sd[,.(source_death=min(source_death),source_date_versions=uniqueN(source_death)),by=player]
extended<-merge(extended,sd,by='player',all.x=TRUE)
extended[,additional_source_exit:=!is.na(source_death) & source_death>horizon & source_death<end_extended]
out(extended[role%in%c('All-round role','Batting role'),.(landmark_players=.N,additional_source_deaths=sum(additional_source_exit),conflicting_source_dates=sum(additional_source_exit & source_date_versions>1,na.rm=TRUE)),by=.(entry_comp,role)],'promotion_extended_mortality_audit')
periods<-list()
# Compare the documented five-year death ascertainment with an explicitly labelled extension
# based on source dates.
for(mortality_basis in c('Reviewed deaths through entry plus five years','Source-date extension sensitivity')) {
for(period in c('0-2','2-5')) {
 z<-copy(extended[role%in%c('All-round role','Batting role')])
 if(mortality_basis=='Source-date extension sensitivity')z[additional_source_exit==TRUE,`:=`(end_extended=source_death,status_extended=2L)]
 z[,lo:=if(period=='0-2')landmark else period_two]
 z[,hi:=pmin(end_extended,if(period=='0-2')period_two else period_five)]
 z<-z[hi>lo];z[,`:=`(tstart=0,tstop=if(period=='0-2')anniversary_time(lo,hi,period_two,731) else anniversary_time(lo,hi,period_five,1096),event=as.integer(status_extended==1 & hi==end_extended),dual=as.integer(role=='All-round role'))]
 for(sc in c('pooled','county','sheffield')) {
  d<-if(sc=='pooled')copy(z)else copy(z[entry_comp==sc])
  form<-if(sc=='pooled')Surv(tstart,tstop,event)~dual+strata(entry_comp)else Surv(tstart,tstop,event)~dual
  f<-coxph(form,data=d,ties='efron');beta<-unname(coef(f)['dual'])
  teams<-sort(unique(d$entry_cluster));G<-length(teams)
  loo<-vapply(teams,function(g){ff<-try(coxph(form,data=d[entry_cluster!=g],ties='efron'),silent=TRUE);if(inherits(ff,'try-error'))NA_real_ else unname(coef(ff)['dual'])},numeric(1))
  stopifnot(all(is.finite(loo)),is.finite(beta))
  se<-sqrt((G-1)/G*sum((loo-mean(loo))^2))
  periods[[length(periods)+1L]]<-data.table(scope=sc,period_after_landmark=period,mortality_basis,dual_players=sum(d$dual),batting_players=sum(d$dual==0),
   dual_events=sum(d[dual==1,event]),batting_events=sum(d[dual==0,event]),dual_person_years=sum(d[dual==1,as.numeric(hi-lo)])/365.25,
   batting_person_years=sum(d[dual==0,as.numeric(hi-lo)])/365.25,HR=exp(beta),lower=exp(beta-qt(.975,G-1)*se),upper=exp(beta+qt(.975,G-1)*se),
   clusters=G,se_log_hr=se,followup='Fixed role at two-year landmark; follow-up extended to entry plus seven years; pooled model stratifies competition only')
 }
}
}
periods<-rbindlist(periods);out(periods,'promotion_period_mortality_sensitivity')
periods<-periods[mortality_basis=='Reviewed deaths through entry plus five years'];out(periods,'promotion_period_hazards')

# Observed debut destination sensitivity does not impute citizenship/eligibility.
tp<-readRDS(file.path(revision_dir,'data/analysis/player_match_tests.rds'))
setorder(tp,player,start_date,match_id)
destination<-tp[,.(debut_date=min(start_date),debut_team=team[1],debut_teams_on_day=uniqueN(team[start_date==min(start_date)])),by=player]
stopifnot(all(destination$debut_teams_on_day==1))
local<-merge(copy(land),destination,by='player',all.x=TRUE)
local[,target_team:=ifelse(entry_comp=='county','England','Australia')]
local[,other_debut:=status==1 & debut_team!=target_team]
# A first cap for another Test team is a competing event for the target first cap.
local[other_debut==TRUE,status:=2L]
localrows<-list()
for(co in c('county','sheffield')) {
 z<-local[entry_comp==co];j<-landmark_joint_intervals(z,exact=co=='sheffield',draws=20000L)
 for(m in j$measure) {
  x<-z[role==m]
  localrows[[length(localrows)+1L]]<-cbind(data.table(comp=co,target=if(co=='county')'England'else'Australia',n=if(m=='difference')NA_integer_ else nrow(x),target_events=if(m=='difference')NA_integer_ else sum(x$status==1),other_debuts=if(m=='difference')NA_integer_ else sum(x$other_debut)),j[measure==m])
 }
}
localrows<-rbindlist(localrows);out(localrows,'promotion_destination_sensitivity')

# Reproduce point estimates and PH tests from the stored full model. Existing
# delete-one-team interval estimates remain valid because inputs/model are unchanged.
cox<-read_csv(file.path(results_dir,'promotion_cox.csv'))
ph<-list();pointchecks<-list()
for(sc in c('pooled','county','sheffield')) {
 d<-if(sc=='pooled')risk else risk[entry_comp==sc]
 fit<-fit_one(d);hr<-exp(coef(fit)['roleAll-round role'])
 stopifnot(abs(hr-cox[scope==sc,HR])<1e-8)
 ph[[sc]]<-cbind(scope=sc,as.data.table(cox.zph(fit,transform='rank')$table,keep.rownames='term'))
 pointchecks[[sc]]<-data.table(scope=sc,archived_hr=cox[scope==sc,HR],refitted_hr=hr,error=abs(hr-cox[scope==sc,HR]))
}
ph<-rbindlist(ph);oldph<-read_csv(file.path(results_dir,'promotion_ph_diagnostics.csv'))
stopifnot(max(abs(ph$p-oldph$p))<1e-8)
tr<-rbindlist(trim);f<-fit_one(tr);term<-'roleAll-round role'
support<-read_csv(file.path(results_dir,'sensitivity_transition_support_refit.csv'))
stopifnot(abs(exp(coef(f)[term])-support[sample=='Batting-role support',HR])<1e-8,
 sum(tr[role=='All-round role',event])==support[sample=='Batting-role support',dual_events])
adj<-read_csv(file.path(results_dir,'promotion_adjustment_sequence.csv'))
forms<-list('Role and entry era'=Surv(tstart,tstop,event)~role+factor(entry_decade)+strata(entry_comp),
 'Add prior appearances'=Surv(tstart,tstop,event)~role+factor(entry_decade)+strata(entry_comp)+splines::ns(log1p(past_matches),knots=log1p(c(5,30)),Boundary.knots=c(0,log1p(200))))
for(nm in names(forms)){f<-coxph(forms[[nm]],data=risk,ties='efron');stopifnot(abs(exp(coef(f)[term])-adj[specification==nm,HR])<1e-8)}
out(cox,'promotion_cox_diagnostic');out(ph,'promotion_ph_diagnostic');out(adj,'promotion_adjustment_diagnostic');out(support,'promotion_support_diagnostic');out(rbindlist(pointchecks),'promotion_reproduction')
cat('Overlap, period hazards, destination sensitivity and diagnostic refits complete\n');flush.console()

# Format input numbers at the requested display precision without changing the stored estimates.
fmt<-function(x,d=2)ifelse(is.finite(x),formatC(x,format='f',digits=d),'--')
# Format lower and upper limits as a bracketed interval at the requested decimal precision.
ci<-function(l,u,d=2)paste0('[',fmt(l,d),', ',fmt(u,d),']')
main<-rr[,.(Competition=comp_labels[comp],Role=sub('All-round role','Dual role',as.character(role),fixed=TRUE),Players=as.character(n),Debuts=as.character(events),`Risk (%)`=fmt(100*estimate,1),`95% CI`=ci(100*lower,100*upper,1))]
main<-rbind(main,df[,.(Competition=comp_labels[comp],Role='Dual minus batting',Players='--',Debuts='--',`Risk (%)`=fmt(100*estimate,1),`95% CI`=ci(100*lower,100*upper,1))])
tex_table(main,'promotion_descriptive','Observed Test debuts after the two-year landmark','tab:extendedpromotion',
 'Aalen--Johansen incidence over the next three years among entrants alive and without a Test cap at the two-year landmark. Death is competing and administrative end is censoring. Role is fixed at landmark. Group risks and paired differences use identical entry-team resampling: one million draws for county and the exact six-team multinomial distribution for Shield. Differences are percentage points. These descriptive quantities do not separate role from its defining bowling history.')
tex_table(periods[,.(Competition=scope,`Years after landmark`=period_after_landmark,`Dual events`=dual_events,`Batting events`=batting_events,HR=fmt(HR),`95% CI`=ci(lower,upper))],
 'promotion_periods','Unadjusted period-specific landmark hazard ratios','tab:extendedperiods',
 'Dual relative to batting role, fixed at the two-year landmark. The 0--2 and 2--5 year periods are measured after that landmark: this display extends follow-up to seven years after entry, whereas the main cumulative risks end at entry plus five years. The reviewed mortality overlay covers the original five-year window; an additional source-date sensitivity is exported separately. No history or era covariates; pooled estimates stratify competition. Delete-one-entry-team jackknife intervals use a t reference with G minus one degrees of freedom. Ratios remain observational descriptions.')
tex_table(cox[,.(Scope=scope,Players=players,Events=events,HR=fmt(HR),`95% CI`=ci(lower,upper),`Holm p`=fmt(p_holm,3))],
 'promotion_cox_diagnostic','Adjusted transition model: diagnostic only','tab:extendedcox',
 'Archived entry-team jackknife intervals; all point estimates refitted and reproduced. Poor common support and proportional-hazards diagnostics prevent an interpretable adjusted role comparison. These estimates are not causal and should not be retained as the main promotion result.')
tex_table(adj[,.(Specification=specification,Players=players,Events=events,HR=fmt(HR),`95% CI`=ci(lower,upper))],
 'promotion_adjustment','Adjustment sequence: diagnostic only','tab:extendedadjustment',
 'Identical histories, current roles, entry-decade effects and competition strata. Successively adds prior appearance and output splines. Archived entry-team jackknife intervals; point estimates verified by refitting. The sequence diagnoses sensitivity to conditioning and cannot identify a role effect.')
tex_table(ov[,.(Competition=comp_labels[comp],`Box role`=reference_role,Role=sub('All-round role','Dual role',as.character(role),fixed=TRUE),`Events before`=events_before,`Events inside`=events_after,`Years before`=fmt(person_years_before,1),`Years inside`=fmt(person_years_after,1),`Time retained (%)`=fmt(100*time_retained,1))],
 'promotion_overlap','Overlap of transition histories: diagnostic only','tab:extendedoverlap',
 'Boxes use marginal fifth and ninety-fifth percentiles over the reference-role intervals separately by competition. Both reference-role and dual-role intervals are restricted. Pooled marginal boxes do not establish joint support within event risk sets. Bowling-role boxes are a descriptive comparison, not a replacement identification strategy.')
tex_table(bx[,.(Competition=comp_labels[comp],`Box role`=reference_role,Variable=covariate,Lower=fmt(lower,3),Upper=fmt(upper,3))],
 'promotion_overlap_limits','Overlap box limits','tab:extendedboxlimits','Quantiles are unweighted over risk-set intervals, matching the production support diagnostic. Person-time retention is duration-weighted.')
tex_table(support[,.(Sample=sample,Intervals=intervals,Events=events,`Dual events`=dual_events,HR=fmt(HR),`95% CI`=ci(lower_model,upper_model))],
 'promotion_support','Support-restricted adjusted refit: diagnostic only','tab:extendedsupport','The batting-role box trims BOTH batting and dual histories; bowling and insufficient-role intervals are retained. Intervals here are model-based, not the entry-team jackknife. One retained dual-role event cannot sustain a useful adjusted role comparison.')
ph[,display_term:=fcase(term=='role','Current role',grepl('log1p',term),'Prior appearances spline',grepl('bat_rate',term),'Prior runs spline',grepl('wicket_rate',term),'Prior wickets spline',grepl('entry_decade',term),'Entry decade',default=term)]
tex_table(ph[,.(Scope=scope,Term=display_term,`Chi-square`=fmt(chisq),DF=df,P=fmt(p,3))],
 'promotion_ph','Proportional-hazards diagnostics','tab:extendedph','Rank-transformed Schoenfeld-residual tests for the fully adjusted models. Global departures reinforce the decision to present landmark risks and separate period descriptions.')

