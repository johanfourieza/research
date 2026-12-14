# Combine the selected NPMLE fits, empirical-smearing hurdle fits and retained baseline or
# block fits. Build playerwise dependence envelopes and balanced simulation summaries without
# interpreting resampling frequencies as posterior probabilities.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/hurdle_observed_county.csv
#   - results/extended/hurdle_observed_odis.csv
#   - results/extended/hurdle_observed_sheffield.csv
#   - results/extended/hurdle_observed_t20is.csv
#   - results/extended/hurdle_observed_tests.csv
#   - results/extended/marginal_player_probabilities.csv
#   - results/extended/npmle_players_county.csv
#   - results/extended/npmle_players_odis.csv
#   - results/extended/npmle_players_sheffield.csv
#   - results/extended/npmle_players_t20is.csv
#   - results/extended/npmle_players_tests.csv
#   - results/extended/npmle_selected.csv
#   - results/extended/npmle_stability_county.csv
#   - results/extended/npmle_stability_odis.csv
#   - results/extended/npmle_stability_sheffield.csv
#   - results/extended/npmle_stability_t20is.csv
#   - results/extended/npmle_stability_tests.csv
#   - results/extended/simulation_npmle_samples_{suffix}.csv (optional)
#   - results/extended/simulation_samples_{suffix}.csv
#   - results/extended/simulation_fit_details_{suffix}.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - results/extended/hurdle_observed_comparison.csv
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/marginal_player_envelope.csv
#   - results/extended/marginal_player_probabilities.csv
#   - results/extended/npmle_stability.csv
#   - results/extended/simulation_balanced_summary.csv
# Filename parameter: suffix is competition plus _s and selected scenario indices
# (1 Gaussian, 2 Zero-inflated, 3 Heavy-tailed, 4 Heteroscedastic,
# 5 Block-resampled, 6 Mild-t5); optional _from{first_rep} identifies a resumed batch.
# The driver uses tests_s12/s34/s56 and the same three suffixes for odis,
# t20is and sheffield. County uses s12_from1 (1-15), s12_from16 (16-30),
# s34 and s56. Fine-grid refits use tests_s1 through tests_s6.
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

# Read the named CSV in results/extended/ and return its table; the name excludes the extension.
read_extended <- function(n) fread(file.path(classification_dir,paste0(n,'.csv')))
stability <- rbindlist(lapply(names(configs),function(co)read_extended(paste0('npmle_stability_',co))))
setorder(stability,comp,points);classification_put(stability,'npmle_stability')
selection <- read_extended('npmle_selected')
np <- rbindlist(lapply(names(configs),function(co)read_extended(paste0('npmle_players_',co))))[selection,on=.(comp,points),nomatch=0]
np[,intersect(c('points','verification_points','expected_change','max_probability_change','tolerance'),names(np)):=NULL]
# Retain the baseline and paired-block fits and substitute the selected prior and
# empirical-smearing fits before counting.
base_rows <- read_extended('marginal_player_probabilities')[!model %in% c('Grid NPMLE prior','Two-part hurdle')]
hu_all <- rbindlist(lapply(names(configs),function(co)read_extended(paste0('hurdle_observed_',co))))
hu <- hu_all[model=='Smearing correction'];hu[,`:=`(model='Two-part hurdle',probability_kind='conditional EB probability; empirical smearing; independent parts and margins')]
z <- rbindlist(list(base_rows,np,hu),use.names=TRUE,fill=TRUE)
# Direct joint frequencies have identical lower and upper endpoints.
z[grepl('^Paired block ',model),`:=`(lower=q_both,upper=q_both)]
classification_put(z,'marginal_player_probabilities')
counts <- classification_count(z);counts[,`:=`(headline_retained=TRUE,interpretation=ifelse(grepl('Paired block',model),'selection-stability sum','conditional expected count'))];classification_put(counts,'marginal_counts')
# Take playerwise extrema of conditional bounds before summing; the model envelope is a
# sensitivity range, not a confidence interval.
envelope <- z[eligible==TRUE,.(q_lower=min(lower),q_upper=max(upper),estimate_min=min(q_both),estimate_max=max(q_both)),by=.(comp,player)]
classification_put(envelope,'marginal_player_envelope')
env <- envelope[,.(certain=sum(q_lower>=.5),possible=sum(q_upper>=.5),expected_lower=sum(q_lower),expected_upper=sum(q_upper)),by=comp]
env <- merge(env,counts[,.(model_expected_min=min(expected),model_expected_max=max(expected),model_count_min=min(classified),model_count_max=max(classified),posterior_expected_min=min(expected[!grepl('Paired block',model)]),posterior_expected_max=max(expected[!grepl('Paired block',model)]),bootstrap_sum_min=min(expected[grepl('Paired block',model)]),bootstrap_sum_max=max(expected[grepl('Paired block',model)])),by=comp],by='comp');classification_put(env,'marginal_envelope')
classification_put(classification_count(hu_all),'hurdle_observed_comparison')
# Combine completed samples only after checking every competition, scenario, model and cutoff has
# the intended replication count.
if(mode=='summary') {
  fresh <- rbindlist(lapply(batch_files('simulation_samples_'),fread))
  details <- rbindlist(lapply(batch_files('simulation_fit_details_'),fread),fill=TRUE)
  dk <- c('comp','scenario','replicate','model')
  needed <- unique(fresh[model %in% c('Grid NPMLE prior','Two-part hurdle'),..dk])
  margins <- details[,.(n=.N,distinct=uniqueN(if(model=='Grid NPMLE prior')discipline else column)),by=dk]
  stopifnot(!anyDuplicated(fresh,by=c(dk,'cutoff')),all(margins$n==2L & margins$distinct==2L),
    fsetequal(needed,margins[,..dk]))
  # Fine-grid-only refits replace the same model/sample, not the truth or rivals.
  refits <- list.files(classification_dir,'^simulation_npmle_samples_.*[.]csv$',full.names=TRUE)
  if(length(refits)) {
    refined <- rbindlist(lapply(refits,fread));kk <- c('comp','scenario','replicate','model','cutoff')
    fresh <- rbindlist(list(fresh[!refined,on=kk],refined),fill=TRUE)
  }
  stopifnot(nrow(fresh[, .N,by=.(comp,scenario,model,cutoff)])==5L*6L*7L*3L)
  stopifnot(!anyDuplicated(fresh,by=c(dk,'cutoff')))
  complete <- fresh[, .N,by=.(comp,scenario,model,cutoff)]
  stopifnot(all(complete[comp=='tests',N]==50L),all(complete[comp!='tests',N]==30L))
  stopifnot(abs(fresh[comp=='tests' & model=='Two-part hurdle' & scenario=='Gaussian' & cutoff==.5,mean(expected_bias)])<5)
  measures <- c('true_count','classified','false_count','missed_count','false_rate','missed_rate','false_discovery_fraction','expected','expected_bias','brier')
  # Compute each simulation measure on common replicates and divide its standard deviation by the
  # square root of valid replicates for MCSE.
  paired <- melt(fresh,id.vars=c('comp','scenario','replicate','model','cutoff'),measure.vars=measures,
    variable.name='measure')[,.(replications=.N,valid=sum(is.finite(value)),estimate=mean(value,na.rm=TRUE),
      mcse=sd(value,na.rm=TRUE)/sqrt(sum(is.finite(value)))),by=.(comp,scenario,model,cutoff,measure)]
  classification_put(paired,'simulation_balanced_summary')
}
