# Display marginal-model counts, conditional bounds and numerical optimality checks. Keep
# posterior expected counts separate from bootstrap stability sums because they answer
# different questions.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/hurdle_observed_comparison.csv
#   - results/extended/marginal_counts.csv
#   - results/extended/marginal_envelope.csv
#   - results/extended/npmle_stability.csv
#   - In memory: counts, env and stability supplied by 51_aggregate_tables.R from the CSVs above.
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/hurdle_diagnosis.tex
#   - paper/tables/marginal_envelope.tex
#   - paper/tables/marginal_models.tex
#   - paper/tables/npmle_resolution.tex
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

tex_table(counts[,.(Competition=unname(comp_labels[comp]),Model=model,Count=classified,
  Expected=classification_fmt(expected),`Count bounds`=paste(certain,possible,sep='--'),
  `Expected bounds`=paste(classification_fmt(expected_lower),classification_fmt(expected_upper),sep='--'))],
  'marginal_models','Sensitivity to marginal models and paired resampling','tab:extendedmarginal',
  'Median floors; cutoff 0.5. Paired blocks use 500 resamples and report selection frequencies and stability sums, not posterior probabilities or expected counts. The hurdle uses empirical smearing and deterministic quadrature. NPMLE uses the grid stated in the resolution table. Bounds are Fr\\\'echet bounds for the probabilistic models; for the paired-block rows both endpoints equal the direct joint frequency. Neither these bounds nor the model range is a confidence interval.')
tex_table(env[,.(Competition=unname(comp_labels[comp]),`Model counts`=paste(model_count_min,model_count_max,sep='--'),
  `Expected counts`=paste(classification_fmt(posterior_expected_min),classification_fmt(posterior_expected_max),sep='--'),
  `Bootstrap sums`=paste(classification_fmt(bootstrap_sum_min),classification_fmt(bootstrap_sum_max),sep='--'),
  `Envelope counts`=paste(certain,possible,sep='--'),
  `Envelope sums`=paste(classification_fmt(expected_lower),classification_fmt(expected_upper),sep='--'))],
  'marginal_envelope','Model sensitivity and bounds conditional on the marginals','tab:extendedenvelope',
  'Counts use cutoff 0.5. Expected counts sum the products of the two marginal probabilities (posterior independence) over the four probabilistic models. Bootstrap sums add the direct joint selection frequencies from the three paired-block schemes. The envelope takes, for each player, the lowest lower and highest upper value across all seven specifications: Fr\\\'echet bounds for the probabilistic models and the direct joint frequency for the resampling schemes. It is not a confidence interval.')
tex_table(stability[,.(Competition=unname(comp_labels[comp]),Points=points,Count=classified,Expected=classification_fmt(expected,3),
  `Bat KKT`=formatC(bat_kkt,format='e',digits=1),`Bowl KKT`=formatC(bowl_kkt,format='e',digits=1))],
  'npmle_resolution','NPMLE support resolution and optimality checks','tab:extendednpmle',
  'The likelihood is unchanged. Active support optimisation is checked against every grid point. KKT is the maximum mixture-weight directional derivative minus one (per player); the tolerance is 1e-8. Small weight changes alone do not certify an optimum. The selection CSV records the reported grid and its finer verification grid.')
tex_table(read_extended('hurdle_observed_comparison')[,.(Competition=unname(comp_labels[comp]),Variant=model,Count=classified,Expected=classification_fmt(expected,3))],
  'hurdle_diagnosis','Hurdle repairs on observed data','tab:extendedhurdle',
  'Lognormal MC reproduces the original seeded integration. Lognormal quadrature changes only integration. Signed correction retains negative synthetic outputs. Smearing correction also replaces the lognormal residual mean by the pooled empirical residual mean. Only the corrected row enters the model comparison.')

