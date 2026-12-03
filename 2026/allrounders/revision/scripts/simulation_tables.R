# Render the matched simulation comparisons at the reported probability cutoff. Display Monte
# Carlo uncertainty beside false classifications, missed classifications and expected-count
# bias rather than treating simulation averages as exact.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/extended/simulation_balanced_summary.csv
#   - In memory: paired supplied by 51_aggregate_tables.R from the CSV above.
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/simulation.tex
#   - paper/tables/simulation_county.tex
#   - paper/tables/simulation_expected_bias.tex
#   - paper/tables/simulation_false_count.tex
#   - paper/tables/simulation_missed_count.tex
#   - paper/tables/simulation_odis.tex
#   - paper/tables/simulation_other_competitions.tex
#   - paper/tables/simulation_sheffield.tex
#   - paper/tables/simulation_t20is.tex
#   - paper/tables/simulation_tests.tex
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

  tex_table(paired[comp=='tests' & cutoff==.5 & model=='Gaussian baseline' & measure %in% c('false_count','missed_count','expected_bias'),
    .(Scenario=ifelse(scenario=='Heavy-tailed','Squared-t stress',scenario),Quantity=measure,
      Replications=replications,Estimate=classification_fmt(estimate),MCSE=classification_fmt(mcse))],
    'simulation','Known-truth simulation: Test baseline on the common samples','tab:extendedsimulation',
    'Fifty replications per scenario, shared by all models. True means, career lengths, roles and era composition follow the original conditional design. The squared-t multiplier is a severe stress test. Mild-t5 is a positive, mean-one truncated t5 multiplier without squaring. MCSE is the replicate SD divided by the square root of replications.')
  for(measure_name in c('expected_bias','false_count','missed_count')) {
    short_scenario <- c(Gaussian='Gaussian','Zero-inflated'='Zeros','Heavy-tailed'='Stress',
      Heteroscedastic='Hetero.','Block-resampled'='Blocks','Mild-t5'='Mild t')
    tab <- dcast(paired[comp=='tests' & cutoff==.5 & measure==measure_name,
      .(Model=model,Scenario=unname(short_scenario[scenario]),
        value=sprintf('%.2f (%.2f)',estimate,mcse))],Model~Scenario,value.var='value')
    tex_table(tab,paste0('simulation_',measure_name),paste('Test simulation:',gsub('_',' ',measure_name)),
      paste0('tab:extendedsim',gsub('_','',measure_name)),
      'Mean across 50 common replications, with Monte Carlo SE in parentheses; cutoff 0.5. Zeros denotes added zero inflation, Stress the squared-t multiplier, Hetero. empirical heteroscedastic resampling, Blocks circular block resampling, and Mild t the positive mean-one t5 multiplier. Bootstrap bias concerns stability sums. Gaussian refers to residuals, not random effects.')
  }
  for(co in setdiff(names(configs),'tests'))tex_table(paired[comp==co & cutoff==.5 & measure=='expected_bias',
    .(Scenario=ifelse(scenario=='Heavy-tailed','Squared-t stress',scenario),
      Model=model,N=replications,Bias=classification_fmt(estimate),MCSE=classification_fmt(mcse))],
    paste0('simulation_',co),paste('Alternative-model calibration:',comp_labels[[co]]),paste0('tab:extendedsim',co),
    'Thirty common replications per model and scenario. Complete false/missed counts, rates and MCSEs are supplied in the simulation CSVs. Bootstrap entries concern selection-stability sums.')
  writeLines(paste0('\\input{tables/simulation_',setdiff(names(configs),'tests'),'.tex}'),
    file.path(revision_dir,'paper/tables/simulation_other_competitions.tex'))
