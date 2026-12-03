# Render baseline and sensitivity tables directly from aggregate CSV files. Apply the same
# competition ordering and precision as the analytical displays so regeneration preserves every
# printed quantity.
# Paper exhibits: Shared analytical or rendering support; see EXHIBIT_MAP.csv.
# Paths below are relative to revision/; ../ is the package root.
# Inputs (including sourced code; optional/resume inputs are marked):
#   - results/additive_output_index.csv
#   - results/alternative_definition_outputs.csv
#   - results/bootstrap_summary.csv
#   - results/dual_counts.csv
#   - results/eb_future_calibration.csv
#   - results/extended/table2_exhibit_data.csv
#   - results/extended/threshold_grid_summary.csv
#   - results/native_wicket_sensitivity.csv
#   - results/output_distributions.csv
#   - results/promotion_era_risks.csv
#   - results/role_prior_sensitivity.csv
#   - results/sample.csv
#   - results/sensitivity_additive_index_weighting.csv
#   - results/sensitivity_classification_sensitivity.csv
#   - results/sensitivity_extras_convention.csv
#   - results/sensitivity_forecast_exposure.csv
#   - results/sensitivity_odi_extras_harmonised.csv
#   - results/whiteball_reference_sensitivity.csv
# Outputs (private intermediate records are produced only in licensed execution):
#   - paper/tables/alternative_definitions.tex
#   - paper/tables/bootstrap.tex
#   - paper/tables/calibration.tex
#   - paper/tables/classification_sensitivity.tex
#   - paper/tables/dual.tex
#   - paper/tables/entry_era.tex
#   - paper/tables/extras.tex
#   - paper/tables/forecast_exposure.tex
#   - paper/tables/grid.tex
#   - paper/tables/index.tex
#   - paper/tables/material_sensitivity.tex
#   - paper/tables/sample.tex
#   - paper/tables/signed_distribution.tex
#   - paper/tables/whiteball.tex
# Run order: Sourced by the analytical or rendering module named in the code; no independent estimation stage.
# Run time: Under a minute from prepared inputs.
# Timing machine: Windows x86-64, Intel Core i9-10900X at 3.70 GHz, R 4.5.2.
# Licence: CC BY 4.0 code; separately licensed DAFT records are not distributed.

# Read the named baseline result CSV from results/ and return its data table; the name excludes
# the extension.
read_result <- function(n)read_csv(file.path(results_dir,paste0(n,'.csv')))
# Format input numbers at the requested display precision without changing the stored estimates.
fmt <- function(x,d=0)formatC(x,format='f',digits=d,big.mark=',')
# Format lower and upper limits as a bracketed interval using the common number formatter.
fci <- function(lo,hi,d=2)paste0('[',fmt(lo,d),', ',fmt(hi,d),']')
# Translate competition codes to the paper's display labels in the supplied order.
label <- function(x)unname(comp_labels[x])
s <- read_result('sample')
tab<-s[,.(Competition=label(comp),Period=paste(first_year,last_year,sep='--'),Matches=fmt(matches),Players=fmt(players),`Dual role`=fmt(allround_role),Evaluable=fmt(evaluable))]
tex_table(tab,'sample','Accepted observations and workload roles','tab:sample','Men\'s records through 31 December 2025. Players are distinct within competitions and may appear in more than one row. County first-class includes the Championship and the 2020--21 Bob Willis Trophy. Dual role requires 20 actual batting innings, modal position at most seven, and 2,000/1,000/500 scorecard balls in long-format/ODI/T20I cricket. Evaluable requires 20 batting innings and either 20 wickets or 500 balls. Active careers remain in the sample.')
tab <- read_extended('table2_exhibit_data');gs <- read_extended('threshold_grid_summary')
tex_table(tab[, .(Competition = label(comp), Evaluable = fmt(eligible), `Raw both` = raw_both, Independence = independent, 
    Wickets = ifelse(comp %in% c("odis", "t20is"), as.character(native_wicket_count), "--"), Expected = fmt(expected_independent, 
        2), All = frechet_certain, Some = frechet_possible, `75th floor` = upper_quartile)], "dual", "Dual high output depends on the benchmark, bowling currency and posterior coupling", 
    "tab:dual", "Raw both counts observed career means above both median specialist floors. Expected is the sum of baseline joint probabilities. All classification counts use joint probability 0.5. Wickets replaces containment with era-normalised wickets in limited overs, using the same batting marginal and eligible population; long formats already use wickets. Median specialist floors apply except in the final column. All and Some give counts under all or some posterior couplings, conditional on fitted marginals; they are not confidence limits.")
tex_table(gs[, .(Competition = label(comp), Activity = activity, Floor = ifelse(floor_quantile == 0.5, "Median", "75th"), 
    `Count range` = paste(min_count, max_count, sep = "--"), `Percent range` = paste(fmt(100 * min_fraction, 1), fmt(100 * 
        max_fraction, 1), sep = "--"))], "grid", "Joint threshold sensitivity under both activity conventions", "tab:grid", 
    "Within each floor, ranges cross 15/20/25 innings, three bowling-exposure minima, actual/nominal position and probability cutoffs 0.3/0.5/0.7. Priors, role pools and floors are re-estimated. There are 108 cells per competition under each activity convention, hence 216 per competition. Absent in 2025 excludes players with any appearance during 2025; absence does not establish retirement. The evaluability ball gate is the smaller of 500 balls and the tested workload minimum.")
ws <- read_result('whiteball_reference_sensitivity')
tex_table(ws[, .(Format = label(comp), Pool = ifelse(pool == "All countries", "All", "Twelve countries"), Percentile = fmt(100 * 
    percentile), Eligible = evaluable, Independence = independent, `Coupling range` = paste(certain, possible, sep = "--"))], 
    "whiteball", "Limited-overs reference populations and economy percentiles", "tab:whiteball", "All reference economies, era scales, specialist pools and priors are rebuilt. The fixed twelve-country subset uses match-level team identity and the twelve countries listed in Appendix A4; it is not historical ICC membership. Conditional posterior counts use median floors and probability 0.5.")
cal <- read_result('eb_future_calibration')[nominal_coverage==.95];bs <- read_result('bootstrap_summary')
tex_table(cal[, .(Format = label(comp), Outcome = ifelse(discipline == "bat_runs", "Runs", "Wickets"), Players = n, `95% coverage` = fmt(100 * 
    observed_coverage, 1), RMSE = fmt(root_mean_square_error, 2))], "calibration", "Predictive checks for a constant player-output model", 
    "tab:calibration", "Training-only Gaussian random-intercept priors use native output in first-30-match histories. Coverage concerns later per-match means, conditional on subsequent play and its observed exposure. It checks transport across career stages, not the calibration of unobserved ability. Undercoverage cautions against literal interpretations of the retrospective posterior classifications.")
tex_table(bs[, .(Format = label(comp), `Count interval` = paste(fmt(lo), fmt(hi), sep = "--"), `Expected-count interval` = paste(fmt(expected_lo, 
    1), fmt(expected_hi, 1), sep = "--"), Converged = converged)], "bootstrap", "Sensitivity to estimated floors and prior parameters", 
    "tab:bootstrap", "Percentile ranges from 200 joint player resamples per competition, re-estimating both marginal priors and specialist medians. Reference decade currencies and scales are held fixed. The resampling assumes exchangeable player records and is conditional on the audited inclusion rules; the table is not a population census confidence interval.")
ad<-read_result('additive_output_index');aw<-read_result('sensitivity_additive_index_weighting')
aw<-dcast(aw,comp~weighting,value.var=c('index','lower','upper'));ad<-merge(ad[,.(comp,allround_n)],aw,by='comp');ad<-ad[match(names(configs),comp)]
tex_table(ad[,.(Format=label(comp),`Dual n`=allround_n,`Pooled`=fmt(`index_Appearance-pooled`,2),`Pooled CI`=fci(`lower_Appearance-pooled`,`upper_Appearance-pooled`),`Weighted`=fmt(`index_Player-weighted`,2),`Weighted CI`=fci(`lower_Player-weighted`,`upper_Player-weighted`))],'index','Additive specialist-relative native output','tab:index','Sum of the dual-role group\'s batting output relative to the batting-role group and its wickets relative to the bowling-role group, per appearance, in the held-out cohorts. Pooled entries divide group totals by group appearances, the weighting used in Table~\\ref{tab:extendedmargins}; weighted entries average each player\'s own rates. Confidence intervals (CI, 95 per cent) use an entry-team delete-one jackknife. The index omits fielding, specialist secondary output, constrained bowling opportunities and team production.',align='lrrrrr')
# Format input numbers at the requested display precision without changing the stored estimates.
fmt<-function(x,d=1)formatC(x,format='f',digits=d,big.mark=',')
z<-read_result('alternative_definition_outputs')
z[,Definition:=fcase(definition=='actual_output_role','Workload',definition=='traditional_label','Average gap',default='Sadekar')]
z<-dcast(z,comp+Definition+labelled~discipline,value.var=c('difference','reference'))
tex_table(z[,.(Format=unname(comp_labels[comp]),Definition,`Dual n`=labelled,`Bat ref.`=reference_bat,`Run gap`=fmt(difference_bat,2),`Bowl ref.`=reference_bowl,`Wicket gap`=fmt(difference_bowl,2))],'alternative_definitions','Subsequent native output under alternative early labels','tab:alternatives','Unadjusted equal-player mean differences: labelled dual-role group minus the relevant workload-specialist reference, removing overlapping labels from that reference. First 30 appearances determine labels; later matches completed within five calendar years determine outcomes. The average-gap rule is batting average above bowling average when both exist. The Sadekar participation rule is implemented in ODIs only. These descriptive contrasts use different selected groups and are not causal costs or significance tests.')
z<-read_result('output_distributions')[comp%in%c('odis','t20is') & variable=='bowling_volume']
tex_table(z[,.(Format=unname(comp_labels[comp]),Players=n,Mean=fmt(mean),SD=fmt(sd),Minimum=fmt(min),`25th`=fmt(q25),Median=fmt(median),`75th`=fmt(q75),Maximum=fmt(max))],'signed_distribution','Signed career containment before clipping','tab:signed','Career sums of match-specific containment in runs at the baseline 75th-percentile economy reference. These are realised totals with unequal exposure, not ability estimates. Negative values are retained in the modelling response; only the separate composition basket clips a career total at zero.')
# Read the named baseline result CSV from results/ and return its data table; the name excludes
# the extension.
read_result<-function(n)read_csv(file.path(results_dir,paste0(n,'.csv')))
# Format input numbers at the requested display precision without changing the stored estimates.
fmt<-function(x,d=0)formatC(x,format='f',digits=d,big.mark=',')
# Format lower and upper limits as a bracketed interval using the common number formatter.
fci<-function(lo,hi,d=2)paste0('[',fmt(lo,d),', ',fmt(hi,d),']')
# Translate competition codes to the paper's display labels in the supplied order.
label<-function(x)unname(comp_labels[x])

# A1: wides and no-balls in limited-overs bowling figures.
ex<-read_result('sensitivity_extras_convention');oc<-read_result('sensitivity_odi_extras_harmonised')
tex_table(ex[,.(Format=label(comp),Decade=paste0(decade,'s'),Innings=fmt(innings),`Charged to bowler`=fmt(only_charging),`Not charged`=fmt(only_not_charging),Neither=fmt(neither))],
 'extras','Wides and no-balls in bowlers\' conceded runs','tab:extras',
 paste0('Each limited-overs innings is classified by whether the bowlers\' conceded runs equal the team total less byes, leg-byes and penalties (wides and no-balls charged to bowlers) or that total less wides and no-balls as well (not charged). Innings consistent with both, because they contain no wides or no-balls, are omitted from the last three columns. Reallocating the uncharged wides and no-balls of ',fmt(oc$innings_reallocated[2]),' ODI innings (',fmt(oc$runs_reallocated[2]),' runs) to their bowlers in proportion to balls bowled, and rebuilding all ODI reference values, leaves the ODI joint-benchmark count at ',oc$independent[2],' under independence (',oc$all_couplings[2],' under every coupling).'),
 align='llrrrr')

# A4: classification sensitivities.
cs<-read_result('sensitivity_classification_sensitivity')
cs[,cell:=paste0(independent,' (',fmt(dual_role),')')]
w<-dcast(cs,variant~comp,value.var='cell');ord<-c('Baseline','Participation intensity','Ball intensity','Posterior-mean floors','Player-specific variance, nu=5','Player-specific variance, nu=20')
w<-w[match(ord,variant)];w[,variant:=sub('nu=','$\\\\nu$=',variant)]
setnames(w,c('variant',names(configs)),c('Specification',label(names(configs))))
tex_table(w[,c('Specification',label(names(configs))),with=FALSE],'classification_sensitivity','Joint-benchmark counts under alternative workload rules, floors and variances','tab:classification_sensitivity',
 'Entries are the number of evaluable players whose joint probability of exceeding both median specialist floors is at least one half under posterior independence; dual-role counts are in parentheses. Participation intensity also requires an innings at seven or higher in at least half of all appearances for a batting role, and bowling in at least half of all appearances for a bowling role. Ball intensity requires the ball minimum to be reached at an average of at least one-thirtieth of the minimum per appearance (66.7 balls in the long formats). Both rebuild the specialist pools and floors. Posterior-mean floors take the median of the specialists\' shrunken rather than observed career means. Player-specific variance replaces the common residual variance with each player\'s own variance shrunk towards it with $\\nu$ prior degrees of freedom.',
 align='lrrrrr')
fx<-read_result('sensitivity_forecast_exposure')
fs<-fx[,.(role=rmse[model=='workload' & !exposure],best=min(rmse[!model%in%c('workload','exposure_only') & !exposure]),xonly=rmse[model=='exposure_only' & exposure],rolex=rmse[model=='workload' & exposure],bestx=min(rmse[!model%in%c('workload','exposure_only') & exposure]),n_train=n_train[1],n_test=n_test[1]),by=.(split,split_date,comp,outcome)]
fs[,ord:=match(comp,names(configs))];setorder(fs,-split,ord,outcome)
tex_table(fs[,.(Split=format(as.Date(split_date),'%Y'),Competition=label(comp),Outcome=ifelse(outcome=='future_bat_annual','Runs/year','Wickets/year'),Role=fmt(role,1),`Best other`=fmt(best,1),`X only`=fmt(xonly,1),`Role + X`=fmt(rolex,1),`Best other + X`=fmt(bestx,1))],
 'forecast_exposure','Forecast error with and without exposure predictors','tab:forecast_exposure',
 'Root mean squared errors on the later cohort. Best other is the lowest error among the average-gap, share, RCA and separate-input models. X only is a model with the exposure terms alone. Other columns marked X add them to the stated predictors. The exposure terms are log days from debut to the 30th appearance, appearances in the preceding 365 days, and early runs and wickets per year (denominator at least one year). The baseline split matches Table~5 of the main text; the alternative split moves the training/test boundary to 2000. T20Is began too recently for an earlier split.',
 align='lllrrrrr')

# Format input numbers at the requested display precision without changing the stored estimates.
fmt <- function(x,d=2)formatC(x,format='f',digits=d,big.mark=',')
base<-read_csv(file.path(results_dir,'dual_counts.csv'))[floor_quantile==.5,.(comp,Baseline=independent)]
role<-read_csv(file.path(results_dir,'role_prior_sensitivity.csv'))[,.(comp,`Role priors`=independent,eligible,covered)]
native<-read_csv(file.path(results_dir,'native_wicket_sensitivity.csv'))[floor_quantile==.5,.(comp,`Native wickets`=independent)]
z<-Reduce(function(x,y)merge(x,y,by='comp'),list(base,role,native));z<-z[match(names(configs),comp)]
tex_table(z[,.(Format=unname(comp_labels[comp]),Baseline,`Role priors`,`Prior coverage`=paste0(covered,'/',eligible),`Native wickets`)],'material_sensitivity','Benchmark counts under alternative priors and bowling currencies','tab:material','Median specialist floors, baseline exposure rules and joint probability threshold 0.5 under independence. Role-specific priors are fitted separately where at least 30 prior players are available; prior coverage reports evaluable players with estimable role priors. Three ODI and five T20 evaluable players lack such priors and are not classified in that column. The native-wicket column rebuilds the bowling floor and prior in era-normalised wickets; long-format standardisation already cancels the wicket price, so those counts coincide exactly.')
z<-read_csv(file.path(results_dir,'promotion_era_risks.csv'))
z[,Role:=fcase(role=='All-round role','Dual',role=='Batting role','Batting',role=='Bowling role','Bowling',default='Other')]
z<-z[order(entry_comp,era,Role)]
tex_table(z[,.(Competition=unname(comp_labels[entry_comp]),`Entry era`=era,Role,Players=n,Events=events,`Risk (%)`=fmt(100*risk,1))],'entry_era','Landmark transitions by entry era and role','tab:era','Exploratory complete-horizon subset of the two-year landmark population. Risk is the observed fraction making a first Test appearance between years two and five, with death preventing subsequent transition. Recent entrants without a complete administrative five-year horizon are excluded from this display only. The Cox diagnostics and the Aalen--Johansen analyses retain them with censoring. Small cells, especially three recent Shield dual-role players, cannot support stable subgroup conclusions.')
