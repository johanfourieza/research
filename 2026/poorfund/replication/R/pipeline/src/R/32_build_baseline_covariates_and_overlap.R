source(file.path("src", "R", "utils.R"))

extra_packages <- c("purrr", "tidyr", "WeightIt", "yaml")
missing_packages <- extra_packages[
  !vapply(extra_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Missing required packages: ", paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

root <- find_project_root()
design <- yaml::read_yaml(
  file.path(root, "config", "econometric_design_v1.yml")
)
if (!identical(design$status, "design_frozen_no_effect_estimates")) {
  stop("Design must remain frozen during overlap construction.", call. = FALSE)
}

panel_file <- file.path(root, design$planned_outputs$harmonized_panel)
risk_file <- file.path(root, design$planned_outputs$risk_sets)
structural_file <- file.path(root, design$inputs$structural_missingness)
if (any(!file.exists(c(panel_file, risk_file, structural_file)))) {
  stop("Run scripts 30 and 31 before building baseline covariates.", call. = FALSE)
}

panel <- readr::read_csv(panel_file, show_col_types = FALSE, guess_max = Inf)
risk <- readr::read_csv(risk_file, show_col_types = FALSE, guess_max = Inf)
structural <- readr::read_csv(
  structural_file, show_col_types = FALSE, guess_max = Inf
)

panel_key <- paste(panel$panel_id_safe_seed, panel$year, sep = "|")
baseline_index <- match(
  paste(risk$member_panel_id_safe_seed, risk$baseline_year, sep = "|"),
  panel_key
)
if (any(is.na(baseline_index))) {
  stop("A risk-set baseline is absent from the harmonized panel.", call. = FALSE)
}
baseline <- panel[baseline_index, ]

recorded_years <- structural |>
  dplyr::filter(recorded_by_schema) |>
  dplyr::group_by(adjudicated_canonical_target) |>
  dplyr::summarise(years = list(sort(unique(year))), .groups = "drop") |>
  tibble::deframe()

row_zero_eligible <- !dplyr::coalesce(
  as.logical(baseline$row_review_required), FALSE
) & !dplyr::coalesce(
  as.logical(baseline$has_unparsed_numeric), FALSE
) & dplyr::coalesce(baseline$high_severity_flag_count, 0L) == 0L &
  !dplyr::coalesce(as.logical(baseline$has_correction), FALSE) &
  dplyr::coalesce(baseline$overlapping_numeric_target_count, 0L) == 0L

quality_screened_raw <- function(field) {
  if (!field %in% names(baseline)) return(rep(NA_real_, nrow(baseline)))
  years <- recorded_years[[field]]
  recorded <- if (is.null(years)) {
    rep(FALSE, nrow(baseline))
  } else {
    baseline$year %in% years
  }
  value <- suppressWarnings(as.numeric(baseline[[field]]))
  fill <- recorded & is.na(value) & row_zero_eligible
  value[fill] <- 0
  value[!recorded] <- NA_real_
  value
}

quality_field <- function(field) {
  if (!field %in% names(baseline)) return(rep(NA_real_, nrow(baseline)))
  suppressWarnings(as.numeric(baseline[[field]]))
}

# Observation history is determined only by observations at or before baseline.
years_by_seed <- split(panel$year, panel$panel_id_safe_seed)
history_keys <- risk |>
  dplyr::distinct(member_panel_id_safe_seed, baseline_year)
history <- purrr::map2_dfr(
  history_keys$member_panel_id_safe_seed,
  history_keys$baseline_year,
  function(seed, baseline_year) {
    years <- sort(unique(years_by_seed[[seed]]))
    prior <- years[years <= baseline_year]
    prior_before <- years[years < baseline_year]
    tibble::tibble(
      member_panel_id_safe_seed = seed,
      baseline_year = baseline_year,
      prior_observation_count = length(prior),
      years_since_first_observation = baseline_year - min(prior),
      years_since_previous_observation = if (length(prior_before)) {
        baseline_year - max(prior_before)
      } else {
        NA_integer_
      }
    )
  }
)

covariates <- risk |>
  dplyr::mutate(
    member_treated = as.integer(member_role == "treated"),
    baseline_field_cornet_key = baseline$field_cornet_key,
    baseline_place_name_key = baseline$place_name_key,
    baseline_grain_output = quality_field(
      "grain_output_total_volume__quality_screened_zero"
    ),
    baseline_grain_seed = quality_field(
      "grain_seed_total_volume__quality_screened_zero"
    ),
    baseline_cattle = quality_field(
      "cattle_total_harmonized__quality_screened_zero"
    ),
    baseline_horses = quality_field(
      "horses_total_harmonized__quality_screened_zero"
    ),
    baseline_transport = quality_field(
      "transport_vehicles_total_harmonized__quality_screened_zero"
    ),
    baseline_enslaved_people = quality_field(
      "enslaved_people_total_harmonized__quality_screened_zero"
    ),
    baseline_settler_household = quality_field(
      "settler_household_members_form_specific__quality_screened_zero"
    ),
    baseline_khoe_people = quality_field(
      "khoe_people_total_form_specific__quality_screened_zero"
    ),
    baseline_sheep = quality_screened_raw("sheep_total"),
    baseline_goats = quality_screened_raw("goats_total"),
    baseline_pigs = quality_screened_raw("pigs_total"),
    baseline_vines = quality_screened_raw("vines_total"),
    baseline_wine = quality_screened_raw("wine_volume_leggers"),
    baseline_brandy = quality_screened_raw("brandy_volume")
  ) |>
  dplyr::left_join(
    history,
    by = c("member_panel_id_safe_seed", "baseline_year")
  )

numeric_covariates <- c(
  "baseline_grain_output", "baseline_grain_seed", "baseline_cattle",
  "baseline_horses", "baseline_transport", "baseline_enslaved_people",
  "baseline_settler_household", "baseline_khoe_people", "baseline_sheep",
  "baseline_goats", "baseline_pigs", "baseline_vines", "baseline_wine",
  "baseline_brandy", "prior_observation_count",
  "years_since_first_observation", "years_since_previous_observation"
)

# Standardize within each risk set using only its eligible controls. Structural
# absence is common to the risk set and maps to z=0 plus availability=0.
standardize_one <- function(data, variable) {
  control <- data$member_role == "control"
  value <- data[[variable]]
  control_observed <- value[control & !is.na(value)]
  available <- length(control_observed) > 0L
  center <- if (available) mean(control_observed) else 0
  scale <- if (length(control_observed) > 1L) {
    stats::sd(control_observed)
  } else {
    0
  }
  missing <- is.na(value)
  value[missing] <- center
  z <- if (is.finite(scale) && scale > 0) {
    (value - center) / scale
  } else {
    rep(0, length(value))
  }
  tibble::tibble(
    !!paste0("z_", variable) := z,
    !!paste0("missing_", variable) := as.integer(missing),
    !!paste0("available_", variable) := as.integer(available)
  )
}

covariates <- covariates |>
  dplyr::group_by(risk_set_id) |>
  dplyr::group_modify(function(group_data, group_key) {
    standardized <- purrr::map_dfc(
      numeric_covariates,
      function(variable) standardize_one(group_data, variable)
    )
    dplyr::bind_cols(group_data, standardized)
  }) |>
  dplyr::ungroup()

# Assert that every prespecified covariate received a within-risk-set score.
expected_z <- paste0("z_", numeric_covariates)
if (!all(expected_z %in% names(covariates))) {
  stop("Within-risk-set standardization failed.", call. = FALSE)
}

# Each treated household receives equal total base mass across all follow-ups.
treated_frequency <- covariates |>
  dplyr::filter(member_treated == 1L) |>
  dplyr::count(member_analysis_household_id, name = "treated_memberships")
covariates <- covariates |>
  dplyr::left_join(treated_frequency, by = "member_analysis_household_id") |>
  dplyr::group_by(risk_set_id) |>
  dplyr::mutate(
    treated_base_weight = dplyr::if_else(
      member_treated == 1L,
      1 / treated_memberships,
      0
    ),
    treated_mass_in_risk_set = sum(treated_base_weight),
    controls_in_risk_set = sum(member_treated == 0L),
    base_membership_weight = dplyr::if_else(
      member_treated == 1L,
      treated_base_weight,
      treated_mass_in_risk_set / controls_in_risk_set
    )
  ) |>
  dplyr::ungroup()

if (any(!is.finite(covariates$base_membership_weight)) ||
    any(covariates$base_membership_weight <= 0)) {
  stop("Invalid base membership weights.", call. = FALSE)
}

# Construct nonnegative within-risk-set nearest-neighbour weights. Selection of
# K is based only on pretreatment balance and effective sample size.
distance_features <- expected_z[vapply(
  covariates[expected_z], function(x) stats::sd(x) > 0, logical(1)
)]
if (!length(distance_features)) {
  stop("No baseline covariate varies for distance matching.", call. = FALSE)
}

build_neighbor_weights <- function(k) {
  weights <- numeric(nrow(covariates))
  risk_indices <- split(seq_len(nrow(covariates)), covariates$risk_set_id)
  for (indices in risk_indices) {
    treated_indices <- indices[covariates$member_treated[indices] == 1L]
    control_indices <- indices[covariates$member_treated[indices] == 0L]
    control_matrix <- as.matrix(covariates[control_indices, distance_features])
    for (treated_index in treated_indices) {
      treated_vector <- as.numeric(covariates[treated_index, distance_features])
      distance <- sqrt(rowMeans(
        sweep(control_matrix, 2L, treated_vector, FUN = "-")^2
      ))
      neighbors <- control_indices[
        order(distance, covariates$member_panel_id_safe_seed[control_indices])[
          seq_len(min(k, length(control_indices)))
        ]
      ]
      treated_mass <- covariates$base_membership_weight[treated_index]
      weights[treated_index] <- weights[treated_index] + treated_mass
      weights[neighbors] <- weights[neighbors] + treated_mass / length(neighbors)
    }
  }
  weights
}

balance_one <- function(variable, weights) {
  treated <- covariates$member_treated == 1L
  x <- covariates[[variable]]
  base_t <- weighted.mean(
    x[treated], covariates$base_membership_weight[treated]
  )
  base_c <- weighted.mean(
    x[!treated], covariates$base_membership_weight[!treated]
  )
  weighted_t <- weighted.mean(
    x[treated], weights[treated]
  )
  weighted_c <- weighted.mean(
    x[!treated], weights[!treated]
  )
  tibble::tibble(
    diagnostic_type = "numeric_balance",
    variable = variable,
    base_treated_mean = base_t,
    base_control_mean = base_c,
    base_standardized_difference = base_t - base_c,
    weighted_treated_mean = weighted_t,
    weighted_control_mean = weighted_c,
    weighted_standardized_difference = weighted_t - weighted_c,
    absolute_weighted_difference = abs(weighted_t - weighted_c),
    passes_target_0_10 = abs(weighted_t - weighted_c) <=
      design$overlap$standardized_difference_target,
    passes_primary_maximum_0_20 = abs(weighted_t - weighted_c) <=
      design$overlap$standardized_difference_primary_maximum
  )
}

k_candidates <- as.integer(unlist(design$overlap$nearest_control_candidates))
candidate_results <- purrr::map(k_candidates, function(k) {
  weights <- build_neighbor_weights(k)
  balance <- purrr::map_dfr(expected_z, balance_one, weights = weights)
  control_weights <- weights[covariates$member_treated == 0L]
  summary <- tibble::tibble(
    k_neighbors = k,
    maximum_absolute_smd = max(balance$absolute_weighted_difference),
    mean_absolute_smd = mean(balance$absolute_weighted_difference),
    control_effective_sample_size =
      sum(control_weights)^2 / sum(control_weights^2),
    maximum_control_weight_share =
      max(control_weights) / sum(control_weights),
    passes_target_0_10 = maximum_absolute_smd <=
      design$overlap$standardized_difference_target,
    passes_primary_maximum_0_20 = maximum_absolute_smd <=
      design$overlap$standardized_difference_primary_maximum
  )
  list(weights = weights, balance = balance, summary = summary)
})

candidate_summary <- dplyr::bind_rows(purrr::map(candidate_results, "summary"))
eligible_target <- which(candidate_summary$passes_target_0_10)
eligible_maximum <- which(candidate_summary$passes_primary_maximum_0_20)
if (length(eligible_target)) {
  selected_index <- eligible_target[
    which.max(candidate_summary$control_effective_sample_size[eligible_target])
  ]
  selection_tier <- "target_0_10"
} else if (length(eligible_maximum)) {
  selected_index <- eligible_maximum[
    which.max(candidate_summary$control_effective_sample_size[eligible_maximum])
  ]
  selection_tier <- "maximum_0_20"
} else {
  selected_index <- which.min(candidate_summary$maximum_absolute_smd)
  selection_tier <- "failed_primary_balance_gate"
}

selected <- candidate_results[[selected_index]]
covariates$analysis_weight <- selected$weights
covariates$selected_k_neighbors <-
  candidate_summary$k_neighbors[selected_index]
covariates$weight_method <- "nearest_neighbor"
balance <- selected$balance |>
  dplyr::mutate(
    selected_k_neighbors = candidate_summary$k_neighbors[selected_index],
    selection_tier = selection_tier
  )

# If pure KNN cannot satisfy the prespecified 0.20 gate, refine the largest
# prespecified neighbor pool by entropy calibration. Working on the reduced
# common-support pool avoids the computational failure of calibrating all
# 88,024 duplicated memberships at once.
if (
  isTRUE(design$overlap$entropy_refinement_if_knn_fails_0_20) &&
    max(balance$absolute_weighted_difference) >
      design$overlap$standardized_difference_primary_maximum
) {
  pool_k <- as.integer(design$overlap$entropy_refinement_pool_k)
  pool_index <- match(pool_k, candidate_summary$k_neighbors)
  if (is.na(pool_index)) {
    stop("Entropy refinement pool K is not a candidate.", call. = FALSE)
  }
  pool_weights <- candidate_results[[pool_index]]$weights
  calibration_indices <- which(pool_weights > 0)
  calibration_data <- covariates[calibration_indices, ]
  calibration_formula <- stats::as.formula(paste(
    "member_treated ~ factor(risk_set_id) +",
    paste(distance_features, collapse = " + ")
  ))
  set.seed(as.integer(design$inference$random_seed))
  calibration_fit <- WeightIt::weightit(
    calibration_formula,
    data = calibration_data,
    method = "ebal",
    estimand = "ATT",
    s.weights = pool_weights[calibration_indices],
    include.obj = TRUE
  )
  calibrated <- numeric(nrow(covariates))
  calibrated[calibration_indices] <-
    as.numeric(calibration_fit$weights) * pool_weights[calibration_indices]
  # Enforce equal treated/control mass within every risk set after calibration.
  calibrated_frame <- covariates |>
    dplyr::mutate(calibrated = calibrated) |>
    dplyr::group_by(risk_set_id) |>
    dplyr::mutate(
      calibrated_treated_mass = sum(calibrated[member_treated == 1L]),
      calibrated_control_mass = sum(calibrated[member_treated == 0L]),
      calibrated = dplyr::if_else(
        member_treated == 1L,
        calibrated,
        calibrated * calibrated_treated_mass / calibrated_control_mass
      )
    ) |>
    dplyr::ungroup()
  calibrated <- calibrated_frame$calibrated
  calibrated_balance <- purrr::map_dfr(
    expected_z, balance_one, weights = calibrated
  ) |>
    dplyr::mutate(
      selected_k_neighbors = pool_k,
      selection_tier = "knn_pool_entropy_refined"
    )
  if (
    max(calibrated_balance$absolute_weighted_difference) <
      max(balance$absolute_weighted_difference)
  ) {
    covariates$analysis_weight <- calibrated
    covariates$selected_k_neighbors <- pool_k
    covariates$weight_method <- "knn_pool_entropy_refined"
    balance <- calibrated_balance
    selection_tier <- "knn_pool_entropy_refined"
  }
}

if (any(!is.finite(covariates$analysis_weight)) ||
    any(covariates$analysis_weight < 0)) {
  stop("Nearest-neighbour matching produced invalid weights.", call. = FALSE)
}

control_weights <- covariates$analysis_weight[covariates$member_treated == 0L]
risk_set_weight_diagnostics <- covariates |>
  dplyr::filter(member_treated == 0L, analysis_weight > 0) |>
  dplyr::group_by(risk_set_id) |>
  dplyr::summarise(
    positive_weight_controls = dplyr::n(),
    control_effective_sample_size =
      sum(analysis_weight)^2 / sum(analysis_weight^2),
    maximum_control_weight_share = max(analysis_weight) / sum(analysis_weight),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    primary_overlap_eligible =
      control_effective_sample_size >=
        design$overlap$primary_risk_set_minimum_control_ess &
      maximum_control_weight_share <=
        design$overlap$primary_risk_set_maximum_control_weight_share,
    relaxed_overlap_eligible =
      control_effective_sample_size >=
        design$overlap$relaxed_risk_set_minimum_control_ess &
      maximum_control_weight_share <=
        design$overlap$relaxed_risk_set_maximum_control_weight_share
  )

covariates <- covariates |>
  dplyr::left_join(
    risk_set_weight_diagnostics |>
      dplyr::select(
        risk_set_id, primary_overlap_eligible, relaxed_overlap_eligible
      ),
    by = "risk_set_id"
  ) |>
  dplyr::mutate(
    analysis_weight_primary = dplyr::if_else(
      primary_overlap_eligible, analysis_weight, 0
    ),
    analysis_weight_relaxed = dplyr::if_else(
      relaxed_overlap_eligible, analysis_weight, 0
    )
  )

overall_summary <- tibble::tibble(
  diagnostic_type = "weight_summary",
  variable = c(
    "control_effective_sample_size", "maximum_control_weight_share",
    "risk_sets", "treated_households"
  ),
  value = c(
    sum(control_weights)^2 / sum(control_weights^2),
    max(control_weights) / sum(control_weights),
    dplyr::n_distinct(covariates$risk_set_id),
    dplyr::n_distinct(
      covariates$member_analysis_household_id[covariates$member_treated == 1L]
    )
  )
)

candidate_diagnostics <- candidate_summary |>
  dplyr::mutate(
    diagnostic_type = "neighbor_candidate",
    variable = paste0("k_", k_neighbors),
    selected = dplyr::row_number() == selected_index,
    selection_tier = selection_tier
  )

risk_set_diagnostic_rows <- risk_set_weight_diagnostics |>
  dplyr::mutate(
    diagnostic_type = "risk_set_weight_summary",
    variable = risk_set_id
  )

overlap_diagnostics <- dplyr::bind_rows(
  balance,
  overall_summary,
  candidate_diagnostics,
  risk_set_diagnostic_rows
)

geographic_support <- covariates |>
  dplyr::group_by(risk_set_id) |>
  dplyr::group_modify(function(.x, .y) {
    treated_rows <- .x[.x$member_treated == 1L, ]
    controls <- .x[.x$member_treated == 0L, ]
    purrr::map_dfr(seq_len(nrow(treated_rows)), function(index) {
      field <- treated_rows$baseline_field_cornet_key[index]
      place <- treated_rows$baseline_place_name_key[index]
      tibble::tibble(
        treated_analysis_household_id =
          treated_rows$member_analysis_household_id[index],
        treated_panel_id_safe_seed =
          treated_rows$member_panel_id_safe_seed[index],
        same_field_cornet_controls = if (!is.na(field) && nzchar(field)) {
          sum(controls$baseline_field_cornet_key == field, na.rm = TRUE)
        } else {
          NA_integer_
        },
        same_place_controls = if (!is.na(place) && nzchar(place)) {
          sum(controls$baseline_place_name_key == place, na.rm = TRUE)
        } else {
          NA_integer_
        }
      )
    })
  }) |>
  dplyr::ungroup()

readr::write_csv(
  covariates |>
    dplyr::select(
      risk_set_id, first_loan_year, baseline_year, followup_year, event_time,
      member_panel_id_safe_seed, member_analysis_household_id, member_role,
      member_treated, dplyr::all_of(numeric_covariates),
      baseline_field_cornet_key, baseline_place_name_key,
      dplyr::all_of(expected_z),
      dplyr::starts_with("missing_"), dplyr::starts_with("available_")
    ),
  file.path(root, design$planned_outputs$baseline_covariates),
  na = ""
)
readr::write_csv(
  covariates |>
    dplyr::select(
      risk_set_id, member_panel_id_safe_seed, member_analysis_household_id,
      member_role, member_treated, base_membership_weight,
      selected_k_neighbors, weight_method,
      primary_overlap_eligible, relaxed_overlap_eligible,
      analysis_weight, analysis_weight_primary, analysis_weight_relaxed
    ),
  file.path(root, design$planned_outputs$preliminary_weights),
  na = ""
)
readr::write_csv(
  overlap_diagnostics,
  file.path(root, design$planned_outputs$overlap_diagnostics),
  na = ""
)
readr::write_csv(
  geographic_support,
  file.path(root, design$planned_outputs$geographic_support),
  na = ""
)

message(
  "Built baseline covariates and selected ",
  unique(covariates$selected_k_neighbors),
  "-nearest-control pool with ", unique(covariates$weight_method),
  " weights for ",
  nrow(covariates), " risk-set memberships. Maximum weighted absolute ",
  "standardized difference: ",
  format(max(balance$absolute_weighted_difference), digits = 3),
  ". No treatment effects were estimated."
)
