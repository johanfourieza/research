source(file.path("src", "R", "utils.R"))

extra_packages <- c("purrr", "yaml")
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
  stop("Design must remain frozen during outcome construction.", call. = FALSE)
}

panel_file <- file.path(root, design$planned_outputs$harmonized_panel)
risk_file <- file.path(root, design$planned_outputs$risk_sets)
weight_file <- file.path(root, design$planned_outputs$preliminary_weights)
structural_file <- file.path(root, design$inputs$structural_missingness)
if (any(!file.exists(c(panel_file, risk_file, weight_file, structural_file)))) {
  stop("Run scripts 30-32 before constructing risk-set outcomes.", call. = FALSE)
}

panel <- readr::read_csv(panel_file, show_col_types = FALSE, guess_max = Inf)
risk <- readr::read_csv(risk_file, show_col_types = FALSE, guess_max = Inf)
weights <- readr::read_csv(weight_file, show_col_types = FALSE, guess_max = Inf)
structural <- readr::read_csv(
  structural_file, show_col_types = FALSE, guess_max = Inf
)

risk <- risk |>
  dplyr::left_join(
    weights,
    by = c(
      "risk_set_id", "member_panel_id_safe_seed",
      "member_analysis_household_id", "member_role"
    ),
    suffix = c("", "_weight")
  )
if (any(is.na(risk$analysis_weight))) {
  stop("A risk-set membership lacks design weights.", call. = FALSE)
}

panel_key <- paste(panel$panel_id_safe_seed, panel$year, sep = "|")
baseline_index <- match(
  paste(risk$member_panel_id_safe_seed, risk$baseline_year, sep = "|"),
  panel_key
)
followup_index <- match(
  paste(risk$member_panel_id_safe_seed, risk$followup_year, sep = "|"),
  panel_key
)
if (any(is.na(baseline_index)) || any(is.na(followup_index))) {
  stop("A risk-set outcome observation is absent from the panel.", call. = FALSE)
}

recorded_years <- structural |>
  dplyr::filter(recorded_by_schema) |>
  dplyr::group_by(adjudicated_canonical_target) |>
  dplyr::summarise(years = list(sort(unique(year))), .groups = "drop") |>
  tibble::deframe()

row_zero_eligible <- function(index) {
  !dplyr::coalesce(as.logical(panel$row_review_required[index]), FALSE) &
    !dplyr::coalesce(as.logical(panel$has_unparsed_numeric[index]), FALSE) &
    dplyr::coalesce(panel$high_severity_flag_count[index], 0L) == 0L &
    !dplyr::coalesce(as.logical(panel$has_correction[index]), FALSE) &
    dplyr::coalesce(panel$overlapping_numeric_target_count[index], 0L) == 0L
}

quality_raw_at <- function(field, index, year) {
  if (!field %in% names(panel)) return(rep(NA_real_, length(index)))
  years <- recorded_years[[field]]
  recorded <- if (is.null(years)) rep(FALSE, length(index)) else year %in% years
  value <- suppressWarnings(as.numeric(panel[[field]][index]))
  fill <- recorded & is.na(value) & row_zero_eligible(index)
  value[fill] <- 0
  value[!recorded] <- NA_real_
  value
}

harmonized_at <- function(field, index) {
  if (!field %in% names(panel)) return(rep(NA_real_, length(index)))
  suppressWarnings(as.numeric(panel[[field]][index]))
}

component_sources <- list(
  grain_output = list(
    type = "harmonized",
    field = "grain_output_total_volume__quality_screened_zero"
  ),
  grain_seed = list(
    type = "harmonized",
    field = "grain_seed_total_volume__quality_screened_zero"
  ),
  cattle = list(
    type = "harmonized",
    field = "cattle_total_harmonized__quality_screened_zero"
  ),
  horses = list(
    type = "harmonized",
    field = "horses_total_harmonized__quality_screened_zero"
  ),
  transport = list(
    type = "harmonized",
    field = "transport_vehicles_total_harmonized__quality_screened_zero"
  ),
  enslaved_people = list(
    type = "harmonized",
    field = "enslaved_people_total_harmonized__quality_screened_zero"
  ),
  sheep = list(type = "raw", field = "sheep_total"),
  goats = list(type = "raw", field = "goats_total"),
  pigs = list(type = "raw", field = "pigs_total"),
  vines = list(type = "raw", field = "vines_total"),
  wine = list(type = "raw", field = "wine_volume_leggers"),
  brandy = list(type = "raw", field = "brandy_volume")
)

outcomes <- risk
for (component in names(component_sources)) {
  source <- component_sources[[component]]
  if (identical(source$type, "harmonized")) {
    baseline_value <- harmonized_at(source$field, baseline_index)
    followup_value <- harmonized_at(source$field, followup_index)
  } else {
    baseline_value <- quality_raw_at(
      source$field, baseline_index, risk$baseline_year
    )
    followup_value <- quality_raw_at(
      source$field, followup_index, risk$followup_year
    )
  }
  outcomes[[paste0("baseline_", component)]] <- baseline_value
  outcomes[[paste0("followup_", component)]] <- followup_value
  outcomes[[paste0("change_level_", component)]] <-
    followup_value - baseline_value
  outcomes[[paste0("change_ihs_", component)]] <-
    asinh(followup_value) - asinh(baseline_value)
}

domain_components <- list(
  production = c("grain_output", "wine", "brandy"),
  capacity = c(
    "grain_seed", "cattle", "horses", "transport", "sheep", "goats",
    "pigs", "vines"
  )
)

build_change_index <- function(data, components, domain) {
  change_fields <- paste0("change_ihs_", components)
  controls <- data$member_role == "control"
  selected <- change_fields[vapply(change_fields, function(field) {
    x <- data[[field]][controls]
    x <- x[!is.na(x)]
    length(x) >= 5L && is.finite(stats::sd(x)) && stats::sd(x) > 0
  }, logical(1))]
  index <- rep(NA_real_, nrow(data))
  if (length(selected)) {
    standardized <- vapply(selected, function(field) {
      control_x <- data[[field]][controls]
      center <- mean(control_x, na.rm = TRUE)
      scale <- stats::sd(control_x, na.rm = TRUE)
      (data[[field]] - center) / scale
    }, numeric(nrow(data)))
    if (is.null(dim(standardized))) {
      standardized <- matrix(standardized, ncol = 1L)
    }
    complete <- rowSums(is.na(standardized)) == 0L
    index[complete] <- rowMeans(standardized[complete, , drop = FALSE])
  }
  tibble::tibble(
    !!paste0(domain, "_change_index") := index,
    !!paste0(domain, "_index_component_count") := length(selected),
    !!paste0(domain, "_index_signature") := paste(
      sub("^change_ihs_", "", selected), collapse = " | "
    )
  )
}

outcomes <- outcomes |>
  dplyr::group_by(risk_set_id) |>
  dplyr::group_modify(function(group_data, group_key) {
    production <- build_change_index(
      group_data, domain_components$production, "production"
    )
    capacity <- build_change_index(
      group_data, domain_components$capacity, "capacity"
    )
    dplyr::bind_cols(group_data, production, capacity)
  }) |>
  dplyr::ungroup()

support_one <- function(domain) {
  field <- paste0(domain, "_change_index")
  component_count <- paste0(domain, "_index_component_count")
  for_primary <- outcomes$primary_overlap_eligible & !is.na(outcomes[[field]])
  treated_valid <- for_primary & outcomes$member_role == "treated"
  control_valid <- for_primary & outcomes$member_role == "control"
  risk_sets <- unique(outcomes$risk_set_id[treated_valid])
  control_counts <- vapply(risk_sets, function(risk_set) {
    sum(control_valid & outcomes$risk_set_id == risk_set)
  }, integer(1))
  tibble::tibble(
    domain = domain,
    primary_overlap_only = TRUE,
    treated_household_clusters = dplyr::n_distinct(
      outcomes$member_analysis_household_id[treated_valid]
    ),
    treated_safe_segments = dplyr::n_distinct(
      outcomes$member_panel_id_safe_seed[treated_valid]
    ),
    treated_pair_memberships = sum(treated_valid),
    risk_sets_with_treated = length(risk_sets),
    median_index_components = stats::median(
      outcomes[[component_count]][treated_valid]
    ),
    minimum_index_components = min(
      outcomes[[component_count]][treated_valid], na.rm = TRUE
    ),
    median_valid_controls = if (length(control_counts)) {
      stats::median(control_counts)
    } else {
      NA_real_
    },
    minimum_valid_controls = if (length(control_counts)) {
      min(control_counts)
    } else {
      NA_integer_
    },
    effect_estimated = FALSE
  )
}

support <- dplyr::bind_rows(
  support_one("production"),
  support_one("capacity")
)

readr::write_csv(
  outcomes,
  file.path(root, design$planned_outputs$risk_set_outcomes),
  na = ""
)
readr::write_csv(
  support,
  file.path(root, design$planned_outputs$domain_index_support),
  na = ""
)

message(
  "Built risk-set-specific production and capacity change indexes. ",
  "No treated-control effects or treated outcome summaries were estimated."
)
