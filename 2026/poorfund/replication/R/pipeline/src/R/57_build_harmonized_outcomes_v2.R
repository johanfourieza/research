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
source(file.path(root, "src", "R", "v2_design_utils.R"))
design <- load_v2_design(root)
harmonization <- yaml::read_yaml(
  file.path(root, design$inputs$outcome_harmonization)
)
if (!identical(harmonization$anchor_missing_policy, "quality_screened_zero")) {
  stop("Unexpected primary blank policy.", call. = FALSE)
}

analysis_panel_file <- file.path(root, design$planned_outputs$analysis_panel)
risk_file <- file.path(root, design$planned_outputs$risk_sets)
structural_file <- file.path(root, design$inputs$structural_missingness)
if (any(!file.exists(c(analysis_panel_file, risk_file, structural_file)))) {
  stop("Run script 30 before harmonising outcomes.", call. = FALSE)
}

panel <- readr::read_csv(
  analysis_panel_file, show_col_types = FALSE, guess_max = Inf
)
risk <- readr::read_csv(
  risk_file, show_col_types = FALSE, guess_max = Inf
)
structural <- readr::read_csv(
  structural_file, show_col_types = FALSE, guess_max = Inf
)

recorded_years <- structural |>
  dplyr::filter(recorded_by_schema) |>
  dplyr::group_by(adjudicated_canonical_target) |>
  dplyr::summarise(
    recorded_years = list(sort(unique(year))),
    .groups = "drop"
  ) |>
  tibble::deframe()

is_recorded <- function(field, years) {
  field_years <- recorded_years[[field]]
  if (is.null(field_years)) return(rep(FALSE, length(years)))
  years %in% field_years
}

strict_partition_sum <- function(data, fields) {
  fields <- intersect(fields, names(data))
  if (!length(fields)) return(rep(NA_real_, nrow(data)))
  recorded <- vapply(fields, is_recorded, logical(nrow(data)), years = data$year)
  if (is.null(dim(recorded))) recorded <- matrix(recorded, ncol = 1L)
  values <- as.matrix(data[fields])
  storage.mode(values) <- "double"
  selected <- ifelse(recorded, values, 0)
  valid <- rowSums(recorded) > 0L &
    rowSums(recorded & is.na(values)) == 0L
  answer <- rowSums(selected)
  answer[!valid] <- NA_real_
  answer
}

legacy_zero_partition_sum <- function(data, fields) {
  fields <- intersect(fields, names(data))
  if (!length(fields)) return(rep(NA_real_, nrow(data)))
  recorded <- vapply(fields, is_recorded, logical(nrow(data)), years = data$year)
  if (is.null(dim(recorded))) recorded <- matrix(recorded, ncol = 1L)
  values <- as.matrix(data[fields])
  storage.mode(values) <- "double"
  values[is.na(values)] <- 0
  answer <- rowSums(ifelse(recorded, values, 0))
  answer[rowSums(recorded) == 0L] <- NA_real_
  answer
}

quality_screened_zero_eligible <- !dplyr::coalesce(
  as.logical(panel$row_review_required), FALSE
) & !dplyr::coalesce(
  as.logical(panel$has_unparsed_numeric), FALSE
) & dplyr::coalesce(panel$high_severity_flag_count, 0L) == 0L &
  !dplyr::coalesce(as.logical(panel$has_correction), FALSE) &
  dplyr::coalesce(panel$overlapping_numeric_target_count, 0L) == 0L

quality_screened_partition_sum <- function(data, fields) {
  fields <- intersect(fields, names(data))
  if (!length(fields)) return(rep(NA_real_, nrow(data)))
  recorded <- vapply(fields, is_recorded, logical(nrow(data)), years = data$year)
  if (is.null(dim(recorded))) recorded <- matrix(recorded, ncol = 1L)
  values <- as.matrix(data[fields])
  storage.mode(values) <- "double"
  missing_recorded <- recorded & is.na(values)
  fillable <- missing_recorded & quality_screened_zero_eligible
  values[fillable] <- 0
  valid <- rowSums(recorded) > 0L &
    rowSums(recorded & is.na(values)) == 0L
  answer <- rowSums(ifelse(recorded, values, 0))
  answer[!valid] <- NA_real_
  answer
}

direct_or_partition <- function(data, direct, components, policy = "strict") {
  sum_function <- switch(
    policy,
    strict = strict_partition_sum,
    quality_screened_zero = quality_screened_partition_sum,
    legacy_zero_sensitivity = legacy_zero_partition_sum,
    stop("Unknown missing policy: ", policy, call. = FALSE)
  )
  answer <- sum_function(data, components)
  direct <- intersect(direct, names(data))
  if (!length(direct)) return(answer)
  for (field in direct) {
    use_direct <- is_recorded(field, data$year)
    direct_value <- suppressWarnings(as.numeric(data[[field]]))
    if (identical(policy, "legacy_zero_sensitivity")) {
      direct_value[is.na(direct_value)] <- 0
    }
    if (identical(policy, "quality_screened_zero")) {
      fillable <- is.na(direct_value) & quality_screened_zero_eligible
      direct_value[fillable] <- 0
    }
    answer[use_direct] <- direct_value[use_direct]
  }
  answer
}

definitions <- harmonization$derived_outcomes
scalar_names <- names(definitions)[
  vapply(definitions, function(x) {
    x$method %in% c("partition_sum", "direct_or_partition_sum")
  }, logical(1))
]

for (derived in scalar_names) {
  definition <- definitions[[derived]]
  strict_name <- paste0(derived, "__strict")
  primary_name <- paste0(derived, "__quality_screened_zero")
  zero_name <- paste0(derived, "__legacy_zero_sensitivity")
  if (identical(definition$method, "partition_sum")) {
    panel[[strict_name]] <- strict_partition_sum(panel, definition$components)
    panel[[primary_name]] <- quality_screened_partition_sum(
      panel, definition$components
    )
    panel[[zero_name]] <- legacy_zero_partition_sum(panel, definition$components)
  } else {
    panel[[strict_name]] <- direct_or_partition(
      panel, definition$direct, definition$components, policy = "strict"
    )
    panel[[primary_name]] <- direct_or_partition(
      panel, definition$direct, definition$components,
      policy = "quality_screened_zero"
    )
    panel[[zero_name]] <- direct_or_partition(
      panel, definition$direct, definition$components,
      policy = "legacy_zero_sensitivity"
    )
  }
}

# Support is assessed on the already-frozen risk-set memberships. No treatment
# effect, outcome difference, or balance model is estimated here.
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
  stop("A risk-set observation is missing from the harmonized panel.", call. = FALSE)
}

classify_support <- function(n_treated) {
  dplyr::case_when(
    n_treated >= as.integer(
      design$outcomes$support_thresholds_treated_clusters$primary_minimum
    ) ~ "primary_eligible_before_overlap",
    n_treated >= as.integer(
      design$outcomes$support_thresholds_treated_clusters$secondary_minimum
    ) ~ "secondary_limited_power",
    TRUE ~ "exploratory_only"
  )
}

support_one <- function(derived, policy) {
  definition <- definitions[[derived]]
  suffix <- if (identical(policy, "strict")) {
    "__strict"
  } else if (identical(policy, "quality_screened_zero")) {
    "__quality_screened_zero"
  } else {
    "__legacy_zero_sensitivity"
  }
  field <- paste0(derived, suffix)
  valid <- !is.na(panel[[field]][baseline_index]) &
    !is.na(panel[[field]][followup_index])
  valid_treated <- valid & risk$member_role == "treated"
  valid_control <- valid & risk$member_role == "control"
  risk_sets_with_treated <- unique(risk$risk_set_id[valid_treated])
  control_counts <- vapply(risk_sets_with_treated, function(risk_set) {
    sum(valid_control & risk$risk_set_id == risk_set)
  }, integer(1))
  treated_households <- unique(
    risk$member_analysis_household_id[valid_treated]
  )
  tibble::tibble(
    outcome = derived,
    outcome_domain = definition$domain,
    method = definition$method,
    unit = dplyr::coalesce(definition$unit, NA_character_),
    missing_policy = policy,
    primary_policy = identical(policy, "quality_screened_zero"),
    valid_treated_household_clusters = length(treated_households),
    valid_treated_safe_segments = dplyr::n_distinct(
      risk$member_panel_id_safe_seed[valid_treated]
    ),
    valid_treated_pair_memberships = sum(valid_treated),
    risk_sets_with_valid_treated = length(risk_sets_with_treated),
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
    support_class = classify_support(length(treated_households)),
    effect_estimated = FALSE,
    interpretation = definition$interpretation
  )
}

support <- purrr::map_dfr(scalar_names, function(derived) {
  dplyr::bind_rows(
    support_one(derived, "strict"),
    support_one(derived, "quality_screened_zero"),
    support_one(derived, "legacy_zero_sensitivity")
  )
}) |>
  dplyr::arrange(outcome_domain, outcome, dplyr::desc(primary_policy))

readr::write_csv(
  panel,
  file.path(root, design$planned_outputs$harmonized_panel),
  na = ""
)
readr::write_csv(
  support,
  file.path(root, design$planned_outputs$harmonized_outcome_support),
  na = ""
)

message(
  "Built ", length(scalar_names),
  " harmonized scalar outcomes under strict, quality-screened-zero, and ",
  "legacy-zero policies. ",
  "No effects were estimated."
)
