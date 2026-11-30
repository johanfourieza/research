source(file.path("src", "R", "utils.R"))

extra_packages <- c("purrr", "tidyr", "yaml")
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
config_file <- file.path(root, "config", "econometric_design_v1.yml")
if (!file.exists(config_file)) {
  stop("Missing frozen econometric design configuration.", call. = FALSE)
}
design <- yaml::read_yaml(config_file)
if (!identical(design$status, "design_frozen_no_effect_estimates")) {
  stop("Econometric design is not frozen for input construction.", call. = FALSE)
}

input_path <- function(key) file.path(root, design$inputs[[key]])
input_files <- vapply(
  c("panel", "loan_events", "structural_missingness", "entry_codebook"),
  input_path,
  character(1)
)
if (any(!file.exists(input_files))) {
  stop(
    "Missing design input(s): ",
    paste(names(input_files)[!file.exists(input_files)], collapse = ", "),
    call. = FALSE
  )
}

out_dir <- ensure_dir(file.path(root, "output", "data", "v1"))
output_path <- function(key) file.path(root, design$planned_outputs[[key]])

panel <- readr::read_csv(
  input_path("panel"), show_col_types = FALSE, guess_max = Inf
)
structural <- readr::read_csv(
  input_path("structural_missingness"),
  show_col_types = FALSE,
  guess_max = Inf
)
codebook <- readr::read_csv(
  input_path("entry_codebook"), show_col_types = FALSE, guess_max = Inf
)
schema_membership <- readr::read_csv(
  file.path(root, "output", "data", "v0", "schema_family_membership_v0.csv"),
  show_col_types = FALSE,
  guess_max = Inf
)

schema_year <- schema_membership |>
  dplyr::select(year, schema_family_id) |>
  dplyr::distinct()
if (anyDuplicated(schema_year$year)) {
  stop("A source year maps to multiple schema families.", call. = FALSE)
}

panel <- panel |>
  dplyr::left_join(schema_year, by = "year") |>
  dplyr::mutate(
    treatment_ever_verified = dplyr::coalesce(
      as.logical(jacques_treated_safe_seed), FALSE
    ),
    first_loan_year = suppressWarnings(as.integer(first_loan_year)),
    event_time_calendar = dplyr::if_else(
      treatment_ever_verified & !is.na(first_loan_year),
      year - first_loan_year,
      NA_integer_
    ),
    treatment_active_strict = treatment_ever_verified &
      !is.na(first_loan_year) & year > first_loan_year,
    loan_year_observation = treatment_ever_verified &
      !is.na(first_loan_year) & year == first_loan_year,
    primary_event_window = treatment_ever_verified &
      !is.na(event_time_calendar) &
      event_time_calendar >= -6L & event_time_calendar <= 6L &
      event_time_calendar != 0L,
    analysis_household_id = dplyr::case_when(
      treatment_ever_verified ~ paste0("JH:", jacques_manual_household_ids),
      !is.na(panel_id_safe_seed) ~ paste0("PS:", panel_id_safe_seed),
      TRUE ~ NA_character_
    )
  )

panel_safe <- panel |>
  dplyr::filter(!is.na(panel_id_safe_seed), nzchar(panel_id_safe_seed))
if (anyDuplicated(panel_safe[c("panel_id_safe_seed", "year")])) {
  stop("Safe panel contains duplicate seed-year observations.", call. = FALSE)
}
if (any(is.na(panel_safe$schema_family_id))) {
  stop("Some safe-panel observations lack a schema family.", call. = FALSE)
}

treated_seed_map <- panel_safe |>
  dplyr::filter(treatment_ever_verified) |>
  dplyr::select(
    panel_id_safe_seed, analysis_household_id, jacques_manual_household_ids,
    jacques_manual_household_count, first_loan_year,
    treated_seed_collision_flag
  ) |>
  dplyr::distinct()

if (any(is.na(treated_seed_map$first_loan_year))) {
  stop("A verified treated seed lacks a first-loan year.", call. = FALSE)
}
if (any(
  is.na(treated_seed_map$jacques_manual_household_ids) |
    !nzchar(treated_seed_map$jacques_manual_household_ids)
)) {
  stop("A verified treated seed lacks a manual household ID.", call. = FALSE)
}
if (any(treated_seed_map$jacques_manual_household_count != 1L)) {
  stop("A treated safe seed maps to more than one manual household.", call. = FALSE)
}
if (any(dplyr::coalesce(
  as.logical(treated_seed_map$treated_seed_collision_flag), FALSE
))) {
  stop("Treated safe-seed collision detected.", call. = FALSE)
}

seed_timing <- panel_safe |>
  dplyr::select(
    panel_id_safe_seed, analysis_household_id,
    treatment_ever_verified, first_loan_year
  ) |>
  dplyr::distinct()
if (anyDuplicated(seed_timing$panel_id_safe_seed)) {
  stop("Treatment timing varies within a safe panel seed.", call. = FALSE)
}

# Build treated segment/follow-up cells without inspecting outcome changes.
primary_gap <- as.integer(design$timing$maximum_primary_baseline_gap_years)
treated_split <- split(
  panel_safe[panel_safe$treatment_ever_verified, ],
  panel_safe$panel_id_safe_seed[panel_safe$treatment_ever_verified]
)
treated_pairs <- purrr::map_dfr(treated_split, function(x) {
  g <- unique(x$first_loan_year)
  if (length(g) != 1L || is.na(g)) {
    stop("Non-unique first-loan year within treated seed.", call. = FALSE)
  }
  baseline_years <- x$year[x$year < g & x$year >= g - primary_gap]
  followup_years <- sort(unique(
    x$year[x$year > g & x$year <= g +
      as.integer(design$estimand$primary_post_horizon_years[[2]])]
  ))
  if (!length(baseline_years) || !length(followup_years)) {
    return(tibble::tibble())
  }
  b <- max(baseline_years)
  tibble::tibble(
    treated_panel_id_safe_seed = unique(x$panel_id_safe_seed),
    treated_analysis_household_id = unique(x$analysis_household_id),
    first_loan_year = g,
    baseline_year = b,
    followup_year = followup_years,
    baseline_gap_years = g - b,
    event_time = followup_years - g
  )
})

if (!nrow(treated_pairs)) {
  stop("No treated segment has primary-window pre/post support.", call. = FALSE)
}
if (any(treated_pairs$event_time <= 0L | treated_pairs$event_time > 6L)) {
  stop("Primary treated pairs violate the frozen post-treatment horizon.", call. = FALSE)
}
if (any(
  treated_pairs$baseline_gap_years < 1L |
    treated_pairs$baseline_gap_years > primary_gap
)) {
  stop("Primary treated pairs violate the frozen baseline rule.", call. = FALSE)
}

risk_set_definitions <- treated_pairs |>
  dplyr::distinct(first_loan_year, baseline_year, followup_year) |>
  dplyr::arrange(first_loan_year, baseline_year, followup_year) |>
  dplyr::mutate(risk_set_id = sprintf("rs_%04d", dplyr::row_number()))

treated_pairs <- treated_pairs |>
  dplyr::left_join(
    risk_set_definitions,
    by = c("first_loan_year", "baseline_year", "followup_year")
  )

ids_by_year <- split(panel_safe$panel_id_safe_seed, panel_safe$year)
timing_lookup <- seed_timing |>
  tibble::column_to_rownames("panel_id_safe_seed")

risk_membership <- purrr::map_dfr(
  seq_len(nrow(risk_set_definitions)),
  function(index) {
    definition <- risk_set_definitions[index, ]
    b <- as.character(definition$baseline_year)
    t <- as.character(definition$followup_year)
    observed_both <- intersect(ids_by_year[[b]], ids_by_year[[t]])
    timing <- timing_lookup[observed_both, , drop = FALSE]
    eligible_control <- !timing$treatment_ever_verified |
      (!is.na(timing$first_loan_year) &
        timing$first_loan_year > definition$followup_year)
    controls <- rownames(timing)[eligible_control]
    treated <- treated_pairs |>
      dplyr::filter(risk_set_id == definition$risk_set_id) |>
      dplyr::pull(treated_panel_id_safe_seed) |>
      unique()
    if (!length(controls)) {
      stop("Risk set has no eligible controls: ", definition$risk_set_id,
           call. = FALSE)
    }
    members <- c(treated, controls)
    tibble::tibble(
      risk_set_id = definition$risk_set_id,
      first_loan_year = definition$first_loan_year,
      baseline_year = definition$baseline_year,
      followup_year = definition$followup_year,
      event_time = definition$followup_year - definition$first_loan_year,
      member_panel_id_safe_seed = members,
      member_role = c(rep("treated", length(treated)),
                      rep("control", length(controls)))
    ) |>
      dplyr::left_join(
        seed_timing |>
          dplyr::rename(
            member_panel_id_safe_seed = panel_id_safe_seed,
            member_analysis_household_id = analysis_household_id,
            member_ever_verified = treatment_ever_verified,
            member_first_loan_year = first_loan_year
          ),
        by = "member_panel_id_safe_seed"
      )
  }
)

if (anyDuplicated(risk_membership[c("risk_set_id", "member_panel_id_safe_seed")])) {
  stop("A household appears twice within a risk set.", call. = FALSE)
}
invalid_controls <- risk_membership |>
  dplyr::filter(
    member_role == "control", member_ever_verified,
    member_first_loan_year <= followup_year
  )
if (nrow(invalid_controls)) {
  stop("An already-treated household entered a control risk set.", call. = FALSE)
}

risk_set_diagnostics <- risk_membership |>
  dplyr::count(risk_set_id, member_role, name = "members") |>
  tidyr::pivot_wider(
    names_from = member_role, values_from = members, values_fill = 0L
  ) |>
  dplyr::left_join(risk_set_definitions, by = "risk_set_id") |>
  dplyr::mutate(
    event_time = followup_year - first_loan_year,
    baseline_gap_years = first_loan_year - baseline_year
  ) |>
  dplyr::arrange(first_loan_year, followup_year)

# Candidate outcome catalog is metadata-driven. No index is constructed here.
outcome_catalog <- codebook |>
  dplyr::filter(
    primary_comparable_measure_eligible,
    adjudicated_canonical_target %in% names(panel_safe)
  ) |>
  dplyr::mutate(
    outcome_domain = dplyr::case_when(
      concepts == "agricultural_output_flow" ~ "agricultural_production",
      concepts %in% c(
        "asset_stock", "agricultural_input_flow", "worker_stock",
        "land_tenure_or_area"
      ) ~ "productive_capacity_and_valued_holdings",
      concepts == "person_stock" & grepl(
        "^(enslaved|apprentice)_", adjudicated_canonical_target
      ) ~ "productive_capacity_coerced_labour_separate",
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::filter(!is.na(outcome_domain)) |>
  dplyr::select(
    outcome = adjudicated_canonical_target,
    outcome_domain, concepts, units, stock_or_flow,
    first_year, last_year, minimum_confidence
  ) |>
  dplyr::distinct()

recorded_years <- structural |>
  dplyr::filter(recorded_by_schema) |>
  dplyr::group_by(adjudicated_canonical_target) |>
  dplyr::summarise(
    recorded_years = list(sort(unique(year))),
    .groups = "drop"
  ) |>
  tibble::deframe()

panel_key <- paste(panel_safe$panel_id_safe_seed, panel_safe$year, sep = "|")
baseline_key <- paste(
  risk_membership$member_panel_id_safe_seed,
  risk_membership$baseline_year,
  sep = "|"
)
followup_key <- paste(
  risk_membership$member_panel_id_safe_seed,
  risk_membership$followup_year,
  sep = "|"
)
baseline_index <- match(baseline_key, panel_key)
followup_index <- match(followup_key, panel_key)
if (any(is.na(baseline_index)) || any(is.na(followup_index))) {
  stop("Risk-set membership lacks a required panel observation.", call. = FALSE)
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

outcome_support <- purrr::map_dfr(
  seq_len(nrow(outcome_catalog)),
  function(index) {
    item <- outcome_catalog[index, ]
    outcome <- item$outcome
    years <- recorded_years[[outcome]]
    structurally_comparable <-
      risk_membership$baseline_year %in% years &
      risk_membership$followup_year %in% years
    baseline_value <- panel_safe[[outcome]][baseline_index]
    followup_value <- panel_safe[[outcome]][followup_index]
    conservative_valid_pair <- structurally_comparable &
      !is.na(baseline_value) & !is.na(followup_value)
    valid_treated <- conservative_valid_pair &
      risk_membership$member_role == "treated"
    valid_control <- conservative_valid_pair &
      risk_membership$member_role == "control"
    risk_sets_with_treated <- unique(
      risk_membership$risk_set_id[valid_treated]
    )
    control_counts <- vapply(risk_sets_with_treated, function(risk_set) {
      sum(valid_control & risk_membership$risk_set_id == risk_set)
    }, integer(1))
    treated_households <- unique(
      risk_membership$member_analysis_household_id[valid_treated]
    )
    treated_segments <- unique(
      risk_membership$member_panel_id_safe_seed[valid_treated]
    )
    dplyr::bind_cols(
      item,
      tibble::tibble(
        recorded_source_years = length(years),
        valid_treated_household_clusters = length(treated_households),
        valid_treated_safe_segments = length(treated_segments),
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
        missing_value_policy = "conservative_numeric_nonmissing_only",
        effect_estimated = FALSE
      )
    )
  }
) |>
  dplyr::arrange(
    outcome_domain,
    dplyr::desc(valid_treated_household_clusters),
    outcome
  )

sample_flow <- tibble::tribble(
  ~stage, ~unit, ~count,
  "clean_panel", "tax_unit_rows", nrow(panel),
  "safe_panel", "tax_unit_rows", nrow(panel_safe),
  "safe_panel", "safe_segments", dplyr::n_distinct(panel_safe$panel_id_safe_seed),
  "verified_treatment", "manual_households",
  dplyr::n_distinct(treated_seed_map$analysis_household_id),
  "verified_treatment", "safe_segments", nrow(treated_seed_map),
  "primary_timing_support", "manual_households",
  dplyr::n_distinct(treated_pairs$treated_analysis_household_id),
  "primary_timing_support", "safe_segments",
  dplyr::n_distinct(treated_pairs$treated_panel_id_safe_seed),
  "primary_timing_support", "treated_segment_followup_pairs", nrow(treated_pairs),
  "risk_set_design", "risk_sets", nrow(risk_set_definitions),
  "risk_set_design", "membership_rows", nrow(risk_membership)
)

readr::write_csv(panel, output_path("analysis_panel"), na = "")
readr::write_csv(risk_membership, output_path("risk_sets"), na = "")
readr::write_csv(outcome_support, output_path("outcome_support"), na = "")
readr::write_csv(sample_flow, output_path("sample_flow"), na = "")
readr::write_csv(
  risk_set_diagnostics,
  output_path("design_diagnostics"),
  na = ""
)

manifest <- c(
  paste0("protocol_version: ", design$protocol_version),
  paste0("frozen_date: ", design$frozen_date),
  paste0("generated_at: ", format(Sys.time(), tz = "Africa/Johannesburg")),
  "",
  capture.output(utils::sessionInfo())
)
writeLines(manifest, output_path("session_manifest"), useBytes = TRUE)

message(
  "Built frozen econometric design inputs: ",
  nrow(risk_set_definitions), " risk sets, ",
  dplyr::n_distinct(treated_pairs$treated_panel_id_safe_seed),
  " treated safe segments, and ", nrow(outcome_support),
  " candidate outcome support rows. No effects were estimated."
)
