load_v2_design <- function(root) {
  base_file <- file.path(root, "config", "econometric_design_v1.yml")
  v2_file <- file.path(root, "config", "econometric_design_v2_draft.yml")
  if (any(!file.exists(c(base_file, v2_file)))) {
    stop("Missing version-one base design or version-two overlay.",
         call. = FALSE)
  }
  base <- yaml::read_yaml(base_file)
  overlay <- yaml::read_yaml(v2_file)
  design <- utils::modifyList(base, overlay, keep.null = TRUE)
  declared_v2_output_keys <- names(overlay$planned_outputs)
  inherited_output_keys <- setdiff(
    names(design$planned_outputs), declared_v2_output_keys
  )
  design$planned_outputs[inherited_output_keys] <- NULL
  if (any(grepl(
    "^output/(data|figures)/v1/",
    unlist(design$planned_outputs), ignore.case = TRUE
  ))) {
    stop("A version-two planned output points into the frozen v1 tree.",
         call. = FALSE)
  }
  if (!isTRUE(design$analysis_authorization$gate_g2_user_signoff) ||
      !isTRUE(design$analysis_authorization$diagnostics_and_simulation_authorized)) {
    stop("The limited version-two diagnostic tranche is not authorized.",
         call. = FALSE)
  }
  cohort <- Sys.getenv("CHURCH_CREDIT_V2_COHORT", "all_clean")
  allowed_cohorts <- c(
    "all_clean", "strict_explicit_cassa", "exclude_kusting",
    "conventional_cassa", "single_clean_advance",
    "censor_at_second_clean_advance"
  )
  if (!cohort %in% allowed_cohorts) {
    stop("Unsupported CHURCH_CREDIT_V2_COHORT: ", cohort,
         call. = FALSE)
  }
  design$v2_analysis_cohort <- cohort
  if (cohort != "all_clean") {
    frozen_keys <- c("frozen_events", "frozen_households", "freeze_manifest")
    for (key in setdiff(names(design$planned_outputs), frozen_keys)) {
      path <- design$planned_outputs[[key]]
      path <- sub(
        "^output/data/v2/",
        paste0("output/data/v2/sensitivity_", cohort, "/"),
        path
      )
      path <- sub(
        "^output/figures/v2/",
        paste0("output/figures/v2/sensitivity_", cohort, "/"),
        path
      )
      design$planned_outputs[[key]] <- path
    }
  }
  design
}

assert_v2_simulation_gate <- function(simulation) {
  required <- c(
    "passes_support", "passes_bias", "passes_rejection",
    "passes_coverage"
  )
  if (!all(required %in% names(simulation))) {
    stop("The version-two simulation file lacks required gate fields.",
         call. = FALSE)
  }
  if (!all(
    simulation$passes_support & simulation$passes_bias &
      simulation$passes_rejection &
      simulation$passes_coverage
  )) {
    stop("The prespecified version-two simulation gate did not pass.",
         call. = FALSE)
  }
  invisible(TRUE)
}
