# Descriptive selection analysis: who received church credit.
#
# This script is DESCRIPTIVE ONLY. It estimates no treatment effect and feeds
# nothing back into the frozen causal design (protocol v1.1 sections 7.5, 10,
# 15). It documents the fund's allocation: how verified recipients compare with
# never-recipient households in observable productive standing, inequality, and
# unconditional trajectories in the general (unweighted, unmatched) panel.
#
# Three outputs, all labelled tier = "descriptive_selection":
#   1. selection_descriptives_v1.csv  - recipient vs never-recipient household
#      characteristics (pre-exposure rows for recipients).
#   2. selection_gini_v1.csv          - Gini coefficients and distribution
#      position of recipients within the never-recipient wealth distribution,
#      using a fixed-price wealth basket (below). Lorenz points are written to
#      selection_lorenz_v1.csv.
#   3. selection_general_trajectories_v1.csv - unweighted event-study
#      coefficients around first recorded exposure in the full safe panel, with
#      a joint Wald test of the pre-exposure coefficients. This is a diagnostic
#      description of allocation, not an effect estimate: the frozen design
#      never assumed unconditional parallel trends in the general population.
#
# Fixed-price wealth basket. Prices are the thesis basket (Theron, honours
# thesis Table 3.1; source: Pretorius 2025, "Inequality and the Persistence of
# Family Wealth"), in Rijksdaalders at fixed circa-1750 prices. The legacy
# panel's collapsed columns are mapped onto the current schema-aware canonical
# fields; mutually exclusive schema variants of one legacy concept share its
# price. Deviations from the thesis basket, all documented here:
#   - grain "koorn" and the late aggregate grain field are priced as wheat;
#     combined bread-and-seed grain fields are priced at their crop price;
#   - generic cattle_total carries the thesis generic-cattle price (4.15);
#   - unspecified-sex enslaved children carry the mean of the thesis
#     daughter/son prices; unspecified-sex adults the mean adult price;
#   - late combined livestock fields (sheep+goats[+pigs]), carriages,
#     wine in unspecified units, side weapons, calves, donkeys, hay and
#     servants are excluded, as in the thesis.
# Valuation uses the same recorded-by-schema and quality-screened-zero logic
# as script 31: within quality-screened rows, a blank in a field recorded by
# that year's form counts as zero; fields absent from the form contribute
# nothing; rows with no recorded basket field, or unresolved blanks on
# non-screened rows, are invalid (NA). Structural non-recording is never
# converted to zero.

source(file.path("src", "R", "utils.R"))

extra_packages <- c("fixest", "purrr", "tidyr", "yaml")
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
source(file.path(root, "src", "R", "leap_theme.R"))
design <- yaml::read_yaml(
  file.path(root, "config", "econometric_design_v1.yml")
)
if (!identical(design$status, "design_frozen_no_effect_estimates")) {
  stop("Econometric design must remain frozen.", call. = FALSE)
}

v1 <- file.path(root, "output", "data", "v1")
figure_directory <- file.path(root, "output", "figures", "v1")
paper_directory <- file.path(root, "paper")

harmonized_file <- file.path(root, design$planned_outputs$harmonized_panel)
structural_file <- file.path(root, design$inputs$structural_missingness)
if (any(!file.exists(c(harmonized_file, structural_file)))) {
  stop("Run scripts 30-31 before the selection description.", call. = FALSE)
}

panel <- readr::read_csv(
  harmonized_file, show_col_types = FALSE, guess_max = Inf
)
structural <- readr::read_csv(
  structural_file, show_col_types = FALSE, guess_max = Inf
)

panel_safe <- panel |>
  dplyr::filter(!is.na(panel_id_safe_seed), nzchar(panel_id_safe_seed)) |>
  dplyr::mutate(
    treatment_ever_verified = dplyr::coalesce(
      as.logical(treatment_ever_verified), FALSE
    )
  )

# ---------------------------------------------------------------------------
# Fixed-price wealth basket (Rijksdaalders, circa-1750 prices)
# ---------------------------------------------------------------------------

BASKET_PRICES <- c(
  # agricultural products
  wheat_output_volume = 2.50,
  grain_koorn_output_volume = 2.50,
  aggregate_grain_output_volume = 2.50,
  wheat_bread_and_seed_grain_volume = 2.50,
  barley_output_volume = 0.67,
  barley_seed_grain_volume = 0.67,
  oat_output_volume = 1.00,
  rye_output_volume = 0.93,
  rye_bread_and_seed_grain_volume = 0.93,
  vines_total = 0.09,
  # enslaved people (thesis prices; unspecified categories at category means)
  enslaved_female_adult_or_unspecified_threshold = 140.63,
  enslaved_female_over_14 = 140.63,
  enslaved_female_over_20 = 140.63,
  enslaved_male_adult_or_unspecified_threshold = 139.81,
  enslaved_male_over_16 = 139.81,
  enslaved_female_child_unspecified_threshold = 50.25,
  enslaved_female_under_14 = 50.25,
  enslaved_female_under_20 = 50.25,
  enslaved_male_child_unspecified_threshold = 79.00,
  enslaved_male_under_16 = 79.00,
  enslaved_both_or_unspecified_child_unspecified_threshold = 64.63,
  enslaved_NA_child_unspecified_threshold = 64.63,
  enslaved_NA_adult_or_unspecified_threshold = 140.22,
  # transport
  wagons_total = 16.56,
  carts_total = 1.50,
  # alcohol production
  brandy_volume = 28.50,
  wine_volume_leggers = 21.25,
  # weapons
  pistols_total = 5.13,
  snaphaanen_or_carbines_total = 2.88,
  swords_total = 2.50,
  # livestock
  horses_total = 6.69,
  horses_breeding_total = 6.69,
  horses_riding_or_carriage_total = 6.69,
  horses_trade_or_agriculture_total = 6.69,
  cattle_total = 4.15,
  cattle_work_oxen_total = 1.66,
  cattle_cows_total = 4.33,
  cattle_breeding_total = 2.98,
  cattle_heifers_total = 4.78,
  sheep_total = 0.36,
  sheep_breeding_total = 0.36,
  sheep_wethers_total = 0.36,
  sheep_spanish_total = 0.36,
  sheep_wool_total = 0.36,
  goats_total = 0.20,
  pigs_total = 0.81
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

quality_screened_eligible <- !dplyr::coalesce(
  as.logical(panel_safe$row_review_required), FALSE
) & !dplyr::coalesce(
  as.logical(panel_safe$has_unparsed_numeric), FALSE
) & dplyr::coalesce(panel_safe$high_severity_flag_count, 0L) == 0L &
  !dplyr::coalesce(as.logical(panel_safe$has_correction), FALSE) &
  dplyr::coalesce(panel_safe$overlapping_numeric_target_count, 0L) == 0L

# Priced analogue of script 31's quality_screened_partition_sum: value the
# recorded basket fields at fixed prices; blanks count as zero only on
# quality-screened rows; rows with no recorded basket field are invalid.
basket_fields <- intersect(names(BASKET_PRICES), names(panel_safe))
recorded <- vapply(
  basket_fields, is_recorded, logical(nrow(panel_safe)),
  years = panel_safe$year
)
values <- as.matrix(panel_safe[basket_fields])
storage.mode(values) <- "double"
fillable <- recorded & is.na(values) & quality_screened_eligible
values[fillable] <- 0
priced <- sweep(values, 2L, BASKET_PRICES[basket_fields], `*`)
basket_valid <- rowSums(recorded) > 0L &
  rowSums(recorded & is.na(values)) == 0L
panel_safe$basket_wealth <- rowSums(ifelse(recorded, priced, 0))
panel_safe$basket_wealth[!basket_valid] <- NA_real_

# ---------------------------------------------------------------------------
# 1. Recipient vs never-recipient household characteristics
# ---------------------------------------------------------------------------

characteristic_fields <- c(
  basket_wealth = "basket_wealth",
  grain_output = "grain_output_total_volume__quality_screened_zero",
  grain_seed = "grain_seed_total_volume__quality_screened_zero",
  wine_leggers = "wine_volume_leggers",
  cattle = "cattle_total_harmonized__quality_screened_zero",
  horses = "horses_total_harmonized__quality_screened_zero",
  sheep = "sheep_total",
  vines = "vines_total",
  enslaved_people = "enslaved_people_total_harmonized__quality_screened_zero",
  settler_household_members =
    "settler_household_members_form_specific__quality_screened_zero"
)

description_rows <- panel_safe |>
  dplyr::filter(
    !treatment_ever_verified |
      (!is.na(event_time_calendar) & event_time_calendar < 0L)
  ) |>
  dplyr::mutate(
    group = dplyr::if_else(
      treatment_ever_verified,
      "recipient_pre_exposure",
      "never_recipient"
    )
  )

household_means <- description_rows |>
  dplyr::group_by(group, analysis_household_id) |>
  dplyr::summarise(
    dplyr::across(
      dplyr::all_of(unname(characteristic_fields)),
      \(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

selection_descriptives <- purrr::map_dfr(
  names(characteristic_fields),
  function(label) {
    field <- characteristic_fields[[label]]
    household_means |>
      dplyr::filter(!is.na(.data[[field]])) |>
      dplyr::group_by(group) |>
      dplyr::summarise(
        households = dplyr::n(),
        mean = mean(.data[[field]]),
        median = stats::median(.data[[field]]),
        share_positive = mean(.data[[field]] > 0),
        .groups = "drop"
      ) |>
      dplyr::mutate(variable = label, .before = 1)
  }
) |>
  dplyr::mutate(tier = "descriptive_selection")

# ---------------------------------------------------------------------------
# 2. Inequality: Gini, Lorenz, and recipients' position in the distribution
# ---------------------------------------------------------------------------

gini_coefficient <- function(x) {
  x <- sort(x)
  n <- length(x)
  if (n < 2L || sum(x) <= 0) return(NA_real_)
  2 * sum(seq_len(n) * x) / (n * sum(x)) - (n + 1) / n
}

lorenz_points <- function(x, points = 200L) {
  x <- sort(x)
  cumulative <- cumsum(x) / sum(x)
  index <- unique(pmax(1L, round(seq_len(points) / points * length(x))))
  tibble::tibble(
    population_share = index / length(x),
    wealth_share = cumulative[index]
  )
}

# Thesis convention: one value per household (mean over its observed years),
# pooled across the panel, restricted to positive recorded wealth. The
# documented Cloete outlier stays in (design outlier policy); an
# excluding-variant is reported alongside.
wealth_households <- panel_safe |>
  dplyr::filter(!is.na(basket_wealth)) |>
  dplyr::group_by(
    analysis_household_id,
    recipient = treatment_ever_verified
  ) |>
  dplyr::summarise(
    household_wealth = mean(basket_wealth),
    cloete_outlier = any(
      grepl("cloete", primary_name_ordered_key, ignore.case = TRUE) &
        grepl("hendrik", primary_name_ordered_key, ignore.case = TRUE)
    ),
    .groups = "drop"
  ) |>
  dplyr::filter(household_wealth > 0)

gini_summary <- dplyr::bind_rows(
  wealth_households |>
    dplyr::group_by(recipient) |>
    dplyr::summarise(
      variant = "all_households",
      households = dplyr::n(),
      gini = gini_coefficient(household_wealth),
      median_wealth = stats::median(household_wealth),
      .groups = "drop"
    ),
  wealth_households |>
    dplyr::filter(!(recipient & cloete_outlier)) |>
    dplyr::group_by(recipient) |>
    dplyr::summarise(
      variant = "excluding_documented_cloete_outlier",
      households = dplyr::n(),
      gini = gini_coefficient(household_wealth),
      median_wealth = stats::median(household_wealth),
      .groups = "drop"
    )
) |>
  dplyr::mutate(
    group = dplyr::if_else(recipient, "recipient", "never_recipient"),
    tier = "descriptive_selection"
  ) |>
  dplyr::select(variant, group, households, gini, median_wealth, tier)

never_wealth <- wealth_households |>
  dplyr::filter(!recipient) |>
  dplyr::pull(household_wealth)
recipient_wealth <- wealth_households |>
  dplyr::filter(recipient) |>
  dplyr::pull(household_wealth)
recipient_percentiles <- stats::ecdf(never_wealth)(recipient_wealth)

position_summary <- tibble::tibble(
  variant = "all_households",
  group = "recipient",
  households = length(recipient_wealth),
  gini = NA_real_,
  median_wealth = NA_real_,
  tier = "descriptive_selection",
  metric = c(
    "median_percentile_in_never_recipient_distribution",
    "share_below_never_recipient_p25",
    "share_between_never_recipient_p25_p75",
    "share_above_never_recipient_p75"
  ),
  value = c(
    stats::median(recipient_percentiles),
    mean(recipient_percentiles < 0.25),
    mean(recipient_percentiles >= 0.25 & recipient_percentiles <= 0.75),
    mean(recipient_percentiles > 0.75)
  )
)

lorenz_table <- wealth_households |>
  dplyr::mutate(
    group = dplyr::if_else(recipient, "recipient", "never_recipient")
  ) |>
  dplyr::group_by(group) |>
  dplyr::group_modify(~ lorenz_points(.x$household_wealth)) |>
  dplyr::ungroup() |>
  dplyr::mutate(tier = "descriptive_selection")

# ---------------------------------------------------------------------------
# 3. Unweighted trajectories around first recorded exposure (general panel)
# ---------------------------------------------------------------------------

# Replicates the thesis event-study specification on the current panel:
# household and year fixed effects, never-recipients in the reference bin
# (no pseudo dates), inverse-hyperbolic-sine wealth, clustered by household.
# Event year 0 is excluded, as in the frozen design. Pre-exposure window
# -10..-2 (reference -1), post-exposure 1..6.

event_rows <- panel_safe |>
  dplyr::filter(!is.na(basket_wealth)) |>
  dplyr::mutate(
    treated = as.integer(treatment_ever_verified),
    event_time = dplyr::if_else(
      treatment_ever_verified, event_time_calendar, -1L
    )
  ) |>
  dplyr::filter(
    !is.na(event_time), event_time >= -10L, event_time <= 6L,
    event_time != 0L
  ) |>
  dplyr::mutate(
    ihs_wealth = asinh(basket_wealth),
    event_bin = factor(
      event_time,
      levels = c(-10:-1, 1:6),
      labels = c(paste0("m", 10:1), paste0("p", 1:6))
    )
  )

event_model <- fixest::feols(
  ihs_wealth ~ i(event_bin, treated, ref = "m1") |
    analysis_household_id + year,
  data = event_rows,
  cluster = ~analysis_household_id
)

event_table <- as.data.frame(fixest::coeftable(event_model))
event_table$coefficient <- rownames(event_table)
pre_pattern <- "^event_bin::m(10|[2-9]):treated$"
pre_wald <- fixest::wald(event_model, keep = pre_pattern, print = FALSE)

# Single-parameter summary of the pre-exposure path: the differential linear
# slope of recipient wealth per event year over the pre-exposure decade,
# estimated on pre-exposure recipient rows and all never-recipient rows.
slope_rows <- event_rows |>
  dplyr::filter(treated == 0L | event_time <= -1L) |>
  dplyr::mutate(pre_slope = dplyr::if_else(treated == 1L, event_time, 0L))
slope_model <- fixest::feols(
  ihs_wealth ~ pre_slope | analysis_household_id + year,
  data = slope_rows,
  cluster = ~analysis_household_id
)
slope_table <- as.data.frame(fixest::coeftable(slope_model))

trajectory_table <- tibble::tibble(
  coefficient = event_table$coefficient,
  event_time = as.integer(sub(
    "^event_bin::(m|p)([0-9]+):treated$", "\\2", event_table$coefficient
  )) * ifelse(grepl("::m", event_table$coefficient), -1L, 1L),
  estimate = event_table$Estimate,
  std_error = event_table$`Std. Error`,
  conf_low = event_table$Estimate - stats::qnorm(0.975) * event_table$`Std. Error`,
  conf_high = event_table$Estimate + stats::qnorm(0.975) * event_table$`Std. Error`,
  statistic_type = "event_study_coefficient"
) |>
  dplyr::bind_rows(
    tibble::tibble(
      coefficient = "joint_pre_exposure_wald",
      event_time = NA_integer_,
      estimate = unname(pre_wald$stat),
      std_error = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      statistic_type = sprintf(
        "wald_f_p_value=%.6g_df1=%d_df2=%d",
        pre_wald$p, pre_wald$df1, pre_wald$df2
      )
    ),
    tibble::tibble(
      coefficient = "pre_exposure_linear_slope_per_year",
      event_time = NA_integer_,
      estimate = slope_table["pre_slope", "Estimate"],
      std_error = slope_table["pre_slope", "Std. Error"],
      conf_low = slope_table["pre_slope", "Estimate"] -
        stats::qnorm(0.975) * slope_table["pre_slope", "Std. Error"],
      conf_high = slope_table["pre_slope", "Estimate"] +
        stats::qnorm(0.975) * slope_table["pre_slope", "Std. Error"],
      statistic_type = sprintf(
        "linear_pre_slope_p_value=%.6g",
        slope_table["pre_slope", "Pr(>|t|)"]
      )
    )
  ) |>
  dplyr::mutate(
    outcome = "ihs_fixed_price_basket_wealth",
    recipient_households = dplyr::n_distinct(
      event_rows$analysis_household_id[event_rows$treated == 1L]
    ),
    never_recipient_households = dplyr::n_distinct(
      event_rows$analysis_household_id[event_rows$treated == 0L]
    ),
    tier = "descriptive_selection"
  )

# ---------------------------------------------------------------------------
# Write artifacts
# ---------------------------------------------------------------------------

dir.create(v1, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_directory, recursive = TRUE, showWarnings = FALSE)

readr::write_csv(
  selection_descriptives,
  file.path(v1, "selection_descriptives_v1.csv"),
  na = ""
)
readr::write_csv(
  dplyr::bind_rows(
    gini_summary |> dplyr::mutate(metric = "gini", value = gini),
    position_summary
  ),
  file.path(v1, "selection_gini_v1.csv"),
  na = ""
)
readr::write_csv(
  lorenz_table,
  file.path(v1, "selection_lorenz_v1.csv"),
  na = ""
)
readr::write_csv(
  trajectory_table,
  file.path(v1, "selection_general_trajectories_v1.csv"),
  na = ""
)

# ---------------------------------------------------------------------------
# Figures: general-panel divergence (paper Figure) and Lorenz (appendix)
# ---------------------------------------------------------------------------

if (requireNamespace("ggplot2", quietly = TRUE)) {
  divergence_data <- trajectory_table |>
    dplyr::filter(statistic_type == "event_study_coefficient") |>
    dplyr::bind_rows(tibble::tibble(
      event_time = -1L, estimate = 0, conf_low = 0, conf_high = 0
    )) |>
    dplyr::arrange(event_time)

  divergence_plot <- ggplot2::ggplot(
    divergence_data,
    ggplot2::aes(x = event_time, y = estimate)
  ) +
    ggplot2::geom_hline(yintercept = 0, color = "#AAAAAA", linewidth = 0.4) +
    ggplot2::geom_vline(
      xintercept = 0, color = "#AAAAAA", linewidth = 0.42, linetype = "22"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = conf_low, ymax = conf_high),
      width = 0.22, linewidth = 0.5, color = "#5C2346"
    ) +
    ggplot2::geom_point(
      shape = 21, size = 2.3, stroke = 0.9,
      color = "#5C2346", fill = "white"
    ) +
    ggplot2::scale_x_continuous(breaks = seq(-10, 6, by = 2)) +
    ggplot2::labs(
      x = "Years relative to first recorded church-credit entry",
      y = "Difference in IHS fixed-price wealth\n(recipients minus never-recipients)"
    ) +
    theme_leap(base_size = 11)

  ggplot2::ggsave(
    file.path(figure_directory, "selection_general_divergence_v1.pdf"),
    divergence_plot, width = 8.1, height = 4.7, units = "in", bg = "white"
  )
  ggplot2::ggsave(
    file.path(figure_directory, "selection_general_divergence_v1.png"),
    divergence_plot, width = 8.1, height = 4.7, units = "in",
    dpi = 320, bg = "white"
  )
  ggplot2::ggsave(
    file.path(paper_directory, "figure_selection_divergence.pdf"),
    divergence_plot, width = 8.1, height = 4.7, units = "in", bg = "white"
  )

  lorenz_plot <- ggplot2::ggplot(
    lorenz_table |>
      dplyr::mutate(
        group = dplyr::if_else(
          group == "recipient", "Recipient households",
          "Never-recipient households"
        )
      ),
    ggplot2::aes(
      x = population_share, y = wealth_share,
      color = group, linetype = group
    )
  ) +
    ggplot2::geom_abline(
      intercept = 0, slope = 1, color = "#AAAAAA",
      linewidth = 0.4, linetype = "22"
    ) +
    ggplot2::geom_line(linewidth = 1.0) +
    ggplot2::scale_color_manual(
      values = c(
        "Recipient households" = "#5C2346",
        "Never-recipient households" = "#D4A03E"
      )
    ) +
    ggplot2::scale_linetype_manual(
      values = c(
        "Recipient households" = "solid",
        "Never-recipient households" = "42"
      )
    ) +
    ggplot2::scale_x_continuous(labels = scales::percent_format()) +
    ggplot2::scale_y_continuous(labels = scales::percent_format()) +
    ggplot2::labs(
      x = "Cumulative share of households",
      y = "Cumulative share of fixed-price wealth",
      color = NULL, linetype = NULL
    ) +
    theme_leap(base_size = 11) +
    ggplot2::theme(legend.position = "bottom")

  ggplot2::ggsave(
    file.path(figure_directory, "selection_lorenz_v1.pdf"),
    lorenz_plot, width = 6.4, height = 5.4, units = "in", bg = "white"
  )
  ggplot2::ggsave(
    file.path(figure_directory, "selection_lorenz_v1.png"),
    lorenz_plot, width = 6.4, height = 5.4, units = "in",
    dpi = 320, bg = "white"
  )
  ggplot2::ggsave(
    file.path(paper_directory, "figure_selection_lorenz.pdf"),
    lorenz_plot, width = 6.4, height = 5.4, units = "in", bg = "white"
  )
}

recipient_count <- gini_summary$households[
  gini_summary$variant == "all_households" & gini_summary$group == "recipient"
]
message(
  "Described recipient selection: ", recipient_count,
  " recipient households with positive basket wealth; recipient Gini ",
  format(
    gini_summary$gini[
      gini_summary$variant == "all_households" & gini_summary$group == "recipient"
    ],
    digits = 3
  ),
  " vs never-recipient ",
  format(
    gini_summary$gini[
      gini_summary$variant == "all_households" &
        gini_summary$group == "never_recipient"
    ],
    digits = 3
  ),
  "; joint pre-exposure Wald p = ", format(pre_wald$p, digits = 4), "."
)
