# Shared LEAP figure theme for the EEH revision (Claude). Follows johanecon/references/presentation.md.
suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(readr); library(tidyr); library(scales)
})

REV  <- "../../../output_eeh"
CSV  <- file.path(REV, "csv")
FIG  <- file.path(REV, "figures")
dir.create(FIG, showWarnings = FALSE, recursive = TRUE)

leap <- c(plum = "#5C2346", blue = "#3D8EB9", sage = "#6B8E5E", gold = "#D4A03E",
          rose = "#A34466", teal = "#45808B", earth = "#8B6B3D", mint = "#97C5B0",
          grey = "#AAAAAA")

# Afrikaners are always plum, other recruits always blue, across every figure.
group_cols <- c("Boer recruits" = leap[["plum"]], "Other recruits" = leap[["blue"]])
term_cols  <- c("One year" = leap[["gold"]], "Two years" = leap[["mint"]],
                "Three years" = leap[["teal"]], "Other" = leap[["grey"]])

theme_leap <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      text = element_text(colour = "grey15", face = "plain"),
      plot.title = element_blank(),
      axis.title = element_text(face = "plain", size = base_size),
      axis.text = element_text(colour = "grey25", size = base_size - 1),
      strip.text = element_text(face = "plain", size = base_size, hjust = 0),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
      plot.margin = margin(6, 10, 6, 6)
    )
}

save_fig <- function(p, name, width = 7, height = 4.2) {
  ggsave(file.path(FIG, paste0(name, ".pdf")), p, width = width, height = height, device = cairo_pdf)
  ggsave(file.path(FIG, paste0(name, ".png")), p, width = width, height = height, dpi = 600, bg = "white")
  message("saved ", name)
}
