# ============================================================================
# LEAP VISUAL IDENTITY - Publication-Ready Graph Style (shared helper)
# Sourced by 01_reviews.R and 02_validation.R.
# ============================================================================

LEAP_COLORS <- c(
  plum  = "#5C2346",
  blue  = "#3D8EB9",
  sage  = "#6B8E5E",
  gold  = "#D4A03E",
  rose  = "#A34466",
  teal  = "#45808B",
  earth = "#8B6B3D",
  mint  = "#97C5B0"
)
LEAP_CYCLE <- unname(LEAP_COLORS)
LEAP_NONSIG_COLOR <- "#AAAAAA"

scale_fill_leap  <- function(...) ggplot2::scale_fill_manual(values = LEAP_CYCLE, ...)
scale_color_leap <- function(...) ggplot2::scale_color_manual(values = LEAP_CYCLE, ...)

theme_leap <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") %+replace%
    ggplot2::theme(
      text = ggplot2::element_text(family = "sans"),
      plot.title = ggplot2::element_text(size = 11, face = "bold", color = "#2D2D2D",
                                         margin = ggplot2::margin(b = 12), hjust = 0),
      axis.title = ggplot2::element_text(size = 10, color = "#4A4A4A"),
      axis.text = ggplot2::element_text(size = 9, color = "#5A5A5A"),
      legend.text = ggplot2::element_text(size = 9),
      axis.line.x.bottom = ggplot2::element_line(color = "#4A4A4A", linewidth = 0.8),
      axis.line.y.left = ggplot2::element_line(color = "#4A4A4A", linewidth = 0.8),
      panel.border = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#E0E0E0", linewidth = 0.5),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_line(color = "#4A4A4A", linewidth = 0.6),
      axis.ticks.length = ggplot2::unit(3, "pt"),
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      panel.background = ggplot2::element_rect(fill = "#FFFFFF", color = NA),
      plot.margin = ggplot2::margin(10, 10, 10, 10),
      strip.text = ggplot2::element_text(size = 10, face = "bold", color = "#2D2D2D")
    )
}

save_leap_fig <- function(fig_path, plot, width, height, dpi = 600) {
  png_path <- sub("\\.[^.]+$", ".png", fig_path)
  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = dpi)
  pdf_path <- sub("\\.[^.]+$", ".pdf", fig_path)
  ggplot2::ggsave(pdf_path, plot, width = width, height = height, device = grDevices::cairo_pdf)
  cat("Saved:", png_path, "and", pdf_path, "\n")
}

# Shared root resolver: returns the submission/ root from a script in code/.
resolve_submission_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  sp <- sub("--file=", "", args[grepl("--file=", args)])
  cands <- c(if (length(sp)) dirname(normalizePath(sp[1], winslash = "/", mustWork = FALSE)), getwd())
  is_root <- function(d) file.exists(file.path(d, "code", "pipeline.R")) && dir.exists(file.path(d, "data"))
  for (c in cands) {
    nc <- normalizePath(c, winslash = "/", mustWork = FALSE)
    root <- if (basename(nc) == "code") dirname(nc) else nc
    if (is_root(root)) return(root)
    cur <- nc
    for (i in 1:6) { p <- dirname(cur); if (p == cur) break
      if (is_root(file.path(p, "submission"))) return(normalizePath(file.path(p, "submission"), winslash = "/"))
      cur <- p }
  }
  stop("Could not resolve submission/ root.")
}

# Write a kableExtra LaTeX table as a bare tabular (strip the table environment and
# \centering, so the manuscript supplies its own float, caption and notes).
write_tabular <- function(k, path) {
  x <- unlist(strsplit(as.character(k), "\n"))
  x <- x[!grepl("^\\\\begin\\{table\\}|^\\\\end\\{table\\}$", x)]
  x <- sub("^\\\\centering", "", x)
  x <- x[x != ""]
  writeLines(x, path)
}

# ---------------------------------------------------------------------------------
# Additions for the 2026-09 figure redesign
# ---------------------------------------------------------------------------------
# Discrete plum ramp, light to dark, for ordered counts (1, 2, 3, 4, 5+).
LEAP_PLUM_RAMP <- c("#E4D3DE", "#C7A6BB", "#A97A99", "#84507A", "#5C2346")
# Lane tints used by the TikZ diagrams (kept here so R and TikZ agree).
LEAP_PLUM_TINT <- "#F2E8EF"
LEAP_BLUE_TINT <- "#E3EFF5"
# The four validity judgements, in stacking order, and their colours. Valid carries
# the story (plum); the substantive failure (not supported) is gold; the two
# non-judgements are greys.
JUDGE_LEVELS <- c("Valid", "Cannot judge", "Outside economic review", "Not supported by the reasoning")
JUDGE_COLS <- c("Valid" = "#5C2346", "Cannot judge" = "#D9D9D9",
                "Outside economic review" = "#858585", "Not supported by the reasoning" = "#D4A03E")
# (#858585 rather than the palette grey #AAAAAA so that grey and gold stay apart for
#  every kind of colour vision: adjacent delta E 15.7 under protanopia, 17.6 normal.)
JUDGE_LAB <- c("Valid" = "Valid", "Can't judge" = "Cannot judge",
               "Outside scope" = "Outside economic review", "Not supported" = "Not supported by the reasoning")

# Write a named vector of counts as LaTeX macros so the TikZ figures in paper/figures/
# can \input them. Names must be letters only; integers get a thousands comma.
write_tex_counts <- function(x, path) {
  stopifnot(all(grepl("^[A-Za-z]+$", names(x))))
  fmt <- function(v) {
    if (is.numeric(v) && isTRUE(v == round(v))) format(v, big.mark = ",", scientific = FALSE, trim = TRUE) else as.character(v)
  }
  lines <- sprintf("\\newcommand{\\%s}{%s}", names(x), vapply(x, fmt, character(1)))
  writeLines(c("% Written by the R pipeline; do not edit.", lines), path)
  cat("Wrote", length(lines), "count macros to", path, "\n")
}
