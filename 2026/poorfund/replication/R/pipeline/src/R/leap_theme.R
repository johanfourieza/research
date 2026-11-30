# ============================================================================
# LEAP VISUAL IDENTITY - shared palette and ggplot2 theme
# ----------------------------------------------------------------------------
# Sourced by the estimation scripts (35, 41, 42) and by the standalone paper
# figure renderer (91). All ggplot2 calls are namespaced so the file works
# whether or not ggplot2 is attached.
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

# Utility colours
LEAP_NONSIG_COLOR <- "#AAAAAA"   # reference lines, simultaneous / family bands
LEAP_REFERENCE    <- "#AAAAAA"

# LEAP ggplot2 theme (Tufte-style: horizontal gridlines, bottom + left spines)
theme_leap <- function(base_size = 11) {
  ggplot2::`%+replace%`(
    ggplot2::theme_minimal(base_size = base_size, base_family = "sans"),
    ggplot2::theme(
      text = ggplot2::element_text(family = "sans"),
      plot.title = ggplot2::element_text(
        size = base_size + 1, face = "bold", color = "#2D2D2D",
        margin = ggplot2::margin(b = 12), hjust = 0
      ),
      axis.title = ggplot2::element_text(size = base_size - 1, color = "#4A4A4A"),
      axis.text = ggplot2::element_text(size = base_size - 2, color = "#5A5A5A"),
      legend.text = ggplot2::element_text(size = base_size - 2),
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
      plot.caption = ggplot2::element_text(
        size = base_size - 2.4, color = "#5A5A5A", hjust = 0,
        lineheight = 1.08, margin = ggplot2::margin(t = 9)
      ),
      strip.text = ggplot2::element_text(
        size = base_size - 1, face = "bold", color = "#2D2D2D"
      )
    )
  )
}

# Save a LEAP figure as both PDF (vector) and PNG (600 dpi) at the given size.
save_leap_fig <- function(fig_path, plot, width, height, dpi = 600) {
  pdf_path <- sub("\\.[^.]+$", ".pdf", fig_path)
  png_path <- sub("\\.[^.]+$", ".png", fig_path)
  ggplot2::ggsave(pdf_path, plot, width = width, height = height, bg = "white")
  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = dpi,
                  bg = "white")
  invisible(c(pdf = pdf_path, png = png_path))
}
