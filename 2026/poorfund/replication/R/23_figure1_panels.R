# ============================================================================
# 23_figure1_panels.R -- Figure 1, design E: every debt as a line, in four
# panels split at the ledger gaps, one debt per row (23 Nov 2026)
# ----------------------------------------------------------------------------
# The author found the packed-lane design (figure1_lifelines_lanes.*, script
# 15) and the chain designs (figure1_chains*, script 22) confusing, and asked
# for the graph to be broken into four periods with a single debt per row.
#
# Panels. A debt is assigned to the panel that contains its FIRST OBSERVED
# year; the four ranges are split at the ledger gaps (1726-30, 1760-62):
#   1686-1725, 1731-1759, 1763-1785, 1786-1825.
# The script stops if any first year falls outside the four ranges. Each debt
# is drawn once, whole, in its panel; its line runs on to its last year even
# beyond the panel's period, so each panel's x axis runs from its first year
# to the end of its longest-running debt (free x scale per panel).
# Rows. One debt per row, ordered by first year, ties by last year (then
# spell_id): earliest at the top, so each panel reads as a staircase.
#
# Data definitions are those of 15_figure2_lifelines.R, re-derived here from
# the same inputs with the same code (which spells are drawn; first and last
# year; x1 = last_year + 1; marks = debtor-years from 1719 with no interest
# paid, verifier rule in 00b_arrears.R; exit coding; unobserved starts; ledger
# gaps incl. the 1687 fragment). The script checks every line and every mark
# against script 15's own outputs (values/figure2_lines.csv,
# values/figure2_marks.csv) and against facts LL1-LL10 (FACTS_SHEET_v2.md),
# and stops on any difference.
#
# Visual vocabulary (kept deliberately small): light grey line = the debt;
# dark segment = a year with no interest paid (from 1719); one end symbol by
# exit (repaid in cash, taken over by another debtor, passed to widow, heirs
# or estate, written off, unknown; none if still owing in 1825 or cut off by a
# gap); small open circle = start not observed; grey band = no surviving
# ledger (lines are faded inside it, as in script 15); dotted line at 1795 in
# the panels that reach it. No chain links, no shade alternation. One legend
# below the panels.
#
# Inputs (read only): output/data/v3/debtor_account_years_v3.csv,
#   debtor_spells_v3.csv (through 00b_arrears.R); code/values/figure2_lines.csv
#   and figure2_marks.csv (cross-check only)
# Outputs: exhibits/figure1_panels.{pdf,png,tex};
#   code/values/values_figure1_panels.csv (logged numbers);
#   code/values/figure1_panels_lines.csv (one row per line: panel, row);
#   exhibits/variants/figure1_panels_grey.png (greyscale check)
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))
source(file.path("replication", "R", "00b_arrears.R"))

A <- build_arrears()
ay <- A$ay; sp <- A$sp
stopifnot(nrow(sp) == 933)

# ---- which spells are drawn (verbatim from 15_figure2_lifelines.R) ------------
inst <- ay %>% group_by(spell_id) %>%
  summarise(inst_share = mean(institutional_debtor),
            deaconry = any(str_detect(tolower(raw_debtor_name), "diacon")), .groups = "drop")
sp <- sp %>% left_join(inst, by = "spell_id") %>%
  mutate(drawn = inst_share < 0.5,
         start_unknown = entry_mode == "opening balance" | start_at_corpus_boundary | start_censored_missing_ledger,
         exit6 = recode(exit_mode,
                        "repaid in full" = "Repaid in cash",
                        "taken over by another debtor" = "Taken over by another debtor",
                        "taken over by widow, heirs or estate" = "Passed to widow, heirs or estate",
                        "written off" = "Written off",
                        "unknown" = "Unknown",
                        "censored (gap)" = "Censored", "censored (end of data)" = "Censored"),
         x0 = first_year, x1 = last_year + 1, dur = last_year - first_year + 1)
excl <- sp %>% filter(!drawn)
d <- sp %>% filter(drawn)

marks <- ay %>% filter(missed, year >= 1719, spell_id %in% d$spell_id) %>% select(spell_id, year)
assessed <- ay %>% filter(assessable, year >= 1719, spell_id %in% d$spell_id)

present <- sort(unique(ay$year))
gap_years <- sort(c(setdiff(1686:1825, present), 1687))
gaps <- tibble(y = gap_years) %>% mutate(g = cumsum(c(1, diff(y) > 1))) %>%
  group_by(g) %>% summarise(xmin = min(y), xmax = max(y) + 1, .groups = "drop")

# ---- cross-check against script 15's outputs and the facts sheet ----------------
l15 <- rc(file.path(RESULTS, "figure2_lines.csv"))
m15 <- rc(file.path(RESULTS, "figure2_marks.csv"))
chk <- d %>% select(spell_id, first_year, last_year, start_unknown, exit6) %>% arrange(spell_id)
c15 <- l15 %>% select(spell_id, first_year, last_year, start_unknown, exit6) %>% arrange(spell_id)
stopifnot(identical(nrow(chk), nrow(c15)), all(chk$spell_id == c15$spell_id),
          all(chk$first_year == c15$first_year), all(chk$last_year == c15$last_year),
          all(chk$start_unknown == c15$start_unknown), all(chk$exit6 == c15$exit6))
stopifnot(identical(marks %>% arrange(spell_id, year) %>% mutate(year = as.integer(year)),
                    m15 %>% select(spell_id, year) %>% arrange(spell_id, year) %>% mutate(year = as.integer(year))))
LL <- c(LL1_drawn = nrow(d), LL1_spells = nrow(sp), LL1_omitted = nrow(excl), LL1_deaconry = sum(excl$deaconry),
        LL2_open = sum(d$start_unknown),
        LL3_repaid = sum(d$exit6 == "Repaid in cash"), LL3_other = sum(d$exit6 == "Taken over by another debtor"),
        LL3_widow = sum(d$exit6 == "Passed to widow, heirs or estate"), LL3_wo = sum(d$exit6 == "Written off"),
        LL3_unknown = sum(d$exit6 == "Unknown"), LL3_cens = sum(d$exit6 == "Censored"),
        LL3_gap = sum(d$exit_mode == "censored (gap)"), LL3_1825 = sum(d$exit_mode == "censored (end of data)"),
        LL6_marks = nrow(marks), LL6_assessable = nrow(assessed),
        LL7_with_mark = n_distinct(marks$spell_id), LL7_assessable = n_distinct(assessed$spell_id),
        LL8_cross_gap = sum(d$crosses_missing_ledger_gap), LL10_gap_years = length(gap_years))
LL_expect <- c(908, 933, 25, 10, 263, 390, 147, 60, 11, 70, 230, 159, 71, 1007, 5032, 356, 650, 126, 23)
stopifnot(all(LL == LL_expect))
stopifnot(identical(as.integer(gap_years), as.integer(c(1687, 1696:1700, 1726:1730, 1760:1762, 1765, 1768:1770, 1781:1785))))

# ---- panels ---------------------------------------------------------------------------
pan <- tibble(panel = 1:4, from = c(1686, 1731, 1763, 1786), to = c(1725, 1759, 1785, 1825))
d$panel <- NA_integer_
for (k in pan$panel) d$panel[d$first_year >= pan$from[k] & d$first_year <= pan$to[k]] <- k
if (any(is.na(d$panel))) {
  print(d %>% filter(is.na(panel)) %>% select(spell_id, raw_names, first_year, last_year))
  stop("Some first observed years fall outside the four panel ranges; not forced. See above.")
}
stopifnot(sum(table(d$panel)) == nrow(d), nrow(d) == 908)
d <- d %>% arrange(panel, first_year, last_year, spell_id) %>% group_by(panel) %>% mutate(row = row_number()) %>% ungroup()
pan <- pan %>% left_join(d %>% group_by(panel) %>% summarise(n = n(), fy_min = min(first_year), fy_max = max(first_year),
                                                             x_end = max(x1), last_end = max(last_year), .groups = "drop"),
                         by = "panel") %>%
  mutate(x_start = from,
         title = sprintf("Debts first observed %d–%d: %d", from, to, n))
marks <- marks %>% left_join(d %>% select(spell_id, panel, row), by = "spell_id")
stopifnot(!any(is.na(marks$row)))

# ---- logged numbers ---------------------------------------------------------------------
logv("F1P.lines_drawn", nrow(d), nrow(d), "lines (private debtor spells)", "1686-1825", f_sp, "rows less institutional (as script 15)",
     paste0(nrow(sp), " spells; ", nrow(excl), " institutional omitted (", sum(excl$deaconry), " country deaconries)"))
logv("F1P.spells_total", nrow(sp), nrow(sp), "debtor spells", "1686-1825", f_sp, "rows")
logv("F1P.spells_excluded_institutional", nrow(excl), nrow(excl), "spells", "1686-1825", f_ay, "institutional_debtor (majority of account-years)")
for (k in pan$panel) {
  z <- d %>% filter(panel == k); zm <- marks %>% filter(panel == k)
  per <- paste0(pan$from[k], "-", pan$to[k])
  logv(paste0("F1P.panel", k, ".debts"), pan$n[k], pan$n[k], "debts first observed in the period (rows)", per, f_sp, "first_year")
  logv(paste0("F1P.panel", k, ".x_range"), paste0(pan$x_start[k], "-", pan$x_end[k]), pan$x_end[k], "x axis: panel start to end of longest debt (last_year + 1)",
       per, f_sp, "first_year, last_year", paste0("latest last year ", pan$last_end[k], "; first years ", pan$fy_min[k], "-", pan$fy_max[k]))
  logv(paste0("F1P.panel", k, ".open_start"), sum(z$start_unknown), sum(z$start_unknown), "start not observed", per, f_sp, "entry_mode etc.")
  logv(paste0("F1P.panel", k, ".marks"), nrow(zm), nrow(zm), "years with no interest paid", per, f_ay, "verifier rule (00b_arrears.R)")
  for (e in c("Repaid in cash", "Taken over by another debtor", "Passed to widow, heirs or estate", "Written off", "Unknown", "Censored")) {
    logv(paste0("F1P.panel", k, ".exit.", e), sum(z$exit6 == e), sum(z$exit6 == e), "lines", per, f_sp, "exit_mode")
  }
}
for (nm in names(LL)) logv(paste0("F1P.check.", nm), LL[[nm]], LL[[nm]], "count checked against FACTS_SHEET_v2 LL1-LL10", "", f_sp, "stopifnot")

write_csv(d %>% select(panel, row, spell_id, raw_names, first_year, last_year, start_unknown, exit_mode, exit6, crosses_missing_ledger_gap),
          file.path(VALS, "figure1_panels_lines.csv"), na = "")

# ---- drawing ----------------------------------------------------------------------------------
exit_levels <- c("Repaid in cash", "Taken over by another debtor", "Passed to widow, heirs or estate", "Written off", "Unknown")
exit_cols <- c("Repaid in cash" = "#3D8EB9", "Taken over by another debtor" = "#D4A03E",
               "Passed to widow, heirs or estate" = "#6B8E5E", "Written off" = "#C0143C", "Unknown" = "#7A7A7A")
exit_shapes <- c("Repaid in cash" = 16, "Taken over by another debtor" = 17,
                 "Passed to widow, heirs or estate" = 15, "Written off" = 4, "Unknown" = 1)
line_col <- "#B4B4B4"; mark_col <- "#141414"; gap_fill <- "#E4E4E4"; txt_col <- "#3A3A3A"

# sizes tuned by inspecting the PNG at print width (see EXHIBITS_README.md)
SZ <- list(lw = 0.30, mark_lw = 0.36, pt = 0.85, wo_pt = 1.9, wo_stroke = 0.75, open_pt = 0.55, base = 10.5)
W <- 8.1; H <- 10.3
KEY_TOP <- 0.232   # top of the legend, as a share of the figure height (it sits under panel 3)
PAD <- 3   # rows of empty space above and below the rows, so end symbols are not clipped

# Every row has the same height in all four panels. The two panels of a grid row share one y scale
# (that of the panel with more debts) and the grid rows get heights in proportion to those scales, so
# a panel with fewer debts is simply shorter: its time axis is drawn directly under its last row.
grid_row <- c(1, 1, 2, 2)                                   # panels 1-2 on top, 3-4 below
n_scale <- tapply(pan$n, grid_row, max)[as.character(grid_row)]   # rows spanned by each panel's y scale

panel_plot <- function(k) {
  dd <- d %>% filter(panel == k); mm <- marks %>% filter(panel == k)
  n <- nrow(dd); xa <- pan$x_start[k]; xb <- pan$x_end[k]
  ytop <- 0.5 - PAD; ybot <- n + 0.5 + PAD                  # the drawn extent of this panel
  xl <- xa - 0.6; xr <- xb + 1.2
  gp <- gaps %>% filter(xmax > xa, xmin < xb) %>% mutate(xmin = pmax(xmin, xa), xmax = pmin(xmax, xb))
  ends <- dd %>% filter(exit6 != "Censored") %>% mutate(exit6 = factor(exit6, levels = exit_levels))
  brk <- seq(ceiling(xa / 10) * 10, floor(xb / 10) * 10, 10)
  p <- ggplot() +
    annotate("segment", x = brk, xend = brk, y = ytop, yend = ybot, colour = "#EFEFEF", linewidth = 0.25)
  if (nrow(gp)) p <- p + geom_rect(data = gp, aes(xmin = xmin, xmax = xmax), ymin = -ytop, ymax = -ybot, fill = gap_fill, colour = NA)
  p <- p + geom_segment(data = dd, aes(x = x0, xend = x1, y = row, yend = row), colour = line_col, linewidth = SZ$lw, lineend = "butt")
  if (nrow(gp)) p <- p + geom_rect(data = gp, aes(xmin = xmin, xmax = xmax), ymin = -ytop, ymax = -ybot, fill = gap_fill, colour = NA, alpha = 0.75)
  if (xb > 1795) p <- p + annotate("segment", x = 1795, xend = 1795, y = ytop, yend = ybot, colour = "#4A4A4A", linewidth = 0.4, linetype = "11")
  p <- p +
    # the time axis, drawn under the last row of this panel
    annotate("segment", x = xl, xend = xr, y = ybot, yend = ybot, colour = "#4A4A4A", linewidth = 0.9) +
    annotate("text", x = brk, y = ybot, label = brk, vjust = 1.7, size = SZ$base * 0.8 / .pt, colour = "#4D4D4D") +
    geom_segment(data = mm, aes(x = year + 0.08, xend = year + 0.92, y = row, yend = row), colour = mark_col, linewidth = SZ$mark_lw, lineend = "butt") +
    geom_point(data = dd %>% filter(start_unknown), aes(x = x0, y = row), shape = 21, fill = "white",
               colour = "#6E6E6E", size = SZ$open_pt, stroke = 0.25) +
    geom_point(data = ends %>% filter(exit6 != "Written off"), aes(x = x1, y = row, colour = exit6, shape = exit6), size = SZ$pt, stroke = 0.3) +
    geom_point(data = ends %>% filter(exit6 == "Written off"), aes(x = x1, y = row, colour = exit6, shape = exit6), size = SZ$wo_pt, stroke = SZ$wo_stroke) +
    scale_colour_manual(values = exit_cols, breaks = exit_levels, drop = FALSE) +
    scale_shape_manual(values = exit_shapes, breaks = exit_levels, drop = FALSE) +
    scale_x_continuous(limits = c(xl, xr), breaks = brk, expand = expansion(0)) +
    scale_y_reverse(limits = c(n_scale[k] + 0.5 + PAD, ytop), expand = expansion(0)) +
    coord_cartesian(clip = "off") +
    labs(title = pan$title[k], x = NULL, y = NULL) +
    theme_leap(base_size = SZ$base) + theme(
      legend.position = "none", panel.grid = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
      axis.text = element_blank(), axis.text.x = element_blank(), axis.text.y = element_blank(), axis.ticks = element_blank(), axis.ticks.x = element_blank(), axis.ticks.y = element_blank(),
      axis.line = element_blank(), axis.line.x = element_blank(), axis.line.y = element_blank(), axis.line.x.bottom = element_blank(), axis.line.y.left = element_blank(),
      plot.title = element_text(size = SZ$base, face = "bold", colour = txt_col, hjust = 0, margin = margin(b = 3)),
      plot.margin = margin(3, 7, 16, 4))
  if (xb > 1795) p <- p + if (k == 2) annotate("text", x = 1794.6, y = 0.5 - PAD, label = "1795", hjust = 1, vjust = 1.2, size = 2.9, colour = "#4A4A4A") else
    annotate("text", x = 1795.5, y = n + 0.5 + PAD, label = "1795", hjust = 0, vjust = -0.3, size = 2.9, colour = "#4A4A4A")
  p
}

# ---- legend: one, set in the empty space under the shortest panel (bottom left) ---------------
KS <- 2.95
key_item <- function(y, kind, lab, x = 1) {
  sym <- switch(kind,
    line = list(annotate("segment", x = x - 1.3, xend = x + 1.3, y = y, yend = y, colour = line_col, linewidth = 1.0)),
    mark = list(annotate("segment", x = x - 1.3, xend = x + 1.3, y = y, yend = y, colour = line_col, linewidth = 1.0),
                annotate("segment", x = x - 0.5, xend = x + 0.5, y = y, yend = y, colour = mark_col, linewidth = 1.2)),
    open = list(annotate("segment", x = x - 0.7, xend = x + 1.3, y = y, yend = y, colour = line_col, linewidth = 1.0),
                annotate("point", x = x - 0.7, y = y, shape = 21, fill = "white", colour = "#555555", size = 1.6, stroke = 0.5)),
    band = list(annotate("rect", xmin = x - 1.3, xmax = x + 1.3, ymin = y - 0.32, ymax = y + 0.32, fill = gap_fill)),
    dot  = list(annotate("segment", x = x, xend = x, y = y - 0.38, yend = y + 0.38, colour = "#4A4A4A", linewidth = 0.5, linetype = "11")))
  c(sym, list(annotate("text", x = x + 2.4, y = y, label = lab, hjust = 0, size = KS, colour = txt_col)))
}
ex_pts <- tibble(lab = factor(exit_levels, levels = exit_levels), x = 1, y = 12:8)
key_plot <- ggplot() +
  annotate("text", x = -0.3, y = 13.1, label = "How the debt left the books (symbol at the end of its line)", hjust = 0, size = KS, fontface = "bold", colour = txt_col) +
  geom_point(data = ex_pts, aes(x = x, y = y, colour = lab, shape = lab), size = 1.9, stroke = 0.8) +
  annotate("text", x = ex_pts$x + 2.4, y = ex_pts$y, label = as.character(ex_pts$lab), hjust = 0, size = KS, colour = txt_col) +
  key_item(7, "line", "No symbol: still owing in 1825, or cut off by a missing ledger") +
  annotate("text", x = -0.3, y = 5.6, label = "Along the line", hjust = 0, size = KS, fontface = "bold", colour = txt_col) +
  key_item(4.5, "line", "One row = one debt, first to last year") +
  key_item(3.5, "mark", "Year with no interest paid (from 1719)") +
  key_item(2.5, "open", "Start not observed") +
  key_item(1.5, "band", "No surviving ledger") +
  key_item(0.5, "dot", "Dotted line: 1795") +
  scale_colour_manual(values = exit_cols, guide = "none") + scale_shape_manual(values = exit_shapes, guide = "none") +
  scale_x_continuous(limits = c(-1, 50), expand = expansion(0)) + scale_y_continuous(limits = c(-0.1, 13.7), expand = expansion(0)) +
  theme_void() + theme(plot.margin = margin(0, 0, 0, 0))

pP <- patchwork::wrap_plots(panel_plot(1), panel_plot(2), panel_plot(3), panel_plot(4), ncol = 2,
                            heights = unname(tapply(pan$n, grid_row, max)) + 2 * PAD)
pFig <- patchwork::wrap_elements(full = pP) + patchwork::inset_element(key_plot, left = 0.012, bottom = 0.012, right = 0.50, top = KEY_TOP, align_to = "full")
save_fig("figure1_panels", pFig, width = W, height = H)

VAR <- file.path(EXH, "variants"); dir.create(VAR, showWarnings = FALSE)
img <- magick::image_read(file.path(EXH, "figure1_panels.png"))
magick::image_write(magick::image_convert(img, colorspace = "gray"), file.path(VAR, "figure1_panels_grey.png"))

# ---- row height in print: panel heights measured from the drawn layout --------------------
TEXTWIDTH_IN <- 210 / 25.4 - 2      # A4, 1 in margins (manuscript geometry): 6.27 in
scale_print <- TEXTWIDTH_IN / W
grDevices::pdf(NULL, width = W, height = H)
grid::grid.newpage(); grid::grid.draw(patchwork::patchworkGrob(pFig)); grid::grid.force()
vps <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)$name
pv <- unique(grep("^panel-[0-9]", vps, value = TRUE))
ph <- sapply(pv, function(v) { grid::seekViewport(v); c(h = grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
                                                     w = grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)) })
grDevices::dev.off()
ph <- ph[, ph["h", ] > 20, drop = FALSE]         # the four data panels (the key's panel is excluded below)
ph <- ph[, order(-ph["h", ]), drop = FALSE][, 1:4, drop = FALSE]
# two distinct plotting-area heights, one per grid row; each divided by the rows its y scale spans
hh <- sort(unique(round(unname(ph["h", ]), 2)), decreasing = TRUE)
stopifnot(length(hh) == 2)
ns <- sort(unique(unname(n_scale)), decreasing = TRUE) + 2 * PAD
rh_grid <- hh / ns
stopifnot(abs(rh_grid[1] / rh_grid[2] - 1) < 0.005)      # the same row height in all four panels
rh <- mean(rh_grid)
for (k in pan$panel) {
  logv(paste0("F1P.panel", k, ".row_height_mm_print"), sprintf("%.2f", rh * scale_print), rh * scale_print,
       "row height in mm when the figure is set at the text width (equal in all panels)", paste0(pan$from[k], "-", pan$to[k]), "", "plotting-area height / rows of its y scale",
       sprintf("figure %.1f x %.1f in; %.2f mm at full size; print scale %.3f (text width %.2f in); this panel is %.1f mm high in print",
               W, H, rh, scale_print, TEXTWIDTH_IN, (pan$n[k] + 2 * PAD) * rh * scale_print))
}
message(sprintf("Row height in print: %.2f mm in every panel (grid rows %.3f / %.3f mm at full size)", rh * scale_print, rh_grid[1], rh_grid[2]))

# ---- LaTeX wrapper -----------------------------------------------------------------------------
note <- paste0(
  "Debtor accounts, ledgers GEM-K 1342--1365. Each row is one debt held by one debtor, from the year it is first observed to its last year. ",
  "A debt is drawn once, in the panel for the period in which it is first observed, and runs on to its end. ",
  "The ", fmt0(nrow(d)), " private debts are drawn; ", nrow(excl), " institutional accounts are omitted. ",
  "Dark segments: years with no interest paid, marked from 1719. End symbols: exits as coded in the rebuilt ledger. ",
  "Starts before 1686, after a ledger gap or in a balance carried from an earlier ledger are not observed.")
nw <- length(strsplit(note, "\\s+")[[1]])
stopifnot(nw < 110, !grepl("---", note))
logv("F1P.note_words", nw, nw, "words in the note", "", "", "")
cap1 <- "Every debt as a line: arrears, exits and missing ledgers, 1686--1825"
writeLines(c("% Figure 1, design E (four panels split at the ledger gaps, one debt per row; 23 Nov 2026).",
             "% Alternatives with the same label (input one only): figure1_lifelines_lanes.tex, figure1_lifelines.tex, figure1_chains.tex.",
             "\\begin{figure}[htbp]", "\\centering",
             paste0("\\caption*{Figure 1. ", cap1, "}"), "\\label{fig:lifelines}",
             "\\includegraphics[width=\\textwidth]{figure1_panels.pdf}", notes_block(note), "\\end{figure}"),
           file.path(EXH, "figure1_panels.tex"))
write_values("values_figure1_panels.csv")
message("Figure 1 (four panels) written; note ", nw, " words; panels ", paste(pan$n, collapse = " / "))
