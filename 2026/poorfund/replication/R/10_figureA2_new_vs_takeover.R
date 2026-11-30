# ============================================================================
# 10_figureA2_new_vs_takeover.R -- appendix Figure A2: register entries by
# decade, new cash advances versus takeovers of existing debts
# ----------------------------------------------------------------------------
# Inputs (rebuilt, read only): output/data/v3/register_entry_classification_v3.csv
#   (classification) with year from output/data/v3/loans_real_v3.csv (same rows).
# Output: exhibits/figureA2_new_vs_takeover.{pdf,png,tex}; values/values_figureA2.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_reg <- file.path(V3, "register_entry_classification_v3.csv")
f_loan <- file.path(V3, "loans_real_v3.csv")
reg <- rc(f_reg) %>% select(-year) %>% bind_cols(rc(f_loan) %>% select(year)) %>%
  filter(!is.na(year), year >= 1690, year <= 1825) %>% mutate(decade = floor(year / 10) * 10,
  type = recode(classification, "new advance" = "New cash advance", "takeover of an existing debt" = "Takeover of an existing debt",
                "opening balance carried from an earlier book" = "Carried balance", "unclear" = "Unclear"))
c1 <- reg %>% filter(type %in% c("New cash advance", "Takeover of an existing debt", "Unclear")) %>%
  count(decade, type) %>% complete(decade, type, fill = list(n = 0)) %>%
  mutate(type = factor(type, levels = c("Unclear", "Takeover of an existing debt", "New cash advance")))
for (i in seq_len(nrow(c1))) logv(sprintf("FA2.%ss.%s", c1$decade[i], c1$type[i]), c1$n[i], c1$n[i], "register entries", paste0(c1$decade[i], "s"), f_reg, "classification (year from loans_real_v3.csv)")

# ---- note numbers added 20 Nov 2026 (NUMBERS_MOVED.md: F5, F6, F11) ----
all_reg <- rc(f_reg) %>% select(-year) %>% bind_cols(rc(f_loan) %>% select(year))
n_dated <- sum(!is.na(all_reg$year) & all_reg$year >= 1685 & all_reg$year <= 1829)
r86 <- all_reg %>% filter(!is.na(year), year >= 1686, year <= 1825)
cls <- table(r86$classification)
f_xl <- f_loan
n_ref <- sum(rc(f_xl)$volume_reference_present)
stopifnot(nrow(all_reg) == 800, n_dated == 797, nrow(r86) == 794, cls[["new advance"]] == 438, cls[["takeover of an existing debt"]] == 167,
          cls[["opening balance carried from an earlier book"]] == 158, cls[["unclear"]] == 31, n_ref == 796)
logv("FA2.note.register", sprintf("800; %d dated; %d with volume", n_dated, n_ref), 800, "register entries", "1685-1829", f_xl, "year; volume_reference_present", "facts F5, F11")
logv("FA2.note.classes", paste(cls[c("new advance", "takeover of an existing debt", "opening balance carried from an earlier book", "unclear")], collapse = " / "), nrow(r86),
     "new / takeover / carried / unclear", "1686-1825", f_reg, "classification (year from loans_real_v3.csv)", "facts F6; checks 29/29 (R3 sec. 3.1) and 45/45 (RB regression table)")

p <- ggplot(c1, aes(x = decade + 5, y = n, fill = type)) +
  geom_col(width = 7.5, color = "white", linewidth = 0.2) +
  geom_vline(xintercept = 1795, color = LEAP_REFERENCE, linewidth = 0.42, linetype = "22") +
  scale_fill_manual(values = c("New cash advance" = LEAP_COLORS[["plum"]], "Takeover of an existing debt" = LEAP_COLORS[["gold"]], "Unclear" = "#CCCCCC"),
                    breaks = c("New cash advance", "Takeover of an existing debt", "Unclear"), name = NULL) +
  scale_x_continuous(breaks = seq(1695, 1825, 10), labels = paste0(seq(1690, 1820, 10), "s"), expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Decade of register entry", y = "Register entries") +
  theme_leap(base_size = 11) + theme(legend.position = "top", legend.justification = "left", axis.text.x = element_text(size = 8))
save_fig("figureA2_new_vs_takeover", p, width = 8.1, height = 4.7)
writeLines(c("\\begin{figure}[htbp]", "\\centering",
             "\\caption*{Figure A2. Register entries by decade: new cash advances and takeovers, 1690s--1820s}",
             "\\label{fig:new-takeover}", "\\includegraphics[width=\\textwidth]{figureA2_new_vs_takeover.pdf}",
             notes_block(paste0("Loan register entries classified against the ledgers (new cash advance, takeover of an existing debt, unclear); carried balances from earlier books are excluded. The 1700s have almost no usable entries. Dashed line: 1795. The 1820s run to 1825. ",
               "The register has ", nrow(all_reg), " entries: ", n_dated, " dated 1685--1829, two undated and one dated 1916; ", n_ref, " cite a ledger volume (one reads GEM-K 1369). ",
               "Of the ", nrow(r86), " dated 1686--1825, ", cls[["new advance"]], " are new cash advances, ", cls[["takeover of an existing debt"]], " takeovers, ",
               cls[["opening balance carried from an earlier book"]], " carried balances and ", cls[["unclear"]], " unclear; the class was right in 29 of 29 entries checked by hand and in 45 of 45 in a second sample.")),
             "\\end{figure}"), file.path(EXH, "figureA2_new_vs_takeover.tex"))
write_values("values_figureA2.csv")
message("Figure A2 written.")
