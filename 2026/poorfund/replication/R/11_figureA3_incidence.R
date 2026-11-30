# ============================================================================
# 11_figureA3_incidence.R -- appendix Figure A3: share of indebted inventories
# owing a deaconry, by decade, with 95% Clopper-Pearson intervals (the decade
# panel cut from Table 2)
# ----------------------------------------------------------------------------
# Input (verifier, read only):
#   verification/round3_probate/r3p_incidence_by_decade_period.csv
#   (version == verifier_filtered, creditor == deaconry; decades with N >= 10)
# Output: exhibits/figureA3_deaconry_incidence.{pdf,png,tex}; values/values_figureA3.csv
# ============================================================================

source(file.path("replication", "R", "00_setup.R"))

f_inc <- file.path(PVER3, "r3p_incidence_by_decade_period.csv")
inc <- rc(f_inc) %>% filter(version == "verifier_filtered", creditor == "deaconry",
                            str_detect(period, "^1[6-8][0-9]0s$"), denominator >= 10) %>%
  mutate(d = as.integer(substr(period, 1, 4)) + 5)
for (i in seq_len(nrow(inc))) logv(paste0("FA3.", inc$period[i]), sprintf("%d/%d = %s [%s-%s]", inc$owing[i], inc$denominator[i], pct1(inc$share[i]), pct1(inc$lo[i]), pct1(inc$hi[i])),
                                   inc$share[i], "share of indebted inventories owing a deaconry", inc$period[i], f_inc, "owing, denominator, share, lo, hi")
pool <- rc(f_inc) %>% filter(version == "verifier_filtered", creditor == "deaconry", period %in% c("1690s", "1700s"))
ci <- cp_int(sum(pool$owing), sum(pool$denominator))
logv("FA3.1690-1709", sprintf("%d/%d = %s [%s-%s]", sum(pool$owing), sum(pool$denominator), pct1(sum(pool$owing) / sum(pool$denominator)), pct1(ci[1]), pct1(ci[2])),
     sum(pool$owing) / sum(pool$denominator), "pooled share", "1690-1709", f_inc, "owing, denominator (1690s + 1700s)", "Clopper-Pearson computed here")

p <- ggplot(inc, aes(x = d, y = 100 * share)) +
  geom_errorbar(aes(ymin = 100 * lo, ymax = 100 * hi), width = 2, color = LEAP_NONSIG_COLOR, linewidth = 0.6) +
  geom_line(color = LEAP_COLORS[["plum"]], linewidth = 0.8) +
  geom_point(shape = 21, fill = "white", color = LEAP_COLORS[["plum"]], size = 2.3, stroke = 0.9) +
  geom_text(aes(label = paste0(owing, "/", denominator), y = 100 * hi + 3.5), size = 2.6, color = "#5A5A5A") +
  scale_x_continuous(breaks = seq(1695, 1835, 10), labels = c(paste0(seq(1690, 1820, 10), "s"), "1830-34")) +
  scale_y_continuous(limits = c(0, 80), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Decade of inventory", y = "Indebted inventories owing\na deaconry (per cent)") +
  theme_leap(base_size = 11) + theme(axis.text.x = element_text(size = 8))
save_fig("figureA3_deaconry_incidence", p, width = 8.1, height = 4.7)
writeLines(c("\\begin{figure}[htbp]", "\\centering",
             "\\caption*{Figure A3. Indebted inventories owing a deaconry, by decade, 1690s--1834}",
             "\\label{fig:incidence}", "\\includegraphics[width=\\textwidth]{figureA3_deaconry_incidence.pdf}",
             notes_block(paste0("Probate inventories (MOOC8) with at least one priced debt to a named creditor class; labels give inventories owing a deaconry over that denominator; bars are 95 per cent Clopper--Pearson intervals. ",
                                "The 1690s rest on 19 inventories; pooled 1690--1709: ", sprintf("%d of %d (%s per cent)", sum(pool$owing), sum(pool$denominator), fmt0(100 * sum(pool$owing) / sum(pool$denominator))),
                                ". The fall coincides with fivefold nominal growth of the fund's book: it measures a narrowing reach among estates, not a shrinking fund.")),
             "\\end{figure}"), file.path(EXH, "figureA3_deaconry_incidence.tex"))
write_values("values_figureA3.csv")
message("Figure A3 written.")
