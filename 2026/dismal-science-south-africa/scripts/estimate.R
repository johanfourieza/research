# Optional full re-estimation of model inputs. Run from the package root.
# The default table build uses the frozen estimates, so it never needs a network connection.
source("scripts/model.R", encoding = "UTF-8")
load_frames()
write_tab(run_sample("core", bootstrap = TRUE)$res, "A1_fm_residuals")
# Repeat the same procedure after dropping financial economics on both sides.
za <- filter(za, jel_primary != "G")
comp <- filter(comp, jel_primary != "G")
write_tab(run_sample("core", bootstrap = TRUE)$res, "A3_no_finance_residuals")
# Reload the full sample before estimating classifier error and corrected gaps.
source("scripts/correction.R", encoding = "UTF-8")
