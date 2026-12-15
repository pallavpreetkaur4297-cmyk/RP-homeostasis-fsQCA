###############################################################################
# 03_robustness_unicorn.R - ROBUSTNESS: UNICORN PRESENCE (Table A.10)
#
# Necessity analysis for unicorn presence (privately held ventures valued above
# US$1 billion; CB Insights). Only 3 of 88 regions host a unicorn, so
# percentile anchors would all be zero and the outcome is calibrated CRISPLY
# (count > 0 = 1, else 0). The nine conditions are calibrated at the 25th /
# 50th / 75th percentiles of their UNTRANSFORMED values, as stated in the note
# to Table A.10. Requires the 'Unicorns' column in FSQCA_data.csv.
###############################################################################

source("00_common.R")

if (!"Unicorns" %in% names(data)) stop("Missing 'Unicorns' column in FSQCA_data.csv.")

## ---- Crisp outcome ----------------------------------------------------------
unicorn_crisp <- as.numeric(data$Unicorns > 0)
cat(sprintf("Regions with any unicorn: %d of %d\n", sum(unicorn_crisp), nrow(data)))
print(data.frame(region = rownames(data)[unicorn_crisp == 1],
                 unicorn_count = data$Unicorns[unicorn_crisp == 1]))

## ---- Conditions: 25/50/75 percentiles of the raw values ----------------------
fs_raw <- as.data.frame(lapply(condition_vars, function(v)
  calibrate_pct(as.numeric(data[[v]]), 0.25, 0.50, 0.75)))
names(fs_raw) <- condition_vars
rownames(fs_raw) <- rownames(data)

## ---- Necessity (Table A.10) -------------------------------------------------
## Relevance of necessity (RoN) is reported with inclN and covN: a condition can
## show high inclN simply because it is almost always present (trivial necessity).
nec_unicorn <- pof(fs_raw, unicorn_crisp, relation = "necessity")
cat("\nTABLE A.10: necessary conditions for unicorn presence\n")
print(nec_unicorn)
nec_tab <- as.data.frame(nec_unicorn$incl.cov)
cat("\nConditions with inclN >= 0.90:\n")
print(rownames(nec_tab)[nec_tab$inclN >= 0.90])

sink("results_03_unicorn_necessity.txt"); print(nec_unicorn); sink()
cat("\nDone. File written to:", getwd(), "\n")
