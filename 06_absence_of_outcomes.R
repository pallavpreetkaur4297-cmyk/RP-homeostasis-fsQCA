###############################################################################
# 06_absence_of_outcomes.R - SUFFICIENCY FOR THE ABSENCE OF EACH OUTCOME
# (Table A.12 and Section 4.4)
#
# Because fsQCA assumes causal asymmetry, the sufficiency analysis is repeated
# for the negated outcomes (membership = 1 - outcome score) with the same
# calibration and thresholds as the main analysis:
#   ~Homeostasis:                 incl.cut = 0.80, pri.cut = 0.65, n.cut = 3
#   ~Productive entrepreneurship: incl.cut = 0.85, pri.cut = 0.65, n.cut = 3
# The complex solution is reported in Table A.12; the parsimonious solution
# for ~Productive entrepreneurship is summarised in the note to Table A.12.
# Necessity for the negated outcomes (Table A.11) is in script 01.
#
# Note: the results in Table A.12 were first computed with the same procedure
# implemented in Python; this script reproduces the analysis with the R
# package QCA.
###############################################################################

source("00_common.R")

fs_neg <- fs_df
fs_neg$not_Homeostasis <- 1 - fs_df[[outcome_A]]
fs_neg$not_Productive.entrepreneurship <- 1 - fs_df[[outcome_B]]

res_notA <- run_solutions(fs_neg, "not_Homeostasis", incl.cut = 0.80, pri.cut = 0.65, n.cut = 3,
                          label = "TABLE A.12: ~Homeostasis")
res_notB <- run_solutions(fs_neg, "not_Productive.entrepreneurship", incl.cut = 0.85, pri.cut = 0.65,
                          n.cut = 3, label = "TABLE A.12: ~Productive entrepreneurship")

sink("results_06_absence_of_outcomes.txt")
for (r in list(res_notA, res_notB)) {
  print(r$tt); print(r$complex); print(r$parsimonious)
}
sink()
cat("\nDone. File written to:", getwd(), "\n")
