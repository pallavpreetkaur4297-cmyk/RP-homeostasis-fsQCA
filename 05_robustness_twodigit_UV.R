###############################################################################
# 05_robustness_twodigit_UV.R - ROBUSTNESS: UNRELATED VARIETY FROM TWO-DIGIT
# INDUSTRIES (Section 4.4 and footnote 1)
#
# The main homeostasis index uses unrelated variety (Shannon entropy) computed
# over the 19 ANZSIC divisions (Eq. 1). Here entropy is computed directly over
# the two-digit industries and the analysis is repeated with the main settings:
#   (1) correlations between the two diversity measures and the two indices;
#   (2) truth table (n.cut = 3, incl.cut = 0.80, pri.cut = 0.65) and solution;
#   (3) consistency / PRI / coverage of homeostasis Recipes 1, 2a and 2b;
#   (4) necessity (presence and absence) of each condition, both indices.
#
# Inputs (in the folder 'data'):
#   UV_ANZSIC_2021.xlsx       - 2021 Census employment by SA4 and two-digit
#                               ANZSIC industry (ABS TableBuilder)
#   homeostasis_2023_fsqca.xlsx - SA4-level density (ed) and coherence (cash)
#                               components of the homeostasis index
#   FSQCA_data.csv            - main analysis file (see 00_common.R)
###############################################################################

if (!requireNamespace("QCA", quietly = TRUE)) install.packages("QCA")
library(QCA); library(readxl); library(dplyr); library(stringr); library(janitor)

data_dir <- "data"
find_file <- function(pattern) {
  f <- list.files(data_dir, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  f <- f[!grepl("~\\$", basename(f))]
  if (length(f) == 0) stop(sprintf("No file matching '%s' in: %s", pattern, data_dir))
  f[1]
}
f_uv    <- find_file("^UV_ANZSIC_2021\\.xlsx$")
f_homeo <- find_file("^homeostasis_2023_fsqca\\.xlsx$")
f_fsqca <- find_file("^FSQCA[ _]?data\\.csv$")

## ---- Step 1. Unrelated variety: divisions (main) and two-digit industries ----
uv_data <- read_excel(f_uv) %>%
  clean_names() %>%
  rename(sa4 = sa4_ur, industry = x2_digit_level_indp_industry_of_employment) %>%
  select(sa4, industry, count) %>%
  filter(!str_detect(industry, regex("nfd", ignore_case = TRUE))) %>%
  mutate(division = case_when(
    str_detect(industry, "Agriculture|Forestry|Fishing")        ~ "A",
    str_detect(industry, "Mining")                              ~ "B",
    str_detect(industry, "Manufacturing")                       ~ "C",
    str_detect(industry, "Electricity|Gas|Water|Waste")         ~ "D",
    str_detect(industry, "Construction")                        ~ "E",
    str_detect(industry, "Wholesale")                           ~ "F",
    str_detect(industry, "Retail")                              ~ "G",
    str_detect(industry, "Accommodation|Food")                  ~ "H",
    str_detect(industry, "Transport|Postal|Warehousing")        ~ "I",
    str_detect(industry, "Information|Media|Telecommunications") ~ "J",
    str_detect(industry, "Financial|Insurance")                 ~ "K",
    str_detect(industry, "Rental|Hiring|Real Estate")           ~ "L",
    str_detect(industry, "Professional|Scientific|Technical")   ~ "M",
    str_detect(industry, "Administrative|Support")              ~ "N",
    str_detect(industry, "Public Administration")               ~ "O",
    str_detect(industry, "Education")                           ~ "P",
    str_detect(industry, "Health")                              ~ "Q",
    str_detect(industry, "Arts|Recreation")                     ~ "R",
    str_detect(industry, "Other Services")                      ~ "S",
    TRUE ~ NA_character_)) %>%
  filter(!is.na(division)) %>%      # industries that cannot be matched are excluded
  mutate(sa4 = str_trim(sa4))

entropy_by <- function(df, group_var) {
  df %>% group_by(sa4, .data[[group_var]]) %>% summarise(count = sum(count), .groups = "drop") %>%
    group_by(sa4) %>% mutate(p = count / sum(count)) %>%
    summarise(uv = sum(p * log2(1 / p)), .groups = "drop")
}
uv_div <- entropy_by(uv_data, "division") %>% rename(uv_div = uv)
uv_2d  <- entropy_by(uv_data, "industry") %>% rename(uv_2d = uv)

## ---- Step 2. Homeostasis index under each diversity measure (Eq. 2) ----------
d <- read_excel(f_homeo) %>% select(sa4, ed, cash) %>% mutate(sa4 = str_trim(sa4)) %>%
  inner_join(uv_div, by = "sa4") %>% inner_join(uv_2d, by = "sa4")
homeo <- function(uv) {
  u <- (uv - min(uv)) / (max(uv) - min(uv))
  log(1 + d$ed) + log(1 + d$cash) + (u - u^2)
}
d$H_div <- homeo(d$uv_div)
d$H_2d  <- homeo(d$uv_2d)
cat(sprintf("\nCorrelation of unrelated variety (divisions vs two-digit): r = %.3f\n",
            cor(d$uv_div, d$uv_2d)))
cat(sprintf("Correlation of homeostasis index (divisions vs two-digit): r = %.3f\n",
            cor(d$H_div, d$H_2d)))

## ---- Step 3. Main data with the two-digit homeostasis index swapped in -------
data <- read.csv(f_fsqca, stringsAsFactors = FALSE, check.names = TRUE)
names(data) <- trimws(names(data)); names(data) <- gsub("\\.$", "", names(data))
data$SA4.region <- trimws(data$SA4.region); rownames(data) <- data$SA4.region
cat(sprintf("Max |division-built index - index in FSQCA_data.csv| = %.2e\n",
            max(abs(d$H_div[match(rownames(data), d$sa4)] - data$Homeostasis), na.rm = TRUE)))
data2 <- data
data2$Homeostasis <- d$H_2d[match(rownames(data), d$sa4)]
stopifnot(!any(is.na(data2$Homeostasis)))

outcome_A <- "Homeostasis"
condition_vars <- c("Intermediaries", "Finance", "Digital.infrastructure", "Physical.infrastructure",
                    "Talent", "Demand", "Culture", "New.knowledge", "Networks")
transform_condition <- function(x) { e <- exp(as.numeric(scale(x))); pmin(e / mean(e), 5) }
transform_outcome   <- function(x) pmin(x / mean(x), 5)
calibrate_pct <- function(x, p_low = .25, p_mid = .50, p_high = .75) {
  th <- quantile(x, probs = c(p_low, p_mid, p_high), na.rm = TRUE)
  fs <- calibrate(x, type = "fuzzy", thresholds = c(e = th[[1]], cr = th[[2]], i = th[[3]]))
  b <- which(fs < 1); fs[b] <- pmin(fs[b] + 0.001, 0.999); fs
}
make_fs <- function(dat) {
  tr <- data.frame(row.names = rownames(dat))
  for (v in condition_vars) tr[[v]] <- transform_condition(as.numeric(dat[[v]]))
  tr[[outcome_A]] <- transform_outcome(as.numeric(dat[[outcome_A]]))
  out <- as.data.frame(lapply(tr, calibrate_pct)); rownames(out) <- rownames(tr); out
}
fs_main <- make_fs(data)    # division-based index (as in script 01)
fs_2d   <- make_fs(data2)   # two-digit-based index
dir.exp <- setNames(rep(1, length(condition_vars)), condition_vars)

## ---- Step 4. Truth table and intermediate solution --------------------------
for (nm in c("main (divisions)", "two-digit")) {
  fs_use <- if (nm == "two-digit") fs_2d else fs_main
  cat("\n\n==========", nm, "| incl.cut = 0.80 | pri.cut = 0.65 | n.cut = 3 ==========\n")
  tt <- truthTable(fs_use, outcome = outcome_A, conditions = condition_vars,
                   incl.cut = 0.80, pri.cut = 0.65, n.cut = 3, show.cases = TRUE, sort.by = "incl")
  print(tt)
  print(minimize(tt, details = TRUE, show.cases = TRUE, include = "?", dir.exp = dir.exp,
                 method = "CCubes"))
}

## ---- Step 5. Homeostasis recipes re-evaluated under both indices -------------
recipes <- c(
  R1  = "Intermediaries*Finance*Digital.infrastructure*Physical.infrastructure*Talent*Demand*Culture*New.knowledge",
  R2a = "Intermediaries*Digital.infrastructure*Physical.infrastructure*Talent*Demand*Networks",
  R2b = "Intermediaries*Digital.infrastructure*Physical.infrastructure*Talent*Demand*~New.knowledge*Networks")
for (nm in c("main (divisions)", "two-digit")) {
  fs_use <- if (nm == "two-digit") fs_2d else fs_main
  cat("\n---- Recipes, ", nm, " ----\n", sep = "")
  for (k in names(recipes)) {
    p <- pof(recipes[[k]], outcome_A, data = fs_use, relation = "sufficiency")
    cat(k, ": "); print(round(p$incl.cov[1, c("inclS", "PRI", "covS")], 3))
  }
}

## ---- Step 6. Necessity (presence and absence), both indices ------------------
for (nm in c("main (divisions)", "two-digit")) {
  fs_use <- if (nm == "two-digit") fs_2d else fs_main
  cat("\n---- Necessity, ", nm, " ----\n", sep = "")
  res <- do.call(rbind, lapply(c(condition_vars, paste0("~", condition_vars)), function(cn) {
    p <- pof(cn, outcome_A, data = fs_use, relation = "necessity")
    data.frame(condition = cn, round(p$incl.cov[1, c("inclN", "RoN", "covN")], 3))
  }))
  print(res, row.names = FALSE)
}
cat("\nDone.\n")
