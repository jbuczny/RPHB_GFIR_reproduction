## =============================================================================
## 01_data_imputation.R
## Import, recode and impute the OSF data set (n = 398 after the author's
## cleaning). Reproduces the supplement's imputation checks.
##
## What the article says (Analytical Strategy; supplement "Missing Data
## Imputation"):
##   "Missing values except for the frequency of media use were imputed using
##    the mean imputation method. The KNN algorithm was found to be the most
##    suitable for imputing the frequency of media use."
##
## What the published numbers imply (see 4 Report/reproduction_report.md):
##   (a) Mean imputation was applied to the scale scores (attention, media
##       exposure, climate anxiety, self-efficacy, collective efficacy,
##       information valence, pro-environmental intentions) but NOT to the
##       demographic covariates. The covariate models in Tables A3-A5 reproduce
##       only when the 4 respondents with missing political affiliation (3) or
##       education (1) are dropped (n = 394). Table A4 Model 2 does not involve
##       the KNN-imputed variable, so it is a clean test: all 11 printed values
##       match under n = 394. They do not all match when pol/edu are
##       mean-imputed (n = 398).
##   (b) The KNN configuration is not reported. VIM::kNN() with its defaults is
##       used (k = 5, Gower distance on all other variables, median of the
##       donors), applied after the mean imputation above. Script
##       06_sensitivity_knn.R shows how much this choice matters.
##
## The data cleaning from N = 440 to n = 398 cannot be reproduced: the OSF file
## already contains only the 398 retained respondents.
## =============================================================================

log_msg("01: import and imputation")

## ---- Import ---------------------------------------------------------------------

raw <- read.csv(paths$raw_data, stringsAsFactors = FALSE)
stopifnot(nrow(raw) == 398, ncol(raw) == 13)

## Short analysis names. The original OSF column names are kept in `name_map`.

name_map <- c(
  education                 = "edu",
  age                       = "age",
  gender                    = "gender_code",
  ethnicity                 = "ethnicity_code",
  pol_afiliation            = "pol",
  attention_to_news2_red    = "att",
  information_sources       = "freq",
  media_exposure            = "media_exposure",
  climate_anxiety_index     = "anx",
  self_efficacy_index       = "se",
  collective_efficacy_index = "ce",
  information_valence       = "valence",
  proenviron_bhevior_index  = "peb")
dat_raw <- raw
names(dat_raw) <- name_map[names(raw)]

## ---- Data audit (reported, not corrected) -------------------------------------
## Out-of-range composites are left untouched, as the article did not
## mention them: frequency of media use > 8 (stated 1-8 scale) and
## self-efficacy > 5 (stated 1-5 scale).

audit <- data.frame(
  variable  = names(dat_raw),
  n_missing = colSums(is.na(dat_raw)),
  min       = sapply(dat_raw, min, na.rm = TRUE),
  max       = sapply(dat_raw, max, na.rm = TRUE),
  row.names = NULL)
audit$n_out_of_range <- c(NA, NA, NA, NA, NA,
                          sum(dat_raw$att > 5, na.rm = TRUE),
                          sum(dat_raw$freq > 8, na.rm = TRUE),
                          NA,
                          sum(dat_raw$anx > 5, na.rm = TRUE),
                          sum(dat_raw$se > 5, na.rm = TRUE),
                          sum(dat_raw$ce > 5, na.rm = TRUE),
                          sum(dat_raw$valence > 5, na.rm = TRUE),
                          sum(dat_raw$peb > 5, na.rm = TRUE))

write.csv(audit, file.path(paths$out_data, "data_audit_missingness_ranges.csv"), row.names = FALSE)

## ---- Step 1: mean imputation of the scale scores -------------------------------

scale_vars <- c("att", "media_exposure", "anx", "se", "ce", "valence", "peb")
dat_mean <- dat_raw
for (v in scale_vars) {
  dat_mean[[v]][is.na(dat_mean[[v]])] <- mean(dat_raw[[v]], na.rm = TRUE)
}

## ---- Step 2: KNN imputation of frequency of media use ---------------------------

set.seed(20240522)  # VIM::kNN is deterministic; the seed is a safeguard only
knn_out <- VIM::kNN(dat_mean, variable = "freq", k = 5, imp_var = FALSE)
dat_imp <- dat_mean
dat_imp$freq <- knn_out$freq

stopifnot(!anyNA(dat_imp[, c(scale_vars, "freq")]))
log_msg(sprintf("    imputed: %d anxiety, %d intentions, %d self-eff., %d coll. eff., %d attention (mean); %d frequency (KNN)",
                sum(is.na(dat_raw$anx)), sum(is.na(dat_raw$peb)), sum(is.na(dat_raw$se)),
                sum(is.na(dat_raw$ce)), sum(is.na(dat_raw$att)), sum(is.na(dat_raw$freq))))

## ---- Derived variables used in the models ---------------------------------------
## Dummies as labelled in the article: Female = 1 (gender code 1 = woman,
## n = 265) and White = 1 (ethnicity code 4 = White, n = 277); counts match
## 
## Table A1. gender_code keeps the raw 1-6 code, which Table A5 Model 2 used
## (see 04_tables_A3_A5_robust_regressions.R).

add_model_vars <- function(d) {
  d$female <- as.integer(d$gender_code == 1)
  d$white  <- as.integer(d$ethnicity_code == 4)
  ## Centred variables (Tables A3/A4 centre the outcome as well; see report)
  d$att_c  <- center(d$att)
  d$freq_c <- center(d$freq)
  d$anx_c  <- center(d$anx)
  d$peb_c  <- center(d$peb)
  d$pol_c  <- center(d$pol)   # centred over the 395 non-missing values
  d
}
dat_imp <- add_model_vars(dat_imp)

saveRDS(dat_imp, file.path(paths$out_data, "imputed_data.rds"))
write.csv(dat_imp, file.path(paths$out_data, "imputed_data.csv"), row.names = FALSE)

## ---- Supplement checks: descriptives, original vs. imputed ---------------------------

s1_vars <- c(freq = "freq", anx = "anx", se = "se", ce = "ce", peb = "peb")
supp_desc <- do.call(rbind, lapply(names(s1_vars), function(v) {
  data.frame(variable = v,
             M_original  = mean(dat_raw[[v]], na.rm = TRUE), SD_original = sd(dat_raw[[v]], na.rm = TRUE),
             M_imputed   = mean(dat_imp[[v]]),               SD_imputed  = sd(dat_imp[[v]]))
}))

write.csv(supp_desc, file.path(paths$out_tables, "supplement_table1_original_vs_imputed.csv"), row.names = FALSE)

pub_s <- read.csv(file.path(paths$published, "supplement_published.csv"), colClasses = "character")
s1_long <- do.call(rbind, lapply(seq_len(nrow(supp_desc)), function(i) {
  v <- supp_desc$variable[i]
  data.frame(version = rep(c("original", "imputed"), each = 2),
             term = paste0(c("M_", "SD_", "M_", "SD_"), v),
             value = c(supp_desc$M_original[i], supp_desc$SD_original[i],
                       supp_desc$M_imputed[i],  supp_desc$SD_imputed[i]))
}))
pub_s1 <- subset(pub_s, table == "S1")
s1_cmp <- merge(pub_s1[, c("version", "term", "value")], s1_long, by = c("version", "term"),
                suffixes = c("_pub", "_rep"), sort = FALSE)
s1_cmp <- cbind(table = "Supplement Table 1", s1_cmp[, c("version", "term")],
                compare_to_published(s1_cmp$value_pub, s1_cmp$value_rep))

## The supplement's OLS check: intentions ~ collective efficacy + self-efficacy
## + anxiety, on the original data (listwise) and on the imputed data. The
## layout (b, 95% CI, R2 with CI) is apaTables::apa.reg.table() output.

supp_reg <- function(d, version) {
  m <- lm(peb ~ ce + se + anx, data = d)
  apa <- apaTables::apa.reg.table(m, filename = file.path(paths$out_tables,
                                  sprintf("supplement_regression_%s_apaTables.doc", version)))
  ## R2 confidence interval as printed by apaTables ("95% CI[.28,.42]")
  r2_ci_txt <- grep("CI", apa$table_body$Fit, value = TRUE)
  r2_ci <- as.numeric(regmatches(r2_ci_txt, gregexpr("-?\\.?[0-9]+\\.?[0-9]*", r2_ci_txt))[[1]][-1])
  ci <- confint(m)
  data.frame(version = version, term = c(names(coef(m)), "R2"),
             value  = c(coef(m), summary(m)$r.squared),
             ci_low = c(ci[, 1], r2_ci[1]), ci_high = c(ci[, 2], r2_ci[2]),
             p = c(summary(m)$coefficients[, 4], NA), n = nobs(m), row.names = NULL)
}
s2 <- rbind(supp_reg(dat_raw, "original"), supp_reg(dat_imp, "imputed"))
write.csv(s2, file.path(paths$out_tables, "supplement_regression_original_vs_imputed.csv"), row.names = FALSE)

pub_s2 <- subset(pub_s, table == "S2")
s2_cmp <- merge(pub_s2, s2, by = c("version", "term"), suffixes = c("_pub", "_rep"), sort = FALSE)
s2_cmp <- rbind(
  cbind(table = "Supplement regression (b / R2)", s2_cmp[, c("version", "term")],
        compare_to_published(s2_cmp$value_pub, s2_cmp$value_rep)),
  cbind(table = "Supplement regression (CI lower)", s2_cmp[!is.na(s2_cmp$ci_low_rep), c("version", "term")],
        compare_to_published(s2_cmp$ci_low_pub[!is.na(s2_cmp$ci_low_rep)], s2_cmp$ci_low_rep[!is.na(s2_cmp$ci_low_rep)])),
  cbind(table = "Supplement regression (CI upper)", s2_cmp[!is.na(s2_cmp$ci_high_rep), c("version", "term")],
        compare_to_published(s2_cmp$ci_high_pub[!is.na(s2_cmp$ci_high_rep)], s2_cmp$ci_high_rep[!is.na(s2_cmp$ci_high_rep)])))

supp_cmp <- rbind(s1_cmp, s2_cmp)
write.csv(supp_cmp, file.path(paths$out_comp, "comparison_supplement.csv"), row.names = FALSE)

## The supplement also reports r = 1.0 between original and imputed variables.
## That holds by construction: the imputed values only replace NAs, so on the
## observed cases the two versions are identical.

r_orig_imp <- sapply(c("freq", "anx", "se", "ce", "peb"), function(v)
  cor(dat_raw[[v]], dat_imp[[v]], use = "complete.obs"))
stopifnot(all(abs(r_orig_imp - 1) < 1e-12))

log_msg(sprintf("    supplement checks: %d of %d printed values reproduced",
                sum(supp_cmp$match), nrow(supp_cmp)))
