## =============================================================================
## 04_tables_A3_A5_robust_regressions.R
## Tables A3-A5: robust linear regressions (robustbase::lmrob, defaults).
##
## Estimator. The article describes "the M-estimator with iterative reweighted
## least squares" from robustbase and reports R2, adjusted R2 and a "Robust
## SE". Those are exactly what summary(lmrob()) prints: "Robust residual
## standard error", "Multiple R-squared", "Adjusted R-squared" and
## "Convergence in k IRWLS iterations". lmrob() by default fits an
## MM-estimator: an S-estimate start, then a bisquare M-step with 95%
## efficiency, solved by IRWLS. The robust R2 is from Renaud and
## Victoria-Feser (2010).
##
## Specification. Worked out from the printed intercepts and coefficients; the
## article does not describe it fully:
##   A3, A4: the outcome is centred as well as the focal predictors. The
##           quadratic term is the square of centred anxiety. Political
##           affiliation is centred; education, age and the dummies are not.
##   A5:     nothing is centred (intercepts 2.24 and 3.25).
##   Model 2 (all tables): listwise deletion of the 4 respondents with missing
##           political affiliation or education (n = 394); see 01_data_imputation.R.
##   A5 Model 2: the row "Gender Binary (Female = 1)" reproduces only when the
##           raw gender code (1-6) is entered as a numeric predictor, not a
##           female dummy. That is what the article printed, so it is what we
##           reproduce. The model with the dummy is reported as a diagnostic
##           (Female = 1 then has b = 0.20, p < .01).
##   A4 Model 2: the printed "Education Levels" (-0.02) and "Age" (0.04) values
##           match our age and education estimates the other way round. The rows
##           appear to be swapped in the article.
##
## The article's "Standardized beta" headers are wrong: the printed values are
## unstandardised coefficients on the (centred) raw metric.
## =============================================================================

log_msg("04: Tables A3-A5 (robust regressions)")

specs <- list(
  A3 = list(title = "Table A3. Robust linear regressions with climate anxiety as the dependent variable",
            M1 = anx_c ~ freq_c + att_c,
            M2 = anx_c ~ freq_c + att_c + pol_c + edu + age + white + female),
  A4 = list(title = "Table A4. Robust regressions with pro-environmental behavioral intentions as the criterion",
            M1 = peb_c ~ anx_c + I(anx_c^2),
            M2 = peb_c ~ anx_c + I(anx_c^2) + pol_c + edu + age + female + white),
  A5 = list(title = "Table A5. Robust regressions with pro-environmental behavioral intentions as dependent variable",
            M1 = peb ~ se + ce,
            M2 = peb ~ se + ce + white + age + gender_code + edu + pol))

term_labels <- c("(Intercept)" = "(Intercept)", freq_c = "Frequency of Media Use", att_c = "Attention to News",
                 anx_c = "Climate Anxiety", "I(anx_c^2)" = "Climate Anxiety (Squared)",
                 se = "Self-Efficacy", ce = "Collective efficacy",
                 pol_c = "Political Affiliation (centred)", pol = "Political Affiliation",
                 edu = "Education Levels", age = "Age", white = "Ethnicity (White = 1)",
                 female = "Gender (Female = 1)", gender_code = "Gender Binary (Female = 1) [raw code 1-6]")

## ---- Fit ------------------------------------------------------------------------

fits <- list(); coef_rows <- list(); fit_rows <- list()
for (tb in names(specs)) for (mod in c("M1", "M2")) {
  f <- specs[[tb]][[mod]]
  m <- fit_lmrob(f, dat_imp, label = paste(tb, mod))
  fits[[paste(tb, mod)]] <- m
  coef_rows[[paste(tb, mod)]] <- cbind(table = tb, model = mod, tidy_lmrob(m))
  fs <- lmrob_fit_stats(m)
  fit_rows[[paste(tb, mod)]] <- data.frame(table = tb, model = mod, n = nobs(m),
    R2 = fs[["R2"]], adjR2 = fs[["adjR2"]], scale = fs[["scale"]],
    irwls_iterations = m$iter, converged = m$converged,
    refit_with_more_iterations = attr(m, "refit_with_more_iterations"))
}
coefs   <- do.call(rbind, coef_rows); rownames(coefs) <- NULL
fitstat <- do.call(rbind, fit_rows);  rownames(fitstat) <- NULL
coefs$label <- term_labels[coefs$term]
write.csv(coefs,   file.path(paths$out_tables, "tables_A3_A5_coefficients_full.csv"), row.names = FALSE)
write.csv(fitstat, file.path(paths$out_tables, "tables_A3_A5_fit_statistics.csv"),  row.names = FALSE)
capture.output(for (nm in names(fits)) { cat("\n=====", nm, "=====\n"); print(summary(fits[[nm]])) },
               file = file.path(paths$out_logs, "lmrob_summaries.txt"))

## ---- Word tables in the article's layout ------------------------------------------

for (tb in names(specs)) {
  terms_order <- unique(c(coefs$term[coefs$table == tb & coefs$model == "M1"],
                          coefs$term[coefs$table == tb & coefs$model == "M2"]))
  cellv <- function(mod, tm) {
    z <- coefs[coefs$table == tb & coefs$model == mod & coefs$term == tm, ]
    if (nrow(z) == 0) "" else paste0(fmt(z$b), z$stars)
  }
  body <- data.frame(Predictors = term_labels[terms_order],
                     M1 = sapply(terms_order, cellv, mod = "M1"),
                     M2 = sapply(terms_order, cellv, mod = "M2"), row.names = NULL)
  fsm <- function(mod, s) fitstat[fitstat$table == tb & fitstat$model == mod, s]
  body <- rbind(body,
    data.frame(Predictors = c("R2", "R2 adjusted", "Robust SE", "n"),
               M1 = c(fmt(fsm("M1", "R2"), 3), fmt(fsm("M1", "adjR2"), 3), fmt(fsm("M1", "scale"), 3), fsm("M1", "n")),
               M2 = c(fmt(fsm("M2", "R2"), 3), fmt(fsm("M2", "adjR2"), 3), fmt(fsm("M2", "scale"), 3), fsm("M2", "n"))))
  ft <- apa_flextable(body, title = specs[[tb]]$title,
                      header_labels = list(Predictors = "Predictors", M1 = "Model 1 w/o covariates", M2 = "Model 2 with covariates"),
                      note = paste("Note. Unstandardised MM-estimates (robustbase::lmrob). The article labels them",
                                   "'standardized beta'. * p < .05. ** p < .01 (robust standard errors).",
                                   "Robust SE = robust residual scale. R2 = robust R2 (Renaud & Victoria-Feser, 2010)."))
  save_docx(ft, file.path(paths$out_tables, sprintf("table_%s_robust_regression.docx", tb)))
}

## ---- Comparison with the article ----------------------------------------------

pub <- read.csv(file.path(paths$published, "tables_A3_A5_published.csv"), colClasses = "character", na.strings = NULL)
rep_long <- rbind(
  data.frame(table = coefs$table, model = coefs$model, term = coefs$term, value = coefs$b, stars = coefs$stars),
  do.call(rbind, lapply(c("R2", "adjR2", "scale"), function(s)
    data.frame(table = fitstat$table, model = fitstat$model, term = s, value = fitstat[[s]], stars = ""))))
## A4 Model 2: compare the printed Education/Age rows with the swapped
## estimates as well, to document the swap
cmp <- merge(pub, rep_long, by = c("table", "model", "term"), suffixes = c("_pub", "_rep"), sort = FALSE)
cmp <- cbind(cmp[, c("table", "model", "term", "label")],
             compare_to_published(cmp$value_pub, cmp$value_rep, cmp$stars_pub, cmp$stars_rep))
swap <- with(cmp, table == "A4" & model == "M2" & term %in% c("edu", "age"))
other <- function(tm) ifelse(tm == "edu", "age", "edu")
cmp$note <- ""
if (any(swap)) {
  sw_rep <- sapply(cmp$term[swap], function(tm)
    rep_long$value[rep_long$table == "A4" & rep_long$model == "M2" & rep_long$term == other(tm)])
  sw_match <- abs(round(sw_rep, 2) - as.numeric(cmp$published[swap])) < 1e-9
  cmp$note[swap] <- ifelse(sw_match,
    sprintf("Matches the %s estimate (%s): Education and Age rows swapped in the article",
            other(cmp$term[swap]), fmt(sw_rep)), "")
}
cmp$note[cmp$table == "A3" & cmp$model == "M1" & cmp$term == "scale" & !cmp$match] <-
  "Article prints 0.458 for both models; 0.458 is the Model 2 value"
cmp <- cmp[order(cmp$table, cmp$model, match(cmp$term, c(names(term_labels), "R2", "adjR2", "scale"))), ]
write.csv(cmp, file.path(paths$out_comp, "comparison_tables_A3_A5.csv"), row.names = FALSE)

## ---- Diagnostic: Table A5 Model 2 with a proper female dummy ------------------------

m_a5_dummy <- fit_lmrob(peb ~ se + ce + white + age + female + edu + pol, dat_imp, label = "A5 M2 (female dummy)")
diag_a5 <- cbind(model = "A5 M2 with Female = 1 dummy instead of raw gender code", tidy_lmrob(m_a5_dummy))
diag_a5$R2 <- lmrob_fit_stats(m_a5_dummy)[["R2"]]; diag_a5$scale <- m_a5_dummy$scale
write.csv(diag_a5, file.path(paths$out_comp, "diagnostic_A5_model2_female_dummy.csv"), row.names = FALSE)

## ---- Text vs tables -----------------------------------------------------------------
## The H2 fit statistics in the Results text (R2 = .382, SE = .636) are not the
## Table A5 values. They are exactly those of the female-dummy model above, so
## the text reports the correctly coded model and the table the miscoded one.

fs_dummy <- lmrob_fit_stats(m_a5_dummy)
text_cmp <- data.frame(
  location = c("Results H1, Model 2", "Results H2, Model 2", "Results H2, Model 2", "Results RQ1, Model 2"),
  statement = c("attention beta = .24", "R2 = .382", "SE = .636", "covariates: political affiliation, gender, age"),
  table_value = c("A3: 0.29", "A5: 0.369", "A5: 0.644", "A4 also includes education and ethnicity"),
  reproduced_table_model = c(fmt(coefs$b[coefs$table == "A3" & coefs$model == "M2" & coefs$term == "att_c"]),
                 fmt(fitstat$R2[fitstat$table == "A5" & fitstat$model == "M2"], 3),
                 fmt(fitstat$scale[fitstat$table == "A5" & fitstat$model == "M2"], 3),
                 "Table version (5 covariates) reproduces"),
  reproduced_female_dummy_model = c("", fmt(fs_dummy[["R2"]], 3), fmt(fs_dummy[["scale"]], 3), ""))
write.csv(text_cmp, file.path(paths$out_comp, "comparison_results_text_vs_tables.csv"), row.names = FALSE)

log_msg(sprintf("    Tables A3-A5: %d/%d printed values reproduced; stars agree in %d/%d coefficient cells",
                sum(cmp$match), nrow(cmp), sum(cmp$stars_match[!cmp$term %in% c("R2", "adjR2", "scale")]),
                sum(!cmp$term %in% c("R2", "adjR2", "scale"))))
