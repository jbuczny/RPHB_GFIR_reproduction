## =============================================================================
## 06_sensitivity_knn.R
## How much do the results depend on the unreported KNN settings?
##
## Only the cells that involve frequency of media use (the KNN-imputed
## variable) can change: the frequency row of Table A2 and the Table A3 models.
## 32 plausible configurations are re-run:
##   order        : KNN after mean imputation of the scale scores / KNN on raw data
##   k            : 3, 5, 7, 10
##   aggregation  : median (VIM default) / mean of the donors
##   distance vars: all other variables (VIM default) / scale scores only
## =============================================================================

log_msg("06: KNN sensitivity")

scale_only <- c("att", "media_exposure", "anx", "se", "ce", "valence", "peb")
grid <- expand.grid(order = c("after_mean_imputation", "raw_data"), k = c(3, 5, 7, 10),
                    aggregation = c("median", "mean"), distance = c("all_variables", "scale_scores"),
                    stringsAsFactors = FALSE)

run_config <- function(g) {
  base <- if (g$order == "after_mean_imputation") dat_mean else dat_raw
  dv <- if (g$distance == "all_variables") setdiff(names(base), "freq") else scale_only
  out <- VIM::kNN(base, variable = "freq", k = g$k, dist_var = dv,
                  numFun = if (g$aggregation == "median") median else mean, imp_var = FALSE)
  d <- dat_mean; d$freq <- out$freq; d <- add_model_vars(d)
  m1 <- fit_lmrob(specs$A3$M1, d); m2 <- fit_lmrob(specs$A3$M2, d)
  c(A2_M_freq = mean(d$freq), A2_SD_freq = sd(d$freq),
    setNames(sapply(c("att", "anx", "se", "ce", "peb"), function(v) cor(d$freq, d[[v]])),
             paste0("A2_r_freq_", c("att", "anx", "se", "ce", "peb"))),
    A3M1_freq = unname(coef(m1)["freq_c"]), A3M1_att = unname(coef(m1)["att_c"]),
    A3M1_R2 = summary(m1)$r.squared, A3M1_scale = m1$scale,
    A3M2_int = unname(coef(m2)[1]), A3M2_freq = unname(coef(m2)["freq_c"]), A3M2_att = unname(coef(m2)["att_c"]),
    A3M2_female = unname(coef(m2)["female"]), A3M2_R2 = summary(m2)$r.squared, A3M2_scale = m2$scale)
}
sens <- cbind(grid, t(sapply(seq_len(nrow(grid)), function(i) run_config(grid[i, ]))))

published <- c(A2_M_freq = "4.45", A2_SD_freq = "1.73", A2_r_freq_att = ".15", A2_r_freq_anx = ".23",
               A2_r_freq_se = ".19", A2_r_freq_ce = ".10", A2_r_freq_peb = ".15",
               A3M1_freq = "0.05", A3M1_att = "0.34", A3M1_R2 = "0.333", A3M1_scale = "0.458",
               A3M2_int = "-0.92", A3M2_freq = "0.05", A3M2_att = "0.29", A3M2_female = "0.20",
               A3M2_R2 = "0.387", A3M2_scale = "0.458")
dec <- setNames(decimals_of(published), names(published))
hits <- sapply(names(published), function(s) abs(round(sens[[s]], dec[s]) - as.numeric(published[s])) < 1e-9)
sens$cells_matching <- rowSums(hits)
sens$is_default <- with(sens, order == "after_mean_imputation" & k == 5 & aggregation == "median" & distance == "all_variables")
write.csv(sens, file.path(paths$out_comp, "sensitivity_knn_configurations.csv"), row.names = FALSE)

sens_summary <- data.frame(
  quantity  = names(published), published = unname(published),
  default_config = sapply(names(published), function(s) fmt(sens[[s]][sens$is_default], dec[s] + 1)),
  min = sapply(names(published), function(s) fmt(min(sens[[s]]), dec[s] + 1)),
  max = sapply(names(published), function(s) fmt(max(sens[[s]]), dec[s] + 1)),
  share_configs_matching = sapply(names(published), function(s) mean(hits[, s])), row.names = NULL)
write.csv(sens_summary, file.path(paths$out_comp, "sensitivity_knn_summary.csv"), row.names = FALSE)

log_msg(sprintf("    KNN sensitivity: best configuration matches %d/%d cells; default matches %d/%d",
                max(sens$cells_matching), length(published), sens$cells_matching[sens$is_default], length(published)))
