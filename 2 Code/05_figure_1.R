## =============================================================================
## 05_figure_1.R
## Figure 1: "Curvilinear relationship between climate anxiety and
## pro-environmental behavioral intentions" (article p. 49).
##
## What the published figure shows (digitised in published/figure1_digitised.csv):
##   * x: centred climate anxiety (-1.04 to 2.24); y: centred intentions.
##   * The curve is a parabola with linear term 0.589 and quadratic term -0.203,
##     passing through 0.076 at x = 0. These are NOT the robust Table A4
##     estimates (0.61 / -0.22, Model 2). They match the OLS version of Table A4
##     Model 2 (lm(): 0.591 / -0.201, n = 394) with the covariates held at their
##     means.
##   * The line and band have kinks exactly at the observed anxiety values in
##     the sparse upper tail (e.g. a straight segment between x = 1.53 and
##     2.10). So predictions were evaluated at every observed anxiety value
##     and joined by straight lines, as ggeffects::ggeffect(model,
##     terms = "anx_c [all]") does.
##   * The band is the 95% confidence interval of the predicted mean.
##   * The styling (no grid, black line, grey band, bold axis titles) is
##     ggplot2::theme_classic().
## The figure therefore comes from an OLS model, while the text presents it as
## illustrating the robust regression in Table A4. For comparison, the check
## figure also draws the curve implied by the robust Table A4 Model 2.
## =============================================================================

log_msg("05: Figure 1")

fig_data <- subset(dat_imp, !is.na(pol_c) & !is.na(edu))   # n = 394, as Table A4 Model 2
m_ols <- lm(peb_c ~ anx_c + I(anx_c^2) + pol_c + edu + age + female + white, data = fig_data)
m_rob <- fits[["A4 M2"]]

## Predictions at all observed anxiety values, covariates at their sample means

predict_at_means <- function(model, data, vc = vcov(model), df = Inf) {
  covs <- c("pol_c", "edu", "age", "female", "white")
  nd <- data.frame(anx_c = sort(unique(data$anx_c)))
  for (v in covs) nd[[v]] <- mean(data[[v]])
  X  <- model.matrix(delete.response(terms(model)), nd)
  fit <- drop(X %*% coef(model))
  se  <- sqrt(rowSums((X %*% vc) * X))
  q   <- qt(.975, df)
  data.frame(anx_c = nd$anx_c, fit = fit, lo = fit - q * se, hi = fit + q * se)
}
pred_ols <- predict_at_means(m_ols, fig_data, df = m_ols$df.residual)
pred_rob <- predict_at_means(m_rob, fig_data, vc = vcov(m_rob), df = m_rob$df.residual)

## Optional cross-check against ggeffects (not required to run the script)

if (requireNamespace("ggeffects", quietly = TRUE)) {
  ## ggeffect() rounds the "[all]" values to 2 decimals, so compare at its x
  ge <- as.data.frame(ggeffects::ggeffect(m_ols, terms = "anx_c [all]"))
  nd_ge <- data.frame(anx_c = ge$x)
  for (v in c("pol_c", "edu", "age", "female", "white")) nd_ge[[v]] <- mean(fig_data[[v]])
  stopifnot(max(abs(predict(m_ols, nd_ge) - ge$predicted)) < 1e-8)
}

fig1 <- ggplot2::ggplot(pred_ols, ggplot2::aes(anx_c, fit)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "grey85") +
  ggplot2::geom_line(colour = "black", linewidth = 0.5) +
  ggplot2::scale_y_continuous(breaks = seq(-1, 1, 0.5), limits = c(-1.02, 1.02)) +
  ggplot2::scale_x_continuous(breaks = -1:2) +
  ggplot2::labs(x = "Climate Anxiety", y = "Pro-environmental\nBehavioral Intentions") +
  ggplot2::theme_classic(base_size = 11) +
  ggplot2::theme(axis.title = ggplot2::element_text(face = "bold"))
ggplot2::ggsave(file.path(paths$out_figs, "figure_1.png"), fig1, width = 9, height = 5, dpi = 300)
ggplot2::ggsave(file.path(paths$out_figs, "figure_1.pdf"), fig1, width = 9, height = 5)

## ---- Check against the digitised published figure ---------------------------------

dig_file <- file.path(paths$published, "figure1_digitised.csv")

if (file.exists(dig_file)) {
  dig <- read.csv(dig_file)
  at_dig <- function(col) approx(pred_ols$anx_c, pred_ols[[col]], dig$x, rule = 2)$y
  fig_cmp <- data.frame(
    quantity = c("curve", "lower 95% limit", "upper 95% limit"),
    max_abs_deviation_ols    = c(max(abs(at_dig("fit") - dig$y)), max(abs(at_dig("lo") - dig$lo)), max(abs(at_dig("hi") - dig$hi))),
    max_abs_deviation_lmrob  = c(max(abs(approx(pred_rob$anx_c, pred_rob$fit, dig$x, rule = 2)$y - dig$y)),
                                 max(abs(approx(pred_rob$anx_c, pred_rob$lo,  dig$x, rule = 2)$y - dig$lo)),
                                 max(abs(approx(pred_rob$anx_c, pred_rob$hi,  dig$x, rule = 2)$y - dig$hi))))
  qfit <- coef(lm(y ~ x + I(x^2), data = dig))
  fig_cmp <- rbind(fig_cmp, data.frame(
    quantity = c("quadratic fitted to digitised curve: linear term", "quadratic fitted to digitised curve: squared term"),
    max_abs_deviation_ols   = c(qfit[2] - coef(m_ols)["anx_c"], qfit[3] - coef(m_ols)["I(anx_c^2)"]),
    max_abs_deviation_lmrob = c(qfit[2] - coef(m_rob)["anx_c"], qfit[3] - coef(m_rob)["I(anx_c^2)"])))
  write.csv(fig_cmp, file.path(paths$out_comp, "comparison_figure_1.csv"), row.names = FALSE)

  check <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = pred_ols, ggplot2::aes(anx_c, ymin = lo, ymax = hi), fill = "grey85") +
    ggplot2::geom_line(data = pred_ols, ggplot2::aes(anx_c, fit, colour = "Reproduced: OLS, covariates at means")) +
    ggplot2::geom_line(data = pred_rob, ggplot2::aes(anx_c, fit, colour = "Robust Table A4 Model 2 (lmrob)"), linetype = "dashed") +
    ggplot2::geom_point(data = dig[seq(1, nrow(dig), 6), ], ggplot2::aes(x, y, colour = "Published Figure 1 (digitised)"), size = 0.9) +
    ggplot2::geom_point(data = dig[seq(1, nrow(dig), 6), ], ggplot2::aes(x, lo), colour = "#c8553d", size = 0.5) +
    ggplot2::geom_point(data = dig[seq(1, nrow(dig), 6), ], ggplot2::aes(x, hi), colour = "#c8553d", size = 0.5) +
    ggplot2::scale_colour_manual(values = c("Reproduced: OLS, covariates at means" = "black",
                                   "Robust Table A4 Model 2 (lmrob)" = "#2a6f97",
                                   "Published Figure 1 (digitised)" = "#c8553d"), name = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linetype = c("blank", "solid", "dashed"),
                                                     shape = c(16, NA, NA)))) +
    ggplot2::labs(x = "Climate Anxiety (centred)", y = "Pro-environmental Behavioral Intentions (centred)",
         subtitle = sprintf("Max deviation from published curve: OLS %.3f, lmrob %.3f",
                            fig_cmp$max_abs_deviation_ols[1], fig_cmp$max_abs_deviation_lmrob[1])) +
    ggplot2::theme_classic(base_size = 10) + ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(paths$out_figs, "figure_1_check_vs_published.png"), check, width = 9, height = 5.5, dpi = 200)
  log_msg(sprintf("    Figure 1: max |deviation| from published curve = %.3f (OLS) vs %.3f (lmrob)",
                  fig_cmp$max_abs_deviation_ols[1], fig_cmp$max_abs_deviation_lmrob[1]))
}
