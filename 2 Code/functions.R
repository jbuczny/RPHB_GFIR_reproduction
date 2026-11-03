## =============================================================================
## functions.R: helpers shared by the reproduction scripts
## Maduneme (2024), Journal of Health Communication, 29(sup1), 45-56.
## =============================================================================

## ---- Paths ------------------------------------------------------------------
## The project root is the folder that contains "GFIR_reproduction.Rproj".
## here::here() finds it when R runs inside the project (RStudio project, or a
## working directory anywhere inside the folder). "1 Source data" is filled by
## download_sources.R, so it need not exist yet.

project_root <- function() {
  root <- here::here()
  if (!file.exists(file.path(root, "GFIR_reproduction.Rproj"))) {
    stop("Could not locate the project root (folder containing 'GFIR_reproduction.Rproj').\n",
         "Open GFIR_reproduction.Rproj in RStudio, or setwd() to the project ",
         "folder before sourcing the scripts.", call. = FALSE)
  }
  root
}

paths <- local({
  root <- project_root()
  out  <- file.path(root, "3 Output")
  list(
    root       = root,
    raw_data   = file.path(root, "1 Source data", "data",
                           "climatechange_students_collective_efficacy.csv"),
    supplement = file.path(root, "1 Source data", "supplementary resources",
                           "uhcm_a_2354370_sm6461.docx"),
    published  = file.path(root, "2 Code", "published"),
    out_data   = file.path(out, "data"),
    out_tables = file.path(out, "tables"),
    out_figs   = file.path(out, "figures"),
    out_comp   = file.path(out, "comparison"),
    out_logs   = file.path(out, "logs")
  )
})
invisible(lapply(paths[grepl("^out_", names(paths))], dir.create,
                 recursive = TRUE, showWarnings = FALSE))

## ---- Small utilities ----------------------------------------------------------
center <- function(x) x - mean(x, na.rm = TRUE)

## Significance stars as used in the article (* p < .05, ** p < .01)
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))

## Fixed-decimal formatting; "-0.00" is kept when a negative value rounds to 0,
## as the article prints it.
fmt <- function(x, digits = 2) {
  out <- formatC(x, format = "f", digits = digits)
  out[is.na(x)] <- ""
  out
}
## APA style without a leading zero (for r, R2)
fmt_nolead <- function(x, digits = 2) sub("^(-?)0\\.", "\\1.", fmt(x, digits))

## gtsummary-style percentages (style_percent): integers for values >= 10%,
## one decimal below 10%.
fmt_pct <- function(p) {
  ifelse(p >= 10, sprintf("%.0f%%", p), sprintf("%.1f%%", p))
}

## Robust R2 and adjusted R2 as printed by summary.lmrob()
lmrob_fit_stats <- function(m) {
  s <- summary(m)
  c(R2 = unname(s$r.squared), adjR2 = unname(s$adj.r.squared), scale = unname(m$scale))
}

## ---- Robust regression ---------------------------------------------------------
## lmrob() with robustbase defaults (MM-estimator: bisquare psi, 95% efficiency,
## S-estimator start, IRWLS for the M-step). The S-step uses random subsamples,
## so a seed is set. If the default S-step does not converge (this happens for
## Table A5 Model 2 with some seeds), the model is refitted with more
## S-refinement steps. Converged fits are identical across seeds.
fit_lmrob <- function(formula, data, seed = 20240522, label = deparse(formula)) {
  set.seed(seed)
  warn <- character(0)
  m <- withCallingHandlers(
    robustbase::lmrob(formula, data = data),
    warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  refit <- FALSE
  if (!isTRUE(m$converged) || length(warn) > 0) {
    refit <- TRUE
    set.seed(seed)
    m <- robustbase::lmrob(formula, data = data,
                           control = robustbase::lmrob.control(k.max = 2000, maxit.scale = 2000))
    if (!isTRUE(m$converged)) stop("lmrob did not converge for: ", label, call. = FALSE)
  }
  attr(m, "refit_with_more_iterations") <- refit
  attr(m, "default_control_warnings")   <- unique(warn)
  m
}

## Coefficient table: estimate, robust SE, t, p (summary.lmrob uses the robust
## sandwich covariance, vcov(m)).
tidy_lmrob <- function(m) {
  cf <- summary(m)$coefficients
  data.frame(term = rownames(cf), b = cf[, 1], robust_se = cf[, 2], t = cf[, 3],
             p = cf[, 4], stars = stars(cf[, 4]), row.names = NULL, check.names = FALSE)
}

## ---- Comparison with published values -----------------------------------------
## A reproduced value "matches" when it equals the published value after
## rounding to the number of decimals the article printed.
decimals_of <- function(txt) {
  txt <- as.character(txt)
  ifelse(grepl("\\.", txt), nchar(sub("^[^.]*\\.", "", txt)), 0L)
}
compare_to_published <- function(published_txt, reproduced, stars_pub = NULL, stars_rep = NULL) {
  dec <- decimals_of(published_txt)
  pub <- as.numeric(published_txt)
  rep_round <- round(reproduced, dec)
  out <- data.frame(
    published  = published_txt,
    reproduced = mapply(function(x, d) formatC(x, format = "f", digits = d), reproduced, dec),
    reproduced_4dp = round(reproduced, 4),
    difference = round(reproduced - pub, 4),
    match      = abs(rep_round - pub) < 1e-9,
    stringsAsFactors = FALSE)
  if (!is.null(stars_pub)) {
    out$stars_published  <- ifelse(is.na(stars_pub), "", stars_pub)
    out$stars_reproduced <- stars_rep
    out$stars_match      <- out$stars_published == out$stars_reproduced
  }
  out
}

## ---- Word output --------------------------------------------------------------
apa_flextable <- function(df, title = NULL, note = NULL, header_labels = NULL) {
  ft <- flextable::flextable(df)
  if (!is.null(header_labels)) ft <- flextable::set_header_labels(ft, values = header_labels)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all")
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft, part = "header", border = officer::fp_border(width = 1))
  ft <- flextable::hline_bottom(ft, part = "header", border = officer::fp_border(width = 1))
  ft <- flextable::hline_bottom(ft, part = "body", border = officer::fp_border(width = 1))
  ft <- flextable::align(ft, j = -1, align = "center", part = "all")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  if (!is.null(title)) ft <- flextable::set_caption(ft, caption = title)
  if (!is.null(note))  ft <- flextable::add_footer_lines(ft, values = note)
  flextable::autofit(ft)
}
save_docx <- function(ft, file) {
  flextable::save_as_docx(ft, path = file,
                          pr_section = officer::prop_section(
                            page_size = officer::page_size(orient = "landscape")))
  invisible(file)
}

## ---- Logging ------------------------------------------------------------------
log_msg <- function(...) cat(format(Sys.time(), "[%H:%M:%S] "), ..., "\n", sep = "")
