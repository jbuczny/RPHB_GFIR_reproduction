## =============================================================================
## 00_run_all.R: computational reproduction of
##
##   Maduneme, E. (2024). Some slice of climate anxiety ... is good: A
##   cross-sectional survey exploring the relationship between college
##   students' media exposure and perceptions about climate change. Journal of
##   Health Communication, 29(sup1), 45-56.
##   https://doi.org/10.1080/10810730.2024.2354370
##
## No analysis code was shared. Every step is rebuilt from the article, the
## online supplement and the OSF data, and checked against the printed values.
##
## Run: open GFIR_reproduction.Rproj (or setwd() to the project folder) and
## source("2 Code/00_run_all.R"). The first run downloads the data from OSF and
## the supplement from Taylor & Francis into "1 Source data"
## (download_sources.R); later runs reuse them. Takes about 1 minute.
##
## Output (all in "3 Output"):
##   data/        imputed data set, data audit
##   tables/      Tables A1-A5 (.docx in the article's layout, .csv with full
##                precision), supplement checks
##   figures/     Figure 1 (.png/.pdf) and a check against the published figure
##   comparison/  published vs reproduced, cell by cell; KNN sensitivity
##   logs/        lmrob summaries, session info, package citations, checksums
##                of the source files
## =============================================================================

required <- c("here", "jsonlite", "robustbase", "VIM", "apaTables", "ggplot2", "flextable", "officer",
              "effects", "ggeffects")
missing  <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install the missing packages first:\n  install.packages(c(",
       paste0('"', missing, '"', collapse = ", "), "))", call. = FALSE)
}

t0 <- Sys.time()
code_dir <- file.path(here::here(), "2 Code")
source(file.path(code_dir, "functions.R"))

source(file.path(code_dir, "download_sources.R"))

source(file.path(code_dir, "01_data_imputation.R"))
source(file.path(code_dir, "02_table_A1_demographics.R"))
source(file.path(code_dir, "03_table_A2_correlations.R"))
source(file.path(code_dir, "04_tables_A3_A5_robust_regressions.R"))
source(file.path(code_dir, "05_figure_1.R"))
source(file.path(code_dir, "06_sensitivity_knn.R"))

## ---- Overall comparison -----------------------------------------------------------

all_cmp <- rbind(
  data.frame(source = "Table A1 (counts)",   item = paste(cmp_A1$characteristic, cmp_A1$level, sep = ": "),
             published = cmp_A1$n_pub, reproduced = as.character(cmp_A1$n_rep), match = cmp_A1$n_match),
  data.frame(source = "Table A1 (percent)",  item = paste(cmp_A1$characteristic, cmp_A1$level, sep = ": "),
             published = cmp_A1$pct_pub, reproduced = cmp_A1$pct_rep, match = cmp_A1$pct_match),
  data.frame(source = "Table A2", item = paste(cmp_A2$statistic, cmp_A2$variable),
             published = cmp_A2$published, reproduced = cmp_A2$reproduced, match = cmp_A2$match),
  data.frame(source = "Tables A3-A5", item = paste(cmp$table, cmp$model, cmp$label),
             published = cmp$published, reproduced = cmp$reproduced, match = cmp$match),
  data.frame(source = "Supplement", item = paste(supp_cmp$table, supp_cmp$version, supp_cmp$term),
             published = supp_cmp$published, reproduced = supp_cmp$reproduced, match = supp_cmp$match))
write.csv(all_cmp, file.path(paths$out_comp, "comparison_all.csv"), row.names = FALSE)
score <- aggregate(match ~ source, data = all_cmp, FUN = function(x) c(matched = sum(x), total = length(x)))
score <- data.frame(source = score$source, matched = score$match[, "matched"], total = score$match[, "total"])
write.csv(score, file.path(paths$out_comp, "comparison_summary.csv"), row.names = FALSE)

## ---- Session information and package citations ---------------------------------------

writeLines(capture.output(sessionInfo()), file.path(paths$out_logs, "sessionInfo.txt"))
cite_pkgs <- c("base", "here", "jsonlite", "robustbase", "VIM", "apaTables", "ggplot2", "flextable", "officer", "effects", "ggeffects")
writeLines(unlist(lapply(cite_pkgs, function(p)
  c(paste0("## ", p, " ", if (p != "base") as.character(packageVersion(p)) else R.version.string),
    format(citation(p), style = "text"), ""))),
  file.path(paths$out_logs, "package_citations.txt"))

log_msg(sprintf("Done in %.1f s. Reproduced cells:", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
print(score, row.names = FALSE)
