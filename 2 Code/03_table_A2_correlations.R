## =============================================================================
## 03_table_A2_correlations.R
## Table A2: means, standard deviations and zero-order correlations with 95%
## confidence intervals.
##
## The title, layout and note match apaTables::apa.cor.table(), so that
## function produces the Word table. The statistics are also computed directly
## (cor.test: Pearson r, Fisher-z 95% CI, two-sided p) for the comparison.
## The table uses the imputed data, n = 398. The SDs of anxiety (0.60) and
## intentions (0.82) only match after mean imputation; the raw SDs are 0.61
## and 0.83.
## =============================================================================

log_msg("03: Table A2 (correlations)")

a2_vars <- c("Attention to Media"                        = "att",
             "Frequency of Media Use"                    = "freq",
             "Climate Anxiety"                           = "anx",
             "Self-Efficacy"                             = "se",
             "Collective Efficacy"                       = "ce",
             "Pro-environmental Behavioral Intentions"   = "peb")
a2_data <- setNames(dat_imp[, a2_vars], names(a2_vars))

apaTables::apa.cor.table(a2_data,
                         filename = file.path(paths$out_tables, "table_A2_correlations_apaTables.doc"),
                         table.number = 2, show.conf.interval = TRUE)

## ---- Direct computation -----------------------------------------------------------
desc <- data.frame(row = seq_along(a2_vars), variable = names(a2_vars),
                   M = sapply(a2_data, mean), SD = sapply(a2_data, sd), row.names = NULL)
pairs <- subset(expand.grid(row = seq_along(a2_vars), col = seq_along(a2_vars)), row > col)
cors <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
  ct <- cor.test(a2_data[[pairs$row[i]]], a2_data[[pairs$col[i]]])
  data.frame(row = pairs$row[i], col = pairs$col[i], r = unname(ct$estimate),
             ci_low = ct$conf.int[1], ci_high = ct$conf.int[2], p = ct$p.value)
}))
cors$stars <- stars(cors$p)
write.csv(desc, file.path(paths$out_tables, "table_A2_descriptives.csv"), row.names = FALSE)
write.csv(cors, file.path(paths$out_tables, "table_A2_correlations.csv"), row.names = FALSE)

## Article-style matrix (r with stars, CI underneath) for a quick look
cell <- function(i, j) {
  z <- cors[cors$row == i & cors$col == j, ]
  paste0(fmt_nolead(z$r), z$stars, "\n[", fmt_nolead(z$ci_low), ", ", fmt_nolead(z$ci_high), "]")
}
mat <- data.frame(Variable = paste0(desc$row, ". ", desc$variable), M = fmt(desc$M), SD = fmt(desc$SD),
                  check.names = FALSE)
for (j in 1:5) mat[[as.character(j)]] <- sapply(seq_len(6), function(i) if (i > j) cell(i, j) else "")
ft <- apa_flextable(mat, title = "Table A2. Means, standard deviations, and zero-order correlations with confidence intervals",
                    note = paste("Note. M and SD are used to represent mean and standard deviation, respectively.",
                                 "Values in square brackets indicate the 95% confidence interval for each correlation.",
                                 "* indicates p < .05. ** indicates p < .01. Imputed data, n = 398."))
save_docx(ft, file.path(paths$out_tables, "table_A2_correlations.docx"))

## ---- Comparison with the article ----------------------------------------------
pub_A2 <- read.csv(file.path(paths$published, "table_A2_published.csv"),
                   colClasses = "character", na.strings = "")
pub_A2$row <- as.integer(pub_A2$row); pub_A2$col <- as.integer(pub_A2$col)

md <- merge(subset(pub_A2, statistic %in% c("M", "SD")),
            rbind(data.frame(statistic = "M",  row = desc$row, rep = desc$M),
                  data.frame(statistic = "SD", row = desc$row, rep = desc$SD)),
            by = c("statistic", "row"))
cmp_desc <- cbind(statistic = md$statistic, variable = names(a2_vars)[md$row], cell = paste0(md$row),
                  compare_to_published(md$value, md$rep))

rr <- merge(subset(pub_A2, statistic == "r"), cors, by = c("row", "col"))
cell_lab <- paste0("r(", rr$row, ",", rr$col, ")")
cmp_r <- rbind(
  cbind(statistic = "r",       variable = cell_lab, cell = cell_lab,
        compare_to_published(rr$value, rr$r, rr$stars.x, rr$stars.y)),
  cbind(statistic = "CI lower", variable = cell_lab, cell = cell_lab,
        compare_to_published(rr$ci_low.x, rr$ci_low.y), stars_published = NA, stars_reproduced = NA, stars_match = NA),
  cbind(statistic = "CI upper", variable = cell_lab, cell = cell_lab,
        compare_to_published(rr$ci_high.x, rr$ci_high.y), stars_published = NA, stars_reproduced = NA, stars_match = NA))
cmp_desc$stars_published <- NA; cmp_desc$stars_reproduced <- NA; cmp_desc$stars_match <- NA
cmp_A2 <- rbind(cmp_desc, cmp_r)
cmp_A2$involves_knn_variable <- grepl("^2$|r\\(2,|,2\\)", cmp_A2$cell)
write.csv(cmp_A2, file.path(paths$out_comp, "comparison_table_A2.csv"), row.names = FALSE)

log_msg(sprintf("    Table A2: %d/%d printed values reproduced (%d/%d not involving the KNN-imputed variable)",
                sum(cmp_A2$match), nrow(cmp_A2),
                sum(cmp_A2$match[!cmp_A2$involves_knn_variable]), sum(!cmp_A2$involves_knn_variable)))
