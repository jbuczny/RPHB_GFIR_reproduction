## =============================================================================
## 02_table_A1_demographics.R
## Table A1 ("Descriptive table of demographics"), cited in the text as Table 1.
##
## The layout ("Characteristic | N = 398", "n (%)", levels sorted by
## frequency, missing values in a separate row without a percentage) is the
## default output of gtsummary::tbl_summary(sort = all_categorical() ~
## "frequency"). The same rules are coded here in base R to keep dependencies
## low:
##   * percentages use the non-missing count as denominator,
##   * values >= 10% are printed as integers and values < 10% with one decimal,
##   * the missing-value row is shown last and labelled "Preferred to Not Answer".
## The table uses the raw (non-imputed) data, since it still shows the
## missing political-affiliation and education responses.
##
## Value labels come from the counts in Table A1. Every code has a unique
## count except gender codes 4 and 6 (n = 5 each): they are "Prefer to
## self-describe" and "Transgender" in some order. Code 4 = self-describe
## follows the Qualtrics default order; swapping the two changes nothing in
## any table or model.
## =============================================================================

log_msg("02: Table A1 (demographics)")

labels <- list(
  edu = c(`1` = "Freshman", `2` = "Sophomore", `3` = "Junior", `4` = "Senior",
          `5` = "Graduate/Professional Degree"),
  gender_code = c(`1` = "Woman", `2` = "Man", `3` = "Non-binary/third gender",
                  `4` = "Prefer to self-describe", `5` = "Prefer not to say",
                  `6` = "Transgender"),
  ethnicity_code = c(`1` = "Native American/American Indian", `2` = "Black/African-American",
                     `3` = "Hispanic/Latin(o/a/x)", `4` = "White", `5` = "Asian/Pacific Islander",
                     `6` = "More than one", `7` = "Other"),
  pol = c(`1` = "Very Liberal", `2` = "Somewhat Liberal", `3` = "Centrist",
          `4` = "Somewhat Conservative", `5` = "Very Conservative"))
headings <- c(edu = "Education", gender_code = "Gender",
              ethnicity_code = "Race/Ethnicity", pol = "Political Affiliation")

tab_categorical <- function(x, lab, heading) {
  n_nonmiss <- sum(!is.na(x))
  counts <- table(factor(x, levels = names(lab), labels = lab))
  counts <- counts[counts > 0]
  ## Sort by frequency; ties keep alphabetical order (gtsummary behaviour for
  ## character variables)
  counts <- counts[order(-as.numeric(counts), names(counts))]
  out <- data.frame(characteristic = heading, level = names(counts), n = as.integer(counts),
                    pct = fmt_pct(100 * as.numeric(counts) / n_nonmiss), stringsAsFactors = FALSE)
  if (anyNA(x)) {
    out <- rbind(out, data.frame(characteristic = heading, level = "Preferred to Not Answer",
                                 n = sum(is.na(x)), pct = "", stringsAsFactors = FALSE))
  }
  out
}

table_A1 <- do.call(rbind, lapply(names(labels), function(v)
  tab_categorical(dat_raw[[v]], labels[[v]], headings[[v]])))
table_A1$cell <- ifelse(table_A1$pct == "", as.character(table_A1$n),
                        sprintf("%d (%s)", table_A1$n, table_A1$pct))
write.csv(table_A1, file.path(paths$out_tables, "table_A1_demographics.csv"), row.names = FALSE)

## Word table in the article's layout

ft_rows <- do.call(rbind, lapply(split(table_A1, factor(table_A1$characteristic, levels = headings)),
  function(b) rbind(data.frame(Characteristic = b$characteristic[1], N = ""),
                    data.frame(Characteristic = paste0("    ", b$level), N = b$cell))))
ft <- apa_flextable(ft_rows, title = "Table A1. Descriptive table of demographics",
                    header_labels = list(Characteristic = "Characteristic", N = sprintf("N = %d", nrow(dat_raw))),
                    note = "Note. n (%). Percentages use non-missing responses as the denominator. Reproduction of Maduneme (2024), Appendix A.")
ft <- flextable::bold(ft, i = which(ft_rows$N == ""), j = 1)
save_docx(ft, file.path(paths$out_tables, "table_A1_demographics.docx"))

## Sample description in the Results text

text_stats <- data.frame(
  statistic = c("Age, median", "Sophomores (%)", "Women (%)", "White (%)", "Somewhat liberal (%)"),
  published = c("20", "45", "67", "70", "48"),
  reproduced = c(median(dat_raw$age),
                 round(100 * mean(dat_raw$edu == 2, na.rm = TRUE)),
                 round(100 * mean(dat_raw$gender_code == 1)),
                 round(100 * mean(dat_raw$ethnicity_code == 4)),
                 round(100 * mean(dat_raw$pol == 2, na.rm = TRUE))))
text_stats$match <- text_stats$published == as.character(text_stats$reproduced)

## ---- Comparison with the article ----------------------------------------------

pub_A1 <- read.csv(file.path(paths$published, "table_A1_published.csv"),
                   colClasses = "character", na.strings = NULL)
cmp_A1 <- merge(pub_A1, table_A1[, c("characteristic", "level", "n", "pct")],
                by = c("characteristic", "level"), all = TRUE, suffixes = c("_pub", "_rep"), sort = FALSE)
cmp_A1$n_match   <- cmp_A1$n_pub == as.character(cmp_A1$n_rep)
cmp_A1$pct_match <- cmp_A1$pct_pub == cmp_A1$pct_rep
cmp_A1$note <- ifelse(!cmp_A1$pct_match,
  "Count reproduced; printed percentage has 2 decimals and the missing-education row has a percentage, which gtsummary does not produce (hand edit in the article)", "")
cmp_A1 <- cmp_A1[order(match(cmp_A1$characteristic, headings), -as.numeric(cmp_A1$n_pub)), ]
write.csv(cmp_A1, file.path(paths$out_comp, "comparison_table_A1.csv"), row.names = FALSE)
write.csv(text_stats, file.path(paths$out_comp, "comparison_results_text_sample.csv"), row.names = FALSE)

log_msg(sprintf("    Table A1: %d/%d counts and %d/%d percentages reproduced",
                sum(cmp_A1$n_match), nrow(cmp_A1), sum(cmp_A1$pct_match), nrow(cmp_A1)))
