# Compares every number listed in docs/reported_numbers.csv, as printed in the article and its Supplement, with the output files.
# A number passes when the value in the output file, rounded to the printed number of decimals, is the printed number.
key_columns <- list(prosthesis_group_results.csv = "set", entrapment_exploratory_sets.csv = "set", repeat_ablation_vs_controls.csv = c("analysis", "method"),
                    study_risk_ratios.csv = "study", study_proportions.csv = c("set", "study"), safety_events_vs_controls.csv = "outcome",
                    efficacy_exact_intervals.csv = c("study", "result", "group"))
tables <- lapply(names(key_columns), function(f) {
  x <- read.csv(file.path("output", f), stringsAsFactors = FALSE, encoding = "UTF-8")
  x$key <- do.call(paste, c(unname(x[key_columns[[f]]]), sep = " | "))
  x
})
names(tables) <- names(key_columns)

printed <- read.csv(file.path("docs", "reported_numbers.csv"), stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = "character")
value <- vapply(seq_len(nrow(printed)), function(i) {
  x <- tables[[printed$output_file[i]]]
  row <- which(x$key == printed$row[i])
  if (length(row) != 1 || !printed$column[i] %in% names(x)) stop("docs/reported_numbers.csv, line ", i + 1, ": row or column not found")
  as.numeric(x[row, printed$column[i]])
}, numeric(1))
below <- startsWith(printed$printed_value, "<")
number <- sub("^<", "", printed$printed_value)
decimals <- ifelse(grepl(".", number, fixed = TRUE), nchar(sub("^[^.]*\\.", "", number)), 0)
rounded <- mapply(function(v, d) formatC(round(v, d), format = "f", digits = d), value, decimals)
ok <- !is.na(value) & ifelse(below, value < as.numeric(number), rounded == number)
message("  numbers printed in the article and Supplement and reproduced here: ", sum(ok), " of ", length(ok))
if (!all(ok)) {
  print(cbind(printed[!ok, ], value = value[!ok]))
  warning(sum(!ok), " printed numbers were not reproduced; see the list above.", call. = FALSE)
}
