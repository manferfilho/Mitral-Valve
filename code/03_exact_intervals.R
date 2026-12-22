# Exact (Clopper-Pearson) 95% confidence intervals of the study-level results on freedom from atrial arrhythmia.
# These results are shown study by study and are not pooled: only two studies reported at the planned time point.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))

x <- read_data("extraction", "10_efficacy_counts.csv")
x <- x[!is.na(x$free_of_recurrence), ]
two <- t(mapply(exact_two_sided, x$free_of_recurrence, x$patients))
show <- x$exact_interval == "yes"      # no interval where follow-up varied so much that the proportion is only descriptive
write_result(data.frame(x[c("study", "result", "planned_time_point", "group", "who_is_counted", "free_of_recurrence", "patients")],
                        percent = 100 * x$free_of_recurrence / x$patients, exact_lower = ifelse(show, two[, 1], NA), exact_upper = ifelse(show, two[, 2], NA)),
             "efficacy_exact_intervals.csv")
