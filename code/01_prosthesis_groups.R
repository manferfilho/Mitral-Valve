# Pooled proportions and exact limits in the prosthesis groups:
# repeat ablation, tamponade or pericardial effusion needing intervention, stroke or TIA, catheter entrapment.
# The studies of each analysis are listed in data/analysis_sets.csv; the counts are in data/extraction/08_outcome_counts.csv.
#
# Model: logit generalized linear mixed model, maximum likelihood, Wald 95% confidence interval (metafor::rma.glmm).
#   It is fitted only when the set has at least three studies and at least one event.
# Prediction interval: t distribution with k - 2 degrees of freedom, only with five studies or more.
# Every set also has exact (Clopper-Pearson) limits; sets without events have the Rule of Three.
# For the sets marked extra_intervals = yes, a t-based and a profile-likelihood interval of the same model are added.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))

sets <- read_data("analysis_sets.csv")
counts <- read_data("extraction", "08_outcome_counts.csv")

run_set <- function(s) {
  d <- get_counts(s$outcome, split_studies(s$studies), counts = counts)
  if (!is.na(s$events_changed) && nzchar(s$events_changed)) {     # for example "Bai 2014=1": count one event for Bai 2014
    ch <- strsplit(s$events_changed, "=", fixed = TRUE)[[1]]
    d$event[d$study == ch[1]] <- as.numeric(ch[2])
  }
  k <- nrow(d); events <- sum(d$event); n <- sum(d$n)
  two <- exact_two_sided(events, n)
  row <- data.frame(
    set = s$set, outcome = s$outcome, description = s$description, studies = paste(d$study, collapse = "; "), k = k, events = events, patients = n,
    crude_percent = 100 * events / n, exact_lower = two[1], exact_upper = two[2], exact_one_sided_upper = exact_one_sided_upper(events, n),
    rule_of_three = if (events == 0) rule_of_three(n) else NA, model = "not fitted", estimate = NA, ci_lower = NA, ci_upper = NA, tau2 = NA, i2 = NA,
    lrt_chi2 = NA, lrt_p = NA, prediction_lower = NA, prediction_upper = NA, t_lower = NA, t_upper = NA, profile_lower = NA, profile_upper = NA)
  if (events > 0 && k >= 3) {
    fit <- fit_proportion(d)
    row$model <- "logit GLMM, ML, Wald"
    row[c("estimate", "ci_lower", "ci_upper")] <- 100 * plogis(c(as.numeric(fit$b), fit$ci.lb, fit$ci.ub))
    row[c("tau2", "i2", "lrt_chi2", "lrt_p")] <- c(fit$tau2, fit$I2, fit$QE.LRT, fit$QEp.LRT)
    row[c("prediction_lower", "prediction_upper")] <- prediction_interval(fit)
    if (s$extra_intervals == "yes") {
      ft <- fit_proportion(d, test = "t")
      row[c("t_lower", "t_upper")] <- 100 * plogis(c(ft$ci.lb, ft$ci.ub))
      row[c("profile_lower", "profile_upper")] <- profile_interval(d, as.numeric(fit$b), as.numeric(fit$se))
    }
  }
  list(row = row, input = cbind(set = s$set, d))
}
res <- lapply(seq_len(nrow(sets)), function(i) run_set(sets[i, ]))
prosthesis_group_results <- do.call(rbind, lapply(res, `[[`, "row"))
write_result(prosthesis_group_results, "prosthesis_group_results.csv")
write_result(do.call(rbind, lapply(res, `[[`, "input")), "prosthesis_group_inputs.csv")

# Proportion and exact interval of each study in the main analyses, as shown in Figure 2 and Supplementary Figures S2 and S3
main <- sets[sets$set %in% c("repeat_main", "tamponade_main", "stroke_main", "entrapment_main"), ]
write_result(do.call(rbind, lapply(seq_len(nrow(main)), function(i) {
  d <- get_counts(main$outcome[i], split_studies(main$studies[i]), counts = counts)
  two <- t(mapply(exact_two_sided, d$event, d$n))
  data.frame(set = main$set[i], outcome = main$outcome[i], study = d$study, events = d$event, patients = d$n, percent = 100 * d$event / d$n, exact_lower = two[, 1], exact_upper = two[, 2])
})), "study_proportions.csv")

# Exploratory entrapment sets: reports in doubt are added to the main set (none enters a main analysis).
# Wang 2009 and Liu 2010 each described one entrapment; the number of their patients with a mechanical mitral valve is uncertain,
# so several denominators are used. For Enriquez 2017 either no event or, as a worst case, one event is assumed.
base <- prosthesis_group_results[prosthesis_group_results$set == "entrapment_main", ]
x <- read_data("entrapment_exploratory_sets.csv")
events <- base$events + x$events_added; n <- base$patients + x$patients_added
two <- t(mapply(exact_two_sided, events, n))
write_result(data.frame(set = x$set, description = x$description, k = base$k + x$studies_added, events = events, patients = n, crude_percent = 100 * events / n,
                        exact_lower = two[, 1], exact_upper = two[, 2], exact_one_sided_upper = mapply(exact_one_sided_upper, events, n),
                        rule_of_three = ifelse(events == 0, rule_of_three(n), NA)), "entrapment_exploratory_sets.csv")
