# Repeat ablation in prosthesis groups versus controls without a mechanical mitral valve: Hussein 2011, Lakkireddy 2011,
# Lang 2005 and Deng 2015. Also the paired safety counts, which are not pooled.
#
# Main analysis: risk ratio, inverse variance, random effects, restricted maximum likelihood, Wald interval.
# Wider interval: modified Hartung-Knapp-Sidik-Jonkman (the variance factor q is not allowed below 1).
# Checks: unmodified Hartung-Knapp-Sidik-Jonkman, Mantel-Haenszel, leaving out one study at a time, and risk differences.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))

studies <- c("Hussein 2011", "Lakkireddy 2011", "Lang 2005", "Deng 2015")
p <- get_counts("repeat_ablation", studies); ctl <- get_counts("repeat_ablation", studies, "control")
d <- data.frame(study = studies, ai = p$event, n1 = p$n, ci = ctl$event, n2 = ctl$n)

rows <- list()
add <- function(analysis, method, d, estimate, lower, upper, p = NA, tau2 = NA, i2 = NA, q = NA, unit = "risk ratio", note = "") {
  rows[[length(rows) + 1]] <<- data.frame(analysis = analysis, method = method, k = nrow(d), events_prosthesis = sum(d$ai), patients_prosthesis = sum(d$n1),
    events_control = sum(d$ci), patients_control = sum(d$n2), unit = unit, estimate = estimate, ci_lower = lower, ci_upper = upper, p_value = p,
    tau2 = tau2, i2 = i2, variance_factor_q = q, note = note)
}

risk_ratio <- function(d, analysis) {
  es <- metafor::escalc(measure = "RR", ai = ai, n1i = n1, ci = ci, n2i = n2, data = d)
  wald <- metafor::rma(yi, vi, data = es, method = "REML", test = "z")
  hk <- metafor::rma(yi, vi, data = es, method = "REML", test = "knha")
  k <- nrow(d); mu <- as.numeric(wald$b); tau2 <- wald$tau2
  q <- sum((es$yi - mu)^2 / (es$vi + tau2)) / (k - 1)
  se_mod <- as.numeric(wald$se) * sqrt(max(1, q)); tq <- qt(0.975, k - 1)
  add(analysis, "inverse variance, REML, Wald", d, exp(mu), exp(wald$ci.lb), exp(wald$ci.ub), wald$pval, tau2, wald$I2)
  add(analysis, "Hartung-Knapp-Sidik-Jonkman, unmodified", d, exp(mu), exp(hk$ci.lb), exp(hk$ci.ub), hk$pval, tau2, wald$I2, q)
  add(analysis, "Hartung-Knapp-Sidik-Jonkman, modified (q not below 1)", d, exp(mu), exp(mu - tq * se_mod), exp(mu + tq * se_mod), 2 * pt(-abs(mu / se_mod), k - 1), tau2, wald$I2, q)
  mh <- metafor::rma.mh(measure = "RR", ai = ai, n1i = n1, ci = ci, n2i = n2, data = d)
  add(analysis, "Mantel-Haenszel, common effect", d, exp(as.numeric(mh$b)), exp(mh$ci.lb), exp(mh$ci.ub), mh$pval)
  invisible(wald)
}
main <- risk_ratio(d, "all four studies")
for (i in seq_len(nrow(d))) risk_ratio(d[-i, ], paste("without", d$study[i]))

# Risk differences, for illustration: crude counts over unequal follow-up, not standardized for time
esd <- metafor::escalc(measure = "RD", ai = ai, n1i = n1, ci = ci, n2i = n2, data = d)
rd <- metafor::rma(yi, vi, data = esd, method = "REML", test = "z")
unit <- "percentage points"
add("risk difference", "inverse variance, REML, Wald", d, 100 * as.numeric(rd$b), 100 * rd$ci.lb, 100 * rd$ci.ub, rd$pval, rd$tau2, rd$I2, unit = unit)
r1 <- sum(d$ai) / sum(d$n1); r0 <- sum(d$ci) / sum(d$n2)
add("crude risk difference", "all patients counted together", d, 100 * (r1 - r0), NA, NA, unit = unit, note = sprintf("%.1f%% versus %.1f%%", 100 * r1, 100 * r0))
rr <- exp(c(as.numeric(main$b), main$ci.lb, main$ci.ub)); rr_mod <- unlist(rows[[3]][c("ci_lower", "ci_upper")])
add("risk ratio applied to the crude control risk", "Wald interval of the risk ratio; control risk treated as fixed", d, 100 * r0 * (rr[1] - 1), 100 * r0 * (rr[2] - 1), 100 * r0 * (rr[3] - 1), unit = unit)
add("risk ratio applied to the crude control risk", "modified Hartung-Knapp-Sidik-Jonkman interval; control risk treated as fixed", d, 100 * r0 * (rr[1] - 1), 100 * r0 * (rr_mod[[1]] - 1), 100 * r0 * (rr_mod[[2]] - 1), unit = unit)
write_result(do.call(rbind, rows), "repeat_ablation_vs_controls.csv")

# Risk ratio and weight of each study, as shown in Supplementary Figure S4
es <- metafor::escalc(measure = "RR", ai = ai, n1i = n1, ci = ci, n2i = n2, data = d)
write_result(data.frame(study = d$study, events_prosthesis = d$ai, patients_prosthesis = d$n1, events_control = d$ci, patients_control = d$n2,
                        risk_ratio = exp(as.numeric(es$yi)), ci_lower = exp(es$yi - qnorm(0.975) * sqrt(es$vi)), ci_upper = exp(es$yi + qnorm(0.975) * sqrt(es$vi)), weight_percent = as.numeric(weights(main))), "study_risk_ratios.csv")

# Safety events in both groups: counts added, not pooled
safety <- function(outcome, studies) {
  p <- get_counts(outcome, studies); ctl <- get_counts(outcome, studies, "control")
  data.frame(outcome = outcome, studies = paste(studies, collapse = "; "), k = length(studies), patients = sum(p$n) + sum(ctl$n),
             events_prosthesis = sum(p$event), patients_prosthesis = sum(p$n), events_control = sum(ctl$event), patients_control = sum(ctl$n))
}
write_result(rbind(safety("stroke_or_tia", c("Hussein 2011", "Lang 2005")), safety("tamponade_or_effusion", c("Hussein 2011", "Lakkireddy 2011", "Lang 2005"))), "safety_events_vs_controls.csv")
