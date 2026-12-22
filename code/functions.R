# Functions shared by the analysis scripts. Nothing is run here.

# ---- reading the data ------------------------------------------------------------------------------------------
read_data <- function(...) {
  read.csv(file.path("data", ...), stringsAsFactors = FALSE, na.strings = "NR", encoding = "UTF-8", check.names = FALSE)
}

# Counts of one outcome for a list of studies, in the order of the list
get_counts <- function(outcome, studies, group = "prosthesis", counts = read_data("extraction", "08_outcome_counts.csv")) {
  x <- counts[counts$outcome == outcome & counts$group == group, ]
  i <- match(studies, x$study)
  if (anyNA(i)) stop("No row for ", outcome, ", ", group, ": ", paste(studies[is.na(i)], collapse = ", "))
  d <- data.frame(study = x$study[i], event = as.numeric(x$events[i]), n = as.numeric(x$patients[i]))
  if (anyNA(d$event)) stop("Not reported (NR), so it cannot be counted: ", outcome, ", ", paste(d$study[is.na(d$event)], collapse = ", "))
  d
}

split_studies <- function(x) trimws(strsplit(x, ";", fixed = TRUE)[[1]])

# ---- exact limits (Clopper-Pearson), in percent ----------------------------------------------------------------
exact_two_sided <- function(x, n) 100 * as.numeric(binom.test(x, n)$conf.int)
exact_one_sided_upper <- function(x, n) 100 * as.numeric(binom.test(x, n, alternative = "less")$conf.int[2])
rule_of_three <- function(n) 100 * 3 / n          # only for sets without any event

# ---- pooled proportion: logit generalized linear mixed model, maximum likelihood --------------------------------
fit_proportion <- function(d, test = "z") {
  metafor::rma.glmm(measure = "PLO", xi = d$event, ni = d$n, slab = d$study, method = "ML", test = test)
}

# 95% prediction interval, t distribution with k - 2 degrees of freedom; at least five studies
prediction_interval <- function(fit) {
  if (fit$k < 5) return(c(NA_real_, NA_real_))
  b <- as.numeric(fit$b)
  100 * plogis(b + c(-1, 1) * qt(0.975, fit$k - 2) * sqrt(fit$tau2 + as.numeric(fit$se)^2))
}

# ---- profile-likelihood interval of the same model --------------------------------------------------------------
# metafor has no profile interval for rma.glmm. The marginal likelihood is computed here by adaptive Gauss-Hermite
# quadrature with 7 nodes, the approximation that rma.glmm uses through lme4 (nAGQ = 7).
gauss_hermite <- list(
  x = c(-2.651961356835233, -1.673551628767471, -0.816287882858965, 0, 0.816287882858965, 1.673551628767471, 2.651961356835233),
  w = c(0.000971781245099519, 0.0545155828191270, 0.425607252610128, 0.810264617556807, 0.425607252610128, 0.0545155828191270, 0.000971781245099519))

loglik_study <- function(x, n, mu, tau) {
  if (tau <= 0) return(dbinom(x, n, plogis(mu), log = TRUE) - lchoose(n, x))
  # mode of the integrand, by bounded minimisation
  mode <- optimize(function(u) -(x * (mu + u) - n * log1p(exp(mu + u)) - 0.5 * u^2 / tau^2), c(-60, 60), tol = 1e-12)$minimum
  p <- plogis(mu + mode)
  s <- 1 / sqrt(n * p * (1 - p) + 1 / tau^2)
  u <- mode + sqrt(2) * s * gauss_hermite$x
  eta <- mu + u
  a <- log(gauss_hermite$w) + x * eta - n * log1p(exp(eta)) - 0.5 * u^2 / tau^2 + gauss_hermite$x^2
  m <- max(a)
  m + log(sum(exp(a - m))) + log(sqrt(2) * s) - 0.5 * log(2 * pi) - log(tau)
}
loglik <- function(mu, tau, d) sum(mapply(loglik_study, d$event, d$n, MoreArgs = list(mu = mu, tau = tau)))
loglik_profile <- function(mu, d) max(-optimize(function(lt) -loglik(mu, exp(lt), d), c(-12, 4), tol = 1e-10)$objective, loglik(mu, 0, d))

# A limit that is not reached within 12 standard errors of the estimate is returned as NA ("not reached").
profile_interval <- function(d, estimate, se) {
  top <- max(-optim(c(estimate, 0), function(p) -loglik(p[1], exp(p[2]), d), method = "Nelder-Mead",
                    control = list(reltol = 1e-14, maxit = 4000))$value, loglik_profile(estimate, d))
  f <- function(m) top - loglik_profile(m, d) - qchisq(0.95, 1) / 2
  lower <- if (f(estimate - 12 * se) > 0) uniroot(f, c(estimate - 12 * se, estimate), tol = 1e-10)$root else NA_real_
  upper <- if (f(estimate + 12 * se) > 0) uniroot(f, c(estimate, estimate + 12 * se), tol = 1e-10)$root else NA_real_
  100 * plogis(c(lower, upper))
}

# ---- writing results --------------------------------------------------------------------------------------------
write_result <- function(x, file) {
  dir.create("output", showWarnings = FALSE)
  write.csv(x, file.path("output", file), row.names = FALSE, na = "")
  message("  written: output/", file, " (", nrow(x), " rows)")
}
