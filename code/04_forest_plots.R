# Forest plots of the article:
#   Figure 2                Repeat ablation in prosthesis groups
#   Supplementary Figure S2 Tamponade or pericardial effusion requiring intervention
#   Supplementary Figure S3 Stroke or transient ischemic attack
#   Supplementary Figure S4 Repeat ablation, prosthesis groups versus controls
# Same data and models as scripts 01 and 02. The figures are written to output/figures/ as PNG, PDF and TIFF.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))
if (!capabilities("cairo")) stop("The figures need R's cairo devices.")

two_decimals <- function(x) sprintf("%.2f", x)
p_label <- function(p) if (is.na(p)) "P = NA" else if (p < 0.001) "P < 0.001" else sprintf("P = %.3f", p)

# Rows follow the order of the studies in Table 1 of the article
table1_order <- c("Hussein 2011", "Lakkireddy 2011", "Lang 2005", "Liu 2025", "Deng 2015", "Bai 2014", "Cheng 2026", "Almorad 2022", "Scacciavillani 2025")
sets <- read_data("analysis_sets.csv")
set_data <- function(set) {
  s <- sets[sets$set == set, ]
  studies <- split_studies(s$studies)
  get_counts(s$outcome, studies[order(match(studies, table1_order))])
}

# ---- proportions in one group -----------------------------------------------------------------------------------
# axis_mode "snap": round ticks around the data. axis_mode "fixed": ticks at 0.01%, 0.1%, 1% and 10%; proportions of zero lie
# below the 0.01% end of the axis and are drawn as arrows. Study intervals are exact (Clopper-Pearson).
draw_single <- function(dd, axis_mode, dec) {
  fit <- fit_proportion(dd); pred <- prediction_interval(fit)
  k <- fit$k; eps <- 1e-9; pf <- paste0("%.", dec, "f")
  cp <- t(vapply(seq_len(k), function(i) exact_two_sided(dd$event[i], dd$n[i]) / 100, numeric(2)))
  props <- dd$event / dd$n; props_lb <- cp[, 1]; props_ub <- cp[, 2]
  yi <- qlogis(pmax(pmin(props, 1 - eps), eps)); ci_l <- qlogis(pmax(props_lb, eps)); ci_u <- qlogis(pmin(props_ub, 1 - eps))
  est_text <- sprintf(paste0(pf, "%% [", pf, "; ", pf, "]"), 100 * props, 100 * props_lb, 100 * props_ub)
  b <- as.numeric(fit$b); lb <- as.numeric(fit$ci.lb); ub <- as.numeric(fit$ci.ub)
  est_overall <- sprintf(paste0(pf, "%% [", pf, "; ", pf, "]"), 100 * plogis(b), 100 * plogis(lb), 100 * plogis(ub))
  all_props <- c(props_lb, props_ub, plogis(lb), plogis(ub))
  if (axis_mode == "snap") {
    round_pct <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 30, 50, 70, 80, 90, 95, 98, 99, 99.5, 99.8, 99.9)
    lo <- max(round_pct[round_pct <= max(min(all_props) * 100, 0.01)]); hi <- min(round_pct[round_pct >= min(max(all_props) * 100, 99.9)])
    at_prop <- round_pct[round_pct >= lo & round_pct <= hi] / 100; at <- qlogis(at_prop)
    pad <- diff(range(at)) * 0.02; alim <- c(min(at) - pad, max(at) + pad)
  } else {
    alim <- qlogis(c(1e-4, min(0.999, max(all_props) + 0.01)))
    at_prop <- c(0.0001, 0.001, 0.01, 0.1); at <- qlogis(at_prop)
  }
  width <- diff(alim); text_area <- max(width * 1.8, 1.5)
  xlim <- c(alim[1] - text_area, alim[2] + max(width * 0.08, 0.30))
  x0 <- xlim[1] + 0.02 * text_area; x_est <- x0 + 0.30 * text_area; x_events <- x0 + 0.72 * text_area; x_total <- x0 + 0.84 * text_area
  step <- 0.11; rows <- seq(k, by = -step, length.out = k); row_overall <- min(rows) - 0.20
  foot <- sprintf("Heterogeneity: Tau\u00B2 = %.2f; likelihood-ratio Chi\u00B2 = %.2f, df = %d (%s); I\u00B2 = %.1f%%",
                  as.numeric(fit$tau2), as.numeric(fit$QE.LRT), k - 1L, p_label(as.numeric(fit$QEp.LRT)), as.numeric(fit$I2))
  pct <- function(v) if (dec == 2L && v < 0.01) "<0.01%" else paste0(sprintf(pf, v), "%")
  if (!anyNA(pred)) foot <- c(foot, paste0("95% prediction interval: ", pct(pred[1]), " to ", pct(pred[2])))

  old <- par(mar = c(4.2, 4, 0.8, 1.8), xpd = NA); on.exit(par(old))
  ef <- 4.84 / (par("din")[2] - par("mai")[1] - max(par("mai")[3] - par("csi"), 0))
  metafor::forest(x = yi, ci.lb = ci_l, ci.ub = ci_u, slab = dd$study, rows = rows, ylim = c(row_overall - 0.14 - 0.10 * length(foot), rows[1] + 0.34),
                  xlim = xlim, alim = alim, atransf = metafor::transf.ilogit, annotate = FALSE, header = FALSE, refline = NA, lty = c(1, 0, 0),
                  ilab = cbind(est_text), ilab.xpos = x_est, ilab.pos = 4, pch = 15, psize = 1.20, cex = 0.92, xaxt = "n", xlab = "", bty = "n",
                  textpos = c(x0, xlim[2]), efac = ef)
  usr <- par("usr")
  labs <- paste0(at_prop * 100, "%"); keep <- rep(TRUE, length(at)); w <- strwidth(labs, cex = 0.92)
  if (axis_mode == "snap" && length(at) > 2) {        # drop tick labels that would touch
    for (i in 2:(length(at) - 1)) { j <- max(which(keep[1:(i - 1)])); if (at[i] - at[j] < (w[j] + w[i]) / 2 * 1.4) keep[i] <- FALSE }
    if (sum(keep) > 2) { l2 <- tail(which(keep), 2); if (at[l2[2]] - at[l2[1]] < (w[l2[1]] + w[l2[2]]) / 2 * 1.4) keep[l2[1]] <- FALSE }
  }
  axis(1, at = at[keep], labels = labs[keep], cex.axis = 0.92, lwd = 0, lwd.ticks = 1, gap.axis = -1)
  segments(min(at, alim[1]), usr[3], max(at, alim[2]), usr[3], lwd = 1)
  mtext("Proportion (%), logit scale", side = 1, line = 2.3, at = mean(alim), cex = 0.92 * par("cex"))
  mid <- c(0.5, 0.35)
  text(x_events, rows, dd$event, adj = mid, cex = 0.92); text(x_total, rows, dd$n, adj = mid, cex = 0.92)
  top <- rows[1] + 0.20
  text(x0, top, "Study", pos = 4, font = 2, cex = 0.92); text(x_est, top, "Proportion, % [95% CI]", adj = c(0, 0.35), font = 2, cex = 0.92)
  text(x_events, top, "Events", adj = mid, font = 2, cex = 0.92); text(x_total, top, "Total", adj = mid, font = 2, cex = 0.92)
  segments(b, usr[3], b, rows[1] + 0.10, col = "red", lty = 2, lwd = 1.5)
  par(xpd = FALSE); clip(alim[1], alim[2], usr[3], usr[4])
  metafor::addpoly(b, ci.lb = lb, ci.ub = ub, row = row_overall, col = "#87CEEB", border = "#4682B4", mlab = "", annotate = FALSE, cex = 0.92, efac = ef)
  do.call("clip", as.list(usr)); par(xpd = NA)
  text(x0, row_overall, "Total (95% CI)", pos = 4, font = 2, cex = 0.92); text(x_est, row_overall, est_overall, pos = 4, font = 2, cex = 0.92)
  text(x_events, row_overall, sum(dd$event), adj = mid, font = 2, cex = 0.92); text(x_total, row_overall, sum(dd$n), adj = mid, font = 2, cex = 0.92)
  for (j in seq_along(foot)) text(x0, row_overall - 0.02 - 0.10 * j, foot[j], pos = 4, cex = 0.86)
}

# ---- risk ratios ------------------------------------------------------------------------------------------------
draw_comparison <- function(dat) {
  m <- meta::metabin(event.e, n.e, event.c, n.c, studlab = study, data = dat, sm = "RR", method = "Inverse", method.tau = "REML", random = TRUE, common = FALSE)
  k <- nrow(dat); yi <- m$TE; ci_l <- m$lower; ci_u <- m$upper; b <- m$TE.random; lb <- m$lower.random; ub <- m$upper.random
  est_text <- sprintf("%.2f [%.2f; %.2f]", exp(yi), exp(ci_l), exp(ci_u)); est_overall <- sprintf("%.2f [%.2f; %.2f]", exp(b), exp(lb), exp(ub))
  weight <- 100 * m$w.random / sum(m$w.random); size <- sqrt(weight); size <- 0.93 + 0.93 * (size - min(size)) / (max(size) - min(size))
  ticks <- c(0.1, 0.2, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 5, 10); r <- range(exp(c(ci_l, ci_u, lb, ub)))
  shown <- ticks[ticks >= r[1] & ticks <= r[2]]
  if (length(shown) < 3) { r <- c(max(ticks[ticks <= r[1]]), min(ticks[ticks >= r[2]])); shown <- ticks[ticks >= r[1] & ticks <= r[2]] }
  alim <- log(r); width <- diff(alim); text_area <- max(width * 1.75, 1.5)
  xlim <- c(alim[1] - text_area, alim[2] + width * 0.10); x0 <- xlim[1] + 0.02 * text_area
  x_col <- x0 + c(e_e = 0.34, n_e = 0.42, e_c = 0.52, n_c = 0.60, weight = 0.70, rr = 0.75) * text_area
  step <- 0.11; rows <- seq(k, by = -step, length.out = k); row_overall <- min(rows) - 0.20
  foot <- sprintf("Heterogeneity: Tau\u00B2 = %.2f; Cochran Q = %.2f, df = %d (%s); I\u00B2 = %.1f%%", m$tau2, m$Q, m$df.Q, p_label(m$pval.Q), 100 * m$I2)

  old <- par(mar = c(5.2, 4, 0.8, 1.8), xpd = NA); on.exit(par(old))
  ef <- 4.84 / (par("din")[2] - par("mai")[1] - max(par("mai")[3] - par("csi"), 0))
  metafor::forest(x = yi, ci.lb = ci_l, ci.ub = ci_u, slab = dat$study, rows = rows, ylim = c(row_overall - 0.26, rows[1] + 0.46), xlim = xlim, alim = alim,
                  atransf = exp, annotate = FALSE, header = FALSE, refline = NA, lty = c(1, 0, 0), ilab = cbind(est_text), ilab.xpos = x_col[["rr"]], ilab.pos = 4,
                  pch = 15, psize = size, cex = 0.92, xaxt = "n", xlab = "", bty = "n", textpos = c(x0, xlim[2]), efac = ef)
  usr <- par("usr")
  axis(1, at = log(shown), labels = sprintf("%g", shown), cex.axis = 0.92, lwd = 0, lwd.ticks = 1, gap.axis = -1)
  segments(alim[1], usr[3], alim[2], usr[3], lwd = 1); segments(0, usr[3], 0, rows[1] + 0.10, col = "red", lty = 2, lwd = 1.5)
  mtext("Risk ratio (log scale)", side = 1, line = 2.2, at = mean(alim), cex = 0.92 * par("cex"))
  mtext("Favours mechanical MVR", side = 1, line = 3.4, at = alim[1], adj = 0, cex = 0.85, font = 3); mtext("Favours control", side = 1, line = 3.4, at = alim[2], adj = 1, cex = 0.85, font = 3)
  mid <- c(0.5, 0.35); columns <- c(e_e = "event.e", n_e = "n.e", e_c = "event.c", n_c = "n.c")
  top <- rows[1] + 0.20
  for (cc in names(columns)) {
    v <- dat[[columns[[cc]]]]
    text(x_col[[cc]], rows, v, adj = mid, cex = 0.92); text(x_col[[cc]], row_overall, sum(v), adj = mid, font = 2, cex = 0.92)
    text(x_col[[cc]], top, if (startsWith(cc, "e")) "Events" else "Total", adj = mid, font = 2, cex = 0.80)
  }
  text(mean(x_col[c("e_e", "n_e")]), rows[1] + 0.34, "Mechanical MVR", adj = mid, font = 2, cex = 0.80); text(mean(x_col[c("e_c", "n_c")]), rows[1] + 0.34, "Control", adj = mid, font = 2, cex = 0.80)
  text(x_col[["weight"]], rows, sprintf("%.1f%%", weight), adj = mid, cex = 0.92); text(x_col[["weight"]], row_overall, "100.0%", adj = mid, font = 2, cex = 0.92)
  text(x0, top, "Study", pos = 4, font = 2, cex = 0.92); text(x_col[["weight"]], top, "Weight", adj = mid, font = 2, cex = 0.92)
  text(x_col[["rr"]] + strwidth("m", cex = 0.92) * 0.5, top, "RR [95% CI]", adj = c(0, 0.5), font = 2, cex = 0.92)
  par(xpd = FALSE); clip(alim[1], alim[2], usr[3], usr[4])
  metafor::addpoly(x = b, ci.lb = lb, ci.ub = ub, rows = row_overall, col = "#87CEEB", border = "#4682B4", mlab = "", annotate = FALSE, atransf = exp, cex = 0.92, efac = ef)
  do.call("clip", as.list(usr)); par(xpd = NA)
  text(x0, row_overall, "Total (95% CI)", pos = 4, font = 2, cex = 0.92); text(x_col[["rr"]], row_overall, est_overall, pos = 4, font = 2, cex = 0.92)
  text(x0, row_overall - 0.12, foot, pos = 4, cex = 0.86)
}

# ---- export -----------------------------------------------------------------------------------------------------
dir.create(file.path("output", "figures"), recursive = TRUE, showWarnings = FALSE)
export <- function(draw, name, height) {
  f <- file.path("output", "figures", paste0(name, c(".png", ".pdf", ".tif")))
  png(f[1], width = 10, height = height, units = "in", res = 300, type = "cairo"); draw(); dev.off()
  cairo_pdf(f[2], width = 10, height = height); draw(); dev.off()
  tiff(f[3], width = 10, height = height, units = "in", res = 500, compression = "lzw", type = "cairo"); draw(); dev.off()
  message("  written: ", sub("png$", "png, .pdf, .tif", f[1]))
}
comparison <- local({
  s <- c("Hussein 2011", "Lakkireddy 2011", "Lang 2005", "Deng 2015")
  e <- get_counts("repeat_ablation", s); ctl <- get_counts("repeat_ablation", s, "control")
  data.frame(study = s, event.e = e$event, n.e = e$n, event.c = ctl$event, n.c = ctl$n)
})
export(function() draw_single(set_data("repeat_main"), "snap", 1L), "Figure_2_repeat_ablation", 3.9)
export(function() draw_single(set_data("tamponade_main"), "fixed", 2L), "Figure_S2_tamponade", 4.1)
export(function() draw_single(set_data("stroke_main"), "fixed", 2L), "Figure_S3_stroke_or_TIA", 4.1)
export(function() draw_comparison(comparison), "Figure_S4_repeat_ablation_vs_controls", 3.9)
