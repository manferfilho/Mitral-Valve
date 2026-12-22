# Supplementary Figure S1: item-level risk of bias (JBI checklists). Base R graphics; no statistical model.
# The answers are read from data/extraction/13_risk_of_bias_comparisons.csv and 14_risk_of_bias_prosthesis.csv.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))
if (!capabilities("cairo")) stop("The figures need R's cairo devices.")

read_items <- function(file) read.csv(file.path("data", "extraction", file), stringsAsFactors = FALSE, na.strings = character(0), encoding = "UTF-8", check.names = FALSE)
panel_a <- read_items("13_risk_of_bias_comparisons.csv"); panel_b <- read_items("14_risk_of_bias_prosthesis.csv")

colours <- c(Y = "#2E8B57", N = "#C0392B", U = "#E6B820", "NA" = "#BDBDBD")
draw_panel <- function(d, title, legend = FALSE) {
  items <- setdiff(names(d), c("study", "result", "use")); rows <- d$result
  nr <- length(rows); ni <- length(items)
  plot.new(); plot.window(xlim = c(-9, ni + 0.6), ylim = c(if (legend) -1.9 else 0.3, nr + 2.4), xaxs = "i", yaxs = "i")
  text(-9, nr + 2.0, title, adj = c(0, 0.5), font = 2, cex = 0.8)
  text(seq_along(items), nr + 1.0, items, cex = 0.62, font = 2)
  for (i in seq_len(nr)) {
    y <- nr - i + 1
    if (i %% 2 == 0) rect(-9, y - 0.5, ni + 0.6, y + 0.5, col = "#F4F4F4", border = NA)
    text(-8.9, y, rows[i], adj = c(0, 0.5), cex = 0.55)
    answer <- unlist(d[i, items]); stopifnot(all(answer %in% names(colours)))
    points(seq_along(items), rep(y, ni), pch = 21, cex = 1.95, bg = colours[answer], col = "white", lwd = 0.6)
    text(seq_along(items), y, ifelse(answer == "NA", "-", answer), cex = 0.58, col = "white", font = 2)
  }
  if (legend) {
    x <- c(-8.8, -6.3, -4.0, -1.2)
    points(x, rep(-0.6, 4), pch = 21, cex = 1.95, bg = colours, col = "white"); text(x + 0.35, -0.6, c("Yes", "No", "Unclear", "Not applicable"), adj = c(0, 0.5), cex = 0.6)
    foot <- "No summary score is assigned. Each row appraised independently by two co-authors, with a designated tiebreaker (Supplementary Methods)."
    text(-8.8, -1.4, foot, adj = c(0, 0.5), cex = min(0.6, 0.6 * (ni + 0.6 + 8.8 - 0.1) / strwidth(foot, cex = 0.6)))
  }
}
draw <- function() {
  par(mar = c(0.5, 0.5, 0.5, 0.5), family = "sans"); layout(matrix(1:2, ncol = 1), heights = c(12.4, 47.6))
  draw_panel(panel_a, "A. Comparisons with controls and two associations (revised JBI checklist for cohort studies)")
  draw_panel(panel_b, "B. Results in prosthesis groups, and studies described in words (JBI case-series checklist, with items S1 and S2)", legend = TRUE)
}
dir.create(file.path("output", "figures"), recursive = TRUE, showWarnings = FALSE)
f <- file.path("output", "figures", paste0("Figure_S1_risk_of_bias", c(".pdf", ".png", ".tif")))
cairo_pdf(f[1], width = 8.5, height = 12.69); draw(); dev.off()
png(f[2], width = 8.5, height = 12.69, units = "in", res = 300, type = "cairo"); draw(); dev.off()
tiff(f[3], width = 8.5, height = 12.69, units = "in", res = 500, type = "cairo", compression = "lzw"); draw(); dev.off()
message("  written: output/figures/Figure_S1_risk_of_bias.png, .pdf, .tif")
