# Figure 1: PRISMA 2020 flow diagram. Base R graphics. Counts are read from data/prisma_flow_counts.csv and checked before drawing.
if (!exists("fit_proportion")) source(file.path("code", "functions.R"))
if (!capabilities("cairo")) stop("The figures need R's cairo devices.")

x <- read_data("prisma_flow_counts.csv"); n <- as.list(setNames(x$n, x$item)); lab <- setNames(x$description, x$item)
reasons <- c("excluded_no_original_data", "excluded_case_report", "excluded_children_animal_laboratory", "excluded_no_af_ablation_with_pvi", "excluded_no_mechanical_mitral", "excluded_no_usable_data")
undecided <- c(excluded_no_af_ablation_with_pvi = "undecided_no_af_ablation_with_pvi", excluded_no_usable_data = "undecided_no_usable_data")
february <- n$identified_february_pubmed + n$identified_february_embase + n$identified_february_central
stopifnot(february + n$identified_august_new - n$duplicates_library - n$duplicates_selection == n$screened,
          n$screened - n$excluded_screening == n$sought, n$sought - n$not_retrieved == n$assessed,
          n$assessed - n$excluded_reports == n$included_reports, sum(unlist(n[reasons])) == n$excluded_reports,
          n$citation_sought - n$citation_not_retrieved == n$citation_excluded + n$citation_added)
big <- function(v) formatC(v, format = "d", big.mark = ",")
count <- function(text, v) paste0(text, " (n = ", big(v), ")")

line_height <- 2.15; size <- 0.78
rounded <- function(x0, y0, x1, y1, col, border, r = 1.2) {
  a <- seq(0, pi / 2, length.out = 12)
  polygon(c(x1 - r + r * cos(a), x0 + r - r * sin(a), x0 + r - r * cos(a), x1 - r + r * sin(a)),
          c(y1 - r + r * sin(a), y1 - r + r * cos(a), y0 + r - r * sin(a), y0 + r - r * cos(a)), col = col, border = border, lwd = 1)
}
box <- function(x0, y1, width, lines, level = rep(0, length(lines))) {
  y1 <- unname(y1); y0 <- y1 - (length(lines) * line_height + 1.6)
  rect(x0, y0, x0 + width, y1, lwd = 1, border = "black", col = "white")
  text(x0 + 1.2 + 2.2 * level, y1 - 0.8 - (seq_along(lines) - 0.5) * line_height, lines, adj = c(0, 0.5), cex = size)
  if (max(strwidth(lines, cex = size) + 2.2 * level) + 2.4 > width) message("  note: with this font a line is wider than its box")
  c(y0 = y0, y1 = y1, ym = (y0 + y1) / 2)
}
arrow <- function(x0, y0, x1, y1) arrows(x0, y0, x1, y1, length = 0.08, lwd = 1)
bottom <- 63.5 - (1 + length(reasons) + length(undecided)) * line_height - 1.6 - 4 - 5 * line_height - 1.6 - 1.2

draw <- function() {
  par(mar = c(0.3, 0.3, 0.3, 0.3), family = font)
  plot(c(0, 100), c(bottom, 100), type = "n", axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
  rounded(7, 95.2, 97, 99.4, "#F6C445", "#B8902A"); text(52, 97.3, "Identification of studies via databases", cex = 0.80, font = 2)
  left <- 7; wl <- 43; right <- 56; wr <- 41; mid <- left + wl / 2
  a <- box(left, 93.5, wl, c(paste0(count("Records identified from databases", february + n$identified_august_new), ":"), paste0(count("February 2026 searches", february), ":"),
           count("PubMed", n$identified_february_pubmed), count("Embase", n$identified_february_embase), count("Cochrane CENTRAL", n$identified_february_central),
           count("August 2026 update, new records", n$identified_august_new)), c(0, 1, 2, 2, 2, 1))
  box(right, 93.5, wr, c("Duplicate records removed:", count("Library deduplication", n$duplicates_library), count("Duplicates found during selection", n$duplicates_selection)), c(0, 1, 1))
  arrow(left + wl, a["ym"], right, a["ym"])
  s <- box(left, 77.5, wl, count("Records screened", n$screened)); box(right, 77.5, wr, count("Records excluded", n$excluded_screening))
  arrow(mid, a["y0"], mid, s["y1"]); arrow(left + wl, s["ym"], right, s["ym"])
  r <- box(left, 70.5, wl, count("Reports sought for retrieval", n$sought)); box(right, 70.5, wr, count("Reports not retrieved", n$not_retrieved))
  arrow(mid, s["y0"], mid, r["y1"]); arrow(left + wl, r["ym"], right, r["ym"])
  lines <- paste0(count("Reports excluded", n$excluded_reports), ":"); level <- 0
  for (i in reasons) {
    lines <- c(lines, count(lab[[i]], n[[i]])); level <- c(level, 1)
    if (i %in% names(undecided)) { lines <- c(lines, count("of which not determinable", n[[undecided[[i]]]])); level <- c(level, 2) }
  }
  g <- box(left, 63.5, wl, count("Reports assessed for eligibility", n$assessed)); h <- box(right, 63.5, wr, lines, level)
  arrow(mid, r["y0"], mid, g["y1"]); arrow(left + wl, g["ym"], right, g["ym"])
  yi <- h["y0"] - 4
  i <- box(left, yi, wl, c(count("Studies included in review", n$included_studies), count("Reports of included studies", n$included_reports)))
  j <- box(right, yi, wr, c("Other methods: citation searching", count("Records identified", n$citation_identified),
           paste0(count("Reports sought", n$citation_sought), "; ", count("not retrieved", n$citation_not_retrieved)), count("Reports assessed and excluded", n$citation_excluded),
           count("Studies added", n$citation_added)), c(0, 1, 1, 1, 1))
  arrow(mid, g["y0"], mid, i["y1"])
  band <- function(y0, y1, text) { rounded(1, y0, 5, y1, "#A9C8E8", "#4F79A6"); graphics::text(3, (y0 + y1) / 2, text, srt = 90, cex = 0.80, font = 2) }
  band(a["y0"] - 0.2, 93.5, "Identification"); band(h["y0"] - 0.2, 77.5, "Screening"); band(j["y0"] - 0.2, yi, "Included")
}
# The boxes were laid out for Arial (or a font with the same widths, such as Liberation Sans)
font <- local({
  f <- tempfile(fileext = ".pdf"); cairo_pdf(f, width = 4, height = 4); on.exit({ dev.off(); unlink(f) }); plot.new()
  ok <- abs(strwidth("mmmmmmmmmm", units = "inches", family = "Arial") / (10 * par("ps") / 72) - 0.833) < 0.02
  if (ok) "Arial" else "sans"
})
dir.create(file.path("output", "figures"), recursive = TRUE, showWarnings = FALSE)
f <- file.path("output", "figures", paste0("Figure_1_PRISMA_flow", c(".png", ".pdf", ".tif"))); height <- 7.6 * (100 - bottom) / 100
png(f[1], width = 8, height = height, units = "in", res = 300, type = "cairo", family = font); draw(); dev.off()
cairo_pdf(f[2], width = 8, height = height, family = font); draw(); dev.off()
tiff(f[3], width = 8, height = height, units = "in", res = 500, type = "cairo", compression = "lzw", family = font); draw(); dev.off()
message("  written: output/figures/Figure_1_PRISMA_flow.png, .pdf, .tif")
