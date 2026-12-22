# Runs the whole analysis. Start R in the folder that holds this file (or open Mitral-Valve.Rproj in RStudio) and run:
#   source("run_all.R", encoding = "UTF-8")
# Tables are written to output/ and figures to output/figures/. See README.md.
if (!file.exists(file.path("code", "functions.R"))) stop("Run this from the folder that holds run_all.R (current folder: ", getwd(), ").", call. = FALSE)
needed <- c("metafor", "lme4", "meta")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these packages first: ", paste(missing, collapse = ", "), call. = FALSE)

for (script in c("functions.R", "01_prosthesis_groups.R", "02_comparison_with_controls.R", "03_exact_intervals.R", "04_forest_plots.R",
                 "05_risk_of_bias_figure.R", "06_prisma_flow.R", "07_check_reported_numbers.R")) {
  if (script != "functions.R") message(script)
  source(file.path("code", script), encoding = "UTF-8")
}
writeLines(c(R.version.string, R.version$platform, paste(needed, vapply(needed, function(p) as.character(packageVersion(p)), ""))), file.path("output", "versions.txt"))
