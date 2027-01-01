# Install the CRAN packages used by the original 2022 dissertation analysis.
# Run from the repository root:
#   Rscript GAP_model_AUG_2022v2/install_packages.R

packages <- c(
  "tidyverse",
  "readxl",
  "boot",
  "Metrics",
  "AICcmodavg",
  "caret",
  "verification",
  "MCS"
)

missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) == 0) {
  message("All dissertation packages are already installed.")
} else {
  install.packages(missing, repos = "https://cloud.r-project.org")
}
