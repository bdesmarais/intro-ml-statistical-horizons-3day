# Run this script once, before opening any of the day's tutorial scripts.
# It checks the R version, installs any missing package, and loads all of
# them, so a problem shows up here instead of partway through a tutorial.

if (getRversion() < "4.4.0") {
  warning("R ", getRversion(), " is older than the recommended 4.4.0+ ",
          "(mgcv's GAM smooths need 4.4 or newer).")
}

packages_needed <- c(
  "abess", "dplyr", "e1071", "ggplot2", "glmnet", "haven", "kknn",
  "lmtest", "mgcv", "pROC", "PRROC", "ranger", "readxl", "rpart",
  "rpart.plot", "sandwich", "splines", "xgboost"
)

missing_packages <- packages_needed[!sapply(packages_needed, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(sapply(packages_needed, library, character.only = TRUE))

cat(sprintf("R %s, %d packages loaded. Setup OK.\n", getRversion(), length(packages_needed)))
