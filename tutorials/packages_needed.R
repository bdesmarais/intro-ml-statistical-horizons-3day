# Run this script once, before opening any of the day's tutorial scripts.
# It installs every package the tutorials use, and then loads all of them,
# so a missing package shows up here instead of partway through a tutorial.

packages_needed <- c(
  "abess", "class", "dplyr", "e1071", "estimatr", "GGally", "ggplot2",
  "glmnet", "gridExtra", "haven", "kknn", "knitr", "lmtest", "mgcv",
  "patchwork", "pROC", "PRROC", "ranger", "readxl", "rpart", "rpart.plot",
  "sandwich", "tidyr", "xgboost"
)

missing_packages <- packages_needed[!sapply(packages_needed, requireNamespace, quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(sapply(packages_needed, library, character.only = TRUE))
