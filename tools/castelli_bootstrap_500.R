# Rebuilds the precomputed B = 500 bootstrap in the Castelli tutorial.
# Run from the repository root: Rscript tools/castelli_bootstrap_500.R
# Takes about 35 minutes; writes the CSV the tutorial loads as a fallback.

suppressPackageStartupMessages({
  library(haven); library(glmnet); library(abess); library(pROC)
})
set.seed(20240607)

tutorial_dir <- "tutorials/day2_regression_and_regularization/castelli_froio_farright_media"
setup_lines <- readLines(file.path(tutorial_dir, "castelli_froio_farright_media.R"))
stop_at <- grep("diffs_live <- run_bootstrap", setup_lines)
tmp_setup <- tempfile(fileext = ".R")
writeLines(setup_lines[seq_len(stop_at - 1)], tmp_setup)
source(tmp_setup)

t0 <- Sys.time()
diffs_500 <- run_bootstrap(b_reps = 500, n_folds = 5)
cat(sprintf("B = 500 bootstrap: %.1f minutes\n", as.numeric(Sys.time() - t0, units = "mins")))

out <- summarize_bootstrap(diffs_500)
out_path <- file.path(tutorial_dir, "data", "castelli_bootstrap_b500.csv")
write.csv(out, out_path, row.names = FALSE)
cat("Wrote", out_path, "\n")
