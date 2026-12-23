# Reproduce-then-extend: predicting secondary-school final grades
# (El Aissaoui et al. 2020)
# EXTRA (optional). Intro to Machine Learning, Bruce A. Desmarais
# Day 2: splines and GAMs
#
# A second splines/GAMs application, kept as an optional extra alongside
# the core kim_fdi_networks tutorial.

library(ggplot2)
library(mgcv)

options(width = 80)

# ---- The study and the reproduction gate ----
# Citation: El Aissaoui, O. et al. (2020). "A Multiple Linear
# Regression-Based Approach to Predict Student Performance." AI2SD 2019,
# AISC 1102, pp. 9-23. Springer. DOI 10.1007/978-3-030-36653-7_2.
# Data: Cortez & Silva (2008) Student Performance dataset, UCI ML
# Repository, DOI 10.24432/C50G6X (student-mat.csv, 395 students).
#
# The published model (their best, Model 6) predicts final math grade G3
# (0-20) from five predictors:
#   G3 = 17.7935 + 0.8627*Medu - 0.5603*goout - 1.2458*romanticyes -
#        0.4423*age - 1.6562*schoolsupyes
# The paper mean-imputes boxplot outliers in Medu, goout, and age before
# fitting (Section 3.2); we replicate that exactly for the reproduction.

raw <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/elaissaoui_student_grades/data/student-mat.csv",
  sep = ";", stringsAsFactors = FALSE)
# Local alternative when working offline from the zip:
# raw <- read.csv("data/student-mat.csv", sep = ";", stringsAsFactors = FALSE)

impute_outliers <- function(x) {
  out <- boxplot.stats(x)$out
  x[x %in% out] <- NA
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  x
}
dat <- raw
dat$romantic  <- factor(dat$romantic,  levels = c("no", "yes"))
dat$schoolsup <- factor(dat$schoolsup, levels = c("no", "yes"))
for (v in c("Medu", "goout", "age")) dat[[v]] <- impute_outliers(dat[[v]])
cat(sprintf("Students: %d. G3 range %d-%d, mean %.2f, %.0f%% at zero.\n",
            nrow(dat), min(dat$G3), max(dat$G3), mean(dat$G3), 100 * mean(dat$G3 == 0)))

# Absences is the one count predictor with real spread, and the main
# target for the nonlinear extension below; it is heavily right-skewed
# with a floor at zero.
ggplot(dat, aes(absences)) +
  geom_histogram(bins = 25, fill = "steelblue", colour = "white") +
  labs(x = "Absences (count)", y = "Students") +
  theme_minimal(base_size = 11)

# ---- Reproduced regression vs. published ----
form <- G3 ~ Medu + goout + romantic + age + schoolsup
fit_ols <- lm(form, data = dat)
published <- c(`(Intercept)` = 17.7935, Medu = 0.8627, goout = -0.5603,
               romanticyes = -1.2458, age = -0.4423, schoolsupyes = -1.6562)
reproduced <- round(coef(fit_ols)[names(published)], 4)
data.frame(Term = names(published), Published = published, Reproduced = as.numeric(reproduced))
stopifnot(all(abs(published - reproduced) < 1e-3))
cat(sprintf("N = %d, R^2 = %.3f\n", nrow(dat), summary(fit_ols)$r.squared))
# Every coefficient matches the published table.

# ---- Flexible mean functions for absences ----
# We hold Medu, goout, romantic, age, and schoolsup linear and vary only
# how absences enters: the model's implicit linear term, a cubic
# polynomial, and a GAM penalized smooth s(absences) (its wiggliness
# chosen by REML, not by us). We use a GAM smooth rather than ns()/bs()
# here: this predictor's heavy mass of repeated zeros collides with
# ns()'s automatic knot placement and triggers a boundary-knot warning,
# which the penalized smooth avoids.
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
fit_lin  <- lm(G3 ~ absences + Medu + goout + romantic + age + schoolsup, data = dat)
fit_poly <- lm(G3 ~ poly(absences, 3) + Medu + goout + romantic + age + schoolsup, data = dat)
fit_gam  <- gam(G3 ~ s(absences) + Medu + goout + romantic + age + schoolsup,
                data = dat, method = "REML")
edf <- summary(fit_gam)$s.table["s(absences)", "edf"]
pval_gam <- summary(fit_gam)$s.table["s(absences)", "p-value"]
cat(sprintf("GAM smooth of absences: edf = %.2f (a line would be 1), p = %s\n",
            edf, format.pval(pval_gam, digits = 2)))
# The effective degrees of freedom sit well above 1 with a small p-value:
# the GAM finds real curvature in how absences relates to G3, which the
# published linear term does not capture.

ref <- data.frame(Medu = mean(dat$Medu), goout = mean(dat$goout),
                   romantic = factor("no", levels = c("no", "yes")),
                   age = mean(dat$age),
                   schoolsup = factor("no", levels = c("no", "yes")))
grid_abs <- seq(min(dat$absences), max(dat$absences), length.out = 200)
newdat <- cbind(absences = grid_abs, ref[rep(1, length(grid_abs)), ])
curves <- rbind(
  data.frame(absences = grid_abs, fit = predict(fit_lin, newdat), model = "Linear"),
  data.frame(absences = grid_abs, fit = predict(fit_poly, newdat), model = "Polynomial (3)"),
  data.frame(absences = grid_abs, fit = predict(fit_gam, newdat), model = "GAM"))
ggplot() +
  geom_point(data = dat, aes(absences, G3), alpha = 0.18) +
  geom_line(data = curves, aes(absences, fit, colour = model, linetype = model), linewidth = 0.9) +
  labs(x = "Absences", y = "Predicted G3", colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
# The GAM traces a mild rise over the first several absences, then
# settles, while the linear fit stays flat and the unpenalized cubic
# starts to wiggle in the sparse right tail.

# ---- Out-of-sample comparison ----
# We split 70/30 and re-impute Medu, goout, and age using the training
# rows' own outlier bounds and mean, so no information about the test
# rows enters either half's imputed values.
set.seed(20240501)
tr_idx <- sample(nrow(raw), floor(0.70 * nrow(raw)))
reimpute <- function(df, ref_df) {
  df$romantic  <- factor(df$romantic,  levels = c("no", "yes"))
  df$schoolsup <- factor(df$schoolsup, levels = c("no", "yes"))
  for (v in c("Medu", "goout", "age")) {
    bounds <- boxplot.stats(ref_df[[v]])$out
    m <- mean(ref_df[[v]][!ref_df[[v]] %in% bounds])
    x <- df[[v]]
    x[x %in% boxplot.stats(ref_df[[v]])$out] <- NA
    x[is.na(x)] <- m
    df[[v]] <- x
  }
  df
}
tr <- reimpute(raw[tr_idx, ], raw[tr_idx, ])
te <- reimpute(raw[-tr_idx, ], raw[tr_idx, ])  # test rows imputed with train-only statistics

k_folds <- 10
folds <- sample(rep(1:k_folds, length.out = nrow(tr)))
learners <- list(
  Linear = function(tr_, te_) predict(lm(G3 ~ absences + Medu + goout + romantic + age + schoolsup, tr_), te_),
  `Polynomial (3)` = function(tr_, te_) predict(lm(G3 ~ poly(absences, 3) + Medu + goout + romantic + age + schoolsup, tr_), te_),
  GAM = function(tr_, te_) as.numeric(predict(gam(G3 ~ s(absences) + Medu + goout + romantic + age + schoolsup,
                                                   data = tr_, method = "REML"), te_)))
cv_rmse <- sapply(learners, function(fn) {
  mean(sapply(1:k_folds, function(k) rmse(tr$G3[folds == k], fn(tr[folds != k, ], tr[folds == k, ]))))
})
data.frame(Model = names(cv_rmse), Train_CV_RMSE = round(cv_rmse, 3))

test_rmse <- sapply(learners, function(fn) rmse(te$G3, fn(tr, te)))
data.frame(Model = names(test_rmse), Test_RMSE = round(test_rmse, 3))[order(test_rmse), ]
cat(sprintf("GAM vs. linear, held-out RMSE change: %+.1f%%\n",
            100 * (test_rmse["GAM"] - test_rmse["Linear"]) / test_rmse["Linear"]))

# ---- Takeaway ----
# The published OLS reproduces exactly, but the GAM shows the absences
# effect genuinely curves (edf printed above, well past a straight line),
# which a close look at the fitted-curve plot confirms. Read the held-out
# RMSE comparison above for whether that curvature also pays off in
# prediction, not just in-sample fit.

# ---- Independent exercises ----

# 1. A second smooth. Add goout as a second smooth, s(goout), to fit_gam
#    (keeping absences smoothed too), refit with method = "REML", and
#    check its effective df in summary(). Does it curve as much as
#    absences?

# 2. Override the smoothness. Refit fit_gam with
#    s(absences, k = 4) to cap its flexibility, and compare its edf and
#    held-out RMSE with the unconstrained version above.
