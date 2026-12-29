# Desposato, Wang & Wu (2021): mobilization, repression, and political trust
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 1: model evaluation

library(ggplot2)
options(width = 80)
set.seed(2021)

# ---- The study ----
# Citation: Scott W. Desposato, Gang Wang, and Jason Y. Wu (2021). "The Long-
# Term Impact of Mobilization and Repression on Political Trust." Comparative
# Political Studies 54(14): 2447-2474.
# Replication source: Harvard Dataverse, doi:10.7910/DVN/DCAKKT.
#
# The design: the authors surveyed Chinese college graduates and compared
# respondents who began college during the 1989 Tiananmen student movement
# (the treated "Tiananmen cohort", T = 1) with those who enrolled shortly
# after the movement was suppressed (T = 0), using the enrollment-year cutoff
# as a natural experiment. Their claim is that mass mobilization and state
# repression depress political trust for decades, most for the central
# government and least for local government.
#
# The main model (Table 5): for each of three outcomes, trust in the
# central, provincial, and local government (each a 0-10 scale), the
# paper's primary specification is OLS on the Tiananmen-cohort indicator
# plus five demographic controls:
#   Trust = b0 + b1*T + b2*Education + b3*CCP + b4*GovtJob + b5*Income2 +
#           b6*marriage + error

# DWW_CPS.RData is the original file downloaded from Dataverse.
load(url("https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/data/DWW_CPS.RData"))
# Local alternative when working offline from the zip:
# load("data/DWW_CPS.RData")

predictors <- c("T", "Education", "CCP", "GovtJob", "Income2", "marriage")
form_cent  <- as.formula(paste("TrustCent ~", paste(predictors, collapse = " + ")))
eda <- data[, c("TrustCent", predictors)]
cat("Respondents:", nrow(data), "\n")

# Trust in the central government: a 0-10 self-report, treated as
# continuous for OLS. It piles up at the high end with a ceiling spike at
# 10, so the mean baseline is already a strong reference point.
ggplot(eda, aes(x = TrustCent)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1,
                 fill = "steelblue", colour = "white", boundary = -0.5) +
  labs(x = "Trust in central government (0-10)", y = "Density",
       title = "Outcome distribution") +
  theme_minimal(base_size = 11)
cat(sprintf("Median %.0f, mean %.2f, at ceiling (10): %.1f%%\n",
            median(eda$TrustCent), mean(eda$TrustCent),
            100 * mean(eda$TrustCent == 10)))

# The main predictor is T: the paper claims the Tiananmen cohort reports
# lower central-government trust.
grp <- tapply(eda$TrustCent, eda$T, mean)
cat(sprintf("Mean trust: post-cohort (T=0) %.2f, Tiananmen cohort (T=1) %.2f\n",
            grp["0"], grp["1"]))

# Collinearity check: every VIF should sit near 1 for the OLS coefficients
# to be cleanly identified.
vif_manual <- function(form, df) {
  x <- model.matrix(form, df)[, -1, drop = FALSE]
  vapply(seq_len(ncol(x)), function(j) {
    fit <- lm.fit(cbind(1, x[, -j, drop = FALSE]), x[, j])
    r2j <- 1 - sum(fit$residuals^2) / sum((x[, j] - mean(x[, j]))^2)
    1 / (1 - r2j)
  }, numeric(1))
}
round(setNames(vif_manual(form_cent, eda), predictors), 2)

# ---- Reproduction of the published regression ----
m_cent  <- lm(TrustCent  ~ T + Education + CCP + GovtJob + Income2 + marriage, data = data)
m_prov  <- lm(TrustProv  ~ T + Education + CCP + GovtJob + Income2 + marriage, data = data)
m_local <- lm(TrustLocal ~ T + Education + CCP + GovtJob + Income2 + marriage, data = data)
coef_row <- function(m) {
  s <- summary(m)$coefficients
  c(Estimate = round(s["T", "Estimate"], 3), SE = round(s["T", "Std. Error"], 3))
}
rbind(`Central gov.` = coef_row(m_cent), `Provincial gov.` = coef_row(m_prov),
      `Local gov.` = coef_row(m_local))
# Matches the paper's gradient: the Tiananmen-cohort effect is strongest
# for the central government and weakest, and no longer significant, for
# local government.

pub <- c(`(Intercept)` = 7.559, T = -0.511, Education = -0.610, CCP = 0.365,
         GovtJob = 0.583, Income2 = -0.091, marriage = 0.847)
reproduced <- round(coef(m_cent), 3)
data.frame(Term = names(pub), Published = as.numeric(pub),
           Reproduced = as.numeric(reproduced[names(pub)]))
stopifnot(max(abs(reproduced[names(pub)] - pub)) < 0.0015)
# Every coefficient reproduces within 1 in the last printed digit.

# ---- Day 1: model evaluation ----
# Everything above is explanatory: the OLS coefficient on T is estimated
# and interpreted, and the paper never asks how well the model predicts a
# new respondent's trust. This section asks the predictive question on the
# same outcome and the same six predictors, judging models by honest
# out-of-sample error.
d <- data[, c("TrustCent", predictors)]
d <- d[complete.cases(d), ]
n <- nrow(d)
rmse <- function(a, b) sqrt(mean((a - b)^2))
mae  <- function(a, b) mean(abs(a - b))
r2   <- function(truth, pred) 1 - sum((truth - pred)^2) / sum((truth - mean(truth))^2)

# In-sample error: fit and score on the same rows. This is optimistic by
# construction, since the model has already seen every answer.
m_full <- lm(form_cent, d)
insample_rmse <- rmse(d$TrustCent, predict(m_full))
cat(sprintf("In-sample RMSE (all %d rows): %.3f, R^2: %.3f\n",
            n, insample_rmse, summary(m_full)$r.squared))

# ---- A single train/test split ----
tr_idx <- sample(n, round(0.70 * n))
train  <- d[tr_idx, ]
test   <- d[-tr_idx, ]
m_split <- lm(form_cent, train)
tr_rmse <- rmse(train$TrustCent, predict(m_split))
te_rmse <- rmse(test$TrustCent,  predict(m_split, test))
cat(sprintf("Train RMSE %.3f, held-out test RMSE %.3f (%s)\n", tr_rmse, te_rmse,
            if (te_rmse > tr_rmse) "test is harder, as expected" else
              "test came out easier on this draw, which single splits can do"))
# Whichever way that comparison fell, it is one random draw: with only a
# few hundred test respondents, which rows land in the test set moves the
# estimate substantially. Cross-validation below averages that noise away
# and uses every row for both training and testing.

# ---- 10-fold cross-validation ----
k_folds <- 10
folds <- sample(rep(1:k_folds, length.out = n))
cv_ols_pred <- numeric(n)
for (k in 1:k_folds) {
  tri <- folds != k; tei <- folds == k
  fit <- lm(form_cent, d[tri, ])
  cv_ols_pred[tei] <- predict(fit, d[tei, ])
}
cv_rmse_ols <- rmse(d$TrustCent, cv_ols_pred)
cat(sprintf("10-fold CV RMSE (OLS): %.3f, vs. in-sample RMSE %.3f (gap %.3f)\n",
            cv_rmse_ols, insample_rmse, cv_rmse_ols - insample_rmse))
# A six-predictor linear model has little capacity to overfit, which is
# why that gap is close to zero.

# ---- Bias-variance: a validation curve in income's polynomial degree ----
# Income2 is the only appreciably continuous predictor. We replace its
# linear term with a degree-p polynomial and sweep p from 1 (rigid) to 8
# (flexible), recording training and cross-validated RMSE at each degree,
# using the same 10 folds throughout.
degrees <- 1:8
poly_form <- function(p) {
  other <- setdiff(predictors, "Income2")
  as.formula(paste("TrustCent ~", paste(other, collapse = " + "),
                    "+ poly(Income2,", p, ")"))
}
poly_cv_rmse <- function(p) {
  err <- numeric(k_folds)
  for (f in 1:k_folds) {
    tri <- folds != f; tei <- folds == f
    fit <- lm(poly_form(p), d[tri, ])
    err[f] <- rmse(d$TrustCent[tei], predict(fit, d[tei, ]))
  }
  mean(err)
}
vc <- data.frame(degree = degrees,
                  Train = sapply(degrees, function(p) {
                    rmse(d$TrustCent, predict(lm(poly_form(p), d)))
                  }),
                  CV = sapply(degrees, poly_cv_rmse))
best_deg <- vc$degree[which.min(vc$CV)]
ggplot() +
  geom_line(data = vc, aes(degree, Train, colour = "Training")) +
  geom_line(data = vc, aes(degree, CV, colour = "Cross-validated")) +
  geom_vline(xintercept = best_deg, linetype = "dashed", colour = "grey40") +
  scale_x_continuous(breaks = degrees) +
  labs(x = "Polynomial degree for income", y = "RMSE", colour = NULL,
       title = sprintf("Bias-variance: CV RMSE minimized at degree %d", best_deg)) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
# Training RMSE falls monotonically with degree, since more flexibility
# always fits the training rows at least as well; CV RMSE instead traces a
# U-shape and is minimized at the degree marked above.

# The RMSE curve above says which degree predicts best. To see what each
# degree's fitted relationship looks like, we plot predicted trust across
# the range of income at degree 1 and at the CV-chosen degree, holding the
# other five predictors at their sample means.
income_grid <- seq(min(d$Income2), max(d$Income2), length.out = 100)
ref_others  <- lapply(d[setdiff(predictors, "Income2")], mean)
income_curves <- do.call(rbind, lapply(c(1, best_deg), function(p) {
  fit <- lm(poly_form(p), d)
  newdat <- cbind(Income2 = income_grid, as.data.frame(ref_others))
  data.frame(Income2 = income_grid, fit = predict(fit, newdat),
             degree = sprintf("Degree %d", p))
}))
ggplot() +
  geom_point(data = d, aes(Income2, TrustCent), alpha = 0.08) +
  geom_line(data = income_curves, aes(Income2, fit, colour = degree, linetype = degree),
            linewidth = 0.9) +
  labs(x = "Income2", y = "Predicted trust in central government",
       colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
# The two fitted lines sit close together across most of the income
# range; the CV-chosen degree bends away from the straight degree-1 line
# only in the tails, where it dips below the linear fit at the highest
# incomes. That near-overlap matches the RMSE table above, where the
# polynomial only edges past the linear OLS row: income's relationship
# with trust is close to linear over the range most respondents occupy.

# ---- Metrics vs. a naive baseline ----
base_pred <- numeric(n); poly_pred <- numeric(n)
for (k in 1:k_folds) {
  tri <- folds != k; tei <- folds == k
  base_pred[tei] <- mean(d$TrustCent[tri])
  poly_pred[tei] <- predict(lm(poly_form(best_deg), d[tri, ]), d[tei, ])
}
data.frame(
  Model = c("Naive baseline (mean)", "OLS (reproduced spec)",
            sprintf("Poly OLS (income degree %d)", best_deg)),
  RMSE = round(c(rmse(d$TrustCent, base_pred), cv_rmse_ols,
                 rmse(d$TrustCent, poly_pred)), 3),
  R2   = round(c(r2(d$TrustCent, base_pred), r2(d$TrustCent, cv_ols_pred),
                 r2(d$TrustCent, poly_pred)), 3))
# The baseline's R^2 is 0 by construction. OLS and the CV-best polynomial
# both beat it, by the R^2 margins printed above, and the polynomial's row
# barely moves past the plain OLS row: six mostly-categorical predictors
# carry a largely linear signal. That low ceiling on nonlinearity is also
# why the paper's OLS inference is trustworthy: there is little room to
# overfit.

# ---- Hyperparameters: grid and random search ----
# A parameter (the OLS coefficients) is learned by fitting; a
# hyperparameter (the polynomial degree, and which predictor receives it)
# is set before fitting and chosen by cross-validated search. We tune both
# the degree and the target predictor, over Income2 (up to degree 8) and
# Education (only 3 levels, so up to degree 2).
poly_form_var <- function(p, var) {
  other <- setdiff(predictors, var)
  as.formula(paste("TrustCent ~", paste(other, collapse = " + "),
                    "+ poly(", var, ",", p, ")"))
}
cv_poly_cfg <- function(p, var) {
  err <- numeric(k_folds)
  for (f in 1:k_folds) {
    tri <- folds != f; tei <- folds == f
    fit <- lm(poly_form_var(p, var), d[tri, ])
    err[f] <- rmse(d$TrustCent[tei], predict(fit, d[tei, ]))
  }
  mean(err)
}
max_deg <- function(var) length(unique(d[[var]])) - 1
grid_var <- c("Income2", "Education")
grid <- do.call(rbind, lapply(grid_var, function(v) {
  data.frame(degree = 1:min(8, max_deg(v)), var = v)
}))
grid$cv_rmse <- mapply(cv_poly_cfg, grid$degree, grid$var)
grid_best <- grid[which.min(grid$cv_rmse), ]
cat(sprintf("Grid search (%d configurations). Best: %s, degree %d, CV RMSE %.3f\n",
            nrow(grid), grid_best$var, grid_best$degree, grid_best$cv_rmse))

set.seed(7)
n_rand <- 15
rand <- data.frame(var = sample(grid_var, n_rand, replace = TRUE))
rand$degree <- vapply(rand$var, function(v) sample(1:min(8, max_deg(v)), 1), integer(1))
rand$cv_rmse <- mapply(cv_poly_cfg, rand$degree, rand$var)
rand_best <- rand[which.min(rand$cv_rmse), ]
cat(sprintf("Random search (%d configurations). Best: %s, degree %d, CV RMSE %.3f\n",
            n_rand, rand_best$var, rand_best$degree, rand_best$cv_rmse))
# Grid search checks every combination on a fixed lattice; random search
# samples configurations and often finds a comparable optimum with fewer
# evaluations. Compare the two "Best" lines above: both land on
# essentially the same shallow optimum, confirming there is no exotic
# degree that unlocks hidden predictive power here.

# ---- Takeaway ----
# The paper's OLS model also holds up as a predictor: after honest
# cross-validation it ties the CV-best polynomial model and beats the
# mean baseline by the R^2 margin printed above. The gap between
# in-sample and CV error, also printed above, stays close to zero because
# a six-variable, near-linear model has little room to overfit. That same
# property is why the paper's explanatory inference holds up.

# ---- Independent exercises (each about 10 minutes) ----

# 1. How much work does one control do? Refit form_cent without Education
#    (reuse the 10-fold loop above with an edited formula) and compare its
#    out-of-fold RMSE with cv_rmse_ols.

# 2. The main variable alone. Add a TrustCent ~ T model to the same
#    comparison. How much of the six-variable model's edge over the
#    baseline does the Tiananmen-cohort indicator deliver by itself?

# 3. CV design. Set k_folds <- 5, redraw folds, and recompute cv_rmse_ols.
#    How much does the estimate move?
