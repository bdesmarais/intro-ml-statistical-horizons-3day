# Reproduce-then-extend: personal networks, state financial backing, and FDI
# (Kim, 2023)
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 2: splines and GAMs

library(haven)
library(ggplot2)
library(splines)
library(mgcv)
library(sandwich)
library(lmtest)

options(width = 80)

# ---- Study and source ----
# Seungjun Kim, "Personal Networks, State Financial Backing and Foreign
# Direct Investment," Comparative Political Studies 56(7), 2023. Harvard
# Dataverse DOI 10.7910/DVN/GFNDOS. Cross-section of South Korean listed
# firms; the posted replication script estimates Table 1 with lm() OLS.
# Table 1, model 4 regresses outbound FDI amount (logged) on board ties to
# state-owned banks, firm size, debt ratio, profitability, chaebol status,
# and industry (SIC) fixed effects, N = 703 after listwise deletion. The
# claim: board ties to state banks bring financial backing that raises FDI.
#
# We reproduce model 4 exactly, then test whether firm size's straight-line
# OLS term is adequate or whether the relationship is genuinely curved.

tmp_dta <- tempfile(fileext = ".dta")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/kim_fdi_networks/data/kim_fdi_data.dta",
  tmp_dta, mode = "wb", quiet = TRUE)
d <- read_dta(tmp_dta)
# Local alternative when working offline from the zip:
# d <- read_dta("data/kim_fdi_data.dta")

names(d)[names(d) == "lpostamountuntil2016"] <- "FDIProjects_Amount"
names(d)[names(d) == "fincondum"]            <- "Board_Ties_to_State_Banks"
names(d)[names(d) == "wsmarketcap11"]        <- "Firm_Size"
names(d)[names(d) == "debtratio2011"]        <- "Debt_Ratio"
names(d)[names(d) == "roe2011"]              <- "Profitability"
names(d)[names(d) == "chaebol"]              <- "Chaebol"
# The posted .dta stores firm size on a 1/10 scale; restore the published
# millions-of-USD scale so the reproduced slope matches Table 1 (checked
# against the paper's own summary statistics, mean 1.361 vs. 0.136).
d$Firm_Size <- d$Firm_Size * 10

vars <- c("FDIProjects_Amount", "Board_Ties_to_State_Banks", "Firm_Size",
          "Debt_Ratio", "Profitability", "Chaebol", "sic_category")
md <- d[, vars]
md$sic_category <- factor(md$sic_category)
md <- md[complete.cases(md), ]
cat(sprintf("Raw: %d firms. Modeling frame: %d firms (listwise deletion dropped %d).\n",
            nrow(d), nrow(md), nrow(d) - nrow(md)))

# The outcome is heavily zero-inflated: most firms never invested abroad.
cat(sprintf("Share of firms with FDIProjects_Amount exactly zero: %.0f%%\n",
            100 * mean(md$FDIProjects_Amount == 0)))

# Firm size is the one strongly associated continuous predictor, and the
# scatter curves instead of rising in a straight line.
ggplot(md, aes(Firm_Size, FDIProjects_Amount)) +
  geom_point(colour = "grey60", size = 0.6, alpha = 0.5) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "grey10") +
  coord_cartesian(xlim = quantile(md$Firm_Size, c(.01, .99))) +
  labs(x = "Firm size (market cap, published scale)", y = "FDI amount (logged)") +
  theme_minimal(base_size = 11)

# ---- Reproduction of the published regression (Table 1, model 4) ----
m4 <- lm(FDIProjects_Amount ~ Board_Ties_to_State_Banks + Firm_Size + Debt_Ratio +
           Profitability + Chaebol + factor(sic_category), data = md)
pub <- c(Board_Ties_to_State_Banks = 0.548, Firm_Size = 0.136,
         Debt_Ratio = 0.542, Profitability = 0.002, Chaebol = 1.023)
reproduced <- round(coef(m4)[names(pub)], 3)
data.frame(Term = names(pub), Published = pub, Reproduced = as.numeric(reproduced))
stopifnot(max(abs(reproduced - pub)) < 0.0015)
cat(sprintf("N = %d, R^2 = %.3f\n", length(m4$residuals), summary(m4)$r.squared))
# Every coefficient matches the published table.

# ---- Residual diagnostics ----
par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
plot(m4, which = 1:4)
par(mfrow = c(1, 1))
# Residuals-vs-fitted is not flat and fans out, the QQ plot's upper tail
# departs from the reference line, and scale-location trends upward: the
# zero-inflated outcome drives both nonlinearity and heteroscedasticity.

ck <- cooks.distance(m4)
cat(sprintf("Largest Cook's distance: %.1f (row %d), vs. the 4/n rule-of-thumb cutoff %.4f\n",
            max(ck), which.max(ck), 4 / length(ck)))
# One firm (row printed above) has a Cook's distance far beyond any
# rule-of-thumb cutoff, a single point exerting outsized influence.

cl  <- coeftest(m4)
hc1 <- coeftest(m4, vcov. = vcovHC(m4, type = "HC1"))
hc3 <- coeftest(m4, vcov. = vcovHC(m4, type = "HC3"))
keep <- c("Board_Ties_to_State_Banks", "Firm_Size")
data.frame(Term = keep, Estimate = round(cl[keep, "Estimate"], 3),
           Classical_p = round(cl[keep, "Pr(>|t|)"], 3),
           HC1_p = round(hc1[keep, "Pr(>|t|)"], 3),
           HC3_p = round(hc3[keep, "Pr(>|t|)"], 3))
# Classical SEs call both terms significant. HC1 (White's estimator)
# still calls firm size significant but puts board ties at only
# borderline significance. HC3 weights the single high-leverage firm
# above heavily (its leverage is close to 1) and erases significance for
# both terms. A conclusion that one high-leverage row can flip is not a
# stable inference, which is why we next turn to a model that does not
# rely on a single linear slope for firm size.

# ---- Flexible mean functions in firm size ----
# We hold the other model-4 controls linear and vary only how firm size
# enters: the model-4 linear term, a cubic polynomial, a natural spline
# (5 df), and a GAM with a penalized smooth (smoothness chosen by REML).
ctrl <- "+ Board_Ties_to_State_Banks + Debt_Ratio + Profitability + Chaebol + factor(sic_category)"
f_lin  <- as.formula(paste("FDIProjects_Amount ~ Firm_Size", ctrl))
f_poly <- as.formula(paste("FDIProjects_Amount ~ poly(Firm_Size, 3)", ctrl))
f_ns   <- as.formula(paste("FDIProjects_Amount ~ ns(Firm_Size, df = 5)", ctrl))
fit_lin  <- lm(f_lin,  data = md)
fit_poly <- lm(f_poly, data = md)
fit_ns   <- lm(f_ns,   data = md)
fit_gam  <- gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
                  Debt_Ratio + Profitability + Chaebol + factor(sic_category),
                data = md, method = "REML")

# A nested-F test asks whether the cubic's extra curvature buys
# significant in-sample fit over the linear term.
av <- anova(fit_lin, fit_poly)
cat(sprintf("Linear vs. cubic polynomial: F = %.2f, p = %s\n",
            av$F[2], format.pval(av$`Pr(>F)`[2], digits = 3)))

edf <- summary(fit_gam)$s.table["s(Firm_Size)", "edf"]
pval_gam <- summary(fit_gam)$s.table["s(Firm_Size)", "p-value"]
cat(sprintf("GAM smooth of firm size: edf = %.2f (a line would be 1), p = %s\n",
            edf, format.pval(pval_gam, digits = 2)))
plot(fit_gam, select = 1, shade = TRUE, seWithMean = TRUE,
     xlab = "Firm size", ylab = "s(Firm size)",
     main = sprintf("GAM smooth of firm size (edf = %.2f)", edf))
# Both checks agree: the cubic beats the line, and the GAM's effective df
# sits well above 1 with a small p-value. The FDI-size relationship
# genuinely curves, and a straight-line OLS term understates that curve.

# Fitted curves over a grid of firm size, other predictors at
# representative values (median for continuous, modal SIC, no ties,
# non-chaebol).
grid <- data.frame(
  Firm_Size = seq(quantile(md$Firm_Size, .01), quantile(md$Firm_Size, .99), length.out = 200),
  Board_Ties_to_State_Banks = 0, Debt_Ratio = median(md$Debt_Ratio),
  Profitability = median(md$Profitability), Chaebol = 0,
  sic_category = factor(names(sort(table(md$sic_category), decreasing = TRUE))[1],
                         levels = levels(md$sic_category)))
grid$Linear <- predict(fit_lin, newdata = grid)
grid$Cubic  <- predict(fit_poly, newdata = grid)
grid$Spline <- predict(fit_ns, newdata = grid)
grid$GAM    <- predict(fit_gam, newdata = grid)
long <- do.call(rbind, lapply(c("Linear", "Cubic", "Spline", "GAM"), function(m) {
  data.frame(Firm_Size = grid$Firm_Size, yhat = grid[[m]], Model = m)
}))
ggplot() +
  geom_point(data = md, aes(Firm_Size, FDIProjects_Amount), colour = "grey70",
             size = 0.6, alpha = 0.5) +
  geom_line(data = long, aes(Firm_Size, yhat, colour = Model, linetype = Model), linewidth = 0.9) +
  labs(x = "Firm size", y = "Predicted FDI amount (logged)", colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")

# ---- Out-of-sample comparison ----
# Every tuning decision (the spline df, the ranking of mean functions)
# happens by 10-fold CV on the training set only; the test set is scored
# once at the end.
rmse <- function(a, b) sqrt(mean((a - b)^2))
r2   <- function(a, b) 1 - sum((a - b)^2) / sum((a - mean(a))^2)
set.seed(2024)
tr_i <- sample(nrow(md), floor(0.70 * nrow(md)))
mtr <- md[tr_i, ]; mte <- md[-tr_i, ]
k_folds <- 10
folds <- sample(rep(1:k_folds, length.out = nrow(mtr)))

df_grid <- 3:8
cv_df <- sapply(df_grid, function(dof) {
  f_ <- as.formula(paste0("FDIProjects_Amount ~ ns(Firm_Size, df = ", dof, ")", ctrl))
  mean(sapply(1:k_folds, function(k) {
    fit <- lm(f_, data = mtr[folds != k, ])
    rmse(mtr$FDIProjects_Amount[folds == k], predict(fit, mtr[folds == k, ]))
  }))
})
best_df_ns <- df_grid[which.min(cv_df)]
f_ns_cv <- as.formula(paste0("FDIProjects_Amount ~ ns(Firm_Size, df = ", best_df_ns, ")", ctrl))
cat(sprintf("CV-chosen natural-spline df for firm size: %d\n", best_df_ns))

models <- c("Linear", "Polynomial", "NatSpline", "GAM")
cv_preds <- matrix(NA, nrow(mtr), length(models), dimnames = list(NULL, models))
for (k in 1:k_folds) {
  trn <- folds != k; tst <- folds == k
  dtr <- mtr[trn, ]; dte <- mtr[tst, ]
  cv_preds[tst, "Linear"]     <- predict(lm(f_lin, data = dtr), newdata = dte)
  cv_preds[tst, "Polynomial"] <- predict(lm(f_poly, data = dtr), newdata = dte)
  cv_preds[tst, "NatSpline"]  <- predict(lm(f_ns_cv, data = dtr), newdata = dte)
  gtr <- gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
               Debt_Ratio + Profitability + Chaebol + factor(sic_category),
             data = dtr, method = "REML")
  cv_preds[tst, "GAM"] <- predict(gtr, newdata = dte)
}
data.frame(Model = models,
           Train_CV_RMSE = round(apply(cv_preds, 2, rmse, a = mtr$FDIProjects_Amount), 3))

fit_te <- list(
  Linear = lm(f_lin, data = mtr), Polynomial = lm(f_poly, data = mtr),
  NatSpline = lm(f_ns_cv, data = mtr),
  GAM = gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
              Debt_Ratio + Profitability + Chaebol + factor(sic_category),
            data = mtr, method = "REML"))
test_pred <- sapply(fit_te, function(m) as.numeric(predict(m, newdata = mte)))
baseline_rmse <- rmse(mte$FDIProjects_Amount, rep(mean(mtr$FDIProjects_Amount), nrow(mte)))
data.frame(Model = models,
           Test_RMSE = round(apply(test_pred, 2, rmse, b = mte$FDIProjects_Amount), 3),
           Test_R2 = round(apply(test_pred, 2, r2, b = mte$FDIProjects_Amount), 3))
cat(sprintf("Mean-only baseline test RMSE: %.3f\n", baseline_rmse))
# The linear term posts a negative test R^2: it predicts test firms worse
# than just guessing the training mean, because it extrapolates its
# straight-line slope out to the largest firms in the test set. The
# natural spline and the GAM both clear the mean baseline comfortably.
# This test shows the linear functional form itself is the wrong tool
# here, beyond what its in-sample significance test could reveal.

# ---- Takeaway ----
# The published OLS reproduces exactly, but two things change once we
# look past the published coefficients. Heteroscedasticity-robust SEs
# make the board-ties effect, the paper's main result, at best borderline
# and at worst (HC3) indistinguishable from zero, so that part of the
# story is fragile. Firm size's effect departs from a straight line: the
# nested-F test, the GAM's effective degrees of freedom, and the
# out-of-sample comparison all agree that a spline or GAM describes the
# firm-size/FDI relationship better than the paper's linear term, and
# that advantage does not depend on any one coefficient's significance.

# ---- Independent exercises (each about 10 minutes) ----

# 1. A second smooth. Refit fit_gam replacing Debt_Ratio with
#    s(Debt_Ratio), keeping method = "REML". What is the new smooth's
#    effective df, and is it distinguishable from a straight line?

# 2. The influential firm. Refit m4 without its most influential row
#    (md[-which.max(cooks.distance(m4)), ]) and recompute the HC1 and HC3
#    tests above. Does board ties become more or less significant?
