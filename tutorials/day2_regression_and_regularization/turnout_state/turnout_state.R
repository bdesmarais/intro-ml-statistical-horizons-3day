# Reproduce-then-extend: legislative term limits and voter turnout
# (Kuhlmann & Lewis)
# Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regression extensions, regularization, and variable selection
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

library(ggplot2)    # EDA and results plots
library(dplyr)      # EDA wrangling
library(tidyr)      # reshaping for plots
library(e1071)      # skewness / kurtosis
library(knitr)      # summary tables
library(gridExtra)  # combine ggplot panels
library(glmnet)     # ridge / lasso / elastic net
library(abess)      # best-subset selection

options(width = 80)
theme_set(theme_minimal(base_size = 9))

# ---- Background ----
# Published study: Kuhlmann, R. & Lewis, D. C. (2017), "Legislative Term
# Limits and Voter Turnout," State Politics & Policy Quarterly 17(4):372-392
# (data: UNC Dataverse doi:10.15139/S3/POGNLC). The original analysis is an
# OLS regression of state lower-chamber turnout on institutional predictors
# (Table 2, Column 1). We reproduce that model, then extend it with
# regularization and variable selection: ridge, lasso, elastic net (glmnet),
# and best-subset selection (abess), on the same outcome and the same 13
# predictors.
#
# Kuhlmann and Lewis ask whether legislative term limits shape voter turnout
# in state legislative elections. Term limits reshape the electoral
# environment: they force open-seat contests and change candidate experience
# and the information available to voters, so the theoretical effect on
# participation is ambiguous. They use OLS to estimate the association
# between the strength of a state's term limits and its lower-chamber
# turnout, holding constant the major institutional and demographic
# determinants of turnout listed in the codebook below. In the reproduced
# Table 2 model the term-limitedness coefficient is positive and
# statistically significant: more term-limited legislatures see modestly
# higher turnout, though the largest effects come from presidential-election
# timing and ease of registration.

# ---- Data and codebook ----
# Unit of analysis: a U.S. state lower-chamber legislative election (a
# state-year); n = 486.
#
# Variable        Definition
# turnout         lower-chamber election turnout rate, % of the voting-age
#                 population (the outcome)
# tlness          term-limitedness: strength/bindingness of legislative
#                 term limits
# lcr2            log legislator-to-citizen ratio (per 100,000 residents)
# mmds            share of legislative seats elected from multimember
#                 districts
# regdifficulty   voter-registration closing date (days before the election)
# straight        1 if the state offers straight-party-ticket voting
# iuse2           log number of ballot initiatives on the ballot
# squire          Squire index of legislative professionalism
# ranney          Ranney index of interparty electoral competition
# income2         per-capita income (thousands of dollars)
# diversity3      Herfindahl index of racial/ethnic diversity
# preselec        1 in presidential-election years
# redistrict      1 if districts were newly redrawn (post-redistricting)
# year            election year

# ---- Descriptive analysis ----
# Before modeling, we profile the data: the sample, the outcome, the
# predictors one at a time, missingness, each predictor's bivariate link to
# turnout, and the collinearity structure. This exploratory analysis
# motivates the modeling choices that follow.

d <- read.delim("https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/turnout_state/data/turnout_state.tab")
# Local alternative when working offline from the zip:
# d <- read.delim("data/turnout_state.tab")

mvars <- c("turnout", "tlness", "lcr2", "mmds", "regdifficulty", "straight", "iuse2",
           "squire", "ranney", "income2", "diversity3", "preselec", "redistrict", "year")
d <- as.data.frame(na.omit(d[, mvars]))
preds <- setdiff(mvars, "turnout")

binvars <- c("straight", "preselec", "redistrict")   # 0/1 indicators
numpred  <- setdiff(preds, binvars)                  # continuous predictors

# Run this and read off the number of state-years, the total variable count,
# and the split between continuous predictors and binary indicators.
cat(sprintf("Modeling frame: %d state-years, %d variables total (%d continuous predictors, %d binary indicators)\n",
            nrow(d), length(mvars), length(numpred), length(binvars)))

# ---- Dataset and provenance ----
# The unit of analysis is a U.S. state lower-chamber legislative election (a
# state-year). After restricting to the modeling variables and dropping
# incomplete rows, the output above reports the number of state-years
# retained and the variable composition: one continuous outcome (turnout),
# a set of continuous predictors, and a set of binary indicators. The data
# are Kuhlmann and Lewis's replication file (UNC Dataverse
# doi:10.15139/S3/POGNLC), which assembles state turnout with institutional
# and demographic covariates across recent election cycles.

# Print the variable dictionary below: role, type, and coding for each
# variable in the modeling frame.
dict <- data.frame(
  variable = mvars,
  role = c("outcome", rep("predictor", length(preds))),
  type = c("continuous", "continuous", "continuous", "continuous", "continuous",
           "binary", "continuous", "continuous", "continuous", "continuous",
           "continuous", "binary", "binary", "continuous"),
  description = c(
    "lower-chamber turnout, % of voting-age population",
    "term-limitedness (strength/bindingness of limits)",
    "log legislator-to-citizen ratio (per 100k)",
    "share of seats from multimember districts",
    "registration closing date (days before election)",
    "1 = straight-party-ticket voting offered",
    "log number of ballot initiatives",
    "Squire index of legislative professionalism",
    "Ranney index of interparty competition",
    "per-capita income ($1000s)",
    "Herfindahl index of racial/ethnic diversity",
    "1 = presidential-election year",
    "1 = newly redrawn (post-redistricting)",
    "election year"))
kable(dict, caption = "Variable dictionary: role, type, and coding.")

# ---- The outcome in depth ----

# Summary statistics for the outcome. Read off the mean, spread, and the
# skew/kurt columns below.
y <- d$turnout
ostat <- data.frame(
  n = length(y), mean = mean(y), sd = sd(y), min = min(y),
  Q1 = quantile(y, .25), median = median(y), Q3 = quantile(y, .75),
  max = max(y), IQR = IQR(y), skew = skewness(y), kurt = kurtosis(y))
kable(round(ostat, 2), row.names = FALSE,
      caption = "Turnout (%): summary statistics.")

# Histogram of turnout with a density overlay and the mean marked by a
# dashed line. Look for symmetry, no floor/ceiling pile-up, and no extreme
# outliers.
ggplot(d, aes(turnout)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30,
                 fill = "#a6cee3", colour = "white") +
  geom_density(colour = "#1f78b4", linewidth = 0.8) +
  geom_vline(xintercept = mean(y), linetype = 2, colour = "#e31a1c") +
  labs(x = "turnout (% of voting-age population)", y = "density")

# Turnout is close to symmetric and mildly platykurtic, meaning thinner
# tails than a normal distribution: check the skew and kurt columns in the
# table above. The min and max columns show the full range, with no floor
# or ceiling pile-up and no extreme outliers. Because the distribution is
# already well-behaved, we do not need to transform the outcome: OLS on
# turnout in its natural units is appropriate.

# ---- Univariate predictor distributions ----

# Summary statistics for each continuous predictor. Watch the skew column
# for squire and mmds; they should show the most right skew.
ptab <- t(sapply(d[numpred], function(x) c(
  n = sum(!is.na(x)), n_miss = sum(is.na(x)), mean = mean(x), sd = sd(x),
  min = min(x), Q1 = quantile(x, .25), median = median(x),
  Q3 = quantile(x, .75), max = max(x), skew = skewness(x))))
colnames(ptab) <- c("n", "n_miss", "mean", "sd", "min", "Q1",
                    "median", "Q3", "max", "skew")
kable(round(ptab, 2),
      caption = "Continuous predictors: summary statistics.")

# Faceted histograms of the continuous predictors (free x-axis per panel).
d %>% select(all_of(numpred)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "val") %>%
  ggplot(aes(val)) +
  geom_histogram(bins = 22, fill = "#b2df8a", colour = "white") +
  facet_wrap(~ var, scales = "free", ncol = 4) +
  labs(x = NULL, y = "count")

# Most predictors are reasonably well-behaved. squire (professionalism) and
# mmds (multimember-district share) show the most right skew in the panels
# above, reflecting a few highly professional legislatures and states that
# lean heavily on multimember districts. The three binary indicators split
# as shown in the table below.

# Frequencies and share coded 1 for the three binary predictors.
btab <- do.call(rbind, lapply(binvars, function(v) {
  t <- table(d[[v]])
  data.frame(variable = v, n_0 = t["0"], n_1 = t["1"],
             pct_1 = round(100 * mean(d[[v]]), 1))
}))
kable(btab, row.names = FALSE,
      caption = "Binary predictors: frequencies and share coded 1.")

# Class balance of the three binary predictors, plotted as counts by value.
d %>% select(all_of(binvars)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "val") %>%
  count(var, val) %>%
  ggplot(aes(factor(val), n)) +
  geom_col(fill = "#fb9a99") +
  facet_wrap(~ var) +
  labs(x = "value (0/1)", y = "count")

# ---- Missing-data analysis ----

# Missing values per variable in the modeling frame.
miss <- data.frame(
  variable = mvars,
  n_missing = colSums(is.na(d[mvars])),
  pct_missing = round(100 * colMeans(is.na(d[mvars])), 2))
kable(miss, row.names = FALSE,
      caption = "Missing values per variable in the modeling frame.")

# We build the modeling frame with na.omit() on the selected columns, so
# every state-year retained in d (see the row count printed earlier) is a
# complete case: the table above should show 0% missing for every variable.
# Any incompleteness in the raw file was deleted before this analysis began,
# so the reproduction fits on a fully observed sample and needs no
# imputation. Because the deletion happens up front, any bias in this design
# would come from which state-years were dropped from the raw file, a
# question the table above cannot answer.

# ---- Bivariate relationships with the outcome ----
# For continuous predictors we correlate each with turnout; for the binary
# indicators we compare group means with a two-sample t-test.

# Pearson correlation of each continuous predictor with turnout, sorted by
# |r|.
mnum <- data.frame(
  predictor = numpred,
  r_with_turnout = sapply(d[numpred], function(x) cor(x, d$turnout)))
mnum <- mnum[order(-abs(mnum$r_with_turnout)), ]
kable(mnum, row.names = FALSE, digits = 2,
      caption = "Continuous predictors: Pearson r with turnout.")

# Turnout means by group for each binary predictor, with a two-sample
# t-test p-value.
mbin <- do.call(rbind, lapply(binvars, function(v) {
  g <- split(d$turnout, d[[v]])
  tt <- t.test(g[["1"]], g[["0"]])
  data.frame(predictor = v, mean_1 = mean(g[["1"]]), mean_0 = mean(g[["0"]]),
             diff = mean(g[["1"]]) - mean(g[["0"]]), p_value = tt$p.value)
}))
kable(mbin, row.names = FALSE, digits = 3,
      caption = "Binary predictors: turnout means by group (diff = 1 minus 0).")

# Turnout against the two strongest continuous predictors with linear-fit
# lines, and turnout by presidential-year timing.
p1 <- ggplot(d, aes(regdifficulty, turnout)) +
  geom_point(alpha = 0.35, colour = "#1f78b4") +
  geom_smooth(method = "lm", se = FALSE, colour = "#e31a1c") +
  labs(x = "registration closing (days)", y = "turnout")
p2 <- ggplot(d, aes(squire, turnout)) +
  geom_point(alpha = 0.35, colour = "#1f78b4") +
  geom_smooth(method = "lm", se = FALSE, colour = "#e31a1c") +
  labs(x = "professionalism (Squire)", y = NULL)
p3 <- ggplot(d, aes(factor(preselec), turnout)) +
  geom_boxplot(fill = "#a6cee3") +
  labs(x = "presidential year (0/1)", y = NULL)
grid.arrange(p1, p2, p3, nrow = 1)

# The dominant marginal signal in the plots and tables above is election
# timing: presidential-year contests run far higher (see the preselec
# group difference in the table above), and easier registration (a smaller
# regdifficulty) tracks higher turnout. Professionalism (squire) and
# competition (ranney) are both positively associated with turnout,
# consistent with the paper's account. Term-limitedness (tlness) shows only
# a modest marginal correlation in the table above; its role emerges once
# we hold the institutional controls constant in the regression below.

# ---- Multivariate structure and collinearity ----

# Correlation heatmap among the continuous predictors; look for any pair
# above |r| = 0.7.
cm <- cor(d[numpred])
cmdf <- as.data.frame(as.table(cm))
names(cmdf) <- c("v1", "v2", "r")
ggplot(cmdf, aes(v1, v2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(r, 2)), size = 2.4) +
  scale_fill_gradient2(low = "#e31a1c", mid = "white", high = "#1f78b4",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Variance inflation factors (VIF) for every predictor in a model regressing
# turnout on all 13 predictors.
ols0 <- lm(turnout ~ ., data = d)
X <- model.matrix(ols0)[, -1]
vif <- sapply(colnames(X), function(v) {
  r2 <- summary(lm(X[, v] ~ X[, setdiff(colnames(X), v)]))$r.squared
  1 / (1 - r2)
})
vtab <- data.frame(predictor = names(vif), VIF = as.numeric(vif))
vtab <- vtab[order(-vtab$VIF), ]
kable(vtab, row.names = FALSE, digits = 2,
      caption = "Variance inflation factors from the reproduction model.")

# Print the income2/year correlation and the two largest VIFs referenced
# below.
cat(sprintf("Correlation between income2 and year: %.2f\n", cor(d$income2, d$year)))
cat(sprintf("Largest two VIFs: %.1f and %.1f\n", max(vif), sort(vif, decreasing = TRUE)[2]))

# One correlation pair exceeds the common |r| > 0.7 flag: income2 and year,
# printed above, because per-capita income rises secularly over the sample
# window. These two predictors also carry the largest VIFs, printed above.
# All other VIFs sit below 2.5. This collinearity is mild and confined to
# the income/time pair, so the OLS coefficients on the substantive
# institutional predictors remain interpretable; the pair is worth flagging
# mainly because it can inflate the standard errors on income2 and year
# specifically. This motivates the regularized comparisons later in this
# script, where correlated predictors are handled by shrinkage.

# ---- Reproduce the published regression ----
# We fit the exact Table 2, Column 1 specification from the published
# paper.

# Fit the published OLS specification and print the full summary below.
ols <- lm(turnout ~ tlness + lcr2 + mmds + regdifficulty + straight + iuse2 + squire +
            ranney + income2 + diversity3 + preselec + redistrict + year, data = d)
summary(ols)

cat(sprintf("Reproduction: n = %d state-years, in-sample R^2 = %.3f\n",
            nrow(d), summary(ols)$r.squared))
cat(sprintf("preselec coefficient (points of turnout in presidential years): %.2f\n",
            coef(ols)["preselec"]))

# Confirmation against the published study. Fitting this specification
# recovers the published model: see the sample size and in-sample R^2
# printed above. Presidential-election years raise turnout substantially,
# printed above as the preselec coefficient; stricter registration
# deadlines lower turnout, since the regdifficulty coefficient is negative
# in the summary above; and professionalism (squire) and competition
# (ranney) enter positively. These signs and significance levels match the
# published table.

# ---- Regularization and variable selection ----
# The published OLS model above explains turnout with all 13 predictors
# entered simultaneously. This section asks a different question: which
# predictors do we actually need, and can shrinking their coefficients buy
# better out-of-sample prediction? OLS is unbiased but high-variance; with
# 13 correlated institutional predictors (recall the income2/year
# collinearity above), OLS can overfit sample noise. Regularization trades
# a little bias for a large drop in variance by penalizing coefficient
# size, and variable selection goes further and drops predictors entirely.
# We use the same continuous outcome (turnout) and the same 13 predictors,
# and we compare four regularized fits against the OLS baseline.

# ---- Motivation and standardization ----
# The penalized estimators minimize the residual sum of squares plus a
# penalty on the size of the coefficients. The penalty blends an L2
# (squared) part weighted by (1 - alpha) and an L1 (absolute value) part
# weighted by alpha, both scaled by an overall penalty strength, lambda.
#
# - Ridge (alpha = 0): an L2 penalty shrinks all coefficients toward zero
#   but keeps every predictor in the model. Ridge is a good choice when
#   predictors are correlated and we want to stabilize the fit instead of
#   eliminating variables.
# - Lasso (alpha = 1): an L1 penalty can shrink coefficients exactly to
#   zero, which performs variable selection.
# - Elastic net (0 < alpha < 1): blends the two penalties, giving selection
#   together with grouped shrinkage of correlated predictors.
#
# Because the penalty acts on the magnitude of each coefficient, the
# predictors must be on a common scale; otherwise a variable measured in
# small units (income2, in $1000s) would be penalized differently from one
# in large units. glmnet standardizes internally (standardize = TRUE is the
# default) and returns coefficients on the original scale. To interpret
# importance, we standardize the predictors by hand below so the
# coefficients are directly comparable.

y <- d$turnout
X <- as.matrix(d[, preds])              # 13 predictors, original units
Xs <- scale(X)                          # standardized copy (mean 0, sd 1) for importance

# ---- Ridge, lasso, and elastic net: coefficient paths ----
# Each estimator traces a coefficient path as the penalty lambda ranges
# from large (everything shrunk to zero) to small (approaching OLS).
# Reading right-to-left shows the order in which predictors enter.

# Coefficient paths (log-lambda on the x-axis) for ridge, lasso, and
# elastic net. Ridge shrinks all 13 predictors smoothly; lasso and elastic
# net zero predictors out as the penalty grows (right side of each panel).
fit_ridge <- glmnet(X, y, alpha = 0)
fit_lasso <- glmnet(X, y, alpha = 1)
fit_en    <- glmnet(X, y, alpha = 0.5)

par(mfrow = c(1, 3), mar = c(4, 4, 4.2, 1))
plot(fit_ridge, xvar = "lambda"); title("ridge (alpha=0)", line = 3)
plot(fit_lasso, xvar = "lambda"); title("lasso (alpha=1)", line = 3)
plot(fit_en,    xvar = "lambda"); title("elastic net (alpha=0.5)", line = 3)

# The ridge panel keeps all 13 paths alive, squeezing them toward zero
# together. The lasso panel collapses paths onto the zero line one by one
# as lambda rises; the top axis of each panel counts how many predictors
# survive at that point. Elastic net looks in between the two.

# ---- Cross-validation to choose lambda ----
# We pick lambda by k-fold cross-validation, which estimates out-of-sample
# error for each candidate penalty. Two conventional choices are
# lambda.min (minimizes CV error) and lambda.1se (the largest lambda whose
# CV error is within one standard error of the minimum, giving a simpler,
# more strongly regularized model).

# Cross-validation curves. Dotted verticals mark lambda.min (left) and
# lambda.1se (right) in each panel; the top axis counts nonzero predictors.
set.seed(2026)
cv_ridge <- cv.glmnet(X, y, alpha = 0)
cv_lasso <- cv.glmnet(X, y, alpha = 1)
cv_en    <- cv.glmnet(X, y, alpha = 0.5)

par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
plot(cv_ridge); title("ridge", line = 2.2)
plot(cv_lasso); title("lasso", line = 2.2)
plot(cv_en);    title("elastic net", line = 2.2)

# CV-selected lambda.min and lambda.1se for each method, with the number of
# nonzero predictors retained at lambda.1se.
lam <- data.frame(
  model      = c("ridge", "lasso", "elastic net"),
  lambda_min = c(cv_ridge$lambda.min, cv_lasso$lambda.min, cv_en$lambda.min),
  lambda_1se = c(cv_ridge$lambda.1se, cv_lasso$lambda.1se, cv_en$lambda.1se),
  nonzero_1se = c(
    cv_ridge$nzero[cv_ridge$index["1se", ]],
    cv_lasso$nzero[cv_lasso$index["1se", ]],
    cv_en$nzero[cv_en$index["1se", ]]))
kable(lam, digits = 3, row.names = FALSE,
      caption = "CV-selected penalties and model size at lambda.1se.")

# Ridge keeps all 13 predictors at either lambda. At lambda.1se, lasso and
# elastic net prune the model down to a compact set of institutional
# drivers, printed above in the nonzero_1se column: the strongly signaled
# predictors (election timing, registration, professionalism, competition)
# survive while the weak ones are zeroed out. lambda.min keeps more
# predictors than lambda.1se because it chases the CV-minimizing fit
# instead of a parsimonious one.

# ---- Interpreting shrinkage: coefficients side by side ----

# Side-by-side coefficients for OLS and each regularized fit, in the
# original units of each predictor. A zero means lasso or elastic net
# dropped that predictor.
get_coef <- function(cvfit, s) as.numeric(coef(cvfit, s = s))[-1]  # drop intercept
ctab <- data.frame(
  predictor  = preds,
  OLS        = coef(ols)[preds],
  ridge_1se  = get_coef(cv_ridge, "lambda.1se"),
  lasso_min  = get_coef(cv_lasso, "lambda.min"),
  lasso_1se  = get_coef(cv_lasso, "lambda.1se"),
  en_1se     = get_coef(cv_en,    "lambda.1se"))
kable(ctab, digits = 2, row.names = FALSE,
      caption = "OLS vs regularized coefficients (original units). Zeros show where lasso/EN dropped a predictor.")

# Two patterns stand out in the table above. First, ridge shrinks every
# coefficient toward zero but never all the way to zero: the large OLS
# effects (preselec, ranney, squire) are pulled in but retained. Second,
# lasso and elastic net set several coefficients to exactly zero, giving a
# sparser model; the predictors that survive are the same ones the
# descriptive section flagged as the strongest marginal signals.

# ---- Feature importance from standardized coefficients ----
# On the standardized scale, the absolute value of the coefficient is a
# direct importance measure: how many points of turnout move per one-SD
# change in a predictor, holding the rest fixed.

# Feature importance = |standardized coefficient| from a CV-tuned lasso at
# lambda.1se. Longer bars mean more predictive leverage per standard
# deviation.
cv_lasso_s <- cv.glmnet(Xs, y, alpha = 1)
imp <- data.frame(
  predictor = preds,
  abs_beta  = abs(as.numeric(coef(cv_lasso_s, s = "lambda.1se"))[-1]))
imp <- imp[imp$abs_beta > 0, ]
imp <- imp[order(imp$abs_beta), ]
imp$predictor <- factor(imp$predictor, levels = imp$predictor)

ggplot(imp, aes(abs_beta, predictor)) +
  geom_col(fill = "#1f78b4") +
  labs(x = "|standardized coefficient| (points of turnout per 1 SD)", y = NULL)

# Presidential-election timing (preselec) and registration difficulty
# dominate the plot above, with professionalism and competition close
# behind. This matches the paper's substantive story that when and how
# easily people can vote outweighs the finer institutional details.

# ---- Best-subset selection with abess ----
# Lasso selects by continuous shrinkage; best-subset selection instead
# searches directly for the best-fitting model of each size. The abess
# package makes this tractable with an adaptive best-subset algorithm and
# picks the support size using an information criterion.

# Fit abess, which searches support sizes directly and selects the best by
# its tuning criterion (GIC by default). Read off the selected support size
# and the kept predictors below.
ab <- abess(X, y)                       # searches support sizes; picks best by (default) GIC
ab_size  <- extract(ab)$support.size
ab_coef  <- coef(ab, support.size = ab_size)[-1, 1]   # drop intercept
ab_keep  <- names(ab_coef)[ab_coef != 0]
cat("abess selected support size:", ab_size, "\n")
cat("abess keeps:", paste(ab_keep, collapse = ", "), "\n")

# abess tuning criterion (GIC) by support size; the dashed vertical line
# marks the selected model.
gic <- data.frame(size = ab$support.size, gic = ab$tune.value)
ggplot(gic, aes(size, gic)) +
  geom_line(colour = "#1f78b4") + geom_point(colour = "#1f78b4") +
  geom_vline(xintercept = ab_size, linetype = 2, colour = "#e31a1c") +
  scale_x_continuous(breaks = gic$size) +
  labs(x = "support size (number of predictors)", y = "abess tuning criterion")

# Compare which predictors each selection method keeps. "keep" means the
# predictor survives; "." means it was dropped.
lasso_keep <- preds[get_coef(cv_lasso, "lambda.1se") != 0]
en_keep    <- preds[get_coef(cv_en,    "lambda.1se") != 0]
sel <- data.frame(
  predictor    = preds,
  lasso_1se    = ifelse(preds %in% lasso_keep, "keep", "."),
  elastic_net  = ifelse(preds %in% en_keep,    "keep", "."),
  abess        = ifelse(preds %in% ab_keep,    "keep", "."))
kable(sel, row.names = FALSE,
      caption = "Selected support: which predictors each method keeps ('keep') vs drops ('.').")

# abess selects a subset by direct best-subset search instead of shrinkage,
# so its support can differ from the lasso's. It tends to include the
# strongest institutional predictors while dropping the weakest, and
# because it does not shrink the retained coefficients it can keep a
# predictor that the more aggressive 1se-lasso had zeroed out. The table
# above shows where the two selection philosophies agree and disagree.

# ---- Hyperparameter tuning: lambda and alpha ----
# Elastic net has two tuning parameters: lambda (penalty strength) and
# alpha (the ridge/lasso mix). We grid-search alpha, running a full
# cross-validation over lambda at each value, and keep the (alpha, lambda)
# pair with the lowest cross-validated error.

# Grid-search alpha from 0 (ridge) to 1 (lasso) using a shared set of CV
# folds for a fair comparison; the red point marks the best (alpha, lambda)
# pair by CV error.
set.seed(2026)
alphas <- seq(0, 1, by = 0.1)
foldid <- sample(rep(seq_len(10), length.out = nrow(X)))   # common folds for a fair comparison
tune <- t(sapply(alphas, function(a) {
  cvf <- cv.glmnet(X, y, alpha = a, foldid = foldid)
  c(alpha = a, cvm = min(cvf$cvm), lambda = cvf$lambda.min)
}))
tune <- as.data.frame(tune)
best <- tune[which.min(tune$cvm), ]

ggplot(tune, aes(alpha, cvm)) +
  geom_line(colour = "#1f78b4") + geom_point(colour = "#1f78b4") +
  geom_point(data = best, colour = "#e31a1c", size = 3) +
  labs(x = expression(alpha ~ "(0 = ridge, 1 = lasso)"),
       y = "CV error (MSE) at lambda.min")
cat(sprintf("Best alpha = %.1f  (lambda = %.3f,  CV MSE = %.2f)\n",
            best$alpha, best$lambda, best$cvm))

# The tuning curve shows how predictive error changes as we move from pure
# ridge to pure lasso. The red point is the CV-optimal blend, printed
# above, and we carry it into the out-of-sample comparison below.

# ---- Out-of-sample comparison: OLS vs regularized ----
# The strongest test of these models is held-out prediction. We split
# 70/30, fit every method on the training set (choosing each method's
# lambda by cross-validation inside the training set only), and score RMSE
# and R^2 on the untouched test set.

# Split 70/30 into train/test, fit OLS, ridge, lasso, elastic net (at the
# alpha tuned above), and abess on the training set, and score each on the
# held-out test set. Read the RMSE and R^2 columns below to compare.
set.seed(2026)
train <- sample(nrow(d), floor(0.7 * nrow(d)))
test  <- setdiff(seq_len(nrow(d)), train)
Xtr <- X[train, ]; Xte <- X[test, ]
ytr <- y[train];   yte <- y[test]

score <- function(pred) {
  rmse <- sqrt(mean((yte - pred)^2))
  r2   <- 1 - sum((yte - pred)^2) / sum((yte - mean(ytr))^2)
  c(RMSE = rmse, R2 = r2)
}

# OLS baseline
ols_tr  <- lm(turnout ~ ., data = d[train, ])
p_ols   <- predict(ols_tr, d[test, ])

# glmnet family: CV lambda.min within the training set
best_alpha <- best$alpha
cvf <- function(a) cv.glmnet(Xtr, ytr, alpha = a)
cv_r <- cvf(0); cv_l <- cvf(1); cv_e <- cvf(best_alpha)
p_ridge <- as.numeric(predict(cv_r, Xte, s = "lambda.min"))
p_lasso <- as.numeric(predict(cv_l, Xte, s = "lambda.min"))
p_en    <- as.numeric(predict(cv_e, Xte, s = "lambda.min"))

# abess on the training set
ab_tr  <- abess(Xtr, ytr)
p_abess <- as.numeric(predict(ab_tr, newx = Xte,
                              support.size = extract(ab_tr)$support.size))

res <- rbind(OLS = score(p_ols), ridge = score(p_ridge),
             lasso = score(p_lasso),
             `elastic net` = score(p_en), abess = score(p_abess))
kable(round(res, 3),
      caption = "Held-out performance (test n = 30% of states): RMSE (points) and R^2.")

# Test-set RMSE by method, ordered lowest to highest. The dashed line marks
# the OLS baseline; bars near or below it show where regularization matched
# or beat OLS out of sample.
rdf <- data.frame(method = rownames(res), RMSE = res[, "RMSE"])
rdf$method <- factor(rdf$method, levels = rdf$method[order(rdf$RMSE)])
ggplot(rdf, aes(method, RMSE)) +
  geom_col(fill = "#1f78b4") +
  geom_hline(yintercept = res["OLS", "RMSE"], linetype = 2, colour = "#e31a1c") +
  labs(x = NULL, y = "held-out RMSE (turnout points)",
       caption = "Dashed line = OLS baseline")

# With only 13 predictors and n near 486 state-years, this is a
# low-dimensional, high-signal problem, so OLS is already hard to beat: the
# regularized models land within a fraction of a point of it in the table
# above. That is itself the lesson: regularization protects against
# variance without sacrificing much when OLS is already well-behaved, and
# it pays off far more when predictors are many relative to n or heavily
# collinear. Lasso, elastic net, and abess all deliver simpler, more
# communicable models at essentially the same predictive cost, which is
# often the whole point of running these selection methods in the first
# place.

# ---- Takeaway ----
# - Ridge stabilizes correlated predictors by shrinking without dropping;
#   lasso and elastic net add automatic variable selection; abess does
#   direct best-subset selection.
# - Tuning is by cross-validation over lambda (and alpha for elastic net);
#   lambda.1se buys a simpler model than lambda.min for a small CV-error
#   cost.
# - On this well-behaved, low-dimensional turnout problem the regularized
#   fits roughly match OLS out-of-sample while yielding a sparser, more
#   interpretable model, and the machinery pays off much more as
#   dimensionality and collinearity grow.

# ---- Independent exercises ----

# 1. The 1-SE rule. In the out-of-sample block above, re-score the lasso at
#    s = "lambda.1se" instead of "lambda.min". How much held-out RMSE do you
#    give up, and how many predictors does the simpler model drop?



# 2. Penalized vs. smooth. Fit a GAM on the training set with smooths on
#    three strong continuous predictors:
#    library(mgcv); g <- gam(turnout ~ s(regdifficulty) + s(squire) +
#    s(ranney) + tlness + lcr2 + mmds + straight + iuse2 + income2 +
#    diversity3 + preselec + redistrict + year, data = d[train, ])
#    Score it with score(as.numeric(predict(g, d[test, ]))). Does smooth
#    nonlinearity beat the linear regularized fits on held-out RMSE, and
#    what does that tell you about where this problem's remaining signal
#    lives?



# 3. The price of parsimony. Refit best-subset selection on the training
#    set forcing exactly four predictors with
#    ab4 <- abess(Xtr, ytr, support.size = 4). Use
#    coef(ab4, support.size = 4) to see which four survive, and
#    score(as.numeric(predict(ab4, newx = Xte, support.size = 4))) to score
#    it. How much held-out RMSE does the four-predictor model give up
#    relative to OLS?
