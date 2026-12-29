# Reproduce-then-extend: legislative term limits and voter turnout
# (Kuhlmann & Lewis)
# EXTRA (optional). Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regularization and variable selection
#
# A second regularization application, kept as an optional extra: with
# only 13 weakly collinear predictors and n = 486, regularization here
# barely prunes anything, in contrast to the core castelli_froio tutorial
# where lasso and best-subset cut 26 columns to a handful. This script
# also profiles the data before modeling and tests a more flexible
# functional form (polynomial terms, then a GAM) against the published
# model's linear specification, both useful for showing when added
# flexibility does and does not change the fit.

library(dplyr)
library(e1071)   # skewness / kurtosis
library(ggplot2)
library(glmnet)
library(abess)
library(mgcv)    # GAM

options(width = 80)
theme_set(theme_minimal(base_size = 11))

# ---- Background ----
# Published study: Kuhlmann, R. & Lewis, D. C. (2017), "Legislative Term
# Limits and Voter Turnout," State Politics & Policy Quarterly 17(4):372-392
# (data: UNC Dataverse doi:10.15139/S3/POGNLC), Table 2, Column 1: OLS of
# state lower-chamber turnout on 13 institutional and demographic
# predictors. Term limits reshape the electoral environment, so their
# effect on turnout is theoretically ambiguous; the published model finds
# a positive, significant term-limitedness effect, far smaller than the
# effects of presidential-election timing and registration ease.

# ---- Data and codebook ----
# Unit of analysis: a U.S. state lower-chamber legislative election (a
# state-year).
d <- read.delim("https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/turnout_state/data/turnout_state.tab")
# Local alternative when working offline from the zip:
# d <- read.delim("data/turnout_state.tab")

mvars <- c("turnout", "tlness", "lcr2", "mmds", "regdifficulty", "straight", "iuse2",
           "squire", "ranney", "income2", "diversity3", "preselec", "redistrict", "year")
d <- as.data.frame(na.omit(d[, mvars]))
preds <- setdiff(mvars, "turnout")
binvars <- c("straight", "preselec", "redistrict")   # 0/1 indicators
numpred <- setdiff(preds, binvars)                   # continuous predictors

cat(sprintf(
  "Modeling frame: %d state-years, %d variables total (%d continuous predictors, %d binary indicators)\n",
  nrow(d), length(mvars), length(numpred), length(binvars)))

# Variable dictionary: role, type, and coding for each variable below.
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
print(dict, row.names = FALSE)

# ---- Descriptive analysis ----
# Before modeling, we profile the outcome, each predictor one at a time,
# missingness, each predictor's bivariate link to turnout, and the
# collinearity structure. This descriptive pass motivates the modeling
# choices that follow: the published linear specification, the flexible
# functional forms, and the regularized fits.

# ---- The outcome in depth ----
y <- d$turnout
ostat <- data.frame(
  n = length(y), mean = mean(y), sd = sd(y), min = min(y),
  Q1 = quantile(y, .25), median = median(y), Q3 = quantile(y, .75),
  max = max(y), skew = skewness(y), kurt = kurtosis(y))
print(round(ostat, 2), row.names = FALSE)

# Histogram of turnout with a density overlay and the mean marked by a
# dashed line.
ggplot(d, aes(turnout)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30,
                 fill = "#a6cee3", colour = "white") +
  geom_density(colour = "#1f78b4", linewidth = 0.8) +
  geom_vline(xintercept = mean(y), linetype = 2, colour = "#e31a1c") +
  labs(x = "turnout (% of voting-age population)", y = "density")

# Turnout's skew and kurtosis (table above) sit close to 0, and the
# histogram shows no floor or ceiling pile-up and no extreme outliers.
# Because the distribution is already well-behaved, OLS on turnout in its
# natural units needs no transformation of the outcome.

# ---- Univariate predictor distributions ----
ptab <- t(sapply(d[numpred], function(x) c(
  mean = mean(x), sd = sd(x), min = min(x), median = median(x),
  max = max(x), skew = skewness(x))))
print(round(ptab, 2))

# Faceted histograms of the continuous predictors (free x-axis per
# panel), built as one long data frame instead of reshaping with tidyr.
num_long <- do.call(rbind, lapply(numpred, function(v) {
  data.frame(var = v, val = d[[v]])
}))
ggplot(num_long, aes(val)) +
  geom_histogram(bins = 22, fill = "#b2df8a", colour = "white") +
  facet_wrap(~ var, scales = "free", ncol = 4) +
  labs(x = NULL, y = "count")

# Term-limitedness (tlness) and multimember-district share (mmds) carry
# the most right skew in the table and panels above, reflecting that most
# state-years have weak or no term limits and few multimember seats.

# Frequencies and share coded 1 for the three binary predictors.
btab <- do.call(rbind, lapply(binvars, function(v) {
  t <- table(d[[v]])
  data.frame(variable = v, n_0 = t["0"], n_1 = t["1"],
             pct_1 = round(100 * mean(d[[v]]), 1))
}))
print(btab, row.names = FALSE)

# Class balance of the three binary predictors, plotted as counts by
# value.
bin_long <- do.call(rbind, lapply(binvars, function(v) {
  data.frame(var = v, val = d[[v]])
}))
bin_counts <- bin_long %>% count(var, val)
ggplot(bin_counts, aes(factor(val), n)) +
  geom_col(fill = "#fb9a99") +
  facet_wrap(~ var) +
  labs(x = "value (0/1)", y = "count")

# ---- Missing-data analysis ----
miss <- data.frame(
  variable = mvars,
  n_missing = colSums(is.na(d[mvars])),
  pct_missing = round(100 * colMeans(is.na(d[mvars])), 2))
print(miss, row.names = FALSE)
# Kuhlmann and Lewis's posted replication file (UNC Dataverse
# doi:10.15139/S3/POGNLC) already has no missing values in these 14
# columns, so the na.omit() above drops no rows here. We keep that call
# as a safeguard against a future data update that introduces gaps.

# ---- Bivariate relationships with the outcome ----
# For continuous predictors we correlate each with turnout; for the
# binary indicators we compare group means with a two-sample t-test.
mnum <- data.frame(
  predictor = numpred,
  r_with_turnout = sapply(d[numpred], cor, y = d$turnout))
mnum <- mnum[order(-abs(mnum$r_with_turnout)), ]
mnum$r_with_turnout <- round(mnum$r_with_turnout, 2)
print(mnum, row.names = FALSE)

mbin <- do.call(rbind, lapply(binvars, function(v) {
  g <- split(d$turnout, d[[v]])
  tt <- t.test(g[["1"]], g[["0"]])
  data.frame(predictor = v, mean_1 = mean(g[["1"]]), mean_0 = mean(g[["0"]]),
             diff = mean(g[["1"]]) - mean(g[["0"]]), p_value = tt$p.value)
}))
mbin[-1] <- round(mbin[-1], 3)
print(mbin, row.names = FALSE)

# The two largest-magnitude bivariate correlations (table above) are both
# negative: harder registration (regdifficulty) and more racial/ethnic
# diversity (diversity3) both track lower turnout. Among the binary
# indicators, presidential-election timing (preselec) carries by far the
# largest group difference, and redistrict shows none detectable
# (p = 0.89, table above). The flexible-functional-form section below
# returns to regdifficulty and diversity3, the two predictors singled out
# here.
ggplot(d, aes(regdifficulty, turnout)) +
  geom_point(alpha = 0.35, colour = "#1f78b4") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#e31a1c") +
  labs(x = "registration closing (days)", y = "turnout")
ggplot(d, aes(diversity3, turnout)) +
  geom_point(alpha = 0.35, colour = "#1f78b4") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#e31a1c") +
  labs(x = "racial/ethnic diversity (Herfindahl)", y = "turnout")
ggplot(d, aes(factor(preselec), turnout)) +
  geom_boxplot(fill = "#a6cee3") +
  labs(x = "presidential year (0/1)", y = "turnout")

# ---- Multivariate structure and collinearity ----
# Correlation heatmap among the continuous predictors.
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

# Variance inflation factors (VIF) for every predictor in a model
# regressing turnout on all 13 predictors.
ols0 <- lm(turnout ~ ., data = d)
Xvif <- model.matrix(ols0)[, -1]
vif <- sapply(colnames(Xvif), function(v) {
  r2 <- summary(lm(Xvif[, v] ~ Xvif[, setdiff(colnames(Xvif), v)]))$r.squared
  1 / (1 - r2)
})
vtab <- data.frame(predictor = names(vif), VIF = round(as.numeric(vif), 2))
vtab <- vtab[order(-vtab$VIF), ]
print(vtab, row.names = FALSE)
cat(sprintf("Correlation between income2 and year: %.2f\n", cor(d$income2, d$year)))

# income2 and year carry the sample's only VIF above 2.5 and its only
# |r| above 0.7 (table and correlation above), because per-capita income
# rises secularly over the sample window. Every other predictor pair is
# weakly entangled, so the OLS coefficients on the institutional
# predictors stay interpretable; the income2/year pair is worth flagging
# mainly because it can inflate those two predictors' own standard
# errors. This motivates the regularized comparisons later in this
# script, where correlated predictors are handled by shrinkage.

# ---- Reproduce the published regression ----
ols <- lm(turnout ~ tlness + lcr2 + mmds + regdifficulty + straight + iuse2 + squire +
            ranney + income2 + diversity3 + preselec + redistrict + year, data = d)
cat(sprintf("n = %d, R^2 = %.3f, preselec coefficient = %.2f points\n",
            nrow(d), summary(ols)$r.squared, coef(ols)["preselec"]))
round(summary(ols)$coefficients["tlness", ], 3)
# Matches the published Table 2, Column 1: a positive, significant
# term-limitedness coefficient, far smaller than the presidential-year
# jump in turnout.

# ---- Flexible functional form: polynomial and GAM ----
# The published model enters every predictor linearly. We test that
# choice on the two predictors the descriptive section above flagged as
# the strongest continuous correlates of turnout, regdifficulty and
# diversity3: a cubic polynomial in regdifficulty, an additive GAM with a
# separate smooth on each, and a GAM with one smooth surface over both
# together, every other predictor held linear throughout.
ctrl <- "tlness + lcr2 + mmds + straight + iuse2 + squire + ranney + income2 + preselec + redistrict + year"
f_lin     <- as.formula(paste("turnout ~ regdifficulty + diversity3 +", ctrl))
f_poly    <- as.formula(paste("turnout ~ poly(regdifficulty, 3) + diversity3 +", ctrl))
f_gam_add <- as.formula(paste("turnout ~ s(regdifficulty) + s(diversity3) +", ctrl))
f_gam_te  <- as.formula(paste("turnout ~ te(regdifficulty, diversity3) +", ctrl))
fit_lin     <- lm(f_lin, data = d)
fit_poly    <- lm(f_poly, data = d)
fit_gam_add <- gam(f_gam_add, data = d, method = "REML")
fit_gam_te  <- gam(f_gam_te,  data = d, method = "REML")

# A nested F test asks whether the cubic's extra curvature in
# regdifficulty buys significant in-sample fit over the linear term.
av <- anova(fit_lin, fit_poly)
cat(sprintf("Linear vs. cubic in regdifficulty: F = %.2f, p = %s\n",
            av$F[2], format.pval(av$`Pr(>F)`[2], digits = 3)))

# Effective degrees of freedom for each GAM smooth (1 would mean linear).
s_add <- summary(fit_gam_add)$s.table
print(data.frame(term = rownames(s_add), edf = round(s_add[, "edf"], 2),
                  p_value = format.pval(s_add[, "p-value"], digits = 2, eps = 1e-16)),
      row.names = FALSE)

# AIC across all four mean functions; the lowest is the best in-sample
# fit.
aic <- c(Linear = AIC(fit_lin), Cubic = AIC(fit_poly),
         GAM_additive = AIC(fit_gam_add), GAM_surface = AIC(fit_gam_te))
print(round(sort(aic), 1))
# The F test and both smooths' effective df agree that regdifficulty and
# diversity3 depart from straight lines, and every flexible form beats
# the linear fit by AIC. The GAM that lets the two predictors' effects
# interact (GAM_surface) fits best of all.

# Fitted turnout across regdifficulty's range, other predictors at
# representative values (median for continuous, 0 for the binary
# indicators, which are all more often 0 than 1).
grid <- data.frame(
  regdifficulty = seq(min(d$regdifficulty), max(d$regdifficulty), length.out = 200),
  diversity3 = median(d$diversity3), tlness = median(d$tlness),
  lcr2 = median(d$lcr2), mmds = median(d$mmds), straight = 0,
  iuse2 = median(d$iuse2), squire = median(d$squire), ranney = median(d$ranney),
  income2 = median(d$income2), preselec = 0, redistrict = 0,
  year = median(d$year))
grid$Linear       <- predict(fit_lin, newdata = grid)
grid$Cubic        <- predict(fit_poly, newdata = grid)
grid$GAM_additive <- predict(fit_gam_add, newdata = grid)
curves <- do.call(rbind, lapply(c("Linear", "Cubic", "GAM_additive"), function(m) {
  data.frame(regdifficulty = grid$regdifficulty, yhat = grid[[m]], Model = m)
}))
ggplot(curves, aes(regdifficulty, yhat, colour = Model, linetype = Model)) +
  geom_line(linewidth = 0.9) +
  labs(x = "registration closing (days)",
       y = "predicted turnout (diversity3 and controls at typical values)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")

# 3D surface of the best-fitting GAM, the smooth over both regdifficulty
# and diversity3 together, with every other predictor at vis.gam's
# default typical values.
vis.gam(fit_gam_te, view = c("regdifficulty", "diversity3"), plot.type = "persp",
        theta = 35, phi = 20, color = "topo", ticktype = "detailed",
        xlab = "registration closing (days)", ylab = "diversity (Herfindahl)",
        zlab = "predicted turnout",
        main = "GAM surface: turnout by registration closing and diversity")
# The surface peaks where registration is easiest (regdifficulty near 0)
# combined with moderate diversity, and reaches its low point among the
# least diverse state-years with moderately strict registration (near 23
# days). Neither ridge lines up with a single axis, a joint pattern an
# additive model (one smooth per predictor, no interaction) cannot
# represent as a simple tilted plane.

# Out-of-sample check: does the added flexibility also reduce prediction
# error on held-out state-years, beyond the in-sample fit above? This
# split is local to this section; the regularization comparison below
# draws its own.
set.seed(2026)
ff_train <- sample(nrow(d), floor(0.7 * nrow(d)))
ff_test  <- setdiff(seq_len(nrow(d)), ff_train)
dtr <- d[ff_train, ]; dte <- d[ff_test, ]
rmse <- function(a, b) sqrt(mean((a - b)^2))
ff_fit <- list(
  Linear = lm(f_lin, dtr), Cubic = lm(f_poly, dtr),
  GAM_additive = gam(f_gam_add, data = dtr, method = "REML"),
  GAM_surface  = gam(f_gam_te,  data = dtr, method = "REML"))
ff_rmse <- sapply(ff_fit, function(m) rmse(dte$turnout, as.numeric(predict(m, dte))))
print(round(sort(ff_rmse), 3))
# In sample, every flexible form beats the linear term by AIC, and the
# GAM surface fits best of all (above). Held out, the ranking flips: the
# linear term gives the lowest test RMSE, and the cubic and both GAMs
# each land higher (table above). On this n = 486, low-dimensional
# problem, the added curvature does not transfer to new state-years, the
# same lesson the regularization comparison below reaches from a
# different direction.

# ---- Regularization and variable selection ----
# We hold out a 70/30 test split up front, so every tuning choice below
# (lambda for each penalty, alpha for the elastic net, abess's support
# size) uses the training rows only.
set.seed(2026)
y <- d$turnout
X <- as.matrix(d[, preds])
train <- sample(nrow(d), floor(0.7 * nrow(d)))
test  <- setdiff(seq_len(nrow(d)), train)
Xtr <- X[train, ]; Xte <- X[test, ]
ytr <- y[train];   yte <- y[test]

# Ridge (alpha=0) shrinks all 13 coefficients but keeps them; lasso
# (alpha=1) can zero coefficients out; elastic net blends the two. We
# choose alpha by cross-validating on the training rows only, then lambda
# within that.
alphas <- seq(0, 1, by = 0.1)
foldid <- sample(rep(seq_len(10), length.out = nrow(Xtr)))
alpha_cvm <- sapply(alphas, function(a) min(cv.glmnet(Xtr, ytr, alpha = a, foldid = foldid)$cvm))
best_alpha <- alphas[which.min(alpha_cvm)]
cat(sprintf("Best alpha by training-only CV: %.1f\n", best_alpha))

cv_ridge <- cv.glmnet(Xtr, ytr, alpha = 0)
cv_lasso <- cv.glmnet(Xtr, ytr, alpha = 1)
cv_en    <- cv.glmnet(Xtr, ytr, alpha = best_alpha)
nz <- function(fit) fit$nzero[fit$index["1se", ]]
data.frame(model = c("ridge", "lasso", "elastic net"),
           nonzero_at_1se = c(nz(cv_ridge), nz(cv_lasso), nz(cv_en)))
# Ridge keeps all 13 by construction. Read the lasso and elastic-net
# counts above against that 13: on this application they drop only one or
# two predictors. The castelli_froio tutorial's lasso, by contrast, cut 26
# columns to 7. With 13 weakly collinear predictors and n = 486, there is
# little redundancy for a penalty to remove.

# ---- Best-subset selection with abess ----
ab <- abess(Xtr, ytr)
ab_size <- extract(ab)$support.size
ab_coef <- coef(ab, support.size = ab_size)[-1, 1]
ab_keep <- names(ab_coef)[ab_coef != 0]
cat(sprintf("abess support size: %d of %d; keeps: %s\n",
            ab_size, length(preds), paste(ab_keep, collapse = ", ")))

# ---- Feature importance from standardized coefficients ----
# Reset the seed here: abess's internal fitting is not guaranteed to
# consume R's random-number stream the same way on every run, which
# would otherwise make this fold assignment irreproducible.
set.seed(2026)
cv_lasso_s <- cv.glmnet(scale(Xtr), ytr, alpha = 1)
imp <- abs(as.numeric(coef(cv_lasso_s, s = "lambda.1se"))[-1])
names(imp) <- preds
sort(round(imp, 2), decreasing = TRUE)
# Presidential-election timing (preselec) dominates by a wide margin,
# followed by registration difficulty and the ballot-initiative count.
# Term-limitedness and professionalism (squire) sit among the weakest
# standardized effects here, matching the bivariate correlations above.

# ---- Out-of-sample comparison ----
score <- function(pred) c(
  RMSE = sqrt(mean((yte - pred)^2)),
  R2 = 1 - sum((yte - pred)^2) / sum((yte - mean(ytr))^2))
ols_tr  <- lm(turnout ~ ., data = d[train, ])
p_ols   <- predict(ols_tr, d[test, ])
p_ridge <- as.numeric(predict(cv_ridge, Xte, s = "lambda.min"))
p_lasso <- as.numeric(predict(cv_lasso, Xte, s = "lambda.min"))
p_en    <- as.numeric(predict(cv_en,    Xte, s = "lambda.min"))
ab_tr   <- abess(Xtr, ytr)
p_abess <- as.numeric(predict(ab_tr, newx = Xte, support.size = extract(ab_tr)$support.size))
round(rbind(OLS = score(p_ols), ridge = score(p_ridge), lasso = score(p_lasso),
            `elastic net` = score(p_en), abess = score(p_abess)), 3)
# With only 13 predictors and n near 486, this is a low-dimensional,
# high-signal problem, so OLS is already hard to beat: the regularized
# models land within a fraction of a point of OLS's RMSE, and they barely
# shrink the model. Regularization reduces held-out error when predictors
# are numerous or collinear, as in castelli_froio's 26 columns; here,
# with only 13 weakly collinear predictors, it has little to prune.

# ---- Independent exercises ----

# 1. The 1-SE rule. Re-score the lasso at s = "lambda.1se" instead of
#    "lambda.min". How much held-out RMSE do you give up, and how many
#    predictors does the simpler model drop?

# 2. The price of parsimony. Force abess to 4 predictors with
#    ab4 <- abess(Xtr, ytr, support.size = 4), then
#    score(as.numeric(predict(ab4, newx = Xte, support.size = 4))). How
#    much held-out RMSE does the four-predictor model give up relative to
#    OLS?
