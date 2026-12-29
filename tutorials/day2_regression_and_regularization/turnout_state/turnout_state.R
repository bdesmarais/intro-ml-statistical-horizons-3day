# Reproduce-then-extend: legislative term limits and voter turnout
# (Kuhlmann & Lewis)
# EXTRA (optional). Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regularization and variable selection
#
# A second regularization application, kept as an optional extra: with
# only 13 weakly collinear predictors and n = 486, regularization here
# barely prunes anything, in contrast to the core castelli_froio tutorial
# where lasso and best-subset cut 26 columns to a handful. Useful for
# showing when regularization does *not* change much.

library(ggplot2)
library(glmnet)
library(abess)

options(width = 80)

# ---- Background ----
# Published study: Kuhlmann, R. & Lewis, D. C. (2017), "Legislative Term
# Limits and Voter Turnout," State Politics & Policy Quarterly 17(4):372-392
# (data: UNC Dataverse doi:10.15139/S3/POGNLC), Table 2, Column 1: OLS of
# state lower-chamber turnout on 13 institutional and demographic
# predictors. Term limits reshape the electoral environment, so their
# effect on turnout is theoretically ambiguous; the published model finds
# a positive, significant term-limitedness effect, far smaller than the
# effects of presidential-election timing and registration ease.

d <- read.delim("https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/turnout_state/data/turnout_state.tab")
# Local alternative when working offline from the zip:
# d <- read.delim("data/turnout_state.tab")
mvars <- c("turnout", "tlness", "lcr2", "mmds", "regdifficulty", "straight", "iuse2",
           "squire", "ranney", "income2", "diversity3", "preselec", "redistrict", "year")
d <- as.data.frame(na.omit(d[, mvars]))
preds <- setdiff(mvars, "turnout")
cat(sprintf("Modeling frame: %d state-years, %d predictors\n", nrow(d), length(preds)))

# The strongest marginal predictor of turnout is election timing; term
# limits and professionalism (squire) show weak marginal correlations.
round(sort(sapply(d[preds], cor, y = d$turnout), decreasing = TRUE), 2)

# ---- Reproduce the published regression ----
ols <- lm(turnout ~ tlness + lcr2 + mmds + regdifficulty + straight + iuse2 + squire +
            ranney + income2 + diversity3 + preselec + redistrict + year, data = d)
cat(sprintf("n = %d, R^2 = %.3f, preselec coefficient = %.2f points\n",
            nrow(d), summary(ols)$r.squared, coef(ols)["preselec"]))
round(summary(ols)$coefficients["tlness", ], 3)
# Matches the published Table 2, Column 1: a positive, significant
# term-limitedness coefficient, far smaller than the presidential-year
# jump in turnout.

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
# shrink the model. Regularization pays off when predictors are numerous
# or collinear, as in castelli_froio's 26 columns; here, with only 13
# weakly collinear predictors, it has little to prune.

# ---- Independent exercises ----

# 1. The 1-SE rule. Re-score the lasso at s = "lambda.1se" instead of
#    "lambda.min". How much held-out RMSE do you give up, and how many
#    predictors does the simpler model drop?

# 2. The price of parsimony. Force abess to 4 predictors with
#    ab4 <- abess(Xtr, ytr, support.size = 4), then
#    score(as.numeric(predict(ab4, newx = Xte, support.size = 4))). How
#    much held-out RMSE does the four-predictor model give up relative to
#    OLS?
