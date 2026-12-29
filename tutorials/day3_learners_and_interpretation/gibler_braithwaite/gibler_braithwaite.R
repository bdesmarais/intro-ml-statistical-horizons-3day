# Reproduce-then-extend: fatal militarized disputes (Gibler & Braithwaite)
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 3: trees, random forests, and boosting

library(glmnet)
library(ranger)
library(xgboost)
library(PRROC)
library(ggplot2)

options(width = 80)

# ---- Background ----
# Gibler & Braithwaite, "Hostile Contiguous States" (Harvard Dataverse
# doi:10.7910/DVN/HQLOOJ), ask why only about 1.3% of militarized
# interstate disputes in the published sample escalate to fatalities.
# Their logistic regression of whether a dispute turns fatal on dyadic
# characteristics (contiguity, territory, capability ratio, alliances,
# joint democracy) finds that contiguous states and territorial disputes
# are far more likely to produce fatalities, and joint democracy dampens
# escalation. Because fatal disputes are this uncommon, we score models
# by AUC-PR instead of accuracy.
#
# The tutorial dataset (gb20.csv) is a 6% case-control subsample of the
# non-fatal disputes alongside every fatal one, used below for the
# machine-learning comparison; this choice-based sampling shifts the
# logit's intercept but leaves its slopes and the learner comparison
# valid. The reproduction against the paper's printed coefficients uses
# the full complete-case sample separately, below.

d <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/gibler_braithwaite/data/gb20.csv")
# Local alternative when working offline from the zip:
# d <- read.csv("data/gb20.csv")
preds <- setdiff(names(d), "fatal")
base_rate <- mean(d$fatal)
cat(sprintf("Disputes: %d. Fatal: %d (%.1f%%). Accuracy of 'always non-fatal': %.1f%%\n",
            nrow(d), sum(d$fatal), 100 * base_rate, 100 * (1 - base_rate)))
# A model that always predicts non-fatal would already be accurate at the
# rate above, yet useless; we score every model by AUC-PR instead, whose
# no-skill baseline is the base rate.

# Contiguity is the strongest marginal signal: a fatal-rate ratio far
# above 1 between contiguous and non-contiguous dyads.
cat(sprintf("Fatal-rate ratio, contiguous vs. non-contiguous: %.0fx\n",
            mean(d$fatal[d$contig == 1]) / mean(d$fatal[d$contig == 0])))

# The three cubic-spline bases for peace-years are near-perfectly
# collinear with peaceyears and with each other (pairwise |r| above 0.99),
# by construction: they let a linear logit bend the peace-years effect.
# The substantive predictors otherwise sit close to orthogonal.
round(cor(d[, c("peaceyears", "spline1", "spline2", "spline3")]), 2)

# ---- Reproduce the published regression ----
# gb20.csv's case-control sampling does not reproduce the paper's printed
# intercept and slopes, so we confirm those separately on the full
# complete-case sample (n = 321,041), exactly as Gibler & Braithwaite did.
full <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/gibler_braithwaite/data/gb_full.csv")
# Local alternative when working offline from the zip:
# full <- read.csv("data/gb_full.csv")
gb_logit <- glm(fatal ~ lowdem + terr500k10yr + interaction4 + defense +
                  caprat + contig + pnbdem_low + peaceyears +
                  spline1 + spline2 + spline3,
                data = full, family = binomial)
pub <- c(contig = 3.54, terr500k10yr = 0.176, interaction4 = 0.0115,
          lowdem = -0.069, peaceyears = -0.246, `(Intercept)` = -6.30)
data.frame(Term = names(pub), Published = pub,
           Reproduced = round(coef(gb_logit)[names(pub)], 3))
stopifnot(max(abs(round(coef(gb_logit)[names(pub)], 2) - round(pub, 2))) < 0.011)
# Coefficients match the published table (we check coefficients only; the
# published SEs are clustered on dyad, and no dyad identifier ships with
# this replication file, so we do not attempt to reconstruct them).
# Contiguity and territorial disputes raise fatal-escalation risk, and
# joint democracy lowers it, as the paper reports.

# ---- Predictive results: regression vs. machine learning ----
# Honest evaluation: a stratified 30% test set, every hyperparameter tuned
# by cross-validation on the training set only, then one score per model
# on the untouched test set by AUC-PR.
X <- as.matrix(d[, preds]); y <- d$fatal
aucpr <- function(p, yt) pr.curve(scores.class0 = p[yt == 1], scores.class1 = p[yt == 0])$auc.integral
set.seed(2026)
te <- c(sample(which(y == 1), round(0.30 * sum(y == 1))),
        sample(which(y == 0), round(0.30 * sum(y == 0))))
tr <- setdiff(seq_len(nrow(d)), te); yte <- y[te]

# Logistic regression: the published specification, no hyperparameters.
m_logit <- glm(fatal ~ ., data = d[tr, c("fatal", preds)], family = binomial)
test_auc <- c(Logit = aucpr(predict(m_logit, d[te, ], type = "response"), yte))

# Penalized logits, lambda tuned by CV. Ridge needs an extended lambda
# path: glmnet's default path for alpha = 0 stops too early and
# over-shrinks when n is much larger than p.
m_ridge <- cv.glmnet(X[tr, ], y[tr], alpha = 0, family = "binomial", lambda.min.ratio = 1e-6)
m_lasso <- cv.glmnet(X[tr, ], y[tr], alpha = 1,   family = "binomial")
m_en    <- cv.glmnet(X[tr, ], y[tr], alpha = 0.5, family = "binomial")
test_auc["Ridge"]      <- aucpr(as.numeric(predict(m_ridge, X[te, ], s = "lambda.min", type = "response")), yte)
test_auc["Lasso"]      <- aucpr(as.numeric(predict(m_lasso, X[te, ], s = "lambda.min", type = "response")), yte)
test_auc["ElasticNet"] <- aucpr(as.numeric(predict(m_en,    X[te, ], s = "lambda.min", type = "response")), yte)

# Random forest: mtry tuned on the training set by out-of-bag AUC-PR.
best_rf <- NULL
for (mt in unique(pmax(1, c(floor(sqrt(ncol(X))), floor(ncol(X) / 3), floor(ncol(X) / 2))))) {
  rf <- ranger(x = X[tr, ], y = factor(y[tr]), num.trees = 800, mtry = mt, probability = TRUE)
  sc <- aucpr(rf$predictions[, "1"], y[tr])
  if (is.null(best_rf) || sc > best_rf$sc) best_rf <- list(mtry = mt, sc = sc)
}
m_rf <- ranger(x = X[tr, ], y = factor(y[tr]), num.trees = 800, mtry = best_rf$mtry,
               probability = TRUE, importance = "permutation")
test_auc["RF"] <- aucpr(predict(m_rf, X[te, ])$predictions[, "1"], yte)

# XGBoost: depth and eta tuned by xgb.cv on the training set; nrounds set
# by early stopping. In xgboost 3.x xgb.cv no longer returns
# $best_iteration at the top level; it moved under $early_stop.
dtrain <- xgb.DMatrix(X[tr, ], label = y[tr])
best <- NULL
for (depth in c(3, 4, 6)) for (eta in c(0.05, 0.1)) {
  xcv <- xgb.cv(params = list(objective = "binary:logistic", max_depth = depth, eta = eta,
                               subsample = 0.9, colsample_bytree = 0.8, eval_metric = "aucpr"),
                data = dtrain, nrounds = 600, nfold = 5,
                early_stopping_rounds = 25, verbose = 0, maximize = TRUE)
  score <- max(xcv$evaluation_log$test_aucpr_mean)
  nr <- if (!is.null(xcv$best_iteration)) xcv$best_iteration else xcv$early_stop$best_iteration
  if (is.null(best) || score > best$score) best <- list(depth = depth, eta = eta, nrounds = nr, score = score)
}
m_xgb <- xgb.train(params = list(objective = "binary:logistic", max_depth = best$depth, eta = best$eta,
                                  subsample = 0.9, colsample_bytree = 0.8),
                    data = dtrain, nrounds = best$nrounds, verbose = 0)
test_auc["XGBoost"] <- aucpr(predict(m_xgb, X[te, ]), yte)

round(test_auc, 3)
cat(sprintf("Best ML gain over the logistic regression on the held-out test set: +%.3f AUC-PR\n",
            max(test_auc[-1]) - test_auc["Logit"]))
par(mar = c(4, 4, 2.5, 1))
cols <- c("grey70", rep("#a6cee3", length(test_auc) - 1))
cols[which.max(test_auc[-1]) + 1] <- "#1f78b4"
bp <- barplot(test_auc, col = cols, ylim = c(0, 1.12), ylab = "AUC-PR", cex.names = 0.8,
              main = "Militarized disputes: held-out test AUC-PR by model")
text(bp, test_auc, sprintf("%.3f", test_auc), pos = 3, cex = 0.85)
# The tree ensembles lift AUC-PR over the additive logit by capturing
# interactions among contiguity, power asymmetry, democracy, and recent
# peace. The penalized logits add nothing here: with about 14,000 training
# dyads and only 11 predictors, CV drives the penalty near zero, so lasso
# and elastic net ride the plain logit. Regularization reduces held-out
# error when the predictor count is large relative to the sample size;
# that is not the case here.

# ---- Interpreting the model: importance, SHAP, and partial dependence ----
# We interpret the models already tuned and fit on the training set
# above; the test set plays no further role.
Xtr  <- X[tr, ]
shap <- predict(m_xgb, Xtr, predcontrib = TRUE)
shap <- shap[, colnames(X)]   # drop the BIAS column

par(mfrow = c(1, 2), mar = c(4, 7, 2.5, 1))
imp_rf <- tail(sort(m_rf$variable.importance), 8)
barplot(imp_rf, horiz = TRUE, las = 1, cex.names = 0.8, col = "#33a02c",
        main = "RF importance", xlab = "permutation importance")
imp_sh <- tail(sort(colMeans(abs(shap))), 8)
barplot(imp_sh, horiz = TRUE, las = 1, cex.names = 0.8, col = "#6a3d9a",
        main = "SHAP importance", xlab = "mean(|SHAP|)")
par(mfrow = c(1, 1))
# Contiguity dominates both importance rankings, followed by capability
# ratio and joint democracy: SHAP and permutation importance agree.

# Partial dependence for peace-years: for each grid value, we substitute
# it into peaceyears for every training row and average the predicted
# probability, instead of predicting once at the other predictors'
# medians. This is the averaging the slides describe, and it matters here
# because the predictors are far from their medians for most disputes.
grid <- seq(quantile(Xtr[, "peaceyears"], .02), quantile(Xtr[, "peaceyears"], .98), length.out = 50)
pdp <- sapply(grid, function(v) {
  nd <- Xtr; nd[, "peaceyears"] <- v
  mean(predict(m_rf, nd)$predictions[, "1"])
})
par(mfrow = c(1, 2), mar = c(4, 4.2, 2.5, 1))
plot(grid, pdp, type = "l", lwd = 2.5, col = "#1f78b4",
     xlab = "peaceyears", ylab = "Average P(fatal)", main = "Partial dependence")
set.seed(1); s <- sample(nrow(shap), min(600, nrow(shap)))
plot(Xtr[s, "peaceyears"], shap[s, "peaceyears"], pch = 16, col = rgb(.42, .24, .60, .3),
     xlab = "peaceyears", ylab = "SHAP value", main = "SHAP dependence")
lines(lowess(Xtr[, "peaceyears"], shap[, "peaceyears"], f = 0.5), col = "#e31a1c", lwd = 2.5)
abline(h = 0, lty = 2, col = "grey60")
par(mfrow = c(1, 1))
# Peace-years act nonlinearly in both panels: risk falls fastest in the
# first years after a dispute and then flattens. The linear logit, even
# with its peace-year splines, only crudely approximates this decay, and
# the trees capture it directly.

# ---- Takeaway ----
# Escalation to fatality depends on interactions among contiguity, power
# asymmetry, democracy, and recent peace that a linear logit cannot fully
# represent. Boosting and random forests capture them for a precision-
# recall gain over the published logit, and SHAP and partial dependence
# read the drivers back out.

# ---- Independent exercises (each about 10 minutes) ----

# 1. A second SHAP dependence plot. Produce one for a predictor other
#    than peaceyears (reuse the plotting code above). Is its shape
#    linear, threshold-like, or interactive, and could the published
#    logit have represented that shape?

# 2. Perturb the forest. Refit the random forest with mtry = 2 (instead
#    of best_rf$mtry) and recompute test AUC-PR with aucpr(). Does the
#    ranking of learners change?

# 3. Tree depth and interactions. Refit XGBoost with max_depth = 1
#    (stumps, so no interactions are possible), keeping the other tuned
#    settings and nrounds = best$nrounds, and recompute test AUC-PR. How
#    much of the boosting gain over the logit disappears?
