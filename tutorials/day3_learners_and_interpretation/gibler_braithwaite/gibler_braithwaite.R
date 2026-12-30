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
cat(sprintf("Training rows: %d, test rows: %d\n", length(tr), length(te)))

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
               probability = TRUE)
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

comp <- data.frame(Model = names(test_auc), AUC_PR = as.numeric(test_auc))
comp[order(-comp$AUC_PR), ]
cat(sprintf("Best ML gain over the logistic regression on the held-out test set: +%.3f AUC-PR\n",
            max(test_auc[-1]) - test_auc["Logit"]))
comp$Model <- factor(comp$Model, levels = comp$Model[order(comp$AUC_PR)])
ggplot(comp, aes(Model, AUC_PR)) +
  geom_col(fill = "grey35") +
  geom_hline(yintercept = test_auc["Logit"], linetype = 2, colour = "firebrick") +
  coord_flip(ylim = c(0, max(comp$AUC_PR) * 1.05)) +
  labs(x = NULL, y = "Held-out test AUC-PR (dashed = logit)",
       title = "Militarized disputes: held-out test AUC-PR by model") +
  theme_minimal(base_size = 10)
# The tree ensembles lift AUC-PR over the additive logit by capturing
# interactions among contiguity, power asymmetry, democracy, and recent
# peace. The penalized logits add nothing here: with about 14,000 training
# dyads and only 11 predictors, CV drives the penalty near zero, so lasso
# and elastic net ride the plain logit. Regularization reduces held-out
# error when the predictor count is large relative to the sample size;
# that is not the case here.

# ---- Interpreting the model: permutation importance, SHAP, and partial
# dependence ----
# We interpret the models already tuned and fit on the training set
# above, scoring permutation importance on the held-out test set below;
# the other interpretation methods use the training set, as noted there.
Xtr  <- X[tr, ]
shap <- predict(m_xgb, Xtr, predcontrib = TRUE)
shap <- shap[, colnames(X)]   # drop the BIAS column

# Permutation importance: for each predictor, shuffle its column in the
# held-out test set, re-score the model's predictions on that shuffled
# set, and record how far AUC-PR drops from the unshuffled baseline,
# averaged over repeated shuffles. This calls only a model's predict()
# and a scoring function, so it works on any fitted model and is not
# specific to the random forest's own built-in importance measure.
permutation_importance <- function(predict_fn, Xh, yh, score_fn, n_repeats = 10) {
  base_score <- score_fn(predict_fn(Xh), yh)
  drop <- sapply(colnames(Xh), function(v) {
    mean(replicate(n_repeats, {
      Xp <- Xh; Xp[, v] <- sample(Xp[, v])
      base_score - score_fn(predict_fn(Xp), yh)
    }))
  })
  sort(drop, decreasing = TRUE)
}
set.seed(2026)
imp_rf_full <- permutation_importance(
  function(Xnew) predict(m_rf, Xnew)$predictions[, "1"], X[te, ], yte, aucpr)
cat("RF permutation importance order (highest first):",
    paste(names(imp_rf_full), collapse = " > "), "\n")
imp_rf <- rev(head(imp_rf_full, 8))
imp_sh <- tail(sort(colMeans(abs(shap))), 8)

p1 <- ggplot(data.frame(var = factor(names(imp_rf), levels = names(imp_rf)),
                        imp = as.numeric(imp_rf)), aes(var, imp)) +
  geom_col(fill = "#33a02c") + coord_flip() +
  labs(x = NULL, y = "Drop in test AUC-PR when shuffled",
       title = "Permutation importance") +
  theme_minimal(base_size = 10)
p2 <- ggplot(data.frame(var = factor(names(imp_sh), levels = names(imp_sh)),
                        imp = as.numeric(imp_sh)), aes(var, imp)) +
  geom_col(fill = "#6a3d9a") + coord_flip() +
  labs(x = NULL, y = "mean(|SHAP|)", title = "SHAP importance") +
  theme_minimal(base_size = 10)
print(p1); print(p2)
# Contiguity dominates both importance measures. Beyond that they part
# ways: permutation importance ranks pnbdem_low and capability ratio
# next, while SHAP ranks peaceyears and lowdem next. A held-out
# performance drop and a per-dispute additive decomposition are
# different questions, and need not agree past the single strongest
# predictor.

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
set.seed(1); s <- sample(nrow(shap), min(600, nrow(shap)))
p3 <- ggplot(data.frame(peaceyears = grid, phat = pdp), aes(peaceyears, phat)) +
  geom_line(linewidth = 1, colour = "#1f78b4") +
  labs(x = "peaceyears", y = "Average P(fatal)", title = "Partial dependence") +
  theme_minimal(base_size = 10)
p4 <- ggplot(data.frame(x = Xtr[s, "peaceyears"], s = shap[s, "peaceyears"]), aes(x, s)) +
  geom_point(alpha = 0.3, size = 0.8, colour = "#6a3d9a") +
  geom_smooth(data = data.frame(x = Xtr[, "peaceyears"], s = shap[, "peaceyears"]), aes(x, s),
              se = FALSE, colour = "#e31a1c", linewidth = 0.9, method = "loess", formula = y ~ x) +
  geom_hline(yintercept = 0, linetype = 3) +
  labs(x = "peaceyears", y = "SHAP value", title = "SHAP dependence") +
  theme_minimal(base_size = 10)
print(p3); print(p4)
# Peace-years act nonlinearly in both panels: risk falls fastest in the
# first years after a dispute and then flattens. The linear logit, even
# with its peace-year splines, only crudely approximates this decay, and
# the trees capture it directly.

# Two-dimensional partial dependence: capability ratio and peace-years
# together, to check whether the forest learns a joint effect instead of
# two separate additive ones. We sweep both predictors over a grid,
# substitute each pair of values into a background sample of training
# rows, and average the predicted probability, the same averaging as
# above but over two predictors at once and, for speed on this many
# training rows, a 2,000-row sample of them instead of all of Xtr;
# parallel bands across peace-years at every capability-ratio level would
# mean no interaction, and a slope that changes across levels means the
# forest has learned one.
set.seed(2026)
Xbg <- Xtr[sample(nrow(Xtr), min(2000, nrow(Xtr))), ]
cr_grid <- seq(quantile(Xtr[, "caprat"], .02), quantile(Xtr[, "caprat"], .98), length.out = 20)
py_grid <- seq(quantile(Xtr[, "peaceyears"], .02), quantile(Xtr[, "peaceyears"], .98), length.out = 20)
pdp2d <- expand.grid(caprat = cr_grid, peaceyears = py_grid)
pdp2d$phat <- mapply(function(cr, py) {
  nd <- Xbg; nd[, "caprat"] <- cr; nd[, "peaceyears"] <- py
  mean(predict(m_rf, nd)$predictions[, "1"])
}, pdp2d$caprat, pdp2d$peaceyears)
ggplot(pdp2d, aes(caprat, peaceyears, fill = phat)) +
  geom_tile() +
  scale_fill_viridis_c(name = "Average\nP(fatal)") +
  labs(x = "Capability ratio", y = "peaceyears",
       title = "Two-dimensional partial dependence: capability ratio x peace-years") +
  theme_minimal(base_size = 10)
# Predicted risk is lowest when capability ratio and peace-years are both
# low, and it jumps once capability ratio crosses about 0.65-0.7, at
# every peace-years level. That jump is modest for recent disputes but
# much larger for dyads at peace a long time, where predicted risk is
# highest on the whole grid: the two predictors do not act additively, an
# interaction a linear logit's separate slopes cannot represent.

# ---- Takeaway ----
# Escalation to fatality depends on interactions among contiguity, power
# asymmetry, democracy, and recent peace that a linear logit cannot fully
# represent. Boosting and random forests capture them for a precision-
# recall gain over the published logit, and permutation importance, SHAP,
# and partial dependence read the drivers back out.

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
