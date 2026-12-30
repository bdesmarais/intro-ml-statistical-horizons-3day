# COVID-19 severity at a regional hospital: reproduction and classic
# learners
# EXTRA (optional). Intro to Machine Learning, Bruce A. Desmarais
# Day 3: trees, SVM, kNN, and interpretation on a small clinical cohort
#
# A third Day 3 application, kept as an optional extra alongside the core
# gibler_braithwaite and lyon_malik_policing tutorials: on a small,
# well-specified clinical model, the flexible learners mostly fail to
# beat the logistic baseline, a useful contrast with the other two.

library(readxl)
library(ggplot2)
library(rpart)
library(rpart.plot)
library(glmnet)
library(ranger)
library(xgboost)
library(e1071)
library(kknn)
library(pROC)

options(width = 80)
set.seed(2024)

# ---- Study, data source, and the reproduction target ----
# Turcotte et al. (2020), "Risk Factors for Severe Illness in Hospitalized
# Covid-19 Patients at a Regional Hospital." PLOS ONE 15(8): e0237558.
# Harvard Dataverse doi:10.7910/DVN/N2WZNK (n = 117 consecutive patients,
# March 1 to April 12, 2020). The paper's Table 4 is a stepwise-selected
# logistic regression for a composite severity outcome (ICU admission or
# death), excluding 6 patients already ventilated at arrival (n = 111),
# with five retained terms: supplemental O2 (L/min), sputum production,
# insulin-dependent diabetes (IDDM), chronic kidney disease (CKD), and
# admission temperature.

xlsx <- tempfile(fileext = ".xlsx")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/turcotte_covid_severity/data/covid_severe.xlsx",
  xlsx, mode = "wb", quiet = TRUE)
d <- as.data.frame(read_excel(xlsx))
# Local alternative when working offline from the zip:
# d <- as.data.frame(read_excel("data/covid_severe.xlsx"))

sev <- as.numeric(d[["Death_ICU"]])
o2L <- suppressWarnings(as.numeric(d[["O2admitsupplementL"]])); o2L[is.na(o2L)] <- 0
sputum <- as.numeric(d[["Sputum"]])
iddm   <- as.numeric(d[["IDDM"]])
ckd    <- as.numeric(d[["CKD"]])
temp   <- suppressWarnings(as.numeric(d[["tempadmit"]]))
ventarr <- as.numeric(d[["O2admitvent"]])
dat <- data.frame(sev, o2L, sputum, iddm, ckd, temp)
dat <- dat[ventarr == 0, ]
dat <- dat[complete.cases(dat), ]
cat(sprintf("Analysis n = %d, severe events = %d (%.1f%%)\n",
            nrow(dat), sum(dat$sev), 100 * mean(dat$sev)))

# ---- Exact reproduction of the published logistic regression ----
fit_glm <- glm(sev ~ o2L + sputum + iddm + ckd + temp, data = dat, family = binomial)
pub <- data.frame(Term = c("o2L", "sputum", "iddm", "ckd"),
                   Pub_OR = c(1.208, 6.734, 11.873, 4.793))
pub$Repro_OR <- round(exp(coef(fit_glm))[pub$Term], 3)
pub
stopifnot(max(abs(pub$Repro_OR - pub$Pub_OR)) < 0.001)
# Odds ratios match Table 4 exactly. Temperature is retained for
# discrimination but is not individually significant, as reported.

# ---- Day 3: classic learners and interpretation ----
# With n = 111 and five predictors, this is a small, noisy classification
# problem. We evaluate every learner on one stratified 70/30 split, with
# every hyperparameter chosen by cross-validation on the training set
# only.
X_cols <- c("o2L", "sputum", "iddm", "ckd", "temp")
dat$y <- factor(dat$sev, levels = c(0, 1), labels = c("no", "yes"))
scale_train <- function(tr, te, cols) {
  mu <- sapply(tr[cols], mean); sdv <- sapply(tr[cols], sd)
  tr[cols] <- scale(tr[cols], center = mu, scale = sdv)
  te[cols] <- scale(te[cols], center = mu, scale = sdv)
  list(tr = tr, te = te)
}
roc_auc <- function(truth01, prob) {
  as.numeric(pROC::auc(pROC::roc(truth01, prob, quiet = TRUE, direction = "<")))
}
pr_auc <- function(truth01, prob) {
  o <- order(prob, decreasing = TRUE); tp <- cumsum(truth01[o]); fp <- cumsum(1 - truth01[o])
  rec <- c(0, tp / sum(truth01)); prec <- c(1, tp / (tp + fp))
  sum(diff(rec) * (head(prec, -1) + tail(prec, -1)) / 2)
}
pos <- which(dat$sev == 1); neg <- which(dat$sev == 0)
idx1 <- c(sample(pos, round(.7 * length(pos))), sample(neg, round(.7 * length(neg))))
tr1 <- dat[idx1, ]; te1 <- dat[-idx1, ]
cat(sprintf("Training rows: %d, test rows: %d\n", nrow(tr1), nrow(te1)))

# A single classification tree. The first split should be on supplemental
# oxygen, the strongest gradient in the logistic model.
tree <- rpart(y ~ o2L + sputum + iddm + ckd + temp, data = tr1, method = "class",
              control = rpart.control(cp = 0.01, minbucket = 8))
rpart.plot(tree, type = 2, extra = 106, box.palette = "Blues",
           main = "Decision tree: COVID-19 severe illness")
p_tree <- predict(tree, te1)[, "yes"]

# Random forest.
rf1 <- ranger(y ~ o2L + sputum + iddm + ckd + temp, data = tr1, num.trees = 800,
              probability = TRUE, min.node.size = 5)
p_rf <- predict(rf1, te1)$predictions[, "yes"]

# Gradient boosting; shallow trees and a small learning rate guard
# against overfitting this small cohort.
xgb_prep <- function(df) xgb.DMatrix(data = as.matrix(df[, X_cols]), label = df$sev)
dtr <- xgb_prep(tr1); dte <- xgb_prep(te1)
xgb1 <- xgb.train(params = list(objective = "binary:logistic", eval_metric = "auc",
                                 eta = 0.1, max_depth = 2, subsample = 0.8, colsample_bytree = 0.8),
                   data = dtr, nrounds = 60, verbose = 0)
p_xgb <- predict(xgb1, dte)

# SVM: RBF and linear kernels, both with cost (and, for RBF, gamma) tuned
# by 5-fold CV on the training set.
sc <- scale_train(tr1, te1, c("o2L", "temp"))
tune_rbf <- tune(svm, y ~ o2L + sputum + iddm + ckd + temp, data = sc$tr, kernel = "radial",
                 ranges = list(cost = c(0.25, 1, 4, 16), gamma = c(0.05, 0.2, 0.5, 1)),
                 tunecontrol = tune.control(cross = 5), probability = TRUE)
tune_lin <- tune(svm, y ~ o2L + sputum + iddm + ckd + temp, data = sc$tr, kernel = "linear",
                 ranges = list(cost = c(0.25, 1, 4, 16)), tunecontrol = tune.control(cross = 5),
                 probability = TRUE)
p_rbf <- attr(predict(tune_rbf$best.model, sc$te, probability = TRUE), "probabilities")[, "yes"]
p_lin <- attr(predict(tune_lin$best.model, sc$te, probability = TRUE), "probabilities")[, "yes"]
cat(sprintf("CV-chosen SVM-RBF: cost %.2f, gamma %.2f. SVM-linear: cost %.2f\n",
            tune_rbf$best.parameters$cost, tune_rbf$best.parameters$gamma,
            tune_lin$best.parameters$cost))

# k-NN, k chosen by 5-fold CV on the training set (standardized using
# training-set parameters only).
k_grid <- seq(3, 25, by = 2)
folds <- sample(rep(1:5, length.out = nrow(tr1)))
sc_tr <- sc$tr
cv_auc_k <- sapply(k_grid, function(k) {
  probs <- numeric(nrow(sc_tr))
  for (f in 1:5) {
    tri <- which(folds != f); tei <- which(folds == f)
    m <- kknn(y ~ o2L + sputum + iddm + ckd + temp, train = sc_tr[tri, ],
              test = sc_tr[tei, ], k = k, kernel = "rectangular")
    probs[tei] <- m$prob[, "yes"]
  }
  roc_auc(sc_tr$sev, probs)
})
best_k <- k_grid[which.max(cv_auc_k)]
km <- kknn(y ~ o2L + sputum + iddm + ckd + temp, train = sc$tr, test = sc$te,
           k = best_k, kernel = "rectangular")
p_knn <- km$prob[, "yes"]

# Day 2's penalized logits for comparison, lambda CV-tuned (folds
# stratified by outcome, given the small sample).
Xtr_m <- as.matrix(tr1[, X_cols]); Xte_m <- as.matrix(te1[, X_cols])
foldid <- integer(nrow(tr1))
foldid[tr1$sev == 1] <- sample(rep(1:5, length.out = sum(tr1$sev == 1)))
foldid[tr1$sev == 0] <- sample(rep(1:5, length.out = sum(tr1$sev == 0)))
cv_r <- cv.glmnet(Xtr_m, tr1$sev, alpha = 0, family = "binomial", foldid = foldid)
cv_l <- cv.glmnet(Xtr_m, tr1$sev, alpha = 1, family = "binomial", foldid = foldid)
p_ridge <- as.numeric(predict(cv_r, Xte_m, s = "lambda.min", type = "response"))
p_lasso <- as.numeric(predict(cv_l, Xte_m, s = "lambda.min", type = "response"))
p_glm <- predict(fit_glm, te1, type = "response")

probs <- list(Logistic = p_glm, Ridge = p_ridge, Lasso = p_lasso, Tree = p_tree,
              RandomForest = p_rf, XGBoost = p_xgb, `SVM-RBF` = p_rbf,
              `SVM-linear` = p_lin, kNN = p_knn)
agg <- data.frame(Model = names(probs),
                  ROC_AUC = sapply(probs, roc_auc, truth01 = te1$sev),
                  PR_AUC = sapply(probs, pr_auc, truth01 = te1$sev))
agg[order(-agg$ROC_AUC), ]
logit_gap <- max(agg$ROC_AUC) - agg$ROC_AUC[agg$Model == "Logistic"]
cat(sprintf("Logistic baseline is %.3f ROC-AUC behind the best model, on a %d-patient test set.\n",
            logit_gap, nrow(te1)))
# With n = 111 and one dominant near-linear signal (admission oxygen),
# a test set this size is noisy; read the ranking with that caveat.

# ---- Interpretation: permutation importance, partial dependence, SHAP ----
# Permutation importance: for each predictor, shuffle its column in the
# held-out test set, re-score the model's predictions on that shuffled
# set, and record how far ROC-AUC drops from the unshuffled baseline,
# averaged over repeated shuffles. This calls only a model's predict()
# and a scoring function, so it works on any fitted model and is not
# specific to a random forest's own built-in importance measure.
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
set.seed(2024)
Xte1 <- as.matrix(te1[, X_cols])
imp <- permutation_importance(
  function(Xnew) predict(rf1, as.data.frame(Xnew))$predictions[, "yes"],
  Xte1, te1$sev, function(pred, truth) roc_auc(truth, pred))
ggplot(data.frame(var = names(imp), imp = as.numeric(imp)), aes(reorder(var, imp), imp)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(x = NULL, y = "Drop in test ROC-AUC when shuffled", title = "Permutation importance") +
  theme_minimal(base_size = 11)
cat("Importance order (highest first):", paste(names(imp), collapse = " > "), "\n")

# Partial dependence of predicted P(severe) on O2 and temperature: for
# each grid value we substitute it into every training row and average
# the predicted probability, instead of predicting once at the other
# predictors' mean or mode.
pdp_curve <- function(model, var, grid) {
  sapply(grid, function(v) {
    nd <- tr1[, X_cols]; nd[[var]] <- v
    mean(predict(model, nd)$predictions[, "yes"])
  })
}
o2_grid <- seq(min(tr1$o2L), quantile(tr1$o2L, .98), length.out = 60)
temp_grid <- seq(quantile(tr1$temp, .02), quantile(tr1$temp, .98), length.out = 60)
pdp <- rbind(data.frame(x = o2_grid, phat = pdp_curve(rf1, "o2L", o2_grid), var = "o2L"),
             data.frame(x = temp_grid, phat = pdp_curve(rf1, "temp", temp_grid), var = "temp"))
ggplot(pdp, aes(x, phat)) + geom_line(color = "firebrick", linewidth = 1) +
  facet_wrap(~var, scales = "free_x",
             labeller = as_labeller(c(o2L = "Supplemental O2 (L/min)", temp = "Admit temp (F)"))) +
  labs(x = NULL, y = "Average predicted P(severe)") +
  theme_minimal(base_size = 11)

# Two-dimensional partial dependence: admission oxygen and temperature
# together, to check whether the forest learns a joint effect instead of
# two separate additive ones. We sweep both predictors over a grid,
# substitute each pair of values into every training row, and average
# the predicted probability, the same averaging as above but over two
# predictors at once.
o2_grid2 <- seq(min(tr1$o2L), quantile(tr1$o2L, .98), length.out = 25)
temp_grid2 <- seq(quantile(tr1$temp, .02), quantile(tr1$temp, .98), length.out = 25)
pdp2d <- expand.grid(o2L = o2_grid2, temp = temp_grid2)
pdp2d$phat <- mapply(function(o2, tp) {
  nd <- tr1[, X_cols]; nd$o2L <- o2; nd$temp <- tp
  mean(predict(rf1, nd)$predictions[, "yes"])
}, pdp2d$o2L, pdp2d$temp)
ggplot(pdp2d, aes(o2L, temp, fill = phat)) +
  geom_tile() +
  scale_fill_viridis_c(name = "Average\nP(severe)") +
  labs(x = "Supplemental O2 (L/min)", y = "Admit temp (F)",
       title = "Two-dimensional partial dependence: O2 x temperature") +
  theme_minimal(base_size = 11)
# Predicted risk rises sharply once admission oxygen crosses about 3-4
# L/min, at every admission temperature. A band of elevated risk near an
# admission temperature of 99 degrees reaches its highest values only
# once oxygen is above that same 3-4 L/min boundary: the two predictors
# interact instead of acting additively.

# SHAP for the training-set boosting model: each patient's predicted
# log-odds decomposes into one additive contribution per predictor.
shap <- predict(xgb1, dtr, predcontrib = TRUE)[, X_cols]
shap_top <- colnames(shap)[which.max(colMeans(abs(shap)))]
cat("Predictor with the largest mean |SHAP| contribution:", shap_top, "\n")
# Permutation importance and SHAP need not agree on the top predictor:
# they ask different questions (overall importance vs. a patient-by-
# patient additive decomposition), and both run in the direction the
# published odds ratios predict.

# ---- Takeaway ----
# The published logistic model reproduces exactly. On this small cohort,
# the classic learners above are not clearly better than the logistic
# GLM on the held-out test set (see the ROC-AUC gap printed above): the
# strongest signal, admission oxygen, is close to linear on the log-odds
# scale, so flexible boundaries mostly add variance. What the learners
# add here is interpretation and a robustness check on which predictors
# matter. It does not add a gain in predictive accuracy here, which makes
# this tutorial a useful contrast with gibler_braithwaite and
# lyon_malik_policing, where the flexible learners do win on accuracy.

# ---- Independent exercises (each about 10 minutes) ----

# 1. Why k-NN needs scaling. Re-run the k-selection code with o2L and
#    temp left in raw units (skip scale_train()) and compare the chosen
#    k and its test-set ROC-AUC with the standardized version above.

# 2. Tree depth on a small sample. Refit the rpart tree with cp = 0.001
#    (deeper) and compare its test-set ROC-AUC with the cp = 0.01 tree.
#    Does the deeper tree overfit 111 patients?

# 3. Partial dependence for a binary predictor. Use pdp_curve() with rf1
#    for iddm, with grid = c(0, 1). What two numbers does partial
#    dependence reduce to for a binary predictor?
