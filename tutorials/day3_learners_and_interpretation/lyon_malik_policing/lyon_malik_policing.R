# Reproduce-then-extend: ethnicity and trust in the police (Lyon & Malik)
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 3: kNN, SVM, multi-learner comparison, and interpretation

library(haven)
library(dplyr)
library(lmtest)
library(rpart)
library(rpart.plot)
library(glmnet)
library(ranger)
library(xgboost)
library(e1071)
library(kknn)
library(ggplot2)

options(width = 80)
set.seed(2111)

# ---- The study ----
# Lyon, N. & Malik, M. (2024). "Ethnicity and Policing in the Global
# South: Descriptive Representation and Expectations of Police Bias."
# Comparative Political Studies 57(9): 1509-1543. Harvard CPS Dataverse
# doi:10.7910/DVN/MVCQXU. A face-to-face survey in Karachi, Pakistan;
# Table 1 regresses trust in the police (1-5) on respondent
# characteristics, Model 2 (OLS, cluster-robust SEs on the primary
# sampling unit, psu), on the three-group experimental sample (Muhajir,
# Pashtun, Sindhi):
#   police_trust ~ under30 + non_sindhi + education + years_lived +
#                  total_crimes + male
#
# We reproduce this regression, then run the classic supervised-learner
# tour on the same outcome and predictors: a decision tree, random
# forest, gradient boosting, support-vector machines, and k-nearest
# neighbours, compared on one held-out test set, then interpreted with
# permutation importance, partial dependence, and SHAP.

sav_tmp <- tempfile(fileext = ".sav")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/lyon_malik_policing/data/LyonMalik_Raw_Data.sav",
  sav_tmp, mode = "wb", quiet = TRUE)
raw <- read_sav(sav_tmp)
# Local alternative when working offline from the zip:
# raw <- read_sav("data/LyonMalik_Raw_Data.sav")
raw <- suppressWarnings(as.data.frame(lapply(raw, as.numeric)))

# Cleaning matches the authors' own Cleaning_Script.R recodes.
d <- raw %>% mutate(
  ethnicity = case_when(
    d5 %in% 1:4 ~ "Muhajir", d5 == 5 ~ "Punjabi", d5 == 6 ~ "Sindhi",
    d5 == 7 ~ "Balochi", d5 == 9 ~ "Pashtun", d5 %in% c(8, 10, 11) ~ "Others"),
  non_sindhi = ifelse(ethnicity == "Sindhi", 0, 1),
  police_trust = ifelse(q15_4 %in% c(98, 99), NA, q15_4),
  psu = as.factor(M3), age = ifelse(d1 %in% c(98, 99), NA, d1),
  under30 = ifelse(age <= 30, 1, 0), years_lived = d2_y,
  education = ifelse(d4 %in% c(98, 99), NA, d4),
  male = ifelse(d9 == 1, 1, 0), total_crimes = Count_Q4)
exp_sample <- subset(d, ethnicity %in% c("Muhajir", "Pashtun", "Sindhi"))
model_vars <- c("police_trust", "under30", "non_sindhi", "education",
                 "years_lived", "total_crimes", "male")
ml <- exp_sample[complete.cases(exp_sample[, c(model_vars, "psu")]), ]
ml_dat <- ml[, model_vars]
N <- nrow(ml_dat)
cat(sprintf("Analysis sample: %d respondents (%d PSUs)\n", N, nlevels(droplevels(ml$psu))))

# Trust is low and floor-heavy: the most common rating is the minimum.
cat(sprintf("Share at floor (1): %.0f%%, mean trust: %.2f\n",
            100 * mean(ml_dat$police_trust == 1), mean(ml_dat$police_trust)))

# The paper's main ethnicity gap is visible in the raw means below, and
# years lived at the current residence shows a non-monotone pattern
# against trust that a straight-line OLS slope cannot capture.
eth_means <- tapply(ml_dat$police_trust, ml$ethnicity, mean)
cat(sprintf("Mean trust: Sindhi %.2f, Muhajir %.2f, Pashtun %.2f\n",
            eth_means["Sindhi"], eth_means["Muhajir"], eth_means["Pashtun"]))
ggplot(ml_dat, aes(years_lived, police_trust)) +
  geom_jitter(height = 0.15, width = 0, alpha = 0.2, size = 0.7) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "firebrick") +
  labs(x = "Years lived at residence", y = "police_trust") +
  theme_minimal(base_size = 11)

# ---- Reproduction of the published regression ----
# The authors use estimatr::lm_robust(..., clusters = psu), whose default
# is CR2 (Bell-McCaffrey) cluster-robust variance; OLS point estimates do
# not depend on the variance estimator, so we reproduce those with lm()
# and reproduce the CR2 SEs with a hand-coded Bell-McCaffrey estimator.
vcov_cr2 <- function(m, cluster) {
  x_mat <- model.matrix(m); u <- residuals(m)
  xtx_inv <- solve(crossprod(x_mat)); cl <- droplevels(as.factor(cluster))
  meat <- matrix(0, ncol(x_mat), ncol(x_mat))
  for (g in levels(cl)) {
    idx <- which(cl == g); xg <- x_mat[idx, , drop = FALSE]
    hg <- xg %*% xtx_inv %*% t(xg)
    m_g <- diag(length(idx)) - hg
    eg <- eigen(m_g, symmetric = TRUE); ev <- pmax(eg$values, 1e-10)
    a_g <- eg$vectors %*% diag(1 / sqrt(ev), length(idx)) %*% t(eg$vectors)
    sc <- t(xg) %*% (a_g %*% u[idx])
    meat <- meat + sc %*% t(sc)
  }
  xtx_inv %*% meat %*% xtx_inv
}
f2 <- police_trust ~ under30 + non_sindhi + education + years_lived + total_crimes + male
m2 <- lm(f2, data = ml)
ct2 <- coeftest(m2, vcov = vcov_cr2(m2, ml$psu))
published <- c(`(Intercept)` = 3.848, under30 = -0.554, non_sindhi = -0.777,
                education = 0.023, years_lived = -0.013, total_crimes = -0.004, male = -0.649)
published_se <- c(`(Intercept)` = 0.356, under30 = 0.103, non_sindhi = 0.172,
                   education = 0.057, years_lived = 0.007, total_crimes = 0.075, male = 0.268)
terms <- names(published)
data.frame(Term = terms, Published_b = published, Reproduced_b = round(ct2[terms, "Estimate"], 3),
           Published_SE = published_se, Reproduced_SE = round(ct2[terms, "Std. Error"], 3))
stopifnot(max(abs(round(ct2[terms, "Estimate"], 3) - published)) < 0.0015)
# Coefficients and CR2 SEs match the published Model 2: younger and
# non-Sindhi respondents, and men, report substantially lower trust.

# ---- The common ML setup: one train/test protocol for every learner ----
X <- as.matrix(ml_dat[, -1]); y <- ml_dat$police_trust
rmse <- function(a, b) sqrt(mean((a - b)^2))
r2   <- function(pred, truth) 1 - sum((truth - pred)^2) / sum((truth - mean(truth))^2)
train_idx <- sample(seq_len(N), size = floor(0.75 * N))
test_idx  <- setdiff(seq_len(N), train_idx)
Xtr <- X[train_idx, ]; ytr <- y[train_idx]
Xte <- X[test_idx, ];  yte <- y[test_idx]
dtr <- data.frame(police_trust = ytr, Xtr)
dte <- data.frame(police_trust = yte, Xte)
# Standardized copies for the distance-based learners (SVM, kNN), using
# training-set means and SDs only.
ctr <- colMeans(Xtr); sdtr <- apply(Xtr, 2, sd)
Ztr <- scale(Xtr, center = ctr, scale = sdtr)
Zte <- scale(Xte, center = ctr, scale = sdtr)
cat(sprintf("Training rows: %d, test rows: %d\n", length(train_idx), length(test_idx)))

ols_tr <- lm(police_trust ~ ., data = dtr)
ols_pred <- predict(ols_tr, dte)
ols_rmse <- rmse(ols_pred, yte); ols_r2 <- r2(ols_pred, yte)
null_rmse <- rmse(mean(ytr), yte)
cv_ridge <- cv.glmnet(Xtr, ytr, alpha = 0)
cv_lasso <- cv.glmnet(Xtr, ytr, alpha = 1)
ridge_pred <- as.numeric(predict(cv_ridge, Xte, s = "lambda.min"))
lasso_pred <- as.numeric(predict(cv_lasso, Xte, s = "lambda.min"))
ridge_rmse <- rmse(ridge_pred, yte); ridge_r2 <- r2(ridge_pred, yte)
lasso_rmse <- rmse(lasso_pred, yte); lasso_r2 <- r2(lasso_pred, yte)

# ---- A decision tree (rpart) ----
# A tree splits the predictor space into rectangular regions, choosing at
# each node the predictor and threshold that most reduces within-node
# variance. We prune to the complexity parameter chosen by the tree's own
# internal cross-validation.
tree_full <- rpart(police_trust ~ ., data = dtr, method = "anova",
                    control = rpart.control(cp = 0.001, minbucket = 15, xval = 10))
cp_tab <- tree_full$cptable
tree <- prune(tree_full, cp = cp_tab[which.min(cp_tab[, "xerror"]), "CP"])
rpart.plot(tree, type = 2, extra = 101, box.palette = "Greens",
           main = "Pruned regression tree for police_trust")
tree_pred <- predict(tree, dte)
tree_rmse <- rmse(tree_pred, yte); tree_r2 <- r2(tree_pred, yte)
# The top splits recover the same demographic story as OLS (ethnicity,
# age, tenure), but as subgroup thresholds instead of additive slopes,
# and can weight a predictor differently across subgroups, an
# interaction the additive OLS cannot represent. A single tree is
# high-variance, which motivates the ensembles below.

# ---- A random forest (ranger) ----
rf <- ranger(police_trust ~ ., data = dtr, num.trees = 1000, mtry = 3,
             min.node.size = 5, importance = "permutation")
rf_pred <- predict(rf, dte)$predictions
rf_rmse <- rmse(rf_pred, yte); rf_r2 <- r2(rf_pred, yte)

# ---- Gradient boosting (xgboost) ----
dtrain <- xgb.DMatrix(data = Xtr, label = ytr)
dtest  <- xgb.DMatrix(data = Xte, label = yte)
params <- list(objective = "reg:squarederror", eta = 0.05, max_depth = 3,
                subsample = 0.8, colsample_bytree = 0.8)
xcv <- xgb.cv(params = params, data = dtrain, nrounds = 400, nfold = 5,
              early_stopping_rounds = 20, verbose = 0)
# xgboost 3.x moved the CV-optimal round to $early_stop$best_iteration.
best_nrounds <- if (!is.null(xcv$best_iteration)) xcv$best_iteration else xcv$early_stop$best_iteration
xgb_fit <- xgb.train(params = params, data = dtrain, nrounds = best_nrounds, verbose = 0)
xgb_pred <- predict(xgb_fit, dtest)
xgb_rmse <- rmse(xgb_pred, yte); xgb_r2 <- r2(xgb_pred, yte)

# ---- Support-vector machines (e1071), RBF and linear kernels ----
# An SVM fits the flattest surface that keeps most residuals inside an
# epsilon-tube, penalized by cost C; an RBF kernel lets that surface
# bend, while a linear kernel cannot. Comparing the two isolates whether
# curvature is real: if RBF beats linear, it is; if they tie, a linear
# surface was adequate. Both costs (and the RBF bandwidth) are tuned by
# CV on the training set.
Ztr_df <- data.frame(police_trust = ytr, Ztr)
svm_rbf <- tune(svm, police_trust ~ ., data = Ztr_df, kernel = "radial",
                 ranges = list(cost = c(0.25, 0.5, 1, 2, 4, 8), gamma = c(0.05, 0.1, 0.2, 0.5)))$best.model
svm_lin <- tune(svm, police_trust ~ ., data = Ztr_df, kernel = "linear",
                 ranges = list(cost = c(0.25, 0.5, 1, 2, 4, 8)))$best.model
rbf_pred <- predict(svm_rbf, data.frame(Zte)); lin_pred <- predict(svm_lin, data.frame(Zte))
rbf_rmse <- rmse(rbf_pred, yte); rbf_r2 <- r2(rbf_pred, yte)
lin_rmse <- rmse(lin_pred, yte); lin_r2 <- r2(lin_pred, yte)

# ---- k-nearest neighbours, k chosen by CV ----
k_grid <- seq(3, 41, by = 2)
k_folds <- 5
kfold <- sample(rep(1:k_folds, length.out = length(ytr)))
cv_by_k <- sapply(k_grid, function(kk) {
  mean(sapply(1:k_folds, function(f) {
    itr <- kfold != f; ite <- kfold == f
    fit <- kknn(police_trust ~ ., train = Ztr_df[itr, ], test = Ztr_df[ite, ],
                k = kk, kernel = "rectangular")
    rmse(fit$fitted.values, ytr[ite])
  }))
})
best_k <- k_grid[which.min(cv_by_k)]
ggplot(data.frame(k = k_grid, cv = cv_by_k), aes(k, cv)) +
  geom_line() + geom_point() +
  geom_vline(xintercept = best_k, linetype = 2, colour = "firebrick") +
  labs(x = "k (neighbours)", y = "5-fold CV RMSE",
       title = sprintf("k-NN validation curve (chosen k = %d)", best_k)) +
  theme_minimal(base_size = 11)
knn_fit <- kknn(police_trust ~ ., train = Ztr_df, test = data.frame(police_trust = yte, Zte),
                 k = best_k, kernel = "rectangular")
knn_pred <- knn_fit$fitted.values
knn_rmse <- rmse(knn_pred, yte); knn_r2 <- r2(knn_pred, yte)

# ---- Model comparison on the held-out test set ----
comp <- data.frame(
  Model = c("Null (mean)", "OLS", "Ridge", "Lasso", "Tree", "Random forest",
            "XGBoost", "SVM (RBF)", "SVM (linear)", sprintf("k-NN (k=%d)", best_k)),
  RMSE = c(null_rmse, ols_rmse, ridge_rmse, lasso_rmse, tree_rmse, rf_rmse,
           xgb_rmse, rbf_rmse, lin_rmse, knn_rmse),
  R2 = c(NA, ols_r2, ridge_r2, lasso_r2, tree_r2, rf_r2, xgb_r2, rbf_r2, lin_r2, knn_r2))
comp[order(comp$RMSE), ]
cat(sprintf("Random forest vs. OLS: RMSE change %+.1f%%, R2 %.3f vs. %.3f\n",
            100 * (rf_rmse - ols_rmse) / ols_rmse, ols_r2, rf_r2))
plt <- comp[comp$Model != "Null (mean)", ]
plt$Model <- factor(plt$Model, levels = plt$Model[order(plt$RMSE, decreasing = TRUE)])
ggplot(plt, aes(Model, RMSE)) +
  geom_col(fill = "grey35") +
  geom_hline(yintercept = ols_rmse, linetype = 2, colour = "firebrick") +
  coord_flip(ylim = c(0, max(plt$RMSE) * 1.05)) +
  labs(x = NULL, y = "Test-set RMSE (dashed = OLS)") +
  theme_minimal(base_size = 10)
# k-NN and the random forest, the two most local learners, beat the
# reproduced OLS's RMSE by the widest margin; boosting and the linear SVM
# also edge past that RMSE, while the single tree and the RBF-kernel SVM
# land below OLS. Ridge and lasso land close to OLS: with six weakly
# collinear predictors there is little for a penalty to buy, so any gain
# has to come from functional form. That is where the local and ensemble
# learners have an edge: curvature in predictors such as years_lived that
# the additive linear model assumes away.

# ---- Interpretation: permutation importance, partial dependence, SHAP ----
# Permutation importance: for each predictor, shuffle its column in the
# held-out test set, re-score the model's predictions on that shuffled
# set, and record how far R^2 drops from the unshuffled baseline,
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
set.seed(2111)
imp <- permutation_importance(function(Xnew) predict(rf, data.frame(Xnew))$predictions, Xte, yte, r2)
cat("Permutation importance order (highest first):", paste(names(imp), collapse = " > "), "\n")
imp_df <- data.frame(var = factor(names(imp), levels = rev(names(imp))), imp = as.numeric(imp))
pd_grid <- seq(min(dtr$years_lived), quantile(dtr$years_lived, 0.98), length.out = 40)
pd_val <- sapply(pd_grid, function(v) {
  nd <- dtr; nd$years_lived <- v
  mean(predict(rf, nd)$predictions)
})
pd_df <- data.frame(years_lived = pd_grid, yhat = pd_val)
p1 <- ggplot(imp_df, aes(var, imp)) +
  geom_col(fill = "grey30") + coord_flip() +
  labs(x = NULL, y = "Drop in test R-squared when shuffled", title = "Permutation importance") +
  theme_minimal(base_size = 10)
p2 <- ggplot(pd_df, aes(years_lived, yhat)) +
  geom_line(linewidth = 1) +
  labs(x = "Years lived at residence", y = "Predicted trust", title = "Partial dependence") +
  theme_minimal(base_size = 10)
print(p1); print(p2)
# The random forest leans heavily on male and years_lived, reordering the
# OLS story: OLS's largest-magnitude coefficients belong to non_sindhi
# and male, with under30 close behind. OLS enters years_lived as a single
# slope of -0.013 (SE 0.007), but its partial dependence instead rises
# over the first several years of residence, peaks around 7-8 years, then
# declines with a dip around 25 years before recovering partway. The
# additive linear model has no way to represent that rise-then-decline
# shape, and it is what the ensembles use to edge past OLS.

# Two-dimensional partial dependence: years lived at residence and
# education together, to check whether the forest learns a joint effect
# instead of two separate additive ones. We sweep both predictors over a
# grid, substitute each pair of values into every training row, and
# average the predicted trust, the same averaging as above but over two
# predictors at once.
yl_grid <- seq(min(dtr$years_lived), quantile(dtr$years_lived, 0.98), length.out = 25)
ed_grid <- seq(min(dtr$education), max(dtr$education), length.out = 25)
pdp2d <- expand.grid(years_lived = yl_grid, education = ed_grid)
pdp2d$yhat <- mapply(function(yl, ed) {
  nd <- dtr; nd$years_lived <- yl; nd$education <- ed
  mean(predict(rf, nd)$predictions)
}, pdp2d$years_lived, pdp2d$education)
ggplot(pdp2d, aes(years_lived, education, fill = yhat)) +
  geom_tile() +
  scale_fill_viridis_c(name = "Predicted\ntrust") +
  labs(x = "Years lived at residence", y = "Education",
       title = "Two-dimensional partial dependence: years lived x education") +
  theme_minimal(base_size = 10)
# Predicted trust peaks highest, near 3.2, around 10 years of residence
# combined with low-to-moderate education, and falls lowest, near 1.9,
# around 25 years of residence combined with moderate-to-high education.
# The years-lived curve's peak and dip are not the same size at every
# education level, so the two predictors interact instead of acting
# additively.

shap <- predict(xgb_fit, dtrain, predcontrib = TRUE)
shap <- shap[, colnames(Xtr)]
shap_df <- do.call(rbind, lapply(colnames(Xtr), function(v) {
  val <- Xtr[, v]
  data.frame(var = v, shap = shap[, v], sval = (val - min(val)) / (max(val) - min(val)))
}))
shap_df$var <- factor(shap_df$var, levels = names(sort(colMeans(abs(shap)))))
p3 <- ggplot(shap_df, aes(shap, var, colour = sval)) +
  geom_jitter(height = 0.22, width = 0, size = 0.7, alpha = 0.5) +
  scale_colour_gradient(low = "steelblue", high = "firebrick", breaks = c(0, 1),
                        labels = c("low", "high"), name = "value") +
  geom_vline(xintercept = 0, linetype = 3) +
  labs(x = "SHAP contribution to predicted trust", y = NULL, title = "SHAP summary") +
  theme_minimal(base_size = 10)
p4 <- ggplot(data.frame(x = Xtr[, "years_lived"], s = shap[, "years_lived"]), aes(x, s)) +
  geom_point(alpha = 0.35, size = 0.8, colour = "#6a3d9a") +
  geom_smooth(se = FALSE, colour = "#e31a1c", linewidth = 0.9, method = "loess", formula = y ~ x) +
  geom_hline(yintercept = 0, linetype = 3) +
  labs(x = "Years lived", y = "SHAP value", title = "SHAP dependence: years_lived") +
  theme_minimal(base_size = 10)
print(p3); print(p4)
# SHAP retells the same importance story respondent by respondent, and
# its years_lived dependence traces the same rise-then-decline shape as
# the partial-dependence curve above, the per-respondent counterpart of
# that curvature.

# ---- Takeaway ----
# The published OLS reproduces exactly, and the ethnicity, age, and sex
# gaps the paper reports hold up. k-NN and the random forest nonetheless
# beat OLS on held-out RMSE, and the gain traces to years_lived: its
# effect on trust rises, peaks near 7-8 years of residence, and declines
# with a dip around 25 years. OLS has no additive linear term that can
# represent that shape, and both partial dependence and SHAP recover it
# the same way.

# ---- Independent exercises (each about 10 minutes) ----

# 1. A second partial-dependence curve. Reuse the pd_grid/pd_val pattern
#    with the training-set forest rf to sweep education instead of
#    years_lived. Is its shape closer to the straight line the OLS
#    assumes?

# 2. Two importance definitions. Refit rf (same training data) with
#    importance = "impurity" and compare the top three predictors with
#    the permutation ranking. Do the two definitions agree?

# 3. k and the bias-variance tradeoff. Re-score k-NN at k = 5 and k = 50
#    and compare test RMSE. Does k = 5 overfit to its few neighbours, or
#    does k = 50 underfit by averaging over too broad a neighbourhood?
