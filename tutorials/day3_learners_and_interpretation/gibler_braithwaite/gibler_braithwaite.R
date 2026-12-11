# Reproduce-then-extend: fatal militarized disputes (Gibler & Braithwaite)
# Intro to Machine Learning, Bruce A. Desmarais
# Day 3: machine learning methods for prediction and their interpretation
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

library(glmnet)    # elastic net / lasso / ridge
library(ranger)     # random forests
library(xgboost)    # gradient boosting
library(PRROC)      # precision-recall / ROC curves
library(ggplot2)    # EDA plots
library(dplyr)      # EDA wrangling
library(tidyr)      # reshaping for plots
library(knitr)      # summary tables
library(e1071)      # skewness / kurtosis
library(patchwork)  # compose EDA panels

options(width = 80)

# ---- Background ----
# Gibler and Braithwaite ask why a small fraction of militarized interstate
# disputes escalate to fatalities while most end without deaths, and point to
# geography as the key driver. They fit a logistic regression of whether a
# dispute turns fatal on dyadic characteristics: contiguity, whether the
# dispute is over territory, the balance of military capabilities, alliances,
# and joint democracy. Their main conclusion is that geography and stakes
# drive lethal escalation: contiguous states and territorial disputes are far
# more likely to produce fatalities, and joint democracy dampens escalation.
#
# Published study: Gibler, D. M. & Braithwaite, A., "Hostile Contiguous
# States" (Harvard Dataverse doi:10.7910/DVN/HQLOOJ). This is a binary-
# response regression for whether a dyadic militarized dispute becomes
# fatal, on dyadic predictors. This is interstate conflict, which is distinct
# from the civil-war cases used elsewhere in the course. Fatal disputes are
# rare (about 1.3% of the sample), so we score models by AUC-PR below instead
# of accuracy.

# ---- Data and codebook ----
# Unit of analysis: a militarized interstate dispute-dyad; n = 20,263 disputes,
# about 1.3% fatal.
#
# Variable          Definition
# fatal             1 if the militarized dispute produced at least one battle
#                   death (the outcome)
# lowdem            lower of the two states' Polity democracy scores
#                   (weakest-link)
# terr500k10yr      1 if the dispute is over territory
# defense           1 if the two states share a defensive alliance
# caprat            national-capability ratio (stronger to weaker state, CINC)
# contig            1 if the states are geographically contiguous
# peaceyears        years since the dyad's previous dispute
# spline1-spline3   cubic-spline bases for peace-years (temporal dependence)
# interaction4,     constructed interaction terms from the published
# pnbdem_low        specification

# ---- Descriptive analysis ----

# Read the rare-event subsample used for the machine-learning comparison.
d <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/gibler_braithwaite/data/gb20.csv")
# Local alternative when working offline from the zip:
# d <- read.csv("data/gb20.csv")

preds <- setdiff(names(d), "fatal")
preds <- preds[sapply(d[preds], function(x) length(unique(x)) > 1)]
clean <- function(v) gsub("[._]+", " ", v)   # tidy names for plots

# ---- Dataset and provenance ----
# One row is a militarized interstate dispute-dyad, a pair of states involved
# in a militarized dispute. The data ship with the published replication
# package (Gibler & Braithwaite, Harvard Dataverse doi:10.7910/DVN/HQLOOJ) and
# describe the cross-national universe of interstate disputes instead of a
# sample, so there is no sampling frame to correct for.

# Run this and read off the row count, column count, predictor count, number
# of fatal disputes, and whether every row is complete.
c(rows = nrow(d), columns = ncol(d),
  n_predictors = length(preds), n_fatal = sum(d$fatal),
  complete_rows = sum(complete.cases(d)))

# The frame has a binary outcome (fatal) and the predictor columns listed
# above. Only two predictors are indicator (0/1) variables (contig, defense);
# the rest are counts or continuous ratios. A variable dictionary:
#
# Variable       Role       Type       Coding / description
# fatal          outcome    binary     1 if the dispute produced >= 1 battle
#                                      death
# contig         predictor  binary     1 if the two states are geographically
#                                      contiguous
# terr500k10yr   predictor  count      intensity of territorial stakes
# defense        predictor  binary     1 if the dyad shares a defensive
#                                      alliance
# caprat         predictor  ratio      national-capability ratio (CINC), 0-1
# lowdem         predictor  integer    weaker state's Polity democracy score
#                                      (-10 to 10)
# pnbdem_low     predictor  continuous democracy-based interaction term
# interaction4   predictor  integer    constructed interaction from the
#                                      published model
# peaceyears     predictor  count      years since the dyad's previous dispute
# spline1-3      predictor  continuous cubic-spline bases of peaceyears

# ---- The outcome in depth ----
# fatal is a rare binary event. The class-balance table and the base rate
# below are the single most important facts for how we evaluate models.

base_rate <- mean(d$fatal)
data.frame(non_fatal = sum(d$fatal == 0), fatal = sum(d$fatal == 1),
           base_rate = round(base_rate, 4),
           imbalance_ratio = round(sum(d$fatal == 0) / sum(d$fatal == 1), 1))

# Class balance of the fatal-dispute outcome. Fatal disputes are the rare
# positive class.
ggplot(d, aes(factor(fatal, labels = c("non-fatal", "fatal")))) +
  geom_bar(aes(fill = factor(fatal)), width = 0.6, show.legend = FALSE) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3) +
  scale_fill_manual(values = c("grey70", "#1f78b4")) +
  labs(x = NULL, y = "count",
       title = sprintf("Outcome base rate = %.1f%% fatal", 100 * base_rate)) +
  theme_minimal(base_size = 10)

# Look at the plot: only a small share of disputes are fatal, an imbalance of
# about 76 to 1. There is no distribution shape to transform here; the
# modeling concern is the rarity itself. Print the base rate and its
# complement below: a model that predicts "never fatal" would be accurate at
# the rate printed as no_fatal_accuracy, yet it would be useless, so plain
# accuracy is not a meaningful score here. We score every model by AUC-PR
# (area under the precision-recall curve) instead, whose no-skill baseline is
# the base rate and which rewards finding the rare fatal cases.
cat(sprintf("Fatal disputes: %d of %d (%.1f%%)\n", sum(d$fatal), nrow(d), 100 * base_rate))
cat(sprintf("Accuracy of always predicting non-fatal: %.1f%%\n", 100 * (1 - base_rate)))
cat(sprintf("AUC-PR no-skill baseline: %.3f\n", base_rate))

# ---- Univariate predictor distributions ----
# All predictors are numeric, so we summarize them in one table (n, missing,
# moments, quartiles, skew) and then show the faceted distributions. Because
# the spline bases span hundreds of thousands, we round to keep the table
# readable.

psum <- t(sapply(d[preds], function(x) c(
  n = length(x), n_miss = sum(is.na(x)),
  mean = mean(x), sd = sd(x), min = min(x),
  Q1 = quantile(x, .25), median = median(x),
  Q3 = quantile(x, .75), max = max(x), skew = skewness(x))))
kable_ok <- psum
kable_ok[, 3:9] <- signif(kable_ok[, 3:9], 3)
kable_ok[, "skew"] <- round(kable_ok[, "skew"], 2)
kable(kable_ok, caption = "Univariate summary of the predictors.")

# Distributions of the eight substantive predictors (the spline bases are
# left out; they are deterministic transforms of peaceyears). Look for
# right skew and heavy zero mass in the panels below.
show <- setdiff(preds, c("spline1", "spline2", "spline3"))
d %>% select(all_of(show)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "value") %>%
  mutate(var = clean(var)) %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 30, fill = "#1f78b4", colour = "white", linewidth = 0.1) +
  facet_wrap(~ var, scales = "free", ncol = 4) +
  labs(x = NULL, y = "count") +
  theme_minimal(base_size = 9)

# The two indicators are heavily lopsided: print the contiguity and defensive-
# alliance shares below. terr500k10yr, interaction4, and peaceyears have large
# spikes at zero and long right tails (skew 2 to 3). The spline bases are
# extreme, near-collinear transforms of peaceyears (see the collinearity
# block below), which is why they are left out of the panels above.
cat(sprintf("Contiguous dyads: %.0f%%\n", 100 * mean(d$contig)))
cat(sprintf("Dyads with a defensive alliance: %.0f%%\n", 100 * mean(d$defense)))

# ---- Missing-data analysis ----

miss <- data.frame(
  variable = names(d),
  n_missing = colSums(is.na(d)),
  pct_missing = round(100 * colMeans(is.na(d)), 2),
  row.names = NULL)
miss[order(-miss$n_missing), ]

# The replication file is fully complete: the table above should show zero
# missing cells in every column, so every dispute is a complete case. This is
# expected, because the predictors are constructed from coded dyadic
# attributes (contiguity, alliances, capability ratios) that are defined for
# every dispute. The reproduction below needs no imputation or listwise
# deletion, and we do not need to assume a missingness mechanism.

# ---- Bivariate relationships with the outcome ----
# For the two indicators we compare fatal rates across groups; for the
# numeric predictors we report the point-biserial correlation with fatal and
# the standardized mean difference (SMD) between fatal and non-fatal
# disputes.

rate_by <- function(g) c(rate0 = mean(d$fatal[g == 0]),
                         rate1 = mean(d$fatal[g == 1]))
biv_bin <- rbind(
  contiguous = rate_by(d$contig),
  defensive_alliance = rate_by(d$defense),
  territorial = c(mean(d$fatal[d$terr500k10yr == 0]),
                  mean(d$fatal[d$terr500k10yr > 0])))
biv_bin <- cbind(round(biv_bin, 4),
                 rel_risk = round(biv_bin[, 2] / biv_bin[, 1], 1))
kable(biv_bin, col.names = c("rate if 0/none", "rate if 1/any", "relative risk"),
      caption = "Fatal rate split by the key categorical / stakes predictors.")

biv_num <- data.frame(
  r_with_fatal = sapply(d[preds], function(x) cor(x, d$fatal)),
  std_mean_diff = sapply(d[preds],
    function(x) (mean(x[d$fatal == 1]) - mean(x[d$fatal == 0])) / sd(x)))
biv_num <- round(biv_num[order(-abs(biv_num$std_mean_diff)), ], 3)
kable(biv_num, caption = "Marginal association of each predictor with fatality, ranked by |SMD|.")

# Left panel: fatal rate by contiguity. Right panel: peace-years by outcome.
p1 <- d %>% group_by(contig) %>% summarise(rate = mean(fatal)) %>%
  ggplot(aes(factor(contig, labels = c("non-contig", "contiguous")), rate)) +
  geom_col(fill = "#1f78b4", width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * rate)), vjust = -0.3) +
  labs(x = NULL, y = "P(fatal)", title = "Fatal rate by contiguity") +
  theme_minimal(base_size = 9)
p2 <- d %>% mutate(fatal = factor(fatal, labels = c("non-fatal", "fatal"))) %>%
  ggplot(aes(fatal, peaceyears, fill = fatal)) +
  geom_boxplot(show.legend = FALSE, outlier.size = 0.4) +
  scale_fill_manual(values = c("grey70", "#1f78b4")) +
  labs(x = NULL, y = "peace-years", title = "Peace-years by outcome") +
  theme_minimal(base_size = 9)
p1 + p2

# Contiguity dominates every other signal in these plots and tables. Print
# the relative risk below: a dispute between neighboring states is fatal many
# times as often as one between non-neighbors, and contig is by far the
# strongest marginal association. Territorial disputes roughly triple the
# fatal rate, and defensive alliances roughly double it. Fatal disputes also
# have shorter peace-years (a negative SMD): recent conflict predicts renewed
# lethal escalation. These marginals already sketch the escalation logic the
# learners below will formalize.
cat(sprintf("Fatal-rate ratio, contiguous vs non-contiguous: %.0fx\n",
            mean(d$fatal[d$contig == 1]) / mean(d$fatal[d$contig == 0])))

# ---- Multivariate structure and collinearity ----

# Correlation heatmap of the numeric predictors. Look for the three spline
# bases: they should be near-perfectly collinear with peaceyears and with
# each other.
cm <- cor(d[preds])
cm[lower.tri(cm)] <- NA
as.data.frame(cm) %>% mutate(v1 = rownames(cm)) %>%
  pivot_longer(-v1, names_to = "v2", values_to = "r") %>%
  filter(!is.na(r)) %>%
  mutate(v1 = clean(v1), v2 = clean(v2)) %>%
  ggplot(aes(v2, v1, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.3) +
  scale_fill_gradient2(low = "#e31a1c", mid = "white", high = "#1f78b4",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 8) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

vif <- sapply(preds, function(p) {
  r2 <- summary(lm(reformulate(setdiff(preds, p), p), data = d))$r.squared
  1 / (1 - r2)
})
round(sort(vif, decreasing = TRUE), 1)

# The heatmap and the VIFs tell the same story: the three cubic-spline bases
# are near-perfectly collinear (pairwise |r| above 0.99 among themselves and
# 0.94 to 0.96 with peaceyears), giving astronomical VIFs (tens of thousands
# to hundreds of thousands in the printout above). They are, by construction,
# deterministic transforms of peaceyears meant to let a linear logit bend the
# peace-years effect. Beyond that block, the substantive predictors are close
# to orthogonal (all |r| well below 0.7, VIFs around 1 to 2). This matters
# for the modeling that follows: the logit must carry the redundant spline
# block to approximate the nonlinear peace-years decay, while the tree-based
# learners model that curvature directly from peaceyears alone and are
# unbothered by the collinear splines. That is a concrete reason to expect
# them to win on held-out AUC-PR.

# ---- Reproduce the published regression ----
# The gb20.csv frame we modeled above is a rare-event subsample: it keeps all
# 263 fatal disputes but only a 6% random draw of the non-fatal controls
# (base rate inflated from 0.08% to 1.3%) so the machine-learning comparison
# runs on a tractable, less-degenerate class balance. Choice-based
# subsampling like this leaves the story intact but shifts the logit
# intercept and jitters the slopes, so it does not reproduce the paper's
# printed coefficients. To confirm the reproduction against the published
# table we therefore fit the model on the full complete-case sample
# (n = 321,041), exactly as Gibler & Braithwaite did.

full <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/gibler_braithwaite/data/gb_full.csv")
# Local alternative when working offline from the zip:
# full <- read.csv("data/gb_full.csv")

gb_logit <- glm(fatal ~ lowdem + terr500k10yr + interaction4 + defense +
                  caprat + contig + pnbdem_low + peaceyears +
                  spline1 + spline2 + spline3,
                data = full, family = binomial)
round(summary(gb_logit)$coefficients, 4)

# Confirmation against the published table. These coefficients should
# reproduce Gibler & Braithwaite (2013), the full fatal-MID logit (the model
# in the replication log, all 11 covariates, robust SEs clustered on dyad):
# contig = 3.54, terr500k10yr = 0.176, interaction4 = 0.0115, lowdem = -0.069,
# peaceyears = -0.246, intercept = -6.30. Territorial disputes and contiguity
# raise the probability of a fatal escalation, joint democracy (lowdem)
# lowers it, and the joint-democracy by neighborhood-instability interaction
# is positive, matching the published estimates term for term. The
# subsampled d used for the learners below gives the same signs but a
# shifted intercept, as expected under case-control sampling.

# ---- Predictive results: regression vs machine learning ----
# We evaluate honestly: split off a stratified 30% test set, tune each
# learner's hyperparameters by cross-validation on the training set only,
# refit on the full training set, then score each model once on the
# untouched test set by AUC-PR. Nothing about the test set is used for
# fitting or tuning.

X <- as.matrix(d[, preds]); y <- d$fatal
aucpr <- function(p, yt) pr.curve(scores.class0 = p[yt == 1], scores.class1 = p[yt == 0])$auc.integral

set.seed(2026)
te <- c(sample(which(y == 1), round(0.30 * sum(y == 1))),      # stratified 30% test set
        sample(which(y == 0), round(0.30 * sum(y == 0))))
tr <- setdiff(seq_len(nrow(d)), te); yte <- y[te]

# 1. Logistic regression: the published specification, no hyperparameters.
m_logit <- glm(fatal ~ ., data = d[tr, c("fatal", preds)], family = binomial)
test_auc <- c(Logit = aucpr(predict(m_logit, d[te, ], type = "response"), yte))

# 2. Penalized logits (ridge, lasso, elastic net); the penalty lambda is
#    tuned by cross-validation on the training set. Ridge needs an extended
#    lambda path: glmnet's default path for alpha = 0 stops at a fairly large
#    lambda, which silently over-shrinks when n is much larger than p.
m_ridge <- cv.glmnet(X[tr, ], y[tr], alpha = 0,   family = "binomial",
                     lambda.min.ratio = 1e-6)
m_lasso <- cv.glmnet(X[tr, ], y[tr], alpha = 1,   family = "binomial")
m_en    <- cv.glmnet(X[tr, ], y[tr], alpha = 0.5, family = "binomial")
test_auc["Ridge"]      <- aucpr(as.numeric(predict(m_ridge, X[te, ], s = "lambda.min", type = "response")), yte)
test_auc["Lasso"]      <- aucpr(as.numeric(predict(m_lasso, X[te, ], s = "lambda.min", type = "response")), yte)
test_auc["ElasticNet"] <- aucpr(as.numeric(predict(m_en,    X[te, ], s = "lambda.min", type = "response")), yte)

# 3. Random forest: mtry tuned on the training set by out-of-bag AUC-PR.
best_rf <- NULL
for (mt in unique(pmax(1, c(floor(sqrt(ncol(X))), floor(ncol(X) / 3), floor(ncol(X) / 2))))) {
  rf <- ranger(x = X[tr, ], y = factor(y[tr]), num.trees = 800, mtry = mt, probability = TRUE)
  sc <- aucpr(rf$predictions[, "1"], y[tr])          # OOB predictions give a training-only CV estimate
  if (is.null(best_rf) || sc > best_rf$sc) best_rf <- list(mtry = mt, sc = sc)
}
m_rf <- ranger(x = X[tr, ], y = factor(y[tr]), num.trees = 800, mtry = best_rf$mtry, probability = TRUE,
               importance = "permutation")
test_auc["RF"] <- aucpr(predict(m_rf, X[te, ])$predictions[, "1"], yte)

# 4. XGBoost: depth and eta tuned by xgb.cv on the training set; nrounds set
#    by early stopping.
dtrain <- xgb.DMatrix(X[tr, ], label = y[tr])
best <- NULL
for (depth in c(3, 4, 6)) for (eta in c(0.05, 0.1)) {
  xcv <- xgb.cv(params = list(objective = "binary:logistic", max_depth = depth, eta = eta,
                              subsample = 0.9, colsample_bytree = 0.8, eval_metric = "aucpr"),
                data = dtrain, nrounds = 600, nfold = 5,
                early_stopping_rounds = 25, verbose = 0, maximize = TRUE)
  score <- max(xcv$evaluation_log$test_aucpr_mean)
  nr <- if (!is.null(xcv$best_iteration)) xcv$best_iteration else nrow(xcv$evaluation_log)
  if (is.null(best) || score > best$score) best <- list(depth = depth, eta = eta, nrounds = nr, score = score)
}
m_xgb <- xgb.train(params = list(objective = "binary:logistic", max_depth = best$depth, eta = best$eta,
                                 subsample = 0.9, colsample_bytree = 0.8),
                   data = dtrain, nrounds = best$nrounds, verbose = 0)
test_auc["XGBoost"] <- aucpr(predict(m_xgb, X[te, ]), yte)

# Read the held-out AUC-PR for each model below, then the printed gain of the
# best machine-learning model over the published logistic specification.
round(test_auc, 3)
cat(sprintf("Best ML gain over the logistic regression on the held-out test set: +%.3f AUC-PR\n",
            max(test_auc[-1]) - test_auc["Logit"]))

# Held-out test-set AUC-PR by model (higher is better). Grey is the published
# logistic regression; blue marks the best machine-learning model.
par(mar = c(4, 4, 2.5, 1))
cols <- c("grey70", rep("#a6cee3", length(test_auc) - 1)); cols[which.max(test_auc[-1]) + 1] <- "#1f78b4"
bp <- barplot(test_auc, col = cols, ylim = c(0, 1.12), ylab = "AUC-PR", cex.names = 0.8,
              main = "Militarized disputes: held-out test AUC-PR by model")
text(bp, test_auc, sprintf("%.3f", test_auc), pos = 3, cex = 0.85)

# The tree ensembles lift AUC-PR over the additive logit by capturing
# interactions among contiguity, power asymmetry, democracy, and recent
# peace. The penalized logits add nothing here: with about 14,000 training
# dyads and only 11 predictors, cross-validation drives the penalty
# essentially to zero, so lasso and elastic net ride the plain logit. That
# is Day 2's regularization lesson run in reverse, where regularization pays
# off only when the predictor count is large relative to the sample. Ridge
# sits a touch lower still, because the near-collinear peace-years spline
# block resists ridge's grouped shrinkage. Note the lambda.min.ratio argument
# above: glmnet's default ridge path stops at a fairly large lambda, and
# without extending it ridge is silently over-shrunk.

# ---- Interpreting the model: importance, SHAP, and partial dependence ----
# We interpret the same models we tuned and fit on the training set above
# (m_rf, m_xgb); there is no refitting on the full data, so the held-out
# test set plays no role in this section either.

Xtr  <- X[tr, ]
shap <- predict(m_xgb, Xtr, predcontrib = TRUE)   # last column is the model bias
shap <- shap[, colnames(X)]                        # drop the BIAS column

# Permutation importance (left) and SHAP importance (right).
par(mfrow = c(1, 2), mar = c(4, 7, 2.5, 1))
imp_rf <- tail(sort(m_rf$variable.importance), 8)
barplot(imp_rf, horiz = TRUE, las = 1, names.arg = clean(names(imp_rf)), cex.names = 0.8,
        col = "#33a02c", main = "RF importance", xlab = "permutation importance")
imp_sh <- tail(sort(colMeans(abs(shap))), 8)
barplot(imp_sh, horiz = TRUE, las = 1, names.arg = clean(names(imp_sh)), cex.names = 0.8,
        col = "#6a3d9a", main = "SHAP importance", xlab = "mean(|SHAP|)")

# SHAP summary. Each point is one dispute; the x position is its SHAP
# contribution to the log-odds of a fatal outcome, and color marks the
# variable's value (blue low, red high).
top <- names(sort(colMeans(abs(shap)), decreasing = TRUE))[1:8]
set.seed(1); s <- sample(nrow(shap), min(600, nrow(shap)))
par(mar = c(4, 7, 2.5, 1))
plot(NA, xlim = range(shap[, top]), ylim = c(0.5, length(top) + 0.5), yaxt = "n",
     xlab = "SHAP value (log-odds of fatal)", ylab = "", main = "SHAP summary")
abline(v = 0, col = "grey70"); axis(2, seq_along(top), clean(rev(top)), las = 1, cex.axis = 0.75)
for (i in seq_along(top)) {
  v <- rev(top)[i]
  val <- (Xtr[s, v] - min(Xtr[, v])) / (max(Xtr[, v]) - min(Xtr[, v]))
  points(shap[s, v], i + runif(length(s), -0.25, 0.25), pch = 16, cex = 0.5,
         col = rgb(val, 0.15, 1 - val, 0.45))
}
legend("topright", c("high value", "low value"), pch = 16,
       col = c(rgb(1, .15, 0, .8), rgb(0, .15, 1, .8)), bty = "n", cex = 0.7)

# Interpreting the relationships: SHAP makes the escalation logic explicit.
# Contiguity dominates; disputes between neighboring states carry large
# positive SHAP, the single strongest driver in the plots above. Peace-years
# are protective, and a larger capability ratio (power asymmetry) together
# with lower joint democracy pushes risk up. Fatal escalation concentrates
# among contiguous, power-asymmetric, non-democratic dyads with little
# recent peace.

# Partial dependence (left) and SHAP dependence (right) for peace-years.
par(mfrow = c(1, 2), mar = c(4, 4.2, 2.5, 1))
grid <- seq(quantile(Xtr[, "peaceyears"], .02), quantile(Xtr[, "peaceyears"], .98), length.out = 50)
nd <- matrix(apply(Xtr, 2, median), nrow = 50, ncol = ncol(X), byrow = TRUE, dimnames = list(NULL, colnames(X)))
nd[, "peaceyears"] <- grid
plot(grid, predict(m_rf, nd)$predictions[, "1"], type = "l", lwd = 2.5, col = "#1f78b4",
     xlab = "peaceyears", ylab = "P(fatal)", main = "Partial dependence")
plot(Xtr[s, "peaceyears"], shap[s, "peaceyears"], pch = 16, col = rgb(.42, .24, .60, .3),
     xlab = "peaceyears", ylab = "SHAP value", main = "SHAP dependence")
lines(lowess(Xtr[, "peaceyears"], shap[, "peaceyears"], f = 0.5), col = "#e31a1c", lwd = 2.5)
abline(h = 0, lty = 2, col = "grey60")

# Peace-years act nonlinearly in both panels: risk falls fastest in the first
# years after a dispute and then flattens. The linear logit, even with its
# peace-year splines, only crudely approximates this decay, and the trees
# capture it directly.

# ---- Takeaway ----
# Escalation to fatality depends on interactions among contiguity, power
# asymmetry, democracy, and recent peace that a linear logit cannot fully
# represent. Boosting captures them for a precision-recall gain, and SHAP
# reads the drivers back out, extending the regression-to-machine-learning
# result to interstate conflict.

# ---- Independent exercises (each about 10 minutes) ----

# 1. Read a second SHAP plot. Produce a SHAP dependence plot for one
#    predictor other than the top-ranked one (reuse the plotting code
#    above). Is its shape linear, threshold-like, or interactive, and could
#    the published logit have represented that shape?



# 2. Perturb the forest. Refit the random forest with mtry = 2 (instead of
#    the tuned best_rf$mtry) and recompute its test AUC-PR with aucpr().
#    Does the ranking of the learners change?



# 3. Tree depth and interactions. The slides explain that boosted trees
#    capture interactions through depth. Refit XGBoost with max_depth = 1
#    (stumps, so no interactions are possible), keeping the other tuned
#    settings and nrounds = best$nrounds, and recompute test AUC-PR with
#    aucpr(). How much of the boosting gain over the logit disappears when
#    interactions are ruled out?

