# Gerber, Green & Larimer (2008), Social Pressure and Voter Turnout:
# Evidence from a Large-Scale Field Experiment
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 1: model evaluation

options(width = 80)
suppressPackageStartupMessages({
  library(ggplot2)
  library(sandwich)
  library(lmtest)
  library(pROC)
  library(PRROC)
})
set.seed(2008)

# ---- The study ----
# Citation. Alan S. Gerber, Donald P. Green, and Christopher W. Larimer
# (2008). "Social Pressure and Voter Turnout: Evidence from a Large-Scale
# Field Experiment." American Political Science Review 102(1): 33-48.
#
# The design. Ahead of the August 2006 primary election in Michigan, the
# authors randomly assigned 344,084 registered voters in 180,002
# households, randomized at the household level, to a no-mail Control
# condition or to one of four mailings, each turning up the dial of social
# pressure: Civic Duty (a plain appeal), Hawthorne (recipients are told
# their turnout will be examined by researchers), Self (the mailing lists
# the household's own past turnout), and Neighbors (the mailing lists the
# household's and neighbors' past turnout, with a promised follow-up
# naming who voted). Because turnout is public record, the threat to
# publicize it is credible. Table 2 reports turnout by condition; Table
# 3(a) is an OLS of turnout on the four treatment dummies with
# household-clustered standard errors. We reproduce both below, then use
# the experiment to build Day 1's model-evaluation toolkit.

# Read the data straight from the course repository.
ggl <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/data/ggl_individual.csv")
# Local alternative when working offline from the zip:
# ggl <- read.csv("data/ggl_individual.csv")
dim(ggl)

# ---- Cleaning ----
# The treatment labels carry a leading space, the vote-history columns mix
# case ("Yes"/"yes"), and an empty unnamed column came in from the source
# file as X.
ggl$X <- NULL
ggl$treatment <- trimws(ggl$treatment)
hist_vars <- c("g2000", "g2002", "g2004", "p2000", "p2002", "p2004")
for (v in hist_vars) {
  ggl[[v]] <- as.integer(trimws(tolower(ggl[[v]])) == "yes")
}
ggl$treatment <- relevel(factor(ggl$treatment), ref = "Control")
ggl$age <- 2006 - ggl$yob
ggl$female <- as.integer(ggl$sex == "female")
stopifnot(!anyNA(ggl[c("voted", "treatment", "age", hist_vars)]))

# g2004 is 1 for every row (the authors restricted the sample to 2004
# general-election voters), so it carries no information and is dropped
# from the models below; the five informative history indicators are
# g2000, g2002, p2000, p2002, p2004.
hist5 <- c("g2000", "g2002", "p2000", "p2002", "p2004")

# ---- Balance check ----
# Randomization should make pre-treatment covariates look alike across the
# five conditions.
bal_vars <- c("age", "female", "hh_size", hist5)
bal <- sapply(split(ggl[bal_vars], ggl$treatment), colMeans)
round(bal[, c("Control", "Civic Duty", "Hawthorne", "Self", "Neighbors")], 3)
# Balance holds to the third decimal in every row above, so the raw
# turnout differences below can be read as causal effects.

# Turnout by age is strongly curved (rises through middle age, then bends
# down), which motivates the polynomial sweep later in this script.
age_to <- aggregate(voted ~ age, ggl, mean)
age_to$n <- as.integer(table(ggl$age)[as.character(age_to$age)])
age_to <- age_to[age_to$n >= 200, ]
ggplot(age_to, aes(age, voted)) +
  geom_point(colour = "steelblue", size = 1) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "grey30") +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", 100 * x)) +
  labs(x = "Age in 2006", y = "Turnout, Aug 2006 primary",
       title = "Turnout by age is strongly nonlinear") +
  theme_minimal(base_size = 11)

# ---- Reproduction: Table 2 (turnout by group) ----
pub_grp <- c("Control", "Civic Duty", "Hawthorne", "Self", "Neighbors")
pub_pct <- c(29.7, 31.5, 32.2, 34.5, 37.8)
pub_n   <- c(191243, 38218, 38204, 38218, 38201)
comp_pct <- round(100 * tapply(ggl$voted, ggl$treatment, mean)[pub_grp], 1)
comp_n   <- as.integer(table(ggl$treatment)[pub_grp])
data.frame(Group = pub_grp, Published_pct = pub_pct,
           Computed_pct = as.numeric(comp_pct), Published_N = pub_n,
           Computed_N = comp_n)
stopifnot(max(abs(as.numeric(comp_pct) - pub_pct)) < 1e-9,
          identical(comp_n, as.integer(pub_n)))
cat(sprintf("Neighbors - Control turnout gap: %.1f points\n",
            comp_pct["Neighbors"] - comp_pct["Control"]))

# ---- Reproduction: Table 3(a) (OLS, household-clustered SEs) ----
# Treatment was randomized by household and turnout is correlated within
# households, so the paper clusters standard errors on household.
m_t3 <- lm(voted ~ treatment, data = ggl)
ct <- coeftest(m_t3, vcov = vcovCL(m_t3, cluster = ~hh_id))
rows <- paste0("treatment", c("Civic Duty", "Hawthorne", "Self", "Neighbors"))
pub_b  <- c(0.018, 0.026, 0.049, 0.081)
pub_se <- c(0.003, 0.003, 0.003, 0.003)
comp_b  <- ct[rows, "Estimate"]
comp_se <- ct[rows, "Std. Error"]
data.frame(Term = c("Civic Duty", "Hawthorne", "Self", "Neighbors"),
           Published_b = pub_b, Computed_b = round(comp_b, 4),
           Published_SE = pub_se, Computed_SE = round(comp_se, 4))
stopifnot(max(abs(round(comp_b, 3) - pub_b)) < 1e-9,
          max(abs(round(comp_se, 3) - pub_se)) < 1e-9,
          nobs(m_t3) == 344084)
# Both reproduction gates passed: the coefficients and clustered SEs round
# to the paper's printed values on the full N = 344,084 sample.

# ---- Day 1: model evaluation, from average effects to individual predictions ----
# The experiment answers a causal question (the Neighbors mailing raises
# turnout 8.1 points on average). This section asks a predictive one
# instead: given a voter's history, age, sex, household, and mailing, can
# we predict whether they personally vote? We build a ladder of four
# logistic-regression models, each adding information:
#   1. Baseline: predict the base rate for everyone.
#   2. Treatment only: the experiment's information set.
#   3. + Vote history.
#   4. Full: adds age (quadratic), sex, and household size.
# We score with log-loss (average negative log-likelihood; lower is
# better, punishes confident wrong predictions hard) and AUC (probability
# a random voter outranks a random non-voter; 0.5 is chance).
logloss <- function(y, p) {
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
auc_of <- function(y, p) {
  if (length(unique(p)) < 2) return(0.5)
  as.numeric(pROC::auc(y, p, quiet = TRUE, direction = "<"))
}
f_treat <- voted ~ treatment
f_hist  <- voted ~ treatment + g2000 + g2002 + p2000 + p2002 + p2004
f_full  <- update(f_hist, . ~ . + poly(age, 2) + female + hh_size)

# ---- Train/test split, by household ----
# We hold out 30% of households instead of 30% of individuals. Treatment
# is assigned by household and turnout is correlated within households,
# so splitting by individual would let a model be graded partly on
# households it has effectively already seen (leakage). The rule is to
# split on the unit whose observations are dependent.
set.seed(2006)
hh_ids   <- unique(ggl$hh_id)
tr_hh    <- sample(hh_ids, round(0.70 * length(hh_ids)))
in_train <- ggl$hh_id %in% tr_hh
train <- ggl[in_train, ]
test  <- ggl[!in_train, ]
c(train_individuals = nrow(train), test_individuals = nrow(test))

p_base <- rep(mean(train$voted), nrow(test))
m_tr   <- glm(f_treat, train, family = binomial)
m_hi   <- glm(f_hist,  train, family = binomial)
m_fu   <- glm(f_full,  train, family = binomial)
p_tr <- predict(m_tr, test, type = "response")
p_hi <- predict(m_hi, test, type = "response")
p_fu <- predict(m_fu, test, type = "response")
split_tab <- data.frame(
  Model = c("1. Baseline", "2. Treatment only", "3. + Vote history",
            "4. Full (+ age, sex, hh size)"),
  LogLoss = round(c(logloss(test$voted, p_base), logloss(test$voted, p_tr),
                     logloss(test$voted, p_hi), logloss(test$voted, p_fu)), 4),
  AUC = round(c(auc_of(test$voted, p_base), auc_of(test$voted, p_tr),
                auc_of(test$voted, p_hi), auc_of(test$voted, p_fu)), 3))
split_tab
# The treatment dummies, the entire causal content of the experiment, move
# AUC only a little above 0.5: knowing which mailing someone got barely
# helps rank who will vote, even though it shifts the probability
# causally. Vote history is where the predictive power is. Average causal
# effects and predictive power are different things.

# ---- 10-fold cross-validation of the ladder ----
# A single split is one random draw; cross-validation uses every household
# in both roles. Folds are assigned by household (the clustering unit),
# and out-of-fold predictions are pooled so every individual is scored
# exactly once, by a model that never saw their household. This is a
# separate, whole-sample check; it is not used to choose anything that the
# train/test split above then re-evaluates.
k_folds <- 10
set.seed(2008)
fold_of_hh <- sample(rep(1:k_folds, length.out = length(hh_ids)))
ggl$fold <- fold_of_hh[match(ggl$hh_id, hh_ids)]
cv_p <- matrix(NA_real_, nrow(ggl), 4,
               dimnames = list(NULL, c("base", "treat", "hist", "full")))
for (k in 1:k_folds) {
  tri <- ggl$fold != k; tei <- !tri
  cv_p[tei, "base"]  <- mean(ggl$voted[tri])
  cv_p[tei, "treat"] <- predict(glm(f_treat, ggl[tri, ], family = binomial),
                                 ggl[tei, ], type = "response")
  cv_p[tei, "hist"]  <- predict(glm(f_hist,  ggl[tri, ], family = binomial),
                                 ggl[tei, ], type = "response")
  cv_p[tei, "full"]  <- predict(glm(f_full,  ggl[tri, ], family = binomial),
                                 ggl[tei, ], type = "response")
}
data.frame(Model = split_tab$Model,
           CV_LogLoss = round(apply(cv_p, 2, logloss, y = ggl$voted), 4),
           CV_AUC = round(apply(cv_p, 2, auc_of, y = ggl$voted), 3))
# Compare this table to split_tab above: the two sets of numbers track
# each other closely at n = 344,084, and every rung of the ladder helps
# in both.

# ---- Bias-variance: a validation curve in the age polynomial ----
# The age-turnout plot above is strongly curved, so some flexibility in
# age should help, but how much? We sweep the polynomial degree from 1
# (rigid) to 6 (flexible), tuning and scoring entirely inside the training
# households, with 5-fold CV on train only, so the test households stay
# untouched until the model is chosen.
degs <- 1:6
cv_folds <- 5
form_deg <- function(p) {
  update(f_hist, as.formula(paste(". ~ . + poly(age,", p, ") + female + hh_size")))
}
tr_hh_ids <- unique(train$hh_id)
set.seed(2008)
fold_of_tr_hh <- sample(rep(1:cv_folds, length.out = length(tr_hh_ids)))
train$vc_fold <- fold_of_tr_hh[match(train$hh_id, tr_hh_ids)]
vc <- data.frame(degree = degs, Train = NA_real_, CV = NA_real_, CV_se = NA_real_)
for (i in seq_along(degs)) {
  p <- degs[i]
  fit_all <- glm(form_deg(p), train, family = binomial)
  vc$Train[i] <- logloss(train$voted, fitted(fit_all))
  fold_ll <- numeric(cv_folds)
  for (k in 1:cv_folds) {
    tri <- train$vc_fold != k; tei <- !tri
    fit <- glm(form_deg(p), train[tri, ], family = binomial)
    fold_ll[k] <- logloss(train$voted[tei],
                           predict(fit, train[tei, ], type = "response"))
  }
  vc$CV[i]    <- mean(fold_ll)
  vc$CV_se[i] <- sd(fold_ll) / sqrt(cv_folds)
}
best_deg <- vc$degree[which.min(vc$CV)]
# One-SE rule: the simplest degree whose CV loss is within one SE of the
# minimum, a guard against chasing noise in a flat region.
thresh   <- min(vc$CV) + vc$CV_se[which.min(vc$CV)]
best_1se <- min(vc$degree[vc$CV <= thresh])
cat(sprintf("CV-minimum degree: %d; one-SE degree: %d\n", best_deg, best_1se))

vl <- rbind(data.frame(degree = vc$degree, LogLoss = vc$Train, Curve = "Training"),
            data.frame(degree = vc$degree, LogLoss = vc$CV, Curve = "Cross-validated"))
ggplot(vl, aes(degree, LogLoss, colour = Curve)) +
  geom_line(linewidth = 0.8) + geom_point() +
  geom_vline(xintercept = best_deg, linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = best_1se, linetype = "dotted", colour = "grey20") +
  scale_x_continuous(breaks = degs) +
  labs(x = "Age polynomial degree (training households only)", y = "log-loss",
       colour = NULL, title = sprintf(
         "CV minimum at degree %d (dashed); one-SE choice degree %d (dotted)",
         best_deg, best_1se)) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
# Training loss falls monotonically with degree; CV loss drops as the
# polynomial captures real curvature, then flattens. The one-SE rule picks
# the simplest degree within one SE of the CV minimum, carried forward
# below.

# The log-loss curve above measures how well each degree predicts. To see
# what shape each degree fits, we plot the predicted turnout probability
# across age at degree 1 (a straight logit), the one-SE degree, and the
# CV-minimum degree, holding treatment at Control and every other
# predictor at the training households' means.
age_grid <- seq(min(train$age), max(train$age), length.out = 100)
typical  <- data.frame(treatment = factor("Control", levels = levels(train$treatment)),
                        g2000 = mean(train$g2000), g2002 = mean(train$g2002),
                        p2000 = mean(train$p2000), p2002 = mean(train$p2002),
                        p2004 = mean(train$p2004), female = mean(train$female),
                        hh_size = mean(train$hh_size))
age_curves <- do.call(rbind, lapply(c(1, best_1se, best_deg), function(p) {
  fit <- glm(form_deg(p), train, family = binomial)
  newdat <- cbind(age = age_grid, typical[rep(1, length(age_grid)), ])
  data.frame(age = age_grid, phat = predict(fit, newdat, type = "response"),
             degree = sprintf("Degree %d", p))
}))
ggplot(age_curves, aes(age, phat, colour = degree, linetype = degree)) +
  geom_line(linewidth = 0.9) +
  labs(x = "Age in 2006", y = "Predicted P(vote)", colour = NULL, linetype = NULL,
       title = "Predicted turnout vs. age, other predictors at their training means") +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
deg6_tail <- age_curves$phat[age_curves$degree == sprintf("Degree %d", best_deg) & age_curves$age > 85]
cat(sprintf("Degree %d predicted P(vote) above age 85: %.2f to %.2f\n",
            best_deg, min(deg6_tail), max(deg6_tail)))
# Degree 1 cannot turn over, so it keeps rising past the age where the
# raw turnout rates above start falling. Degree 2, the one-SE choice,
# traces that fall and levels off. Degree 6, the CV-minimum choice, also
# traces the fall through the bulk of the age range but swings wildly
# above age 85, where training households are sparse: a textbook case of
# a flexible polynomial overfitting the tail. That swing is why the
# one-SE rule picks degree 2 and why the test-set comparison below shows
# it losing almost nothing to degree 6.

# ---- Testing the chosen degree on the untouched test households ----
deg_check <- sort(unique(c(1, best_1se, best_deg, max(degs))))
tab <- data.frame(degree = deg_check, Test_LogLoss = NA_real_, Test_AUC = NA_real_)
for (i in seq_along(deg_check)) {
  m  <- glm(form_deg(deg_check[i]), train, family = binomial)
  pp <- predict(m, test, type = "response")
  tab$Test_LogLoss[i] <- logloss(test$voted, pp)
  tab$Test_AUC[i]     <- auc_of(test$voted, pp)
}
round(tab, 5)
# The one-SE degree, chosen using only training households, performs
# essentially as well on the untouched test households as the CV-minimum
# degree, at less flexibility: the selection generalizes.

m_best <- glm(form_deg(best_1se), train, family = binomial)
p_best <- predict(m_best, test, type = "response")
cat(sprintf("Test-set turnout base rate: %.1f%%\n", 100 * mean(test$voted)))

# ---- ROC and precision-recall on the held-out test set ----
roc_best <- pROC::roc(test$voted, p_best, quiet = TRUE, direction = "<")
roc_tr   <- pROC::roc(test$voted, p_tr,   quiet = TRUE, direction = "<")
plot(roc_best, col = "steelblue", lwd = 2, legacy.axes = TRUE,
     main = sprintf("ROC, held-out test set (full AUC = %.3f)",
                     as.numeric(pROC::auc(roc_best))))
plot(roc_tr, col = "firebrick", lwd = 2, add = TRUE)
legend("bottomright", lwd = 2, col = c("steelblue", "firebrick"), bty = "n",
       legend = c(sprintf("Full model (AUC = %.3f)", as.numeric(pROC::auc(roc_best))),
                  sprintf("Treatment only (AUC = %.3f)", as.numeric(pROC::auc(roc_tr)))))
# The full model dominates the treatment-only model everywhere; treatment
# alone barely ranks voters above non-voters.

# A confusion matrix fixes one threshold (0.5) and counts the four
# outcomes directly: how many of the model's yes/no calls were right.
pred_class <- as.integer(p_best > 0.5)
conf <- table(Predicted = pred_class, Observed = test$voted)
conf
tp <- conf["1", "1"]; fp <- conf["1", "0"]; fn <- conf["0", "1"]; tn <- conf["0", "0"]
precision <- tp / (tp + fp); recall <- tp / (tp + fn)
f1 <- 2 * precision * recall / (precision + recall)
cat(sprintf("At threshold 0.5: precision %.3f, recall %.3f, F1 %.3f\n",
            precision, recall, f1))

# Precision-recall: of the people flagged as likely voters, what share
# actually vote (precision), and what share of all voters do we capture
# (recall), as the threshold sweeps. Precision and recall are only
# defined at distinct predicted probabilities. Many test voters share an
# identical predicted probability, since age, household size, and the
# history and treatment dummies take only a few values between them, so
# ranking tied rows one at a time manufactures in-between points that no
# real threshold produces. We collapse each tied group to its one true
# point before computing the curve.
ord      <- order(p_best, decreasing = TRUE)
p_sorted <- p_best[ord]
yy       <- test$voted[ord]
last_of_tie <- !duplicated(p_sorted, fromLast = TRUE)
n_c  <- seq_along(yy)[last_of_tie]
tp_c <- cumsum(yy)[last_of_tie]
prec <- tp_c / n_c
rec  <- tp_c / sum(yy)
pr_auc <- sum(diff(c(0, rec)) * prec)
pr_auc_check <- PRROC::pr.curve(scores.class0 = p_best[test$voted == 1],
                                 scores.class1 = p_best[test$voted == 0])$auc.integral
cat(sprintf(
  "Precision-recall AUC: %.3f (PRROC::pr.curve gives %.3f; no-skill baseline = base rate %.3f)\n",
  pr_auc, pr_auc_check, mean(test$voted)))
top5 <- which(n_c >= round(0.05 * length(yy)))[1]
cat(sprintf("Precision among the top 5%% of ranked prospects: %.0f%%\n",
            100 * prec[top5]))
pr_df <- data.frame(recall = rec, precision = prec)
ggplot(pr_df, aes(recall, precision)) +
  geom_step(colour = "steelblue", linewidth = 0.9) +
  geom_hline(yintercept = mean(test$voted), linetype = "dashed", colour = "grey40") +
  ylim(0, 1) +
  labs(x = "Recall", y = "Precision",
       title = "Precision-recall, full model, held-out test set") +
  theme_minimal(base_size = 11)
# Computing precision and recall row by row through a block of tied
# probabilities, then keeping only every 200th point, is what produced
# the wrong-looking curve: it could report a precision value partway
# through a tie that no threshold can actually deliver. The fix agrees
# with PRROC's own PR-AUC on this test set, printed above.

# ---- Calibration and the Brier score ----
# AUC only checks ranking; calibration checks the probabilities: among
# people assigned a 40% chance of voting, do about 40% actually vote?
dec <- cut(p_best, quantile(p_best, 0:10 / 10), include.lowest = TRUE)
cal <- data.frame(mean_pred = tapply(p_best, dec, mean),
                   obs_rate  = tapply(test$voted, dec, mean))
ggplot(cal, aes(mean_pred, obs_rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(colour = "steelblue", size = 2.4) +
  geom_line(colour = "steelblue", linewidth = 0.6) +
  coord_equal(xlim = c(0, 0.8), ylim = c(0, 0.8)) +
  labs(x = "Mean predicted P(vote), decile", y = "Observed turnout, decile",
       title = "Calibration: predicted vs. observed by decile") +
  theme_minimal(base_size = 11)
brier <- data.frame(
  Model = c("Baseline", "Treatment only", sprintf("Full (age degree %d)", best_1se)),
  Brier = round(c(mean((p_base - test$voted)^2), mean((p_tr - test$voted)^2),
                  mean((p_best - test$voted)^2)), 4))
brier
# The reliability curve tracks the diagonal: when this model says 60%,
# about 60% vote. The Brier score summarizes the same thing in one number.

# ---- What machine learning adds here ----
# The experiment delivers an unbiased causal estimate: on average, the
# Neighbors mailing raises turnout 8.1 points among the households it
# reaches. The predictive model instead delivers individual-level
# probabilities, driven mostly by vote history and age, variables the
# experiment never manipulated. A GOTV campaign can use the causal
# estimate to decide whether the mailing is worth sending at all, and the
# predictive model to choose which households to mail.

# ---- Independent exercises (each about 10 minutes) ----

# 1. Leaky splits. Make a 70/30 split that samples individuals (rows of
#    ggl) instead of households, refit the full model (glm(f_full, ...)),
#    and recompute test log-loss and AUC. Which direction do the scores
#    move, and why is the household split the honest one?

# 2. Grid vs. random search. Using the already-computed vc table, simulate
#    a random search over only 3 of the 6 degrees:
#    min(vc$CV[vc$degree %in% sample(vc$degree, 3)]). Repeat 20 times with
#    replicate(). How often does it land within one SE of the exhaustive
#    minimum?

# 3. Accuracy vs. the base rate. Compare the confusion-matrix accuracy
#    above with the accuracy of the rule "predict that nobody votes." What
#    does that say about accuracy as a metric when the base rate is near
#    30%?
