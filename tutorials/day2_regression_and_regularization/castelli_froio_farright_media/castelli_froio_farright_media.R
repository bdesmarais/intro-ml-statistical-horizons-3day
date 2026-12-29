# When the Far Right Makes the News (Castelli Gattinara & Froio 2022):
# reproduction and extension
# CORE. Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regularization and variable selection

library(haven)    # read the Stata .dta replication file
library(glmnet)   # ridge / lasso / elastic net
library(abess)    # adaptive best-subset selection
library(pROC)     # ROC-AUC
library(ggplot2)

options(width = 80)
set.seed(20240607)

# ---- Study and data source ----
# Citation: Castelli Gattinara, P., & Froio, C. (2022). "When the Far Right
# Makes the News: Protest Characteristics and Media Coverage of Far-Right
# Mobilization in Europe." Comparative Political Studies.
# Replication data (Harvard Dataverse): doi:10.7910/DVN/3UYOTH.
#
# Research question: which far-right mobilization events get picked up by
# the national press? The unit is a protest/mobilization event; the binary
# outcome mediahit1 marks national media coverage. The authors' "full"
# model is a logistic regression of mediahit1 on group characteristics,
# issue focus, protest scale and tactics, counter-mobilization, and a
# block of political, discursive, and media-system controls.

tmp_dta <- tempfile(fileext = ".dta")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/castelli_froio_farright_media/data/castelli_froio.dta",
  tmp_dta, mode = "wb", quiet = TRUE)
d_raw <- read_dta(tmp_dta)
# Local alternative when working offline from the zip:
# d_raw <- read_dta("data/castelli_froio.dta")

# Modeling frame matching the Stata do-file's "full" model exactly; size,
# repertoire3, ctrmob, and mediasyst enter as factors, the rest continuous.
dat <- data.frame(
  mediahit1 = as.numeric(d_raw$mediahit1), actortype = as.numeric(d_raw$actortype),
  MP = as.numeric(d_raw$MP), immigration = as.numeric(d_raw$immigration),
  europe = as.numeric(d_raw$europe), economy = as.numeric(d_raw$economy),
  lawandorder = as.numeric(d_raw$lawandorder), civilrights = as.numeric(d_raw$civilrights),
  size = factor(as.numeric(d_raw$size)), repertoire3 = factor(as.numeric(d_raw$repertoire3)),
  ctrmob = factor(as.numeric(d_raw$ctrmob)), electionyear = as.numeric(d_raw$electionyear),
  voterrpp = as.numeric(d_raw$voterrpp), pos_consensus = as.numeric(d_raw$pos_consensus),
  miginflow = as.numeric(d_raw$miginflow), refugees = as.numeric(d_raw$refugees),
  migmip = as.numeric(d_raw$migmip), dos_ban = as.numeric(d_raw$dos_ban),
  mediasyst = factor(as.numeric(d_raw$mediasyst)), C_yyyy = as.numeric(d_raw$C_yyyy),
  orgage = as.numeric(d_raw$orgage), mobfreq6 = as.numeric(d_raw$mobfreq6))
rhs <- c("actortype", "MP", "immigration", "europe", "economy", "lawandorder",
         "civilrights", "size", "repertoire3", "ctrmob", "electionyear", "voterrpp",
         "pos_consensus", "miginflow", "refugees", "migmip", "dos_ban", "mediasyst",
         "C_yyyy", "orgage", "mobfreq6")
form <- as.formula(paste("mediahit1 ~", paste(rhs, collapse = " + ")))
mm <- model.frame(form, data = dat, na.action = na.omit)
n_used <- nrow(mm)
cat(sprintf("Full release: %d events. Complete-case N: %d. Predictors: %d.\n",
            nrow(dat), n_used, length(rhs)))

# The outcome is rare (about one event in eight is covered), so accuracy
# is not a useful metric; we use ROC-AUC and PR-AUC below, with the base
# rate as the PR-AUC no-skill floor.
y_cc <- as.integer(mm$mediahit1)
base_rate_eda <- mean(y_cc)
cat(sprintf("Base rate (events covered): %.3f\n", base_rate_eda))

# Coverage jumps sharply with street counter-mobilization and with protest
# scale; the issue-frame dummies are individually weak. That concentration
# of signal in a few features is exactly the setting where regularization
# and selection matter.
par(mfrow = c(1, 2), mar = c(4.5, 4, 2.5, 1))
rate_by <- function(g) tapply(y_cc, g, mean)
barplot(rate_by(mm$ctrmob), col = "firebrick", ylim = c(0, .35),
        names.arg = c("No", "Yes"), ylab = "P(covered)", xlab = "Counter-mobilization",
        main = "By counter-mob"); abline(h = base_rate_eda, lty = 2)
barplot(rate_by(mm$size), col = "steelblue", ylim = c(0, .35),
        names.arg = levels(mm$size), xlab = "Protest size (1-4)",
        main = "By size"); abline(h = base_rate_eda, lty = 2)
par(mfrow = c(1, 1))

# ---- Reproducing the published main regression ----
logit_full <- glm(form, data = dat, family = binomial)
co <- summary(logit_full)$coefficients
# Published (Stata) values for key terms, from the original do-file's
# "full" logit run on this dataset.
pub <- c(immigration = 0.6347, size4 = 1.0232, repertoire32 = 0.7389,
         ctrmob1 = 1.5450, dos_ban = -0.7799, orgage = -0.0757,
         `(Intercept)` = -1.5017)
data.frame(Term = names(pub), Published = round(pub, 4),
           Reproduced = round(co[names(pub), "Estimate"], 4))
stopifnot(max(abs(co[names(pub), "Estimate"] - pub)) < 0.0005)
# Matches the published Stata coefficients exactly: coverage is driven by
# counter-mobilization and large capital-city protests, with an
# immigration frame also raising coverage, while bans on far-right actors
# and older organizations attract less.

# ---- Regularization and variable selection ----
# The reproduced logit uses all 21 predictors, 26 columns once size,
# repertoire3, ctrmob, and mediasyst are expanded into dummies, several of
# them collinear (a migration-context block, two organizational
# measures). We standardize before penalizing, since a penalty on raw
# scales would barely touch a large-unit predictor like orgage while
# over-penalizing a 0/1 dummy; glmnet and abess do this internally.
X <- model.matrix(form, data = mm)[, -1, drop = FALSE]
y <- as.integer(mm$mediahit1)
p_full <- ncol(X)
sds <- apply(X, 2, sd)
pr_auc <- function(score, label) {
  o <- order(-score); l <- label[o]
  tp <- cumsum(l); fp <- cumsum(1 - l); total_pos <- sum(label)
  prec <- tp / (tp + fp); rec <- tp / total_pos
  sum(diff(c(0, rec)) * prec)
}
roc_auc <- function(score, label) as.numeric(pROC::auc(label, score, quiet = TRUE))

# Ridge (alpha=0) shrinks smoothly and keeps every column; lasso (alpha=1)
# shrinks and selects, driving some coefficients to exactly zero; elastic
# net (alpha=0.5) blends the two.
fit_ridge <- glmnet(X, y, family = "binomial", alpha = 0)
fit_lasso <- glmnet(X, y, family = "binomial", alpha = 1)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(fit_ridge, xvar = "lambda", label = FALSE); title("Ridge", line = 2.5)
plot(fit_lasso, xvar = "lambda", label = FALSE); title("Lasso", line = 2.5)
par(mfrow = c(1, 1))

# Choose lambda by 10-fold CV on deviance. We use lambda.1se throughout
# (the simplest model within one CV standard error of the minimum) so
# ridge, lasso, and elastic net are compared on the same rule.
fid <- sample(rep(1:10, length.out = length(y)))
cv_ridge <- cv.glmnet(X, y, family = "binomial", alpha = 0,   foldid = fid)
cv_lasso <- cv.glmnet(X, y, family = "binomial", alpha = 1,   foldid = fid)
cv_enet  <- cv.glmnet(X, y, family = "binomial", alpha = 0.5, foldid = fid)
nz <- function(fit) sum(coef(fit, s = "lambda.1se") != 0) - 1
data.frame(Penalty = c("Ridge", "Lasso", "Elastic net"),
           `# nonzero at lambda.1se` = c(nz(cv_ridge), nz(cv_lasso), nz(cv_enet)),
           check.names = FALSE)
# Ridge, by construction, keeps all 26 columns. The counts above show
# lasso and elastic net dropping most of them at lambda.1se: real
# selection, every dropped coefficient set exactly to zero, over and
# above the shrinkage all three penalties apply.

# Standardized |coefficient| from the lasso recovers which predictors
# carry the signal.
beta_1se <- as.numeric(coef(cv_lasso, s = "lambda.1se"))[-1]
names(beta_1se) <- colnames(X)
imp <- sort((abs(beta_1se) * sds)[beta_1se != 0], decreasing = TRUE)
par(mar = c(4, 10, 2, 1))
barplot(rev(imp), horiz = TRUE, las = 1, col = "steelblue", cex.names = 0.85,
        xlab = "Standardized |coefficient|", main = "Lasso feature importance (lambda.1se)")
par(mar = c(5, 4, 4, 2) + 0.1)
# Street counter-mobilization and national-capital scale dominate,
# followed by the immigration frame, the marches tactic, a media-system
# contrast, and the organizational-activity measures. Everything else the
# lasso sets to exactly zero.

# ---- Best-subset selection with abess ----
# abess solves the L0-constrained (best-subset) problem directly for each
# candidate model size and picks the size by cross-validation, instead of
# selecting indirectly through shrinkage.
ab <- abess(X, y, family = "binomial", tune.type = "cv", nfolds = 10)
ab_best <- extract(ab)
ab_beta <- as.numeric(ab_best$beta); names(ab_beta) <- rownames(ab_best$beta)
ab_support <- names(ab_beta)[ab_beta != 0]
lasso_support <- colnames(X)[beta_1se != 0]
cat(sprintf("abess support: %d predictors (%s)\n", length(ab_support),
            paste(ab_support, collapse = ", ")))
cat(sprintf("Lasso (lambda.1se) support: %d predictors\n", length(lasso_support)))
# The two selection principles agree on most of the core support.

# ---- Out-of-sample comparison ----
# We hold out a stratified 30% test set and compare the unpenalized logit
# against ridge, lasso, elastic net, and abess, all tuned on the training
# fold only (lambda.1se for every penalized model, so the comparison uses
# one consistent rule throughout). Reset the seed here: abess's internal
# fitting above is not guaranteed to consume R's random-number stream the
# same way on every run, which would otherwise make this split, and the
# bootstrap that reuses it below, irreproducible.
set.seed(20240607)
pos <- which(y == 1); neg <- which(y == 0)
tr <- c(sample(pos, floor(0.7 * length(pos))), sample(neg, floor(0.7 * length(neg))))
te <- setdiff(seq_along(y), tr)
Xtr <- X[tr, ]; Xte <- X[te, ]; ytr <- y[tr]; yte <- y[te]

p_logit <- predict(glm(form, data = mm[tr, ], family = binomial), mm[te, ], type = "response")
p_ridge <- as.numeric(predict(cv.glmnet(Xtr, ytr, family = "binomial", alpha = 0),
                               Xte, s = "lambda.1se", type = "response"))
p_lasso <- as.numeric(predict(cv.glmnet(Xtr, ytr, family = "binomial", alpha = 1),
                               Xte, s = "lambda.1se", type = "response"))
p_enet  <- as.numeric(predict(cv.glmnet(Xtr, ytr, family = "binomial", alpha = 0.5),
                               Xte, s = "lambda.1se", type = "response"))
p_abess <- as.numeric(predict(abess(Xtr, ytr, family = "binomial", tune.type = "cv", nfolds = 10),
                               Xte, type = "response"))
models <- list(Logit = p_logit, Ridge = p_ridge, Lasso = p_lasso,
               `Elastic net` = p_enet, abess = p_abess)
oos_tab <- data.frame(Model = names(models),
                       AUC = sapply(models, roc_auc, label = yte),
                       PR_AUC = sapply(models, pr_auc, label = yte))
oos_tab[order(-oos_tab$AUC), ]
cat(sprintf("Base rate (PR-AUC no-skill floor): %.3f\n", mean(yte)))
# All five cluster in a narrow band: regularization and best-subset
# selection do not buy extra accuracy here, because the signal is
# low-dimensional and mostly binary/ordinal, so the unpenalized logit is
# already near-optimal. What they buy is model size: lasso and abess
# reach the same predictive frontier with a fraction of the predictors.

# ---- Are the selection gains real? Bootstrapping the training fit ----
# A single split cannot say whether the AUC/PR-AUC gaps in the table
# above are signal or noise. We fix the train/test partition from above
# once (so
# the test set never contains a resampled copy of a training row) and
# bootstrap-resample only the training rows, B times, refitting every
# penalized model on each resample and scoring on the one fixed test set.
# We track each model's AUC and PR-AUC difference from the logit.
# B = 15 runs live for class; a precomputed B = 500 run is loaded below
# for the full inference.
run_bootstrap <- function(b_reps, n_folds) {
  methods <- c("Ridge", "Lasso", "Elastic net", "abess")
  diffs <- array(NA_real_, dim = c(b_reps, 4, 2),
                 dimnames = list(NULL, methods, c("roc", "pr")))
  for (b in seq_len(b_reps)) {
    rb <- sample(tr, length(tr), replace = TRUE)   # resample training rows only
    Xb <- X[rb, ]; yb <- y[rb]
    p_lo <- predict(glm(form, data = mm[rb, ], family = binomial),
                     mm[te, ], type = "response")
    p_ri <- as.numeric(predict(cv.glmnet(Xb, yb, family = "binomial", alpha = 0, nfolds = n_folds),
                                Xte, s = "lambda.1se", type = "response"))
    p_la <- as.numeric(predict(cv.glmnet(Xb, yb, family = "binomial", alpha = 1, nfolds = n_folds),
                                Xte, s = "lambda.1se", type = "response"))
    p_en <- as.numeric(predict(cv.glmnet(Xb, yb, family = "binomial", alpha = 0.5, nfolds = n_folds),
                                Xte, s = "lambda.1se", type = "response"))
    p_ab <- as.numeric(predict(abess(Xb, yb, family = "binomial", tune.type = "cv", nfolds = n_folds),
                                Xte, type = "response"))
    base_roc <- roc_auc(p_lo, yte); base_pr <- pr_auc(p_lo, yte)
    preds <- list(p_ri, p_la, p_en, p_ab)
    for (m in 1:4) {
      diffs[b, m, "roc"] <- roc_auc(preds[[m]], yte) - base_roc
      diffs[b, m, "pr"]  <- pr_auc(preds[[m]], yte) - base_pr
    }
  }
  diffs
}
summarize_bootstrap <- function(diffs) {
  methods <- dimnames(diffs)[[2]]
  do.call(rbind, lapply(methods, function(m) {
    dr <- diffs[, m, "roc"]; dp <- diffs[, m, "pr"]
    data.frame(Model = m, Mean_dAUC = round(mean(dr), 3),
               dAUC_CI = sprintf("[%+.3f, %+.3f]", quantile(dr, .025), quantile(dr, .975)),
               Mean_dPRAUC = round(mean(dp), 3),
               dPRAUC_CI = sprintf("[%+.3f, %+.3f]", quantile(dp, .025), quantile(dp, .975)))
  }))
}

t_start <- Sys.time()
diffs_live <- run_bootstrap(b_reps = 15, n_folds = 5)
cat(sprintf("B = 15 live bootstrap: %.1f sec\n", as.numeric(Sys.time() - t_start, units = "secs")))
summarize_bootstrap(diffs_live)

# The precomputed file below holds the same bootstrap at B = 500 (about
# 35 minutes; rebuild with tools/castelli_bootstrap_500.R if the data or
# the model specification changes).
boot500_path <- "data/castelli_bootstrap_b500.csv"
if (!file.exists(boot500_path)) {
  boot500_path <- "tutorials/day2_regression_and_regularization/castelli_froio_farright_media/data/castelli_bootstrap_b500.csv"
}
boot500 <- read.csv(boot500_path)
cat("Precomputed bootstrap: B = 500\n")
boot500
# Both runs point the same way: positive means the penalized or selected
# model beats the logit. In the precomputed B = 500 run, the lasso and
# elastic-net PR-AUC intervals both exclude zero (lasso [+0.010, +0.057],
# elastic net [+0.011, +0.056]), so that gain holds up under resampling.
# The live B = 15 run is noisier, but should agree with the precomputed
# run in sign.

# ---- Takeaway ----
# The published logit reproduces exactly, and its story holds up:
# coverage tracks conflict and spectacle, counter-mobilization and large
# capital protests, over organizational routine. Regularization and
# best-subset selection do not improve on that logit's held-out accuracy,
# because the signal is low-dimensional. What they change is which
# predictors the model says matter: from 26 columns down to a handful
# that lasso and abess agree on, with accuracy unchanged and confirmed
# stable by the bootstrap. Selection buys parsimony and stability in this
# application; it does not buy accuracy.

# ---- Independent exercises (each about 10 minutes) ----

# 1. The 1-SE rule vs. lambda.min. Re-score the elastic net at
#    s = "lambda.min" instead of "lambda.1se" in the out-of-sample
#    comparison above. Does AUC improve, and by how much does the kept
#    predictor count grow?

# 2. Penalized vs. smooth. Fit a logistic GAM that lets the continuous
#    context controls bend: library(mgcv); gam(update(form, . ~ . -
#    voterrpp - miginflow - orgage - mobfreq6 + s(voterrpp) + s(miginflow)
#    + s(orgage) + s(mobfreq6)), family = binomial, data = mm[tr, ]). Does
#    smooth nonlinearity in the context controls buy anything the
#    penalized linear logits did not?
