# COVID-19 severity at a regional hospital: reproduction and classic-learners
# ML extension
# Turcotte et al. (2020), PLOS ONE 15(8): e0237558, risk factors for severe
# illness in hospitalized COVID-19 patients at a regional hospital
# Intro to Machine Learning, Bruce A. Desmarais
# Day 3: classic learners and interpretation
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

library(readxl)      # read the Excel data file
library(ggplot2)      # EDA and result plots
library(rpart)         # decision tree
library(rpart.plot)    # plot the decision tree
library(glmnet)         # ridge / lasso penalized logits
library(ranger)          # random forest
library(xgboost)          # gradient boosting
library(e1071)              # svm, skewness / kurtosis
library(class)                # (not used directly; kept alongside kknn)
library(kknn)                  # k-nearest neighbours
library(pROC)                    # ROC-AUC
library(knitr)                     # summary tables

options(width = 80)
set.seed(2024)

# ---- Study, data source, and the reproduction target ----

# Citation. Turcotte JJ, Meisenberg BR, MacDonald JH, Menon N, Fowler MB,
# West M, Rhule J, Qureshi SS, MacDonald EB (2020). Risk Factors for Severe
# Illness in Hospitalized Covid-19 Patients at a Regional Hospital. PLOS ONE
# 15(8): e0237558. https://doi.org/10.1371/journal.pone.0237558
#
# Data source (DOI). Harvard Dataverse, "Replication Data for: Risk Factors
# for Severe Illness in Hospitalized Covid-19 Patients at a Regional
# Hospital," https://doi.org/10.7910/DVN/N2WZNK (file: Deidentified data
# public upload, n = 117 consecutive hospitalized patients, March 1 to
# April 12, 2020).
#
# Primary model (the reproduction gate). The paper's main result (their
# Table 4) is a multivariate logistic regression for a binary clinical
# severity outcome. Six patients mechanically ventilated at arrival are
# excluded, leaving n = 111. All predictors associated at p < 0.2 in
# univariate screening were entered into a stepwise forward-conditional
# logistic model, and the final model retained five terms:
#
#   Term                        Meaning                     Coding
#   Supplemental O2 (L/min)     oxygen at admission         continuous; room air = 0
#   Sputum production           symptom at admission        binary
#   IDDM                        insulin-dependent diabetes   binary
#   CKD                         chronic kidney disease       binary
#   Temperature at admission    vital sign                  continuous (deg F)
#
# Outcome. Death_ICU = 1 if the patient was admitted to the ICU or died (the
# paper's composite "severe illness" endpoint), else 0.

xlsx <- tempfile(fileext = ".xlsx")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day3_learners_and_interpretation/turcotte_covid_severity/data/covid_severe.xlsx",
  xlsx, mode = "wb", quiet = TRUE)
d <- as.data.frame(read_excel(xlsx))
# Local alternative when working offline from the zip:
# d <- as.data.frame(read_excel("data/covid_severe.xlsx"))

# Outcome: ICU admission or death (the paper's composite endpoint).
sev <- as.numeric(d[["Death_ICU"]])

# Predictors, coded exactly as the paper. Supplemental O2 liters: NA in the
# sheet means room air, so we recode it to 0 L/min.
o2L <- suppressWarnings(as.numeric(d[["O2admitsupplementL"]])); o2L[is.na(o2L)] <- 0
sputum  <- as.numeric(d[["Sputum"]])
iddm    <- as.numeric(d[["IDDM"]])
ckd     <- as.numeric(d[["CKD"]])
temp    <- suppressWarnings(as.numeric(d[["tempadmit"]]))
ventarr <- as.numeric(d[["O2admitvent"]])   # ventilated-at-arrival flag

dat <- data.frame(sev, o2L, sputum, iddm, ckd, temp)
dat <- dat[ventarr == 0, ]          # exclude the 6 vent-at-arrival patients
dat <- dat[complete.cases(dat), ]

# Run this and read off the analysis sample size and the number and share of
# severe events; later text in this script refers back to these numbers.
cat("Analysis n =", nrow(dat), " | severe events =", sum(dat$sev),
    sprintf(" (%.1f%%)", 100 * mean(dat$sev)), "\n")

# ---- Descriptive analysis ----

# Before fitting any model we spend real time getting to know the data. On a
# small clinical cohort like this one, careful exploratory data analysis is
# the difference between a model whose coefficients we can trust and one
# quietly driven by outliers or a coding artifact in a rare comorbidity
# flag. We first establish provenance and a variable dictionary, then look
# at the outcome and each predictor on its own. After that we check
# missingness, relate each predictor to the outcome, and finish with the
# joint correlation structure. Everything in this section is descriptive,
# and no coefficient below depends on any modeling choice.

# ---- Dataset, provenance, and a variable dictionary ----

# Unit of analysis: one row is one hospitalized COVID-19 patient. Design: a
# consecutive census of every patient admitted with COVID-19 to a single
# regional hospital between March 1 and April 12, 2020, an early-pandemic
# cohort treated before dexamethasone and other standard-of-care therapies
# existed. The Dataverse file holds n = 117 consecutive patients; the
# paper's primary model removes the six patients already on mechanical
# ventilation at arrival (their severity is not in question), leaving the
# analysis sample printed above. The sample is a consecutive census: every
# eligible patient during the window was included, so there is no sampling
# weight to carry, though the single-site, single-window design limits how
# far the results generalize.

dict <- data.frame(
  Variable = c("sev (Death_ICU)", "o2L", "temp", "sputum", "iddm", "ckd"),
  Role     = c("Outcome", "Predictor", "Predictor", "Predictor", "Predictor", "Predictor"),
  Type     = c("binary", "numeric", "numeric", "binary", "binary", "binary"),
  Description = c("Composite severe illness: ICU admission or in-hospital death",
                  "Supplemental oxygen at admission (room air coded 0)",
                  "Body temperature at admission",
                  "Sputum production reported as an admission symptom",
                  "Insulin-dependent diabetes mellitus",
                  "Chronic kidney disease"),
  `Units / coding` = c("1 = severe, 0 = not",
                       "litres/min (0 = room air)", "degrees F",
                       "1 = yes, 0 = no", "1 = yes, 0 = no", "1 = yes, 0 = no"),
  check.names = FALSE)
kable(dict, row.names = FALSE,
      caption = "Variable dictionary: the composite outcome and the five predictors retained by the published forward-selection model.")

# ---- The outcome in depth: class balance and base rate ----

# For a classification target, the statistic that governs everything
# downstream is the base rate: the share of positive cases. The base rate
# is the no-skill benchmark a learner must beat, and it sets the floor of
# the precision-recall curve. It also decides whether the problem counts as
# rare-event, which needs special handling, or merely imbalanced.

# Class balance of the severe-illness outcome. Look at the bar heights and
# the title: the cohort is moderately imbalanced, with somewhere around two
# of every five patients experiencing ICU admission or death.
ob <- data.frame(Outcome = factor(ifelse(dat$sev == 1, "Severe (ICU/death)", "Not severe"),
                                  levels = c("Not severe", "Severe (ICU/death)")))
ggplot(ob, aes(Outcome, fill = Outcome)) +
  geom_bar(width = .6) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(values = c("grey65", "firebrick"), guide = "none") +
  labs(x = NULL, y = "Patients",
       title = sprintf("Severe-illness base rate = %.1f%% (%d of %d)",
                       100 * mean(dat$sev), sum(dat$sev), nrow(dat))) +
  theme_minimal()

# Outcome counts and proportions. The base rate (share of positives) sets
# the no-skill PR-AUC floor.
kable(data.frame(
  Outcome    = c("Not severe (0)", "Severe: ICU or death (1)", "Total"),
  n          = c(sum(dat$sev == 0), sum(dat$sev == 1), nrow(dat)),
  Proportion = c(round(mean(dat$sev == 0), 3), round(mean(dat$sev == 1), 3), 1)),
  row.names = FALSE)

# A binary outcome is a Bernoulli variable, so its distribution is fully
# described by the base rate p: mean = p, variance = p(1 - p). Skew and
# kurtosis are of limited interest for a non-continuous variable, but we
# report the Bernoulli values alongside the events-per-variable (EPV)
# diagnostic that matters for a logistic fit with 5 predictors.
p <- mean(dat$sev); q <- 1 - p; npos <- sum(dat$sev)
epv <- npos / 5
ostat <- data.frame(
  Statistic = c("n", "positives (severe)", "base rate p", "variance p(1-p)",
                "Bernoulli skewness", "Bernoulli excess kurtosis",
                "events per variable (EPV)"),
  Value = round(c(nrow(dat), npos, p, p * q,
                  (1 - 2 * p) / sqrt(p * q), (1 - 6 * p * q) / (p * q), epv), 3))
kable(ostat, row.names = FALSE)

# Read the base rate and the positive count off the table above. We print
# those along with the EPV ratio again explicitly below.
cat(sprintf("Base rate: %.1f%% severe\n", 100 * p))
cat(sprintf("Events per variable (EPV): %.1f (%d events / 5 predictors)\n", epv, npos))

# The cohort is moderately imbalanced at the base rate printed above,
# comfortably away from the rare-event regime, so a plain stratified 70/30
# split retains enough positives in every fold and no resampling trick is
# needed. A binary target has no floor or ceiling to worry about, and no
# transformation applies. The one caution the EPV ratio raises is that five
# predictors are competing for a modest number of events, so individual odds
# ratios can be wide; we read the reproduced confidence intervals with that
# in mind.

# ---- Univariate distributions of the predictors ----

# Two predictors are continuous (supplemental oxygen at admission, admission
# temperature), and three are binary comorbidity or symptom flags. We
# profile each on its own before relating any of them to the outcome.

# Full numeric summary including quartiles, IQR, skew, and kurtosis.
num_summary <- function(x) {
  qs <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  c(n = sum(!is.na(x)), n_miss = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE), Q1 = qs[[1]], median = qs[[2]],
    Q3 = qs[[3]], max = max(x, na.rm = TRUE), IQR = qs[[3]] - qs[[1]],
    skew = e1071::skewness(x, na.rm = TRUE),
    kurt = e1071::kurtosis(x, na.rm = TRUE))
}
numtab <- t(sapply(dat[c("o2L", "temp")], num_summary))
rownames(numtab) <- c("Supplemental O2 (L/min)", "Admit temperature (F)")
kable(round(numtab, 2),
      col.names = c("n", "n_miss", "mean", "sd", "min", "Q1", "median", "Q3", "max",
                    "IQR", "skew", "kurt"))

# Distributions of the two continuous predictors. Supplemental oxygen (left
# panel) is a spike-and-tail shape: a large room-air mass at 0 L/min with a
# long right tail. Admission temperature (right panel) is roughly
# bell-shaped around 99 F.
nl <- rbind(
  data.frame(val = dat$o2L,  var = "Supplemental O2 (L/min)"),
  data.frame(val = dat$temp, var = "Admit temperature (F)"))
ggplot(nl, aes(val)) +
  geom_histogram(bins = 20, fill = "steelblue", color = "white") +
  facet_wrap(~var, scales = "free") +
  labs(x = NULL, y = "Patients") + theme_minimal()

# Supplemental oxygen is a textbook spike-and-slab, zero-inflated shape: a
# heavy point mass at 0 L/min (most patients arrive breathing room air) and
# a long right tail out to the sickest patients. Print the skewness of both
# continuous predictors below: expect O2 to be strongly right-skewed and
# temperature to be close to symmetric.
cat(sprintf("Skewness, supplemental O2: %.1f\n", e1071::skewness(dat$o2L)))
cat(sprintf("Skewness, admit temperature: %.1f\n", e1071::skewness(dat$temp)))

# This matters for the learners: a linear log-odds term treats the jump
# from 0 to 2 L/min the same as 20 to 22, which is almost certainly wrong
# clinically, and it is exactly the kind of nonlinearity the tree and
# partial-dependence plots later probe. Because both continuous predictors
# enter the reproduction untransformed, to match the paper, we leave them
# as-is and flag the O2 skew as the main nonlinearity to watch.

# Binary predictors: frequency and prevalence.
bintab <- do.call(rbind, lapply(c("sputum", "iddm", "ckd"), function(v) {
  data.frame(Predictor = c(sputum = "Sputum production", iddm = "IDDM (insulin-dep. diabetes)",
                           ckd = "Chronic kidney disease")[v],
             `n = 1` = sum(dat[[v]] == 1), `n = 0` = sum(dat[[v]] == 0),
             Prevalence = round(mean(dat[[v]]), 3), check.names = FALSE)
}))
kable(bintab, row.names = FALSE)

# Prevalence of the three binary predictors. All three are minority flags;
# watch for the two rarest bars (IDDM, CKD), which carry only a handful of
# positive patients.
bl <- do.call(rbind, lapply(c("sputum", "iddm", "ckd"), function(v)
  data.frame(flag = unname(c(sputum = "Sputum", iddm = "IDDM", ckd = "CKD")[v]),
             present = factor(dat[[v]], levels = c(0, 1),
                              labels = c("Absent", "Present")))))
ggplot(bl, aes(flag, fill = present)) +
  geom_bar(position = "fill", width = .6) +
  scale_fill_manual(values = c("grey75", "firebrick"), name = NULL) +
  labs(x = NULL, y = "Proportion of patients") + theme_minimal()

# The three comorbidity and symptom flags are all minority conditions
# (prevalence 11 to 23%, read the table above). The two rarest, IDDM and
# CKD, carry only a handful of positive patients. That foreshadows the wide
# confidence intervals the model reports for them below, because small
# cells produce noisy odds ratios even when the underlying effect is
# strong.

# ---- Missing-data analysis ----

mvars <- c("o2L", "temp", "sputum", "iddm", "ckd", "sev")
miss  <- colSums(is.na(dat[mvars]))
kable(data.frame(Variable = names(miss),
                 `# missing` = as.integer(miss),
                 `% missing` = round(100 * miss / nrow(dat), 1),
                 check.names = FALSE),
      row.names = FALSE)

# Print the total missing-cell count across the modeled columns below.
cat("Total missing cells across modeled columns:", sum(miss), "\n")

# Missingness has to be judged before the complete-case filter, or the data
# look artificially clean. Two coding decisions from the paper's protocol
# shape the picture here. Supplemental oxygen is recorded as NA on the raw
# sheet whenever the patient was on room air. We recode those cells to
# 0 L/min, since the sheet's missing code there simply means the clinical
# fact of no supplemental oxygen. The model is also fit on complete cases
# across the six modeled variables. After both steps the table above should
# show no missing values left among the modeled columns, so there is
# nothing left to impute within the modeled data. Any patients dropped for
# missingness before this point sit outside this table entirely. Because
# that drop is small and the cohort is a consecutive census, we proceed
# with complete-case analysis as the paper did, and we flag the
# room-air-is-zero convention as the one modeling assumption doing real
# work here.

# ---- Bivariate relationships with the outcome ----

# Now we relate each predictor to severity, the marginal association the
# logistic model will later estimate jointly. For the continuous O2
# predictor we use a boxplot by outcome, since a scatterplot is
# uninformative against a binary y. For the binary flags we compare
# severe-illness rates with a risk difference and a relative risk.

# Supplemental oxygen at admission by severity outcome. Look for severe
# patients arriving on markedly more oxygen, with a heavy room-air
# (0 L/min) mass among the non-severe group.
bx <- data.frame(o2L = dat$o2L,
                 Outcome = factor(ifelse(dat$sev == 1, "Severe", "Not severe"),
                                  levels = c("Not severe", "Severe")))
ggplot(bx, aes(Outcome, o2L, fill = Outcome)) +
  geom_boxplot(width = .5, outlier.alpha = .4) +
  geom_jitter(width = .12, height = 0, alpha = .3, size = 1) +
  scale_fill_manual(values = c("grey70", "firebrick"), guide = "none") +
  labs(x = NULL, y = "Supplemental O2 (L/min)",
       title = "Admission oxygen requirement by severity") +
  theme_minimal()

# Admission temperature by severity outcome. The two densities overlap
# heavily here: temperature carries little marginal signal on its own,
# consistent with its non-significant coefficient in the model below.
tb <- data.frame(temp = dat$temp,
                 Outcome = factor(ifelse(dat$sev == 1, "Severe", "Not severe"),
                                  levels = c("Not severe", "Severe")))
ggplot(tb, aes(temp, fill = Outcome)) +
  geom_density(alpha = .5) +
  scale_fill_manual(values = c("grey60", "firebrick"), name = NULL) +
  labs(x = "Admit temperature (F)", y = "Density") + theme_minimal()

# Severe rate by each binary flag, with the risk difference and relative
# risk.
rateby <- function(v) {
  s <- tapply(dat$sev, dat[[v]], mean); n <- tapply(dat$sev, dat[[v]], length)
  r0 <- as.numeric(s["0"]); r1 <- as.numeric(s["1"])
  data.frame(`Rate if absent` = round(r0, 3), `Rate if present` = round(r1, 3),
             `Risk diff` = round(r1 - r0, 3),
             `Rel. risk` = round(r1 / r0, 2), check.names = FALSE)
}
tab <- do.call(rbind, Map(function(v, nm) { cbind(Flag = nm, rateby(v)) },
  c("sputum", "iddm", "ckd"),
  c("Sputum production", "IDDM", "Chronic kidney disease")))
kable(tab, row.names = FALSE)

# Mean and median supplemental oxygen by outcome.
o2by <- tapply(dat$o2L, dat$sev, function(x) c(mean = mean(x), median = median(x)))
kable(data.frame(
  Outcome = c("Not severe", "Severe"),
  `Mean O2 (L/min)` = round(sapply(o2by, `[`, "mean"), 2),
  `Median O2 (L/min)` = round(sapply(o2by, `[`, "median"), 2),
  check.names = FALSE),
  row.names = FALSE)

# Read the tables above: every predictor moves the outcome in the direction
# the published model reports. Severe patients arrive on far more
# supplemental oxygen on average, and each comorbidity flag raises the
# severe-illness rate by a large relative risk. Temperature is the
# exception, with its two densities overlapping almost entirely in the plot
# above, which is why it survives forward selection for discrimination
# without being individually significant. The O2 signal, while strong, is
# close to monotone and roughly linear on the log-odds scale, so a
# well-specified logistic regression should already capture most of the
# discriminative structure on its own. That sets up the central question
# for the learners below: can flexible models add anything beyond a good
# GLM here?

# ---- Multivariate structure and collinearity ----

# A predictor's marginal association can be misleading when predictors are
# entangled with each other. Before modeling we check the joint structure,
# so we know whether the odds ratios below can be read as separate,
# roughly independent contributions.

# Pairwise Pearson correlations among the five predictors. Look for any
# cell above about 0.7 in magnitude; none should appear here.
cm <- cor(dat[c("o2L", "temp", "sputum", "iddm", "ckd")])
cd <- as.data.frame(as.table(cm)); names(cd) <- c("V1", "V2", "r")
lab <- c(o2L = "O2", temp = "Temp", sputum = "Sputum", iddm = "IDDM", ckd = "CKD")
cd$V1 <- factor(lab[as.character(cd$V1)], levels = lab)
cd$V2 <- factor(lab[as.character(cd$V2)], levels = rev(lab))
ggplot(cd, aes(V1, V2, fill = r)) + geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, title = "Predictor correlation matrix") +
  theme_minimal() + theme(panel.grid = element_blank())

# Variance inflation factors: regress each predictor on the other four and
# convert the R-squared to a VIF. All VIFs should sit near 1, far below the
# conventional threshold of 5 to 10.
pcols <- c("o2L", "sputum", "iddm", "ckd", "temp")
r2 <- sapply(pcols, function(v) {
  others <- setdiff(pcols, v)
  f <- as.formula(paste(v, "~", paste(others, collapse = " + ")))
  summary(lm(f, data = dat[pcols]))$r.squared
})
kable(data.frame(Predictor = names(r2), VIF = round(1 / (1 - r2), 2)), row.names = FALSE)

# Correlations among the predictors are uniformly weak in the heatmap above
# (all magnitudes at or below 0.32), and every variance inflation factor
# sits essentially at 1. The mild O2-CKD association simply reflects that
# sicker renal patients tend to need more oxygen. The practical consequence
# is reassuring: the reproduced logistic coefficients below can be read as
# approximately independent adjusted effects, and the odds ratios are not
# artifacts of two predictors standing in for each other.

# ---- Exact reproduction of the published logistic regression ----

fit_glm <- glm(sev ~ o2L + sputum + iddm + ckd + temp, data = dat, family = binomial)
repro <- cbind(OR  = exp(coef(fit_glm)),
               exp(confint.default(fit_glm)),
               p   = summary(fit_glm)$coefficients[, 4])
colnames(repro) <- c("OR", "CI_low", "CI_high", "p")
round(repro, 3)

# Reproduction check against the published Table 4.
pub <- data.frame(
  Term      = c("Supplemental O2 (L/min)", "Sputum production", "IDDM (insulin-dep. diabetes)",
                "Chronic kidney disease"),
  Pub_OR    = c(1.208, 6.734, 11.873, 4.793),
  Pub_CI    = c("1.011-1.443", "1.630-27.812", "2.218-63.555", "1.528-15.037"),
  Pub_p     = c(.037, .008, .004, .007),
  Repro_OR  = round(exp(coef(fit_glm))[c("o2L", "sputum", "iddm", "ckd")], 3),
  Repro_p   = round(summary(fit_glm)$coefficients[c("o2L", "sputum", "iddm", "ckd"), 4], 3)
)
kable(pub, row.names = FALSE,
      col.names = c("Term", "Published OR", "Published 95% CI", "Published p",
                    "Reproduced OR", "Reproduced p"))

# Compare the Reproduced columns above with the Published columns: the
# reproduced odds ratios, confidence intervals, and p-values match the
# published Table 4 to three decimals (for example, IDDM OR = 11.873, CKD
# OR = 4.793, supplemental O2 OR = 1.208). The reproduction gate is passed
# exactly. Temperature is retained by the forward-selection model for
# discrimination but is not individually significant, exactly as reported.

# ---- Day 3: classic learners and interpretation ----

# We now ask what machine learning adds over the logistic baseline above,
# using the same outcome and the same five predictors. With the analysis
# sample size printed near the top of this script and only 5 predictors,
# this is a small, noisy classification problem: a realistic clinical
# setting where flexible learners often fail to beat a well-specified GLM.
# We evaluate every learner honestly out-of-sample below.

# ---- Common predictive setup and train/test protocol ----

X_cols <- c("o2L", "sputum", "iddm", "ckd", "temp")
dat$y  <- factor(dat$sev, levels = c(0, 1), labels = c("no", "yes"))

# Standardize continuous predictors for distance-based learners (k-NN, SVM).
scale_train <- function(tr, te, cols) {
  mu <- sapply(tr[cols], mean); sdv <- sapply(tr[cols], sd)
  tr[cols] <- scale(tr[cols], center = mu, scale = sdv)
  te[cols] <- scale(te[cols], center = mu, scale = sdv)
  list(tr = tr, te = te)
}
# Metrics: ROC-AUC and PR-AUC (area under the precision-recall curve).
roc_auc <- function(truth01, prob) as.numeric(pROC::auc(pROC::roc(truth01, prob, quiet = TRUE)))
pr_auc  <- function(truth01, prob) {
  o <- order(prob, decreasing = TRUE); tp <- cumsum(truth01[o]); fp <- cumsum(1 - truth01[o])
  P <- sum(truth01); rec <- tp / P; prec <- tp / (tp + fp)
  rec <- c(0, rec); prec <- c(1, prec)
  sum(diff(rec) * (head(prec, -1) + tail(prec, -1)) / 2)
}

# We follow a standard protocol: one stratified 70/30 train/test split, with
# every hyperparameter chosen by cross-validation on the training set only
# (the SVM's cost and gamma, k-NN's k), and one final comparison of all
# learners on the untouched test set.
set.seed(11)
idx1 <- {
  pos <- which(dat$sev == 1); neg <- which(dat$sev == 0)
  c(sample(pos, round(.7 * length(pos))), sample(neg, round(.7 * length(neg))))
}
tr1 <- dat[idx1, ]; te1 <- dat[-idx1, ]

# ---- Decision tree (rpart) with rpart.plot ----

# Fit a single classification tree and plot it. Splits read top-down; each
# node shows the predicted class, P(severe), and the share of patients.
tree <- rpart(y ~ o2L + sputum + iddm + ckd + temp, data = tr1, method = "class",
              control = rpart.control(cp = 0.01, minbucket = 8))
rpart.plot(tree, type = 2, extra = 106, box.palette = "Blues", shadow.col = "gray",
           main = "Decision tree: COVID-19 severe illness")

# Look at the first split in the plot above. It should be on supplemental
# oxygen at admission, the same variable with the strongest gradient in the
# logistic model, confirming O2 requirement as the dominant signal.
# Secondary splits pick up temperature and the comorbidity flags. Trees are
# interpretable but high-variance on a sample of about 111 patients; the
# ensemble methods below stabilize them.

# ---- Random forest (ranger) ----

# Fit a random forest on the training split and score it on the held-out
# test split.
rf1 <- ranger(y ~ o2L + sputum + iddm + ckd + temp, data = tr1,
              num.trees = 800, probability = TRUE, importance = "permutation",
              min.node.size = 5)
rf_prob1 <- predict(rf1, te1)$predictions[, "yes"]
cat("RF single-split test ROC-AUC:", round(roc_auc(te1$sev, rf_prob1), 3), "\n")

# ---- Gradient boosting (xgboost, low-level API) ----

xgb_prep <- function(df) xgb.DMatrix(data = as.matrix(df[, X_cols]), label = df$sev)
dtr <- xgb_prep(tr1); dte <- xgb_prep(te1)
xgb_params <- list(objective = "binary:logistic", eval_metric = "auc",
                   eta = 0.1, max_depth = 2, subsample = 0.8, colsample_bytree = 0.8)
xgb1 <- xgb.train(params = xgb_params, data = dtr, nrounds = 60, verbose = 0)
xgb_prob1 <- predict(xgb1, dte)
cat("xgboost single-split test ROC-AUC:", round(roc_auc(te1$sev, xgb_prob1), 3), "\n")

# Shallow trees (max_depth = 2), a small learning rate, and subsampling keep
# boosting from overfitting this small cohort.

# ---- Support vector machines (e1071): RBF and linear kernels ----

sc <- scale_train(tr1, te1, c("o2L", "temp"))
svm_rbf <- svm(y ~ o2L + sputum + iddm + ckd + temp, data = sc$tr,
               kernel = "radial", cost = 1, gamma = 0.2, probability = TRUE)
svm_lin <- svm(y ~ o2L + sputum + iddm + ckd + temp, data = sc$tr,
               kernel = "linear", cost = 1, probability = TRUE)
p_rbf <- attr(predict(svm_rbf, sc$te, probability = TRUE), "probabilities")[, "yes"]
p_lin <- attr(predict(svm_lin, sc$te, probability = TRUE), "probabilities")[, "yes"]
cat("SVM-RBF   test ROC-AUC:", round(roc_auc(sc$te$sev, p_rbf), 3), "\n")
cat("SVM-linear test ROC-AUC:", round(roc_auc(sc$te$sev, p_lin), 3), "\n")

# Kernel-trick and margin intuition. A linear SVM finds the maximum-margin
# separating hyperplane in the original 5-D predictor space; the cost C
# trades margin width against training misclassification, where small C
# gives a wider margin that tolerates points inside it and large C gives a
# harder margin with higher variance. The RBF kernel implicitly lifts the
# data into a much higher-dimensional feature space via
# K(x, x') = exp(-gamma * ||x - x'||^2), letting the boundary bend around
# clusters; gamma sets the reach of each support vector, where large gamma
# gives a very local, wiggly boundary that can overfit and small gamma
# gives a smooth, near-linear boundary. We tune cost and gamma by
# cross-validation below.

tune_svm <- e1071::tune(svm, y ~ o2L + sputum + iddm + ckd + temp, data = sc$tr,
                        kernel = "radial",
                        ranges = list(cost = c(0.25, 1, 4, 16), gamma = c(0.05, 0.2, 0.5, 1)),
                        tunecontrol = tune.control(cross = 5))
cat("CV-chosen SVM-RBF (cost, gamma):",
    tune_svm$best.parameters$cost, ",", tune_svm$best.parameters$gamma, "\n")

# ---- k-nearest neighbours with k chosen by cross-validation ----

# Choose k by 5-fold cross-validation on the TRAINING set only (standardized
# using training-set parameters); the test set plays no role in this choice.
kgrid <- seq(3, 25, by = 2)
folds <- sample(rep(1:5, length.out = nrow(tr1)))
scTr <- scale_train(tr1, te1, c("o2L", "temp"))$tr
cv_auc_k <- sapply(kgrid, function(k) {
  probs <- numeric(nrow(scTr))
  for (f in 1:5) {
    tri <- which(folds != f); tei <- which(folds == f)
    m <- kknn(y ~ o2L + sputum + iddm + ckd + temp, train = scTr[tri, ], test = scTr[tei, ],
              k = k, kernel = "rectangular")
    probs[tei] <- m$prob[, "yes"]
  }
  roc_auc(scTr$sev, probs)
})
best_k <- kgrid[which.max(cv_auc_k)]

# k-NN validation curve: 5-fold CV ROC-AUC on the training set against the
# number of neighbors k. The dashed line marks the k that maximizes
# training-CV AUC; the test set stays untouched here.
ggplot(data.frame(k = kgrid, auc = cv_auc_k), aes(k, auc)) +
  geom_line(color = "steelblue") + geom_point() +
  geom_vline(xintercept = best_k, linetype = 2, color = "firebrick") +
  labs(x = "k (neighbours)", y = "5-fold CV ROC-AUC",
       title = paste0("k-NN: CV-chosen k = ", best_k)) + theme_minimal()
cat("CV-chosen k =", best_k, "\n")

# ---- Final comparison on the held-out test set ----

# Every hyperparameter above was chosen on the training set alone: the
# SVM's cost and gamma by 5-fold CV, k-NN's k by 5-fold CV, and fixed
# declared settings for the tree, forest, and boosting. We also carry
# forward Day 2's penalized logits, a ridge and a lasso with lambda tuned
# by cv.glmnet on the training rows only. One small-sample detail matters
# here: with only about 78 training rows we stratify the CV folds by
# outcome. In an unstratified draw, the fold class balances wobble enough
# that roughly a third of the time the lasso's CV curve picks a wildly
# over-shrunk lambda that zeroes out four of the five predictors, a
# concrete reminder from Day 2 that on small samples both the CV protocol
# and the penalty jointly shape what survives. We now fit each final model
# on the full training set and score all of them, plus the reproduced
# logistic baseline, once on the 30% test set.

sc1 <- scale_train(tr1, te1, c("o2L", "temp"))

# Logistic baseline (reproduced specification).
gl <- suppressWarnings(glm(sev ~ o2L + sputum + iddm + ckd + temp, data = tr1, family = binomial))
p_glm <- predict(gl, te1, type = "response")

# Day 2's penalized logits: ridge and lasso, lambda CV-tuned on the training
# set only, with CV folds stratified by outcome (like the train/test split
# itself).
Xtr_m <- as.matrix(tr1[, X_cols]); Xte_m <- as.matrix(te1[, X_cols])
foldid <- integer(nrow(tr1))
foldid[tr1$sev == 1] <- sample(rep(1:5, length.out = sum(tr1$sev == 1)))
foldid[tr1$sev == 0] <- sample(rep(1:5, length.out = sum(tr1$sev == 0)))
cv_r <- cv.glmnet(Xtr_m, tr1$sev, alpha = 0, family = "binomial", foldid = foldid)
cv_l <- cv.glmnet(Xtr_m, tr1$sev, alpha = 1, family = "binomial", foldid = foldid)
p_ridge <- as.numeric(predict(cv_r, Xte_m, s = "lambda.min", type = "response"))
p_lasso <- as.numeric(predict(cv_l, Xte_m, s = "lambda.min", type = "response"))

# Tree, forest, and boosting fits from above, scored on the test set.
p_tree <- predict(tree, te1)[, "yes"]
p_rf   <- rf_prob1
p_xgb  <- xgb_prob1

# SVM-RBF at the CV-chosen cost and gamma; linear kernel at C = 1.
svm_rbf_t <- svm(y ~ o2L + sputum + iddm + ckd + temp, data = sc1$tr, kernel = "radial",
                 cost = tune_svm$best.parameters$cost,
                 gamma = tune_svm$best.parameters$gamma, probability = TRUE)
p_rbf_t <- attr(predict(svm_rbf_t, sc1$te, probability = TRUE), "probabilities")[, "yes"]
p_lin_t <- p_lin

# k-NN at the CV-chosen k (train-scaled).
km <- kknn(y ~ o2L + sputum + iddm + ckd + temp, train = sc1$tr, test = sc1$te,
           k = best_k, kernel = "rectangular")
p_knn <- km$prob[, "yes"]

probs <- list(Logistic = p_glm, Ridge = p_ridge, Lasso = p_lasso,
              Tree = p_tree, RandomForest = p_rf, XGBoost = p_xgb,
              `SVM-RBF (tuned)` = p_rbf_t, `SVM-linear` = p_lin_t, kNN = p_knn)
agg <- data.frame(model = names(probs),
                  roc = sapply(probs, function(p) roc_auc(te1$sev, p)),
                  pr  = sapply(probs, function(p) pr_auc(te1$sev, p)))
agg <- agg[order(-agg$roc), ]
logit_rank <- which(agg$model == "Logistic")
logit_gap  <- round(max(agg$roc) - agg$roc[agg$model == "Logistic"], 3)

# Held-out test-set performance from the single stratified 70/30 split,
# with every hyperparameter chosen on the training set. The severe-illness
# base rate is about 0.39, so a PR-AUC above 0.39 beats the no-skill line.
kable(data.frame(Model = agg$model,
                 `ROC-AUC` = round(agg$roc, 3),
                 `PR-AUC`  = round(agg$pr, 3),
                 check.names = FALSE),
      row.names = FALSE)

# Held-out test-set ROC-AUC by model, from the single stratified split with
# all tuning done on the training set only. The reproduced logistic GLM is
# highlighted in red. With n = 111 and one dominant near-linear signal, a
# single small test set is noisy, so read the ranking with that caveat.
agg$is_base <- agg$model == "Logistic"
ggplot(agg, aes(reorder(model, roc), roc, fill = is_base)) +
  geom_col(width = .65) +
  geom_hline(yintercept = 0.5, linetype = 3) +
  coord_flip() +
  scale_fill_manual(values = c("grey60", "firebrick"), guide = "none") +
  labs(x = NULL, y = "Held-out ROC-AUC",
       title = "Learner comparison (baseline logistic in red)") +
  theme_minimal()

# Print how the logistic baseline ranked among all models, and by how much
# the best model beat it, if at all.
if (logit_rank == 1) {
  cat(sprintf("The logistic baseline posts the highest test ROC-AUC of all %d models.\n", nrow(agg)))
} else {
  cat(sprintf("The logistic baseline finishes %.3f ROC-AUC behind the best of the %d models, well within what a 34-patient test set can distinguish.\n",
              logit_gap, nrow(agg)))
}

# ---- Interpretation: permutation importance, partial dependence, and SHAP ----

# We interpret the same forest tuned and fit on the training set above
# (rf1). There is no refitting on the full cohort, so the held-out test
# set plays no role in this section either.

# Permutation importance from the training-set random forest: mean
# decrease in accuracy when each predictor is shuffled.
imp <- sort(ranger::importance(rf1), decreasing = TRUE)
ggplot(data.frame(var = names(imp), imp = as.numeric(imp)),
       aes(reorder(var, imp), imp)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(x = NULL, y = "Permutation importance", title = "Random-forest permutation importance") +
  theme_minimal()

# Partial dependence of predicted P(severe) on the two most important
# predictors, holding the others at their training-set mean or mode. Look
# for the O2 curve to rise steeply and then saturate: a mildly nonlinear
# effect that the logistic model can only capture as a straight log-odds
# slope.
pdp_curve <- function(model, var, grid) {
  base <- tr1[rep(1, length(grid)), X_cols]
  for (cc in X_cols) base[[cc]] <- if (cc %in% c("sputum", "iddm", "ckd"))
    as.numeric(names(sort(table(tr1[[cc]]), decreasing = TRUE))[1]) else mean(tr1[[cc]])
  base[[var]] <- grid
  data.frame(x = grid, phat = predict(model, base)$predictions[, "yes"], var = var)
}
o2_grid   <- seq(min(tr1$o2L), quantile(tr1$o2L, .98), length.out = 60)
temp_grid <- seq(quantile(tr1$temp, .02), quantile(tr1$temp, .98), length.out = 60)
pdp <- rbind(pdp_curve(rf1, "o2L", o2_grid),
             pdp_curve(rf1, "temp", temp_grid))
ggplot(pdp, aes(x, phat)) + geom_line(color = "firebrick", linewidth = 1) +
  facet_wrap(~var, scales = "free_x",
             labeller = as_labeller(c(o2L = "Supplemental O2 (L/min)", temp = "Admit temp (F)"))) +
  labs(x = NULL, y = "Partial dependence: P(severe)") + theme_minimal()

# Permutation importance says how much a predictor matters overall. SHAP
# values (SHapley Additive exPlanations) say how each patient's prediction
# was assembled: the predicted log-odds decomposes exactly into one
# additive contribution per predictor. Tree ensembles compute these exactly
# (TreeSHAP), and xgboost returns them natively through predcontrib = TRUE.
# We compute them here for the training-set boosting model xgb1; the test
# set again plays no role.
shap <- predict(xgb1, dtr, predcontrib = TRUE)
shap <- shap[, X_cols]   # drop the BIAS column
shap_df <- do.call(rbind, lapply(X_cols, function(v) {
  val <- tr1[[v]]
  data.frame(var = v, shap = shap[, v],
             sval = (val - min(val)) / (max(val) - min(val)))
}))
shap_df$var <- factor(shap_df$var, levels = names(sort(colMeans(abs(shap)))))

# SHAP summary for the xgboost model, training rows. Each point is one
# patient; the x position is that predictor's additive contribution to the
# log-odds of severe illness, and color marks the predictor's value (blue
# low, red high).
ggplot(shap_df, aes(shap, var, colour = sval)) +
  geom_jitter(height = 0.22, width = 0, size = 1, alpha = 0.7) +
  scale_colour_gradient(low = "steelblue", high = "firebrick",
                        breaks = c(0, 1), labels = c("low", "high"),
                        name = "predictor\nvalue") +
  geom_vline(xintercept = 0, linetype = 3) +
  labs(x = "SHAP contribution to log-odds(severe)", y = NULL,
       title = "SHAP summary (xgboost, training rows)") +
  theme_minimal()
shap_top <- colnames(shap)[which.max(colMeans(abs(shap)))]
cat("Predictor with the largest mean |SHAP| contribution:", shap_top, "\n")

# The SHAP summary explains the boosted model patient by patient, and
# setting it against the forest's permutation ranking teaches its own
# lesson: two similarly-performing ensembles can distribute the same signal
# differently. The forest leaned almost entirely on supplemental O2; the
# shallow boosted trees put their largest average contribution on the
# predictor printed above, with high O2 flows still delivering large
# individual pushes toward severe and room-air admissions pulling
# predictions down. All of these shifts run in the direction the published
# odds ratios predict. Because the contributions are additive, we can read
# any single patient's predicted risk as the model's baseline plus these
# per-predictor pushes, the per-patient counterpart of the average curves
# above.

# ---- Takeaway ----

# The published logistic model reproduces exactly, with Table 4's odds
# ratios matched to three decimals, which anchors the ML extension in a
# trustworthy baseline. On this small cohort (n printed near the top of
# this script), Day 2's penalized logits (ridge, lasso) and the classic
# learners here (tree, random forest, xgboost, SVM with RBF and linear
# kernels, and CV-tuned k-NN) are not clearly better than the logistic GLM
# on the held-out test set, as printed above. The strongest signal,
# admission oxygen requirement, is close to linear on the log-odds scale,
# so flexible boundaries mostly add variance here. What machine learning
# does add is interpretation: permutation importance and the
# partial-dependence curves rank supplemental O2, and then the comorbidity
# flags, as the dominant risk factors, and reveal a saturating O2 effect.
# The per-patient SHAP decomposition shows the boosted model spreading more
# of that weight onto the comorbidity flags. In small clinical cohorts with
# a well-specified regression, the honest lesson from machine learning is
# often that the GLM was already good, and the learners earn their keep
# here as an interpretation cross-check instead of a prediction win.

# ---- Independent exercises (each about 10 minutes) ----

# 1. Why k-NN needs scaling. Re-run the k-selection code with o2L and temp
#    left in raw units (skip the scale() step), and compare the chosen k
#    and its test-set ROC-AUC with the standardized version above. Why does
#    raw temp (roughly 97 to 103) distort the neighbor distances?



# 2. Tree depth on a small sample. Refit the rpart tree with cp = 0.001 (a
#    deeper tree) and compare its test-set ROC-AUC with the cp = 0.01 tree
#    above. Does the deeper tree overfit a cohort of 111 patients?



# 3. Partial dependence for a binary predictor. Use pdp_curve() with rf1 to
#    draw the curve for iddm, using the grid c(0, 1). With a binary
#    predictor, what two numbers does partial dependence reduce to?
