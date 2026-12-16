# Gerber, Green & Larimer (2008), Social Pressure and Voter Turnout:
# Evidence from a Large-Scale Field Experiment
# Intro to Machine Learning, Bruce A. Desmarais
# Day 1: model evaluation
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

options(width = 80)
suppressPackageStartupMessages({
  library(ggplot2)
  library(sandwich)
  library(lmtest)
  library(pROC)
  library(knitr)
})
set.seed(42)

# ---- The study ----
# Citation. Alan S. Gerber, Donald P. Green, and Christopher W. Larimer
# (2008). "Social Pressure and Voter Turnout: Evidence from a Large-Scale
# Field Experiment." American Political Science Review 102(1): 33-48.
#
# The design. This is one of the most famous field experiments in modern
# social science. Ahead of the August 2006 primary election in Michigan, the
# authors randomly assigned 344,084 registered voters in 180,002 households,
# with randomization at the household level, to a no-mail Control condition
# or to one of four mailings sent shortly before the election, each turning
# up the dial of social pressure:
#
# 1. Civic Duty. A mailing that simply appeals to the recipient's sense of
#    civic duty ("Remember your rights and responsibilities as a citizen.
#    Remember to vote."). This is the baseline mobilization message.
# 2. Hawthorne. Adds mild surveillance: recipients are told they are part of
#    a study and that "You are being studied!"; their turnout will be
#    examined by researchers via public records. No information is
#    disclosed to anyone else.
# 3. Self. Adds self-monitoring: the mailing lists the recipient's own
#    household's past turnout (who voted in 2004, who did not) and promises
#    an updated mailing after the election showing whether each member
#    voted.
# 4. Neighbors. The maximal-pressure treatment: the mailing lists the recent
#    turnout of the recipient's household and of their neighbors, and
#    promises a follow-up mailing telling the whole neighborhood who voted.
#
# Because voting in the United States is a matter of public record, the
# threat to publicize turnout is credible. The design lets the authors
# measure, with experimental precision, how much social pressure, over and
# above a civic-duty appeal, moves people to the polls.
#
# Why it is a landmark. The result was enormous by the standards of the
# get-out-the-vote literature: the Neighbors mailing raised turnout by 8.1
# percentage points off a control base of 29.7%, an effect comparable to
# face-to-face canvassing, achieved with a single piece of mail costing
# pennies. The paper shaped the science of voter mobilization, spawning a
# large literature on social-pressure interventions, and it shaped practice:
# variants of the Neighbors letter have been used, sometimes controversially,
# in real campaigns. It is also a model of design-based inference: with
# random assignment, a simple difference in means is an unbiased causal
# estimate.
#
# The published quantities we reproduce below:
# - Table 2: the percentage voting in the August 2006 primary within each of
#   the five experimental groups (Control 29.7%; Civic Duty 31.5%; Hawthorne
#   32.2%; Self 34.5%; Neighbors 37.8%).
# - Table 3, model (a): OLS of the turnout indicator on the four treatment
#   dummies (Control as reference), with robust standard errors clustered on
#   household: Civic Duty .018, Hawthorne .026, Self .049, Neighbors .081,
#   all with clustered SEs of .003 and p < .001; N = 344,084 individuals.

# Read the data straight from the course repository.
ggl <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/data/ggl_individual.csv")
# Local alternative when working offline from the zip:
# ggl <- read.csv("data/ggl_individual.csv")

# Run this and read off the row and column counts: they tell you how big the
# file is before we touch the data.
dim(ggl)
cat(sprintf("Rows: %s, columns: %d\n", format(nrow(ggl), big.mark = ","), ncol(ggl)))

# ---- Data and codebook ----
# The unit of analysis is the individual registered voter, nested in
# households. The row and column counts printed above tell you the size of
# the file; the table below documents every column.
codebook <- data.frame(
  Variable = c("sex", "yob", "g2000, g2002, g2004",
               "p2000, p2002, p2004", "treatment", "cluster",
               "voted", "hh_id", "hh_size", "numberofnames",
               "p2004_mean", "g2004_mean", "X", "origorder"),
  Description = c(
    "male / female",
    "year of birth",
    "voted in the 2000/2002/2004 GENERAL election (yes/no)",
    "voted in the 2000/2002/2004 PRIMARY election (yes/no)",
    "experimental condition (Control + 4 mailings)",
    "grouping identifier from the assignment procedure",
    "OUTCOME: voted in the August 2006 primary (0/1)",
    "household identifier (randomization unit)",
    "number of registered voters in the household",
    "number of names shown on the Neighbors mailing",
    "household mean of p2004 (pre-treatment)",
    "household mean of g2004 (pre-treatment)",
    "empty unnamed column in the source file (dropped)",
    "original row order in the replication file"))
kable(codebook, caption = "Codebook for ggl_individual.csv.")

# Cleaning. Two things need fixing before we touch the data for real: the
# treatment labels carry a leading space (run the table below and look at
# the quotes), and the vote-history columns mix case, with p2004 recorded as
# "Yes"/"No" while the rest are lowercase "yes"/"no" and can carry stray
# whitespace. We also drop an empty unnamed column that came in from the
# source file as X.
table(ggl$treatment)          # note the leading space in every level
table(ggl$p2004)              # 'Yes'/'No' capitalization differs from the rest

ggl$X <- NULL                                     # drop the empty column
ggl$treatment <- trimws(ggl$treatment)            # strip the leading space
hist_vars <- c("g2000", "g2002", "g2004", "p2000", "p2002", "p2004")
for (v in hist_vars)                              # 'yes'/'Yes ' etc. -> 0/1
  ggl[[v]] <- as.integer(trimws(tolower(ggl[[v]])) == "yes")
ggl$treatment <- relevel(factor(ggl$treatment), ref = "Control")
ggl$age    <- 2006 - ggl$yob                      # age at the 2006 primary
ggl$female <- as.integer(ggl$sex == "female")
stopifnot(!anyNA(ggl[c("voted", "treatment", "age", hist_vars)]))

# One vote-history variable deserves a flag: g2004 equals 1 for every single
# row, which the cat() line below confirms. That is by design: the authors
# restricted the experimental universe to registered voters who had voted
# in the 2004 general election. A constant carries no information, so g2004
# is documented here but excluded from every model below; the five
# informative history indicators are g2000, g2002, p2000, p2002, p2004.
cat(sprintf("g2004 = 1 for %s of %s rows\n",
            format(sum(ggl$g2004), big.mark = ","),
            format(nrow(ggl), big.mark = ",")))

# ---- Descriptive analysis ----
# Before reproducing anything we get to know the data thoroughly. With an
# experiment the stakes of EDA are slightly different than with
# observational data: beyond documenting distributions, the key descriptive
# product is the balance check. Randomization should make the five groups
# look alike on everything determined before treatment, and we verify below
# that it does.

# ---- Experimental group sizes ----
grp_n <- as.data.frame(table(Condition = ggl$treatment),
                       responseName = "Individuals")
grp_hh <- tapply(ggl$hh_id, ggl$treatment,
                 function(x) length(unique(x)))
grp_n$Households <- as.integer(grp_hh[as.character(grp_n$Condition)])
grp_n$Share <- round(100 * grp_n$Individuals / nrow(ggl), 1)
kable(grp_n, caption =
  "Experimental group sizes: individuals, households, and percent of sample.")

# Look at the table above: the design is unbalanced on purpose. About 56% of
# the sample is Control, and each mailing goes to roughly 38,000 individuals
# in about 20,000 households. The cat() line below gives the total household
# count, which should match the paper's 180,002.
cat(sprintf("Total households: %s\n",
            format(length(unique(ggl$hh_id)), big.mark = ",")))

# ---- Turnout by experimental condition ----
# The single most important descriptive picture: the share voting in the
# August 2006 primary in each condition, with 95% confidence intervals. With
# group sizes in the tens of thousands the CIs are so tight in the plot
# below that they are barely visible, one of the luxuries of a
# 344,084-person experiment.
tb <- aggregate(voted ~ treatment, ggl, mean)
tb$n  <- as.integer(table(ggl$treatment)[as.character(tb$treatment)])
tb$se <- sqrt(tb$voted * (1 - tb$voted) / tb$n)
tb$lo <- tb$voted - 1.96 * tb$se
tb$hi <- tb$voted + 1.96 * tb$se
tb$treatment <- factor(tb$treatment, levels = c(
  "Control", "Civic Duty", "Hawthorne", "Self", "Neighbors"))
ggplot(tb, aes(x = treatment, y = voted)) +
  geom_col(fill = "steelblue", width = 0.65) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * voted)),
            vjust = -1.1, size = 3.2) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", 100 * x),
                     limits = c(0, 0.45)) +
  labs(x = NULL, y = "Voted in Aug 2006 primary",
       title = "Turnout rises with the social-pressure dosage") +
  theme_minimal(base_size = 11)

# The bar chart in the plot pane is the experiment's result: turnout climbs
# monotonically from Control (29.7%) through Civic Duty, Hawthorne, and Self
# to Neighbors (37.8%), exactly the ordering of social-pressure intensity.

# ---- Vote history ----
# The five informative history indicators record turnout in the 2000 and
# 2002 general elections and the 2000, 2002, and 2004 primaries.
hist5 <- c("g2000", "g2002", "p2000", "p2002", "p2004")
vh <- data.frame(
  Election = c("General 2000", "General 2002", "Primary 2000",
               "Primary 2002", "Primary 2004"),
  Voted_pct = round(100 * sapply(ggl[hist5], mean), 1))
kable(vh, row.names = FALSE, caption =
  "Share voting in each prior election (g2004 = 100% by sample construction).")

vh$Election <- factor(vh$Election, levels = vh$Election)
ggplot(vh, aes(x = Election, y = Voted_pct)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_text(aes(label = paste0(Voted_pct, "%")), vjust = -0.5, size = 3.2) +
  ylim(0, 100) +
  labs(x = NULL, y = "% voted", title = "Prior turnout by election") +
  theme_minimal(base_size = 11)

# The familiar American pattern appears in the plot above: general elections
# mobilize far more voters than primaries, roughly 70-85% versus roughly
# 25-40% in this sample of proven 2004-general voters. Primary turnout, the
# behavior the experiment targets, is the rare event.

# ---- Age ----
age_counts <- as.data.frame(table(age = ggl$age), stringsAsFactors = FALSE)
age_counts$age <- as.integer(age_counts$age)
ggplot(age_counts, aes(x = age, y = Freq)) +
  geom_col(fill = "steelblue", width = 1) +
  labs(x = "Age in 2006", y = "Registered voters",
       title = "Age distribution") +
  theme_minimal(base_size = 11)
summary(ggl$age)

# The histogram above shows a registration-list sample that skews
# middle-aged and older, consistent with the summary() output printed just
# above the histogram.

age_to <- aggregate(voted ~ age, ggl, mean)
age_to$n <- as.integer(table(ggl$age)[as.character(age_to$age)])
age_to <- age_to[age_to$n >= 200, ]
ggplot(age_to, aes(x = age, y = voted)) +
  geom_point(colour = "steelblue", size = 1) +
  geom_smooth(method = "loess", se = FALSE, colour = "grey30",
              linewidth = 0.7) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", 100 * x)) +
  labs(x = "Age in 2006", y = "Turnout, Aug 2006 primary",
       title = "Turnout by age is strongly nonlinear") +
  theme_minimal(base_size = 11)

# This plot keeps only ages with at least 200 voters, so the loess curve is
# not driven by a handful of very old or very young respondents. Turnout
# rises steeply with age from the 20s into the 60s and 70s and then bends
# back down, a strong, visibly nonlinear relationship. Keep this plot in
# mind: in the bias-variance section below, the degree of a polynomial in
# age becomes our bias-variance knob.

# ---- Turnout by past-vote count ----
# Summing the five informative history indicators gives each voter a
# past-vote count from 0 to 5, a one-number habit measure.
ggl$past_votes <- rowSums(ggl[hist5])
pc <- aggregate(voted ~ past_votes, ggl, mean)
pc$n <- as.integer(table(ggl$past_votes))
kable(data.frame(Past_votes = pc$past_votes,
                        N = format(pc$n, big.mark = ","),
                        Turnout_2006_pct = round(100 * pc$voted, 1)),
             caption = "2006 primary turnout by past-vote count (0-5 prior elections).")

ggplot(pc, aes(x = past_votes, y = voted)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * voted)),
            vjust = -0.5, size = 3.2) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", 100 * x),
                     limits = c(0, 0.75)) +
  scale_x_continuous(breaks = 0:5) +
  labs(x = "Prior elections voted in (of 5)", y = "Turnout, Aug 2006",
       title = "Voting is a habit") +
  theme_minimal(base_size = 11)

# The gradient printed in the table and shown in the plot is enormous. The
# cat() line below prints the two endpoints: turnout among those with no
# prior votes, and turnout among those who voted in all five prior
# elections. Past behavior dwarfs any treatment effect as a predictor; the
# Neighbors mailing moves turnout 8 points, while vote history spans more
# than 40. This asymmetry is the engine of the predictive modeling later in
# this script.
cat(sprintf("Turnout with 0 prior votes: %.0f%%; with 5 prior votes: %.0f%%\n",
            100 * pc$voted[1], 100 * pc$voted[6]))

# ---- Household size ----
hh_tab <- as.data.frame(table(hh_size = ggl$hh_size),
                        responseName = "Individuals")
hh_tab$Pct <- round(100 * hh_tab$Individuals / nrow(ggl), 2)
kable(hh_tab, caption =
  "Individuals by household size (number of registered voters at the address).")

# Almost everyone lives in a one- or two-voter household, a consequence of
# the authors' screening of the registration list. Household structure
# matters for two reasons: treatment was assigned at the household level,
# so everyone in a household gets the same condition, and household
# members' turnout is correlated. Both facts will force us to cluster
# standard errors on households in the reproduction below, and to split
# train/test sets on households in the evaluation section.

# ---- Balance check: covariates across conditions ----
# The whole point of randomization is that pre-treatment covariates should
# be near-identical across conditions. We check age, sex, household size,
# and all five history indicators.
bal_vars <- c("age", "female", "hh_size", hist5)
bal <- sapply(split(ggl[bal_vars], ggl$treatment), colMeans)
bal <- bal[, c("Control", "Civic Duty", "Hawthorne", "Self", "Neighbors")]
kable(round(bal, 3), caption =
  "Balance check: pre-treatment covariate means by experimental condition.")

# Balance holds to the third decimal place in essentially every cell above:
# mean age varies by a few tenths of a year across groups, and the history
# indicators by a few tenths of a percentage point. This is what a
# well-executed randomization looks like, and it is why the raw turnout
# differences in the earlier bar chart can be read directly as causal
# effects.

# ---- Co-occurrence of the vote-history indicators ----
# How do the five history indicators relate to each other and to the
# outcome? For binary variables the Pearson correlation is the phi
# coefficient.
cm <- cor(ggl[c(hist5, "voted")])
cl <- as.data.frame(as.table(cm))
names(cl) <- c("V1", "V2", "r")
ggplot(cl, aes(V1, V2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.8) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL,
       title = "Vote-history co-occurrence (phi coefficients)") +
  theme_minimal(base_size = 10)

# Every pairwise correlation in the heatmap above is positive: habitual
# voters vote everywhere. The cat() lines below print the range among the
# five history indicators (excluding the diagonal and the outcome column)
# and the correlation of p2004 with the 2006 outcome specifically. Primaries
# correlate more strongly with other primaries than with generals, and no
# pair is close to collinear, so all five can enter a model together. The
# primary indicators, especially p2004, are the strongest single predictors
# of 2006 primary turnout: like predicts like.
hist_only <- cm[hist5, hist5]
cat(sprintf("Range of pairwise history-indicator correlations: %.2f to %.2f\n",
            min(hist_only[upper.tri(hist_only)]),
            max(hist_only[upper.tri(hist_only)])))
cat(sprintf("Correlation of p2004 with the 2006 outcome: %.2f\n",
            cm["p2004", "voted"]))

# ---- Reading the descriptives as a whole ----
# Pulling the EDA together: the outcome is a moderately rare binary event
# with a base rate around 32%, and the five conditions are cleanly balanced
# on everything pre-treatment, so raw group differences are causal. Turnout
# climbs monotonically with social-pressure dosage. On the predictive side,
# the strongest signals in the data are not the experimental treatments:
# past turnout, with a 40-plus-point gradient, and age, with a strong curved
# profile, dominate the 2-to-8-point treatment contrasts. The household
# structure, shared treatment and correlated behavior within addresses,
# warns us that both inference and evaluation must respect the household
# clustering. All of this scripts what follows.

# ---- Reproduction of the published results ----

# ---- Table 2: percentage voting by experimental group ----
# The paper's Table 2 reports the share voting in the August 2006 primary in
# each group. We compute it and set it beside the published values.
pub_grp <- c("Control", "Civic Duty", "Hawthorne", "Self", "Neighbors")
pub_pct <- c(29.7, 31.5, 32.2, 34.5, 37.8)
pub_N   <- c(191243, 38218, 38204, 38218, 38201)

comp_pct <- round(100 * tapply(ggl$voted, ggl$treatment, mean)[pub_grp], 1)
comp_N   <- as.integer(table(ggl$treatment)[pub_grp])

t2 <- data.frame(Group = pub_grp,
                 Published_pct = pub_pct, Computed_pct = as.numeric(comp_pct),
                 Published_N = pub_N, Computed_N = comp_N)
kable(t2, row.names = FALSE, caption =
  "Table 2 reproduction: percentage voting and N by experimental group, published vs. computed.")

# Reproduction gate 1: Table 2 must match exactly at printed precision.
stopifnot(max(abs(as.numeric(comp_pct) - pub_pct)) < 1e-9,
          identical(comp_N, as.integer(pub_N)))

# Every percentage in the table above matches the published value exactly
# at the paper's printed precision, and every group N matches exactly. The
# cat() line below prints the Neighbors-minus-Control contrast: the paper's
# headline 8.1-point effect, straight from the raw means.
cat(sprintf("Neighbors - Control turnout gap: %.1f percentage points\n",
            comp_pct["Neighbors"] - comp_pct["Control"]))

# ---- Table 3, model (a): OLS with household-clustered standard errors ----
# Table 3(a) regresses the turnout indicator on the four treatment dummies,
# with Control as the reference. Because treatment was randomized by
# household and household members' outcomes are correlated, the paper
# reports robust standard errors clustered on household; we do the same via
# sandwich::vcovCL().
m_t3 <- lm(voted ~ treatment, data = ggl)
ct   <- coeftest(m_t3, vcov = vcovCL(m_t3, cluster = ~ hh_id))
ct

rows    <- paste0("treatment", c("Civic Duty", "Hawthorne", "Self", "Neighbors"))
pub_b   <- c(0.018, 0.026, 0.049, 0.081)
pub_se  <- c(0.003, 0.003, 0.003, 0.003)
comp_b  <- ct[rows, "Estimate"]
comp_se <- ct[rows, "Std. Error"]

t3 <- data.frame(
  Term = c("Civic Duty", "Hawthorne", "Self", "Neighbors"),
  Published_b  = pub_b,  Computed_b  = round(comp_b, 4),
  Published_SE = pub_se, Computed_SE = round(comp_se, 4),
  p = signif(ct[rows, "Pr(>|t|)"], 2))
kable(t3, row.names = FALSE, caption =
  "Table 3, model (a) reproduction: OLS treatment effects with household-clustered SEs, published vs. computed. N = 344,084 individuals; all p < .001.")

# Reproduction gate 2: coefficients and clustered SEs must round to the
# published three-decimal values.
stopifnot(max(abs(round(comp_b, 3)  - pub_b))  < 1e-9,
          max(abs(round(comp_se, 3) - pub_se)) < 1e-9,
          nobs(m_t3) == 344084)

# The fresh fit printed above is a digit-perfect match to the paper's
# printed precision (.018/.026/.049/.081, all SEs .003), on the full sample,
# all p < .001. The cat() line below prints the four coefficients and the
# range of the clustered SEs from this fit, and the sample size. Both
# stopifnot() gates passed without error, so the reproduction gate is
# passed, and this fitted experiment is the anchor for everything below.
cat(sprintf(
  "Computed effects: Civic Duty %.4f, Hawthorne %.4f, Self %.4f, Neighbors %.4f\n",
  comp_b[1], comp_b[2], comp_b[3], comp_b[4]))
cat(sprintf("Clustered SEs range from %.4f to %.4f, on %s individuals\n",
            min(comp_se), max(comp_se), format(nobs(m_t3), big.mark = ",")))

# ---- Day 1: Model evaluation, from average effects to individual predictions ----
# The experiment answers a causal question superbly: sending the Neighbors
# mailing raises turnout by 8.1 points on average. This section asks the
# predictive question instead: given what we know about a registered voter,
# their vote history, age, sex, household, and which mailing (if any) they
# received, can we predict whether that particular person will vote? The
# two questions are different, and the EDA told us why: the treatments
# shift turnout by 2 to 8 points, but vote history spans 40-plus points. A
# good predictor of turnout may lean mostly on variables the experiment
# never manipulated. We build the standard Day-1 evaluation toolkit, train/
# test splits, cross-validation, the bias-variance tradeoff, ROC and
# precision-recall, and calibration, on top of the reproduced experiment.

# ---- The model ladder and the metrics ----
# We compare four logistic-regression models of voted, each adding
# information:
#
# 1. Baseline: intercept only, predict the base rate for everyone.
# 2. Treatment only: the experiment's information set, the four dummies.
# 3. + Vote history: adds the five informative history indicators.
# 4. Full: adds age (with a quadratic), sex, and household size.
#
# Because the outcome is binary we score models with log-loss, the average
# negative log-likelihood of the observed outcome under the predicted
# probability. Lower log-loss is better, and it punishes confident wrong
# predictions hard. We also use AUC, the probability that a random voter is
# ranked above a random non-voter, where 0.5 is coin-flipping. Later we add
# the Brier score for calibration.
logloss <- function(y, p) {
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
auc_of <- function(y, p) {
  if (length(unique(p)) < 2) return(0.5)   # constant predictor: chance
  as.numeric(pROC::auc(y, p, quiet = TRUE, direction = "<"))
}
f_treat <- voted ~ treatment
f_hist  <- voted ~ treatment + g2000 + g2002 + p2000 + p2002 + p2004
f_full  <- update(f_hist, . ~ . + poly(age, 2) + female + hh_size)

# ---- An honest train/test split, by household ----
# We hold out 30% of the data as a test set. But we do not sample
# individuals; we sample households. Treatment is assigned by household and
# turnout is correlated within households (spouses tend to vote, or not,
# together). If we split individuals, one member of a household could land
# in training and the other in test; the model would be graded partly on
# households it has effectively already seen, and the test score would be
# optimistically biased by this leakage. Splitting on the randomization and
# clustering unit keeps the test set genuinely unseen. The general rule:
# split on the unit whose observations are dependent.
set.seed(2006)
hh_ids   <- unique(ggl$hh_id)
tr_hh    <- sample(hh_ids, round(0.70 * length(hh_ids)))
in_train <- ggl$hh_id %in% tr_hh
train <- ggl[in_train, ]
test  <- ggl[!in_train, ]
c(train_ind = nrow(train), test_ind = nrow(test),
  train_hh = length(unique(train$hh_id)),
  test_hh  = length(unique(test$hh_id)))

p_base  <- rep(mean(train$voted), nrow(test))       # model 1: base rate
m_tr    <- glm(f_treat, train, family = binomial)   # model 2
m_hi    <- glm(f_hist,  train, family = binomial)   # model 3
m_fu    <- glm(f_full,  train, family = binomial)   # model 4
p_tr <- predict(m_tr, test, type = "response")
p_hi <- predict(m_hi, test, type = "response")
p_fu <- predict(m_fu, test, type = "response")

split_tab <- data.frame(
  Model = c("1. Baseline (intercept)", "2. Treatment only",
            "3. + Vote history", "4. Full (+ age, sex, hh size)"),
  LogLoss = round(c(logloss(test$voted, p_base), logloss(test$voted, p_tr),
                    logloss(test$voted, p_hi),   logloss(test$voted, p_fu)), 4),
  AUC     = round(c(auc_of(test$voted, p_base), auc_of(test$voted, p_tr),
                    auc_of(test$voted, p_hi),   auc_of(test$voted, p_fu)), 3))
kable(split_tab, caption =
  "Held-out (30% of households) test performance of the model ladder.")

# Look at the AUC column above. The treatment dummies, the entire causal
# content of the experiment, move the AUC from 0.500 to only a little
# higher: knowing which mailing someone received barely helps you guess
# whether they will vote, even though it shifts the probability causally.
# Vote history is where the predictive action is, and demographics add a
# further increment. Big average effects and big predictive power are
# simply different things. The cat() line below prints the treatment-only
# and history-model AUCs from the table.
cat(sprintf("AUC, treatment only: %.2f; AUC, + vote history: %.2f\n",
            split_tab$AUC[2], split_tab$AUC[3]))

# ---- 10-fold cross-validation of the ladder ----
# A single split is one random draw; cross-validation uses every household
# in both roles. We assign each household (again: the clustering unit, not
# the individual) to one of K = 10 folds; each fold takes a turn as the test
# set. We pool the out-of-fold predictions so every individual is predicted
# exactly once, by a model that never saw their household.
K <- 10
set.seed(2008)
fold_of_hh <- sample(rep(1:K, length.out = length(hh_ids)))
ggl$fold <- fold_of_hh[match(ggl$hh_id, hh_ids)]
kable(t(as.matrix(table(Fold = ggl$fold))), caption =
  "Individuals per household-level fold (folds are equal in households, so individual counts vary slightly).")

n <- nrow(ggl)
cv_p <- matrix(NA_real_, n, 4,
               dimnames = list(NULL, c("base", "treat", "hist", "full")))
for (k in 1:K) {
  tri <- ggl$fold != k; tei <- !tri
  cv_p[tei, "base"]  <- mean(ggl$voted[tri])
  cv_p[tei, "treat"] <- predict(glm(f_treat, ggl[tri, ], family = binomial),
                                ggl[tei, ], type = "response")
  cv_p[tei, "hist"]  <- predict(glm(f_hist,  ggl[tri, ], family = binomial),
                                ggl[tei, ], type = "response")
  cv_p[tei, "full"]  <- predict(glm(f_full,  ggl[tri, ], family = binomial),
                                ggl[tei, ], type = "response")
}
cv_tab <- data.frame(
  Model   = split_tab$Model,
  CV_LogLoss = round(apply(cv_p, 2, logloss, y = ggl$voted), 4),
  CV_AUC     = round(apply(cv_p, 2, auc_of,  y = ggl$voted), 3),
  row.names = NULL)
kable(cv_tab, caption =
  "10-fold cross-validated (household folds, pooled out-of-fold) log-loss and AUC for the model ladder.")

# The CV numbers above agree with the single split to the third decimal;
# with 344,084 observations, evaluation noise is tiny. The story is
# identical: each rung of the ladder helps, and history helps most. The
# full model wins on both metrics.

# ---- Bias-variance: a validation curve in the age polynomial ----
# The turnout-age profile in the EDA was strongly curved, so some
# flexibility in age must help, but how much? We take the full model and
# sweep the degree of the age polynomial from 1 (a straight line in the
# log-odds: most rigid, most bias) upward until the cross-validated loss
# stops improving and turns back up (most variance), recording the training
# log-loss (fit and scored on all rows) and the cross-validated log-loss
# (household folds as above) at each degree.
degs <- 1:14
form_deg <- function(p)
  update(f_hist, as.formula(paste(
    ". ~ . + poly(age,", p, ") + female + hh_size")))
vc <- data.frame(degree = degs, Train = NA_real_, CV = NA_real_,
                 CV_se = NA_real_)
for (i in seq_along(degs)) {
  p <- degs[i]
  fit_all <- glm(form_deg(p), ggl, family = binomial)
  vc$Train[i] <- logloss(ggl$voted, fitted(fit_all))
  fold_ll <- numeric(K)
  for (k in 1:K) {
    tri <- ggl$fold != k; tei <- !tri
    fit <- glm(form_deg(p), ggl[tri, ], family = binomial)
    fold_ll[k] <- logloss(ggl$voted[tei],
                          predict(fit, ggl[tei, ], type = "response"))
  }
  vc$CV[i]    <- mean(fold_ll)
  vc$CV_se[i] <- sd(fold_ll) / sqrt(K)
}
best_deg <- vc$degree[which.min(vc$CV)]
# One-standard-error rule: simplest degree whose CV loss is within one SE
# of the minimum. This is the standard guard against chasing noise in a
# flat region.
thresh   <- min(vc$CV) + vc$CV_se[which.min(vc$CV)]
best_1se <- min(vc$degree[vc$CV <= thresh])
cat(sprintf("CV-minimum degree: %d; one-SE degree: %d\n", best_deg, best_1se))

vl <- rbind(data.frame(degree = vc$degree, LogLoss = vc$Train,
                       Curve = "Training (in-sample)"),
            data.frame(degree = vc$degree, LogLoss = vc$CV,
                       Curve = "Cross-validated (held-out)"))
ggplot(vl, aes(degree, LogLoss, colour = Curve)) +
  geom_line(linewidth = 0.8) + geom_point() +
  geom_errorbar(data = data.frame(degree = vc$degree, LogLoss = vc$CV,
                    Curve = "Cross-validated (held-out)",
                    lo = vc$CV - vc$CV_se, hi = vc$CV + vc$CV_se),
                aes(ymin = lo, ymax = hi), width = 0.25, linewidth = 0.4) +
  geom_vline(xintercept = best_deg,  linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = best_1se, linetype = "dotted", colour = "grey20") +
  scale_x_continuous(breaks = degs) +
  labs(x = "age polynomial degree, more flexible to the right",
       y = "log-loss", colour = NULL,
       title = paste0("CV minimum at degree ", best_deg,
                      " (dashed); one-SE choice degree ", best_1se,
                      " (dotted)")) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")

kable(data.frame(degree = vc$degree,
                        Train_LogLoss = round(vc$Train, 5),
                        CV_LogLoss    = round(vc$CV, 5)),
             caption = "Validation-curve values: training vs. cross-validated log-loss by age-polynomial degree.")

# Three things to notice in the plot and table above. First, the familiar
# mechanics: training loss falls monotonically with degree, because
# flexibility always fits the data it sees at least as well, while CV loss
# drops sharply as the polynomial captures the real curvature in the age
# profile, bottoms out, and then turns back up as still-higher degrees chase
# noise. We deliberately extended the sweep past the minimum until that
# upturn became visible. Second, the minimum sits in a flat, noisy region:
# several adjacent degrees are within one standard error of it, shown by the
# error bars. The one-standard-error rule picks the simplest model whose CV
# loss is within one SE of the minimum, printed above as the one-SE degree.
# That is the model we carry forward below. Third, a lesson about sample
# size and variance: at n = 344,084 the upturn is shallow, because
# overfitting is a ratio of flexibility to data. Shrink the data and the
# same sweep produces the textbook U shape. The next block repeats the
# exercise on a random subsample of roughly 1,500 households (about 2,900
# individuals).
set.seed(7)
hh_sub  <- sample(unique(ggl$hh_id), 1500)
sub     <- ggl[ggl$hh_id %in% hh_sub, ]
fold_s  <- sample(rep(1:K, length.out = length(hh_sub)))
sub$fold <- fold_s[match(sub$hh_id, hh_sub)]
degs_s  <- 1:12
vcs <- data.frame(degree = degs_s, Train = NA_real_, CV = NA_real_)
for (i in seq_along(degs_s)) {
  p <- degs_s[i]
  fit_all <- suppressWarnings(glm(form_deg(p), sub, family = binomial))
  vcs$Train[i] <- logloss(sub$voted, fitted(fit_all))
  oof <- numeric(nrow(sub))
  for (k in 1:K) {
    tri <- sub$fold != k
    fit <- suppressWarnings(glm(form_deg(p), sub[tri, ], family = binomial))
    oof[!tri] <- suppressWarnings(
      predict(fit, sub[!tri, ], type = "response"))
  }
  vcs$CV[i] <- logloss(sub$voted, oof)
}
vls <- rbind(data.frame(degree = vcs$degree, LogLoss = vcs$Train,
                        Curve = "Training (in-sample)"),
             data.frame(degree = vcs$degree, LogLoss = vcs$CV,
                        Curve = "Cross-validated (held-out)"))
ggplot(vls, aes(degree, LogLoss, colour = Curve)) +
  geom_line(linewidth = 0.8) + geom_point() +
  geom_vline(xintercept = vcs$degree[which.min(vcs$CV)],
             linetype = "dashed", colour = "grey40") +
  scale_x_continuous(breaks = degs_s) +
  labs(x = "age polynomial degree", y = "log-loss", colour = NULL,
       title = sprintf(
         "Same sweep, n = %s: the classic U (CV minimum at degree %d)",
         format(nrow(sub), big.mark = ","),
         vcs$degree[which.min(vcs$CV)])) +
  theme_minimal(base_size = 11) + theme(legend.position = "top")

# With about 1% of the data, the plot above shows the classic U in force:
# CV log-loss is minimized at a much lower degree and blows up quickly
# beyond it, while training loss keeps falling. Overfitting is a ratio of
# flexibility to data, and this plot is the small-sample counterpart to the
# shallow upturn we saw on the full 344,084-row sample. The chosen degree
# from the full-sample sweep is not an ornament: we carry the one-SE model
# forward, and everything in the rest of this script, ROC, precision-
# recall, and calibration, is that model, refit on the training households
# only and scored on the untouched test households.

# ---- Testing the CV-chosen model out of sample: ROC and precision-recall ----
# Does the degree chosen by cross-validation actually validate on data it
# never touched? Before the curves, the direct check: test-set log-loss and
# AUC for the rigid (degree-1), one-SE-chosen, CV-minimum, and most-flexible
# (degree-14) versions of the full model, each fit on training households
# only.
deg_check <- unique(c(1, best_1se, best_deg, 14))
tab <- data.frame(degree = deg_check, Test_LogLoss = NA_real_,
                  Test_AUC = NA_real_)
for (i in seq_along(deg_check)) {
  m <- suppressWarnings(
    glm(form_deg(deg_check[i]), train, family = binomial))
  pp <- suppressWarnings(predict(m, test, type = "response"))
  tab$Test_LogLoss[i] <- logloss(test$voted, pp)
  tab$Test_AUC[i] <- as.numeric(
    pROC::auc(pROC::roc(test$voted, pp, quiet = TRUE, direction = "<")))
}
kable(tab, digits = 5,
  caption = "Out-of-sample check of the CV choice on untouched test households: the one-SE degree matches the CV-minimum degree to the fourth decimal at a fraction of the flexibility; degree 14 buys nothing.")

# The table above shows the one-SE model performing indistinguishably from
# the CV minimum on the untouched test households, at a fraction of the
# flexibility: cross-validation plus the one-SE rule did their job. We now
# evaluate this model, the full logit at the one-SE age degree, on the
# held-out household test set from the single split, starting with the ROC
# curve: the tradeoff between the true-positive rate and the false-positive
# rate as the classification threshold sweeps from 1 to 0.
m_best  <- glm(form_deg(best_1se), train, family = binomial)
p_best  <- predict(m_best, test, type = "response")
cat(sprintf("Test-set turnout base rate: %.1f%%\n", 100 * mean(test$voted)))
roc_best <- pROC::roc(test$voted, p_best,  quiet = TRUE, direction = "<")
roc_tr   <- pROC::roc(test$voted, p_tr,    quiet = TRUE, direction = "<")
plot(roc_best, col = "steelblue", lwd = 2, legacy.axes = TRUE,
     main = sprintf("ROC, held-out test set (full AUC = %.3f)",
                    as.numeric(pROC::auc(roc_best))))
plot(roc_tr, col = "firebrick", lwd = 2, add = TRUE)
legend("bottomright", lwd = 2, col = c("steelblue", "firebrick"),
       legend = c(sprintf("Full model (AUC = %.3f)",
                          as.numeric(pROC::auc(roc_best))),
                  sprintf("Treatment only (AUC = %.3f)",
                          as.numeric(pROC::auc(roc_tr)))), bty = "n")

# Look at the plot above: the full model dominates the treatment-only model
# everywhere, while the treatment-only curve hugs the diagonal, showing that
# experimental assignment alone barely ranks voters above non-voters. With
# the base rate printed above, roughly one voter for every two non-voters,
# the ROC curve can flatter a model, because the false-positive rate has a
# large denominator of non-voters. The precision-recall curve asks the
# question a campaign would ask instead: of the people the model flags as
# likely voters, what share actually vote (precision), and what share of
# all actual voters do we capture (recall)?
ord  <- order(p_best, decreasing = TRUE)
yy   <- test$voted[ord]
tp   <- cumsum(yy)
prec <- tp / seq_along(yy)
rec  <- tp / sum(yy)
cat(sprintf("Precision among the top 5%% of ranked prospects: %.0f%%\n",
            100 * prec[round(0.05 * length(yy))]))
thin <- seq(1, length(yy), by = 200)     # thin for plotting only
pr <- data.frame(recall = rec[thin], precision = prec[thin])
base_rate <- mean(test$voted)
ggplot(pr, aes(recall, precision)) +
  geom_line(colour = "steelblue", linewidth = 0.9) +
  geom_hline(yintercept = base_rate, linetype = "dashed",
             colour = "grey40") +
  annotate("text", x = 0.15, y = base_rate - 0.035, size = 3.2,
           label = sprintf("base rate = %.3f", base_rate)) +
  ylim(0, 1) +
  labs(x = "Recall (share of actual voters captured)",
       y = "Precision (share of flagged who vote)",
       title = "Precision-recall, full model, held-out test set") +
  theme_minimal(base_size = 11)

# The dashed line in the plot above is the base rate, the precision you get
# from flagging everyone. Among the model's top-ranked prospects, precision
# is high, more than double the base rate (see the cat() line above for the
# exact top-5% figure), and the curve degrades gracefully toward the base
# rate as recall approaches 1. Any threshold is a business decision: a
# campaign with money for one mailing per ten households wants the
# high-precision end; a canvass that must reach every plausible voter
# accepts lower precision for high recall.

# ---- Calibration and the Brier score ----
# AUC only checks ranking. Calibration checks the probabilities themselves:
# among people to whom the model assigns, say, a 40% chance of voting, do
# about 40% actually vote? We bin the test set into deciles of predicted
# probability and plot the mean prediction against the observed turnout in
# each bin. Experimental data makes this exercise especially clean: the
# predictions embed causal treatment contrasts we know are right on
# average, so a well-specified model should sit on the 45-degree line.
dec <- cut(p_best, quantile(p_best, 0:10 / 10), include.lowest = TRUE)
cal <- data.frame(
  mean_pred = tapply(p_best, dec, mean),
  obs_rate  = tapply(test$voted, dec, mean),
  n         = as.integer(table(dec)))
ggplot(cal, aes(mean_pred, obs_rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "grey50") +
  geom_point(colour = "steelblue", size = 2.4) +
  geom_line(colour = "steelblue", linewidth = 0.6) +
  coord_equal(xlim = c(0, 0.8), ylim = c(0, 0.8)) +
  labs(x = "Mean predicted P(vote), decile of prediction",
       y = "Observed turnout in decile",
       title = "Calibration: predicted vs. observed by decile") +
  theme_minimal(base_size = 11)

kable(data.frame(Decile = 1:10,
                        Mean_pred = round(cal$mean_pred, 3),
                        Observed  = round(cal$obs_rate, 3),
                        N = format(cal$n, big.mark = ",")),
             row.names = FALSE, caption =
  "Decile reliability table for the full model on the held-out test set.")
brier <- data.frame(
  Model = c("Baseline (base rate)", "Treatment only",
            paste0("Full (age degree ", best_deg, ")")),
  Brier = round(c(mean((p_base - test$voted)^2),
                  mean((p_tr   - test$voted)^2),
                  mean((p_best - test$voted)^2)), 4))
kable(brier, caption =
  "Brier scores (mean squared error of the predicted probability) on the held-out test set; lower is better.")

# The reliability curve in the plot above tracks the diagonal from the
# roughly-10%-probability decile up to the roughly-70% decile: when this
# model says 60%, about 60% vote. The Brier score summarizes the same thing
# in one number, and its ladder in the table above mirrors the log-loss
# ladder. Most of the improvement over the base-rate benchmark comes from
# vote history and age; treatment contributes very little of the gain.

# ---- What ML adds, and what it does not ----
# The closing contrast of this section. The experiment delivers something
# no predictive model can: an unbiased estimate of what would happen if we
# mailed the Neighbors letter to anyone, plus 8.1 points, full stop, no
# modeling assumptions. The predictive models deliver something the
# experiment alone does not: individual-level probabilities, where this
# voter is a 9% prospect and that one is 71%, driven overwhelmingly by vote
# history and age, variables the experiment never manipulated and which no
# one can manipulate. The two outputs answer different questions and are
# useful together: a modern GOTV campaign uses the causal estimate to
# decide whether the mailing is worth sending, and the predictive model to
# decide whom to send it to, so postage is not wasted on sure-thing voters
# or hopeless abstainers. Keeping "predicts well" and "identifies a causal
# effect" distinct, and knowing which one your model is delivering, is one
# of the most important habits this course teaches.

# ---- Independent exercises (each about 10 minutes) ----

# 1. Leaky splits. Make a 70/30 split that samples individuals (rows of
#    ggl) instead of households, refit the full model (glm(f_full, ...)),
#    and recompute test log-loss and AUC with logloss() and auc_of(). Which
#    direction do the scores move relative to the household-split table,
#    and why is the household split the honest one?



# 2. Grid search vs. random search. The validation curve above is an
#    exhaustive grid search over all 14 age-polynomial degrees. Using the
#    already-computed vc table, simulate a random search that evaluates
#    only 4 degrees: min(vc$CV[vc$degree %in% sample(vc$degree, 4)]).
#    Repeat it 20 times with replicate(). How often does the 4-draw search
#    land within one standard error of the exhaustive minimum?



# 3. Accuracy vs. the base rate. Using the full model's test-set
#    predictions p_fu, compute classification accuracy at a 0.5 threshold,
#    and compare it with the accuracy of the no-model rule "predict that
#    nobody votes." What does the comparison say about accuracy as a metric
#    when the base rate is near 30%?
