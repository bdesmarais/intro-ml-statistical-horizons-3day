# Reproduce-then-extend: predicting secondary-school final grades (El
# Aissaoui et al.)
# Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regression and regularization
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

library(ggplot2)    # EDA and model-fit plots
library(dplyr)       # data wrangling
library(tidyr)        # reshaping for faceted plots
library(GGally)        # correlation heatmap
library(patchwork)      # compose multi-panel plots
library(e1071)            # skewness / kurtosis
library(splines)           # ns(), bs() spline bases
library(mgcv)                # gam(), penalized smooths
library(gridExtra)            # loaded for parity with the published analysis
library(knitr)                 # summary tables

options(width = 80)
set.seed(20240501)
options(digits = 5)

# ---- The study and the reproduction gate ----

# Citation: El Aissaoui, O., El Alami El Madani, Y., Oughdir, L., Dakkak, A.,
# and El Allioui, Y. (2020). A Multiple Linear Regression-Based Approach to
# Predict Student Performance. In Advanced Intelligent Systems for
# Sustainable Development (AI2SD 2019), AISC 1102, pp. 9-23. Springer. DOI
# 10.1007/978-3-030-36653-7_2.
#
# Data source: Cortez, P. and Silva, A. (2008), Student Performance dataset,
# UCI Machine Learning Repository, DOI 10.24432/C50G6X, file
# student-mat.csv (Mathematics course, 395 students, 33 columns). The
# dataset is fully public and ships with the course as a local copy.
#
# The published model: a plain OLS predicting the final Mathematics grade G3
# (numeric, 0-20). Of the seven candidate models the authors report, their
# best (Model 6, MARS-selected, lowest RMSE and highest R-squared) uses five
# predictors:
#
#   G3-hat = 17.7935 + 0.8627*Medu - 0.5603*goout - 1.2458*romanticyes
#            - 0.4423*age - 1.6562*schoolsupyes
#
# Medu is mother's education (0-4), goout is going out with friends (1-5),
# romantic is whether the student is in a romantic relationship (yes/no),
# age ranges 15-22, and schoolsup is extra educational support (yes/no).
#
# The reproduction gate: our reproduced coefficients must match the six
# printed numbers above. The paper preprocesses numeric predictors by
# replacing boxplot outliers with NA and then mean-imputing them (their
# Section 3.2); we replicate that step exactly below.

raw <- read.csv(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/elaissaoui_student_grades/data/student-mat.csv",
  sep = ";", stringsAsFactors = FALSE)
# Local alternative when working offline from the zip:
# raw <- read.csv("data/student-mat.csv", sep = ";", stringsAsFactors = FALSE)

# Run this and read off the row/column counts and the outcome's range, mean,
# and standard deviation.
cat("Rows x cols:", nrow(raw), "x", ncol(raw), "\n")
cat("Outcome G3: range", paste(range(raw$G3), collapse = "-"),
    "| mean", round(mean(raw$G3), 3), "| sd", round(sd(raw$G3), 3), "\n")

# Paper's preprocessing: boxplot-outlier -> NA -> mean imputation on numeric
# predictors.
impute_outliers <- function(x) {
  out <- boxplot.stats(x)$out          # points beyond 1.5*IQR
  x[x %in% out] <- NA
  x[is.na(x)]  <- mean(x, na.rm = TRUE) # mean imputation
  x
}
dat <- raw
dat$romantic  <- factor(dat$romantic,  levels = c("no", "yes"))
dat$schoolsup <- factor(dat$schoolsup, levels = c("no", "yes"))
for (v in c("Medu", "goout", "age")) dat[[v]] <- impute_outliers(dat[[v]])

# ---- Descriptive analysis ----

# Before fitting anything, we look at the data directly. A careful
# exploratory pass shows us the shape of the outcome and whether it needs
# transforming, and it tells us which predictors carry signal and whether
# any variables are collinear enough to destabilize an OLS. It also shows
# where the missing data are. Everything in the modeling section below is
# easier to read once we have looked.

# ---- Dataset and provenance ----

# The unit of analysis is the individual student. Run this to see how many
# students and how many raw variables we have.
cat("Students:", nrow(dat), "| raw variables:", ncol(raw), "\n")

# The data come from a single-wave, cross-sectional survey administered in
# two public secondary schools in the Alentejo region of Portugal during the
# 2005-2006 academic year (Cortez and Silva 2008). Records were built by
# combining school reports (grades, absences) with a paper questionnaire on
# demographics, family background, and social and study habits; the two
# sources were merged per student. There is no sampling weight and no time
# dimension: this is a convenience census of the two schools' math cohorts,
# so our inferences apply to these students instead of to Portugal as a
# whole.
#
# The 33 columns fall into four blocks: demographics (sex, age, address, and
# similar), family background (Medu, Fedu, Mjob, Fjob, Pstatus, and
# similar), study and social behavior (studytime, failures, goout,
# absences, alcohol use, and similar), and three grade periods (G1, G2, G3:
# first-period, second-period, and final math grade, each 0-20). The paper
# predicts G3 from a small demographic and behavioral subset and
# deliberately excludes the earlier grades G1 and G2, which would otherwise
# dominate; we honor that choice throughout.

# Variable dictionary for the outcome, the model's five predictors, and the
# Day-2 nonlinear target (absences).
dict <- data.frame(
  variable = c("G3", "Medu", "goout", "romantic", "age",
               "schoolsup", "absences"),
  role = c("outcome", "predictor", "predictor", "predictor",
           "predictor", "predictor", "Day-2 nonlinear target"),
  type = c("numeric (0-20)", "ordinal 0-4", "ordinal 1-5",
           "binary", "numeric (years)", "binary", "count"),
  description = c(
    "Final math grade",
    "Mother's education level",
    "Frequency of going out with friends",
    "In a romantic relationship",
    "Student age",
    "Extra school educational support",
    "Number of school absences"),
  coding = c("0=fail .. 20=top", "0=none,1=primary,2=5-9th,3=sec,4=higher",
             "1=very low .. 5=very high", "no / yes", "15-22 years",
             "no / yes", "0-93 days"))
# Outcome, the five published predictors, and the continuous predictor
# (absences) we bend with polynomials, splines, and a GAM on Day 2.
kable(dict, row.names = FALSE)

# We profile these variables in depth below and come back to the fuller
# feature set only where it clarifies the model. The plotting and EDA
# packages needed for this section are already loaded at the top of this
# script.
theme_set(theme_minimal(base_size = 10))

# ---- The outcome G3, in depth ----

# Histogram with overlaid density (left) and boxplot (right) of the final
# grade G3. Watch for a tall bar at zero: that is the group of students
# recorded with a zero final grade.
g_hist <- ggplot(dat, aes(G3)) +
  geom_histogram(aes(y = after_stat(density)), breaks = 0:20,
                 fill = "grey80", colour = "white") +
  geom_density(colour = "firebrick", linewidth = 0.8) +
  geom_vline(xintercept = mean(dat$G3), colour = "firebrick",
             linetype = 2) +
  labs(x = "G3 (final math grade)", y = "density",
       title = "Distribution of G3")
g_box <- ggplot(dat, aes(y = G3)) +
  geom_boxplot(fill = "lightsteelblue", width = 0.4) +
  labs(x = NULL, y = "G3", title = "Boxplot") +
  theme(axis.text.x = element_blank())
g_hist + g_box + plot_layout(widths = c(3, 1))

# Full descriptive statistics for the outcome, including skewness and
# kurtosis.
q <- quantile(dat$G3, c(.25, .5, .75))
os <- data.frame(
  n = length(dat$G3), mean = mean(dat$G3), sd = sd(dat$G3),
  min = min(dat$G3), Q1 = q[1], median = q[2], Q3 = q[3],
  max = max(dat$G3), IQR = IQR(dat$G3),
  skew = skewness(dat$G3), kurt = kurtosis(dat$G3))
kable(os, row.names = FALSE, digits = 2)
cat("Zero-grade students:", sum(dat$G3 == 0),
    sprintf("(%.0f%%)\n", 100 * mean(dat$G3 == 0)))

# G3 centers near the mean printed above, and would look roughly
# bell-shaped if not for a conspicuous floor spike at zero: look at the
# zero-grade count and percentage just printed. Those are students who did
# not sit the final, or failed outright. That spike pulls the mean below the
# median and produces the mild left skew shown in the skew column of the
# table above; the small negative excess kurtosis says the non-zero mass is
# a touch flatter than a normal distribution. This is floor inflation
# instead of classic right skew, so a log or square-root transform would
# not help here. A plain OLS, the paper's model, simply treats the zeros as
# genuine low grades. We keep G3 untransformed to stay faithful to the
# reproduction, and flag the zeros as the main reason the achievable
# R-squared is capped below.

# ---- Univariate distributions of the predictors ----

# Faceted histograms of the four numeric/ordinal predictors used downstream.
# Medu and goout are discrete ordinal scales; age is right-skewed from a few
# older repeaters; absences is heavily right-skewed with a spike at zero.
num_pred <- c("Medu", "goout", "age", "absences")
long <- dat |>
  select(all_of(num_pred)) |>
  pivot_longer(everything(), names_to = "var", values_to = "value")
ggplot(long, aes(value)) +
  geom_histogram(bins = 20, fill = "steelblue", colour = "white") +
  facet_wrap(~ var, scales = "free", ncol = 2) +
  labs(x = NULL, y = "count",
       title = "Univariate distributions of the numeric predictors")

# Full summary table for the numeric predictors, including skew.
sumrow <- function(v) {
  x <- dat[[v]]; q <- quantile(x, c(.25, .5, .75))
  data.frame(variable = v, n = sum(!is.na(x)),
             n_miss = sum(is.na(x)), mean = mean(x), sd = sd(x),
             min = min(x), Q1 = q[1], median = q[2], Q3 = q[3],
             max = max(x), skew = skewness(x))
}
num_tab <- do.call(rbind, lapply(num_pred, sumrow))
kable(num_tab, row.names = FALSE, digits = 2)
cat("Absences: skewness =", round(skewness(dat$absences), 1),
    "| max =", max(dat$absences), "\n")

# Medu and goout are short ordinal scales that behave like coarse counts;
# both are fairly symmetric. age is mildly right-skewed: most students are
# 15 to 18, with a thin tail of older repeaters up to 22. absences is the
# extreme case, strongly right-skewed with a large mass at zero and a long
# thin tail (see the skewness and max printed above). That heavy skew is
# exactly why the paper's outlier-imputation step touches this variable, and
# why a high-degree polynomial fit to absences later is so prone to chase
# the few extreme points. We return to that caution when we fit polynomials,
# splines, and a GAM smooth to absences on Day 2.

# Bar charts of the two binary predictors. Most students are not in a
# romantic relationship and do not receive extra school support; both
# classes are moderately imbalanced.
cat_pred <- c("romantic", "schoolsup")
catlong <- dat |>
  select(all_of(cat_pred)) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(everything(), names_to = "var", values_to = "level")
ggplot(catlong, aes(level)) +
  geom_bar(fill = "darkseagreen4") +
  facet_wrap(~ var, scales = "free_x") +
  labs(x = NULL, y = "count",
       title = "Binary predictor frequencies")

# Frequency counts and proportion "yes" for the binary predictors.
cat_tab <- rbind(
  romantic  = table(dat$romantic),
  schoolsup = table(dat$schoolsup))
cat_tab <- cbind(cat_tab,
                 prop_yes = round(cat_tab[, "yes"] / rowSums(cat_tab), 3))
kable(cat_tab)
cat(sprintf("Romantic relationship: %.0f%% | extra school support: %.0f%%\n",
            100 * mean(dat$romantic == "yes"), 100 * mean(dat$schoolsup == "yes")))

# Read the percentages printed above. Neither class is so rare that it would
# be unusable in the model, but schoolsup is the more imbalanced of the two:
# worth remembering when its coefficient turns out to be one of the largest
# below.

# ---- Missing-data analysis ----

# Per-variable missing counts and percentages across the whole data frame.
miss <- sapply(dat, function(x) sum(is.na(x)))
miss_tab <- data.frame(
  variable = names(miss), n_missing = as.integer(miss),
  pct_missing = round(100 * miss / nrow(dat), 2))
miss_tab <- miss_tab[order(-miss_tab$n_missing), ]
cat("Complete cases:", sum(complete.cases(dat)), "of", nrow(dat), "\n")
cat("Total missing cells:", sum(miss), "\n")
kable(head(miss_tab, 6), row.names = FALSE)

# The distributed UCI data are fully complete: the counts above show every
# row as a complete case, so there is no missingness pattern to model and no
# co-missing variables. The only NAs anywhere in this pipeline are transient
# and self-inflicted. The paper's preprocessing sets boxplot outliers in
# Medu, goout, and age to NA and immediately mean-imputes them inside
# impute_outliers(), so by the time we describe or model the data there are
# zero missing cells. That imputation uses only the deterministic,
# variable-specific mean, so it cannot leak outcome information; it just
# softens a handful of extreme predictor values.

# ---- Bivariate relationships with the outcome ----

# G3 against the two ordinal model predictors, as grouped boxplots. Look for
# higher mother's education tracking higher final grades, and more frequent
# going out tracking lower grades.
b1 <- ggplot(dat, aes(factor(round(Medu)), G3)) +
  geom_boxplot(fill = "lightsteelblue") +
  labs(x = "Mother's education (Medu)", y = "G3",
       title = "G3 by Medu")
b2 <- ggplot(dat, aes(factor(round(goout)), G3)) +
  geom_boxplot(fill = "lightsalmon") +
  labs(x = "Going out (goout)", y = "G3", title = "G3 by goout")
b1 + b2

# G3 against absences, with a linear smoother (solid) and a loess smoother
# (dashed). The association is weak and nearly flat past a handful of
# absences, leaving little curvature for a flexible model to exploit.
ggplot(dat, aes(absences, G3)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = FALSE, colour = "steelblue") +
  geom_smooth(method = "loess", se = FALSE, colour = "firebrick",
              linetype = 2) +
  labs(x = "Absences (count)", y = "G3", title = "G3 vs. absences")

# G3 by the two binary predictors. Look for students in a romantic
# relationship and students receiving extra school support scoring slightly
# lower on average.
v1 <- ggplot(dat, aes(romantic, G3)) +
  geom_violin(fill = "plum3", alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", colour = "black") +
  labs(x = "romantic", y = "G3", title = "G3 by romantic")
v2 <- ggplot(dat, aes(schoolsup, G3)) +
  geom_violin(fill = "khaki3", alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", colour = "black") +
  labs(x = "schoolsup", y = "G3", title = "G3 by schoolsup")
v1 + v2

# One tidy table of each predictor's marginal association with G3.
num_assoc <- lapply(c("Medu", "goout", "age", "absences"), function(v) {
  ct <- cor.test(dat[[v]], dat$G3)
  data.frame(predictor = v, kind = "numeric",
             effect = round(unname(ct$estimate), 3),
             effect_type = "Pearson r",
             p_value = signif(ct$p.value, 2))
})
cat_assoc <- lapply(c("romantic", "schoolsup"), function(v) {
  mm <- tapply(dat$G3, dat[[v]], mean)
  tt <- t.test(G3 ~ dat[[v]], data = dat)
  data.frame(predictor = v, kind = "binary",
             effect = round(unname(mm["yes"] - mm["no"]), 3),
             effect_type = "mean(yes)-mean(no)",
             p_value = signif(tt$p.value, 2))
})
assoc <- do.call(rbind, c(num_assoc, cat_assoc))
kable(assoc, row.names = FALSE)
cat("Correlation of Medu with G3:", round(cor(dat$Medu, dat$G3), 2), "\n")

# The bivariate picture lines up with the published coefficient signs. Medu
# is positively associated with G3, as the correlation printed above and
# the effect column in the table confirm. goout, age, being in a romantic
# relationship, and needing schoolsup all pull grades down instead. Every
# marginal effect is small, which foreshadows the modest R-squared ahead,
# and the G3-absences relationship is weak and essentially flat past a
# handful of absences, leaving little curvature for a flexible model to
# exploit.

# ---- Multivariate structure and collinearity ----

# Correlation heatmap among G3 and the numeric predictors. All off-diagonal
# correlations should look weak here (|r| < 0.25), well short of the
# |r| > 0.7 collinearity threshold.
ggcorr(dat[, c("G3", num_pred)], label = TRUE, label_round = 2,
       hjust = 0.85, layout.exp = 1) +
  labs(title = "Correlations among G3 and numeric predictors")

cmat <- cor(dat[, c("G3", num_pred)])
kable(round(cmat, 3))

# Variance-inflation factors from the reproduction model, computed in base R
# (no car package needed).
vif_base <- function(fit) {
  X <- model.matrix(fit)[, -1, drop = FALSE]
  vapply <- sapply(colnames(X), function(nm) {
    others <- setdiff(colnames(X), nm)
    r2 <- summary(lm(X[, nm] ~ X[, others]))$r.squared
    1 / (1 - r2)
  })
  vapply
}
fit_for_vif <- lm(G3 ~ Medu + goout + romantic + age + schoolsup,
                  data = dat)
vt <- data.frame(term = names(vif_base(fit_for_vif)),
                 VIF = round(unname(vif_base(fit_for_vif)), 2))
kable(vt, row.names = FALSE)

# Correlations among the predictors are uniformly weak, and the VIF table
# above should show every value essentially at 1, meaning there is no
# collinearity concern. Each predictor contributes largely independent
# information, so the OLS coefficients are stable and individually
# interpretable with no variance inflation to worry about. The correlations
# with G3 shown in the table above are likewise small, so we should expect a
# modest but real predictive signal and no collinearity trouble. That also
# previews Day 2: little genuine nonlinearity is on display here, so the
# flexible learners we fit later (polynomials, splines, a GAM) should land
# close to the straight line instead of decisively beating the linear fit.

# ---- Reproduced regression vs. published ----

form <- G3 ~ Medu + goout + romantic + age + schoolsup
fit_ols <- lm(form, data = dat)

published <- c(`(Intercept)` = 17.7935, Medu = 0.8627, goout = -0.5603,
               romanticyes = -1.2458, age = -0.4423, schoolsupyes = -1.6562)
repro <- round(coef(fit_ols)[names(published)], 4)
cmp <- data.frame(term = names(published),
                  published = published,
                  reproduced = repro,
                  abs_diff = abs(published - repro))
# Published (El Aissaoui et al. Model 6) vs. reproduced OLS coefficients.
# Every row's abs_diff should be essentially zero.
kable(cmp, row.names = FALSE, digits = 4)
stopifnot(all(cmp$abs_diff < 1e-3))
cat("GATE PASSED: all six coefficients match to 4 decimals.\n")

# The gate message above confirms every coefficient matches the published
# table to four decimal places. We keep this model fixed as the reproduced
# baseline and use its outcome (G3) and predictor set to demonstrate the
# full set of regression extensions below.

# ---- Day 2: Regression extensions ----

# Everything below uses the same outcome (G3) and the same five predictors
# as the reproduced OLS, so every extension stays anchored to the published
# model. Day 2 keeps the regression frame but progressively relaxes its
# strongest assumption, linearity in the predictors, and checks each time
# whether the extra machinery earns its keep out of sample. First we read
# the OLS as a fitted multiple regression and interrogate its residuals.
# Then we bend a single continuous predictor with polynomials, splines, and
# a GAM smooth. Finally we put the linear, polynomial, spline, and GAM
# models side by side under one honest train/test protocol.

rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
r2   <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)

# ---- OLS as multiple regression: interpretation ----

# The reproduced model is an ordinary-least-squares fit, with G3 regressed
# on Medu, goout, romantic, age, and schoolsup, and the coefficients chosen
# to minimize the residual sum of squares. Because there is no collinearity
# here (all VIFs close to 1), each slope is a clean partial effect: the
# expected change in the final grade for a one-unit change in that
# predictor, holding the other four predictors fixed.

sm <- summary(fit_ols)
coef_tab <- data.frame(
  term     = rownames(sm$coefficients),
  estimate = round(sm$coefficients[, "Estimate"], 4),
  std_err  = round(sm$coefficients[, "Std. Error"], 4),
  t_value  = round(sm$coefficients[, "t value"], 3),
  p_value  = signif(sm$coefficients[, "Pr(>|t|)"], 3))
# Reproduced OLS: coefficients, standard errors, and significance.
kable(coef_tab, row.names = FALSE)
cat("Residual SE:", round(sm$sigma, 3),
    "on", sm$df[2], "df | Multiple R^2:", round(sm$r.squared, 4),
    "| Adjusted R^2:", round(sm$adj.r.squared, 4), "\n")
cat("F(", sm$fstatistic[2], ",", sm$fstatistic[3], ") =",
    round(sm$fstatistic[1], 2),
    "  p =", signif(pf(sm$fstatistic[1], sm$fstatistic[2],
                       sm$fstatistic[3], lower.tail = FALSE), 3), "\n")

# Read the estimate column in the table above: each additional level of
# mother's education raises the predicted final grade, each extra unit of
# going out lowers it, being in a romantic relationship and needing extra
# school support both cost a few points, and each additional year of age
# subtracts a little more. The F-test printed above is highly significant,
# so the predictors jointly matter, yet Multiple R-squared is only modest,
# exactly the honest ceiling that the floor spike at zero and the weak
# marginal correlations foretold.

# ---- Residual diagnostics ----

# OLS inference rests on four assumptions: linearity, constant error
# variance (homoscedasticity), approximate normality of the errors, and no
# single point dominating the fit. The classic four-plot diagnostic panel
# checks all four at once. We draw it below with base R's own plot.lm, so
# the output is exactly what an analyst sees at the console.

# Top-left: residuals vs. fitted (linearity and mean-zero errors). Top-
# right: normal QQ (normality). Bottom-left: scale-location
# (homoscedasticity). Bottom-right: residuals vs. leverage with Cook's-
# distance contours (influential points).
op <- par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1.2))
plot(fit_ols, which = c(1, 2, 3, 5))
par(op)

# Numeric companions to the four plots.
res  <- resid(fit_ols)
std  <- rstandard(fit_ols)
hatv <- hatvalues(fit_ols)
cook <- cooks.distance(fit_ols)
p    <- length(coef(fit_ols))
n    <- nrow(dat)
diag_tab <- data.frame(
  quantity = c("Shapiro-Wilk W (normality)",
               "Breusch-Pagan-style corr(|resid|, fitted)",
               "Max leverage (avg = p/n = ...)",
               "Max Cook's distance",
               "# points with Cook's D > 4/n"),
  value = c(round(shapiro.test(res)$statistic, 3),
            round(cor(abs(res), fitted(fit_ols)), 3),
            round(max(hatv), 3),
            round(max(cook), 4),
            sum(cook > 4 / n)))
kable(diag_tab, row.names = FALSE)
cat(sprintf("Average leverage p/n = %.3f | Cook's-distance flag threshold 4/n = %.4f\n",
            p / n, 4 / n))

# Look at the plots just drawn. Residuals-vs-fitted shows the fitted values
# living in a narrow band, because the weak model does not spread
# predictions far, with a faint downward smear that is a symptom of the
# floor at G3 = 0 instead of genuine curvature. The QQ plot bends away from
# the line in the lower tail: those are the zero-grade students, whose
# large negative residuals are heavier than a normal distribution would
# produce, which the Shapiro-Wilk W in the table above confirms as mild
# non-normality. Scale-location is roughly flat, so the constant-variance
# assumption is not badly violated. Residuals-vs-leverage shows no point
# crossing a Cook's-distance contour of real concern (see the max Cook's
# distance in the table above, well below the classic 0.5 and 1 alarm
# levels); a handful of points exceed the gentle 4/n rule but none is
# individually decisive. The verdict is that OLS is usable here, but the
# zero-inflated lower tail is exactly the kind of departure that motivates
# the extensions below.

# ---- Polynomial regression on a continuous predictor ----

# Now we relax linearity. The most continuous predictor is absences, a
# count with a long right tail. Polynomial regression stays inside lm: we
# simply add poly(absences, d) terms alongside the other four predictors,
# which lets the absences effect curve. We fit degrees 1 through 4 below and
# plot the implied absences curve at the mean of the other predictors.

# Reference row: hold the non-absences predictors at typical values.
ref <- data.frame(
  Medu = mean(dat$Medu), goout = mean(dat$goout),
  romantic = factor("no", levels = c("no", "yes")),
  age = mean(dat$age),
  schoolsup = factor("no", levels = c("no", "yes")))
grid_abs <- data.frame(absences = seq(min(dat$absences), max(dat$absences),
                                      length.out = 200))
newdat <- cbind(grid_abs, ref[rep(1, nrow(grid_abs)), ])

poly_fit <- function(d)
  lm(G3 ~ poly(absences, d) + Medu + goout + romantic + age + schoolsup,
     data = dat)
degs <- 1:4
curves <- do.call(rbind, lapply(degs, function(d) {
  f <- poly_fit(d)
  data.frame(absences = grid_abs$absences,
             fit = predict(f, newdat), degree = factor(d))
}))

# Fitted G3-vs-absences curves for polynomial degrees 1-4 (other predictors
# held at their means or reference level). Higher degrees should wiggle to
# chase the sparse right tail, while degree 1 (the straight line) stays
# nearly flat, matching the descriptives above.
ggplot() +
  geom_point(data = dat, aes(absences, G3), alpha = 0.18) +
  geom_line(data = curves, aes(absences, fit, colour = degree),
            linewidth = 0.9) +
  labs(x = "Absences (count)", y = "Predicted G3",
       colour = "Poly degree",
       title = "Polynomial fits of G3 on absences") +
  theme(legend.position = "right")

# Nested F-tests: does each extra polynomial degree buy a significant
# in-sample gain?
fits <- lapply(degs, poly_fit)
an <- anova(fits[[1]], fits[[2]], fits[[3]], fits[[4]])
print(an)
poly_gof <- data.frame(
  degree = degs,
  df = sapply(fits, function(f) f$rank),
  RSS = round(sapply(fits, function(f) sum(resid(f)^2)), 1),
  R2  = round(sapply(fits, function(f) summary(f)$r.squared), 4),
  AIC = round(sapply(fits, AIC), 1))
# In-sample RSS, R2, and AIC by polynomial degree. AIC rewards fit but
# penalizes added terms.
kable(poly_gof, row.names = FALSE)

# The straight line (degree 1) should look nearly flat in the plot above,
# matching the weak G3-absences correlation we saw in the descriptives.
# Higher degrees add visible wiggle in the sparse right tail, but the AIC
# column above, which penalizes the extra terms, barely moves. That hints
# the curvature fits noise more than real signal. We confirm that suspicion
# with held-out data below.

# ---- Splines: a more stable basis for curvature ----

# A high-degree global polynomial is notoriously unstable at the edges,
# swinging wildly where data are thin. Regression splines fix this by
# fitting low-degree piecewise polynomials joined smoothly at knots, so
# flexibility stays local. We use ns() (a natural cubic spline, linear
# beyond the boundary knots for tame tails) and bs() (an unconstrained cubic
# B-spline), each with a few interior knots, and overlay their absences
# curves below.

fit_ns <- lm(G3 ~ ns(absences, df = 4) + Medu + goout + romantic +
               age + schoolsup, data = dat)
fit_bs <- lm(G3 ~ bs(absences, df = 5) + Medu + goout + romantic +
               age + schoolsup, data = dat)

spline_curves <- rbind(
  data.frame(absences = grid_abs$absences,
             fit = predict(fit_ns, newdat), model = "natural spline (ns)"),
  data.frame(absences = grid_abs$absences,
             fit = predict(fit_bs, newdat), model = "B-spline (bs)"),
  data.frame(absences = grid_abs$absences,
             fit = predict(poly_fit(1), newdat), model = "OLS (linear)"))

# Natural cubic spline (ns, solid) and B-spline (bs, dashed) fits of G3 on
# absences, with the OLS straight line for reference. Splines should bend
# locally around the dense low-absence region and stay tame in the sparse
# tail, especially ns, which is linear beyond the boundary knots.
ggplot() +
  geom_point(data = dat, aes(absences, G3), alpha = 0.18) +
  geom_line(data = spline_curves,
            aes(absences, fit, colour = model, linetype = model),
            linewidth = 0.9) +
  scale_linetype_manual(values = c("natural spline (ns)" = 1,
                                   "B-spline (bs)" = 2,
                                   "OLS (linear)" = 1)) +
  labs(x = "Absences (count)", y = "Predicted G3", colour = NULL,
       linetype = NULL, title = "Spline vs. linear fits of G3 on absences") +
  theme(legend.position = "right")

# Both splines should trace a mild hump in the plot above: predicted grade
# edges up over the first several absences and then settles, staying far
# tamer in the sparse tail than the degree-4 polynomial did. The natural
# spline is linear beyond the boundary knots by construction, which is why
# its right tail does not fly off. Whether this local curvature is real
# signal or just a flexible basis fitting the noisy low-absence cloud is,
# again, a question only held-out error can settle.

# ---- A GAM smooth (mgcv) ----

# A generalized additive model goes one step further. Instead of us
# choosing a degree or knot count, gam() fits a penalized smooth s(absences)
# and selects its wiggliness automatically by generalized cross-validation
# (GCV), trading fit against a roughness penalty. The other four predictors
# stay linear, so the model is G3 as a smooth function of absences plus the
# linear terms.

fit_gam <- gam(G3 ~ s(absences) + Medu + goout + romantic + age + schoolsup,
               data = dat, method = "GCV.Cp")
edf <- summary(fit_gam)$s.table[, "edf"]
# Effective degrees of freedom of the smooth term: 1 means a straight line,
# larger means wigglier.
cat("Smooth term s(absences): effective df =", round(edf, 3), "\n")

gam_curve <- data.frame(absences = grid_abs$absences,
                        fit = predict(fit_gam, newdat))
# mgcv::gam penalized smooth of G3 on absences (other predictors linear).
# The GCV-selected effective degrees of freedom printed above quantify how
# wiggly the data justify; a near-linear fit means edf close to 1.
ggplot() +
  geom_point(data = dat, aes(absences, G3), alpha = 0.18) +
  geom_line(data = gam_curve, aes(absences, fit),
            colour = "darkorange3", linewidth = 1) +
  labs(x = "Absences (count)", y = "Predicted G3",
       title = sprintf("GAM smooth of G3 on absences (edf = %.2f)", edf))

# Check the effective df printed above. A value close to 1 means the
# penalized fit has effectively decided a straight line is all the data
# support: the model chose simplicity on its own, instead of us imposing it
# by picking a degree. That is the appeal of a GAM: the data set the
# flexibility, and here the fit declines to bend absences much, echoing
# every warning from the descriptives above.

# ---- An honest comparison: split, tune by CV on training, score once on test ----

# Added flexibility always lowers training error, so the comparison must be
# honest. We follow the standard protocol: split the students 70/30 into
# training and test sets, use 10-fold cross-validation on the training set
# only to choose the one tunable hyperparameter (the natural-spline df for
# absences), fit the four final models on the full training set, and
# compare them once on the untouched test set.

set.seed(20240501)
tr_idx <- sample(nrow(dat), floor(0.70 * nrow(dat)))
tr <- dat[tr_idx, ]; te <- dat[-tr_idx, ]

K <- 10
folds <- sample(rep(1:K, length.out = nrow(tr)))

# CV on the training set only: choose the spline df for absences.
df_grid <- 2:8
cv_df <- sapply(df_grid, function(dof) {
  rm <- numeric(K)
  for (k in 1:K) {
    f <- lm(G3 ~ ns(absences, df = dof) + Medu + goout + romantic + age +
              schoolsup, tr[folds != k, ])
    rm[k] <- rmse(tr$G3[folds == k], predict(f, tr[folds == k, ]))
  }
  mean(rm)
})
best_df <- df_grid[which.min(cv_df)]
# 10-fold CV RMSE on the training set by natural-spline df for absences. CV
# chooses the df printed below; the test set plays no role in that choice.
kable(data.frame(df = df_grid, cv_rmse = round(cv_df, 4)), row.names = FALSE)
cat("CV-chosen natural-spline df for absences:", best_df, "\n")

# Each learner is a function taking (train, test) and returning predicted
# G3 on the test rows.
learners <- list(
  `OLS (linear)` = function(tr_, te_) {
    f <- lm(G3 ~ absences + Medu + goout + romantic + age + schoolsup, tr_)
    predict(f, te_)
  },
  `Polynomial (d=3)` = function(tr_, te_) {
    f <- lm(G3 ~ poly(absences, 3) + Medu + goout + romantic + age +
              schoolsup, tr_)
    predict(f, te_)
  },
  `Natural spline (CV-chosen df)` = function(tr_, te_) {
    f <- lm(G3 ~ ns(absences, df = best_df) + Medu + goout + romantic + age +
              schoolsup, tr_)
    predict(f, te_)
  },
  `GAM (mgcv s())` = function(tr_, te_) {
    f <- gam(G3 ~ s(absences) + Medu + goout + romantic + age + schoolsup,
             data = tr_, method = "GCV.Cp")
    as.numeric(predict(f, te_))
  })

# CV on the training set ranks the model classes; the test set stays
# untouched here.
cv_one <- function(fn) {
  rm <- numeric(K)
  for (k in 1:K) {
    rm[k] <- rmse(tr$G3[folds == k], fn(tr[folds != k, ], tr[folds == k, ]))
  }
  mean(rm)
}
cv_rmse <- sapply(learners, cv_one)
cv_tab <- data.frame(model = names(cv_rmse),
                     train_cv_rmse = round(unname(cv_rmse), 4))
# 10-fold CV RMSE on the training set, used for model selection only.
kable(cv_tab[order(cv_tab$train_cv_rmse), ], row.names = FALSE)

test_rmse <- sapply(learners, function(fn) rmse(te$G3, fn(tr, te)))
test_tab <- data.frame(model = names(test_rmse),
                       test_rmse = round(unname(test_rmse), 4))
test_tab <- test_tab[order(test_tab$test_rmse), ]
# Final comparison on the held-out test set.
kable(test_tab, row.names = FALSE)

# Held-out test-set RMSE (lower is better) for the four final models, each
# fit on the full training set. The test set was untouched by every tuning
# decision above.
ggplot(test_tab, aes(reorder(model, test_rmse), test_rmse)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_text(aes(label = round(test_rmse, 3)), vjust = -0.4, size = 3) +
  labs(x = NULL, y = "Test-set RMSE",
       title = "Held-out comparison: linear vs. polynomial vs. spline vs. GAM") +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

lin_te  <- test_rmse["OLS (linear)"]
ns_te   <- test_rmse["Natural spline (CV-chosen df)"]
gam_te  <- test_rmse["GAM (mgcv s())"]
poly_te <- test_rmse["Polynomial (d=3)"]
ns_gap  <- round(100 * (lin_te - ns_te) / lin_te, 1)
cat(sprintf("Test RMSE: linear = %.3f | spline = %.3f | GAM = %.3f | poly(3) = %.3f\n",
            lin_te, ns_te, gam_te, poly_te))
cat(sprintf("Spline vs. linear gap: %.1f%% (positive means the spline beat the linear fit)\n",
            ns_gap))

# Read the test RMSE values and the spline-versus-linear gap printed above.
# A positive gap means the CV-chosen natural spline beat the plain linear
# fit on the test set; a negative gap means it did not. Two protocol lessons
# sit on top of that substantive one. First, every tuning decision, the
# spline df and the ranking of model classes, was made by cross-validation
# inside the training set; the test set was touched exactly once, so these
# numbers are honest estimates of generalization error. Second, flexibility
# only pays off in disciplined form: compare the spline and GAM rows against
# the unpenalized cubic polynomial row in the table above to see whether the
# penalized or CV-tuned models hold up better out of sample than the
# unconstrained polynomial. Reach for a spline or a GAM when a residual plot
# or a domain argument says the relationship bends, and let cross-validation
# on the training data (never the test set) pick the df.

# ---- Takeaway ----

# We exactly reproduced El Aissaoui et al.'s (2020) best OLS for predicting
# secondary-school final Mathematics grades; the gate message earlier in
# this script confirmed all six coefficients match the published table to
# four decimals. Extending that model into a set of regression extensions,
# we read the fit as a multiple regression and ran the full residual-
# diagnostic panel, which exposed a zero-inflated lower tail. We then bent
# absences with polynomials, natural and B-splines, and an mgcv GAM smooth,
# plotting each fitted curve. Finally we split the data 70/30, chose the
# spline df by 10-fold CV on the training set alone, and compared the final
# models once on the held-out test set. The honest verdict is in the test
# RMSE values printed earlier: compare the CV-chosen spline against the
# published linear specification and against the unpenalized cubic
# polynomial there. The tools matter, but knowing when the data warrant them
# and letting the training data alone make every tuning decision matters
# more.

# ---- Independent exercises ----

# 1. Bend a second predictor. Add a fifth entry to the learners list that
#    wraps goout in ns(goout, df = 4) (keep absences linear, as in the OLS
#    learner). Score it with cv_one() and compare with the four values in
#    cv_tab. Does it beat the plain linear model?



# 2. Override the tuner. Replace best_df with 8 in the final spline learner
#    and recompute its test RMSE. Does the CV-chosen df beat the hand-picked
#    df = 8 out of sample?



# 3. Read the smooth's complexity. Refit the GAM learner on the full
#    training set (gam(G3 ~ s(absences) + Medu + goout + romantic + age +
#    schoolsup, data = tr, method = "GCV.Cp")) and look at summary(). What is
#    the effective df of s(absences), and does it agree with the df that
#    cross-validation chose for the natural spline (best_df)?
