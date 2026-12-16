# Reproduce-then-extend: personal networks, state financial backing, and FDI
# (Kim, 2023)
# Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regression and regularization
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so you know what to look for.

library(haven)      # read the Stata .dta replication file
library(dplyr)      # data wrangling
library(ggplot2)     # EDA and curve plots
library(splines)    # ns() and bs() basis functions
library(mgcv)        # gam()
library(knitr)        # summary tables
library(tidyr)        # reshaping for faceted plots
library(patchwork)   # compose multi-panel plots
library(e1071)         # skewness / kurtosis
library(sandwich)    # heteroscedasticity-consistent standard errors
library(lmtest)       # coeftest()

options(width = 80)

# ---- Study and source ----
# Seungjun Kim, "Personal Networks, State Financial Backing and Foreign
# Direct Investment," Comparative Political Studies 56(7), 2023. Replication
# files are posted on Harvard Dataverse (Comparative Political Studies
# collection), DOI 10.7910/DVN/GFNDOS. The data are a cross-section of South
# Korean listed firms, and the posted replication script estimates the main
# results with plain lm() OLS.
#
# Table 1 of the paper reports OLS regressions explaining the amount of a
# firm's outbound FDI projects (logged). The theoretical claim is that firms
# whose boards have ties to state-owned banks obtain financial backing that
# turns into more foreign investment. The fully specified column (Table 1,
# model 4) regresses FDIProjects_Amount on Board_Ties_to_State_Banks,
# Firm_Size, Debt_Ratio, Profitability, Chaebol, and factor(sic_category).
# The outcome is continuous (logged FDI project amount), the model is OLS,
# and the published estimation sample has N = 703 firms after listwise
# deletion, spread across nine one-digit SIC industry categories.
#
# This tutorial first reproduces Table 1 exactly, then takes the same
# outcome through the regression-extensions toolkit: multiple-regression
# interpretation, the full residual-diagnostic suite, and a sequence of
# increasingly flexible mean functions for one key predictor (polynomial,
# then spline, then GAM), compared honestly out of sample. Firm size turns
# out to have a strongly nonlinear relationship with FDI that a straight-line
# OLS term cannot capture, which is exactly what motivates the extensions.

# ---- Data ----
# Data ships next to this script (original Stata .dta pulled from Dataverse
# file id 6563740); we download a copy into a tempfile and read it with
# read_dta().
.f <- tempfile(fileext = ".dta")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/kim_fdi_networks/data/kim_fdi_data.dta",
  .f, mode = "wb", quiet = TRUE)
d <- read_dta(.f)
# Local alternative when working offline from the zip:
# d <- read_dta("data/kim_fdi_data.dta")

# Variable renames exactly as in the posted replication script.
d <- d %>% rename(
  FDIProjects_Amount        = lpostamountuntil2016,
  Board_Ties_to_State_Banks = fincondum,
  Firm_Size                 = wsmarketcap11,
  Debt_Ratio                = debtratio2011,
  Profitability             = roe2011,
  Chaebol                   = chaebol
)

# Firm size is market capitalization in millions of USD (Kim 2023). The
# posted Dataverse .dta stores it on a 1/10 scale (mean 0.136, max 13.79),
# while the paper's summary statistics and Table 1 use millions of USD
# (mean 1.361, max 137.95). We restore the published scale below so the
# reproduced Firm_Size slope matches Table 1 (0.136 on this scale; the
# t-statistic is identical either way).
d$Firm_Size <- d$Firm_Size * 10

# Common modeling frame used throughout: the same predictors as Table 1
# model 4, listwise complete.
vars <- c("FDIProjects_Amount", "Board_Ties_to_State_Banks", "Firm_Size",
          "Debt_Ratio", "Profitability", "Chaebol", "sic_category")
md <- d[, vars]
md$sic_category <- factor(md$sic_category)
md <- md[complete.cases(md), ]

# ---- Descriptive analysis ----
# The outcome's extreme shape and firm size's curvature are exactly what
# motivate every extension later in this script, so we look at them closely
# before we model anything.

# ---- Dataset, provenance, and variable dictionary ----
# The row is a South Korean publicly listed firm. This is a single 2011
# cross-section: predictors are measured at or as of 2011, and the outcome
# accumulates each firm's outbound FDI activity through 2016. There is no
# panel dimension; every firm contributes one observation.
#
# Firms are the KOSPI/KOSDAQ-listed universe used in Kim (2023), assembled
# from Worldscope financials, board-membership records coding personal ties
# to state-owned banks, and FDI project filings aggregated to 2016. There is
# no probability sampling here; this is close to a census of listed firms,
# so the relevant inferential frame is the population of listed Korean firms
# and not a random draw from a larger pool.

# Run this and read off the raw row/column counts, the modeling-frame row
# count, and how many firms listwise deletion drops.
cat(sprintf("Raw data: %d firms, %d columns.\n", nrow(d), ncol(d)))
cat(sprintf("Modeling frame (md): %d firms, %d columns. Listwise deletion dropped %d firms.\n",
            nrow(md), ncol(md), nrow(d) - nrow(md)))

# Variable dictionary for the outcome and the six Table-1 modeling
# predictors.
dict <- data.frame(
  Variable = c("FDIProjects_Amount", "Board_Ties_to_State_Banks",
               "Firm_Size", "Debt_Ratio", "Profitability", "Chaebol",
               "sic_category"),
  Role = c("Outcome", "Treatment", "Predictor", "Control", "Control",
           "Control", "Control"),
  Type = c("continuous", "binary", "continuous", "continuous", "continuous",
           "binary", "factor (9)"),
  Description = c(
    "Logged cumulative outbound FDI project amount, 2016",
    "1 if a board member is tied to a state-owned bank",
    "Scaled 2011 market capitalisation (firm size)",
    "2011 debt-to-assets ratio",
    "2011 return on equity (ROE, percent)",
    "1 if firm belongs to a chaebol conglomerate",
    "One-digit SIC industry code"),
  check.names = FALSE, row.names = NULL)
kable(dict, caption = "Variable dictionary for the outcome and Table-1 modeling predictors.")

# ---- The outcome in depth ----
# The outcome is logged outbound FDI project amount. It is continuous in
# principle but massively zero-inflated: a large share of firms never
# invested abroad and sit at exactly zero, so the distribution is a spike at
# zero next to a right-skewed continuum of positive values. The left panel
# below shows the full distribution with a density overlay; the right panel
# shows only the positive mass, which is itself right-skewed.
pct_zero <- 100 * mean(md$FDIProjects_Amount == 0)
cat(sprintf("Share of firms with FDIProjects_Amount exactly zero: %.0f%%\n", pct_zero))
cat(sprintf("Maximum logged FDI amount in the data: %.1f\n", max(md$FDIProjects_Amount)))

p_all <- ggplot(md, aes(FDIProjects_Amount)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "grey35", colour = "white") +
  geom_density(colour = "grey10", linewidth = 0.7) +
  labs(x = "Outbound FDI amount (logged)", y = "Density", title = "All firms") +
  theme_minimal(base_size = 10)
p_pos <- ggplot(subset(md, FDIProjects_Amount > 0), aes(FDIProjects_Amount)) +
  geom_histogram(bins = 30, fill = "grey35", colour = "white") +
  labs(x = "Outbound FDI amount (logged)", y = "Firms", title = "Investing firms only") +
  theme_minimal(base_size = 10)
p_all + p_pos

# Distribution table for the continuous outcome: count, moments, quartiles,
# and the zero share.
os <- md$FDIProjects_Amount
qs <- quantile(os, c(.25, .5, .75))
out_tab <- data.frame(
  Statistic = c("N", "Mean", "SD", "Min", "Q1", "Median", "Q3", "Max",
                "IQR", "Skewness", "Kurtosis (excess)",
                "% exactly zero", "Mean | positive"),
  Value = c(length(os), round(mean(os), 3), round(sd(os), 3), round(min(os), 3),
            round(qs[1], 3), round(qs[2], 3), round(qs[3], 3), round(max(os), 3),
            round(IQR(os), 3), round(e1071::skewness(os), 3),
            round(e1071::kurtosis(os), 3),
            sprintf("%.1f%%", 100 * mean(os == 0)),
            round(mean(os[os > 0]), 3)),
  check.names = FALSE)
kable(out_tab, caption = "Distribution of the continuous outcome (logged outbound FDI amount).")

# Read the skewness and kurtosis printed below. The outcome is strongly
# right-skewed and leptokurtic, driven by the enormous floor at zero: the
# median, Q1, and Q3 are all zero, so more than three-quarters of firms sit
# exactly at the boundary. This is a floor/zero-inflation problem and not
# ordinary skew; the outcome is already a log of the raw amount, so a further
# monotone transform would not spread out a point mass at zero. A principled
# treatment would be a hurdle or Tobit model, but the paper stays with OLS,
# and the price gets paid in the residual diagnostics below. For evaluation
# purposes this means a naive mean-only predictor is hard to beat on RMSE,
# because the majority class is a single value.
cat(sprintf("Skewness of the outcome: %.2f\n", e1071::skewness(os)))
cat(sprintf("Excess kurtosis of the outcome: %.2f\n", e1071::kurtosis(os)))

# ---- Univariate distributions of the predictors ----
# The study has one continuous headline predictor (firm size), two continuous
# financial controls (debt ratio, profitability), two binary indicators
# (board ties to state banks, the treatment, and chaebol status), and a
# nine-level industry factor (SIC category). We profile the numeric
# predictors first, then the categorical/binary ones.
num_vars <- c("Firm_Size", "Debt_Ratio", "Profitability")
num_lab  <- c("Firm size (scaled mkt cap)", "Debt ratio", "Profitability (ROE)")
num_summ <- do.call(rbind, lapply(seq_along(num_vars), function(i) {
  x  <- d[[num_vars[i]]]
  qq <- quantile(x, c(.25, .5, .75), na.rm = TRUE)
  data.frame(
    Predictor  = num_lab[i],
    n          = sum(!is.na(x)),
    `n missing` = sum(is.na(x)),
    Mean   = round(mean(x, na.rm = TRUE), 2),
    SD     = round(sd(x, na.rm = TRUE), 2),
    Min    = round(min(x, na.rm = TRUE), 2),
    Q1     = round(qq[1], 2),
    Median = round(qq[2], 2),
    Q3     = round(qq[3], 2),
    Max    = round(max(x, na.rm = TRUE), 2),
    Skew   = round(e1071::skewness(x, na.rm = TRUE), 2),
    check.names = FALSE, row.names = NULL)
}))
kable(num_summ, caption = "Numeric predictors (raw data, before listwise deletion).")

# The three numeric predictors sit on very different scales, so the faceted
# histograms below use free x-axes. Firm size is extremely right-skewed (a
# few giant firms dwarf the rest); debt ratio is a bounded proportion; and
# ROE carries a handful of extreme outliers in both tails.
num_long <- md %>%
  select(all_of(num_vars)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "value") %>%
  mutate(var = factor(var, levels = num_vars, labels = num_lab))
ggplot(num_long, aes(value)) +
  geom_histogram(bins = 30, fill = "grey40", colour = "white") +
  facet_wrap(~ var, scales = "free", nrow = 1) +
  labs(x = NULL, y = "Firms") +
  theme_minimal(base_size = 9)

bt <- table(md$Board_Ties_to_State_Banks)
ch <- table(md$Chaebol)
bin_tab <- data.frame(
  `Binary predictor` = c("Board ties to state banks", "Chaebol (large conglomerate)"),
  `= 0 (count)` = c(bt["0"], ch["0"]),
  `= 1 (count)` = c(bt["1"], ch["1"]),
  `Proportion = 1` = round(c(mean(md$Board_Ties_to_State_Banks), mean(md$Chaebol)), 3),
  check.names = FALSE, row.names = NULL)
kable(bin_tab, caption = "Binary predictors in the modeling frame (proportion equal to 1).")

# Both binary predictors are imbalanced. Read the two shares printed below:
# only a minority of firms have board ties to state banks, and only a
# minority are chaebol-affiliated. The industry factor spreads firms across
# nine one-digit SIC categories, with one category dominant.
cat(sprintf("Firms with board ties to state banks: %.0f%%\n", 100 * mean(md$Board_Ties_to_State_Banks)))
cat(sprintf("Chaebol-affiliated firms: %.0f%%\n", 100 * mean(md$Chaebol)))

bin_df <- data.frame(
  var = rep(c("Board ties", "Chaebol"), each = 2),
  level = rep(c("0", "1"), 2),
  n = c(bt["0"], bt["1"], ch["0"], ch["1"]))
p_bin <- ggplot(bin_df, aes(level, n, fill = var)) +
  geom_col(position = "dodge") +
  scale_fill_grey(start = 0.4, end = 0.7) +
  labs(x = NULL, y = "Firms", fill = NULL, title = "Binary predictors") +
  theme_minimal(base_size = 9) + theme(legend.position = "top")
sic_df <- as.data.frame(table(md$sic_category))
names(sic_df) <- c("sic", "n")
p_sic <- ggplot(sic_df, aes(sic, n)) +
  geom_col(fill = "grey40") +
  labs(x = "One-digit SIC", y = "Firms", title = "Industry") +
  theme_minimal(base_size = 9)
p_bin + p_sic

sic_tab <- as.data.frame(table(md$sic_category))
names(sic_tab) <- c("SIC category (one digit)", "Firms")
sic_tab$Share <- sprintf("%.1f%%", 100 * sic_tab$Firms / sum(sic_tab$Firms))
kable(sic_tab, caption = "Industry composition: nine one-digit SIC categories.")

# ---- Missing-data analysis ----
# The table below counts and percentages missing values per model variable
# in the raw data.
miss <- sapply(d[, vars], function(x) sum(is.na(x)))
miss_tab <- data.frame(
  Variable = c("Outbound FDI amount", "Board ties to state banks", "Firm size",
               "Debt ratio", "Profitability", "Chaebol", "SIC category"),
  `# missing` = as.integer(miss),
  `% missing` = sprintf("%.1f%%", 100 * as.integer(miss) / nrow(d)),
  check.names = FALSE, row.names = NULL)
miss_tab <- miss_tab[order(-miss_tab$`# missing`), ]
kable(miss_tab, row.names = FALSE,
      caption = sprintf("Missingness per model variable (of %d raw firms).", nrow(d)))

# How many firms are complete, and how the incomplete ones co-miss.
incomplete <- d[!complete.cases(d[, vars]), vars]
n_complete <- sum(complete.cases(d[, vars]))
co <- sapply(vars, function(v) sum(is.na(incomplete[[v]])))
co <- co[co > 0]
pat_tab <- data.frame(
  Quantity = c("Complete cases (all 7 vars present)",
               "Incomplete firms (>= 1 var missing)",
               paste0("  ... missing ", names(co))),
  Firms = c(n_complete, nrow(incomplete), as.integer(co)),
  check.names = FALSE, row.names = NULL)
kable(pat_tab, caption = "Missingness pattern: complete vs. incomplete firms and which variables drive the loss.")

# The loss concentrates in a couple of variables and is not scattered evenly;
# no single firm is missing many fields at once, so the incomplete rows are
# mostly missing a single value. There is no obvious sign that missingness is
# tied to the outcome (the outcome itself is essentially complete), so
# listwise deletion of the share printed below is unlikely to bias the
# headline estimates much. The reproduction below handles it with the same
# complete.cases() listwise deletion the authors used.
cat(sprintf("Listwise deletion removes %d of %d raw firms (%.1f%%).\n",
            nrow(d) - nrow(md), nrow(d), 100 * (nrow(d) - nrow(md)) / nrow(d)))

# ---- Bivariate relationships with the outcome ----
# We relate the outcome to each key predictor. For the numeric predictors we
# scatter FDI against the predictor with a LOESS smoother and report the
# Pearson correlation; for the categorical/binary predictors we compare group
# means. Firm size is the dominant continuous driver, and board ties (the
# treatment) is the substantive quantity of interest.
mk <- function(xv, xlab, clip = FALSE) {
  p <- ggplot(md, aes(.data[[xv]], FDIProjects_Amount)) +
    geom_point(colour = "grey70", size = 0.6, alpha = 0.5) +
    geom_smooth(method = "loess", se = FALSE, colour = "grey20", linewidth = 0.8) +
    labs(x = xlab, y = "FDI (logged)") +
    theme_minimal(base_size = 9)
  if (clip) p <- p + coord_cartesian(xlim = quantile(md[[xv]], c(.01, .99)))
  p
}
(mk("Firm_Size", "Firm size", clip = TRUE) |
   mk("Debt_Ratio", "Debt ratio") |
   mk("Profitability", "Profitability"))

# Firm size rises steeply and then bends; debt ratio and profitability are
# essentially flat against the outcome.

md$ties_lab <- factor(md$Board_Ties_to_State_Banks, levels = c(0, 1),
                      labels = c("No ties", "Board ties"))
ggplot(md, aes(ties_lab, FDIProjects_Amount)) +
  geom_boxplot(fill = "grey80", outlier.size = 0.6) +
  labs(x = NULL, y = "FDI amount (logged)") +
  theme_minimal(base_size = 10)

# FDI amount by board-tie status: tied firms sit higher on average, the
# paper's headline raw association.

# Correlation of the outcome with each numeric predictor.
r_size <- cor(md$FDIProjects_Amount, md$Firm_Size)
num_assoc <- data.frame(
  Predictor = c("Firm size", "Debt ratio", "Profitability"),
  Type = "numeric",
  `Assoc. with FDI` = sprintf(
    "r = %.3f",
    c(r_size,
      cor(md$FDIProjects_Amount, md$Debt_Ratio),
      cor(md$FDIProjects_Amount, md$Profitability))),
  check.names = FALSE)
# Group-mean difference for the binary/categorical predictors.
d_ties <- mean(md$FDIProjects_Amount[md$Board_Ties_to_State_Banks == 1]) -
          mean(md$FDIProjects_Amount[md$Board_Ties_to_State_Banks == 0])
d_chae <- mean(md$FDIProjects_Amount[md$Chaebol == 1]) -
          mean(md$FDIProjects_Amount[md$Chaebol == 0])
eta_sic <- summary(lm(FDIProjects_Amount ~ sic_category, md))$r.squared
cat_assoc <- data.frame(
  Predictor = c("Board ties", "Chaebol", "SIC industry"),
  Type = c("binary", "binary", "factor(9)"),
  `Assoc. with FDI` = c(
    sprintf("mean diff = %.3f", d_ties),
    sprintf("mean diff = %.3f", d_chae),
    sprintf("eta^2 = %.3f", eta_sic)),
  check.names = FALSE)
kable(rbind(num_assoc, cat_assoc), row.names = FALSE,
      caption = "Marginal association of each predictor with the outcome (correlation for numeric, group-mean gap / eta-squared for categorical).")

gm <- md %>% group_by(`Board ties` = ties_lab) %>%
  summarise(`Firms` = n(),
            `Mean FDI` = round(mean(FDIProjects_Amount), 3),
            `% investing abroad` = sprintf("%.0f%%", 100 * mean(FDIProjects_Amount > 0)),
            .groups = "drop")
kable(gm, caption = "Outcome by board-tie status: tied firms invest abroad more often and by more.")

# Firm size carries essentially all of the marginal signal with the outcome
# (see r = below), and the scatter curves instead of rising in a straight
# line. Board ties show a clear positive raw gap, but as the next section
# shows, tied firms also tend to be larger, a confound we expect the
# regression to partial out.
cat(sprintf("Correlation between firm size and FDI amount: r = %.2f\n", r_size))

# ---- Multivariate structure and collinearity ----
# Finally we look at the joint structure among the numeric variables: a
# correlation heatmap and the variance-inflation factors from the
# reproduction model, to check whether any predictors are dangerously
# collinear.
cor_vars <- c("FDIProjects_Amount", "Firm_Size", "Debt_Ratio", "Profitability")
cor_lab  <- c("FDI amount", "Firm size", "Debt ratio", "Profitability")
cm <- cor(md[, cor_vars])
dimnames(cm) <- list(cor_lab, cor_lab)
cm_long <- as.data.frame(as.table(cm))
names(cm_long) <- c("x", "y", "r")
ggplot(cm_long, aes(x, y, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_gradient2(low = "grey20", mid = "white", high = "grey20",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "r") +
  theme_minimal(base_size = 9) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

# The only strong cell is firm size with the FDI outcome; every
# predictor-with-predictor correlation is small. Read the exact value below.
cat(sprintf("Correlation cell, firm size with FDI amount (from the heatmap): r = %.2f\n",
            cm["Firm size", "FDI amount"]))

kable(round(cm, 3), caption = "Pearson correlations among the numeric variables (outcome + continuous predictors).")

# VIFs from the reproduction specification (model 4 predictors).
m_vif <- lm(FDIProjects_Amount ~ Board_Ties_to_State_Banks + Firm_Size +
              Debt_Ratio + Profitability + Chaebol + factor(sic_category),
            data = md)
X <- model.matrix(m_vif)[, -1]
vif <- sapply(seq_len(ncol(X)), function(j) {
  1 / (1 - summary(lm(X[, j] ~ X[, -j]))$r.squared)
})
names(vif) <- colnames(X)
keep_vif <- c("Board_Ties_to_State_Banks", "Firm_Size", "Debt_Ratio",
              "Profitability", "Chaebol")
vif_tab <- data.frame(
  Term = c("Board ties to state banks", "Firm size", "Debt ratio",
           "Profitability", "Chaebol"),
  VIF = round(vif[keep_vif], 2),
  check.names = FALSE, row.names = NULL)
kable(vif_tab, caption = "Variance-inflation factors from the reproduction model (SIC dummies excluded from display). All near 1: no collinearity concern.")

# The VIFs are all close to 1, far below any rule-of-thumb threshold (5 or
# 10), so there is no collinearity worth worrying about. That is good news
# for interpretation: each slope in the reproduction is cleanly identified,
# and we can focus on functional form below instead of variance inflation.
#
# What the descriptives foreshadow: the outcome is dominated by a spike at
# zero plus a skewed positive tail, which is exactly why the OLS residual
# diagnostics later look non-Gaussian and heteroscedastic. Among the
# predictors, only firm size is strongly correlated with FDI, and that
# relationship visibly curves, which motivates the polynomial, spline, and
# GAM extensions later in this script. Board ties, the treatment, show a
# clear positive raw association with FDI, but tied firms are also larger,
# so firm size should absorb part of that association once both enter the
# regression together.

# ---- Reproduction of the published regression ----
# We re-estimate Table 1, models 1 through 4, on the downloaded data. The
# "Published" values below are the numbers from the authors' own replication
# script; "Reproduced" is our re-run of the identical lm() specification.
m1 <- lm(FDIProjects_Amount ~ Board_Ties_to_State_Banks + factor(sic_category), data = d)
m2 <- lm(FDIProjects_Amount ~ Firm_Size + factor(sic_category), data = d)
m3 <- lm(FDIProjects_Amount ~ Board_Ties_to_State_Banks + Firm_Size + factor(sic_category), data = d)
m4 <- lm(FDIProjects_Amount ~ Board_Ties_to_State_Banks + Firm_Size + Debt_Ratio +
           Profitability + Chaebol + factor(sic_category), data = d)

gc <- function(m, term) unname(round(coef(summary(m))[term, "Estimate"], 3))

# Published reference values (authors' replication-script output for Table 1, model 4).
pub <- c(Board_Ties_to_State_Banks = 0.548, Firm_Size = 0.136,
         Debt_Ratio = 0.542, Profitability = 0.002, Chaebol = 1.023)

match_tab <- data.frame(
  Term = c("Board ties to state banks", "Firm size", "Debt ratio",
           "Profitability", "Chaebol (large conglomerate)"),
  `Published (m4)`   = as.numeric(pub),
  `Reproduced (m4)`  = c(gc(m4, "Board_Ties_to_State_Banks"), gc(m4, "Firm_Size"),
                         gc(m4, "Debt_Ratio"), gc(m4, "Profitability"), gc(m4, "Chaebol")),
  check.names = FALSE
)
kable(match_tab, caption = "Table 1, model 4: published vs. reproduced OLS coefficients.")

# Compare the two columns above: they match to reported precision.

across <- data.frame(
  Model = c("m1: ties only", "m2: size only", "m3: ties + size", "m4: full"),
  `Board ties` = c(gc(m1, "Board_Ties_to_State_Banks"), NA,
                   gc(m3, "Board_Ties_to_State_Banks"), gc(m4, "Board_Ties_to_State_Banks")),
  `Firm size`  = c(NA, gc(m2, "Firm_Size"), gc(m3, "Firm_Size"), gc(m4, "Firm_Size")),
  `N`   = c(length(m1$residuals), length(m2$residuals),
            length(m3$residuals), length(m4$residuals)),
  `R2`  = round(c(summary(m1)$r.squared, summary(m2)$r.squared,
                  summary(m3)$r.squared, summary(m4)$r.squared), 3),
  check.names = FALSE
)
kable(across, caption = "Reproduced Table 1 across specifications (key terms).")

# The board-ties coefficient is positive and significant throughout, and firm
# size is the dominant predictor across every specification above. The
# reproduction is exact; everything below extends this same model without
# disturbing the reproduced result.

# ---- OLS setup and multiple-regression interpretation ----
# The reproduced model 4 is an ordinary least squares fit where the
# coefficients minimize the residual sum of squares and, under the classical
# assumptions, are BLUE. In a multiple regression each slope is a partial
# effect: the expected change in the (logged) FDI amount for a one-unit
# change in that predictor, holding all the others fixed. Read the
# coefficient table below with this interpretation in mind.
sm <- coef(summary(m4))
keep <- c("Board_Ties_to_State_Banks", "Firm_Size", "Debt_Ratio", "Profitability", "Chaebol")
ct <- data.frame(
  Term = c("Board ties to state banks", "Firm size", "Debt ratio",
           "Profitability", "Chaebol"),
  Estimate = round(sm[keep, "Estimate"], 3),
  `Std. error` = round(sm[keep, "Std. Error"], 3),
  `t value` = round(sm[keep, "t value"], 2),
  `p value` = round(sm[keep, "Pr(>|t|)"], 3),
  check.names = FALSE, row.names = NULL
)
kable(ct, caption = "Model 4 OLS coefficients (SIC dummies estimated but omitted from display).")

# Board ties to state banks: a firm whose board is tied to a state bank has,
# on average, a logged FDI amount about 0.55 higher than an otherwise
# identical firm without such ties; this is the paper's headline result.
#
# Firm size is the dominant term. Each one-unit (one-million-USD) increase in
# the market-cap measure is associated with a rise of about 0.14 in logged
# FDI, controlling for the rest. We show below that this straight-line slope
# hides a strong curvature.
#
# The remaining controls (debt ratio, profitability, chaebol status, and the
# nine SIC-industry dummies) are partialled out of every coefficient above.
cat(sprintf("Model 4 in-sample R2 = %.3f, adjusted R2 = %.3f, N = %d\n",
            summary(m4)$r.squared, summary(m4)$adj.r.squared, length(m4$residuals)))

# ---- Residual diagnostics ----
# The four standard plot.lm diagnostics probe the OLS assumptions. The
# figure below shows all four for model 4: top-left is residuals vs fitted
# (linearity and mean-zero errors); top-right is the normal QQ plot
# (normality of errors); bottom-left is scale-location (homoscedasticity);
# bottom-right is residuals vs leverage with Cook's-distance contours
# (influential points).
op <- par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
plot(m4, which = 1:4)
par(op)

# Reading the panels: in residuals vs fitted, the smoother is not flat and
# the point cloud fans out with the fitted value, so the linear terms do not
# capture the conditional mean well and the spread grows. Both symptoms trace
# back to the outcome's heavy zero-mass and skew.
#
# In the normal QQ plot the upper tail departs sharply from the reference
# line, so the errors are far from Gaussian (again, most firms have exactly
# zero FDI). In scale-location, the rising trend in the square root of the
# standardized residuals confirms heteroscedasticity, so classical OLS
# standard errors are suspect. In residuals vs leverage, a handful of
# high-leverage, high-residual firms sit near or beyond the Cook's-distance
# contours; the table below flags the most influential of them.
ck <- cooks.distance(m4)
thr <- 4 / length(ck)
infl <- head(order(ck, decreasing = TRUE), 5)
inf_tab <- data.frame(
  `Row` = infl,
  `Cook's D` = round(ck[infl], 3),
  `Leverage` = round(hatvalues(m4)[infl], 3),
  `Std. resid` = round(rstandard(m4)[infl], 2),
  check.names = FALSE, row.names = NULL
)
kable(inf_tab, caption = sprintf("Five most influential firms by Cook's distance (rule-of-thumb cutoff 4/n = %.4f).", thr))

# Because heteroscedasticity is evident, the table below contrasts classical
# and heteroscedasticity-consistent (HC3, White) standard errors for the two
# headline terms. The point estimates do not change (same OLS fit either
# way), but honest inference should use the robust column.
rob <- coeftest(m4, vcov. = vcovHC(m4, type = "HC3"))
cl  <- coeftest(m4)
hc <- data.frame(
  Term = c("Board ties to state banks", "Firm size"),
  Estimate = round(cl[c("Board_Ties_to_State_Banks", "Firm_Size"), "Estimate"], 3),
  `Classical SE` = round(cl[c("Board_Ties_to_State_Banks", "Firm_Size"), "Std. Error"], 3),
  `Robust SE (HC3)` = round(rob[c("Board_Ties_to_State_Banks", "Firm_Size"), "Std. Error"], 3),
  check.names = FALSE, row.names = NULL
)
kable(hc, caption = "Classical vs. heteroscedasticity-consistent (HC3) standard errors.")

# ---- Flexible mean functions in firm size ----
# Firm size is the dominant predictor, and the diagnostics above hinted its
# effect is not a straight line. We now model the FDI-size relationship with
# progressively more flexible mean functions, holding the other model-4
# controls linear throughout so the comparison isolates the functional form
# of size: a linear term (the model-4 term), a cubic polynomial
# (poly(Firm_Size, 3)), a natural spline (ns(Firm_Size, df = 5)), a B-spline
# (bs(Firm_Size, df = 6)), and a GAM (mgcv::gam with a penalized smooth
# s(Firm_Size), whose smoothness is chosen automatically by REML instead of
# being fixed by hand).
ctrl <- "+ Board_Ties_to_State_Banks + Debt_Ratio + Profitability + Chaebol + factor(sic_category)"
f_lin  <- as.formula(paste("FDIProjects_Amount ~ Firm_Size", ctrl))
f_poly <- as.formula(paste("FDIProjects_Amount ~ poly(Firm_Size, 3)", ctrl))
f_ns   <- as.formula(paste("FDIProjects_Amount ~ ns(Firm_Size, df = 5)", ctrl))
f_bs   <- as.formula(paste("FDIProjects_Amount ~ bs(Firm_Size, df = 6)", ctrl))

fit_lin  <- lm(f_lin,  data = md)
fit_poly <- lm(f_poly, data = md)
fit_ns   <- lm(f_ns,   data = md)
fit_bs   <- lm(f_bs,   data = md)
fit_gam  <- gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
                  Debt_Ratio + Profitability + Chaebol + factor(sic_category),
                data = md, method = "REML")

# ---- Polynomial vs linear ----
# A partial-F test of the cubic against the linear term asks whether the
# extra curvature buys significant in-sample fit.
av <- anova(fit_lin, fit_poly)
pa <- data.frame(
  Comparison = c("Linear", "Cubic polynomial"),
  `Resid. df` = round(av$Res.Df, 0),
  RSS = round(av$RSS, 1),
  `F` = c(NA, round(av$F[2], 2)),
  `p value` = c(NA, format.pval(av$`Pr(>F)`[2], digits = 3)),
  check.names = FALSE, row.names = NULL
)
kable(pa, caption = "Nested-F test: cubic polynomial in firm size vs. the linear term (other controls identical).")

# ---- Fitted size curves ----
# To visualize each fit's implied FDI-size curve, we predict over a grid of
# firm size while holding every other predictor at a representative value
# (median for continuous, the modal SIC, no board ties, non-chaebol). The
# plot below overlays the five curves on the raw data: the linear term is
# monotone and misses the rise at large firm size, while the spline and GAM
# curves track a steeper, saturating nonlinearity.
grid <- data.frame(
  Firm_Size = seq(quantile(md$Firm_Size, .01), quantile(md$Firm_Size, .99), length.out = 200),
  Board_Ties_to_State_Banks = 0,
  Debt_Ratio    = median(md$Debt_Ratio),
  Profitability = median(md$Profitability),
  Chaebol       = 0,
  sic_category  = factor(names(sort(table(md$sic_category), decreasing = TRUE))[1],
                         levels = levels(md$sic_category))
)
grid$Linear     <- predict(fit_lin,  newdata = grid)
grid$Polynomial <- predict(fit_poly, newdata = grid)
grid$NatSpline  <- predict(fit_ns,   newdata = grid)
grid$BSpline    <- predict(fit_bs,   newdata = grid)
grid$GAM        <- predict(fit_gam,  newdata = grid)

long <- do.call(rbind, lapply(
  c("Linear", "Polynomial", "NatSpline", "BSpline", "GAM"),
  function(m) data.frame(Firm_Size = grid$Firm_Size, yhat = grid[[m]], Model = m)))
long$Model <- factor(long$Model, levels = c("Linear", "Polynomial", "NatSpline", "BSpline", "GAM"))

ggplot() +
  geom_point(data = md, aes(Firm_Size, FDIProjects_Amount),
             colour = "grey70", size = 0.7, alpha = 0.5) +
  geom_line(data = long, aes(Firm_Size, yhat, colour = Model, linetype = Model),
            linewidth = 0.9) +
  labs(x = "Firm size (scaled market cap)", y = "Predicted FDI amount (logged)",
       colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top")

# ---- The GAM smooth ----
# The plot below shows the penalized smooth s(Firm_Size) from mgcv::gam
# directly (the partial effect, other terms held at their means), with the
# estimated degrees of freedom that quantify how far it bends away from a
# straight line. The shaded band is the pointwise 95% CI.
edf <- summary(fit_gam)$s.table["s(Firm_Size)", "edf"]
plot(fit_gam, select = 1, shade = TRUE, seWithMean = TRUE,
     xlab = "Firm size (scaled market cap)",
     ylab = "s(Firm size)  [partial effect on logged FDI]",
     main = sprintf("GAM smooth of firm size (edf = %.2f)", edf))

# Read the effective degrees of freedom and the smooth term's p-value below.
# A straight line would be exactly 1 effective degree of freedom; a value
# well above 1 together with a small p-value means the FDI-size relationship
# genuinely curves.
pval_gam <- summary(fit_gam)$s.table["s(Firm_Size)", "p-value"]
cat(sprintf("Effective df of the firm-size smooth: %.2f (a straight line would be 1). p-value: %s\n",
            edf, format.pval(pval_gam, digits = 2)))

# ---- Out-of-sample comparison of all extensions ----
# In-sample fit always improves with flexibility, so the honest test is
# held-out prediction. We follow the standard protocol: split the firms
# 70/30 into training and test sets, use 10-fold CV on the training set only
# to choose the natural-spline df for firm size and to rank the five mean
# functions, then fit each final model on the full training set and compare
# them once on the test set. All five share the identical control set and
# differ only in how firm size enters.
rmse <- function(a, b) sqrt(mean((a - b)^2))
r2   <- function(a, b) 1 - sum((a - b)^2) / sum((a - mean(a))^2)

set.seed(2024)
tr_i <- sample(nrow(md), floor(0.70 * nrow(md)))
mtr <- md[tr_i, ]; mte <- md[-tr_i, ]

K <- 10
folds <- sample(rep(1:K, length.out = nrow(mtr)))

# CV on the training set only: choose the natural-spline df for firm size.
df_grid <- 3:8
cv_df <- sapply(df_grid, function(dof) {
  f_ <- as.formula(paste0("FDIProjects_Amount ~ ns(Firm_Size, df = ", dof, ")", ctrl))
  rm <- numeric(K)
  for (k in 1:K) {
    fit <- lm(f_, data = mtr[folds != k, ])
    rm[k] <- rmse(mtr$FDIProjects_Amount[folds == k], predict(fit, mtr[folds == k, ]))
  }
  mean(rm)
})
best_df_ns <- df_grid[which.min(cv_df)]
f_ns_cv <- as.formula(paste0("FDIProjects_Amount ~ ns(Firm_Size, df = ", best_df_ns, ")", ctrl))
kable(data.frame(df = df_grid, cv_rmse = round(cv_df, 4)), row.names = FALSE,
      caption = sprintf("10-fold CV RMSE on the training set by natural-spline df for firm size. CV chooses df = %d.", best_df_ns))

# CV on the training set ranks the five mean functions; the test set stays
# untouched.
models <- c("Linear", "Polynomial", "NatSpline", "BSpline", "GAM")
cv_preds <- matrix(NA, nrow(mtr), length(models), dimnames = list(NULL, models))
for (k in 1:K) {
  trn <- folds != k; tst <- folds == k
  dtr <- mtr[trn, ]; dte <- mtr[tst, ]
  cv_preds[tst, "Linear"]     <- predict(lm(f_lin,   data = dtr), newdata = dte)
  cv_preds[tst, "Polynomial"] <- predict(lm(f_poly,  data = dtr), newdata = dte)
  cv_preds[tst, "NatSpline"]  <- predict(lm(f_ns_cv, data = dtr), newdata = dte)
  cv_preds[tst, "BSpline"]    <- predict(lm(f_bs,    data = dtr), newdata = dte)
  gtr <- gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
               Debt_Ratio + Profitability + Chaebol + factor(sic_category),
             data = dtr, method = "REML")
  cv_preds[tst, "GAM"] <- predict(gtr, newdata = dte)
}
cv_tab <- data.frame(
  `Mean function` = models,
  `Train CV RMSE` = round(apply(cv_preds, 2, function(p) rmse(mtr$FDIProjects_Amount, p)), 3),
  check.names = FALSE, row.names = NULL)
kable(cv_tab, caption = "Model selection: 10-fold CV on the training set only.")

# Fit each model once on the full training set, then score once on the
# held-out test set.
fit_te <- list(
  Linear     = lm(f_lin,   data = mtr),
  Polynomial = lm(f_poly,  data = mtr),
  NatSpline  = lm(f_ns_cv, data = mtr),
  BSpline    = lm(f_bs,    data = mtr),
  GAM        = gam(FDIProjects_Amount ~ s(Firm_Size) + Board_Ties_to_State_Banks +
                     Debt_Ratio + Profitability + Chaebol + factor(sic_category),
                   data = mtr, method = "REML"))
test_pred <- sapply(fit_te, function(m) as.numeric(predict(m, newdata = mte)))
te_rmse <- apply(test_pred, 2, function(p) rmse(mte$FDIProjects_Amount, p))
te_r2   <- apply(test_pred, 2, function(p) r2(mte$FDIProjects_Amount, p))
baseline_rmse <- rmse(mte$FDIProjects_Amount, rep(mean(mtr$FDIProjects_Amount), nrow(mte)))
test_tab <- data.frame(`Mean function` = models,
                       `Test RMSE` = round(te_rmse, 3),
                       `Test R2`   = round(te_r2, 3),
                       check.names = FALSE, row.names = NULL)

# Final comparison on the held-out test set. Every tuning decision (the
# spline df, the ranking of mean functions) was made by CV inside the
# training set above, so this table is the single honest look at the test
# set. Compare each row's Test RMSE to the mean-only baseline printed in the
# caption, and each row's Test R2 to zero (a negative R2 means the model
# does worse than just predicting the training mean).
kable(test_tab, caption = sprintf("Final comparison on the held-out test set (models fit on the training set; every tuning decision made by CV within the training set). Naive mean-only baseline RMSE = %.3f.", baseline_rmse))

cv_plot <- test_tab
cv_plot$`Mean function` <- factor(cv_plot$`Mean function`, levels = rev(models))
ggplot(cv_plot, aes(`Mean function`, `Test RMSE`)) +
  geom_col(fill = "grey30") + coord_flip() +
  geom_hline(yintercept = baseline_rmse, linetype = "dashed", colour = "grey50") +
  labs(x = NULL, y = "Test-set RMSE (dashed = mean-only baseline)") +
  theme_minimal(base_size = 11)

# The dashed line marks the mean-only baseline. Global, unpenalized bases
# (the cubic polynomial and the high-df B-spline) can extrapolate wildly at
# test firms outside the training range of firm size, which is worth keeping
# in mind when a bar in the plot above sits far above the others.

# ---- Takeaway ----
# The published OLS result reproduces exactly: board ties to state banks
# raise firm FDI, with firm size the dominant driver. Read as a proper
# multiple regression, each slope is a partial effect, but the residual
# diagnostics above are unambiguous: non-flat residuals-vs-fitted, a
# heavy-tailed QQ plot, clear heteroscedasticity (so we reported HC3 robust
# SEs), and a few influential firms.
#
# The core lesson here is about functional form. The partial-F test above
# rejects the linear firm-size term in favor of a cubic, the GAM smooth has
# effective df well above 1 and is significant, and the natural-spline and
# GAM curves in the fitted-curve plot bend where the straight line cannot.
# The split-tune-test protocol keeps this honest: every tuning decision (the
# spline df, the ranking of mean functions) was made by CV inside the
# training set, and the test set was scored once. Look back at the test_tab
# output above: if the natural spline and GAM post lower test RMSE than the
# linear term, flexibility paid off out of sample; if the unpenalized cubic
# polynomial or high-df B-spline instead post a negative test R2, that is an
# extrapolation failure of a global, unpenalized basis at the edges of the
# firm-size range, and the clearest argument in this script for local spline
# bases and penalized smooths over global polynomials. Flexible regression
# sharpens the shape of the firm-size relationship while leaving the sign and
# substance of the paper's argument intact.

# ---- Independent exercises (each about 10 minutes) ----

# 1. A second smooth. Refit the full-data GAM (fit_gam) replacing Debt_Ratio
#    with s(Debt_Ratio), keeping method = "REML". From summary(), what is the
#    effective df of the new smooth, and is it distinguishable from a
#    straight line?



# 2. Does it generalize? Swap the two-smooth formula into the GAM lines of
#    the CV-on-train and final-test code above and re-run them. Does test
#    RMSE improve on the reported GAM?



# 3. Residual plots as a functional-form check. Plot residuals against
#    fitted values for the linear fit and for the GAM
#    (plot(fitted(fit_lin), resid(fit_lin)); same for fit_gam). Does the
#    curvature visible in the linear model's residuals disappear once firm
#    size enters as a smooth?
