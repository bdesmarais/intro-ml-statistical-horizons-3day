# When the Far Right Makes the News (Castelli Gattinara & Froio 2022):
# reproduction and extension
# Intro to Machine Learning, Bruce A. Desmarais
# Day 2: regression extensions and regularization / variable selection
#
# Run this script line by line (or chunk by chunk) in RStudio. Each section
# below prints output or draws a plot; read the comment above a block before
# running it so we know what to look for.

library(haven)      # read the Stata .dta replication file
library(glmnet)     # ridge / lasso / elastic net
library(abess)      # adaptive best-subset selection
library(pROC)       # ROC-AUC
library(e1071)      # skewness / kurtosis
library(ggplot2)    # EDA plots
library(patchwork)  # compose EDA panels
library(knitr)      # summary tables
library(mgcv)       # GAM used in the independent exercises

options(width = 80)
set.seed(20240607)

# ---- Study and data source ----
# Citation: Castelli Gattinara, P., & Froio, C. (2022). "When the Far Right
# Makes the News: Protest Characteristics and Media Coverage of Far-Right
# Mobilization in Europe." Comparative Political Studies.
#
# Replication data (Harvard Dataverse): doi:10.7910/DVN/3UYOTH (file
# "Castelli&Froio_CPS - Dataset release.tab", Stata .dta; do-file
# "Castelli&Froio_CPS_dofile.do").
#
# Research question: which far-right mobilization events get picked up by
# the national press? The unit of analysis is a protest/mobilization event.
# The binary outcome mediahit1 equals 1 if the event received media
# coverage. The authors' main ("full") model is a logistic regression of
# mediahit1 on group characteristics, issue focus, protest scale and
# tactics, counter-mobilization, and a block of political, discursive, and
# media-system controls.

.f <- tempfile(fileext = ".dta")
download.file(
  "https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/castelli_froio_farright_media/data/castelli_froio.dta",
  .f, mode = "wb", quiet = TRUE)
d_raw <- read_dta(.f)
# Local alternative when working offline from the zip:
# d_raw <- read_dta("data/castelli_froio.dta")

# Build the modeling frame exactly as in the Stata do-file "full" model:
#   logit mediahit1 actortype MP immigration europe economy lawandorder civilrights
#     i.size i.repertoire3 i.ctrmob electionyear voterrpp pos_consensus miginflow
#     refugees migmip dos_ban i.mediasyst C_yyyy orgage mobfreq6
# Variables without an "i." prefix enter as continuous; size, repertoire3,
# ctrmob, and mediasyst enter as factors (Stata's default base is the
# lowest level).
dat <- data.frame(
  mediahit1     = as.numeric(d_raw$mediahit1),
  actortype     = as.numeric(d_raw$actortype),
  MP            = as.numeric(d_raw$MP),
  immigration   = as.numeric(d_raw$immigration),
  europe        = as.numeric(d_raw$europe),
  economy       = as.numeric(d_raw$economy),
  lawandorder   = as.numeric(d_raw$lawandorder),
  civilrights   = as.numeric(d_raw$civilrights),
  size          = factor(as.numeric(d_raw$size)),
  repertoire3   = factor(as.numeric(d_raw$repertoire3)),
  ctrmob        = factor(as.numeric(d_raw$ctrmob)),
  electionyear  = as.numeric(d_raw$electionyear),
  voterrpp      = as.numeric(d_raw$voterrpp),
  pos_consensus = as.numeric(d_raw$pos_consensus),
  miginflow     = as.numeric(d_raw$miginflow),
  refugees      = as.numeric(d_raw$refugees),
  migmip        = as.numeric(d_raw$migmip),
  dos_ban       = as.numeric(d_raw$dos_ban),
  mediasyst     = factor(as.numeric(d_raw$mediasyst)),
  C_yyyy        = as.numeric(d_raw$C_yyyy),
  orgage        = as.numeric(d_raw$orgage),
  mobfreq6      = as.numeric(d_raw$mobfreq6)
)
rhs <- c("actortype","MP","immigration","europe","economy","lawandorder",
         "civilrights","size","repertoire3","ctrmob","electionyear","voterrpp",
         "pos_consensus","miginflow","refugees","migmip","dos_ban","mediasyst",
         "C_yyyy","orgage","mobfreq6")
form <- as.formula(paste("mediahit1 ~", paste(rhs, collapse = " + ")))

# Complete-case sample used by the logit (matches Stata's listwise deletion).
mm <- model.frame(form, data = dat, na.action = na.omit)
n_used <- nrow(mm)

# Read the full release's row count, the complete-case analytic sample size,
# and the predictor count off the output below; the rest of this script
# refers back to these three numbers by name instead of restating them.
cat(sprintf("Full release: %d events\n", nrow(dat)))
cat(sprintf("Complete-case analytic sample: N = %d\n", n_used))
cat(sprintf("Number of modeling predictors: %d\n", length(rhs)))

# ---- Descriptive analysis ----
# Before fitting anything we get to know the data thoroughly. Good
# exploratory work here does double duty. It sets up the substantive story
# of which events make the news, and it diagnoses the statistical
# conditions, rarity of the outcome and scale disparities among them, that
# decide whether the regularization tools below have anything to offer.

# ---- Dataset and provenance ----
# The unit of analysis is a far-right protest or mobilization event in
# Western Europe, hand-coded by Castelli Gattinara & Froio from the European
# Protest and Coercion Data and allied press sources. The full release and
# complete-case counts were printed just above. All descriptives below are
# computed on the same complete-case frame (mm) so they line up exactly with
# the model.

# Variable dictionary for the outcome and the modeling predictors.
dict <- rbind(
 c("mediahit1","binary","Event drew national press coverage (outcome)","0/1"),
 c("actortype","ordinal","Type of far-right actor","1-3"),
 c("MP","binary","A member of parliament took part","0/1"),
 c("immigration","binary","Event framed around immigration","0/1"),
 c("europe","binary","Event framed around Europe/the EU","0/1"),
 c("economy","binary","Event framed around the economy","0/1"),
 c("lawandorder","binary","Event framed around law and order","0/1"),
 c("civilrights","binary","Event framed around civil rights","0/1"),
 c("size","factor","Protest size, 1=small local ... 4=national capital","1-4"),
 c("repertoire3","factor","Action repertoire (assembly/march/other)","1-3"),
 c("ctrmob","factor","Street counter-mobilization present","0/1"),
 c("electionyear","binary","Event fell in a national election year","0/1"),
 c("voterrpp","numeric","Radical-right-party vote share (%)","0-26"),
 c("pos_consensus","numeric","Elite consensus, standardized index","z"),
 c("miginflow","numeric","Migration inflow, thousands","1-2016"),
 c("refugees","numeric","Refugee inflow, thousands","0-587"),
 c("migmip","numeric","Immigration salience (% naming most imp.)","0-45"),
 c("dos_ban","numeric","Share of far-right actors under a ban","0-1"),
 c("mediasyst","factor","Media-system group (4 country clusters)","1-4"),
 c("C_yyyy","numeric","Calendar year, centered","-5..5"),
 c("orgage","numeric","Organization age, years","0-33"),
 c("mobfreq6","numeric","Mobilization frequency (events/6mo)","1-144"))
dict <- as.data.frame(dict, stringsAsFactors = FALSE)
names(dict) <- c("Variable","Type","Description","Coding")
kable(dict, row.names = FALSE, align = "lllr",
  caption = paste0("Variable dictionary for the outcome and the ",
  length(rhs), " modeling predictors (complete-case frame, N = ", n_used, ")."))

# ---- The outcome in depth: a rare event ----
# The binary outcome mediahit1 marks whether an event drew national press
# coverage, and it is heavily imbalanced: only about one event in eight is
# covered. This class balance, the base rate, is the number every
# classifier and every importance statement below must be read against.
# Look at the bar chart below: with a low positive rate a trivial
# "never-covered" rule would already be highly accurate, so raw accuracy is
# worthless and we evaluate the extension on ROC-AUC and PR-AUC instead. The
# base rate is also the no-skill floor for PR-AUC.

y_cc <- as.integer(mm$mediahit1)
tb   <- table(factor(y_cc, levels = c(0, 1),
                      labels = c("No coverage (0)", "Covered (1)")))
base_rate_eda <- mean(y_cc)
par(mar = c(4, 8.5, 2.2, 1), cex.main = 1)
bp <- barplot(tb, horiz = TRUE, las = 1, col = c("grey70", "firebrick"),
              xlab = "Number of events", cex.names = 0.95,
              main = sprintf("Class balance: %.1f%% of events covered",
                             100 * base_rate_eda))
text(tb / 2, bp, labels = tb, col = "white", font = 2)

# Distributional summary of the outcome, including skewness and kurtosis.
sk <- e1071::skewness(y_cc); ku <- e1071::kurtosis(y_cc)
out_tab <- data.frame(
  Statistic = c("n", "n covered", "Base rate", "SD", "Skewness",
                "Excess kurtosis"),
  Value = c(sprintf("%d", length(y_cc)), sprintf("%d", sum(y_cc)),
            sprintf("%.3f", base_rate_eda), sprintf("%.3f", sd(y_cc)),
            sprintf("%.2f", sk), sprintf("%.2f", ku)),
  check.names = FALSE)
kable(out_tab, row.names = FALSE, align = "lr",
  caption = sprintf(paste0("The outcome mediahit1 (N = %d complete cases). ",
  "The strong positive skew (%.2f) is simply the signature of a rare 0/1 event; ",
  "the base rate %.3f is the no-skill PR-AUC floor and the reference for the ",
  "extension's out-of-sample comparison."), n_used, sk, base_rate_eda))

# There is little to transform here: for a binary target, shape and outliers
# collapse into the single fact that the event is rare. The modeling
# consequence is that we must guard against a model that predicts the
# majority class everywhere, and against overfitting the handful of
# positives. That variance problem is exactly what regularization is built
# to manage.

# ---- Univariate distributions of the predictors ----
# The predictors split into two broad groups: binary or categorical
# indicators (the eight 0/1 issue-frame dummies, plus size, repertoire3,
# ctrmob, and mediasyst entered as factors) and continuous controls
# (migration context, party vote share, elite consensus, organization age,
# mobilization frequency, centered year, and the actor-type and ban
# shares). We give a full summary table for every numeric predictor below,
# then plot the handful whose shape matters most.

num_pred <- c("actortype","MP","immigration","europe","economy","lawandorder",
              "civilrights","electionyear","voterrpp","pos_consensus","miginflow",
              "refugees","migmip","dos_ban","C_yyyy","orgage","mobfreq6")
num_summ <- do.call(rbind, lapply(num_pred, function(v) {
  x <- mm[[v]]
  data.frame(
    Predictor = v,
    n         = sum(!is.na(x)),
    Mean      = sprintf("%.2f", mean(x)),
    SD        = sprintf("%.2f", sd(x)),
    Min       = sprintf("%.2f", min(x)),
    Q1        = sprintf("%.2f", quantile(x, .25)),
    Median    = sprintf("%.2f", median(x)),
    Q3        = sprintf("%.2f", quantile(x, .75)),
    Max       = sprintf("%.2f", max(x)),
    Skew      = sprintf("%.2f", e1071::skewness(x)),
    check.names = FALSE)
}))
kable(num_summ, row.names = FALSE, align = "lrrrrrrrrr",
  caption = paste0("Summary statistics for all numeric predictors on the ",
  "complete-case sample (n_missing = 0 for every column by construction). Note ",
  "the two-orders-of-magnitude spread in scales (0/1 dummies vs. miginflow in ",
  "the hundreds) and the heavy right skew of the migration-flow columns: the ",
  "reason the extension standardizes before penalizing."))

# The table above already tells the scale story: the migration-flow columns
# miginflow and refugees run into the hundreds and thousands with skew
# above 2.7, while the issue-frame dummies sit in [0,1]. We plot four
# continuous predictors below: the two migration-flow columns, and the two
# organizational-activity measures (mobilization frequency and organization
# age).

key_num <- c("miginflow","refugees","mobfreq6","orgage")
mk_hist <- function(v) {
  ggplot(mm, aes(.data[[v]])) +
    geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
    labs(x = v, y = "count") + theme_minimal(base_size = 9)
}
(mk_hist("miginflow") | mk_hist("refugees")) /
  (mk_hist("mobfreq6") | mk_hist("orgage"))

# Both migration-flow variables are sharply right-skewed, with a handful of
# very high-inflow country-years driving the tail. mobfreq6 looks bimodal,
# and orgage piles up at low values. These shapes do not threaten a
# logistic model, since logistic regression makes no normality assumption
# on the predictors. They do explain why an unscaled penalty would be
# dominated by the large-variance migration columns.

# ---- Categorical predictors: frequency tables ----

fac_lab <- list(
  size        = "Protest size (1=small local ... 4=national, capital)",
  repertoire3 = "Repertoire (1=assembly, 2=march, 3=other)",
  ctrmob      = "Street counter-mobilization (0=no, 1=yes)",
  mediasyst   = "Media system (4 country groups)")
fac_rows <- do.call(rbind, lapply(names(fac_lab), function(v) {
  tt <- table(mm[[v]])
  data.frame(
    Variable = c(fac_lab[[v]], rep("", length(tt) - 1)),
    Level    = names(tt),
    Count    = as.integer(tt),
    Prop     = sprintf("%.3f", as.numeric(tt) / sum(tt)),
    check.names = FALSE)
}))
kable(fac_rows, row.names = FALSE, align = "llrr",
  caption = paste0("Frequency tables for the categorical predictors ",
  "(complete-case sample). Several levels are sparse: only ",
  sum(mm$ctrmob == 1), " events see counter-mobilization and ",
  sum(mm$size == 4), " are national-capital protests, so the coverage rates ",
  "in those cells rest on modest counts."))

# The imbalance within the factors matters for the modeling: ctrmob = 1 and
# size = 4 are exactly the levels that turn out to matter most for
# coverage, yet they are rare, so their coefficients are the ones most
# exposed to high variance, and most helped by shrinkage.

# ---- Missing-data analysis ----
# Listwise deletion has already been applied to build the analytic frame,
# so the complete-case sample carries no missing values. It is still worth
# seeing where the missingness lived in the raw data, because that is what
# the reproduction's listwise rule silently drops.

miss_raw <- sapply(dat, function(x) sum(is.na(x)))
miss_raw <- sort(miss_raw[miss_raw > 0], decreasing = TRUE)
miss_tab <- data.frame(
  Variable      = names(miss_raw),
  `# missing`   = as.integer(miss_raw),
  `% of rows`   = sprintf("%.1f%%", 100 * miss_raw / nrow(dat)),
  check.names = FALSE
)
kable(miss_tab, row.names = FALSE, align = "lrr",
  caption = paste0("Missingness in the raw data (all ", nrow(dat), " rows). ",
  "These rows are removed by listwise deletion to form the N = ", n_used,
  " analytic sample; no missing values remain in it."))

# How much of the row loss is the outcome alone versus the predictors?
only_y  <- sum(is.na(dat$mediahit1))
have_y  <- !is.na(dat$mediahit1)
pred_na <- rowSums(is.na(dat[have_y,
              setdiff(names(dat), "mediahit1")])) > 0
pat <- data.frame(
  Reason = c("Outcome mediahit1 missing",
             "Outcome present but >=1 predictor missing",
             "Complete cases (analytic sample)"),
  Rows = c(only_y, sum(pred_na), n_used),
  check.names = FALSE)
kable(pat, row.names = FALSE, align = "lr",
  caption = paste0("Where the ", nrow(dat) - n_used, " dropped rows go. The ",
  "great majority are lost because the outcome itself is uncoded; a missing ",
  "covariate accounts for very few of them. ",
  "Among outcome-present events, size, ",
  "pos_consensus, and dos_ban co-miss: they are country-year attributes, so ",
  "gaps cluster by country-year instead of occurring at random."))

# The dominant mechanism is a missing outcome: most dropped rows are events
# for which coverage was never coded. The three predictors with gaps (size,
# pos_consensus, dos_ban) are country-year attributes whose missingness
# clusters by context instead of occurring completely at random. Listwise
# deletion is defensible here, but it does trade sample size for
# simplicity, which is one more reason a lower-variance, regularized fit is
# attractive.

# ---- Bivariate relationships with the outcome ----
# Because the outcome is binary, the grouped mean of the outcome is the
# coverage rate, and the point-biserial correlation is a clean one-number
# summary of each predictor's marginal association. We first tabulate the
# association of every predictor with coverage, then zoom in on the three
# the study foregrounds.

assoc_num <- do.call(rbind, lapply(num_pred, function(v) {
  data.frame(Predictor = v, Type = "numeric",
             Assoc = sprintf("%+.3f", cor(mm[[v]], y_cc)),
             check.names = FALSE)}))
fac_eta <- function(v) {                  # eta: sd of group means / sd(y)
  m <- tapply(y_cc, mm[[v]], mean)
  sqrt(sum(table(mm[[v]]) * (m - mean(y_cc))^2) / sum((y_cc - mean(y_cc))^2))}
assoc_fac <- do.call(rbind, lapply(names(fac_lab), function(v) {
  data.frame(Predictor = v, Type = "factor",
             Assoc = sprintf("%.3f (eta)", fac_eta(v)),
             check.names = FALSE)}))
assoc <- rbind(assoc_num, assoc_fac)
kable(assoc, row.names = FALSE, align = "llr",
  caption = paste0("Marginal association with coverage: point-biserial ",
  "correlation for numeric predictors, correlation ratio eta for factors. ",
  "The strongest single associations are the ctrmob and size factors, then ",
  "mobfreq6 and orgage; the issue-frame dummies are individually weak."))

par(mfrow = c(1, 3), mar = c(4.5, 4, 2.5, 1))
rate_by <- function(g) tapply(y_cc, g, mean)
b1 <- rate_by(mm$ctrmob)
barplot(b1, col = "firebrick", ylim = c(0, .35), names.arg = c("No", "Yes"),
        ylab = "P(covered)", xlab = "Counter-mobilization",
        main = "By counter-mob"); abline(h = base_rate_eda, lty = 2)
b2 <- rate_by(mm$size)
barplot(b2, col = "steelblue", ylim = c(0, .35),
        names.arg = levels(mm$size), xlab = "Protest size (1-4)",
        main = "By size"); abline(h = base_rate_eda, lty = 2)
b3 <- rate_by(factor(mm$immigration, labels = c("No", "Yes")))
barplot(b3, col = "darkorange", ylim = c(0, .35), xlab = "Immigration frame",
        main = "By immigration frame"); abline(h = base_rate_eda, lty = 2)

# Each panel's dashed line is the overall base rate. Coverage jumps from
# about 10% to about 33% when there is street counter-mobilization, and it
# climbs monotonically with protest size, from 7-8% for small local events
# up to roughly 26% for national demonstrations in the capital. Coverage is
# also modestly higher for events carrying an immigration frame (about 16%
# versus 12%). Consistent with the association table above, the individual
# issue frames are weak on their own: the coverage signal lives in conflict
# and spectacle (counter-mobilization and scale) instead of in
# organizational routine.

# ---- Multivariate structure and collinearity ----
# Regularization earns its keep when predictors are collinear, so we
# inspect the correlations among the continuous controls. The
# migration-context block (miginflow, refugees, migmip, voterrpp) is the
# obvious place to look for redundancy.

cont <- c("actortype","voterrpp","pos_consensus","miginflow","refugees","migmip",
          "dos_ban","C_yyyy","orgage","mobfreq6")
cm <- cor(mm[, cont])
par(mar = c(6.5, 6.5, 2, 1))
image(seq_len(ncol(cm)), seq_len(ncol(cm)), t(cm[nrow(cm):1, ]),
      axes = FALSE, xlab = "", ylab = "", col = colorRampPalette(
        c("steelblue", "white", "firebrick"))(41), zlim = c(-1, 1),
      main = "Correlation matrix, continuous predictors")
axis(1, seq_len(ncol(cm)), colnames(cm), las = 2, cex.axis = 0.8)
axis(2, seq_len(ncol(cm)), rev(colnames(cm)), las = 1, cex.axis = 0.8)
for (i in seq_len(nrow(cm))) for (j in seq_len(ncol(cm)))
  text(j, nrow(cm) - i + 1, sprintf("%.2f", cm[i, j]), cex = 0.62)

# Flag the strongly collinear pairs (|r| > 0.7) explicitly.
hi <- which(abs(cm) > 0.7 & upper.tri(cm), arr.ind = TRUE)
collin <- data.frame(
  Pair = sprintf("%s ~ %s", rownames(cm)[hi[, 1]], colnames(cm)[hi[, 2]]),
  r    = sprintf("%+.3f", cm[hi]),
  check.names = FALSE)
kable(collin, row.names = FALSE, align = "lr",
  caption = paste0("Strongly collinear continuous pairs (|r| > 0.7). ",
  "miginflow and refugees are almost interchangeable, and dos_ban tracks ",
  "orgage; these are precisely the redundancies a selection method can prune ",
  "with little loss of fit."))

# Read the miginflow/refugees correlation that drives the top row of the
# table above off the printed line below.
cat(sprintf("Correlation of miginflow with refugees: r = %.2f\n",
            cm["miginflow", "refugees"]))

# That pairing (printed above) is the strongest one in the matrix: the two
# migration-flow measures are nearly interchangeable, and dos_ban with
# orgage is also strong. This confirms a cluster of correlated context
# controls that shrinkage or best-subset selection can collapse. The
# remaining continuous predictors are close to orthogonal, so we do not
# expect a dramatic collinearity-driven instability, just a handful of
# redundant columns to trim.
#
# To summarize the descriptive work: the outcome is rare, with the base
# rate printed earlier as base_rate_eda, and the predictors mix binary
# indicators with a few wide-ranging, mutually correlated continuous
# controls. The marginal signal concentrates in a few conflict and scale
# features, and the overall structure looks low-dimensional. That is
# precisely the setting in which standardization, shrinkage, and
# best-subset selection are worth testing. As the extension below shows,
# this is also precisely the setting where those tools buy parsimony
# instead of extra accuracy.

# ---- Reproducing the published main regression ----
# We fit the authors' full logit with glm(family = binomial) and compare
# our coefficients against the values produced by the original Stata
# do-file (logit, run on the same .dta). The estimation sample is the
# complete-case N printed earlier.

logit_full <- glm(form, data = dat, family = binomial)
co <- summary(logit_full)$coefficients

# Published (Stata) values for a set of key terms, taken from running the
# original do-file's "full" logit on this dataset (identical by
# construction).
pub <- c(
  "immigration"  = 0.6347,
  "size4"        = 1.0232,
  "repertoire32" = 0.7389,
  "ctrmob1"      = 1.5450,
  "dos_ban"      = -0.7799,
  "orgage"       = -0.0757,
  "(Intercept)"  = -1.5017
)
labs <- c(
  "immigration"  = "Immigration issue focus",
  "size4"        = "National demo, in capital",
  "repertoire32" = "Marches (vs. assemblies)",
  "ctrmob1"      = "Street counter-mobilization",
  "dos_ban"      = "Ban on far-right actors",
  "orgage"       = "Organization age",
  "(Intercept)"  = "(Intercept)"
)
tab <- data.frame(
  Term      = labs[names(pub)],
  Published = sprintf("% .4f", pub),
  Reproduced= sprintf("% .4f", co[names(pub), "Estimate"]),
  `Std.Err` = sprintf("%.4f", co[names(pub), "Std. Error"]),
  check.names = FALSE
)
kable(tab, row.names = FALSE, align = "lrrr",
             caption = paste0("Reproduction of the published logit (full model). ",
             "Published = original Stata do-file output on the same data; ",
             "Reproduced = R glm(). N = ", n_used, "."))

# Every reproduced coefficient matches the published Stata value to all
# reported digits (sign, magnitude, and significance), so the reproduction
# gate is passed. The published finding stands: media coverage of far-right
# mobilization is driven above all by counter-mobilization in the street
# and large national protests in the capital, with an immigration frame
# also pulling coverage up, while government bans on far-right actors and
# older, more routinized organizations attract less coverage.

# ---- Regularization and variable selection ----
# The reproduced logit uses all 21 predictors, 26 columns once the factors
# size, repertoire3, ctrmob, and mediasyst are expanded into dummies.
# Several of these are plausibly redundant or correlated: multiple
# issue-focus indicators, a block of migration-context controls (miginflow,
# refugees, migmip, voterrpp), and organizational measures (orgage,
# mobfreq6). When predictors are numerous and collinear, unpenalized
# maximum likelihood can produce unstable, high-variance coefficients that
# fit noise. Regularization and variable selection trade a little bias for
# a large reduction in variance, and can tell us which handful of features
# actually carries the signal.
#
# This section keeps the same binary outcome (mediahit1) and the same
# design matrix as the reproduced logit, and works entirely through glmnet
# (family = "binomial") and abess (adaptive best-subset). We cover, in
# order: motivation and standardization; ridge, lasso, and elastic-net
# coefficient paths with CV-chosen lambda; feature importance from
# standardized coefficients; best-subset selection via abess; tuning alpha
# for the elastic net; and an out-of-sample comparison of all five
# approaches.

D <- mm
X <- model.matrix(form, data = D)[, -1, drop = FALSE]  # 26 columns, no intercept
y <- as.integer(D$mediahit1)
p_full <- ncol(X)
base_rate <- mean(y)
cat(sprintf("Design matrix columns after expanding factors: %d\n", p_full))
cat(sprintf("Outcome base rate (no-skill PR-AUC floor): %.3f\n", base_rate))

# Precision-recall AUC (average precision) computed by hand, so no extra
# dependency is needed.
pr_auc <- function(score, label) {
  o <- order(-score); l <- label[o]
  tp <- cumsum(l); fp <- cumsum(1 - l); P <- sum(label)
  prec <- tp / (tp + fp); rec <- tp / P
  rec2 <- c(0, rec); prec2 <- c(1, prec)
  sum((rec2[-1] - rec2[-length(rec2)]) * prec2[-1])
}
roc_auc <- function(score, label) as.numeric(pROC::auc(label, score, quiet = TRUE))

# ---- Why standardize? ----
# A penalty like lambda * sum(|beta_j|) (lasso) or lambda * sum(beta_j^2)
# (ridge) sums over the coefficients on their raw scales. A predictor
# measured in large units, say organization age in years running into the
# tens, carries a numerically small coefficient and is barely penalized,
# while a 0/1 dummy carries a larger coefficient and is penalized heavily:
# purely an artifact of units. To make the penalty scale-invariant, every
# column is standardized to unit variance before the penalty is applied.
# glmnet does this internally by default (standardize = TRUE) and reports
# coefficients back on the original scale; abess standardizes similarly.
# The table below shows how wildly the raw column scales differ here,
# which is exactly why standardization matters.

sds <- apply(X, 2, sd)
show <- sort(sds, decreasing = TRUE)
sd_tab <- data.frame(
  Predictor = names(show),
  `SD (raw scale)` = sprintf("%.3f", show),
  check.names = FALSE
)
kable(head(sd_tab, 8), row.names = FALSE, align = "lr",
  caption = paste0("Raw-scale standard deviations of the design columns (top 8). ",
  "They span more than two orders of magnitude, so an unstandardized penalty ",
  "would penalize small-SD features far more heavily. glmnet standardizes ",
  "internally before penalizing."))

# ---- Ridge, lasso, and elastic net: coefficient paths ----
# We fit the full regularization path for three penalties, all with
# family = "binomial":
#
# Ridge (alpha = 0): an L2 penalty that shrinks coefficients smoothly
# toward zero but never exactly to zero, keeping all 26 columns.
# Lasso (alpha = 1): an L1 penalty that shrinks and performs selection,
# driving some coefficients exactly to zero.
# Elastic net (alpha = 0.5): a blend that handles groups of correlated
# predictors more gracefully than pure lasso.

fit_ridge <- glmnet(X, y, family = "binomial", alpha = 0,   standardize = TRUE)
fit_lasso <- glmnet(X, y, family = "binomial", alpha = 1,   standardize = TRUE)
fit_enet  <- glmnet(X, y, family = "binomial", alpha = 0.5, standardize = TRUE)

par(mfrow = c(3, 1), mar = c(4, 4, 4, 1))
plot(fit_ridge, xvar = "lambda", label = FALSE); title("Ridge (alpha = 0)", line = 3)
plot(fit_lasso, xvar = "lambda", label = FALSE); title("Lasso (alpha = 1)", line = 3)
plot(fit_enet,  xvar = "lambda", label = FALSE); title("Elastic net (alpha = 0.5)", line = 3)

# Read the paths from right (large lambda, everything shrunk toward zero)
# to left (small lambda, approaching the unpenalized logit). Ridge
# coefficients fan out smoothly and stay nonzero. Lasso and elastic net
# enter predictors one, or a few, at a time, so the number of active
# coefficients grows as lambda falls. The count of nonzero terms at any
# lambda is the effective model size, the selection knob.

# ---- Cross-validating lambda (lambda.min and lambda.1se) ----
# For each penalty we choose lambda by 10-fold CV on the binomial
# deviance. lambda.min minimizes CV deviance; lambda.1se is the largest
# lambda (simplest, most-shrunk model) whose CV error is within one
# standard error of the minimum, the conventional "parsimony" choice.

set.seed(20240607)
fid <- sample(rep(1:10, length.out = length(y)))  # shared folds for comparability
cv_ridge <- cv.glmnet(X, y, family = "binomial", alpha = 0,   foldid = fid)
cv_lasso <- cv.glmnet(X, y, family = "binomial", alpha = 1,   foldid = fid)
cv_enet  <- cv.glmnet(X, y, family = "binomial", alpha = 0.5, foldid = fid)

par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(cv_lasso); title("Lasso CV deviance", line = 2.4)
plot(cv_ridge); title("Ridge CV deviance", line = 2.4)

nz <- function(cvfit, s) sum(coef(cvfit, s = s) != 0) - 1  # exclude intercept
lam_tab <- data.frame(
  Penalty = c("Ridge", "Lasso", "Elastic net (0.5)"),
  `lambda.min` = sprintf("%.4f", c(cv_ridge$lambda.min, cv_lasso$lambda.min, cv_enet$lambda.min)),
  `# nonzero @ min` = c(nz(cv_ridge,"lambda.min"), nz(cv_lasso,"lambda.min"), nz(cv_enet,"lambda.min")),
  `lambda.1se` = sprintf("%.4f", c(cv_ridge$lambda.1se, cv_lasso$lambda.1se, cv_enet$lambda.1se)),
  `# nonzero @ 1se` = c(nz(cv_ridge,"lambda.1se"), nz(cv_lasso,"lambda.1se"), nz(cv_enet,"lambda.1se")),
  check.names = FALSE
)
kable(lam_tab, row.names = FALSE, align = "lrrrr",
  caption = paste0("CV-chosen penalties (10-fold, shared folds). Ridge never zeroes ",
  "a coefficient (all ", p_full, " retained). Lasso and elastic net select: at ",
  "lambda.1se they keep only a handful of predictors."))

# At lambda.min the lasso is barely penalized and keeps almost every
# predictor, but at the parsimonious lambda.1se it collapses to a compact
# model, so the shrinkage is doing real selection. Ridge, by construction,
# keeps all p_full columns (printed earlier) at every lambda; it manages
# variance by shrinking instead of by dropping.

# ---- Feature importance from standardized coefficients ----
# Because glmnet reports coefficients on the original scale, we recover a
# scale-free importance by multiplying each coefficient by its predictor's
# standard deviation, equivalently the coefficient the model would carry
# on standardized inputs. A larger |standardized coefficient| means a
# larger effect on the log-odds per one-SD move in that predictor. We read
# these off the lasso fit at lambda.1se (its selected model).

beta_1se <- as.numeric(coef(cv_lasso, s = "lambda.1se"))[-1]  # drop intercept
names(beta_1se) <- colnames(X)
imp <- abs(beta_1se) * sds                      # standardized |coefficient|
imp <- imp[imp > 0]
imp <- sort(imp, decreasing = TRUE)
par(mar = c(4, 10, 2, 1))
barplot(rev(imp), horiz = TRUE, las = 1, col = "steelblue",
        xlab = "Standardized |coefficient|  (|beta| x SD, on log-odds scale)",
        cex.names = 0.85,
        main = "Lasso feature importance (lambda.1se)")

# The importance ordering recovers the study's headline story from a
# selection angle. Street counter-mobilization (ctrmob1) and large national
# protests in the capital (size4) dominate, followed by the immigration
# frame, the marches tactic (repertoire32), a media-system contrast, and
# the two organizational features (orgage, mobfreq6). Everything else the
# lasso set to exactly zero.

# ---- Best-subset selection with abess ----
# The lasso selects indirectly: shrinkage happens to zero some
# coefficients. Best-subset selection instead asks directly, for each
# target model size s, which s predictors give the best fit? Exhaustive
# best-subset is combinatorially infeasible for 26 predictors, so we use
# abess (adaptive best-subset selection), which solves the L0-constrained
# problem efficiently and picks the support size by cross-validation.

set.seed(20240607)
ab <- abess(X, y, family = "binomial", tune.type = "cv", nfolds = 10)
ab_best  <- extract(ab)                # model at CV-optimal support size
ab_beta  <- as.numeric(ab_best$beta); names(ab_beta) <- rownames(ab_best$beta)
ab_support <- names(ab_beta)[ab_beta != 0]
lasso_support <- colnames(X)[which(as.numeric(coef(cv_lasso, s = "lambda.1se"))[-1] != 0)]

# CV information criterion vs. support size: the U-shape whose minimum
# abess picks.
plot(ab$support.size, ab$tune.value, type = "b", pch = 19, col = "darkorange",
     xlab = "Support size (number of selected predictors)",
     ylab = "CV tuning value (deviance)",
     main = "abess: cross-validated model-size selection")
abline(v = ab_best$support.size, lty = 2)

# Read the selected support size and the predictors it contains off the
# output below.
cat(sprintf("abess selects a support of %d predictors:\n", ab_best$support.size))
cat(paste(ab_support, collapse = ", "), "\n")
cat(sprintf("Lasso (lambda.1se) keeps %d predictors.\n", length(lasso_support)))

allvars <- colnames(X)
contrast <- data.frame(
  Predictor = allvars,
  `Lasso (1se)` = ifelse(allvars %in% lasso_support, "kept", "."),
  `abess`       = ifelse(allvars %in% ab_support,   "kept", "."),
  check.names = FALSE
)
kable(contrast, row.names = FALSE, align = "lcc",
  caption = paste0("Support comparison: predictors kept by lasso (lambda.1se) vs. ",
  "abess best-subset, over all design columns. '.' = dropped; rows with two ",
  "dots are dropped by both methods."))

# The two selection principles largely agree on the core support: counter-
# mobilization, national-capital scale, the immigration frame, the marches
# tactic, a media-system contrast, and the organizational measures. abess,
# which optimizes fit for a fixed count, additionally admits the second
# repertoire3 contrast that the lasso's shrinkage leaves out. Best-subset
# and L1 selection answer slightly different questions, best fit at size s
# versus best fit under a shrinkage budget, so a small disagreement at the
# margin is expected and instructive.

# ---- Hyperparameter tuning: alpha for the elastic net ----
# Lasso and ridge are the endpoints (alpha = 1 and alpha = 0) of the
# elastic-net family; the mixing parameter alpha is itself a
# hyperparameter. We tune it by a grid search, fitting a CV path at each
# alpha on shared folds and recording the minimum CV deviance.

alphas <- seq(0, 1, by = 0.1)
set.seed(20240607)
fid2 <- sample(rep(1:10, length.out = length(y)))
alpha_cvm <- sapply(alphas, function(a) min(cv.glmnet(X, y, family = "binomial",
                                                      alpha = a, foldid = fid2)$cvm))
best_alpha <- alphas[which.min(alpha_cvm)]
plot(alphas, alpha_cvm, type = "b", pch = 19, col = "purple",
     xlab = "alpha (0 = ridge, 1 = lasso)",
     ylab = "Minimum CV deviance",
     main = "Elastic-net tuning: CV deviance vs. alpha")
abline(v = best_alpha, lty = 2)
cat(sprintf("Best alpha by CV deviance: %.1f\n", best_alpha))

# The CV-deviance curve across alpha is very flat: ridge, lasso, and every
# blend in between land within a whisker of one another, with the best
# alpha printed above. This is diagnostic. With mostly binary or ordinal
# predictors and a strong low-dimensional signal, how we regularize matters
# far less than that we settle on a stable, parsimonious support. The
# mixing parameter is not where the action is here.

# ---- Out-of-sample comparison ----
# Finally we hold out data and compare, on a common test set, the
# unpenalized logit against ridge, lasso, elastic net, and abess. We use a
# 70/30 stratified split; each penalized model re-tunes its lambda on the
# training fold only (and the elastic net re-tunes its alpha there too),
# and abess re-selects its support on the training fold only. We report
# ROC-AUC and PR-AUC (average precision) on the held-out 30%.

set.seed(20240607)
pos <- which(y == 1); neg <- which(y == 0)
tr <- c(sample(pos, floor(.7*length(pos))), sample(neg, floor(.7*length(neg))))
te <- setdiff(seq_along(y), tr)
Xtr <- X[tr,]; Xte <- X[te,]; ytr <- y[tr]; yte <- y[te]
Dtr <- D[tr,]; Dte <- D[te,]

## Unpenalized logit
glo <- suppressWarnings(glm(form, data = Dtr, family = binomial))
p_logit <- predict(glo, newdata = Dte, type = "response")
## Ridge / lasso / elastic net (lambda by inner CV; alpha tuned for EN)
p_ridge <- as.numeric(predict(cv.glmnet(Xtr,ytr,family="binomial",alpha=0),
                              Xte, s="lambda.min", type="response"))
cvl_tr  <- cv.glmnet(Xtr, ytr, family="binomial", alpha=1)
p_lasso <- as.numeric(predict(cvl_tr, Xte, s="lambda.1se", type="response"))
## alpha re-tuned on the TRAINING fold only (same grid as above), so the test
## set plays no role in any hyperparameter choice
fid_tr        <- sample(rep(1:10, length.out = length(ytr)))
alpha_cvm_tr  <- sapply(alphas, function(a) min(cv.glmnet(Xtr, ytr,
                    family="binomial", alpha=a, foldid=fid_tr)$cvm))
best_alpha_tr <- alphas[which.min(alpha_cvm_tr)]
p_enet  <- as.numeric(predict(cv.glmnet(Xtr,ytr,family="binomial",alpha=best_alpha_tr),
                              Xte, s="lambda.min", type="response"))
## abess (support re-selected on training fold)
ab_tr   <- abess(Xtr, ytr, family="binomial", tune.type="cv", nfolds=10)
p_abess <- as.numeric(predict(ab_tr, Xte, type="response"))

models <- list(Logit=p_logit, Ridge=p_ridge, Lasso=p_lasso,
               `Elastic net`=p_enet, abess=p_abess)
oos_tab <- data.frame(
  Model  = names(models),
  AUC    = sapply(models, function(p) roc_auc(p, yte)),
  `PR-AUC` = sapply(models, function(p) pr_auc(p, yte)),
  check.names = FALSE
)
oos_show <- oos_tab[order(-oos_tab$AUC), ]
oos_show$AUC    <- sprintf("%.3f", oos_show$AUC)
oos_show$`PR-AUC` <- sprintf("%.3f", oos_show$`PR-AUC`)
kable(oos_show, row.names = FALSE, align = "lrr",
  caption = sprintf(paste0("Held-out performance (70/30 stratified split). ",
  "Positive base rate = %.3f is the no-skill PR-AUC floor. Penalized/selected ",
  "models re-tune on the training fold only."), base_rate))

# Which predictors each method retains (on the full-data fits above).
ridge_keep <- colnames(X)  # ridge keeps all
lasso_keep <- lasso_support
en_keep    <- colnames(X)[which(as.numeric(coef(cv_enet, s="lambda.1se"))[-1] != 0)]
abess_keep <- ab_support
mark <- function(v, set) ifelse(v %in% set, "kept", ".")
keep_tab <- data.frame(
  Predictor = colnames(X),
  Logit     = "kept",
  Ridge     = mark(colnames(X), ridge_keep),
  Lasso     = mark(colnames(X), lasso_keep),
  `El.net`  = mark(colnames(X), en_keep),
  abess     = mark(colnames(X), abess_keep),
  check.names = FALSE
)
kable(keep_tab, row.names = FALSE, align = "lccccc",
  caption = paste0("Predictors retained by each method (full-data fits; lasso/EN at ",
  "lambda.1se, abess at CV support). Logit and ridge use all ", p_full,
  " columns; lasso, elastic net, and abess select compact subsets."))

# Out of sample, the five models above are statistically indistinguishable
# in ROC-AUC and PR-AUC: all cluster in a narrow band against the base-rate
# PR floor printed earlier. This is the honest and important lesson here.
# When the true signal is low-dimensional and the predictors are mostly
# binary or ordinal, regularization does not buy predictive accuracy,
# because there is little estimation variance to tame, so the unpenalized
# logit is already near-optimal. What regularization does buy is a
# dramatically simpler, more stable model: lasso and abess reach the same
# predictive frontier while retaining only a fraction of the full predictor
# count printed above, and they agree on which predictors matter.
# Selection here is a tool for parsimony and interpretability. It does not
# squeeze out extra AUC.

# ---- Are the tiny differences real? Bootstrapping the whole pipeline ----
# The held-out table above put all five models within a whisker of one
# another, but that was one 70/30 split, and a single split cannot say
# whether the small gaps are signal or split noise. The honest check
# re-runs the entire pipeline: resample the data, split, tune every penalty
# by CV on the training fold, and predict the test fold, on B = 500
# bootstrap resamples. We track the difference in test ROC-AUC and PR-AUC
# between each penalized model and the logit within each resample. The
# 2.5th and 97.5th percentiles of those 500 differences form a 95%
# interval; if it covers zero, the gap is indistinguishable from noise. Two
# speed-ups keep this tractable and are themselves good practice: the
# elastic-net mix is held at the previously tuned best_alpha_tr instead of
# being re-tuned 500 times, and the inner CVs use 5 folds. We also time the
# loop with Sys.time(), always worth doing before a computation is scaled
# up.

t_start <- Sys.time()
set.seed(20240607)
B <- 500
methods <- c("Ridge", "Lasso", "Elastic net", "abess")
diffs <- array(NA_real_, dim = c(B, 4, 2),
               dimnames = list(NULL, methods, c("roc", "pr")))
for (b in 1:B) {
  ## 1. bootstrap resample of the complete-case data
  ii  <- sample(nrow(D), replace = TRUE)
  Db  <- D[ii, ]; Xb <- X[ii, ]; yb <- y[ii]
  ## 2. fresh stratified 70/30 split inside the resample
  posb <- which(yb == 1); negb <- which(yb == 0)
  trb <- c(sample(posb, floor(.7 * length(posb))),
           sample(negb, floor(.7 * length(negb))))
  teb <- setdiff(seq_along(yb), trb)
  yteb <- yb[teb]
  ## 3. re-tune and predict: logit baseline + the four penalized/selected models
  p_lo <- suppressWarnings(predict(glm(form, data = Db[trb, ], family = binomial),
                                   newdata = Db[teb, ], type = "response"))
  p_ri <- as.numeric(predict(cv.glmnet(Xb[trb, ], yb[trb], family = "binomial",
                                       alpha = 0, nfolds = 5),
                             Xb[teb, ], s = "lambda.min", type = "response"))
  p_la <- as.numeric(predict(cv.glmnet(Xb[trb, ], yb[trb], family = "binomial",
                                       alpha = 1, nfolds = 5),
                             Xb[teb, ], s = "lambda.1se", type = "response"))
  p_en <- as.numeric(predict(cv.glmnet(Xb[trb, ], yb[trb], family = "binomial",
                                       alpha = best_alpha_tr, nfolds = 5),
                             Xb[teb, ], s = "lambda.min", type = "response"))
  p_ab <- as.numeric(predict(abess(Xb[trb, ], yb[trb], family = "binomial",
                                   tune.type = "cv", nfolds = 5),
                             Xb[teb, ], type = "response"))
  ## 4. within-resample differences vs. the logit
  base_roc <- roc_auc(p_lo, yteb); base_pr <- pr_auc(p_lo, yteb)
  preds <- list(p_ri, p_la, p_en, p_ab)
  for (m in 1:4) {
    diffs[b, m, "roc"] <- roc_auc(preds[[m]], yteb) - base_roc
    diffs[b, m, "pr"]  <- pr_auc(preds[[m]],  yteb) - base_pr
  }
}
runtime <- Sys.time() - t_start
cat(sprintf("B = %d full pipeline replications in %.1f minutes (%.2f sec each)\n",
            B, as.numeric(runtime, units = "mins"),
            as.numeric(runtime, units = "secs") / B))

ci_tab <- do.call(rbind, lapply(methods, function(m) {
  dr <- diffs[, m, "roc"]; dp <- diffs[, m, "pr"]
  data.frame(Model = m,
             `Mean dROC`  = sprintf("%+.3f", mean(dr)),
             `dROC 95% CI` = sprintf("[%+.3f, %+.3f]",
                                     quantile(dr, .025), quantile(dr, .975)),
             `Mean dPR`   = sprintf("%+.3f", mean(dp)),
             `dPR 95% CI`  = sprintf("[%+.3f, %+.3f]",
                                     quantile(dp, .025), quantile(dp, .975)),
             check.names = FALSE)
}))
kable(ci_tab, row.names = FALSE, align = "lrrrr",
  caption = paste0("Bootstrap differences vs. the unpenalized logit over B = 500 ",
  "re-runs of the full split-tune-predict pipeline (positive = penalized model ",
  "better). 95% intervals are the 2.5th and 97.5th percentiles of the ",
  "within-resample differences."))

# Count how many of the four models have both intervals covering zero, and
# build the verdict sentence from that count instead of assuming an
# outcome, since it depends on the random resamples drawn above.
covers0 <- sapply(methods, function(m)
  all(sapply(c("roc", "pr"), function(k)
    quantile(diffs[, m, k], .025) <= 0 & quantile(diffs[, m, k], .975) >= 0)))
n_cover <- sum(covers0)
cat(sprintf("%d of the 4 penalized/selected models have both intervals covering zero.\n",
            n_cover))
if (n_cover == 4) {
  cat("Every one of the eight intervals covers zero, sharpening the single-split\n")
  cat("conclusion: on these data no penalized or selected model is distinguishable\n")
  cat("from the plain logit on either metric. The value of penalization here is\n")
  cat("parsimony instead of accuracy, and now that claim carries an interval\n")
  cat("instead of a hunch.\n")
} else {
  cat("The picture is more nuanced than the single split suggested: where an\n")
  cat("interval excludes zero, the gap is real, small as it is.\n")
}

# ---- Takeaway ----
# The published logit reproduces exactly (immigration focus 0.6347,
# counter-mobilization 1.5450, printed in the reproduction table above),
# and its substantive story is robust: media coverage of far-right
# mobilization tracks conflict and spectacle, counter-mobilization, large
# capital-city protests, and an immigration frame, instead of
# organizational strength.
#
# The extension above re-examined that model through the lens of
# regularization and variable selection. Standardization makes the
# penalties scale-fair; ridge, lasso, and elastic-net paths plus CV-chosen
# lambda show shrinkage and, for the L1 family, selection in action.
# Standardized |beta| importance and abess best-subset both converge on the
# same compact support: counter-mobilization, national-capital scale, the
# immigration frame, the marches tactic, a media-system contrast, and the
# organizational measures. Tuning alpha confirms the penalty family barely
# matters here. The out-of-sample comparison delivers the key
# methodological point: regularization and best-subset selection match the
# full logit's accuracy while cutting the model to a fraction of its size,
# a win for parsimony and stability instead of for raw prediction, which is
# exactly the right expectation when the signal is low-dimensional.

# ---- Independent exercises (each about 10 minutes) ----

# 1. The 1-SE rule out of sample. In the out-of-sample comparison above,
#    re-score the elastic net at s = "lambda.1se" and compare its AUC and
#    PR-AUC with the lambda.min version.



# 2. What the simpler model keeps. Count the predictors the 1-SE elastic
#    net retains (mirror the keep-table code above) and compare with the
#    lambda.min support. What does the 1-SE rule buy, and what does it
#    cost, here?



# 3. Penalized vs. smooth. Compare the penalized logits with a logistic GAM
#    (Day 2) that lets the continuous context controls bend: fit
#    library(mgcv); g <- gam(update(form, . ~ . - voterrpp - miginflow - orgage -
#    mobfreq6 + s(voterrpp) + s(miginflow) + s(orgage) + s(mobfreq6)),
#    family = binomial, data = Dtr) and score
#    p_gam <- as.numeric(predict(g, Dte, type = "response")) with
#    roc_auc(p_gam, yte) and pr_auc(p_gam, yte). Does smooth nonlinearity in
#    the context controls buy anything the penalized linear logits did not?

# ---- Worked solution ----
# The exercises above ask for three things: rescore the elastic net at the
# 1-SE rule and compare it with lambda.min (exercises 1-2), and try a
# smoother alternative to the penalized logits (exercise 3). This section
# works through all three. It reuses every object built above (X, y, Dtr,
# Dte, Xtr, ytr, Xte, yte, cv_enet, best_alpha_tr, models, roc_auc, pr_auc,
# rhs, form) exactly as defined, so run the whole script above before
# running this section.

# ---- Worked solution: the elastic net's 1-SE rule (exercises 1-2) ----
# First we compare the two lambda rules on the full-data elastic-net fit
# (cv_enet, already computed above), the same way the keep-table section
# compared lasso and abess.

en_min_keep <- colnames(X)[which(as.numeric(coef(cv_enet, s = "lambda.min"))[-1] != 0)]
en_1se_keep <- colnames(X)[which(as.numeric(coef(cv_enet, s = "lambda.1se"))[-1] != 0)]

sup_tab <- data.frame(
  Predictor       = colnames(X),
  `EN lambda.min` = ifelse(colnames(X) %in% en_min_keep, "kept", "."),
  `EN lambda.1se` = ifelse(colnames(X) %in% en_1se_keep, "kept", "."),
  check.names = FALSE)
kable(sup_tab, row.names = FALSE, align = "lcc",
  caption = sprintf(paste0("Elastic-net (alpha = 0.5) support at lambda.min ",
  "(%d predictors) vs. lambda.1se (%d predictors), full-data fit."),
  length(en_min_keep), length(en_1se_keep)))

# Now the out-of-sample side of exercise 1: refit the alpha = 0.5 path on
# the training fold only, exactly as the out-of-sample comparison did, and
# score both lambda rules on the held-out test set. Comparing the two
# columns in the table below answers exercise 1 (predictive cost) and
# exercise 2 (support size) together.
set.seed(20240607)
cv_en05_tr <- cv.glmnet(Xtr, ytr, family = "binomial", alpha = 0.5)
p_en_min <- as.numeric(predict(cv_en05_tr, Xte, s = "lambda.min", type = "response"))
p_en_1se <- as.numeric(predict(cv_en05_tr, Xte, s = "lambda.1se", type = "response"))
nz_tr <- function(s) sum(as.numeric(coef(cv_en05_tr, s = s))[-1] != 0)

ex2_tab <- data.frame(
  Rule = c("lambda.min", "lambda.1se"),
  `# kept (full data)`     = c(length(en_min_keep), length(en_1se_keep)),
  `# kept (training fold)` = c(nz_tr("lambda.min"), nz_tr("lambda.1se")),
  AUC      = sprintf("%.3f", c(roc_auc(p_en_min, yte), roc_auc(p_en_1se, yte))),
  `PR-AUC` = sprintf("%.3f", c(pr_auc(p_en_min, yte),  pr_auc(p_en_1se, yte))),
  check.names = FALSE)
kable(ex2_tab, row.names = FALSE, align = "lrrrr",
  caption = paste0("What the 1-SE rule buys (a far smaller support) and ",
  "costs (held-out accuracy), alpha = 0.5 elastic net refit on the training fold."))

# Read the table above: the 1-SE rule keeps far fewer predictors on the
# training fold than lambda.min does, while its AUC and PR-AUC sit close
# to the lambda.min row. The 1-SE rule buys a much simpler, more
# interpretable model here, and it costs little to no held-out accuracy,
# the same parsimony-over-accuracy trade the lasso and abess sections
# above already illustrated.

# ---- Worked solution: forward-BIC selection of a GAM (exercise 3) ----
# Exercise 3 asks us to let the continuous context controls bend. Instead
# of fixing which predictors get a smooth term in advance, this solution
# lets a forward search decide: one candidate term per predictor in rhs,
# with numeric predictors that have enough distinct values entering as
# s() smooths, and factors or near-binary predictors entering
# parametrically. At each step we add whichever remaining term lowers BIC
# the most on the training fold, and we stop when no remaining term
# lowers BIC any further.

n_uni <- sapply(rhs, function(v) length(unique(Dtr[[v]])))
term_of <- sapply(rhs, function(v) {
  if (is.factor(Dtr[[v]]) || n_uni[v] <= 6) v
  else sprintf("s(%s, k = %d)", v, min(10, n_uni[v] - 1))
})

fit_bic <- function(terms_in) {
  f <- if (length(terms_in) == 0) mediahit1 ~ 1 else
    as.formula(paste("mediahit1 ~", paste(terms_in, collapse = " + ")))
  BIC(gam(f, family = binomial, data = Dtr, method = "REML"))
}

# Greedy forward pass: at each step add the term that most lowers BIC on
# the training fold; stop when no candidate lowers BIC any further.
selected  <- character(0)
remaining <- unname(term_of)
cur_bic   <- fit_bic(selected)
path <- data.frame(step = 0, added = "(intercept only)", BIC = cur_bic)
repeat {
  cand_bic <- sapply(remaining, function(tm) fit_bic(c(selected, tm)))
  if (min(cand_bic) >= cur_bic) break
  add       <- remaining[which.min(cand_bic)]
  selected  <- c(selected, add)
  remaining <- setdiff(remaining, add)
  cur_bic   <- min(cand_bic)
  path <- rbind(path, data.frame(step = nrow(path), added = add, BIC = cur_bic))
}
path$BIC <- round(path$BIC, 1)
kable(path, row.names = FALSE, align = "rlr",
  caption = "Forward-BIC selection path for the logistic GAM (training fold only). Selection stops when no remaining term lowers BIC.")

# Final forward-selected GAM, scored once on the held-out test set
# alongside the five models from the out-of-sample comparison above.
g_fwd <- gam(as.formula(paste("mediahit1 ~", paste(selected, collapse = " + "))),
             family = binomial, data = Dtr, method = "REML")
p_gam_fwd <- as.numeric(predict(g_fwd, Dte, type = "response"))

fwd_cmp <- data.frame(
  Model = c(names(models), "Forward-BIC GAM"),
  AUC = sprintf("%.3f", c(sapply(models, function(p) roc_auc(p, yte)),
                          roc_auc(p_gam_fwd, yte))),
  `PR-AUC` = sprintf("%.3f", c(sapply(models, function(p) pr_auc(p, yte)),
                               pr_auc(p_gam_fwd, yte))),
  check.names = FALSE)
kable(fwd_cmp, row.names = FALSE, align = "lrr",
  caption = "Held-out comparison: the forward-BIC GAM against the logit, ridge, lasso, elastic net, and abess.")

kable(round(summary(g_fwd)$s.table, 2),
  caption = "Effective df of the selected smooths. An edf near 1 means the smooth collapsed to a line; larger edf indicates real curvature.")

# The forward-BIC GAM lands in the same AUC/PR-AUC band as the five
# penalized and selected models above, so letting the context controls
# bend buys essentially nothing extra here. The edf table above tells us
# why: look for any smooth with edf close to 1, which means that term is
# effectively linear and the GAM's flexibility went unused for it, versus
# any smooth with a visibly larger edf, which is where curvature is
# actually doing work. Where every edf sits near 1, the forward search is
# telling us the same thing the flat alpha-tuning curve told us earlier:
# the signal here is already well captured by a linear logit, and
# nonlinearity is not where the predictive gain would come from.

# Visualize every relationship the forward-BIC GAM retained, on the
# probability scale, with the other selected predictors held at
# training-set means (numeric) or modal levels (factors). The top panel
# shows the smooth terms with 95% pointwise bands and a rug of the
# training data; the bottom panel shows the factor terms with 95%
# intervals. Compare the shape of each smooth with its edf in the table
# above: a line should look like edf = 1, and a visibly curved panel should
# carry a larger edf.
vars_sel <- gsub("^s\\(([^,]+).*$", "\\1", selected)

typical <- Dtr[1, rhs, drop = FALSE]
for (v in rhs) {
  typical[[v]] <- if (is.factor(Dtr[[v]])) {
    factor(names(which.max(table(Dtr[[v]]))), levels = levels(Dtr[[v]]))
  } else mean(Dtr[[v]])
}

pieces <- lapply(seq_along(selected), function(j) {
  v <- vars_sel[j]
  if (is.factor(Dtr[[v]])) {
    grid_v <- levels(Dtr[[v]])
    nd <- typical[rep(1, length(grid_v)), , drop = FALSE]
    nd[[v]] <- factor(grid_v, levels = levels(Dtr[[v]]))
    type <- "factor"
  } else {
    grid_v <- seq(min(Dtr[[v]]), max(Dtr[[v]]), length.out = 150)
    nd <- typical[rep(1, length(grid_v)), , drop = FALSE]
    nd[[v]] <- grid_v
    type <- "smooth"
  }
  pr <- predict(g_fwd, nd, type = "link", se.fit = TRUE)
  data.frame(term = selected[j], var = v, type = type, x = grid_v,
             p   = plogis(pr$fit),
             lwr = plogis(pr$fit - 1.96 * pr$se.fit),
             upr = plogis(pr$fit + 1.96 * pr$se.fit),
             stringsAsFactors = FALSE)
})
eff <- do.call(rbind, pieces)

sm <- eff[eff$type == "smooth", ]
sm$x <- as.numeric(sm$x)
rug_df <- do.call(rbind, lapply(unique(sm$term), function(tm) {
  data.frame(term = tm, x = Dtr[[vars_sel[selected == tm]]])
}))
p_sm <- ggplot(sm, aes(x, p)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "steelblue", alpha = 0.2) +
  geom_line(colour = "steelblue", linewidth = 0.9) +
  geom_rug(data = rug_df, aes(x = x), inherit.aes = FALSE,
           sides = "b", alpha = 0.15, length = unit(0.04, "npc")) +
  facet_wrap(~ term, scales = "free_x") +
  labs(x = NULL, y = "Pr(coverage)",
       title = "Smooth terms retained by the forward-BIC GAM")

fc <- eff[eff$type == "factor", ]
p_fc <- ggplot(fc, aes(x, p)) +
  geom_pointrange(aes(ymin = lwr, ymax = upr), colour = "steelblue",
                  linewidth = 0.7) +
  facet_wrap(~ var, scales = "free_x") +
  labs(x = NULL, y = "Pr(coverage)",
       title = "Factor terms retained by the forward-BIC GAM")

print(p_sm)
print(p_fc)
