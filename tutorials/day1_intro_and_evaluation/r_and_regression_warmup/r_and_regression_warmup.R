# R and regression warm-up (about 20 minutes)
# CORE. Run before gerber_green_larimer_turnout.R on the morning of Day 1.
# Intro to Machine Learning, Bruce A. Desmarais
# Day 1: model evaluation
#
# Goal: a quick tour of base R plus a linear- and logistic-regression
# review, so the rest of the week can build on both without re-teaching
# them. Uses only the built-in mtcars data, so it runs with no download.

library(ggplot2)

# ---- R basics ----
# Vectors, indexing, and a data frame. mtcars ships with base R.
weights <- mtcars$wt
mean(weights)
weights[weights > 4]                 # logical indexing
head(mtcars[, c("mpg", "wt", "hp", "am")])

# A function: miles per gallon to liters per 100 km.
mpg_to_l100km <- function(mpg) 235.21 / mpg
mpg_to_l100km(mtcars$mpg[1:5])

# ---- Linear regression review ----
# Fuel economy (mpg) as a linear function of weight and horsepower.
fit_lm <- lm(mpg ~ wt + hp, data = mtcars)
summary(fit_lm)

# Each coefficient is the change in predicted mpg for a one-unit change in
# that predictor, holding the other fixed. R-squared is the share of mpg
# variance the two predictors explain together.
cat(sprintf("R-squared: %.3f\n", summary(fit_lm)$r.squared))

ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(x = "Weight (1000 lbs)", y = "Miles per gallon",
       title = "Fuel economy vs. weight")

# ---- Logistic regression review ----
# Transmission type (am: 0 = automatic, 1 = manual) as a function of
# weight. A linear model would predict probabilities outside [0, 1]; the
# logit link keeps predictions in range.
fit_glm <- glm(am ~ wt, data = mtcars, family = binomial)
summary(fit_glm)

# The coefficient is on the log-odds scale. Exponentiating gives an odds
# ratio: each extra 1000 lbs multiplies the odds of a manual transmission
# by exp(coef(fit_glm)["wt"]).
cat(sprintf("Odds ratio for weight: %.3f\n", exp(coef(fit_glm)["wt"])))

pred_prob <- predict(fit_glm, type = "response")
ggplot(mtcars, aes(wt, am)) +
  geom_point() +
  geom_line(aes(y = pred_prob), color = "steelblue", linewidth = 1) +
  labs(x = "Weight (1000 lbs)", y = "P(manual transmission)",
       title = "Logistic fit: transmission vs. weight")

# Both models above are explanatory: every row trains and is read by the
# same fit. Day 1's main tutorial asks whether that same fit also predicts
# new cases well, which takes a held-out test set.
