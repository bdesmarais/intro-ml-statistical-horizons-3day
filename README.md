# Machine Learning: Statistical Horizons (3-day, January 2027)

Participant materials for Bruce Desmarais's **Machine Learning** seminar with
[Statistical Horizons](https://statisticalhorizons.com/seminars/machine-learning/), offered live on
Zoom Wednesday, January 6 through Friday, January 8, 2027, 10:00am to 12:30pm and 1:30pm to
3:30pm ET.

**Participants: start at the course page, https://brucedesmarais.com/ml-statistical-horizons/.**
It has the setup steps and a single download with everything for the seminar. You do not need a
GitHub account or any familiarity with this repository.

## Plan for the 3-day version

This repository started from the July 2026 4-day materials
([intro-ml-statistical-horizons-4day](https://github.com/bdesmarais/intro-ml-statistical-horizons-4day)).
It is being reorganized to follow the seminar outline on the Statistical Horizons page:

- **Day 1. Introduction to machine learning and predictive modeling:** predictive vs. explanatory
  modeling, evaluating predictive performance with held-out data and cross-validation.
- **Day 2. Regression recap, then variable selection and regularization:** linear and logistic
  regression, flexible regression terms, best subsets, ridge and lasso.
- **Day 3. Machine learning methods for prediction and their interpretation:** k-nearest neighbors,
  support vector machines, trees and random forests, XGBoost, interpretation.

The hands-on tutorials become plain R scripts (`.R`) with the explanations kept as comments, so
they run line by line in RStudio with no knitting step. Install the packages first with
`tutorials/packages_needed.R`.

## Data

Each tutorial's data lives in a `data/` folder next to its script. The scripts read their data by
raw-GitHub URL from this repository, so they run from any folder (including Posit Cloud) as long
as you are online.
