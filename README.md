# Machine Learning: Statistical Horizons (3-day, January 2027)

Participant materials for Bruce Desmarais's **Machine Learning** seminar with
[Statistical Horizons](https://statisticalhorizons.com/seminars/machine-learning/), offered live on
Zoom Wednesday, January 6 through Friday, January 8, 2027, 10:00am to 12:30pm and 1:30pm to
3:30pm ET.

**Participants: start at the course page, https://brucedesmarais.com/ml-statistical-horizons/.**
It has the setup steps and a single download with everything for the seminar. You do not need a
GitHub account or any familiarity with this repository.

## Layout

This repository follows the seminar outline on the Statistical Horizons page, one folder per day
under `slides/` and `tutorials/`:

- **Day 1. Introduction to machine learning and predictive modeling:** predictive vs. explanatory
  modeling, evaluating predictive performance with held-out data and cross-validation.
- **Day 2. Regression recap, then variable selection and regularization:** a logistic regression
  recap and flexible regression terms (splines and GAMs) in the first half, best subsets and
  regularization (ridge, lasso, elastic net) in the second half.
- **Day 3. Machine learning methods for prediction and their interpretation:** k-nearest neighbors,
  support vector machines, trees and random forests, XGBoost, and interpretation.

Each day's slide deck is a single PDF in `slides/`. Each day's hands-on tutorials are plain R
scripts (`.R`) under `tutorials/<day>/<tutorial>/`, with the explanations kept as comments so a
script runs line by line in RStudio with no knitting step. Install the packages first by running
`tutorials/packages_needed.R`; it installs anything missing and loads every package the tutorials
use.

```
slides/
  day1_intro_and_evaluation.pdf
  day2_regression_and_regularization.pdf
  day3_learners_and_interpretation.pdf
tutorials/
  packages_needed.R
  day1_intro_and_evaluation/
    gerber_green_larimer_turnout/
    desposato_wang_wu_trust/
  day2_regression_and_regularization/
    kim_fdi_networks/
    elaissaoui_student_grades/
    turnout_state/
    castelli_froio_farright_media/
  day3_learners_and_interpretation/
    gibler_braithwaite/
    lyon_malik_policing/
    turcotte_covid_severity/
```

## Data

Each tutorial's data lives in a `data/` folder next to its script. The scripts read their data by
raw-GitHub URL from this repository, so they run from any folder (including Posit Cloud) as long
as you are online. Each data-read line has a commented-out local alternative directly below it,
for running a script offline from the downloaded zip.

## The downloadable zip

`ml-statistical-horizons-3day-materials.zip`, at the top of this repository, holds everything a
participant needs: the three slide PDFs and every tutorial script with its data. Run
`tools/make_zip.sh` to rebuild it after any change to `slides/` or `tutorials/`.
