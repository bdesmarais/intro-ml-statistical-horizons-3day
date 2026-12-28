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

- **Day 1. Introduction to machine learning and predictive modeling:** a short R and regression
  warm-up, then predictive vs. explanatory modeling and evaluating predictive performance with
  held-out data and cross-validation.
- **Day 2. Regularization, then flexible regression terms:** best subsets and regularization
  (ridge, lasso, elastic net) in the first half, splines and GAMs in the second half.
- **Day 3. Machine learning methods for prediction and their interpretation:** k-nearest neighbors,
  support vector machines, trees and random forests, XGBoost, and interpretation.

Each day's slide deck is a single PDF in `slides/`. Each day's hands-on tutorials are plain R
scripts (`.R`) under `tutorials/<day>/<tutorial>/`, with the explanations kept as comments so a
script runs line by line in RStudio with no knitting step. Open
`intro-ml-statistical-horizons-3day.Rproj` in RStudio so every script's working directory is the
repository root, or at least `cd` there before running one. Install the packages first by running
`tutorials/packages_needed.R`; it installs anything missing, loads every package the tutorials
use, and checks the R version (4.4 or newer; mgcv's GAM smooths need it).

```
slides/
  day1_intro_and_evaluation.pdf
  day2_regression_and_regularization.pdf
  day3_learners_and_interpretation.pdf
tutorials/
  packages_needed.R
  day1_intro_and_evaluation/
    r_and_regression_warmup/
    gerber_green_larimer_turnout/
    desposato_wang_wu_trust/
  day2_regression_and_regularization/
    castelli_froio_farright_media/
    kim_fdi_networks/
    turnout_state/            # extra
    elaissaoui_student_grades/  # extra
  day3_learners_and_interpretation/
    gibler_braithwaite/
    lyon_malik_policing/
    turcotte_covid_severity/  # extra
```

Each day has one core script per half day. A script's header says `CORE` or `EXTRA (optional)`;
the extras are not needed to follow the slides and are there for participants who want more
practice with the same method on a different application.

## Data

Each tutorial's data lives in a `data/` folder next to its script. The scripts read their data by
raw-GitHub URL from this repository, so they run from any folder (including Posit Cloud) as long
as you are online. Each data-read line has a commented-out local alternative directly below it,
for running a script offline from the downloaded zip.

## Posit Assistant in RStudio (optional)

Posit Assistant is an AI coding assistant available as a downloadable extension for RStudio.
Using it is optional and separate from the tutorials themselves. It needs RStudio Desktop or
Server 2026.04.0 or later. To turn it on, click the "Posit Assistant" button on the RStudio
toolbar, then click "Install Posit Assistant." Before chatting, configure a model provider from
the gear menu in the Posit Assistant pane: sign in to Posit AI Pass for shared access to a set of
models through one account, or choose "Other providers" to connect directly to a provider such as
Anthropic, OpenAI, Google Gemini, or Amazon Bedrock with that provider's own API key. Change the
provider or model later from the same gear menu. Full setup and configuration details are in
Posit's documentation: https://docs.posit.co/ide/user/ide/guide/tools/posit-ai.html.

## The downloadable zip

`ml-statistical-horizons-3day-materials.zip` holds everything a participant needs: the three slide
PDFs and every tutorial script with its data. It is too large to push to the repository reliably,
so it is hosted as a release asset instead:
https://github.com/bdesmarais/intro-ml-statistical-horizons-3day/releases/download/materials-jan2027/ml-statistical-horizons-3day-materials.zip.
Run `tools/make_zip.sh` to rebuild it after any change to `slides/` or `tutorials/`, then upload
the new file with `gh release upload materials-jan2027 ml-statistical-horizons-3day-materials.zip
--clobber` so the release and the course page match `main`.
