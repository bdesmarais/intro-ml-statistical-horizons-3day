# Fix the review findings, find applications where ML changes the answer and simplify the scripts

Requested by: Bruce Desmarais, 2026-12-22

## Task

Revise the slides and scripts for the January 6 to 8 Statistical Horizons course, fixing every issue in `agent-work/2026-12-21-review-findings.txt`. For each method where our current example falls flat, replace it with a published study in which ML clearly changes the result. Make the code shorter and more approachable, and follow Google's R style guide.

## Context

- **Review findings.** `agent-work/2026-12-21-review-findings.txt` lists the issues with file, line and slide references. Fix all of the ranked items (1 to 10) and the minor ones. The most important are:
  - pacing, especially Day 2
  - comments that contradict the printed output
  - leakage in tuning, the bootstrap and permutation importance
  - the partial dependence plots that predict at medians
  - the Gibler xgboost 3.x bug
  - the slide errors
  - the missing R warm-up and linear regression review
  - setup and versioning
- **Examples that fall flat.** Several methods are taught on an application where ML finds nothing nonlinear or doesn't improve fit. That undercuts the point of the course. For every method we teach (regularization, GAMs and splines, kNN, SVM, trees and random forests, boosting, and interpretation with PDP and SHAP), check whether the current example shows ML clearly changing something: fit, the shape of a relationship, which predictors matter, or the substantive conclusion. Where none does, find one.
  - Each new application has to start with an exact replication of the published regression, matching the published coefficients and standard errors. Then extend it with the ML method.
  - Start with the 100 verified OLS replications in `bdesmarais/ols-replication-archive`, using the CVPT results in `bdesmarais/cvpt-dml` to find the ones with real nonlinearity.
  - For methods we teach on binary or count outcomes (logit, classification), go beyond the OLS archive to published logit or count models with public replication data, such as Dataverse archives. Social science applications are preferred.
  - Keep a working example where it already shows a clear ML gain.
- **Code style.**
  - Follow the Google R style guide (https://google.github.io/styleguide/Rguide.html), along with the tidyverse guide it builds on.
  - Make each script shorter. Cut the opening EDA blocks, the `knitr::kable` leftovers and the "chunk by chunk" headers.
  - Keep comments to short lines that say what the next step does and why. Avoid paragraph-long narrative.
  - One core script per half day, plus optional extras clearly labeled as such.
  - Comments that interpret results must be written against the actual output after a run, with no seed-dependent numbers hard-coded.
- **Slides.**
  - The deck sources are on the `three-day-jan-2027` branch of `bdesmarais/intro-ml-courses`. Edit them there, rebuild the PDFs into this repo and keep the slides consistent with the scripts.
  - Update any slide that shows a replaced application.
  - Date each title slide.
- **Release.** After the merge, rebuild the download-all zip with `tools/make_zip.sh` and upload it with `gh release upload --clobber` so the participant page matches main.

## Definition of done

- Every item in the review findings is fixed or has a note in the PR saying why not.
- A table in the PR lists each method, its application, whether the application is new, the replication check (published vs reproduced estimates) and what ML changes, with numbers.
- Every script runs from a fresh R session with `packages_needed.R` in reasonable class time, with timings reported. Nothing takes more than 2 minutes without a precomputed fallback.
- The scripts follow the Google R style guide. Report total script length before and after.
- The rebuilt PDFs and the release zip match main.
- The lab checks pass.
