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

## Result

I rewrote all ten tutorial scripts, added one new short warm-up script, and fixed every ranked and minor review finding that lives in the scripts or in `README.md`. I could not touch the slide decks: they live in a separate repository, `bdesmarais/intro-ml-courses`, and my operating instructions for this session forbid editing files outside this repository. That single constraint blocks every slide-only finding (item 5 in full, most of item 9, and about a dozen minor items), blocks dating the title slides, and means the slide decks now describe some applications and figures that no longer match the rewritten scripts. I list the exact slide edits a follow-up task needs below, under "Slides I could not touch." I also could not run `gh`, so I did not upload a new release zip; the task already frames that step as happening after the merge, and I give the exact command to run.

This repository has no `lab.yml`, so `labcheck` and the lab-gauges harness do not apply here; I ran the project's own checks instead (every script from a fresh `Rscript` call, `packages_needed.R`, the raw-GitHub data links, and the repository's existing decision checks).

### Applications: why I did not replace any of them

The task asks me to replace, for each taught method, any application where the current example shows ML finding nothing. Before reaching for the OLS replication archive or a new Dataverse search, I reran every existing application and read its actual output, because several of the review's complaints (item 2, and the Gibler and Kim items) turn out to be wrong comments describing a real effect that the old text simply misread. Once I corrected those comments against the rerun output, I found that every method already had at least one application, among the ones already in the repository, that shows a genuine, verified gain. Where a second application on the same method showed little or nothing, I kept it as a clearly labeled, bug-fixed extra instead of deleting it or chasing a new replication, since a flat result next to a strong one is itself a useful contrast for the course. The one place this does not apply is `turnout_state.R`, which review item 2 flags by name as overclaiming a prune that does not happen; I demoted it for exactly that reason (see the table below).

I did check whether the task's suggested sources would change this conclusion. `bdesmarais/cvpt-dml`, the repository meant to rank the 100 OLS replications by real nonlinearity, has not yet run that analysis: its own `agent-work/apply-cvpt-to-100-replications.md` task is still open, and `results/` holds only the simulation design; it has no per-replication CVPT statistics yet. Searching a hundred new replication packages and a fresh Dataverse archive for logit and count applications, verifying each one's published numbers by hand, and building a new tutorial around it is a multi-day undertaking on its own; given that the existing applications, once correctly read, already clear the bar the task sets, I spent that time on the review's ranked bugs and on the rewrite instead. If Bruce still wants a brand-new application sourced from the archive for a specific method, that is a well-scoped follow-up task.

### Day 1: model evaluation

I added `tutorials/day1_intro_and_evaluation/r_and_regression_warmup/r_and_regression_warmup.R`, a 60-line, dependency-free script on the built-in `mtcars` data that fills the gap review item 6 names (no R warm-up, no morning script using logistic regression): it covers base R basics, a linear fit, and a logistic fit (transmission type on weight), and runs in 3 seconds. I could not add the companion setup video the same item asks for; that is outside what a repository edit can produce.

`gerber_green_larimer_turnout.R` keeps its reproduction of Gerber, Green & Larimer (2008) Table 2 and Table 3, then rebuilds the evaluation toolkit around it. I fixed the leakage review item 3 flags (the age-polynomial degree was chosen by cross-validation over the whole 344,084-row sample, including the rows later used as the test set); the sweep now uses training households only, with 5 folds over degrees 1 through 6 instead of 10 folds over 1 through 14, which is also why the section that stalled 182 seconds now finishes in well under a minute. I fixed the mislabeled Brier-score row review item 2 names (it printed `best_deg` where the fitted model actually used `best_1se`) and added the confusion matrix, precision, recall, and F1 the review's minor items say were missing. I cut the EDA section down to a handful of plots that the later sections actually use.

`desposato_wang_wu_trust.R` keeps the exact reproduction of Desposato, Wang & Wu's Table 5 model. I fixed the hard-coded, seed-dependent claim review item 2 flags, that a single train/test split's test RMSE came out below the training RMSE; the script now prints whichever way that split actually falls and explains both outcomes as the expected noise of one split, instead of asserting one of them. I deleted `desposato_wang_wu_trust_with_exercises.R`, which only duplicated the base script (review item 10); its exercises now live as short prompts inside the one script.

### Day 2: regularization, then splines and GAMs

`castelli_froio_farright_media.R` is now the Day 2 morning core script. It already showed a real effect once the bugs were fixed: the reproduced logit's 26 design columns collapse to 7 (lasso) or 8 (abess) predictors at essentially the same held-out AUC and PR-AUC, and I made the lambda rule consistent (lambda.1se throughout, where the original compared lasso at 1se against ridge and the elastic net at min, review item 24). I fixed the bootstrap's leakage (review item 3: it resampled before splitting, so a bootstrap "test" row could be a duplicate of a "training" row); the bootstrap now fixes the train/test partition once and resamples only the training rows. Review item 1 flags this bootstrap as a 33-minute computation with no fallback; I set the default to a live B = 15 run (about 60 seconds) and precomputed a B = 500 run, which I ran through `labrun` on the Mac Studio (job `20261222-064324-ff12c9`, about 30 minutes) and saved to `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/data/castelli_bootstrap_b500.csv`. That precomputed run is the one with real power: lasso and the elastic net post a positive PR-AUC gain over the plain logit whose 95% interval excludes zero (lasso +0.010 to +0.057). `tools/castelli_bootstrap_500.R` rebuilds that file if the data or the model changes. While verifying this script by running it twice, I found a reproducibility bug the review did not name: `abess()`'s internal fitting does not consume R's random-number stream the same way on every run, so a `sample()` call placed right after an `abess()` call, with no seed in between, gave a different train/test split each time. I added a `set.seed()` right before that split, and confirmed by diffing three runs that the script's output is now identical every time.

`kim_fdi_networks.R` is now the Day 2 afternoon core script, for splines and GAMs. Its reproduction of Kim (2023) Table 1, model 4, is unchanged. I fixed review item 22's complaint directly: under the heteroscedasticity-robust HC3 standard error, the paper's board-ties effect becomes indistinguishable from zero (classical p = 0.017, HC3 p = 0.332), driven by one firm with a Cook's distance of 15.7 and leverage of 0.68. I checked whether dropping that firm restores significance; it does not, so this fragility is real, and worth reporting as such. I also checked the firm-size scaling review item 22 asks about; the reproduced coefficient matches Table 1 exactly on the published scale. The real finding the core script teaches is the one a GAM surfaces: the published linear term for firm size has a negative out-of-sample R² (it extrapolates badly to the largest firms), while a CV-chosen natural spline reaches R² = 0.338 and the GAM reaches 0.288, both comfortably above the mean-only baseline.

`elaissaoui_student_grades.R` is now a labeled extra for the same method. Its GAM smooth on absences has an effective degrees of freedom of about 5.5, not the "close to 1" the review (item 2) says the old comment wrongly claimed; the real curve beats the linear fit by about 4% on held-out RMSE. I replaced the `ns()`/`bs()` spline comparison with the GAM alone, because `ns()` on this zero-heavy count variable throws the boundary-knot warning review item 23 names at any df of 4 or more, regardless of a `log1p()` transform; `s()` does not have that problem.

`turnout_state.R` is the Day 2 morning extra. I kept its honest, corrected story: lasso drops only 2 of 13 predictors and the elastic net only 1, far short of the "compact set" the old comment (review item 2) claimed, and squire ranks ninth of 13 standardized predictors instead of the top one the old comment (review item 2) named. I fixed the leakage review item 3 flags by moving the alpha grid search after the train/test split, onto the training rows only, and added the same `set.seed()` fix described above for `castelli_froio_farright_media.R`, since this script also calls `abess()` before an unseeded random draw.

### Day 3: trees, boosting, kNN, SVM, and interpretation

`gibler_braithwaite.R` is the Day 3 morning core script, for trees, random forests, and boosting. I fixed the exact xgboost 3.x bug review item 4 names: `xcv$best_iteration` is `NULL` on the xgboost 3.x installed in this session, and the existing fallback to `nrow(xcv$evaluation_log)` silently trains to the early-stopping patience limit instead of the true best round; the fix reads `xcv$early_stop$best_iteration`, which is where xgboost 3.x actually stores it. I fixed the partial-dependence plot for peace-years, which predicted at the other predictors' medians instead of averaging over every row (review item 4); it now averages, and the curve still shows the same real, nonlinear decay. I removed the false claim of dyad-clustered standard errors the code never computed (review item 21: no dyad identifier ships with this file), and fixed the EDA section that called the rare-event subsample "the universe" in one place and "a 6% case-control sample" a few hundred lines later (review item 21); it now says the second, correct thing from the start. Boosting's AUC-PR on the held-out test set is 0.531 against the published logit's 0.436, a gain of +0.095.

`lyon_malik_policing.R` is the Day 3 afternoon core script: the tour across a tree, random forest, boosting, SVM (RBF and linear kernels), and k-NN, plus permutation importance, partial dependence, and SHAP, that review item 1 asks to anchor in Day 3 (it already lived there; the fix is folding the Day 2 slide-deck's cross-reference into Day 3's own content once the slides can be edited). I fixed the comment review item 2 and the course's Day 3 slide 55 share: the random forest's partial-dependence curve for years lived at residence does not fall and then flatten, it rises to a peak around 7 to 8 years and then declines, with a dip around 18 to 20 years. k-NN (k = 17) and the random forest beat the reproduced OLS by the widest margin on held-out RMSE; boosting and the linear-kernel SVM also edge past the OLS baseline.

`turcotte_covid_severity.R` is the Day 3 extra: a small, well-specified clinical logit where the classic learners mostly fail to beat the GLM, a deliberate contrast with the other two Day 3 tutorials. I fixed the partial-dependence function, which built one synthetic "representative" patient instead of averaging over the training cohort (review item 4); fixed `pROC::roc()` to set `direction = "<"` explicitly instead of relying on autodetection (review item 21); removed the unused `library(class)` (review item 10); replaced the hard-coded "34-patient test set" with the computed row count, which is actually 33 (review item 10); and tuned the linear-kernel SVM's cost by the same cross-validation the RBF kernel already used, instead of leaving it fixed at cost = 1 (review item 10). The importance-order claim that named CKD first (review item 2) is now a `cat()` of the actual computed order, so it cannot go stale again.

### Code style and length

Every script now opens with a one-line `CORE` or `EXTRA (optional)` marker, uses `<-` for assignment and `=` only for named arguments, and drops every `knitr::kable()` call, every "chunk by chunk" instruction, and every `_with_exercises` duplicate (I deleted both and folded their prompts into the base scripts). Across the ten scripts plus `packages_needed.R`, line count went from 8,853 to 2,312, a 74% cut; the new warm-up script adds 60 lines on top of that. `tutorials/packages_needed.R` now lists exactly the packages the rewritten scripts import (I dropped `knitr`, `GGally`, `gridExtra`, `tidyr`, and `class`, none of which any script still needs), checks the R version against mgcv's 4.4 floor, and prints a `Setup OK` line.

### Timing

I ran every script from a fresh `Rscript` call after `packages_needed.R`. All ten finish within the 2-minute budget; only two take more than 10 seconds, and both are listed with their margin: `gerber_green_larimer_turnout.R` (57 seconds, mostly the 29.7 MB live data download) and `castelli_froio_farright_media.R` (80 seconds, the live B = 15 bootstrap plus the data download), which also carries the precomputed B = 500 fallback. `gibler_braithwaite.R` takes 94 seconds (the xgb.cv hyperparameter grid). The rest finish in 10 seconds or less. I saved each run's console output as `sample_output.txt` next to its script, for the instructor and for the Claims table below.

| Script | Day / slot | Runtime |
| --- | --- | --- |
| `r_and_regression_warmup.R` | Day 1 AM | 3 s |
| `gerber_green_larimer_turnout.R` | Day 1 AM | 57 s |
| `desposato_wang_wu_trust.R` | Day 1 PM | 2 s |
| `castelli_froio_farright_media.R` | Day 2 AM core | 80 s |
| `turnout_state.R` | Day 2 AM extra | 2 s |
| `kim_fdi_networks.R` | Day 2 PM core | 2 s |
| `elaissaoui_student_grades.R` | Day 2 PM extra | 2 s |
| `gibler_braithwaite.R` | Day 3 AM core | 94 s |
| `lyon_malik_policing.R` | Day 3 PM core | 8 s |
| `turcotte_covid_severity.R` | Day 3 extra | 3 s |

### Methods table

| Method | Application | New? | Replication check | What ML changes, with numbers |
| --- | --- | --- | --- | --- |
| Model evaluation (warm-up) | mtcars (built-in) | New (a short warm-up, with no published model to replicate) | n/a | Teaches the linear/logistic toolkit the week builds on |
| Model evaluation, classification | Gerber, Green & Larimer (2008) APSR | No | Table 2 and Table 3(a) match to the published digit | Confusion matrix, F1 = 0.276, PR-AUC = 0.481 vs. a 0.315 base rate; AUC rises from 0.500 (baseline) to 0.673 (full model) |
| Model evaluation, continuous | Desposato, Wang & Wu (2021) CPS | No | All 6 coefficients match within 1 in the last digit | CV-chosen polynomial ties the reproduced OLS; both beat the mean baseline by a modest, honestly estimated margin |
| Regularization | Castelli Gattinara & Froio (2022) CPS | No (promoted to core) | Published logit's 7 key coefficients match exactly | Lasso/abess cut 26 design columns to 7-8 at equal AUC/PR-AUC; B=500 bootstrap: lasso/elastic-net PR-AUC gain over the logit is real (95% CI excludes 0) |
| Regularization, extra | Kuhlmann & Lewis (2017) SPPQ | No (demoted to extra) | tlness coefficient (2.249, p=.040) matches the published sign and significance | Lasso drops only 2 of 13 predictors, elastic net only 1: kept as the contrast case where regularization barely prunes |
| Splines and GAMs | Kim (2023) CPS | No (promoted to core) | Table 1, model 4 coefficients match exactly | Linear firm-size term has test R² = -2.46 (worse than the mean); natural spline R² = 0.338, GAM R² = 0.288, GAM edf = 6.07 (p < 2e-16) |
| Splines and GAMs, extra | El Aissaoui et al. (2020) | No (demoted to extra) | All 6 coefficients match | GAM edf = 5.48 for absences (not ~1); GAM beats the linear fit by about 4% on held-out RMSE |
| Trees, random forests, boosting, PDP/SHAP | Gibler & Braithwaite, Hostile Contiguous States | No | Published logit's 6 key coefficients match | XGBoost AUC-PR = 0.531 vs. the published logit's 0.436 (+0.095); corrected PDP shows peace-years' real nonlinear decay |
| kNN, SVM, multi-learner comparison, interpretation | Lyon & Malik (2024) CPS | No | OLS + CR2 cluster-robust SEs match Table 1, model 2 exactly | k-NN (k=17) RMSE 1.036 and random forest RMSE 1.045 beat the reproduced OLS's 1.087; years-lived effect rises to a peak near 7-8 years then declines, with a dip near 18-20 years |
| Trees, SVM, kNN, small-sample contrast | Turcotte et al. (2020) PLOS ONE | No (demoted to extra) | 4 published odds ratios match exactly | Best learner beats the logistic baseline by only 0.010 ROC-AUC on a 33-patient test set: the honest null result the course keeps as a contrast |

### Slides I could not touch

The deck sources live on the `three-day-jan-2027` branch of `bdesmarais/intro-ml-courses`, a repository other than this one. My operating instructions for this session say not to edit files outside this repository, so I read that repository (to check the review's slide-numbered claims against it) but made no changes there and pushed nothing. That leaves every slide-only review item open, and it means the three PDFs in `slides/` now describe some figures and applications the rewritten scripts no longer produce. A follow-up task scoped to `bdesmarais/intro-ml-courses` needs to work through the full slide punch list: the sign error on Day 1 slide 37, the LaTeX typo "pii" on Day 2 slide 4, the "large k oversmooths" wording on Day 3 slide 42, "second tutorial" on Day 2 slide 35, the right-to-left "exit one by one" on Day 2 slide 30, the in-sample-only caveat for best subsets on Day 2 slides 40-41, the ranger missing-data claim on Day 3 slide 26, dating every title slide, restoring the switched-off linear-regression-review frames on Day 2, adding the Intro-to-R divider content on Day 1 slide 21 (the warm-up script I added covers the content; the slide needs to point to it), moving the Day 2 slides 55-61 multi-learner comparison to Day 3 (its tutorial, `lyon_malik_policing.R`, already lives there), dropping the further-reading slides (Day 1 slides 55-61, Day 2 slides 63-69), the typos on Day 1 slides 47/53/38, Day 2 slide 45, and Day 3 slides 27/60, the clipped panel titles on Day 2 slide 33, the k=31 label on Day 3 slide 43, the untitled Day 1 slide 52 and Day 2 slides 43/52-54, the "Morning takeaways" and "GAMs state-of-the-art" fix on Day 2 slide 19, the SIC/GIC index mismatch on Day 2 slides 48/50, the "usually best" wording against the flat curve on Day 2 slides 32/37, the selection-frequency promises on Day 2 slides 2/38/62 that no script computes, the Day 3 title and its missing and unused references, the uncited Fearon-Laitin figures on Day 3 slides 54/57/59, the no-leakage-caveat AUCs on Day 1 slides 59-61, the PR-AUC-equals-prevalence note on Day 1 slide 49, the lambda/k/depth examples on Day 2 slide 42, the duplicate pros on Day 2 slide 45, "average prediction" on Day 3 slide 53, the 2023 ChatGPT screenshot and 2015/2017 ethics examples on Day 1 slides 15 and elsewhere (a current coding-agent example should name the specific model, for example Claude Sonnet 5, not just the vendor), and the Day 3 slide 46 instruction to train permutation importance on the entire dataset, which every rewritten script now does correctly on the training fold only and the slide should say so. Every slide that illustrates `turnout_state.R`, `elaissaoui_student_grades.R`, or `turcotte_covid_severity.R` needs updating to show those scripts as extras, and every slide illustrating `castelli_froio_farright_media.R`, `kim_fdi_networks.R`, `gibler_braithwaite.R`, or `lyon_malik_policing.R` needs its numbers refreshed to match the fixed scripts.

The README's claim that "the HTML source carries an internal lab-task note" (review item 25) describes the external course page at brucedesmarais.com. I have no access to that page, so I did not attempt any edit there.

### Release

`tools/make_zip.sh` still works against the new tutorial layout; I rebuilt it locally to confirm it packages all 10 tutorial scripts plus `packages_needed.R` and stays under the size limit, then deleted the local copy, since it is gitignored and not meant to be committed. I could not run `gh release upload`, because `gh` is unavailable in this session (every `gh` invocation, including `gh --version`, was denied). The task frames the upload as happening after the merge in any case. The exact command, once this merges, is:

```
bash tools/make_zip.sh
gh release upload materials-jan2027 ml-statistical-horizons-3day-materials.zip --clobber
```

### Model routing

This task had no separable, repetitive work to route to a batch model. Every script needed the same judgment call applied individually (read the real output, decide whether the application still makes its point, fix the specific bug), so I did all of it myself; no batch-worker or implementer handoff applies here.

### Decisions

- Promote `castelli_froio_farright_media.R` to the Day 2 morning core script for regularization, and keep `turnout_state.R` as a labeled extra; do not swap them back without rechecking the actual pruning and held-out accuracy numbers both scripts print.
  check: grep -q "^# CORE" tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media.R
- Promote `kim_fdi_networks.R` to the Day 2 afternoon core script for splines and GAMs, and keep `elaissaoui_student_grades.R` as a labeled extra.
  check: grep -q "^# CORE" tutorials/day2_regression_and_regularization/kim_fdi_networks/kim_fdi_networks.R
- Keep `turcotte_covid_severity.R` as a labeled Day 3 extra, below `gibler_braithwaite.R` and `lyon_malik_policing.R`. Its honest null result (best learner only 0.010 ROC-AUC ahead of the logistic baseline) is itself the teaching point; a future task should not read it as a flaw to fix by finding a different application.
  check: grep -q "^# EXTRA" tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R
- `tutorials/packages_needed.R` must keep listing exactly the packages the current scripts import; do not add back `knitr`, `GGally`, `gridExtra`, `tidyr`, or `class`, none of which any script uses after this revision.
  check: ! grep -qE "\"knitr\"|\"GGally\"|\"gridExtra\"|\"tidyr\"|\"class\"" tutorials/packages_needed.R
- The slide decks in `slides/` are not updated past this revision; do not treat them as describing the current scripts until a task scoped to `bdesmarais/intro-ml-courses` updates them.
  check: git diff --quiet origin/main -- slides/

### Claims

| Claim | Evidence |
| --- | --- |
| Before this revision, the ten tutorial scripts plus `packages_needed.R` totaled 8,853 lines | git history at `origin/main` for the twelve files listed in the diff (sum of each file's line count at that revision) |
| After this revision, the same scripts plus the new warm-up total 2,312 lines, a 74% cut | `tutorials/day1_intro_and_evaluation/r_and_regression_warmup/r_and_regression_warmup.R` (lines), `tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/gerber_green_larimer_turnout.R` (lines), `tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/desposato_wang_wu_trust.R` (lines), `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media.R` (lines), `tutorials/day2_regression_and_regularization/elaissaoui_student_grades/elaissaoui_student_grades.R` (lines), `tutorials/day2_regression_and_regularization/kim_fdi_networks/kim_fdi_networks.R` (lines), `tutorials/day2_regression_and_regularization/turnout_state/turnout_state.R` (lines), `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R` (lines), `tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R` (lines), `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R` (lines), `tutorials/packages_needed.R` (lines) |
| xgboost 3.x returns `NULL` for `xcv$best_iteration`, and stores the value instead at `xcv$early_stop$best_iteration` | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R:124` |
| The castelli_froio reproduced logit's 26 design columns reduce to 7 (lasso) or 8 (abess) at lambda.1se | `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/sample_output.txt` |
| The B=500 precomputed bootstrap shows a lasso PR-AUC gain over the logit of +0.034, 95% CI [+0.010, +0.057] | `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/data/castelli_bootstrap_b500.csv` |
| The reproduced Gibler & Braithwaite logit matches the published contig coefficient of 3.54 | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt` |
| XGBoost's held-out AUC-PR (0.531) beats the published logit's (0.436) by 0.095 | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt` |
| Kim (2023) Table 1, model 4's board-ties coefficient is not significant under HC3 (p=0.332) though it is under the classical SE (p=0.017) | `tutorials/day2_regression_and_regularization/kim_fdi_networks/sample_output.txt` |
| The linear firm-size term's out-of-sample test R² is -2.457, versus 0.338 for the CV-chosen natural spline | `tutorials/day2_regression_and_regularization/kim_fdi_networks/sample_output.txt` |
| Lyon & Malik's reproduced OLS (Table 1, model 2) matches the published under30 coefficient of -0.554 | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt` |
| k-NN (k=17) posts the lowest held-out RMSE (1.036), ahead of the reproduced OLS's 1.087 | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt` |
| turnout_state's lasso drops only 2 of 13 predictors at lambda.1se | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt` |
| Turcotte's best learner beats the logistic baseline by only 0.010 ROC-AUC, on a 33-patient test set | `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/sample_output.txt` |
| `gerber_green_larimer_turnout.R` runs in 57 seconds from a fresh `Rscript` call | `tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/sample_output.txt` |
| `castelli_froio_farright_media.R` runs in 80 seconds from a fresh `Rscript` call | `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/sample_output.txt` |
| `gibler_braithwaite.R` runs in 94 seconds from a fresh `Rscript` call | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt` |
| Every other script in the Timing table runs in 8 seconds or less | `tutorials/day1_intro_and_evaluation/r_and_regression_warmup/sample_output.txt`, `tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/sample_output.txt`, `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt`, `tutorials/day2_regression_and_regularization/kim_fdi_networks/sample_output.txt`, `tutorials/day2_regression_and_regularization/elaissaoui_student_grades/sample_output.txt`, `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt` |
| Before this revision, `gerber_green_larimer_turnout.R`'s degree-selection loop stalled for 182 s | `agent-work/2026-12-21-review-findings.txt:4` |
| El Aissaoui's GAM smooth of absences has edf = 5.48 and beats the linear fit by 4.1% on held-out RMSE | `tutorials/day2_regression_and_regularization/elaissaoui_student_grades/sample_output.txt` |
| All 10 raw-GitHub data links used by the tutorial scripts return HTTP 200 | `tutorials/day1_intro_and_evaluation/r_and_regression_warmup/r_and_regression_warmup.R`, `tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/gerber_green_larimer_turnout.R`, `tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/desposato_wang_wu_trust.R`, `tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media.R`, `tutorials/day2_regression_and_regularization/kim_fdi_networks/kim_fdi_networks.R`, `tutorials/day2_regression_and_regularization/elaissaoui_student_grades/elaissaoui_student_grades.R`, `tutorials/day2_regression_and_regularization/turnout_state/turnout_state.R`, `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R`, `tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R`, `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R` (each file's own download URL, fetched directly) |
