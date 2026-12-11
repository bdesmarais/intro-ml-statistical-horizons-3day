# Reorganize the materials into the 3-day January 2027 seminar

## Task

I want this repository turned into the participant materials for my 3-day Statistical Horizons
Machine Learning seminar (Wednesday, January 6 to Friday, January 8, 2027, 10:00 to 12:30 and
1:30 to 3:30 ET). It now holds the July 2026 4-day materials. I want three decks that follow the
course page outline, every tutorial as a plain `.R` script that runs, and one zip a participant
can download.

## Context

**Why.** I promised Andrew at Statistical Horizons in August that the tutorials would move from
R Markdown to plain R scripts. The July evaluations showed participants struggling with `.Rmd`.
Participants will no longer use this repository directly. They start at a page on my website,
https://brucedesmarais.com/ml-statistical-horizons/, which already links raw files on `main` at
the exact paths listed under "Paths the website expects" below. Those paths have to exist once
this pull request merges, so please do not rename anything on that list. If you think a path
should change, say so in the report and leave the change to me.

**The outline.** The Statistical Horizons page for this offering
(https://statisticalhorizons.com/seminars/machine-learning/) has three blocks, one per day:

1. Introduction to machine learning and predictive modeling (introduction, introduction to R,
   predictive vs. explanatory modeling, evaluating predictive performance with held-out data and
   cross-validation).
2. Regression recap, variable selection, and regularization (linear and logistic regression
   recap, feature importance, best subsets, regularization).
3. Machine learning methods for prediction (k-nearest neighbors, support vector machines,
   trees and random forests, XGBoost, interpretation of machine learning models).

So the 4 July days collapse into 3 as follows. Day 1 is the old Day 1. Day 2 merges the old
Day 2 (regression extensions) with the old Day 3 (regularization and selection), with
regularization in the second half of the day. Day 3 is the old Day 4 (the classic learners plus
interpretation).

**The decks.** The LaTeX sources are in my private repository `bdesmarais/intro-ml-courses`,
under `statistical-horizons-4day/slides/sources/` (one folder per day, `main.tex` plus
`images/`). Clone that repository outside this one. This repository is public, and I want the
deck sources and images kept out of here, so only the three compiled PDFs come over. Make the
3-day sources in `intro-ml-courses` as a new folder `statistical-horizons-3day/slides/sources/`
on a branch named `three-day-jan-2027`, push that branch, and name it in the report. If you
cannot push there, say so in the report.

- The commit of 2026-09-24 (38764f0) added an "AI workflows and today's material" slide near the
  start of each deck. It postdates the July decks, and I want it in all three new decks. The
  merged Day 2 deck should carry one version of that slide, combining the old Day 2 and Day 3
  wording. That commit also switched five Day 3 frames off with `\iffalse` so the build matched
  the shipped July deck; keep them off.
- The same commit swept in earlier uncommitted deck edits. Compare each rebuilt deck with the
  July PDF in `slides/` here (frame titles and page counts) and list in the report any
  difference beyond the AI workflows slide.
- The merged Day 2 has to fit one day of teaching (about 4.5 hours with breaks). Shorten the
  regression-extensions half to a recap of logistic regression and flexible terms (splines and
  GAMs, with polynomials folded in), keeping enough of the flexible-terms material for the Day 2 tutorials. Switch
  frames off with `\iffalse` instead of deleting them, and list every frame you switch off in the
  report so I can restore any of them.
- Update the day numbers and the "today" and "tomorrow" references to match the new days. Put
  the January 2027 dates on each title page.
- Build each deck with `latexmk -pdf` (or the engine the sources already use) and copy the PDFs
  to the paths below. Delete the four July deck PDFs from `slides/`.

**The tutorials.** There are 11 `.Rmd` tutorials (the duplicate Desposato exercises file in the
old Day 2 folder has already been removed). Convert each one to a `.R` script with the same base
name, then delete the `.Rmd`.

- Keep all of the narrative as `#` comments next to the code it explains. Turn each Rmd heading
  into an RStudio section line (`# ---- Heading ----`) so the outline pane works. Drop knitr chunk
  options and any `knitr`-only setup. Replace inline `` `r ...` `` expressions with code that
  prints the value (`cat()` or `print()`).
- Write the comments for someone running the script line by line in RStudio: say what each block
  does and what to look for in the output or the plot pane. Keep the exercises as commented
  prompts with space below them.
- The scripts read their data by raw-GitHub URL. Point every URL at this repository
  (`https://raw.githubusercontent.com/bdesmarais/intro-ml-statistical-horizons-3day/main/...`) at
  the data's new path, and put a commented line right below each one showing the local
  alternative for someone working offline from the zip.
- Delete the rendered tutorial PDFs. They are renders of the `.Rmd` files and would no longer
  match the scripts.
- Rewrite `tutorials/packages_needed.R` so it installs any missing package and then loads every
  package the scripts use. The current list is missing packages the tutorials call (I see
  estimatr, kknn, lmtest, patchwork, ranger, rpart, rpart.plot and sandwich), and it loads some no
  tutorial uses (quanteda and tm, for example). List exactly the packages the scripts use, and
  name in the report what you added and what you dropped.

**Running the scripts.** Run `tutorials/packages_needed.R` first, then every script with `Rscript`
in a fresh session. Check that every package a script loads or calls with `::` appears in
`packages_needed.R`. Until this merges, the new data URLs point at paths that do not exist on
`main` yet, so for the test runs substitute the local checkout for the URL prefix in a temporary
copy of each script; also confirm that every data URL in the committed scripts names a file that
exists on this branch. Fix whatever fails. In July the Castelli and Froio bootstrap took about 33
minutes, which is fine to run as is.

**The zip.** Build `ml-statistical-horizons-3day-materials.zip` at the top of this repository.
When unzipped it should give one folder, `ml-statistical-horizons-3day/`, with the same layout as
this repository's `slides/` and `tutorials/` folders (the slide PDFs plus every script with its
`data/` folder; `tutorials/packages_needed.R` comes along with them). Add a short `README.txt`
that says to install R and RStudio and run `packages_needed.R` once before opening each day's
scripts. Leave out
`.github/`, `agent-work/`, the zip itself, and anything else a participant does not need. Keep
the zip under 100 MB, and add a small script `tools/make_zip.sh` that rebuilds the zip so I can
refresh it after edits.

**Text rules.** In every piece of prose you write (comments, README, slides, the report): no em
dashes, no series of three items, never end a sentence with "it", and do not use "rather than" or
the "X, not Y" construction.

Update `README.md` for the final layout, and point participants to the website page.

### Paths the website expects

```
ml-statistical-horizons-3day-materials.zip
tutorials/packages_needed.R
slides/day1_intro_and_evaluation.pdf
slides/day2_regression_and_regularization.pdf
slides/day3_learners_and_interpretation.pdf
tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/gerber_green_larimer_turnout.R
tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/desposato_wang_wu_trust.R
tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/desposato_wang_wu_trust_with_exercises.R
tutorials/day2_regression_and_regularization/kim_fdi_networks/kim_fdi_networks.R
tutorials/day2_regression_and_regularization/elaissaoui_student_grades/elaissaoui_student_grades.R
tutorials/day2_regression_and_regularization/turnout_state/turnout_state.R
tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media.R
tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media_with_exercises.R
tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R
tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R
tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R
```

Two folders get new names on the way: `day3_regularization_and_selection/01_turnout` becomes
`day2_regression_and_regularization/turnout_state`, and `day4_classic_learners/05_gibler_braithwaite`
becomes `day3_learners_and_interpretation/gibler_braithwaite`. Each `data/` folder moves with its
tutorial.

## Definition of done

- The three deck PDFs and the 11 scripts exist at the paths above.
- No `.Rmd` files remain, and neither do the tutorial PDFs or the July deck PDFs.
- The report has a table with one row per script (exit status and run time, with any warnings in
  a notes column), plus a line for `packages_needed.R`.
- The report lists the frames switched off in the merged Day 2 deck and any other differences
  from the July decks.
- The report names the `intro-ml-courses` branch holding the new sources.
- `ml-statistical-horizons-3day-materials.zip` unzips to the layout above, and the report gives
  its size and file count.
- `README.md` describes the 3-day layout.
