# Tutorial language and the K&L turnout illustrations

Requested by: Bruce Desmarais, 2026-12-29

## Task

1. Run all of the comments in every tutorial script through the lab's text checks, the same writing rules the manuscripts get.

2. Check every tutorial for informal or promotional language, such as "pays off", and replace it with proper, neutral scientific terminology.

3. Restore the illustrative descriptive analysis in `tutorials/day2_regression_and_regularization/turnout_state/turnout_state.R`. The version at 69b3193 has it, in the sections from "Descriptive analysis" through "Multivariate structure and collinearity", and the first commit of PR #4 (dd5c02e) removed it. Bring it back, but check each step and improve the code where it can be simpler or clearer.

4. There used to be polynomial and GAM illustrations in the K&L state turnout tutorial. Put them back in, but check and improve the code. I had a 3D visual of the GAM that fit best, and that should go back in too. Check the history of this repo, bdesmarais/intro-ml-statistical-horizons-4day and bdesmarais/intro-ml-courses for that code. If it isn't there, rebuild it.

## Context

- PR #4 (2026-12-22-fix-review-and-stronger-applications) is merged, so this picks up from main.
- Keep seeds other than 42 (open PR #6 changes the two Day 1 seeds).

## Definition of done

- Each numbered item above is done, or the result says why not.
- Each changed script runs top to bottom, and its sample_output.txt is regenerated.

## Result

This repository has no `lab.yml`, so the lab-gauges harness and `labcheck` do not run here; I checked the writing conventions and the decisions by hand, the same substitute the prior two revisions of this repository used.

### Items 1 and 2: comments and informal language, repo-wide

I read every comment in all ten tutorial scripts plus `packages_needed.R` against the lab's writing rules: no em dashes, no "headline," "rather than," or "X, not Y" contrast construction, no sentence ending in the pronoun "it," no paragraph-opening signposting, and no unquantified "small/modest/rare/tiny" claim. I wrote a small script that joins each run of consecutive comment lines into a paragraph and checks each paragraph against these patterns, so a flagged phrase split across a line wrap would not be missed. Across the nine scripts I did not rewrite for items 3 and 4, that check came back clean; the earlier 2026-12-22 revision had already cleared these patterns. The handful of remaining "small"/"rare" uses (`castelli_froio_farright_media.R:60`, `elaissaoui_student_grades.R:83`, `kim_fdi_networks.R:138`, `turnout_state.R:25`, `turnout_state.R:48`, several in `turcotte_covid_severity.R`) are each grounded by an adjacent number or a standard statistical sense ("small p-value," "rare" next to "about one event in eight"), matching the standard the prior revision already applied, so I left them.

For informal or promotional language, the only hits anywhere in the tutorial scripts were three uses of "pays off": `turnout_state.R` (items 3 and 4 rewrite this script entirely, so this instance is moot), `elaissaoui_student_grades.R:149`, and `gibler_braithwaite.R:145`. I replaced each with neutral phrasing tied to the quantity the sentence is actually about ("reduces prediction error out of sample" and "reduces held-out error"). Both are comment-only edits; I reran both scripts from a fresh `Rscript` call and confirmed every printed number is identical to the prior `sample_output.txt` before refreshing each file's runtime line (`elaissaoui_student_grades.R` timed at 2 s, `gibler_braithwaite.R` timed at 93 s, both well inside the course's time budget). I found no other promotional or informal words (checked for "great," "powerful," "amazing," "awesome," "simply," "obviously," "clearly," and "leverage" as a verb) anywhere in the tutorials.

### Item 3: restore the descriptive analysis in `turnout_state.R`

I compared the version at `69b3193` (which has the full descriptive pass) against the current file, confirming the first commit of PR #4 (`dd5c02e`) is where the cut happened: that revision's own report (`agent-work/done/2026-12-22-fix-review-and-stronger-applications.md`) describes this as a deliberate move, "cut the opening EDA blocks," applied to every tutorial to shorten them. I restored the sections from "Descriptive analysis" through "Multivariate structure and collinearity" (`turnout_state.R:77`-`228`): the outcome's summary statistics and histogram, each continuous predictor's summary statistics and faceted histograms, the three binary predictors' frequencies and class-balance plot, the missing-data check, each predictor's bivariate correlation or group difference with turnout and the corresponding plots, the correlation heatmap, and the VIF table.

I did not copy the old code verbatim. `69b3193` used `knitr::kable()`, `tidyr::pivot_longer()`, and `gridExtra::grid.arrange()`, three packages a 2026-12-22 decision (`D-2026-12-22-fix-review-and-stronger-applications-4`) says not to add back to `tutorials/packages_needed.R`. I rewrote every table as a plain `data.frame` print (matching every other tutorial's style), reshaped the two faceted-histogram inputs with `do.call(rbind, lapply(...))` instead of `pivot_longer()`, used `dplyr::count()` (already a declared package) for the binary class-balance counts, and replaced the three-panel `grid.arrange()` call with three separate `ggplot` calls, since this script already has no multi-panel arrangement elsewhere and three sequential plots are simpler to read when run chunk by chunk in RStudio.

I also corrected two things the old version got wrong once I checked them against the actual data instead of carrying the old prose forward, per the task's "check each step" instruction. First, the old comment named squire and mmds as the most right-skewed predictors; the actual skewness values (`sample_output.txt:67`-`77`) show tlness (4.13) and mmds (1.91) as the two most skewed, so I rewrote that sentence. Second, the old missing-data section computed missingness after the `na.omit()` that builds the modeling frame, so it always read zero by construction regardless of the raw data. I checked the raw downloaded columns directly: Kuhlmann and Lewis's posted replication file already has zero missing values in all 14 modeling columns before any filtering (`sample_output.txt:82`-`96`). I shortened that section's comment to state plainly that this `na.omit()` call is a safeguard against a future data update, since it does not change the current sample at all.

### Item 4: polynomial and GAM illustrations, with the 3D surface

**What I checked.** I looked for the old polynomial/GAM code in three places, as the task directs. In this repository's own history, the K&L turnout tutorial was seeded from the 4-day repo at `d4d0645` as an R Markdown file (`tutorials/day3_regularization_and_selection/01_turnout/01_turnout.Rmd`) that never had polynomial or GAM code; a GAM appears only as a prose exercise prompt (fit a GAM, score it, no plot). I used a web-fetch agent to trace `bdesmarais/intro-ml-statistical-horizons-4day`'s complete commit history for that file (both its day-3 path and its earlier day-1 path) via the GitHub API, and it found the same pattern: the turnout tutorial went from a plain OLS reproduction straight to ridge/lasso/elastic-net/abess, with a GAM exercise prompt added later but no polynomial fit, no 3D code, and no `persp()`/`plot_ly` anywhere in its history. A sibling tutorial (`elaissaoui_student_grades`, called "education" in that repo's commit messages) does carry real poly/spline/GAM code, but only a one-dimensional smooth over a single predictor, never a two-predictor surface.

I could not check `bdesmarais/intro-ml-courses`: fetching it unauthenticated returns HTTP `404`, which GitHub also returns for a private repository, and `gh` is unavailable in this session (every invocation, including `gh --version`, is blocked by this session's permissions). I have no way to read that repository from here. If the 3D illustration exists there, a task that runs with `gh` access, or a copy of its content pasted into a future task, would let me check it directly instead.

Since I found no trace of the polynomial/GAM/3D code in either repository I could reach, I rebuilt it, as the task allows. I picked the two predictors with the clearest story: the descriptive section above already flags regdifficulty and diversity3 as the two largest-magnitude bivariate correlates of turnout (`sample_output.txt:97`-`107`), so the flexible-form section tests exactly those two instead of an arbitrary pair. I fit a cubic polynomial in regdifficulty, an additive GAM (`s(regdifficulty) + s(diversity3)`), and a GAM with a single tensor smooth over both together (`te(regdifficulty, diversity3)`), every other predictor held linear in every model (`turnout_state.R:240`-`277`). A nested F test shows the cubic beats the linear term in sample (F = 11.53, p = 1.29e-05, `sample_output.txt:130`), both GAM smooths have effective degrees of freedom well above 1 (3.17 and 4.83, both p < 1e-16, `sample_output.txt:131`-`133`), and AIC ranks all four models with the tensor-smooth GAM lowest, meaning it is the best-fitting model in sample (`sample_output.txt:134`-`135`). That tensor-smooth GAM is the one I plot in 3D, with `mgcv::vis.gam(..., plot.type = "persp")` (`turnout_state.R:305`-`309`). I checked the rendered surface against the model's own predictions at several grid points instead of describing it by eye, and the comment states where the surface actually peaks and dips (easiest registration with moderate diversity; the least diverse state-years with moderately strict registration), since my first draft, written by looking at the image, placed the peak and trough at the wrong corners.

I then added a held-out comparison so the illustration does not stop at the in-sample story: on a held-out test split, the linear term gives the lowest test RMSE, and the cubic and both GAMs each do worse (`sample_output.txt:136`-`137`). In sample, more flexibility fits better; held out, the added curvature does not transfer to new state-years here, the same lesson this script's regularization section already teaches from a different angle (regularization also barely helps on this low-dimensional, high-signal problem). This ending extends the script's existing theme instead of undercutting it with a flashier but unsupported claim about the GAM.

I rendered every new figure to PNG (`gs -dBATCH -dNOPAUSE -sDEVICE=png16m`) and opened each one: the outcome histogram, the ten-panel predictor histogram, the three-panel binary class-balance plot, the two scatter plots and one boxplot for bivariate relationships, the correlation heatmap, the fitted-curve comparison plot, and the 3D GAM surface. None has overlapping text, axis labels, or legends; the fitted-curve plot's legend sits at the top outside the plotting area, and the heatmap's legend sits at the right outside the tile grid.

### Verification

I ran `turnout_state.R` from a fresh `Rscript` call after fixing two bugs the first run surfaced (calling `round()` directly on a data frame that mixed a character predictor-name column with numeric columns, which errors; I round only the numeric columns before printing) and after adding an explicit `formula = y ~ x` to the two `geom_smooth()` calls, matching this codebase's existing convention of suppressing that message instead of letting it appear in `sample_output.txt`. The clean run takes about 3 seconds, prints no warnings, and `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt` is the regenerated output. I reran it twice more after small wording-only comment edits and confirmed the printed numbers did not change.

`elaissaoui_student_grades.R` and `gibler_braithwaite.R` each changed by one comment only; I reran both from a fresh `Rscript` call and diffed the output against the prior `sample_output.txt` (ignoring the hand-appended runtime line), confirming every number is identical before refreshing that file with the new run and its timing (2 s and 93 s).

### What remains open

I could not check `bdesmarais/intro-ml-courses` for the original 3D GAM illustration, for the reason given above (private or nonexistent to an unauthenticated fetch, and `gh` blocked in this session). If that repository holds the original code, a follow-up task with `gh` access or a pasted copy of its relevant file could confirm whether my rebuild matches it, or supersede it with the original. I did not touch the slide decks in `slides/`, since they live in a separate repository per `D-2026-12-22-fix-review-and-stronger-applications-5`, and nothing in this task asks me to.

### Model routing

This task was reading every tutorial's comments for style violations, restoring one script's removed sections against an old version, and building a new statistical illustration from real model output. None of that splits into independent, repetitive units a batch model could code against a rubric; I did all of it myself.

### Decisions

- None beyond what the existing decisions already cover. `turnout_state.R` stays a labeled `# EXTRA (optional)` script; I did not revisit its promotion/demotion relative to `castelli_froio_farright_media.R` (`D-2026-12-22-fix-review-and-stronger-applications-1`).

### Claims

| Claim | Evidence |
| --- | --- |
| `tutorials/packages_needed.R` lists no `knitr`, `GGally`, `gridExtra`, or `tidyr` after this revision | `tutorials/packages_needed.R` (lines) |
| The restored descriptive section finds regdifficulty (r = -0.36) and diversity3 (r = -0.35) as the two largest-magnitude bivariate correlates of turnout | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:97`-`99` |
| The modeling frame has 14 variables total, and Kuhlmann and Lewis's posted replication file has zero missing values across all of them before `na.omit()` | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:34`-`96` |
| tlness (skew 4.13) and mmds (skew 1.91) are the two most right-skewed continuous predictors; the prior version of this comment named squire and mmds instead | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:67`-`77` |
| income2 and year have the two largest VIFs of any predictor (7.02 and 6.58), and their own correlation (0.87) is the only one among the continuous predictors | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:113`-`126` |
| A cubic polynomial in regdifficulty beats the linear term in sample (F = 11.53, p = 1.29e-05) | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:130` |
| The GAM smooths have effective degrees of freedom of 3.17 (regdifficulty) and 4.83 (diversity3), each with p < 1e-16 | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:131`-`133` |
| By AIC, the tensor-smooth GAM (3013.5) fits best in sample, ahead of the additive GAM (3034.3), the cubic (3052.4), and the linear term (3071.6) | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:134`-`135` |
| Held out, the linear term has the lowest test RMSE (5.832), ahead of the cubic (5.897), the additive GAM (5.905), and the tensor GAM (5.942) | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:136`-`137` |
| `turnout_state.R` runs end to end in 3 seconds from a fresh `Rscript` call | `tutorials/day2_regression_and_regularization/turnout_state/sample_output.txt:157` |
| `elaissaoui_student_grades.R` prints identical numbers before and after this revision's comment-only edit, and reruns in 2 seconds | `tutorials/day2_regression_and_regularization/elaissaoui_student_grades/sample_output.txt:23` |
| `gibler_braithwaite.R` prints identical numbers before and after this revision's comment-only edit, and reruns in 93 seconds | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt:22` |
