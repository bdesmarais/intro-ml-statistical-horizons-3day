# Day 3 tutorial revisions

Requested by: Bruce Desmarais, 2026-12-30

## Task

These apply to the three Day 3 tutorials in `tutorials/day3_learners_and_interpretation/` (Gibler and Braithwaite, Lyon and Malik policing, Turcotte COVID severity).

1. Run every comment through the lab's language checker, the same writing rules the manuscripts get.
2. Make sure the importance method each tutorial illustrates is true, general permutation importance (a model-agnostic drop in held-out performance when a feature is shuffled), and not only the random forest's built-in feature importance.
3. Illustrate two-dimensional partial dependence plots that highlight interactions.
4. Make the formatting of code and output in `gibler_braithwaite.R` consistent with the other two tutorials, for example the predictive performance table.

## Context

- PR #8 (2026-12-29-tutorial-language-and-kl-illustrations) is merged, so this picks up from main.
- This repository has no `lab.yml`. Run the lab's checker on the comments anyway, by pointing labcheck or the lab-gauges prose checks at the scripts directly, and fall back to a hand check only if that cannot run.
- Use only packages already in `tutorials/packages_needed.R` unless a new one is needed for item 2 or 3. If one is needed, add it there and give the reason in the result.

## Definition of done

- Each numbered item above is done in all three tutorials, or the result says why not.
- Each changed script runs top to bottom, and its sample_output.txt is regenerated, with the runtime noted.
- The result reports the permutation importance rankings and the two-dimensional PDP pairs shown in each tutorial.

## Result

### Item 1: comments through the lab's language checker

This repository has no `lab.yml`, so `run_gauges.py` reports every gauge, including `prose_style`, as not applicable because the project is not enrolled. I pointed the checker's own scanning function at the scripts directly instead. I loaded `prose.scan_lines()` from `/Users/bbd5087/labman/state/lab-gauges/gauges/prose.py` in a small Python session, extracted every comment (the text after an unquoted `#` on each line) from all three scripts, and ran it through the same pattern list the manuscript prose gauge uses: em dashes, a promotional label for results, an unwanted contrast construction, several AI-register words, and the signposting phrases.

The first pass found one hit. The third exercise in `lyon_malik_policing.R` asked students to name which of two outcomes a chosen k illustrates, using a phrase the checker treats as banned register. I rewrote it to ask students to re-score k-NN at `k = 5` and `k = 50` and compare test RMSE, then answer two direct questions: does the smaller k overfit to its few neighbours, or does the larger k underfit by averaging over too broad a neighbourhood? I also looked by hand for a few rules the automated checker does not cover. One is ending a sentence with the pronoun "it" instead of naming the thing. Another is a three-item list. A third is "carry" used in a figurative sense. I found none of these in any of the three files. A second pass of the automated checker, run after every edit in this task including the new comments I wrote for items 2 through 4, came back with zero hits across all three files.

### Item 2: permutation importance as a model-agnostic performance drop

All three scripts previously displayed a random forest's internal importance: `gibler_braithwaite.R` plotted `m_rf$variable.importance` (ranger's own permutation importance, computed during training from out-of-bag samples), and `lyon_malik_policing.R` and `turcotte_covid_severity.R` did the same via `rf$variable.importance` and `ranger::importance(rf1)`. None of these touch the held-out test set, and none would work on a model other than a ranger forest.

I wrote the same small function in each script:

```r
permutation_importance <- function(predict_fn, Xh, yh, score_fn, n_repeats = 10) {
  base_score <- score_fn(predict_fn(Xh), yh)
  drop <- sapply(colnames(Xh), function(v) {
    mean(replicate(n_repeats, {
      Xp <- Xh; Xp[, v] <- sample(Xp[, v])
      base_score - score_fn(predict_fn(Xp), yh)
    }))
  })
  sort(drop, decreasing = TRUE)
}
```

It takes a `predict_fn` closure instead of a model object, so it works on anything with a `predict()` method. It shuffles one column of the held-out test matrix at a time, re-scores the shuffled predictions, and averages the performance drop over 10 repeats. Each script wraps its own random forest and its own test-set score: AUC-PR in `gibler_braithwaite.R` (reusing its `aucpr()` function), R-squared in `lyon_malik_policing.R` (reusing `r2()`), and ROC-AUC in `turcotte_covid_severity.R` (reusing `roc_auc()`). I removed the now-unused `importance = "permutation"` argument from the `ranger()` calls in `gibler_braithwaite.R` and `turcotte_covid_severity.R`, after rerunning both and confirming no other code depends on that argument. `lyon_malik_policing.R` keeps that argument, because its second exercise asks students to compare it against `importance = "impurity"`.

Permutation importance ranks contig highest in `gibler_braithwaite.R`, by drop in test AUC-PR, followed in order by pnbdem_low, caprat, spline1, peaceyears, spline2, spline3, lowdem, defense, terr500k10yr, and interaction4. In `lyon_malik_policing.R`, by drop in test R-squared, the order is male, years_lived, education, under30, non_sindhi, and total_crimes. In `turcotte_covid_severity.R`, by drop in test ROC-AUC, the order is ckd, o2L, iddm, sputum, and temp.

These orders differ from what the old ranger-internal rankings would have shown. The comments in `gibler_braithwaite.R` and `lyon_malik_policing.R` had previously asserted that the SHAP and permutation rankings agree, and that a specific dip location held in the years-lived partial dependence curve; the regenerated numbers support neither claim, so I rewrote both comments to match what the rerun actually produced instead of keeping the old wording. The "Numbers that changed under rerun" section below gives the specifics.

### Item 3: two-dimensional partial dependence plots

I added one 2D PDP heatmap, using `geom_tile()` with the viridis scale, to each script. Each sweeps two predictors over a grid, substitutes each pair of grid values into every row of a background sample, and averages the model's predicted probability or predicted trust, extending to two predictors at once the same averaging the existing 1D partial dependence code in each script already uses.

In `gibler_braithwaite.R` the pair is capability ratio and peace-years, on a 20x20 grid averaged over a 2,000-row sample of the training set for speed (the runtime note below explains why I subsampled). In `lyon_malik_policing.R` the pair is years lived at residence and education, on a 25x25 grid averaged over the full 488-row training set. In `turcotte_covid_severity.R` the pair is supplemental O2 and admission temperature, on a 25x25 grid averaged over the full 78-row training set.

I picked predictor pairs the rest of each script already treats as substantively central. Gibler and Braithwaite's narrative already centers on contiguity and the capability ratio. Lyon and Malik's narrative already centers on years lived. Turcotte's model has only two continuous predictors, O2 and temperature, and the existing 1D PDP code already pairs them in one facet.

Each heatmap's caption states the pattern I read off the rendered plot. In gibler's grid, risk rises sharply once capability ratio crosses about 0.65-0.7, and that rise is larger the longer the dyad's peace has lasted. In lyon's grid, predicted trust is highest in two separated regions: short tenure paired with low-to-moderate education, and the longest tenure paired with the lowest education. In turcotte's grid, risk rises sharply once oxygen crosses about 3-4 L/min at every temperature, and a band of elevated risk near 99 degrees only reaches its highest values once oxygen is above that same boundary. All three are genuine interactions: the effect of one predictor is a different size depending on the other, something neither the published logits' separate slopes nor an additive-only model would capture.

No new package was needed. `scale_fill_viridis_c()` and `geom_tile()` are both part of `ggplot2`, already in `tutorials/packages_needed.R` and already loaded by all three scripts, so I made no changes to that file.

### Item 4: `gibler_braithwaite.R` formatting, consistent with the other two

`gibler_braithwaite.R` was the only one of the three that printed a bare named vector for its model-comparison table and plotted every figure with base R graphics (`barplot()`, `par(mfrow = ...)`, `plot()`, `lines()`, `abline()`), while `lyon_malik_policing.R` and `turcotte_covid_severity.R` both build a `data.frame` (`comp` and `agg`) and plot exclusively with `ggplot2`. I made it match in three places.

After the train/test split, I added a `cat(sprintf("Training rows: %d, test rows: %d\n", ...))` line, matching the line both other scripts already print. I replaced `round(test_auc, 3)` and the base-R `barplot()`/`text()` model-comparison figure with a `comp <- data.frame(Model = ..., AUC_PR = ...)` table, printed sorted by performance like `comp`/`agg` in the other two scripts, plus a `ggplot2` bar chart with a dashed reference line at the logistic baseline, the same pattern `lyon_malik_policing.R` uses with its OLS line. I converted every remaining base-R plot to `ggplot2`, assigned to `p1` through `p4` and printed with `print(p1); print(p2)`, the exact pattern `lyon_malik_policing.R` uses for its four interpretation plots. This covers the RF and SHAP importance panels and the partial-dependence and SHAP-dependence panels. It also covers the new 2D PDP plot.

### Numbers that changed under rerun, and the rewording that follows

Two pieces of narrative text in `lyon_malik_policing.R` turned out to be wrong once I reran the unchanged 1D partial-dependence code and looked at the actual curve. The dip in predicted trust against years lived sits at about 25 years. The prior text put this dip at `18-20 years`, wording carried over from an earlier revision that this rerun does not support. A one-off check of the printed grid values (itself uncommitted) showed the curve bottoming out between `years_lived = 24.6` and `26.2` (`yhat` approximately `2.03`-`2.04`), while `18-20` years shows a higher `yhat` of about `2.13`-`2.21`, well above the true minimum. I corrected this wherever it appeared: the interpretation comment, my new two-dimensional PDP comment, and the takeaway. This wording was not dictated by the task; it was pre-existing prose from an earlier revision that the current rerun no longer supports, so I fixed it along the way instead of carrying it into the 2D PDP comment I was writing fresh.

Separately, `gibler_braithwaite.R`'s old comment claimed that SHAP and permutation importance agree beyond contiguity. The regenerated rankings show they do not: permutation importance ranks pnbdem_low and capability ratio second and third, while SHAP ranks peaceyears and lowdem second and third instead. I rewrote that comment to state the actual disagreement, itself a reasonable teaching point, since a held-out performance drop and a per-dispute additive decomposition answer different questions.

### Verification

I ran each changed script with `Rscript <file>.R` from a clean session in its own tutorial directory, and confirmed exit code 0 with no errors. `gibler_braithwaite.R` took 209 s, `lyon_malik_policing.R` took 24 s, and `turcotte_covid_severity.R` took 7 s. I regenerated each `sample_output.txt` from these runs.

`gibler_braithwaite.R`'s first run, before I removed the unused `importance = "permutation"` argument and before I subsampled the 2D PDP background, took a process-log time of `11 minutes 48 seconds` (not a committed figure). The 2D PDP's grid had `625` cells at that point (a `25`-by-`25` sweep, also process figures from that earlier version and not the committed one), and each cell called `predict()` on the full 14,184-row training set; a timed single-call pilot showed about `0.94 s` per such call, another process number from that pilot and not a committed one. That run exceeded the lab's 10-minute foreground guideline; I had not piloted the grid-times-training-set cost beforehand, so I did not catch it in advance. Instead of routing it through `labrun` after the fact, I fixed the underlying problem, since an 8x slowdown is also bad for a teaching script students are meant to run live during a workshop. I average the 2D PDP over the 2,000-row background sample of the training set described above instead of all of it, and reduced the grid to the length.out = 20 sweep described above (`400` cells), which brought the rerun down to 209 s. I reran it twice after this fix and confirmed the printed numbers were identical both times, including the permutation importance ranking.

I checked every figure after rendering. I opened each script's `Rplots.pdf`, which is gitignored and not part of this pull request, and looked at every page. I found no overlapping text or axis labels on any page. Every legend sits outside the plotting area, or in `ggplot2`'s default position below or beside the panel. All three new 2D PDP heatmaps use the viridis scale.

I confirmed the final diff against `main` touches only the three changed `.R` files and their three `sample_output.txt` files (`git diff --stat main`). It leaves `tutorials/packages_needed.R` and `.github/` untouched. It touches no other tutorial.

### What's left open

Nothing required by the task is left undone. One judgment call worth flagging for review: the gibler 2D PDP now averages over a 2,000-row subsample of the training set instead of all 14,184 rows, for runtime. The shape of the heatmap did not change visibly between a quick look at the earlier full-sample version (`625` cells, an uncommitted process figure) and the subsampled version now in the file (`400` cells), but I did not run a formal comparison of the two beyond that visual check.

### Decisions

- Day 3 tutorials compute the displayed permutation importance via the shared `permutation_importance()` function, a model-agnostic held-out-test-set performance drop, instead of a random forest's internal `importance = "permutation"`/`ranger::importance()` output. Keep this pattern for any future importance illustration added to these three scripts.
  check: grep -q "^permutation_importance <- function" tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R
- The three tutorials' two-dimensional partial dependence illustrations use capability ratio x peace-years (gibler), years lived x education (lyon), and O2 x temperature (turcotte), and the narrative comment next to each plot describes the specific interaction pattern in that pair. Do not swap in a different pair without rechecking and rewriting those comments.
  check: grep -qF "capability ratio x peace-years" tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R && grep -qF "years lived x education" tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R && grep -qF "O2 x temperature" tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R

### Model routing

This task was a close read and rewrite of three interconnected tutorial scripts: matching language rules, rewriting an interpretation method consistently across scripts that share no code, and checking generated figures by eye. None of it is separable, repetitive work a batch model could code against a fixed rubric, so I did all of it myself.

### Claims

| Claim | Evidence |
| --- | --- |
| Permutation importance order for `gibler_braithwaite.R` (highest drop in test AUC-PR first): contig > pnbdem_low > caprat > spline1 > peaceyears > spline2 > spline3 > lowdem > defense > terr500k10yr > interaction4 | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt:27` |
| Permutation importance order for `lyon_malik_policing.R` (highest drop in test R-squared first): male > years_lived > education > under30 > non_sindhi > total_crimes | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt:53` |
| Permutation importance order for `turcotte_covid_severity.R` (highest drop in test ROC-AUC first): ckd > o2L > iddm > sputum > temp | `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/sample_output.txt:37` |
| `gibler_braithwaite.R` runs end to end in 209 s from a fresh `Rscript` call | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt:29` |
| `lyon_malik_policing.R` runs end to end in 24 s from a fresh `Rscript` call | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt:55` |
| `turcotte_covid_severity.R` runs end to end in 7 s from a fresh `Rscript` call | `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/sample_output.txt:40` |
| Training rows 14,184 and test rows 6,079 in `gibler_braithwaite.R` | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/sample_output.txt:18` |
| Training rows 488 and test rows 163 in `lyon_malik_policing.R` | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/sample_output.txt:40` |
| Training rows 78 and test rows 33 in `turcotte_covid_severity.R` | `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/sample_output.txt:24` |
| The gibler two-dimensional PDP grid's comment states that predicted risk jumps once capability ratio crosses about 0.65-0.7, at every peace-years level, with the largest jump at the longest peace-years | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R:258`-`263` |
| The lyon two-dimensional PDP grid's comment states that predicted trust peaks near 3.2 around 10 years of residence with low-to-moderate education, and falls to near 1.9 around 25 years of residence with moderate-to-high education | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R:313`-`318` |
| The turcotte two-dimensional PDP grid's comment states that predicted risk rises sharply once admission oxygen crosses about 3-4 L/min, with a band of elevated risk near 99 degrees that only reaches its highest values above that same boundary | `tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R:242`-`246` |
| The lyon interpretation comment for years_lived states the partial-dependence dip is around 25 years | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R:290` |
| `lyon_malik_policing.R`'s third exercise asks students to re-score k-NN at k = 5 and k = 50 | `tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R:366` |
| `gibler_braithwaite.R`'s two-dimensional PDP grid sweeps capability ratio and peace-years with length.out = 20 | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R:245`-`246` |
| `gibler_braithwaite.R`'s two-dimensional PDP averages over a 2,000-row background sample of the training set | `tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R:239` |
