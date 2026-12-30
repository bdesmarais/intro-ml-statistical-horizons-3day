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
