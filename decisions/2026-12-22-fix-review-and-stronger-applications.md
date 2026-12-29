# Decisions from one task

New decision entries from one agent task, kept out of the shared DECISIONS.md so open pull requests do not collide. They bind exactly like DECISIONS.md entries.

## D-2026-12-22-fix-review-and-stronger-applications-1 (2026-12-22): Promote `castelli_froio_farright_media.R` to the Day 2 morning core script for regularization, and keep `turnout_state.R` as a labeled extra; do not swap them back without rechecking the actual pruning and held-out accuracy numbers both scripts print.
Source: task 2026-12-22-fix-review-and-stronger-applications (report agent-work/done/2026-12-22-fix-review-and-stronger-applications.md)
check: grep -q "^# CORE" tutorials/day2_regression_and_regularization/castelli_froio_farright_media/castelli_froio_farright_media.R

## D-2026-12-22-fix-review-and-stronger-applications-2 (2026-12-22): Promote `kim_fdi_networks.R` to the Day 2 afternoon core script for splines and GAMs, and keep `elaissaoui_student_grades.R` as a labeled extra.
Source: task 2026-12-22-fix-review-and-stronger-applications (report agent-work/done/2026-12-22-fix-review-and-stronger-applications.md)
check: grep -q "^# CORE" tutorials/day2_regression_and_regularization/kim_fdi_networks/kim_fdi_networks.R

## D-2026-12-22-fix-review-and-stronger-applications-3 (2026-12-22): Keep `turcotte_covid_severity.R` as a labeled Day 3 extra, below `gibler_braithwaite.R` and `lyon_malik_policing.R`. Its honest null result (best learner only 0.010 ROC-AUC ahead of the logistic baseline) is itself the teaching point; a future task should not read it as a flaw to fix by finding a different application.
Source: task 2026-12-22-fix-review-and-stronger-applications (report agent-work/done/2026-12-22-fix-review-and-stronger-applications.md)
check: grep -q "^# EXTRA" tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R

## D-2026-12-22-fix-review-and-stronger-applications-4 (2026-12-22): `tutorials/packages_needed.R` must keep listing exactly the packages the current scripts import; do not add back `knitr`, `GGally`, `gridExtra`, `tidyr`, or `class`, none of which any script uses after this revision.
Source: task 2026-12-22-fix-review-and-stronger-applications (report agent-work/done/2026-12-22-fix-review-and-stronger-applications.md)
check: ! grep -qE "\"knitr\"|\"GGally\"|\"gridExtra\"|\"tidyr\"|\"class\"" tutorials/packages_needed.R

## D-2026-12-22-fix-review-and-stronger-applications-5 (2026-12-22): The slide decks in `slides/` are not updated past this revision; do not treat them as describing the current scripts until a task scoped to `bdesmarais/intro-ml-courses` updates them.
Source: task 2026-12-22-fix-review-and-stronger-applications (report agent-work/done/2026-12-22-fix-review-and-stronger-applications.md)
check: git diff --quiet origin/main -- slides/

## D-2026-12-22-fix-review-and-stronger-applications-6 (2026-12-28): Tutorial edits for the January course. 1. Revise every comment and all the prose in every tutorial script to fit the lab's writing conventions (labman CONVENTIONS). That covers all three days, and the sample_output.txt files where the scripts print text. 2. I like to interpret results visually, and the tutorials should do that consistently. Wherever a tutorial fits a polynomial model (the poly() terms in gerber_green_larimer_turnout.R, desposato_wang_wu_trust.R, elaissaoui_student_grades.R and kim_fdi_networks.R), add a plot of the fitted relationship: predicted outcome across the range of the polynomial variable, with the other predictors held at typical values, and a short comment on wh...
Source: /revise on PR #4 by @bdesmarais (2026-12-28)

## D-2026-12-22-fix-review-and-stronger-applications-7 (2026-12-28): The precision-recall curve in `gerber_green_larimer_turnout.R` must be computed at distinct predicted-probability thresholds, one point per tie-block, found with `!duplicated(p_sorted, fromLast = TRUE)`, instead of at every individual row with periodic thinning; a future edit to this section should keep that structure and keep the `PRROC::pr.curve()` cross-check in the script's own printed output.
Source: revision 1 of PR #4
check: grep -q "last_of_tie" tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/gerber_green_larimer_turnout.R

## D-2026-12-22-fix-review-and-stronger-applications-8 (2026-12-28): `gerber_green_larimer_turnout.R` and `desposato_wang_wu_trust.R` now each plot the fitted relationship across their polynomial variable's range at more than one degree, alongside the validation-curve plot; do not remove these fitted-curve plots when touching either script again, since comment 2 asked for them specifically.
Source: revision 1 of PR #4
check: grep -q "Predicted turnout vs. age" tutorials/day1_intro_and_evaluation/gerber_green_larimer_turnout/gerber_green_larimer_turnout.R && grep -q "income_curves" tutorials/day1_intro_and_evaluation/desposato_wang_wu_trust/desposato_wang_wu_trust.R
