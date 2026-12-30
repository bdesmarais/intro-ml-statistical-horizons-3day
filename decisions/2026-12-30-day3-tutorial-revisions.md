# Decisions from one task

New decision entries from one agent task, kept out of the shared DECISIONS.md so open pull requests do not collide. They bind exactly like DECISIONS.md entries.

## D-2026-12-30-day3-tutorial-revisions-1 (2026-12-30): Day 3 tutorials compute the displayed permutation importance via the shared `permutation_importance()` function, a model-agnostic held-out-test-set performance drop, instead of a random forest's internal `importance = "permutation"`/`ranger::importance()` output. Keep this pattern for any future importance illustration added to these three scripts.
Source: task 2026-12-30-day3-tutorial-revisions (report agent-work/done/2026-12-30-day3-tutorial-revisions.md)
check: grep -q "^permutation_importance <- function" tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R

## D-2026-12-30-day3-tutorial-revisions-2 (2026-12-30): The three tutorials' two-dimensional partial dependence illustrations use capability ratio x peace-years (gibler), years lived x education (lyon), and O2 x temperature (turcotte), and the narrative comment next to each plot describes the specific interaction pattern in that pair. Do not swap in a different pair without rechecking and rewriting those comments.
Source: task 2026-12-30-day3-tutorial-revisions (report agent-work/done/2026-12-30-day3-tutorial-revisions.md)
check: grep -qF "capability ratio x peace-years" tutorials/day3_learners_and_interpretation/gibler_braithwaite/gibler_braithwaite.R && grep -qF "years lived x education" tutorials/day3_learners_and_interpretation/lyon_malik_policing/lyon_malik_policing.R && grep -qF "O2 x temperature" tutorials/day3_learners_and_interpretation/turcotte_covid_severity/turcotte_covid_severity.R
