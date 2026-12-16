# Decisions from one task

New decision entries from one agent task, kept out of the shared DECISIONS.md so open pull requests do not collide. They bind exactly like DECISIONS.md entries.

## D-2026-12-11-three-day-reorg-1 (2026-12-11): Use `intro-ml-statistical-horizons-3day` as the raw-GitHub repository name in every tutorial's
Source: task 2026-12-11-three-day-reorg (report agent-work/done/2026-12-11-three-day-reorg.md)
check: grep -q "intro-ml-statistical-horizons-3day/main/tutorials/day2_regression_and_regularization/turnout_state" tutorials/day2_regression_and_regularization/turnout_state/turnout_state.R

## D-2026-12-11-three-day-reorg-2 (2026-12-11): `tutorials/packages_needed.R` lists exactly the packages the tutorial scripts use; do not add a
Source: task 2026-12-11-three-day-reorg (report agent-work/done/2026-12-11-three-day-reorg.md)
check: ! grep -qE "quanteda|\\btm\\b|caret|stargazer" tutorials/packages_needed.R

## D-2026-12-11-three-day-reorg-3 (2026-12-11): Keep the merged Day 2 deck's regression-extensions half limited to a logistic-regression recap
Source: task 2026-12-11-three-day-reorg (report agent-work/done/2026-12-11-three-day-reorg.md)
