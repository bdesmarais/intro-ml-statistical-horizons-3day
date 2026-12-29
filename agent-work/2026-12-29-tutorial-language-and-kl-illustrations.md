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
