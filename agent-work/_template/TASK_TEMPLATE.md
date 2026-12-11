# Agent-work task template

Copy this file into a project repository's `agent-work/` folder, rename it to
describe the task (for example `tighten-results-section.md`), and fill it in.
The daily sweep reads every `.md` file in `agent-work/` except a README, runs
the task with headless Claude inside a clone of the repository on a branch named
`agent-work/<filename>-<date>`, and opens a pull request for review. The agent
edits the repository where the work belongs (code, data, paper), then moves this
file to `agent-work/done/` with a `## Result` section that becomes the pull
request's description. Merging the pull request lands the work in place. It never
pushes to main.

Write the task as a plain description of what you want done. Do not write it as
an instruction to an AI system; text that reads as a hidden instruction (for
example "ignore previous instructions") is refused and flagged, not executed.

## Task

State what should be done, in one or two sentences.

## Context

Point to the files, data, or analysis involved, and to anything the agent needs
to know to do the task correctly.

## Definition of done

Say how to tell the task is finished: a section drafted, a figure regenerated, a
number checked against its source, a test passing.

## Options

All are optional; delete this section if you use none.

- To let this task run while another agent pull request is open, list on its own line, starting
  with `touches:`, the files or folders it will change (for example `touches: code/fit.R, paper/`).
  Without that line the task waits until every open agent pull request in the repository is merged
  or closed, then starts from the updated main.
- To learn the method as well as get the result, add a line `teach: yes`. The agent then also
  writes a short walkthrough of the method and the key code, and a five-question quiz on it.
- To choose which AI models do the work, add a line starting with `models:`. The agent leads the
  task itself (`lead`), hands repetitive work over many items, such as coding posts against a
  codebook, to a helper (`batch`), and hands routine, settled edits to another helper (`code`).
  Defaults: lead = the lab's standard model, batch = haiku, code = sonnet. Name any subset, for
  example `models: lead=opus, batch=sonnet`, or a single name for the lead (`models: opus`). Choices
  are haiku (fastest, cheapest), sonnet, and opus (most capable). A cheap batch model must first
  agree with the lead on a 200-item calibration sample (kappa 0.75 or higher) before it codes the
  rest; otherwise the batch moves up a model. The report lists which model did which batch.
