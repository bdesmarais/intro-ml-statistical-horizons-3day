# Agent work

This folder is the project's task channel for the research lab manager. Collaborators
commit a Markdown file describing work for the agent; the agent does the work on its
own branch and opens a pull request for review.

## How to submit a task

1. Copy `_template/TASK_TEMPLATE.md` to this folder (the top level) with a short
   kebab-case name, for example `2026-10-01-rerun-stage2-classifier.md`.
2. Fill in what should be done, the context the agent needs, and how to tell the task
   is finished.
3. Commit it on a new branch and open a pull request. `main` is protected: once the
   `lab-gauges` check passes, any team member, including you, can merge it with the usual merge
   button. A red `lab-gauges` check blocks the merge. (An issue then announces the new task to
   collaborators.)

Every Markdown file at the top level of this folder, other than this README, is an open
task. Files in subfolders are not read.

## What happens next

- The lab manager runs the task in a clone of this repository on a branch named
  `agent-work/<task>-<date>`. It never pushes to `main`, and a task that already has a
  result branch is not run again.
- **The agent works throughout the repository, in place.** It edits the analysis code,
  data scripts, figures, and manuscript where they live, exactly as a collaborator
  would. Deliverables do not go into a folder under `agent-work/` unless the task asks
  for that.
- **Its report is the task file itself.** The agent moves the task to `done/` and
  appends a `## Result` section: what it changed and why, how it verified the change,
  and what is left open.
- **The runner opens a pull request** whose description is that report. GitHub's
  rendered view of every changed file is added as a comment, and the repository's
  collaborators are notified. Approving and merging the pull request puts the work
  directly where it belongs and closes the task (its file is now in `done/`).
- If the repository is enrolled in the lab's compliance checks (`lab.yml`), the
  `lab-compliance` check runs on the pull request too.

Write tasks as plain descriptions of what you want done. Text that reads as a hidden
instruction to an AI system is refused and flagged, not executed.

## One task at a time per repository (the queue)

You can add tasks whenever you like. A task waits while another agent pull request in the same
repository is open, and starts once that pull request is merged or closed; it then branches from the
updated main, so it builds on the earlier result. Its issue gets a "queued behind #N" comment. To
let a task run alongside open pull requests, give it a line `touches: <files or folders>` listing
what it will change; it then waits only for pull requests that change the same files. Ordered steps
(extract the evidence, then judge it) work better as separate tasks than as one long instruction.

## Choosing the models (`models:`)

The agent leads each task itself and hands off work it can split up: repetitive batches over many
items (coding posts against a codebook, extracting fields, checking references) go to a fast helper
model, and routine, settled edits go to a mid-size one, in parallel where the pieces are independent.
Before a cheap model codes a full batch, it must agree with the lead's own coding of a 200-item
calibration sample (kappa 0.75 or higher); if it does not, the batch moves up a model. The report
ends with a `### Model routing` table: each batch, its size, the model that did it, and the
calibration result.

The defaults are lead = the lab's standard model, batch = haiku, code = sonnet. To choose
differently, put one line in the task file or in a `/revise` comment:

    models: lead=opus, batch=sonnet, code=sonnet

Any subset works, and a single name sets the lead (`models: opus`). A `/revise` comment's line
overrides the task's for that revision.

## The decisions log (DECISIONS.md and decisions/)

`DECISIONS.md` at the repository root is a numbered log of decisions the project's people made,
such as "D7: use the 2014 Richardson scores; do not re-estimate them." The agent reads it, along
with every file in `decisions/`, before every task and does not reverse an entry unless a task
names its ID and says to change it. The runner adds an entry for every `/revise` instruction, and
for every choice the agent lists under `### Decisions` in its report. Since 2026-12-03 those new
entries go to the task's own file, `decisions/<task>.md`, with provisional IDs such as
`D-fix-cv-split-1`, so two open pull requests never collide on DECISIONS.md; entries reach main
when their pull request is merged, and provisional IDs stay valid there. To renumber merged
fragments into DECISIONS.md, run `python3 -m labman.decisions fold <repo>` in a checkout and commit
the result yourself. You can add or edit entries by hand.

When an agent pull request conflicts with main only in `DECISIONS.md` or the older shared
`.github/CHANGE_TABLE.md`, the runner merges main into the pull request's branch itself during an
automatic gate repair (a normal merge commit, never a force push). It keeps main's decision entries
and adds the branch's own after them, renumbering the branch's numbered entries if their IDs are
already taken, and it keeps the branch's change table for regeneration. A conflict in any other
file still waits for a person. An entry can carry a `check:` line, a shell command that exits 0 while the
decision holds (for example `check: grep -q richardson_2014 code/config.R`). The runner runs every
check after each agent run and sends the agent back once if one fails, and labcheck's `decisions`
check runs them in CI, so a change that reverses a decision fails the pull request.

## Teaching mode

Add a line `teach: yes` to a task to learn the method along with the result. Besides the work, the
agent writes `agent-work/done/<task>-walkthrough.md` (the method and why it fits, the key lines of
code explained, how to rerun it, and a reference or two) and `agent-work/done/<task>-quiz.md` (five
multiple-choice questions, with the answer key at the end). Review the pull request the way you would
read a tutorial.

## Task states, stale branches, and reruns

Every task is queued, running, in review (its pull request is open), merged, or superseded. Once a
week the runner lists every project's tasks by state in Bruce's report, flags pull requests idle for
14 days or more, and closes an open agent pull request as superseded when a later run of the same
task was merged, with a comment saying so. The nightly cleanup deletes merged agent branches and
saves closed ones as `archive/<branch>` tags before deleting them, so nothing is lost. A task never
runs twice: a task file that already has a result branch is skipped. To rerun a task, delete its
result branch; to retire it, move the file to `agent-work/done/`.

## Long runs: progress reports and stopping a run

There is no fixed time limit on a run. While the agent works, it keeps a short progress note
(what is done, what is next, and its estimate of the hours left), and every two hours the
runner posts that note as a comment on the task's status issue (or on the pull request, for a
revision). To stop a run, comment on that issue or pull request with a line that starts with
`/stop`; only comments from people with write access count. Within about five minutes the
runner stops the agent, keeps everything it has finished, and opens a draft pull request
marked as stopped. The agent writes long computations so they can be resumed: results are
saved as each replication, chunk or setting finishes, and its scripts skip work whose output
already exists, so a stopped or failed job can pick up where it left off instead of starting
over.

## Sending a pull request back for revisions

To have the agent revise its own pull request, comment on the pull request (general comments,
inline comments on specific lines, or a review) and include a line that starts with `/revise`,
or submit your review with "Request changes". Within about ten minutes the runner checks out the
pull request's branch and runs the agent on every comment made since the last revision. It
pushes to the same branch, so the same pull request updates and its checks rerun. The agent
appends a `## Revision N` section to its report saying how it handled each comment, and the
runner posts that section as a comment. Only comments from people with write access count.

## Committed PR change table

Agent PRs require `task-diff-gate`. The agent reviews the complete PR diff, including deleted lines, and the runner commits the PR's own table at `.github/change-tables/<branch>.md` (the branch name without `agent-work/`), so open PRs never edit the same table file. PRs opened before 2026-12-03 may still carry the older shared `.github/CHANGE_TABLE.md`, which the gate keeps reading for them. The table lists the file, old or new changed line ranges, what changed, and a brief explanation. Related lines can share an explanation. Binary outputs, mode changes and other file metadata have file-level rows; renames cover both the old and new paths.

CI checks every added and deleted line and file-level change against the committed table. Row fingerprints bind the exact changed content; a diff fingerprint and base commit detect stale tables. Missing, duplicate, invented or unchanged lines, empty explanations, and stale fingerprints fail. Change tables are the only excluded files, which avoids self-documentation; the gate reads only this PR's own table and ignores tables earlier PRs merged to main. Adding the table commit does not change the diff fingerprint. Refresh it when the base or substantive diff changes. The runner handles initial publication, revisions, repairs and canonical file syncs, and reuses explanations for unchanged diff units.

A brief explanation may justify a reasonable supporting edit. No exact task quotation or necessity proof is required per change. Human reviewers judge the quality and relevance of explanations. Existing tests, artifact provenance checks and decision protections continue separately. This table does not certify that a claimed test was run.

The workflow reads trusted default-branch validator code, Git objects and API responses. It executes no PR code. Human-authored PRs outside agent branches retain the usual human review process. During rollout, repositories on the older validator still use the legacy comments until their upgrade merges.

## Separate preservation and decision protections

Explicit task and revision preservation instructions need machine-readable rules in an authorized task or human comment. Unencoded preservation clauses block the check. For example, a task containing `Do not overwrite existing files.` can include this rule.

```diff-preserve
[{"quote":"Do not overwrite existing files.","kind":"existing"}]
```

A `path` rule uses `paths` containing repository-relative glob patterns. A `text` rule also supplies `text`, the exact protected passage. Rules in a later human comment can set `source` to the original `task:agent-work/filename.md` and quote that instruction. The validator checks path changes and exact text preservation. Existing decision text requires explicit authorization naming the decision ID before it can change. Existing decision commands also continue to run in the project's labcheck/runner. Decision entries without executable predicates require human review of their substantive implications.

An authorized revision can release a specific protected path. The original rule remains in force for other paths. Put a `release` rule in a later human comment, name the original `source` and `quote`, list the released `paths`, and give `authorization` as an exact quote from that human comment. A task or agent report cannot authorize a release.

```json
{"source":"task:agent-work/analysis.md","quote":"Do not overwrite existing files.","kind":"release","paths":["results/timing.csv"],"authorization":"Allow correcting results/timing.csv."}
```

Put this JSON inside a `diff-preserve` list in the comment that says `Allow correcting results/timing.csv.`. Copy source keys exactly from the gate failure or ledger. Revision keys include the feedback ID and creation time so an earlier release cannot cancel a later preservation instruction.
