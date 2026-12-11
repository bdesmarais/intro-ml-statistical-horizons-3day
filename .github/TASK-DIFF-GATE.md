# Committed PR change table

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
