# TEMPLATE -- the per-session INSTRUMENTS BATCH.  Copy to `sNNN/sNNNi-prompt.md`, fill the THREE FIELDS, delete this line and the block below it.

> The fields: `{{LABEL}}` = the batch (`s554i`); `{{IDS}}` = its task ID range; `{{SAMPLE}}` = the ONE sample row the
> calendar says is due, by its slug (`sample-...` or `fresh-draw-...`: the one furthest over its threshold; when the
> round is a batch of this session it has the worked samples, take a fresh draw), or `none`.  A `fresh-draw-...` row
> needs a brief of its own with its thresholds written before the run (`s553/s553d-prompt.md`): then write `none` here
> and launch that.

# {{LABEL}} -- THE INSTRUMENTS OF THIS SESSION (`docs/method-review-s553.md` section 9): run the standing instruments on merged main and report what MOVED, so that the session's fix batches are chosen from measurements.  MEASUREMENT ONLY: nothing under `Pl/`, `cl/`, `lib/`, `vendor/`; no fix.  Task IDs **{{IDS}}**.

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  FIRST ACTION: your exact model id into `$W/scratch/{{LABEL}}/MODEL.txt` (`$W` = your worktree's top; the current Opus as pinned by the launcher; stop only if you are not an Opus model).  Then `git -C "$W" rebase main` (alone, no pipe, check `$?`); **the sha after it is THE ONE SHA every number of this batch is of**, also when main moves.  The rulebook is `briefs-and-rules-for-claude-subagents/s473/COMMON.md` (read it WHOLE) and CLAUDE.md ("Baselines are edited ROW BY ROW").  Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; never `git stash`; you never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Keep `scratch/{{LABEL}}/STOP.md` current after every step.

## What to run, in this order (the cheap ones first: their report can go out while the long ones wait)

| | instrument | how | held against |
|---|---|---|---|
| 1 | the calendar | `tools/review-calendar.pl` | its own thresholds |
| 2 | the mechanism clusters | `tools/task-triage.pl --mechanisms` | the last instruments batch's list of flagged clusters |
| 3 | the everyday battery | `tools/everyday-smoke.pl --jobs 2`, twice after a generation bump (read the second) | `baselines/everyday-baseline.tsv` |
| 4 | the closed-set tables | `tools/closed-set/run-all --quick --jobs 4` | `tools/closed-set/causes-*.tsv` |
| 5 | the scaling map | `tools/scaling-probe.pl --group all`, its table into your scratch | the tables of `docs/scaling-review-s552.md`: an exponent that crossed 1.3, a new CAP |
| 6 | the sample that is due: {{SAMPLE}} | the command in its calendar row; ONE run, CONFINED, a fresh `--outdir`, `--record` from a clean tree | its cause table and its history |

1 and 2 need no slot.  3 to 6 are ONE leg each through `~/pcl-agent-scratch/s513/heavy.sh {{LABEL}}-<name> leg LOG CMD`, started in the background, ONE of yours running or queued at a time; no exclusive leg (a program that times out in 6 is run again ALONE and both results are reported).  An instrument that is not in the tree is a line "not present" in the report, not a reason to stop.  A leg that fails is reported with its log's END line; it is not repeated more than once.

## What to report: ONLY WHAT MOVED

- A row that fails as it did when it was last examined is not read again, not described, not counted by hand (the owner, s550).
- **Each mover** (NEW, FIXED, a changed face, an exponent, a newly flagged cluster, an EMPTY ROW or COLUMN that was not empty) **with its cause**: the task or the `ns-` id that explains it, or the merge that made it (a one-file run on both sides of that merge) -- or the words "cause not known: the cheap measurement that would tell is ...".  Never a guess in the form of a cause.
- An instrument with no mover is ONE line: its steering line and "nothing moved".
- A new cause gets ONE task (not one per row), with the smallest reproducer, `triage`, `frequency` + `frequency_reason`, `found_by: bar`, and `mechanism` when the store has the field.  A new ORDINARY SILENT wrong is said in the report's first lines.

## What this batch never does

No fix, however small.  No baseline re-blessed from a run: a row enters or leaves BY EDIT, one by one, with its cause.  No threshold of the calendar changed.  No probing around a mover (THE PROBE RULE): the neighbours belong to the batch that fixes it.

## Records and bars

The history rows the runs appended and the baseline rows you edited; `docs/session-log.md` `## Session {{LABEL}}` at the top (the steering lines and the movers, under 25 lines); `docs/DECIDED.md` only if something was SETTLED.  For each calendar row you served, the `--done` line READY TO RUN in your report (the reviewing session runs it at the merge).  `prove Pl/t/verdict-register-01.t Pl/t/review-calendar-01.t` and the tool test of every tool whose table you edited; the full gate only if you changed a file other than records and baselines.

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT READY` + why); the model id; THE SHA MEASURED and its generation; new ordinary silent wrongs; per instrument its steering line and its movers with their causes; the clusters newly flagged, each with one line of what the piece is; the calendar's DUE list as printed; the `--done` lines; tasks filed; each leg's END line; what you did not run or could not verify.
