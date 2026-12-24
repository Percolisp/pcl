# s555i -- THE INSTRUMENTS OF THIS SESSION (`docs/method-review-s553.md` section 9): run the standing instruments on merged main and report what MOVED, so that the session's fix batches are chosen from measurements.  MEASUREMENT ONLY: nothing under `Pl/`, `cl/`, `lib/`, `vendor/`; no fix.  Task IDs **7380-7399**.

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  FIRST ACTION: your exact model id into `$W/scratch/s555i/MODEL.txt` (`$W` = your worktree's top; the current Opus as pinned by the launcher; stop only if you are not an Opus model).  Then `git -C "$W" rebase main` (alone, no pipe, check `$?`); **the sha after it is THE ONE SHA every number of this batch is of**, also when main moves.  The rulebook is `briefs-and-rules-for-claude-subagents/s473/COMMON.md` (read it WHOLE) and CLAUDE.md ("Baselines are edited ROW BY ROW").  Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; never `git stash`; you never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Keep `scratch/s555i/STOP.md` current after every step.

## What to run, in this order (the cheap ones first: their report can go out while the long ones wait)

| | instrument | how | held against |
|---|---|---|---|
| 1 | the calendar | `tools/review-calendar.pl` | its own thresholds |
| 2 | the mechanism clusters | `tools/task-triage.pl --mechanisms` | the last instruments batch's list of flagged clusters |
| 3 | the everyday battery | `tools/everyday-smoke.pl --jobs 2`, twice after a generation bump (read the second) | `baselines/everyday-baseline.tsv` |
| 4 | the closed-set tables | `tools/closed-set/run-all --quick --jobs 4` | `tools/closed-set/causes-*.tsv` |
| 5 | the scaling map | NOT RUN this session: the calendar row is not due (s554i ran all 240 axes on MAIN-READY-163) | - |
| 6 | the held-out corpus and the battery, RECORDED (`merge-rosetta` is due; the round s553r has the six worked samples, the fresh draws are s555c / s555d / s555x) | `tools/rosetta-corpus run --record` and `tools/everyday-smoke.pl --record`, each from a clean tree, a fresh `--outdir` where the tool takes one | `baselines/rosetta-baseline.tsv`, `baselines/everyday-baseline.tsv` and their histories |

1 and 2 need no slot.  3 to 6 are ONE leg each through `~/pcl-agent-scratch/s513/heavy.sh s555i-<name> leg LOG CMD`, started in the background, ONE of yours running or queued at a time; no exclusive leg (a program that times out in 6 is run again ALONE and both results are reported).  An instrument that is not in the tree is a line "not present" in the report, not a reason to stop.  A leg that fails is reported with its log's END line; it is not repeated more than once.

## What to report: ONLY WHAT MOVED

- A row that fails as it did when it was last examined is not read again, not described, not counted by hand (the owner, s550).
- **Each mover** (NEW, FIXED, a changed face, an exponent, a newly flagged cluster, an EMPTY ROW or COLUMN that was not empty) **with its cause**: the task or the `ns-` id that explains it, or the merge that made it (a one-file run on both sides of that merge) -- or the words "cause not known: the cheap measurement that would tell is ...".  Never a guess in the form of a cause.
- An instrument with no mover is ONE line: its steering line and "nothing moved".
- A new cause gets ONE task (not one per row), with the smallest reproducer, `triage`, `frequency` + `frequency_reason`, `found_by: bar`, and `mechanism` when the store has the field.  A new ORDINARY SILENT wrong is said in the report's first lines.

## What this batch never does

No fix, however small.  No baseline re-blessed from a run: a row enters or leaves BY EDIT, one by one, with its cause.  No threshold of the calendar changed.  No probing around a mover (THE PROBE RULE): the neighbours belong to the batch that fixes it.

## Records and bars

The history rows the runs appended and the baseline rows you edited; `docs/session-log.md` `## Session s555i` at the top (the steering lines and the movers, under 25 lines); `docs/DECIDED.md` only if something was SETTLED.  For each calendar row you served, the `--done` line READY TO RUN in your report (the reviewing session runs it at the merge).  `prove Pl/t/verdict-register-01.t Pl/t/review-calendar-01.t` and the tool test of every tool whose table you edited; the full gate only if you changed a file other than records and baselines.

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT READY` + why); the model id; THE SHA MEASURED and its generation; new ordinary silent wrongs; per instrument its steering line and its movers with their causes; the clusters newly flagged, each with one line of what the piece is; the calendar's DUE list as printed; the `--done` lines; tasks filed; each leg's END line; what you did not run or could not verify.

## This session`s particulars

- Main is MAIN-READY-166 (code `91ea2e504`, generation v2-21900; the tip moved by records only).  The merge gate of -166 read EVERYDAY 116 of 122 and ROSETTA 627 of 650, both buckets 0: a number of yours that differs from those is a MOVER to explain (first suspect: load -- run the program again alone), not a new baseline.
- Do not trust the directory you start in: `$W` = the worktree the launcher gave you (`git rev-parse --show-toplevel` in it); every command is `cd "$W" && ...`.  The MAIN checkout `/home/bernt/pcl` is never edited.
- The box (12 GB, 16 cores; rebooted 21:27 on 2026-12-24) is SHARED with the round (s553r: bounded sample runs, three short exclusive ones), s554f (#6903: four exclusive cost legs now, its bars later) and three fresh draws (s555c, s555d, s555x: fetches, perl-only admission, one bounded run each): every leg of yours through `heavy.sh`, bounded, ONE at a time; say the load beside any time you quote; a TIMEOUT is run again alone.  Nothing of yours runs outside `heavy.sh` while an exclusive leg holds the box (`HEAVY.holder`).
- The flagged clusters to hold instrument 2 against: s554i`s section of `docs/session-log.md` (five flagged, each with a design task; `static-import-facts` left the list at 29 open).
- Instrument 4: hold the `--quick` third against s554i`s (2,887 of 3,192, NEW 0) and against the whole run the round recorded on -162 (on the branch `worktree-agent-ad9edf8c9ea52fc1a`, `baselines/closed-sets-history.tsv`).
- Calendar rows this batch serves: `closed-sets-quick`, `mechanism-read`, `merge-rosetta` and `merge-everyday` (both dated by their history rows).
- ALSO, because it costs one bounded leg and nobody else will: **the two confirming measurements s554i left owed to the task owners** -- #7282 timed on both sides of `c7cae15d0`, #7283 with `:frame` stripped (read the two tasks; each measurement goes INTO its task as a note, with the command; no fix).  If either needs more than one leg of twenty minutes, say what it would take and leave it.
