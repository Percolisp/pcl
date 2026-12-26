# s556u -- TWO HYGIENE TASKS OF THE COMPANION SUITE'S RECORDS: the shortfall's class split (#8502) and the rows keyed on closed tasks (#8503).  TOOLING AND BASELINE HYGIENE ONLY: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; no fix of PCL.

You are an EXECUTION agent (the current Opus, `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  **FIRST ACTION:** your exact model id into `$W/scratch/s556u/MODEL.txt`.  `$W` = `git rev-parse --show-toplevel`; it must NOT be `/home/bernt/pcl`; every path you write is under `$W` or `~/.claude/tasks/pcl`.  Then `git -C "$W" rebase main`, alone in its command, status read.  Your task-id range: **8561-8567**.

**WHY THIS BATCH:** the owner asked how much of the failing in perl's own test suite is unsupported features.  The answer could be given for the FAILING rows (about 70 % not supported) and could NOT be given for the rows PCL never produces, because the census and the file-level registrations disagree.  Plan study 6 of the details plan (#8510, `docs/details-plan-s556.md`) ranks perl's own suite as a worklist and needs both records right first.

**READ FIRST:** `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE; tasks #8502 and #8503 WHOLE (each holds its WHAT: they are your rule); `docs/failure-cause-classes.md` ("The grammar", CLOSE-WITH-ROWS); `docs/test-debugging-runbook.md` (FIX vs REGISTER); `docs/claude-md/REFERENCE.md` "WHAT TO RUN WHEN" (baselines are edited ROW BY ROW with the cause, never re-blessed); `tools/cause-census.pl` and `tools/lib/PCLCauses.pm` whole.

## Member 1 -- #8502 (FIRST; records only)

1. THE MEASUREMENT the task names: for the ten `re/uniprops*.t` files and `uni/variables.t`, `uni/fold.t`, which cause text does the census give their SHORTFALL rows, and from which file does it read it?  Write the answer down before changing anything (`scratch/s556u/shortfall.md`).
2. ONE of the two is corrected, and you say which and why: either the census reads the file-level registration (`baselines/perl-suite-expected.tsv`) for a file whose whole shortfall is behind a registered abort, or the registration is stale (`cl/pcl-uniprops.lisp` exists since s52x: can `lib/unicore/TestProp.pl` be run today?  ONE one-file run of `re/uniprops01.t` answers it: `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s556u-uni leg LOG tools/run-perl-suite.pl --jobs 1 re/uniprops01.t`) -- then the rows ARE a bug, the registration leaves by edit and a task is filed in your range with the first failure.
3. Regenerate the table of `docs/STATUS.md` that the census feeds (it says "measured 2026-10-01") from today's baselines, and say in one line under it what the shortfall figure can and cannot be read as.
4. A row in `tools/t/` (or in the census's existing test) that fails on the base: a file registered not-supported at file level whose shortfall the census calls a bug.

## Member 2 -- #8503

1. LIST first (`scratch/s556u/closed-keys.tsv`): every row of `baselines/perl-suite-fails.tsv` (NUL bytes: perl, not grep) whose leading `#N` names a task that is completed / done, or no task file; by task, with the file.
2. Per FILE of that list ONE one-file run (bounded leg, `--jobs 1`; several files in one leg script, one after the other).  A row that now passes LEAVES by edit citing the batch that closed its task; a row that still fails is RE-KEYED to its real cause after you read its diagnostic (an open task that names it, a `NS:<id>` of `docs/not-supported.md`, or a NEW task in your range with the minimal repro, perl's output and PCL's) -- never a guess from the old key, never `UNREDUCED` without the attempt written down.  The file's row TOTAL is quoted before and after.
3. THE GUARD: count what `Pl/t/verdict-register-01.t` would have failed had it refused a key whose task is completed (per baseline file it checks, not only this one); if after your edits that count is 0 for the companion file, switch the check on for it; for another baseline where it is not 0, say the count and file ONE task -- do not widen your batch to the board's tables.
4. The 228 rows keyed on tasks without a `triage` field: triage those TASKS by `docs/supported-subset.md` (the field and a one-line `triage_reason`; nothing else of the task changes; a task you cannot place gets `decision` and its question).
5. The 500-row cap: find where it is applied (`tools/run-perl-suite.pl`?), say so in the baseline's header comment and in the census's output (a line naming the capped files; row-weighted shares understate them).  Do not lift the cap.

## The box

12 GB, 16 cores; beside you several agents and the reviewing session's merge gates.  Everything of yours longer than about ten seconds is a bounded leg: `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s556u-<name> leg LOG SCRIPT`, ONE at a time; read the leg's END line, never poll with `pgrep`.  Companion runs are `--jobs 1`.  NEVER an exclusive leg.

**A batch in flight (s555ae) changes the test harness and will move rows of this same baseline.**  You measure on main as you find it after your rebase; at the end rebase again (alone, no pipe, read `$?`) and resolve `baselines/perl-suite-fails.tsv` ROW BY ROW, never a side whole.

## Bars

`prove Pl/t/verdict-register-01.t Pl/t/license-tag-01.t Pl/t/no-hardcoded-paths-01.t Pl/t/review-calendar-01.t` and the census's own test; `tools/cause-census.pl --markdown` and `--hygiene` quoted BEFORE and AFTER.  No gate beyond those files (nothing a gate measures changes), no sweep.

## Rules that are easy to break

- An agent NEVER sets a task `completed`: write a DONE note and `fixed_by: s556u` into #8502 and #8503 and leave the status.  Tasks are read and written through `~/.claude/tasks/pcl` (`JSON::PP->new->utf8`, a `:raw` handle).
- Perl for all scripting; no `unless`.  No `git stash`.  Never push.  Never `cd` out of your worktree.
- A count is not a finding: every re-keyed row carries the cause you READ.
- `docs/session-log.md`: a short `## Session s556u` section at the top; `docs/DECIDED.md`: one line if a question was settled (which of the two records was wrong).

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + why); model id; member 1: which record was wrong, the split before and after, in three lines; member 2: rows left / re-keyed / new tasks, the guard's count and whether it is on, the cap's place; tasks filed; what you could not do and why.
