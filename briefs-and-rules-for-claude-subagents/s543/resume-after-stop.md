# s543 -- HAND-OVER at the session's end (2026-11-29 00:1x; the USER ended the session) -- NEXT ACTION for the next reviewing session

Nothing runs (verify: `pgrep -af 'sbcl|prove|sweep|run-perl-suite'`, `cat ~/pcl-agent-scratch/s513/HEAVY.holder*`; the
queue's last lines are the stop).  Main = `origin/main` = CODE **MAIN-READY-121 `9f1d8de6`** (s543y, generation v2-17400) +
record commits; CI green on the merge push `9b762281`.  Numbers = CLAUDE.md "Test Status".  The night in order:
`s543/PAUSE-s543.md`, the sections from "2026-11-28 20:3x" on; the session log's s543 section has the OOM stop and the
merge.  The previous hand-over (two stopped batches, both merged since): `git show f85acf71:briefs-and-rules-for-claude-subagents/s543/resume-after-stop.md`.

## 1. THE FIRST WORK: task #5740, its step 1 -- the reviewing session's own, before any NEW fix batch

At the session's end the USER observed that the fix batches find at least as many bugs as they fix, and said what is at
stake: without a way out of the stream of bugs and small incompatibilities the project will have to be given up soon
(memory `project_bug_mountain_review_5740`).  **#5740** asks whether PCL's patch FAMILIES are each the shadow of one
simple mechanism in perl's own implementation (hints at eval, the lexer's expect state, per-value flags, context, the
match scope, the save stack) that could be ported as ONE rule.  Its step 1 is a COUNT, not a design: over the fix batches
s543g .. s543aa, found per fixed (ordinary and rare apart), and every fix and every filed neighbour classified by perl
mechanism.  Report the numbers to the USER as they are -- "no mechanism collects more than a handful" is a legal result
and closes the task.  **No NEW fix batch (s543ab included) is launched before that report.**  Finishing the three stopped
batches below is not new work and runs beside step 1.

Tonight's data points for step 1: s543y five fixed, eight filed (ordinary 27 -> 22, rare 62 -> 69); s543z seven members,
its filed list in its STOP.md; s543aa seven members + four filed (#5700-#5703, all rare); s543ac found a regression of
s543n (#5680).

## 2. THE USER's standing words
(1) **The default is TWO subtasks at a time; another number holds for the session it is given in** (2026-11-28 evening:
at most three, after four had been running when the box went down).
(2) **THE PROBE RULE is a bullet of `s473/COMMON.md` now**: every perl / PCL run of a probe file through
`~/pcl-agent-scratch/s513/probe.sh`.  The 18:59 kill was ONE unfenced probe (`$a[time] = 1` under real perl, 10.5 GB),
not the batch count.  Name the rule in every launch message.
(3) Everything else as in `s543/PAUSE-s543.md` and memory (the subset freeze, ordinary-or-rare, correctness over a fix's
cost, push at the reviewing session's discretion, read the CI run of a merge push before the next merge).

## 3. THREE STOPPED BATCHES (all `STOPPED ON ORDER`, trees clean, each rebased onto `9b762281`; resume each IN ITS WORKTREE)

| label | worktree (under `.claude/worktrees/`) | HEAD | generation | state | owed |
|---|---|---|---|---|---|
| **s543z** (runtime and shim singles) | `agent-aaf7e86a5ee64a867` | `c965a2e0`, 19 commits over `9b762281` | v2-17500 | ALL seven members done; every bar valid on the rebased tree: full gate 382 files / 12,667 rows PASS, sweep 18,826 GATE clean, **ROSETTA 606 -> 614 of 650**, EVERYDAY 116 -> 116, wide A/B RCDIFF 0 | ONE exclusive bench leg (`legs/bench.sh`), its sentence in the session log, `everyday --record` LAST, MERGE-READY |
| **s543aa** (expression and lowering singles) | `agent-aa6afae8314abc650` | `ea1f40c6`, 10 commits over `9b762281` | v2-17600 | ALL seven members done + WIP 8 (a neighbour fix, #5703, in its own commit: droppable) + WIP 9 (three gate files; it lowers v1's valued tail as inherit, not void: A REVIEW POINT); full gate 381 / 12,674 PASS and sweep 18,821 on `3e152fae` | STOP.md "OWED, IN ORDER": corpus-diff final, gate-set scan, ROSETTA after, wide A/B final (must show what WIP 9 moved), companion base and tree, then EVERYDAY, bench, `--record`; the records |
| **s543ac** (THE ROUND on -120) | `agent-a32c0ef97ef649354`; round directory `~/pcl-agent-scratch/s543/round3` | `eedae5ba` on `9b762281` | none | the BOARD is done and committed (672 PASS / 133 PARTIAL / 24 FAIL / 67 SKIP of 896, 109,289 ok / 1,138 not ok; every row a cause); the companion `--all --quick` ran to its END (132 OK / 102 XDIFF of 528; seven movers attributed and committed) | the FULL companion with stamps (the run of 00:00 was killed: VOID; **delete `round3/full-tree` and re-extract it from `70ff2cc9` first**), the STATUS.md companion row, the full gate; then its numbers into CLAUDE.md "Test Status" |

**Merge order: s543z FIRST (= MAIN-READY-122), then s543aa rebased onto the merged main** (its last program, Rosetta 1093,
waits on s543z's #5511; it keeps v2-17600 and regenerates the three artifacts), s543ac's baselines and records whenever
its full companion is in (it measures -120 throughout; main's edits stand where a row of -121 or -122 meets one of its).
Resume by a start message in the shape of `s543/resume-1128b.md` (worktree, sha, "read COMMON.md's probe rule, your
STOP.md, your brief"); model `opus` pinned, `MODEL.txt` appended.  Two at a time: s543z and s543aa first (their exclusive
legs one at a time), s543ac's full companion when the box is quiet.

At each merge, the list of `PAUSE-s543.md` "2026-11-28 16:5x": review probes perl -> main -> its tree (through
`probe.sh`; not while an exclusive leg holds the box), fast-forward, `review/merge-gate.sh <N>` through `heavy.sh`, the
records (`review/apply-status-121.pl` and `records-121.pl` are tonight's shape), CLOSE-WITH-ROWS **after grepping the
cause columns of `baselines/*.tsv` for the task's key** (five companion rows were still keyed on #1494 at -121),
push, the CI run, "main is now <sha>" to the others.

## 4. After the three
`s543/s543ab-prompt.md` (the scoping singles, v2-17700, IDs 5720-5739; its gate is the full sweep) is written and NOT
launched -- see section 1.  Then the plan's step 5: the fresh sample, fetched and run ONCE (`docs/rosetta-plan.md`).

## 5. Open with the USER (flagged, unanswered)
* #5646: `/\bWORD\b/` on ASCII text +24.4 % since s543y (kept by the s536 rule; the suspect is named, not measured).
* `[[:alpha:]]` on an undecoded high byte matches since s543y, as `\w` always did (ir-spec 3.2h; perl's /d rule is #2092).
* #5680: a regression of s543n found by the round (rare: a line read through a tied scalar that returns a filehandle
  dies; `op/tie_fetch_count.t` loses 83 rows) -- a candidate for the next runtime batch.
* The older list in memory's STATE line: `\K` / `\b{wb}` / `\g{-N}` ruled IN, the corpus is 650, the flip.t trade-off,
  the 22 programs on a not-supported id, #1876 IN or OUT, the 39 `decision` tasks.

## 6. Housekeeping the next session may meet
* Main's task store holds uncommitted files written by the three stopped batches (their DONE notes and filed tasks): they
  go in with each batch's merge, not before.
* 90-odd agent worktrees are listed by `git worktree list`; only the three above (and their `scratch/*/snap*`, `base`
  extractions) are live.
