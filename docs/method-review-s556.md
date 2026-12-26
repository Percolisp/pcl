# The way of working, reviewed a fourth time (s556)

The fourth review of HOW we work (the first three: `docs/method-review-s545.md`, `-s550.md`, `-s553.md`).  Period:
2026-12-22 (the third review, MAIN-READY-155) to 2026-12-26 (MAIN-READY-190): s553 after the review, s554, s555.

**Section 1 and "What changes" are the reviewing session's judgement.**  **Sections 2 to 12 are the EVIDENCE, collected by a batch of their own (s556w); they hold counts and no judgement.**
Everything is read at `cf1112a50`.  The hand classifications are in `baselines/method-review-s556/` (`found-fixed.tsv`,
`fresh-draws.tsv`, `calendar.tsv`, `merges.tsv`, `slips.tsv`), each with a header saying how a row was decided.  "The
notes" = `briefs-and-rules-for-claude-subagents/sNNN/PAUSE-sNNN.md` and `resume-after-stop.md`.

## 1. The answer

**The loop finds and closes the ordinary bugs as fast as they come.  What it does not have is a number that says
when to stop, and the three things that would give one are the three that slipped again.**  Written by the reviewing
session on the tables below (s556, 2026-12-26).

1. **The work is the right work, and it is getting cheaper to do.**  The fix batches of the period fixed 201 tasks
   and found 165 (0.82 per fixed, 1.09 at the third review); the ordinary part fell from 0.40 to 0.22 found per fixed
   (section 3).  Fifty ordinary silent wrongs were filed in the week and fifty-three closed; four are open, all four
   in batches that run tonight (section 7).  Every worked CPAN sample rose: CPAN-R by 4 distributions, CPAN-D by 11,
   CPAN-X by 12 (section 8).  Seven of eight batches stopped at a session's end were merged by the session that
   resumed them (section 5): the STOP-file protocol works and stays as it is.
2. **Exit criterion 2 does not come nearer for CPAN code, and it does for scripts.**  Five fresh draws were read.  The
   script draw (PWC-FED) showed ONE new cause.  The four CPAN draws showed 53, and the second draw of kind 3, taken
   eleven merges after the first, showed MORE ordinary silent wrongs than the first (5 against 2), not fewer
   (section 4).  "A held-out sample finds no new silent wrong" is one more draw away for kinds 1 and 2, and at this
   rate it is not in sight for kinds 3 to 5: each draw of about a hundred distributions finds two to five.  The
   criterion needs a form per kind, with a RATE for code with dependencies; that wording is the owner's (line 1 of
   the list, its D2: "what expect means").
3. **The two numbers taken at every merge have stopped steering.**  EVERYDAY stands at 116 of 122 for 88 merges and
   Rosetta at 627 of 650 for 35 (section 8).  They are guards now, and good ones; but CLAUDE.md still calls the first
   "the number the project steers by", and nothing the project moved in this period shows in it.  What moved was
   measured two or three times in 35 merges.
4. **The round is the only net under CPAN code, and it hangs fifteen merges below the trapeze.**  Three regressions
   passed every per-batch bar and the merge gate and were found by the round's samples (#7740 #7741 #7742); the
   round reported with 5, then 15 merges unrounded, and 17 are unrounded now (section 5).  It takes eighteen hours
   beside a fix train because its legs queue behind the train's.  The board and companion rows were graced in three
   sessions running -- today by me, for the third time, with a reason that was true each time.
5. **A promise without a task is lost: the same finding as the third review, with the same cause.**  Five of that
   review's seventeen promises were not kept and no task holds any of the five; the one promise ABOUT this (4d: a
   review's promise is filed the same day) was itself kept for one item of six (section 2).  The cost numbers
   (tokens, tool calls) are in 0 of 28 merge notes, so "what a fix costs" is again wall time only: a median of 0.83
   hours per fixed task, 5.0 hours per batch (section 6).  The owner's ONE list has 15 lines and was last edited on
   2026-12-23; 35 items wait outside it, in the hand-over note that was to quote it (section 9).
6. **Slips follow the number of agents, and the queue is where they happen.**  Six slips in s554 (about seven agents
   at once), thirty-five in s555 (eleven); thirteen of the forty-one are an exclusive leg or a timing leg spoiled by
   one (section 10).  Three of the classes had a written rule BEFORE the slip (`cd` into a worktree, the gate under
   `nohup`, CI read before the next merge): a rule kept in memory is kept about as often as it is remembered.  The
   reviewing session made the first of them again today, twenty minutes into s556.
7. **A third of what the fix batches closed was rare.**  Of the 201 fixed tasks 64 carry `rare` (40 of them silent
   wrongs), 117 `ordinary` and 20 no frequency (each task's own field, counted from `found-fixed.tsv`), although
   the frozen target counts ordinary ones only; meanwhile the open rare
   silent wrongs went from 133 to 210, because the measuring batches (tables, audits, draws) filed 97 of them
   (section 7).  Both are allowed by the rule -- a rare one is fixed "when a batch is already in the line" and one
   structural batch closes many -- but the records cannot say which of the 64 were which.

How sure.  Points 1, 3, 4 and 5 are counts from the task store, the history files and `git log`.  Point 2 rests on
five draws; CPAN-R2 passed its threshold by one distribution, and two draws of one kind are not a trend -- what is
solid is that no CPAN draw came back clean.  Point 6 compares two sessions; the class counts are a hand reading of
the notes (`slips.tsv`).  Point 7's split is each task's own `frequency` field of today, and twelve of the 34 batches
could not be given one kind.

## 2. What the third review promised

| # | promise (`method-review-s553.md`) | state | commit, file or task |
|---|---|---|---|
| 3a | the census of a kind with closures gets the WALK (stand-ins past each cause) | NOT DONE | rosetta-plan 11g: no stand-in was run; 10h: each failing distribution reduced by hand; no task holds it |
| 3b | a cause is weighed by the closures of the frame that load it | NOT DONE | the 12-25 selection counts rows and distributions of `baselines/*-causes.tsv`; no task holds it |
| 3c | "batches per distribution" recorded for a chain | NOT DONE | no such record after s553; no task holds it |
| 4a | the round and the fresh draw are batches with a place | DONE | s553r, s555z; s553d, s554d, s555c, s555d, s555x |
| 4b | a counter "merges since the round: N" in the status paragraph | PARTLY | not in the paragraph; `tools/review-calendar.pl` (s553k) prints it per row |
| 4c | one fresh draw per worked kind per two sessions | PARTLY | kinds 2 3 4 5 read; kind 1's draw admitted one program (7i) |
| 4d | a promise of a review is filed as a task the same day | PARTLY | #6881 (closed by s554d, `01999d308`); 3a 3b 3c 8b and 9.3 have no task |
| 5 | a rule that guards a resource says what it protects | PARTLY | an exclusive ticket waits 5 minutes (was 20); on 12-25 09:53 a launch rule of this kind idled three agents (section 10) |
| 6 | ONE list of the owner's open decisions; the hand-over quotes it | PARTLY | `docs/plan-post-s433.md` 4, last edited 2026-12-23 (`7f6cc5559`); the s555 hand-over carries its own list (section 9) |
| 8a | a merge note carries tokens, tool calls, wall time | PARTLY | in s553's notes for s553a s553b s553d s553x; in no merge note of s554 or s555 (section 6) |
| 8b | addresses masked at a sample's admission and comparison | NOT DONE | no mask in the sample tools; #6881's closing note does not name it; no task holds it |
| 9.1 | tables kept as generators | DONE | s553t, `tools/closed-set/run-all` |
| 9.2 | a `mechanism` on every task, a cluster gets ONE structural batch | DONE | s553m, `tools/task-triage.pl --mechanisms`; design tasks #7072-#7075 #7300-#7302 #7461 #7670-#7672 |
| 9.3 | the scaling map with DERIVED axes and a baseline of exponents | NOT DONE | named as owed in `s553/resume-after-stop.md`; no task holds it |
| 9.4 | a computed review calendar with a guard | DONE | s553k, `baselines/review-calendar.tsv`, `Pl/t/review-calendar-01.t` |
| 9.5 | every session starts with the calendar and ONE instruments batch | DONE | `session-start.md`; s554i, s555i |
| 9.6 | when much is due the session is a review session with no fix batch | PARTLY | s554 and s555 both declared it; s554 launched s554v and s554f, s555 launched fix batches from 00:46 on the owner's word |

Of 17 promises 5 are DONE, 7 PARTLY and 5 NOT DONE, and no task holds any of those five.
(By: `grep` over the task store, the briefs, `docs/DECIDED.md`, `tools/`; the notes.)

## 3. Found per fixed

| fix batches | fixed | found | per fixed | found ordinary | per fixed | found rare |
|---|---|---|---|---|---|---|
| s543ab .. s548d (third review) | 68 | 42 | 0.62 | 6 | 0.09 | 33 |
| s550a .. s552f (third review) | 57 | 62 | 1.09 | 23 | 0.40 | 38 |
| s552e .. s554f (the batches of s553 and s554, with the three of s552 merged after the third review; -155 .. -167) | 83 | 55 | 0.66 | 22 | 0.27 | 33 |
| s555b .. s555y (-168 .. -190) | 118 | 110 | 0.93 | 23 | 0.19 | 87 |
| review probes, rounds, fresh draws, tables, audits, studies, bench (whole period) | -- | 159 | | 62 | | 97 |

The fix batches of the period fixed 201 tasks and found 165 (0.82), 45 of them ordinary (0.22); with the measuring
batches the period found 324.

By the kind of program the batch worked (a hand reading of the briefs):

| kind | batches | fixed | found | per fixed | found ordinary |
|---|---|---|---|---|---|
| scripts; scripts with input; standalone CPAN alone; CPAN-X alone | 0 | -- | -- | -- | -- |
| CPAN with dependencies | 6 | 40 | 30 | 0.75 | 13 |
| mixed (two or more kinds in one batch) | 12 | 75 | 49 | 0.65 | 13 |
| structural (one answerer, one table, one model) | 8 | 57 | 59 | 1.04 | 11 |
| speed / size | 8 | 29 | 27 | 0.93 | 8 |

By where the FIXED task came from:

| source | fixed | of them ordinary |
|---|---|---|
| a census of CPAN with dependencies | 29 | 21 |
| a census of standalone CPAN | 17 | 13 |
| a census of CPAN-X | 17 | 14 |
| a census of input scripts | 1 | 1 |
| found otherwise in the period | 85 | 49 |
| older | 52 | 19 |

By `mechanism`, the five that found most in the fix batches, and the same mechanisms with every finder:

| mechanism | fixed | found by fix batches | ordinary | found by all |
|---|---|---|---|---|
| place-lowering | 17 | 25 | 4 | 37 |
| builtin-answers | 15 | 11 | 1 | 26 |
| operand-grammar | 16 | 11 | 4 | 19 |
| glob-stash-model | 5 | 10 | 3 | 13 |
| raw-slot-verdict (level with speed: 17 fixed, 9 found) | 15 | 9 | 6 | 17 |

The found-per-fixed count is 0.66 in the s553 / s554 batches and 0.93 in the s555 batches, and the ordinary part is
0.27 and 0.19.

Attribution: 72 tasks have a `found_by` that names no batch ("census", "neighbour probe", "bar", "read"; the list is the
one-liner's output) and were placed by their number's id range; none was left unplaced.  Six fixed tasks have no batch in
`fixed_by` and were placed by their closing note (6485 6704 6983 7267 7268 7640).  Not counted as fixed: tasks closed
as duplicates (16 in the list read).  Five finds of the batches not merged at -190 are not counted.  The labels s555j
k m p v were each used for two batches; the notes record it for s555k only.  One difference from the third review's
file: the mechanism is the task's own field (it was a hand reading).

(`baselines/method-review-s556/found-fixed.tsv`; `tools/where-we-are.pl ratio --root DIR`, DIR a scratch directory whose
`baselines/where-we-are-s553/found-fixed.tsv` is that file, prints 201 fixed / 329 found with the five unmerged.  The table's rows:
`perl -F'\t' -lane 'next if /^#/; $c{$F[2]=~/^s/ ? $F[4] : substr($F[2],0,1)}{$F[1]}++; END { for $g (sort keys %c) { print "$g fixed ", $c{$g}{fixed}//0, " found ", $c{$g}{found}//0 } }' baselines/method-review-s556/found-fixed.tsv`;
the frequency is read from each task.)

## 4. Fresh draws

| draw | kind | run | worked sample | fresh | carry at / pays again at | result | new causes | silent | ordinary silent |
|---|---|---|---|---|---|---|---|---|---|
| CPAN-R2 | 3 | 12-22, -155 | 105 of 135 (77.8 %) | 89 of 127 (70.1 %) | 70 / 55 | carry | 15 | 6 | 2 |
| PWC-Z | 1 | 12-24, -162 | 457 of 472 (96.8 %) | 1 of 1 | 93 / 86 | not readable | 0 | 0 | 0 |
| PWC-FED | 2 | 12-24, -162 | 236 of 242 (97.5 %) | 285 of 298 (95.6 %); unseen programs 119 of 125 (95.2 %) | 93 / 86 | carry | 1 | 1 | 1 |
| CPAN-X2 | 5 | 12-24, -166 | 73 of 100 | 76 of 100 | 67 / 52 | carry | 7 | 2 | 0 |
| CPAN-R3 | 3 | 12-24, -166 | 110 of 135 (81.5 %) | 94 of 128 (73.4 %) | 74 / 62 | between | 16 | 11 | 5 |
| CPAN-D2 | 4 | 12-24, -166 | 56 of 94 (59.6 %) | 55 of 93 (59.1 %) | 55 / 45 | carry | 15 | 5 | 4 |

Of six draws four passed the threshold written before the run, one fell between the two and one admitted a single
program; the five readable ones filed 54 tasks, 12 of them ordinary silent wrongs, and four of the five filed at least one.
CPAN-R2's pass is by one distribution (70 % of 127 is 88.9).  The silent and ordinary marks are the tasks' own of today:
#7402 was classed rare at the draw and ordinary on 12-26, and #6970 (R2) was a new task under a cause already keyed.
CPAN-X itself (62 of 100, 12-22) was the FIRST draw of kind 5 and has no worked sample before it.
Two samples of kind 3 drawn at -155 and -166 read 70.1 % and 73.4 %.
(`baselines/method-review-s556/fresh-draws.tsv`; `docs/rosetta-plan.md` 7i 8j 9l 9m 10h 11g; the task files.)

## 5. Steps without a merge

| round | board, closed sets, companion measured on | samples measured on | launched | merged | main when it reported | merges unrounded then |
|---|---|---|---|---|---|---|
| s553r | -162 (`a73a4de95`) | -166 (six) | 12-23 08:15, stopped twice | 12-25 03:38 | -167 | 5 |
| s555z | -173 (`0862bb6c9`) | -179 (nine; CPAN-D on -173) | 12-25 06:35 | 12-26 01:02 | -188 | 15 |
| now | -173 | -179 | -- | -- | -190 | 17 |

| calendar rows | served | graced | state at -190 |
|---|---|---|---|
| round-board, round-companion-quick, round-companion-full | 2 each | 5 each | DUE, 17 of 4 merges |
| round-bench | 1 | 2 | DUE, 14 of 4 |
| sample-pwc, -pwcin, -cpanr | by history | 4 each | DUE, 11 of 4 |
| sample-cpanrb, -cpanx | by history | 4 each | DUE, 11 of 4 |
| sample-cpand | by history | 3 | DUE, 17 of 4 |
| sample-pwcfed, -cpanrc, -cpandb, -cpanxb (rows since 12-24 / 12-25) | by history | 2 each | DUE, 11 of 4 |
| closed-sets-whole | by history | 4 | DUE, 17 of 4 |
| closed-sets-quick | 3 | 1 | DUE, 1 of 1 session |
| soak | 0 | 2 | DUE, 12,127 of 4,000 lines |
| fresh-draw-scripts, -input | 1 each | 1 each | ok |
| fresh-draw-cpanr, -cpand, -cpanx | 1 each | 0 | ok |
| parser-review, task-sweep, not-supported-audit | 1 each | 0 | ok |
| scaling-map | 1 | 0 | DUE, 2 of 2 sessions |
| mechanism-read | 3 | 0 | DUE, 1 of 1 session |
| mechanism-cluster | computed | 0 | DUE, 4 of 1 |
| worktree-cleanup | 2 | 0 | DUE, 1 of 1 session |
| ppi-upstream, ci-read | 3 each | 0 | ok |
| method-review | 0 | 0 | DUE, 3 of 3 (this review) |
| speed-real-programs | 0 | 0 | SOON, 33,601 of 35,000 lines |
| codegen-review, runtime-review | 0 | 0 | ok |
| merge-rosetta, merge-everyday | at every merge | 0 | ok |

Nineteen rows were graced, 57 times in all (the 12-23 01:48 and 02:27 writings counted once); the board and the two
companion rows carried a grace in each of the sessions s554, s555 and s556.  The tool prints `22 due, 1 soon of 37`; the session starts read 22
due of 33 (s554), 23 of 34 (s555), 24 of 37 (s556).  A row stood at twice its threshold, which turns the guard red,
five times: at -166, at s555's first minute (12 rows), at -178, at -184 and at s556's first minute (16 rows).
"By history" = the row dates itself from the sample's history file, so `served` is not in the calendar.

| session end | batches stopped | resumed | merged after the resume |
|---|---|---|---|
| s553 -> s554 | 5 (and s553q, not launched) | 12-24 02:56 | s553e's rows 0.1 h; s553g 1.5 h; s553i 5.0 h; s553h 5.3 h; s553r not in s554: stopped again |
| s554 -> s555 | 3 | 12-24 about 21:36 | s554i within the hour; s554f 5.8 h; s553r 6.0 h |
| s555 -> s556 | 6 | two at 12-26 20:39 | none at `cf1112a50` |

Of the eight resumes before s556 seven ended in a merge in the session that resumed, after 0.1 to 6.0 hours.
(`git log -p -- baselines/review-calendar.tsv`, counted in `baselines/method-review-s556/calendar.tsv`;
`tools/review-calendar.pl`; the notes.)

## 6. What a fix costs

Wall time = the launch in the notes to the records commit; for a batch stopped at a session's end, from its resume.

| batch (merge) | wall h | fixed | h per fixed | | batch (merge) | wall h | fixed | h per fixed |
|---|---|---|---|---|---|---|---|---|
| s553g (-163) * | 1.4 | 7 | 0.21 | | s555s (-176) | 3.5 | 6 | 0.59 |
| s553i (-164) * | 5.0 | 10 | 0.50 | | s555b (-177) | 2.9 | 15 | 0.19 |
| s553h (-165) * | 5.3 | 11 | 0.48 | | s555w (-178) | 5.8 | 11 | 0.53 |
| s554v (-166) | 3.4 | 4 | 0.85 | | s555y (-179) | 5.3 | 9 | 0.59 |
| s554f (-167) * | 5.8 | 6 | 0.97 | | s555j2 (-180 -186) | 7.8 | 5 | 1.55 |
| s555g (-168) | 4.6 | 4 | 1.15 | | s555ab (-181 -183) | 3.1 | 4 | 0.77 |
| s555h (-169) | 4.9 | 5 | 0.97 | | s555o (-182) | 4.7 | 6 | 0.78 |
| s555l (-170) | 4.1 | 4 | 1.02 | | s555m2 (-184) | 5.7 | 3 | 1.89 |
| s555j1 (-171) | 4.8 | 3 | 1.61 | | s555ad (-185) | 1.2 | 2 | 0.61 |
| s555f (-172) | 5.3 | 6 | 0.88 | | s555k2 (-187) | 7.6 | 2 | 3.82 |
| s555k1 (-173) | 5.0 | 7 | 0.71 | | s555p2 (-188) | 8.3 | 6 | 1.38 |
| s555r (-174) | 2.0 | 3 | 0.67 | | s555ac (-189) | 5.5 | 4 | 1.37 |
| s555m1 (-175) | 7.3 | 9 | 0.81 | | s555v2 (-190) | 7.5 | 4 | 1.88 |

\* the last stretch, after a resume.

Over 26 batches (28 merges, 156 fixed tasks) the median is 0.83 hours of wall per fixed task and 5.0 hours per batch; the
sum is 127.8 batch-hours, 0.82 per task.  The three longest are s555p2 (8.3 h), s555j2 (7.8 h) and s555k2 (7.6 h); the three
largest per fixed task are s555k2 (3.82 h, 2 tasks), s555m2 (1.89 h, 3) and s555v2 (1.88 h, 4), each from fewer than ten
tasks.  The batches ran beside each other (section 11) and wait for the merge train inside this time.

**Tokens and tool calls: 0 of 28 merge notes of s554 and s555 give them.**  The s553 notes do for four batches, merged or
not: s553a 240,824 tokens / 133 calls (its last stretch), s553b 333,251 tokens / about 6 h, s553d 231,400 / 110 calls / about 3 h 40,
s553x 192,633 / 134 calls / about 4 h.  s553a fixed 4 tasks and s553b 6 (60,206, without its first stretch, and 55,542 tokens per task).

- NOT MEASURABLE FROM THE RECORDS: tokens and tool calls per batch in s554 and s555, and this would decide it: the
  launcher's three numbers copied into the merge note when an agent reports.
- NOT MEASURABLE FROM THE RECORDS: how much of the wall time was waiting for the queue or for the merge train, and this
  would decide it: `heavy.sh`'s ticket and slot times summed per label.

(`baselines/method-review-s556/merges.tsv`; `git log --format='%h %ad %s' --date=format:'%m-%d %H:%M' main | grep MAIN-READY`;
`grep -i 'tokens\|tool calls' briefs-and-rules-for-claude-subagents/s55[345]/PAUSE-*.md`.)

## 7. The exit criteria of the frozen target

| criterion (`docs/supported-subset.md` 5) | second review | third review | now |
|---|---|---|---|
| 1. no ordinary silent wrong in scope | 6 | 5 | 4 (#7402 #7562 #7563 #8230); rare 134 -> 210 |
| 2. a held-out sample finds no new silent wrong | not met | not met | 5 readable draws, each filed a new silent wrong; CPAN-X2 alone no ordinary one |
| 3. the soak test | never run | run; met by the proposed wording | written as MET (s551c); main failed point 3 with a per-request route (s553a, 23 MB a minute) and passes since -157 on ten-minute legs; the soak row is at 12,127 of 4,000 changed lines |
| 4. open heap-exhaustion tasks | 6 | 5 | 9 open IN tasks: #935 #4322 #4643 #4904 #5083 #5518 #6760 #7992 #8340 |
| 5. the everyday battery | 116 of 122 | 116 of 122, unmoved for 54 merges | 116 of 122, unmoved for 88 merges |

`tools/task-triage.pl`: `TRIAGE: 1115 open -- in 800, out 126, tooling 153, decision 36, untriaged 0`; `IN and marked
silent wrong, ORDINARY code (exit criterion 1): 4`; `rare spelling (known divergences, not counted): 210`.
`tools/where-we-are.pl bugflow`, by week:

| week ending | all filed | all closed | ordinary silent filed / closed / open | rare silent filed / closed / open |
|---|---|---|---|---|
| 12-13 | 43 | 56 | 7 / 23 / 5 | 9 / 0 / 118 |
| 12-20 | 121 | 31 | 11 / 9 / 7 | 16 / 1 / 133 |
| 12-27 | 347 | 240 | 50 / 53 / 4 | 134 / 57 / 210 |

In the period's week 50 ordinary silent wrongs were filed and 53 closed (open 7 -> 4), and 134 rare ones filed and 57
closed (open 133 -> 210).  Criterion 4's list is the open IN tasks of mechanism `size-limits` whose subject names the
heap, with #4904, which `supported-subset.md` names; how the third review picked its 5 is not recorded, so the two counts are not one series.
- NOT MEASURABLE FROM THE RECORDS: whether criterion 3 holds at -190, and this would decide it: one hour of
  `tools/soak.pl` on a quiet box.

## 8. The steering series, -155 to -190

| series | -155 | -190 | merges that moved it |
|---|---|---|---|
| gate rows | 13,187 | 13,646 | 33 |
| sweep, rows passing | 18,842 | 18,851 | 5 (-163 -164 -174 -175 -178; one of them down) |
| EVERYDAY | 116 of 122 | 116 of 122 | 0 |
| Rosetta | 627 of 650 | 627 of 650 | 0 |
| PWC-A | 457 of 472 | 458 of 472 | 2 readings (460 at -166, 458 at -179) |
| PWC-IN | 236 of 242 | 237 of 242 | 1 reading |
| PWC-FED (first run on -162) | 285 of 298 | 290 of 298 | 1 reading |
| CPAN-R, distributions (files) | 105 of 135 (360) | 109 of 135 (367) | 2 readings (110 at -166, 109 at -179) |
| CPAN-R2 (first run on -155) | 89 of 127 | 95 of 127 | 2 readings |
| CPAN-R3 (first run on -166) | 94 of 128 | 98 of 128 | 1 reading |
| CPAN-D, distributions (files) | 49 of 94 (230) | 60 of 94 (266) | 3 readings (50 at -159, 56 at -160, 60 at -173) |
| CPAN-D2 (first run on -166) | 55 of 93 | 63 of 93 | 1 reading |
| CPAN-X (first run on -155) | 62 of 100 | 74 of 100 | 2 readings |
| CPAN-X2 (first run on -166) | 76 of 100 | 73 of 100 (81 with the files that time out only under load) | 1 reading |
| CPAN board, files passing | 733 of 967 (on -144) | 745 of 967 (on -173) | 2 readings (701 on -162) |
| companion quick, OK files | 135 of 528 (on -144) | 151 of 528 (on -173) | 2 readings |
| closed sets, cells equal | 8,472 of 9,567 | 8,651 of 9,567 (10,796 cells since -188) | 2 readings |

EVERYDAY and Rosetta, the two run at every merge, did not move in the 35 merges; every worked CPAN sample moved up by 4
(CPAN-R), 11 (CPAN-D) and 12 (CPAN-X) distributions, and PWC-A by 1 program.
The sample and round rows move when they are MEASURED, so a reading is not a merge.
Disagreements in the records: the gate at -155 is 13,187 rows in `docs/claude-md/HISTORY.md` and 13,180 in that merge's note; the
instrument's `series` has no row for -169 and -170 (merged in one records commit with -171), sorts -190 before -187
(by date, so `slopes` ends at -189), reads no silent-wrong count after -154 (the paragraph's wording changed), and does
not know the samples drawn since s553.
(`tools/where-we-are.pl series` and `slopes`; `baselines/rosetta-history.tsv`; `docs/rosetta-plan.md`; CLAUDE.md "Test Status".)

## 9. The owner's list

`docs/plan-post-s433.md` 4, "THE ONE LIST": **15 lines now, 15 at the third review**; 1 answered in the period and still
standing, 0 added, 0 removed.  Its only edit since 12-22 is line 5 (12-23, `7f6cc5559`).

| line | answered in the period | where the answer is |
|---|---|---|
| 2, the code generator's small scaling fixes as one batch | yes, 12-23 00:04: released; merged as -162 | the s553 notes; `docs/DECIDED.md` "## s553c (2026-12-23, Opus agent) -- the code generator's small scaling fixes" |

Answers the owner gave in the period to questions that were never on the list: Test::More as shape B (#7671; DECIDED "s555
(2026-12-25, the owner)"), a flag for ugly code made for a temporary SBCL bug (DECIDED, the same day), the heap sized
from the machine (#5518; the s555 notes), the periodic reviews run inside a session (DECIDED s553).

The oldest five lines, by the oldest task or document a line names (every line itself is 4 days old, 2026-12-22):

| line | its oldest item | age in days at 2026-12-26 |
|---|---|---|
| 14, the proposed-OUT families and the model questions (36 tasks) | #433 #437 #438 #463, 2026-08-22 | 126 |
| 13, `:lvalue` subs, integral floats | #930, 2026-09-01 | 116 |
| 8, CI has no macOS leg | #2196, 2026-09-21 | 96 |
| 10, the README proposal | #5807, 2026-12-01 | 25 |
| 15, from the first method review | `docs/method-review-s545.md`, 2026-12-02 | 24 |

Questions in the s555 hand-over ("For the owner, nothing approved") that are NOT in the list:
- asked and unanswered: #7402 (one more member), a call frame for every anonymous sub (#233), the machine heap's cap (16 or 8 GB);
- held by the no-new-batches word: #7742 #7743 #8331 #8143 #8330 #5063 #6742 / #8020 #8209;
- the hand-over's "older list": #2191 #860 #6998 #7072 #7300 #7302 #7461 #7670 #7306 #7370 #7355 #2610 #7460 #6710 #6744 #5778
  #7701 #1389 #7992 #1050 #7672, the re-labels of s555t, and the `p-chain` decisions beyond #6760 (line 3).

That is 3 asked, 9 held tasks and 23 older items outside the list, against 15 lines in it (line 14 covers #233 and #1050 by
its family without naming them; #860 is closed).
(`git log -p -- docs/plan-post-s433.md`; `s555/resume-after-stop.md` lines 71-86; `created` in the task files.)

## 10. Slips

| class | s554 | s555 | what it was | recorded cost |
|---|---|---|---|---|
| an exclusive leg, or a run beside one | 1 | 6 | s554f, s555d; tickets of s554f, s555j, s555y, s555ab, s555ac | 12, 24 and 26 min of a blocked queue, seven legs held from 01:36 to 02:0x, two builds 25 min |
| a timing leg spoiled or void | 0 | 6 | s553q twice, s555y, s555aa, s555ac, the heap table | blocks and legs re-run; a slot for 95 min |
| a merge or push before CI was read, or a calendar row past twice | 1 | 4 | -166; s555c's push; -178; -184; -185 and -186 | one grace each for two rows |
| a brief or a rule told wrong | 0 | 5 | SHARED-BOX not cited; "no run while a leg waits"; the generation rule; a skipped full gate; labels used twice | three agents idle; one more merge gate |
| a record wrong or late | 2 | 2 | a brief cut to a paragraph; no worktree cleanup; guessed row counts; a dirty tree in a recorded run | one history row by hand |
| something read wrong | 0 | 4 | perl 5.40.3 against the binary; the SBCL rule; #7993's proof; relayed messages | ten minutes; one flag |
| `cd` into an agent's worktree | 1 | 2 | the shell stays there | about 3 h once |
| commands chained around rebase / fast-forward / push | 0 | 3 | a failed step did not stop the next | -- |
| an agent hung | 0 | 1 | s555m, twice in one night | 4 h 28 min |
| a regression that passed every per-batch instrument | 0 | 1 | #7740 (-178), #7741 (-176), #7742 (-178); the round's samples found them | three tasks |
| the merge gate under `nohup` | 1 | 0 | | a restart |
| the box | 0 | 1 | a group-writable cache directory | three batches met it |

41 slips are recorded, 6 in s554 and 35 in s555; eight classes hold three or more, and four of the classes occur in both sessions.
Each slip with its cost and the rule written after it: `baselines/method-review-s556/slips.tsv`.  A rule that already stood
before the slip: `cd` into a worktree, the gate under `nohup`, reading CI before the next merge (the notes say so).
- NOT MEASURABLE FROM THE RECORDS: the cost of 16 of the 41 (their notes state none), and this would decide it: the minutes
  written beside the slip.

## 11. The box

| session | most agents at once | legs lost to memory | a blocked queue, as the notes state it | waiting the notes state |
|---|---|---|---|---|
| s553 (after the review) | 10 (12-23 00:42) | none stated | -- | 12 min idle box (19:05-19:18), about 23 min (s552h's warm-up), 60 min then given up (s553x's gate), 22 min (a merge gate) |
| s554 | not stated; launches minus reports give 7 | none stated | -- | none stated |
| s555 | 11 (session log) | none; two kills at 01:24-01:25 were rows made to die at 512 MB | 12-25 from 01:36 to 02:0x; 12, 24, 26 min | 25 min (two builds), 4 h 28 min (the hung agent) |

The pieces the notes state sum to 1 h 57 min in s553 and, in s555, to about two hours of queue and
builds plus 4 h 28 min of one hung agent.
The queue went from 4 to 5 bounded slots in s553 and to 6 in s555 (12-25 16:59).
- NOT MEASURABLE FROM THE RECORDS: the hours spent waiting in a session, and this would decide it: the time between each
  leg's ticket and its slot, summed from the queue's log.

(The notes; `docs/session-log.md`, session s555.)

### 11.1 The queue's waiting, measured (#8454, batch s556t, 2026-12-26 23:00)

`tools/queue-waiting.pl` joins the tickets of `HEAVY.queue` (label, kind, clock time, no date) with the START / END lines
of the legs' own logs (slot time, end, date).  A session here is a stretch of the queue file, from the first ticket of
a higher `sNNN` on; s553 is the WHOLE session.  h:mm, summed over the legs.

| session | tickets | no slot time | no end | bounded legs | they waited | median / longest, min | they ran | exclusive legs | they waited | they ran |
|---|---|---|---|---|---|---|---|---|---|---|
| s553 | 177 | 21 | 8 | 150 | 11:54 | 0 / 52 | 55:41 | 6 | 0:40 | 0:32 |
| s554 | 94 | 9 | 2 | 78 | 5:43 | 0 / 52 | 21:45 | 7 | 1:54 | 1:28 |
| s555 | 420 | 24 | 11 | 374 | 54:19 | 3 / 50 | 98:47 | 22 | 5:41 | 4:00 |
| s556, to 23:00 | 40 | 6 | 5 | 34 | 2:52 | 2 / 19 | 7:21 | 0 | 0:00 | 0:00 |
| all | 731 | 60 | 26 | 636 | 74:48 | 1 / 52 | 183:33 | 35 | 8:15 | 6:00 |

| session | the bounded legs' waiting | while an exclusive leg WAITED | while one RAN | neither (the slots were full) | the door shut by a waiter / a runner (clock time) |
|---|---|---|---|---|---|
| s553 | 11:54 | 0:41 | 1:25 | 9:48 | 0:23 / 0:32 |
| s554 | 5:43 | 1:21 | 2:22 | 1:59 | 1:37 / 1:28 |
| s555 | 54:19 | 6:00 | 14:15 | 34:04 | 4:21 / 4:00 |
| s556, to 23:00 | 2:52 | 0:00 | 0:00 | 2:52 | 0:00 / 0:00 |
| all | 74:48 | 8:02 | 18:03 | 48:43 | 6:21 / 6:00 |

The exclusive legs that held the bounded ones longest (minutes; `held` = summed over the legs behind it):

| queued | leg | waited | legs behind, held | ran | legs behind, held |
|---|---|---|---|---|---|
| 12-25 03:48 | s555h-comp (a companion run) | 25 | 6, 78 | 25 | 7, 177 |
| 12-25 01:36 | s555j-bars1 (three companion files at `--jobs 1`: `HEAVY_BOUNDED` would have made it bounded) | 10 | 5, 29 | 22 | 8, 161 |
| 12-25 10:40 | s555w-isa (a timing) | 34 | 7, 125 | 2 | 7, 17 |
| 12-25 10:39 | s553q-merges (a timing) | 20 | 6, 29 | 15 | 7, 96 |
| 12-25 11:49 | s553q-last (a timing) | 20 | 5, 47 | 13 | 5, 64 |
| 12-24 21:41 | s554f-cost (a timing) | 1 | 3, 2 | 20 | 5, 97 |

Every leg and every batch: the tool's tables 3 and 4 (`--legs` for one row per label).  The longest waiting sums of a
batch are s555j 6:21 (it ran 5:57), s555z 4:06 (18:43), s555p 3:35 (3:07) and s555k 3:34 (8:21).

- Eight exclusive tickets have no slot time: withdrawn, killed, or replaced by a bounded one.  The next bounded leg
  began 1 to 32 minutes after them, 1:53 in all: the most they can have shut the door, in no sum above.
- CANNOT BE RECOVERED: the queue file does not name a leg's log, so a leg whose log is gone, or that never got a slot, has
  a ticket only (60 of 731); a leg killed while it ran has no end (26).  A START goes to the latest free ticket
  of its label, so every waiting sum is a lower bound.  A leg's waiting is not its agent's idle time.
- "While an exclusive leg WAITED" is an upper bound of what the waiter cost: some of those legs would have
  waited for a full slot anyway.

**RECOMMENDATION: exclusive legs only in a window of their own, one a session, the door shut once.**  35 exclusive legs that
ran 6:00 stand over 26:05 of the bounded legs' 74:48 of waiting (35 %; 37 % in s555), and they shut the door
longer by waiting (6:21) than by running (6:00).  In s555 that was 22 legs, 16 minutes each in line on average.  The other
65 % is full slots, which no window changes.  The decision is the reviewing session's.

## 12. The next kind-1 fresh draw: the sources

| source of plain scripts | size | drawn | left undrawn |
|---|---|---|---|
| Rosetta Code, commit `1d475861d` | 2,239 Perl files | all of the 650 its static filter and admission allow | 0 of that kind; the other 1,589 were refused by the filter or at admission |
| Weekly Challenge, half A (pin `a0c5b733`) | 9,668 candidates | PWC-A 472; PWC-Z 18 of its kind, 1 admitted; the input scripts PWC-IN 242 and PWC-FED 298 (kind 2) | 4,778 pass the first sample's static filter, 472 are in it and 319 failed admission: 3,987 are behind the cap of five per author |
| Weekly Challenge, half B | 9,647 candidates | 0: counted, never read | all; RESERVED for the exit check |
| the SYNOPSIS of the most-depended-on modules | not counted | never drawn | all (`method-review-s545.md` 8) |
| one-liners and command-line switches (perlrun's examples, cookbook collections) | not counted | never drawn | all (`method-review-s545.md` 8) |

Two sources of plain scripts have been drawn from; the undrawn part of both that is not reserved is the 3,987 programs of
half A by authors who already have five in the sample.
- NOT MEASURABLE FROM THE RECORDS: how many programs the two undrawn sources hold, and this would decide it: one
  extraction pass over each (SYNOPSIS blocks of the frame's most-depended-on modules; perlrun's examples), counted by
  the admission rule.

(`docs/rosetta-plan.md` "What", 7, 7i, 8j.)

## What changes

Every line below has a TASK, filed the day this was written (point 5): a line of a review is not a record.  "Mine,
today" means it is done in s556 and its commit is named in the session notes.

| # | what changes | why (section) | task |
|---|---|---|---|
| 1 | **A sample canary in the merge gate.**  A fixed draw of files that PASS today -- one per passing distribution of CPAN-D, CPAN-R and CPAN-X, by a rule written before the first run, bounded at about ten minutes -- runs confined at every merge beside Rosetta and EVERYDAY; a file that leaves PASS stops the merge.  THE MEASUREMENT FIRST: would the rule have held `IIIF t/magick.t` and the files of #7740 and #7741 at their merges?  If it would not have, the rule is redrawn before anything is built | 4, 5 | #8450 |
| 2 | **The round rolls.**  The next round is launched when the last one merges, on the tip of that hour, instead of when a threshold shows; its legs get a place AHEAD of fix legs in the queue (one priority ticket class in `heavy.sh`).  The lag is then one round's length and not the train's.  A round row is not graced twice running: the second time the train waits | 4, 5 | #8451 |
| 3 | **What a batch costs is written when it reports.**  `baselines/batch-cost.tsv`: label, tokens, tool calls, agent wall time (the launcher's three numbers, from the completion notice), tasks fixed, merge.  A row is added by the reviewing session when the report is read, merged or not.  Started with s556w | 6 | mine, today; #8452 holds the merge helper's check |
| 4 | **THE ONE LIST is rebuilt today** from the hand-over's three lists (3 asked, 9 held, 23 older), and `resume-after-stop.md` from s556 on has no list of its own: it quotes the section's first five lines | 9 | mine, today |
| 5 | **The three rules that stood before their slip become checks.**  `merge-gate.sh` reads the CI run of main's last push and refuses on anything but success, and refuses to start without a terminal; a command that begins with `cd` into `.claude/worktrees/` is refused by a hook of the reviewing session's harness (the owner's word is asked for the hook: it changes the session's settings) | 10 | #8453 |
| 6 | **The queue's waiting is measured before the queue is changed.**  A script sums, per label and per session, the time between each leg's ticket and its slot from `HEAVY.queue`, and the time an exclusive waiter held bounded legs back.  Then ONE decision: exclusive legs in a window of their own, or as today | 6, 10, 11 | #8454 |
| 7 | **Of the five lost promises: two kept, one dropped, two filed.**  The WALK and the closure weight (3a, 3b) become steps of the NEXT census of a kind with closures, written into that brief's template -- not a batch of their own.  "Batches per distribution" (3c) is DROPPED: nobody asked for the record in two reviews.  The address mask at admission (8b) and the scaling map's derived axes (9.3) are filed | 2 | #8455 (3a 3b), #8456 (8b), #8457 (9.3) |
| 8 | **The next fresh draw of kind 1** is from half A of the Weekly Challenge BEHIND the cap of five per author (3,987 programs; at most two more per author; thresholds as PWC-FED's, written before the run).  Half B stays reserved for the exit check.  The one-liners and command-line switches (`-n -p -i -l -a -0`, perlrun's examples) are a KIND no sample has touched: a census of their own, after the draw | 12, 4 | #8458 |
| 9 | **A rare member says why it is in the batch.**  A brief that names a rare task gives one of two reasons beside it: "the same line as #N" or "the structural batch's own piece".  The fix batch's report counts its rare closes under each.  Nothing else about the rule changes | 3, 7 | #8459 |

**For the owner's list** (added to `docs/plan-post-s433.md` section 4 today): exit criterion 2 per kind, with a rate
for code with dependencies (answer point 2); whether CLAUDE.md goes on calling EVERYDAY the steering number, or names
it a guard and steers by the first runs of fresh draws (line 1's D4, now with 88 merges of evidence); the hook of
change 5.

**What does not change:** the sample loop and its order of kinds; the STOP file and the resume in place; the
instruments batch at a session's start; the mechanism field and one design task per flagged cluster; the calendar and
its guard.  And the number of agents is the owner's each session -- this review gives its price (answer point 6), not
a limit.

**The next review** is due at s559 (three sessions).  It reads this table first: a line whose task is open and
untouched is quoted in its answer by number.
