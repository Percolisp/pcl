# The method review of s550: did turning the loop around work, and what does it not reach?

*The second look from above (the first: `docs/method-review-s545.md`, 2026-12-01; the standing order is one every
two or three sessions).  Written by the reviewing session on 2026-12-12 from a read-only measurement study of the
records since the first review's commit `e4372f36`: nine merged batches (MAIN-READY-132 .. -139 and the census of
kind 3), two in flight.  A number marked (D) was counted by the study's own scripts, which are kept with their
outputs under `~/pcl-agent-scratch/s550/meta/` (working material; this document is the record).  The CPAN table's counts and the history
tables' ends were re-counted by the reviewing session against the files and agree.*

## 1. The answer

**Yes, it worked -- and it has shown where it stops.**

1. **The new way finds less noise and fixes more of what real programs meet.**  Fix batches now file 0.28 new
   tasks per task they close (it was 0.80).  Probing next to a fix produced 6 of the 48 tasks filed since (12.5 %;
   it was 42.5 %); the samples' censuses produced 21, or 30 with Moo's.  The ordinary silent wrongs on main went
   from 17 to 6.  No code regression is recorded as having reached main.
2. **A kind converges fast when its failures have a head, and a second sample of nearly the same population tells
   almost nothing.**  The Weekly Challenge sample went from 81.8 % to 96.8 % in three batches.  The input-script
   sample of the same site started at 95 %: twelve failures, and five of its six gains came from a fix made for
   the first sample.  That is a good sign (fixes carry over within a population) and a wasted draw.
3. **CPAN distributions' own tests are a different animal, and the claim "each further kind converges as fast" is
   false for them.**  One surface, PCL's own Test::More, took the sample from 46 % to 67 %.  What is left is 45
   distributions with 36 causes; half of them fail for a cause no other distribution has; and **19 of the 136
   (14 %) fail only for reasons that are on the published list** -- five times the share in the script samples.
   Fixing every in-scope cause would reach about 85 %, not 95 %.  No single listed item holds more than three
   distributions, so re-opening one buys 2 % at most: the floor is breadth, as the first review said of the tail.
4. **Three things the loop does not look at are now the largest unmeasured risks:** size (one generated form over
   64,000 characters refuses real modules: 26 of the 126 remaining CPAN rows; the heap-exhaustion tasks went from
   4 to 6), time (the soak test has never been run, at either review), and modules with dependencies (874 of 1,500
   candidate distributions were refused for a non-core dependency; Moo, Moose and Try::Tiny lead the list).

So: keep the loop, stop steering by a number that no longer moves, state the honest ceiling for CPAN code, and
spend the next effort on the three blind spots rather than on a fifth sample of small scripts.

How sure: points 1 and 2 are counts over the whole record and need no inference.  Point 3 rests on one sample of
136 distributions, read row by row; its ceiling assumes the cause table is right, and one row is unreduced.  Point 4
names what was NOT measured; its sizes come from what the draws refused, which are not shares of one population.

## 2. What the batches bought

In the "filed" column o / r = ordinary / rare.  Rosetta read 626 of 650 and the everyday battery 116 of 122 at every
merge of the period.

| batch | kind of work | closed | filed | what moved |
|---|---|---|---|---|
| s545b | fixes from the Weekly Challenge census | 4 | 4 (2 o) | PWC-A 386 -> 441 |
| s545c | the same, seven small causes | 7 | 0 | PWC-A 441 -> 450 |
| s545d | census of kind 2 (input scripts) + the reducer | 0 | 2 (2 o) | PWC-IN first run 230 of 242 |
| s546a | fixes from the Weekly Challenge census | 4 | 0 | PWC-A 450 -> 457; PWC-IN 230 -> 235 |
| s546b | fixes from kind 2's census (+ one PPI fix) | 3 | 0 | PWC-IN 235 -> 236 |
| s547a | census of kind 3 (CPAN distributions) | 0 | 19 (18 o) | CPAN-R first run 63 of 136 |
| s548b | from the triage list (board rows) | 5 | 2 (1 o) | ordinary silent wrongs down; no sample |
| s548a | from the triage list (board rows) | 5 | 0 | the same; CPAN-R 4 files, 0 distributions |
| s548c | fixes from kind 3's census: Test::More | 8 | 4 | CPAN-R 63 -> 91, files 252 -> 304 of 431 |
| s548d (in flight) | fixes from kind 3's census: the compiler | -- | 1 | not merged |
| s548e (in flight) | Moo's own suite joins the board (a census) | -- | 10 (5 o) | not merged |

Totals (D): 48 tasks filed (28 ordinary, 13 rare, 7 tooling or unmarked), 39 closed.  Seven of the nine merged
batches followed the sample loop; the two that did not closed ten tasks from the triage list and moved no sample
number.  Of 20 census causes fixed, 9 broke two or more programs and 11 broke one: the "two or more" rule was bent
for cheap fixes, mostly in one batch of seven.

## 3. Convergence, kind by kind

| | Rosetta | Weekly Challenge | input scripts | CPAN distributions |
|---|---|---|---|---|
| first run | 547 of 650 (84.2 %) | 386 of 472 (81.8 %) | 230 of 242 (95.0 %) | 63 of 136 (46.3 %) |
| now | 626 (96.3 %) | 457 (96.8 %) | 236 (97.5 %) | 91 (66.9 %) |
| causes at the census | 50 | 20 | 7 | 40 |
| the top two causes held | 21 % of failures | 69 % | 58 % | 51 % |
| fix batches so far | 9 | 3 | 1 | 1 |
| fix batches per point gained | 0.74 | 0.20 | 2.4 | 0.05 |
| still failing | 24 | 15 | 6 | 45 |
| of those, only for listed reasons | 22 (3.4 % of the sample) | 13 (2.8 %) | 5 (2.1 %) | 19 (14.0 %) |

**What is left in the CPAN sample** (126 rows; 45 distributions):

| class | rows | what |
|---|---|---|
| the language core | 59 | size limits 27 (#6154: 26), the compiler 27 (#6149 8, #6147 5, #2610 5, #6148 4), the runtime 4, an error text 1 |
| PCL's Test::More | 0 | it was 52 rows in 38 distributions at the census |
| the sample's harness | 5 | one cause (#6150) |
| library shims | 13 | `version` 10 (#6145), two others |
| listed, out of scope | 48 | XS 11, compile hints 6, first-run 4, regex code blocks 4, twelve more entries |
| unreduced | 1 | #6156 |

Per distribution: 23 have an in-scope bug, 19 only listed causes, 2 only the harness, 1 unreduced.  The 19 spread
over 15 entries of the list: source filters 3, XS 3, a scalar as an indirect object 2, twelve entries one each.

Shared causes (D): of 108 distinct cause keys over the four tables, five appear in two or more samples, and all
five are listed entries (XS in all four; `given` / `when`; regex code blocks; unbounded integers; `use English`).
No bug's task keys rows in two censuses.  Kind 3's census found 18 new causes and 21 known ones.

## 4. Regressions

None recorded in code.  Five problems were caught before a merge (the full gate twice, a corpus-diff line probed
against perl once, a batch's own measurement twice) and two after, both by CI: a task closed while board rows were
still keyed on it (a records commit; it led to adding task files by name), and one clock row that passed on a
re-run (#5963).  **But the three newest merges have had no round** (the board and the companion suite), and the two
Weekly Challenge samples have not been run since the fourth-newest.  "None recorded" is therefore a statement about
the gate, the sweep, Rosetta and the everyday battery only.

## 5. The exit criteria of the frozen target

| criterion (`docs/supported-subset.md` 5) | at the first review | now |
|---|---|---|
| 1. no ordinary silent wrong in scope | 17 | 6 on main (8 with the tasks of the batches in flight) |
| 2. a held-out sample finds no new silent wrong | not met | not met: kind 3 found 6 new ordinary ones and an endless loop |
| 3. the soak test | never run | never run |
| 4. open heap-exhaustion tasks | 4 | 6 |
| 5. the everyday battery, every failing row out of scope | 116 of 122 | 116 of 122 |

Criterion 1 is being worked and falls.  Criterion 2 cannot be met by sampling new kinds, by construction: each new
kind is chosen to find something.  It can only be met by a FRESH DRAW of a kind already worked -- which the plan
promised and has not taken.  Criteria 3 and 4 have no batch at all, and 4 moved the wrong way.  Criterion 5's
battery has not changed in eleven days and eight code merges: as a steering number it is spent.

## 6. What no sample touches

Ranked by how many programs the draws had to refuse (different populations: the counts are not shares of a whole).

| | kind of program | evidence | what a sample needs |
|---|---|---|---|
| 1 | output that names `$0`, the clock, chance, the pid, files | over 2,600 refusals in the two Weekly Challenge draws; `$0` alone 1,087 | start both sides under one script name; a fixed seed and clock |
| 2 | programs that take arguments or input | 1,802 refused; the "input scripts" sample ran with NO input, and none of its 12 failures is about input | the challenge's own example inputs, fed to both sides |
| 3 | code with non-core dependencies | 874 of 1,500 distributions refused (Moo 102, Moose 96, Test::Exception 89, LWP 80, URI 63, JSON 62, DateTime 58, Try::Tiny 52); Moo's census alone found four new ordinary causes | dependencies installed in the confined tree by a closure rule |
| 4 | large programs and modules | #6154 and #6153 came only from kind 3; every script sample is small | a draw with a size floor |
| 5 | long-running programs | the soak test never run; `DESTROY` at exit only | the soak harness (#2945) |
| 6 | XS | listed; the bridge is parked | pclxs |

## 7. What changes in the way of working (the reviewing session's part)

1. **The sample loop stays.**  A second sample of a population already worked is taken only as the FRESH-DRAW check
   of criterion 2, never as a new kind.
2. **The next kind is code with dependencies**, starting where the refusals are densest and the product's goal
   lies: distributions whose whole dependency closure is pure Perl, Moo's users first (s548e puts Moo itself on
   the board).  The kinds and their order are the reviewing session's by the ruling of 2026-12-02.
3. **Widen the two script samples cheaply before drawing anything else from them**: admit the `$0` programs by
   starting both sides under one name, and feed the input scripts the inputs their challenges give.  That turns
   "kind 2" into what its name says.
4. **One structural batch on size** (#6154, #6153, the heap tasks of criterion 4) **and one run of the soak test**
   are scheduled ahead of further CPAN-R tail fixes: they are exit criteria with nobody on them, and the size cap
   is the largest single cause left in kind 3.
5. **Kind 3's in-scope head is finished first** (s548d in flight; then `version`'s `qv` / `declare` #6145, the
   harness cause #6150, #6148), and then the sample is left at its listed floor.  Its one-off causes are listed or
   filed, not chased.
6. **The round is taken now** on the merged main (three merges without one), with ONE run of each Weekly Challenge
   sample beside it.
7. **Records that the study found missing are kept from here on**: the merge gate appends the history tables (the
   Rosetta and everyday tables stopped on 2026-11-27 and 2026-12-01); a new task says how it was found (a
   `found_by` field: census, neighbour probe, review probe, a bar); the triage count is always taken on main;
   `docs/supported-subset.md` section 5 is corrected (its counts are stale).

## 8. The decisions that are the owner's

1. **The honest target for CPAN code.**  The first review's target reads "ordinary programs of the kinds we have
   sampled work at 95 % or better".  For distributions' own test suites the measured ceiling is about 85 %, and no
   single listed feature moves it by more than 2 %.  Recommended: say so in the target -- 95 % for scripts, "the
   in-scope causes fixed and the rest listed" for CPAN test suites, with the number published as measured -- rather
   than re-open listed features one at a time.
2. **The steering number.**  The everyday battery (set as the number to steer by in s491) has read 116 of 122 since
   before the first review.  Recommended: keep it as a regression check and steer by the table of kinds (section 3),
   whose lowest line shows where the work is.
3. **Order, if the owner sees it differently:** dependencies (item 2 of section 7) before size and soak (item 4),
   or after.  The reviewing session's default is size and soak FIRST, because they are exit criteria and one batch,
   and the dependency sample needs s548e's Moo result before its rule can be written.

## 9. What this review could not measure

* What a fix COSTS per kind in agent time: the records hold batches and tasks, not hours.
* Whether the three newest merges moved the board, the companion suite or the Weekly Challenge samples (item 6).
* How found tasks split by method exactly: the task store has no "found by" field; the split in sections 1 and 2
  is a reading of each task's text.
* The first review's 0.80 was counted per fix, this review's 0.28 per task; the direction is certain, the factor
  is not exact.
* Small disagreements between documents and tables (a cause more or less in three counts) are listed in the
  study's output and change no conclusion.
