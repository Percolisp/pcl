# The way of working, reviewed a third time (s553, 2026-12-22)

The periodic step back (the owner's standing request of s545; the first is `docs/method-review-s545.md`, the second
`docs/method-review-s550.md`).  It asks whether we WORK the right way.  Whether the project is reachable is another
question and has its own document, `docs/where-we-are-s553.md` (#6880); the numbers used here are that document's
tables (`tools/where-we-are.pl`), the task store and the session notes.  Period: 2026-12-12 (the second review) to
2026-12-22; fourteen fix batches merged (s550a .. s552f) and MAIN-READY-138 .. -155.

## 1. The answer

**The loop still finds the right work.  What slipped is everything in it that produces no merge.**

1. **The sample loop kept delivering where a kind has a head**: CPAN-R went from 46.3 % to 77.8 % in seven merges,
   CPAN-D from 40.4 % to 52.1 % in six, and the ordinary silent wrongs stand at 5 with 18 filed and 32 closed in the two weeks (`tools/where-we-are.pl bugflow`, W50 and W51).
2. **Code with dependencies behaves differently from every kind before it, and the loop's rule does not fit it
   yet.**  Since the second review the fix batches fixed 57 tasks and found 62 (1.09 per fixed; 0.62 in the
   batches before), and the ORDINARY part rose from 0.09 found per fixed to 0.40.  The cause is layers: one
   application (Mojolicious) needed seventeen fixes in a row over four batches, and a cause table that records the
   FIRST cause per distribution shows one of them at a time (section 3).
3. **The two steps that check the work were skipped again.**  The fresh draw of a kind already worked was promised at
   the first review, named as the only way to meet exit criterion 2 at the second, and taken only now, ten days on (s553d).
   The round is due every three to four merges and eleven merges are unrounded.  Both lose the box to fix batches
   every time, because both need it alone and neither ends in a merge (section 4).
4. **Three literal rules cost a part of this session**, each corrected the day it showed (section 5), and **the
   decisions that wait for the owner have become a list nobody can read in one place** (section 6).

How sure: point 2's ratios are a hand classification of 128 found tasks (ten rows either way move a ratio by 0.08);
three batches hold 43 of them.  Points 3 and 4 are counts from the notes.

## 2. What the second review promised, and what happened

| section 7 of the second review | state |
|---|---|
| 1. the loop stays; a second draw of a worked population only as the fresh-draw check | the loop stayed; the check was not taken for ten days; launched 2026-12-22 as CPAN-R2 |
| 2. the next kind is code with dependencies | DONE: CPAN-D (s551f), 94 distributions with their closures |
| 3. widen the two script samples (`$0`, the challenges' inputs) | NOT DONE, and no task holds it: it was a line in a review |
| 4. one batch on size, one run of the soak test | DONE and more: the soak ran (criterion 3 met by the proposed wording), three scaling reviews, the thread-local limit (#6704) |
| 5. finish kind 3's in-scope head, then leave it at its floor | DONE: 77.8 %, 16 of its 30 failures listed |
| 6. the round now | taken once (s551r, on -144); eleven merges since |
| 7. the missing records | the merge gate appends the history tables; `found_by` is on 154 of the 172 tasks filed since; the triage count is taken on main |

Two of seven did not happen, and both are steps with no merge at their end.  The one with no task was simply lost.

## 3. Dependency code comes in layers

| fix batches | fixed | found | per fixed | found ordinary | per fixed | found rare |
|---|---|---|---|---|---|---|
| s543ab .. s548d (scripts, kind 3) | 68 | 42 | 0.62 | 6 | 0.09 | 33 |
| s550a .. s552f (kind 3's tail, kind 4, scaling) | 57 | 62 | 1.09 | 23 | 0.40 | 38 |
| review probes and the round, both periods | -- | 24 | | 7 | | 14 |

(`baselines/where-we-are-s553/found-fixed.tsv`; the frequency is each task's own.)

- In CPAN-D 1.43 causes not seen before entered the table per cause that left it; in every script sample the figure
  is 0.09 to 0.50.  A distribution with a closure fails at its first layer, and the fix shows the next.
- The census step reads the first cause of each failing unit.  For scripts that is the whole distance.  For a closure
  it is the first of an unknown number: the table said "Mojolicious: #6634", and the distance was seventeen.
- The selection rule "a cause that breaks two or more units of the sample" undercounts a cause inside a widely
  used dependency: it breaks one unit of the sample and every closure of the frame that loads that dependency.

**What changes:** (a) for a kind with closures the census gets a second step, the WALK: the failing units are run
with stand-ins past each cause until they pass or reach a listed reason, as s552d walked one, so that the table
carries a depth; (b) a cause is weighed by how many closures of the frame load the code it is in (the closure walk
kept that count: `baselines/where-we-are-s553/xs-culprits.tsv` is the same count for XS), not only by its rows in
the sample; (c) "batches per distribution" is recorded for a chain, as it was for Mojolicious.

## 4. The steps without a merge

A fix batch ends in a merge, a number and a line in the status paragraph; a round and a fresh draw end in "nothing
moved", need the box alone for an hour or more, and are the reviewing session's to schedule.  With every place
taken by a fix batch they are postponed at each look, for good local reasons, and after ten days the sum is that
the board, the companion and three samples describe MAIN-READY-144 while main is at -155.

**What changes:**
- **The round and the fresh draw are batches with a place**, written and launched like the others; the reading of
  what moved stays the reviewing session's.
- **A counter in the status paragraph**: "merges since the round: N".  At 4 the next free place goes to the round
  before any fix batch.
- **One fresh draw per worked kind per two sessions**, with its thresholds written in the brief before the run
  (`s553/s553d-prompt.md` is the first).  It, not the worked sample's score, is the number reported for the kind.
- **A change of method that a review promises is filed as a task the day the review is written.**  Section 2's
  lost line is #6881.

## 5. Rules that were followed to the letter and cost time

| what happened on 2026-12-22 | the rule as written | changed to |
|---|---|---|
| an agent stopped itself at its first step: it runs `claude-opus-5-6` and the frame brief requires `-5-5` | a model id | "the current Opus as pinned by the launcher"; an agent stops only if it is not an Opus model |
| the box stood idle for twelve minutes with five agents waiting: an exclusive leg an agent had queued un-asked waited for a quiet box that five agents' light work never gave | an exclusive leg waits up to twenty minutes for load below 2 and blocks every other leg meanwhile | five minutes; an agent queues an exclusive leg only when its brief asks, near its end; a timing compare is one leg that runs both sides |
| a merge's recorded Rosetta run wrote no history row, twice | a recorded run needs a clean tree, and the task store is in the tree | task and memory files are not inputs: `git_state` leaves them out (#6587) |
| three agents stopped at the end of s552 were each resumed by a NEW agent, which first re-read its predecessor's state (one resume had used 318,000 tokens and 47 minutes when its first bars were green) | a stopped agent cannot be continued from a new session | unchanged, but priced: a session that can end with its agents FINISHED should; "stop clean" is the fallback |

The common shape: a brief states a means where it meant an end.  Briefs are read by agents that do what they say.
**What changes:** a rule in a brief that guards a resource (the model, the box, a clean tree) says what it protects
in the same sentence, so that an agent can tell the case it was written for from the one it was not.

## 6. The decisions that wait

Thirty-seven open tasks are marked as the owner's decision; the reviews of s545 and s550 hold seven more, the
hand-over note six, and `docs/where-we-are-s553.md` adds eight today.  The reviewing session works on its own
default for each, which is the agreed way, but the defaults are in five places and the owner cannot answer what is
not in front of them.

**What changes:** ONE list, `docs/plan-post-s433.md` section "Open decisions for the owner": one line each -- the
question, my default, what waits on it -- newest first, a line removed when it is answered (the ruling goes to
`docs/DECIDED.md`).  Tasks and reviews point at it; the hand-over note quotes its first lines and nothing else.

## 7. The exit criteria of the frozen target

| criterion (`docs/supported-subset.md` 5) | second review | now |
|---|---|---|
| 1. no ordinary silent wrong in scope | 6 | 5 on main, all five in two batches in flight; 2 more filed today (#6920 #6921) |
| 2. a held-out sample finds no new silent wrong | not met | not met; the first fresh draw is running |
| 3. the soak test | never run | run; met by the proposed wording, which is the owner's to accept; blind to #6786 and #6791 (in s553a) |
| 4. open heap-exhaustion tasks | 6 | 5 |
| 5. the everyday battery | 116 of 122 | 116 of 122, unmoved for 54 merges |

## 8. What this review could not measure

- **What a fix costs.**  The records still hold batches, not hours.  The launcher reports each agent's tokens, tool
  calls and wall time when it ends; from this session on the merge note of a batch carries those three numbers, so
  the next review has a cost per fixed task.
- **Whether layers are a property of dependency code or of the three batches that hold 43 of the 62 found.**  The
  CPAN-D run after s552h and s552i, and a walk of ten failing distributions, decide it.
- **How much the unrounded eleven merges moved the board and the companion.**  The round decides it.
- **What the admission rule hides.**  Every sample admits a program only if three perl runs agree byte for byte, so
  a program that prints a reference's address is never in one.  #6921, found the day this was written by a batch
  working on `sprintf`'s speed, is the example: `sprintf("%s", $aref)` printed the array's elements (and shifted
  every later argument by one directive) on main, and no sample of 1,600 programs could have shown it.  Decided by:
  masking `0x[0-9a-f]+` on both sides at admission and comparison, as one change of the recipe, and a first run of
  what it admits (with #6881).

## 9. Added 2026-12-23: periodic reviews and analysis, run by themselves INSIDE a session

The owner's question the same night: the project needs periodic reviews and analysis of its parts -- so that a
quadratic cost is caught, and so that the reason behind hundreds of small bugs is fixed instead of the hundreds --
and how can that happen automatically.  The reviewing session's answer, and the owner's one correction to it.

**What the night's bugs say.**  Nearly every bug the two fresh samples found is an empty cell of a small table:
kinds of assignable place x ways of assigning (#6973), `local` forms x assignment operators (#6993), special
hashes x readers of a hash (#6994), prototype kinds x kinds of place (#6982), where a `my` sits x how a variable
is kept (#6970).  A feature built shape by shape has one bug per shape; a program finds the cells one at a time, a
generator that walks the table finds a row at once, and an empty ROW names the missing mechanism.  The probe table
of every fix brief is such a table, written by hand and thrown away.

**The four instruments (to build after the merge train of s553, in this order).**
1. **Tables kept as generators** (`tools/matrix/`, beside `tools/difftest-ops.pl`): each walks its cells perl
   against PCL; a baseline per table, edited row by row; a row or column that fails across is ONE finding.
2. **A `mechanism` field on every task** (a closed vocabulary, about thirty), and `tools/task-triage.pl` printing
   per mechanism: open, found in the last sessions, found per fixed.  A cluster past its threshold calls for one
   STRUCTURAL batch in place of many fix batches (the bug-mountain review, #5740, did this once by hand).  One
   batch classifies the tasks there are; a guard row makes the field mandatory.
3. **The scaling map as a regression instrument, its axes DERIVED** from what the compiler lists (every builtin x
   data size, every statement kind x count, every nesting construct x depth), with a baseline of exponents.  The
   hand-chosen axes missed the declare-as-you-go script (#6760).  After the design study s553p.
4. **A review calendar that is computed**: one file of standing reviews, each with a trigger that is DATA (lines
   changed in a layer since its last review; a mechanism cluster past its threshold; two sessions without a fresh
   draw of a kind; three sessions since the method review), a tool that prints what is due, and a guard row that
   fails when a review is two cadences overdue.  The steps that slipped this autumn (section 4) had no trigger.

**WHERE IT RUNS -- the owner's ruling: in a session, not beside it.**  The reviewing session had offered a night
timer on the box, a scheduled workflow or a scheduled cloud agent; the owner found that odd and named the natural
place: a part of a session, or a whole session.  So:
- **Every session starts with the instruments.**  The start protocol gains two steps before any fix batch is
  chosen: (a) the calendar tool's "what is due"; (b) ONE instruments batch (an agent with a place, like the
  round) that runs the tables, the scaling map and the sample that is due, and reports what MOVED.  The fix
  batches of the session are chosen from its report and from the mechanism clusters.
- **When much is due, the session IS a review session**: no fix batch, the reviews that are due as its batches.
- Nothing runs with no session open; no timer, no scheduled workflow, no cloud agent.
