# Where we are (s553, task #6880)

Taken 2026-12-22 on `8b9794fa`; the code is MAIN-READY-154 `250e4569`, generation v2-20700.
The tables are printed by `tools/where-we-are.pl TABLE --md`; its header lists the sub-commands.  A number
that needed a run was not taken again: it is read from a recorded file, and the file or document is named with
its date and tree.  The hand-made classifications are `baselines/where-we-are-s553/*.tsv`; each file's header
says how its rows were decided.

## The answers

Written by the reviewing session on 2026-12-22 (main = MAIN-READY-155).  Each answer names the table below it rests on;
"(c)" and the like are the evidence sections of Q1 / Q2.  Nothing here was measured again.

**Q1. Can it be made to work?  For single programs it works today; for "CPAN" as a whole it cannot, as the project
stands.**
- A script drawn by a fixed rule gives perl's output byte for byte in **96.5 to 97.5 %** of the draws (Rosetta 627 of
  650, PWC-A 457 of 472, PWC-IN 236 of 242).  Of the 41 that fail, 36 fail only for a reason that is listed as not
  supported; fixing every open task would add 0.3 to 1.1 points (c).  The work on scripts is done to within its list.
- The fixes carried once to scripts they were not made from: PWC-IN was drawn after PWC-A had been worked, and its
  FIRST run gave 95.0 %, where PWC-A's first run had given 81.8 % (a).
- The bug flow splits in two.  For ORDINARY code 0.42 bugs are found per bug fixed, and the open count fell from 81
  to 5 in six weeks (7 today: two were filed this session).  For RARE spellings 5.31 are found per one fixed and the
  list went from 21 to 134 (b).  So the first converges and the second never will; the second is a list of known
  differences, not a queue, and the open-task count (761 to 1,008) grows with it and measures nothing else.

**Q2. Will a user be able to EXPECT a CPAN module to work?  Not "a CPAN module".  A module from a stated, tested
part of CPAN: probably, and the first number that would show it is being taken now.**
- Today: a distribution that needs only core perl passes all its own tests in 77.8 % of the draws (CPAN-R), one with
  a pure-Perl dependency closure in 52.1 % (CPAN-D).  Both figures are of the units the fixes were read from.
- The wall is XS, and it is larger than the bug tail.  Of the 3,249 distributions that got a verdict among 4,000
  names walked in random order (`docs/rosetta-plan.md` 10b): 14.1 % need only core perl, 13.7 % have a pure-Perl
  closure, **56.4 % reach an XS distribution through a runtime, build or test requirement, 9.8 % are XS themselves**,
  5.9 % could not be decided.  The two samples describe the first 28 %.  Read over all of it, a random distribution
  works today in about **18 %** of the draws (0.141 x 77.8 + 0.137 x 52.1), and in about **25 %** with every open
  task fixed; a plain-Perl twin for every XS dependency that has one adds at most 6 points (d).  "Reaches XS" is an
  upper bound on the wall (a test-only requirement counts, and so does a C file beside a working fallback), so 18 %
  is a lower bound; nothing measured says by how much.
- **The wall measured the same evening (s553x, perl only, nothing built; `docs/rosetta-plan.md` section 11 at its merge).**
  474 of the 1,833 were walked with their closures unpacked and no compiled code visible.  281 (59 %) could not be
  judged, 206 of them because a pure-Perl dependency keeps its modules outside `lib/` (a layout our no-build rule
  refuses; a static staging rule would decide 78 of those: #6990).  Of the 193 perl could judge, **100 (52 %) pass at
  least one test file with nothing compiled, 51 (26 %) need compiled code**, 29 skip everything, 12 fail otherwise.
  In 41 of the 100 the passing files never load the distribution's own code, so the share that works without
  compiled code is between 31 % and 52 % of the judged.  The modules' own plain-Perl switches (47 found) rescue 1
  of the 51; Clone alone stops 12, and PCL ships a shim for it.  Read on all 1,833: 387 +- 34 distributions
  [s558x, 2027-01-02: a third walk admitted 18.8 %; the three walks together 20.9 % +- 1.1, 383 +- 20 of the 1,833.
  CPAN-X3 on MAIN-READY-217: 79 of 99 identical, own code 33 of 52.  `docs/rosetta-plan.md` 11h.]
  (21 %) are admitted with nothing compiled, 228 if only those whose own code runs are counted, which moves the
  part of CPAN that PCL can address from 28 % to between 35 % and 40 % of the distributions with a verdict -- more
  once the 59 % that could not be judged are.
- **How PCL fares there, taken once (`CPAN-X`, s553x, on MAIN-READY-155's code): 62 of the 100 admitted distributions
  identical to perl, files 170 of 254** (64 with the two timeouts that pass alone).  Split by whether an admitted
  file loads the distribution's OWN code: **28 of 59 (47.5 %)** where it does, 34 of 41 where it does not.  So of the
  193 candidates perl could judge, PCL matches perl on 62 (32 %), on 28 (14.5 %) counting own code only.  **What
  stops PCL there is not the missing compiled half**: the plain-Perl twin of an XS module is the first cause in 2
  of the 38 differing distributions; the rest are ordinary compiler and runtime bugs in a flat tail (33 first
  causes, none wider than 3 distributions; 14 of them keys open before, 12 new, 5 listed), three of them silent
  wrongs of ordinary code (#6973 #6992 #6993, in batch s553f).  So the XS wall is lower than the static count said
  and the code behind it is ordinary code with this project's ordinary failure rate, first run
  (`docs/rosetta-plan.md` 11e).
- Inside the 28 % the ceiling is about 88 to 90 % (every task key fixed, nothing behind it; the rest is listed) (c).
  The distance for CPAN-D is 36 distributions on 38 causes, 30 of which hold ONE distribution: from here a fix moves
  one distribution, if nothing stands behind it.  What stands behind is the open question: per cause that left
  CPAN-D's table 1.43 new ones entered it (on 7 causes), against 0.43 in CPAN-R (on 30).  At 0.43 the 85 % mark is
  about sixteen fix batches away, four sessions; at 1.43 it is never reached.  Seven causes cannot tell the two apart.
- **CONVERGES / PLATEAUS / DIVERGES is not decidable from these tables** (e).  The measurement that decides it for
  kind 3 was launched with this review: `CPAN-R2`, the first run of 150 distributions of the reserved half, by the
  same rule, on MAIN-READY-155's code (batch s553d; the thresholds are fixed in its brief before the run: 70 % or
  more = the fixes carry, 55 % or less = each draw pays again).
- **THE FRESH DRAW LANDED THE SAME EVENING: `CPAN-R2` 89 of 127 distributions (70.1 %), files 284 of 364** -- one
  run, 132 distributions admitted by the same rule, 5 left out as drifting.  By the threshold it reads "the fixes
  carry", by ONE distribution (88 would be 69.3 %), and the fair number to hold it against is not half A's 46.3 %:
  22 of half A's 73 first-run failures were one test-layer cause (#6140), and without it half A's first run was
  62.5 %.  The 95 % intervals of 62.5 and 70.1 overlap.  **What the draw does show is in the origins of its 38
  failures**: 18 on LISTED reasons (47 %), 12 on causes never seen (32 %), 6 on keys open before, 1 on a closed
  task's symptom come back, 1 harness -- half A's proportions again, and NO HEAD: of the unlisted causes only two
  break two distributions.  So for this kind the reading is **a plateau with a thin tail**: an unread core-only
  distribution passes 7 times in 10 today; the listed share (14 % of the draw) puts the ceiling near 86 %; and the
  15 points between are one-distribution causes, which a census-and-fix-the-head loop does not reach.  The draw also
  found SIX ordinary bugs nobody had (two silent: #6970, #6973), which is its other use (`docs/rosetta-plan.md` 9l).

**Q3. Will it be faster than perl?  For computing loops it is, by 2.4x to 5x.  As a general claim, no.**
- 31 of 77 bench rows (40 %) are faster than perl and 51 (66 %) within 1.5x, start-up left out.  Numeric and call-heavy
  loops run at 0.19 to 0.42 of perl's time; text work at 1.35x to 2x; object code at 3.7x to 7.6x; `pack` at 125x.
- In ABSOLUTE time, which is the target, three things outweigh the ratios.  Start-up: 40 ms against perl's 2 ms, so
  a small program is at a median of 10x perl with 56 % of its time in start-up.  The first run of a program after
  an edit: 17 s for 2,000 lines, 19 s for a program that loads Moo, where perl needs under a second.  Compiling at
  run time: 29 % of the CPAN board's run phase, which stands at 4.2x perl.
- What is a lever and what is the host: the object-code gap has a measured lever (a method cache for inherited
  methods: 1.3x to 1.7x, a decision that is open since s534); the regex engine is NOT the lever it was taken for
  (PCRE2 with its JIT gave 0.88 to 0.97 of today's time); the first run has measured levers for about half of it
  (#2420: 84.8 to 37.3 s over the everyday programs) and no design for the rest; start-up has 30 of its 40 ms in our
  own launcher.  Three bounds have never been measured (numeric-range facts, code size, the fasl build's retention).
- Not measurable today: the share of ordinary programs that run faster than perl on main (the two whole-program
  measurements are of 2026-09-27), and memory over a population.

**Q4. Another target, such as JavaScript?  No: it would not remove what fails, and it would cost the runtime again.**
- What fails is not the host's.  The causes in CPAN-D's table are Perl semantics and front-end facts (a method call
  that loads a class, `can` with a qualified name, `next::method`, a `local` form); the walls are XS, `DESTROY`
  timing and what a static parse cannot know, and JavaScript has every one of them.  Not one failing unit has been
  attributed to Common Lisp as a host; that marking was not done (Q4, "not measurable").
- What carries over is the front end: 38.8 % of three months' closed tasks, 64,800 lines.  What is paid again is
  the runtime: 35.2 % of the tasks (266 in three months) and 51,600 lines, written again in one module, with the
  regex engine as "the single largest item" and no answer yet for `eval STRING` in a browser.
- What JavaScript would give is real but is not compatibility: no 17-second first run, a place to run (a browser,
  npm), and a second reader of the intermediate code.  Only the last bears on these five questions (Q5).

**Q5. A working compiler from Perl to an intermediate code?  Nearly, and not yet: today it emits Common Lisp with
good names.**
- What holds: the data form was printed for all 705 programs of three populations; 337 of 345 conformance cases pass;
  the vocabulary is 788 exported names in 56 families, and a backend's kernel is specified as 100 host names.
- What does not: a piece of Lisp CODE as text is still inside the data form of 50.8 % of the everyday programs, 75.6 %
  of PWC-A and 95.5 % of perl-tests; control structure is the host's (`block`, `let`, `tagbody`, `catch`, `lambda`:
  55 plain host names in head position, 13,614 occurrences); 17.9 % of the occurrences of a runtime name are
  defined by their Lisp expansion and 48.5 % have no meaning row of their own; and nothing but PCL's own target has
  ever consumed it.
- The definition that can be tested, proposed: (1) no Lisp text in the data form of any sample program; (2) every
  head-position name is an IR name with a meaning row or one of the 100 kernel names; (3) a second consumer, written
  without reading the Lisp runtime's source, passes a stated share of `ir-conform`'s cases.  Today (1) holds for
  38 of 345 cases, (2) is not checked by any tool, (3) is 0.
- Its cost is known only in part: the text seam is 649 statements (1,058 at s526), 503 of them `use`, `no`, `BEGIN`
  and `END`; the second consumer's size is not estimated anywhere.

## The options

| option | what it costs | what it gives up | what the evidence says |
|---|---|---|---|
| **1. Continue as now** (samples by kind, fix the head, "CPAN" as the goal) | nothing new | nothing, on paper | works for scripts (done to within the list); for CPAN it works on 28 % of the distributions and the goal as worded is behind the XS wall for the other two thirds |
| **2. Narrow the promise**: scripts, and pure-Perl distributions whose closure is pure Perl or shimmed; XS named as out | a rewrite of what `docs/supported-subset.md` and the README promise; the samples already measure exactly this | the sentence "run real CPAN modules" without a qualifier | it is what the numbers support today; inside it "expect" has a ceiling near 90 % and a distance that CPAN-R2 will size |
| **3. Change what is steered by** | one tool line and a habit | EVERYDAY as the headline: it has not moved for 54 merges and 5 of its 6 failures are listed | the number that says something is the FIRST run of an unread draw of a kind; a worked sample's score describes that sample |
| **4. Take the XS wall on** | (a) one measurement: the closure walk with the shims and plain-Perl twins counted as "not XS", then a run of what it admits (one batch); (b) after it, either a twin-and-shim programme sized by the culprit table (Clone is done; Params-Util, List-MoreUtils, DateTime, Package-Stash have twins; HTML-Parser, Moose, Net-SSLeay, IO-Tty, XML-Parser do not) or the parked bridge `pclxs` | agent time from the fix batches; (b) is large and unsized | the only option that moves the 56 %; (a) is cheap and says how much of it is real |
| **5. A second target** (JavaScript) | the runtime again: 51,600 lines, the regex engine, a third of all compatibility work | half the effort for the first target, for years | removes none of today's failures; gives the first-run time and a place to run |
| **6. The intermediate code as the product** | the text seam (649 statements; `docs/codegen-review-s526.md` C2 to C7 are open), a head-position checker, a second consumer of unknown size | time from compatibility; it fixes no failing program | makes Q4 answerable later and is target B; worth nothing to a user of PCL until a second consumer exists |
| **7. Stop** | -- | a compiler that runs 97 % of drawn scripts and is faster than perl on compute loops | not supported by Q1; supported only if the goal is "CPAN, whole" and option 4 is refused |

## Recommendation

1. **Narrow the promise (option 2) and say the XS wall out loud.**  The project has reached its goal for single
   programs and for a quarter of CPAN's distributions it is at 52 to 78 %; for the other two thirds the obstacle is
   not a bug list.  A promise worded for what is measured can be kept; the present wording cannot.
2. **Steer by first runs of unread draws (option 3).**  Keep EVERYDAY as a regression guard.  One fresh draw per
   kind per two sessions, thresholds written before the run; CPAN-R2 is the first.
3. **Take measurement (a) of option 4 next**, as one batch, before any decision about `pclxs`: it turns "77.5 % reach
   XS" from an upper bound into a number, and it names the ten twins that would open the most distributions.
4. **Keep fixing CPAN-D's head while its table is concentrated, and stop when it is not.**  Five causes hold 31 % of
   its failing distributions and are in two batches in flight (s552h, s552i).  After their run the table is read
   again: if the uncovering rate stays above 1 on twenty or more causes, the kind is paused and the time goes to
   option 4.
5. **Speed: claim what is measured, and work on absolute time.**  "Faster than perl on computing loops, within 2x on
   text, slower on objects and on start-up."  The work with a measured size: the method cache (the open decision of
   s534), the first run (#2420 and the code generator's scaling fixes already asked about), the launcher (#2422).
   No regex-engine change.
6. **No second target now.**  The intermediate code gets ONE bounded step when a slot is free: the head-position
   checker of Q5's point (2), a tool and no code change, so that "how far from an IR" is a number at every merge.
   The text seam and a second consumer wait for a decision (D6).

## The decisions for the owner

Each can be answered in a line.  My default is the first choice; none blocks the batches in flight.

- **D1. The promise.**  Reword it to "Perl programs, and pure-Perl CPAN distributions whose dependencies are pure
  Perl or shimmed", with XS stated as outside?  (yes / keep "CPAN" / other wording)
- **D2. What "expect" means.**  85 % on the FIRST run of an unread draw of pure-Perl distributions with their
  closure, as the mark at which the README may say "expect it to work"?  (85 / 90 / another number)
- **D3. The XS wall.**  Take the one measurement (the closure walk with shims and twins admitted) as the next batch
  after those in flight, and decide twins-or-bridge on its number?  (yes / leave XS out for good / reopen `pclxs` now)
- **D4. The steering number.**  Replace EVERYDAY as the headline by the first-run rates of fresh draws, EVERYDAY
  staying a guard?  (yes / keep)
- **D5. Speed.**  Accept the speed claim of recommendation 5 as the public one, and release the method cache
  (#4523 to #4525) as a batch?  (yes / claim only / hold)
- **D6. The intermediate code.**  After the checker: schedule the text seam's removal (several batches, no user-visible
  gain) now, after exit criterion 1, or not at all?  (after criterion 1 / now / not at all)
- **D7. A second target.**  Closed as "not now", to be reopened only by D6's second consumer?  (yes / keep it open)
- **D8. Stopping.**  Nothing measured argues for it under D1.  Under "CPAN, whole" with D3 refused it would be the
  honest reading.  (continue / stop)

---

# The evidence

## Q1 and Q2: can it be made to work, and will a CPAN module be expected to work?

### (a) The series

Command: `tools/where-we-are.pl slopes`, `kinds`, `series --spark` (the whole series, one row per merge, is
appendix A).

**Gain per instrument over the last 5 / 10 / 20 merges that state it, beside the window of the same length before; "last 10 vs the 10 before" compares the two sizes**

| instrument | unit | first | last | last 5 | 5 before | last 10 | 10 before | last 20 | 20 before | last 10 vs the 10 before | merges since it moved |
|---|---|---|---|---|---|---|---|---|---|---|---|
| gate_rows | count | 9428 (s503) | 13167 (-154) | +164.00 | +73.00 | +237.00 | +123.00 | +360.00 | +249.00 | larger | 0 |
| sweep | count | 18714 (s503) | 18842 (-154) | +0.00 | +0.00 | +0.00 | +8.00 | +8.00 | +26.00 | smaller | 10 |
| everyday | % points | 108/122 (s503) | 116/122 (-154) | +0.00 | +0.00 | +0.00 | +0.00 | +0.00 | +0.00 | zero in both | 54 |
| rosetta | % points | 547/650 (-113) | 627/650 (-154) | +0.15 | +0.00 | +0.15 | +0.00 | +0.15 | +12.15 | larger | 0 |
| pwc_a | % points | 386/472 (-131) | 457/472 (-154) | +0.00 | +0.00 | +0.00 | +1.48 | +1.48 |  | smaller | 19 |
| pwc_in | % points | 230/242 (-134) | 236/242 (-154) | +0.00 | +0.00 | +0.00 | +2.48 | +2.48 |  | smaller | 18 |
| cpan_r | % points | 63/136 (-137) | 105/135 (-154) | +0.00 | +0.00 | +0.00 |  |  |  |  | 10 |
| cpan_r_files | % points | 252/430 (-137) | 360/426 (-154) | +0.00 | +0.00 | +0.00 |  |  |  |  | 10 |
| cpan_d | % points | 38/94 (-148) | 49/94 (-154) | +11.70 |  |  |  |  |  |  | 2 |
| cpan_d_files | % points | 188/372 (-148) | 230/372 (-154) | +11.29 |  |  |  |  |  |  | 0 |
| board_pass | % points | 596/896 (-64) | 733/967 (-154) | +0.00 | +0.00 | +0.00 | +0.69 | +0.69 | +0.33 | smaller | 12 |
| companion_ok | % points | 127/528 (-98) | 135/528 (-154) | +0.00 | +0.00 | +0.00 | +0.19 | +0.19 | +0.76 | smaller | 18 |
| silent_ord | count | 20 (-110) | 5 (-154) | +0.00 | +4.00 | +4.00 | -11.00 | -7.00 | -29.00 | smaller | 0 |
| silent_rare | count | 66 (-110) | 134 (-154) | +6.00 | +13.00 | +19.00 | +9.00 | +28.00 | +45.00 | larger | 0 |

Between the last 10 merges and the 10 before, five instruments gained less (sweep, PWC-A, PWC-IN, board,
companion), two gained more (the gate's rows; Rosetta by one program), EVERYDAY moved in neither, and the four
CPAN-R / CPAN-D columns have too few merges for the comparison.  The count of ordinary silent wrongs fell by 11
over the 10 merges before and rose by 4 over the last 10.

A value carried between runs reads as a zero gain: PWC-A, PWC-IN, CPAN-R, the board and the companion were last run on -144, so
their zero over the last 10 merges means "not measured again", not "did not move".  Rosetta, EVERYDAY, the sweep and the gate are run at every merge.

**The samples by kind, from baselines/*-history.tsv (recorded runs)**

| sample | recorded runs | first | % | last | % | times it moved | last moved | denominators |
|---|---|---|---|---|---|---|---|---|
| everyday | 172 | 85/122 (2026-09-21T19:57:26Z) | 69.7 | 116/122 (2026-12-19T18:36:07Z) | 95.1 | 15 | 2026-11-21T13:40:06Z | 122 |
| rosetta | 16 | 547/652 (2026-11-24T21:31:51Z) | 83.9 | 627/650 (2026-12-19T18:34:58Z) | 96.5 | 2 | 2026-12-19T18:34:58Z | 650, 652 |
| pwc | 7 | 386/472 (2026-12-01T19:04:46Z) | 81.8 | 457/472 (2026-12-13T05:34:24Z) | 96.8 | 3 | 2026-12-05T19:53:19Z | 472 |
| pwcin | 5 | 230/242 (2026-12-04T22:16:16Z) | 95.0 | 236/242 (2026-12-13T05:37:34Z) | 97.5 | 2 | 2026-12-05T21:21:03Z | 242 |
| cpanr | 2 | 63/136 (2026-12-06T20:00:22Z) | 46.3 | 105/135 (2026-12-13T05:22:19Z) | 77.8 | 1 | 2026-12-13T05:22:19Z | 135, 136 |
| cpand | 3 | 38/94 (2026-12-19T00:16:17Z) | 40.4 | 49/94 (2026-12-19T13:10:15Z) | 52.1 | 2 | 2026-12-19T13:10:15Z | 94 |

CPAN-R went from 46.3 % to 77.8 % over the seven merges -138 .. -144 (31.5 points, 4.5 a merge) and has not been
measured since -144.  CPAN-D went from 40.4 % to 52.1 % over the six merges -149 .. -154 (11.7 points, 2.0 a merge).
First-run rates by kind, in the order the kinds were drawn: 83.9, 81.8, 95.0, 46.3, 40.4 %.

`▁▁▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▃▃▃▃▃▃▃▃▃▃▄▄▄▄▄▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇▇███████████` gate_rows: 9428 .. 13167

`▁▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▃▃▃▃▃▃▃▃▃▃▃▄▃▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▄▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▇▇▇▇▇▇▇▇▇█████████████████████████` sweep: 18714 .. 18842

`▁▃▆▆▆▆▆▆▆▆▆▆▆▆▆▆▆▇▇▇▇▇▇▇█████████████████████████████████████████████████████████▇▇▇▇▇▇▇███████████████████████████████████████████████████████` everyday: 108 .. 116

`                                                                                                     ▁▁▂▃▄▅▅▅▆▇████████████████████████████████` rosetta: 547 .. 627

`                                                                                                                       ▁▆▇▇████████████████████` pwc_a: 386 .. 457

`                                                                                                                          ▁▇███████████████████` pwc_in: 230 .. 236

`                                                                                                                             ▁▁▆▆▇▇▇███████████` cpan_r: 63 .. 105

`                                                                                                                             ▁▁▄▅▆▆▆███████████` cpan_r_files: 252 .. 360

`                                                                                                                                        ▁▁▁▃███` cpan_d: 38 .. 49

`                                                                                                                                        ▁▁▁▂███` cpan_d_files: 188 .. 230

`                                                      ▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▁▃▃▃▃▃▃▃▃▃▃▄▄▄▄▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅▅██████████████` board_pass: 596 .. 733

`                                                                                       ▁▁▁▁▂▂▂▂▂▂▂▂▄▄▄▄▄▄▄▄▄▄▄▅▅▅▅▅▅▅▇▇▇▇▇▇▇███████████████████` companion_ok: 127 .. 135

`                                                                                                   ▄▄▅█▇▇▆▆▆▆▅▄▄▃▃▃▃▃▃▄▄▄▃▃▃▃▃▂▂▂▂▂▁▁▁▁▁▂▂▂▂▂▂▂` silent_ord: 0 .. 41

`                                                                                                   ▂▁▂▁▁▁▁▁▁▁▂▃▄▄▅▅▅▅▆▅▅▅▅▅▅▆▆▆▆▆▆▆▆▆▆▇▇▇▇█████` silent_rare: 60 .. 134

NOT MEASURABLE TODAY:

- **The rate of a kind on programs the fixes were not made from.**  Every sample above is scored on the programs its
  own causes were read from.  Decided by: one run of the unread half B of CPAN-R's order
  (`tools/rosetta-corpus --corpus cpanr`; 21,383 names reserved) or of the Weekly Challenge's half B.
- **The board and the companion after -144.**  Both are measured per round and -145 .. -154 are unrounded.
  Decided by: the round.
- **MAIN-READY-112 and the other merges without a status paragraph** (-35, -37, -39, -41, -42, -47, -54, -73 among
  them): no committed version of the paragraph names them, so the series has no row for them.

### (b) The bug flow

Command: `tools/where-we-are.pl fields`, `bugflow`, `ratio`.  The task store is live; these tables are of the store as committed in
`8b9794fa` (`git archive 8b9794fa dot-claude-in-home-dir/tasks/pcl` into a directory, `PCL_TASK_STORE` pointing at it).

**The task store: 2591 files, 1583 closed, 1008 open; the open IN silent wrongs: 5 ordinary, 134 rare**

| field | files that have it | files that lack it | % lacking |
|---|---|---|---|
| created | 2161 | 430 | 16.6 |
| triage | 1340 | 1251 | 48.3 |
| frequency | 428 | 2163 | 83.5 |
| found_by | 147 | 2444 | 94.3 |
| completed | 27 | 2564 | 99.0 |
| closed | 7 | 2584 | 99.7 |
| a filing date (field, or the first git commit) | 2179 | 412 | 15.9 |
| a closing date, of the 1583 closed | 839 | 744 | 47.0 |

**Tasks filed and closed per week (ISO weeks, the last one partial); closings and the open count are exact from 2026-10-04, when the store entered git, and empty before**

| week | ends | filed | closed | closed per filed | open at the end |
|---|---|---|---|---|---|
| 2026-W34 | 2026-08-23 | 98 |  |  |  |
| 2026-W35 | 2026-08-30 | 116 |  |  |  |
| 2026-W36 | 2026-09-06 | 256 |  |  |  |
| 2026-W37 | 2026-09-13 | 247 |  |  |  |
| 2026-W38 | 2026-09-20 | 181 |  |  |  |
| 2026-W39 | 2026-09-27 | 106 |  |  |  |
| 2026-W40 | 2026-10-04 | 99 | 0 | 0.00 | 761 |
| 2026-W41 | 2026-10-11 | 141 | 104 | 0.74 | 798 |
| 2026-W42 | 2026-10-18 | 118 | 91 | 0.77 | 825 |
| 2026-W43 | 2026-10-25 | 115 | 48 | 0.42 | 892 |
| 2026-W44 | 2026-11-01 | 68 | 65 | 0.96 | 895 |
| 2026-W45 | 2026-11-08 | 101 | 102 | 1.01 | 894 |
| 2026-W46 | 2026-11-15 | 86 | 63 | 0.73 | 917 |
| 2026-W47 | 2026-11-22 | 72 | 116 | 1.61 | 873 |
| 2026-W48 | 2026-11-29 | 117 | 86 | 0.74 | 904 |
| 2026-W49 | 2026-12-06 | 94 | 67 | 0.71 | 931 |
| 2026-W50 | 2026-12-13 | 43 | 56 | 1.30 | 918 |
| 2026-W51 | 2026-12-20 | 121 | 31 | 0.26 | 1008 |

**The IN silent wrongs per week, by the label, triage and frequency each task carries TODAY (no frequency counts as ordinary)**

| week | ordinary filed | ordinary closed | ordinary open | rare filed | rare closed | rare open |
|---|---|---|---|---|---|---|
| 2026-W40 | 7 | 0 | 59 | 1 | 0 | 21 |
| 2026-W41 | 9 | 0 | 68 | 5 | 0 | 26 |
| 2026-W42 | 3 | 0 | 71 | 1 | 0 | 27 |
| 2026-W43 | 3 | 0 | 74 | 5 | 0 | 32 |
| 2026-W44 | 0 | 0 | 74 | 0 | 0 | 32 |
| 2026-W45 | 2 | 0 | 76 | 4 | 0 | 36 |
| 2026-W46 | 5 | 0 | 81 | 8 | 0 | 44 |
| 2026-W47 | 16 | 56 | 41 | 15 | 0 | 59 |
| 2026-W48 | 30 | 49 | 22 | 49 | 19 | 89 |
| 2026-W49 | 19 | 22 | 19 | 31 | 10 | 110 |
| 2026-W50 | 7 | 23 | 3 | 9 | 0 | 119 |
| 2026-W51 | 11 | 9 | 5 | 16 | 1 | 134 |

From W41 to W51, 1,076 tasks were filed and 829 closed (0.77 closed per filed); the open count went from 761 to
1,008.  In three of the eleven full weeks more were closed than filed.  The ordinary silent wrongs went from 81 open
(W46) to 5; the rare ones from 21 to 134.  A task's triage and frequency are today's: they were written from
2026-11-16 and 2026-11-24 on, so a week before that shows how today's labels would have counted; a
task closed before then carries no triage and is not in the second table, which is why its "closed" columns read 0 up to W46.

**Found per fixed over the fix batches s543ab .. s552f (found-fixed.tsv), with #5740 step 1 quoted from the task**

| rows | fixed | found | found per fixed |
|---|---|---|---|
| all rows | 125 | 128 | 1.02 |
| without tooling | 121 | 118 | 0.98 |
| found by the batches themselves (no review probe, no round) | 125 | 104 | 0.83 |
| frequency ordinary | 86 | 36 | 0.42 |
| frequency rare | 16 | 85 | 5.31 |
| frequency none | 23 | 7 | 0.30 |
| #5740 step 1, the 17 batches s543g .. s543aa | 109 | 87 | 0.80 |
| #5740: ordinary | 49 | 10 | 0.20 |
| #5740: rare | 22 | 54 | 2.45 |

**By mechanism, most found first**

| mechanism | fixed | found | found ordinary | found rare | share of found, cumulative % |
|---|---|---|---|---|---|
| names | 23 | 18 | 7 | 11 | 14.1 |
| handle | 8 | 15 | 5 | 9 | 25.8 |
| tooling | 4 | 10 | 2 | 4 | 33.6 |
| library | 16 | 9 | 4 | 5 | 40.6 |
| scoping | 7 | 8 | 1 | 7 | 46.9 |
| perf | 4 | 6 | 2 | 3 | 51.6 |
| stash | 0 | 6 | 0 | 6 | 56.2 |
| builtin | 5 | 5 | 0 | 5 | 60.2 |
| overload | 8 | 5 | 0 | 5 | 64.1 |
| value | 6 | 5 | 1 | 4 | 68.0 |
| context | 6 | 4 | 2 | 2 | 71.1 |
| lexer | 1 | 4 | 0 | 3 | 74.2 |
| local | 4 | 4 | 2 | 2 | 77.3 |
| magic | 0 | 4 | 0 | 4 | 80.5 |
| cache | 1 | 3 | 1 | 2 | 82.8 |
| eval | 6 | 3 | 1 | 2 | 85.2 |
| numbers | 0 | 3 | 0 | 3 | 87.5 |
| size | 2 | 3 | 3 | 0 | 89.8 |
| tap | 8 | 3 | 2 | 1 | 92.2 |
| licence | 2 | 2 | 1 | 1 | 93.8 |
| misc | 2 | 2 | 0 | 2 | 95.3 |
| optswitch | 0 | 2 | 0 | 2 | 96.9 |
| interp | 0 | 1 | 0 | 1 | 97.7 |
| memory | 3 | 1 | 1 | 0 | 98.4 |
| regex | 2 | 1 | 0 | 1 | 99.2 |
| strings | 2 | 1 | 1 | 0 | 100.0 |
| control | 3 | 0 | 0 | 0 | 100.0 |
| signals | 2 | 0 | 0 | 0 | 100.0 |

**By batch**

| batch | fixed | found |
|---|---|---|
| review | 0 | 23 |
| round | 0 | 1 |
| s543ab | 4 | 4 |
| s543ae | 4 | 9 |
| s543af | 7 | 5 |
| s543ag | 4 | 5 |
| s544a | 1 | 3 |
| s544b | 5 | 5 |
| s545a | 4 | 0 |
| s545b | 4 | 4 |
| s545c | 7 | 0 |
| s546a | 4 | 0 |
| s546b | 2 | 0 |
| s548a | 5 | 0 |
| s548b | 5 | 2 |
| s548c | 7 | 4 |
| s548d | 5 | 1 |
| s550a | 6 | 4 |
| s550b | 5 | 0 |
| s550c | 2 | 4 |
| s550e | 5 | 0 |
| s550f | 6 | 1 |
| s551a | 2 | 4 |
| s551c | 4 | 0 |
| s551d | 2 | 1 |
| s551e | 4 | 0 |
| s552a | 0 | 2 |
| s552b | 6 | 7 |
| s552c | 6 | 24 |
| s552d | 7 | 12 |
| s552f | 2 | 3 |

On the fix batches since #5740's count the ratio is 1.02 found per fixed, counted as #5740 counted, against 0.80 then; it is
0.98 without tooling and 0.83 without the review probes and the round (24 rows).  For ordinary bugs it is 0.42 against 0.20, for
rare ones 5.31 against 2.45.  Four mechanisms (names and imports, handles, library shims, scoping) hold 50 of the 128 found
(39 %); #5740's four held 55 %.

How to read it: *found* counts what a fix batch, a review probe or a round filed; the tasks that censuses and scaling
reviews filed are left out, as #5740 left them out.  Three batches (s552b, s552c, s552d) hold 43 of the 128 found.  The rows are
a hand classification: ten rows more or fewer move the ratio by 0.08.  Two of the 125 fixed are named as fixed by their batch and
still open for a part (#4793, #6701).

NOT MEASURABLE TODAY:

- **When 744 of the 1,583 closed tasks were closed**: they were closed before the store entered git (2026-10-04) and
  carry no date.  No measurement recovers it; the commit subjects could date a part.
- **A field that says which batch found a task**: 147 of 2,591 files carry `found_by`, so found-per-fixed is a hand
  count.  Decided by: `found_by` filled in at filing.

### (c) What "expect it to work" means, as a number

The chance that a unit drawn by the fixed rule gives perl's result: a pure-Perl distribution with its closure 52.1 %
(CPAN-D, 49 of 94), a distribution without non-core dependencies 77.8 % (CPAN-R, 105 of 135), one script 96.8 % and
97.5 % (PWC-A, PWC-IN), 96.5 % (Rosetta).  Command: `tools/where-we-are.pl causes`, `uncover`, `chain`.

**Concentration of causes: failing units, distinct cause keys, keys that hold ONE unit, and the % of failing units every one of whose keys is among the top 5 / 10 / 20 (a row carries one key: its first cause)**

| sample | unit | failing units | cause keys | keys of one unit | cleared by top 5 % | top 10 % | top 20 % |
|---|---|---|---|---|---|---|---|
| everyday | program | 6 | 5 | 4 | 100.0 | 100.0 | 100.0 |
| rosetta | program | 23 | 8 | 3 | 87.0 | 100.0 | 100.0 |
| pwc | program | 12 | 9 | 6 | 66.7 | 100.0 | 100.0 |
| pwcin | program | 6 | 5 | 4 | 100.0 | 100.0 | 100.0 |
| cpanr | distribution | 25 | 23 | 16 | 24.0 | 48.0 | 88.0 |
| cpand | distribution | 45 | 38 | 30 | 31.1 | 46.7 | 62.2 |

**Failing units by who holds them: ours = at least one task key; listed = only docs/not-supported.md keys; the last column = the score with every task key fixed and nothing else changed**

| sample | units | failing at the last recorded run | failing in the table as edited since | ours | listed only | harness | % if every task key were fixed |
|---|---|---|---|---|---|---|---|
| everyday | 122 | 6 | 6 | 1 | 5 | 0 | 95.9 |
| rosetta | 650 | 23 | 23 | 2 | 21 | 0 | 96.8 |
| pwc | 472 | 15 | 12 | 1 | 10 | 1 | 97.9 |
| pwcin | 242 | 6 | 6 | 1 | 5 | 0 | 97.9 |
| cpanr | 135 | 30 | 25 | 8 | 16 | 1 | 88.1 |
| cpand | 94 | 45 | 45 | 36 | 9 | 0 | 90.4 |

**The ten widest keys of the two CPAN samples**

| sample | key | class | distributions |
|---|---|---|---|
| cpanr | ns-source-filters | not-supported | 3 |
| cpanr | 1924 | bug | 2 |
| cpanr | 2610 | bug | 2 |
| cpanr | ns-glob-value-ops | not-supported | 2 |
| cpanr | ns-indirect-object-scalar | not-supported | 2 |
| cpanr | ns-integers-unbounded | not-supported | 2 |
| cpanr | ns-xs | not-supported | 2 |
| cpanr | 1436 | bug | 1 |
| cpanr | 4793 | bug | 1 |
| cpanr | 6263 | bug | 1 |
| cpand | 6485 | bug | 5 |
| cpand | 6623 | bug | 5 |
| cpand | 334 | bug | 4 |
| cpand | 6621 | bug | 3 |
| cpand | 6704 | bug | 3 |
| cpand | 6624 | bug | 2 |
| cpand | 6630 | bug | 2 |
| cpand | ns-builtin-override | not-supported | 2 |
| cpand | 495 | bug | 1 |
| cpand | 5101 | bug | 1 |

In CPAN-D the five widest causes hold, alone, 31 % of the failing distributions, the twenty widest 62 %; 30 of the 38
keys hold one distribution.  In CPAN-R the figures are 24 %, 88 % and 16 of 23.  A table row carries one cause, the
first a file meets; the causes behind it are not in the table, so "cleared by" and "if every task key were fixed"
are upper bounds.

**The uncovering rate, census edits left out: cause keys never seen before in a table, per key that left it**

| sample | edits that moved a key | keys left | new keys | new per left |
|---|---|---|---|---|
| everyday | 22 | 29 | 8 | 0.28 |
| rosetta | 22 | 45 | 4 | 0.09 |
| pwc | 4 | 15 | 4 | 0.27 |
| pwcin | 3 | 4 | 2 | 0.50 |
| cpanr | 10 | 30 | 13 | 0.43 |
| cpand | 4 | 7 | 10 | 1.43 |

**Per edit of a cause table**

| sample | date | commit | batch | keys left | new keys | keys now |
|---|---|---|---|---|---|---|
| everyday | 2026-09-21 | 8bc6f0f1 | s492c | 4 | 1 | 23 |
| everyday | 2026-09-21 | 8d41b6b6 | s492c | 2 | 2 | 23 |
| everyday | 2026-09-25 | 54cab83f |  | 1 | 0 | 22 |
| everyday | 2026-09-25 | eb2aa57b |  | 1 | 0 | 21 |
| everyday | 2026-09-25 | 145d075a |  | 1 | 0 | 20 |
| everyday | 2026-09-25 | 82d63215 |  | 1 | 0 | 19 |
| everyday | 2026-09-25 | a7914862 |  | 1 | 0 | 18 |
| everyday | 2026-09-25 | 1372e9e7 | s494g | 1 | 0 | 17 |
| everyday | 2026-09-26 | 2ef9ff6a | s496a | 1 | 1 | 17 |
| everyday | 2026-09-26 | b36af133 | s497b | 1 | 0 | 16 |
| everyday | 2026-09-28 | 5bc0d16f | s494h | 1 | 0 | 15 |
| everyday | 2026-09-28 | 13262a78 | s494u | 1 | 0 | 14 |
| everyday | 2026-09-30 | b31bd358 | s500a | 2 | 1 | 13 |
| everyday | 2026-09-30 | a5c5a15f |  | 1 | 0 | 12 |
| everyday | 2026-09-30 | 1cdb5eb6 |  | 3 | 1 | 10 |
| everyday | 2026-10-04 | bc96fc85 | s502e | 1 | 0 | 9 |
| everyday | 2026-10-04 | 78b02602 | s502e | 1 | 0 | 8 |
| everyday | 2026-10-05 | b334298e | s507b | 1 | 0 | 7 |
| everyday | 2026-10-10 | 0220d159 | s514a | 1 | 0 | 6 |
| everyday | 2026-10-10 | 10afdfc3 | s514d | 1 | 1 | 6 |
| everyday | 2026-10-10 | b782ac74 | s514f | 1 | 0 | 5 |
| everyday | 2026-11-13 | babfcdde | s539d | 1 | 1 | 5 |
| rosetta | 2026-11-27 | 363250b9 | s543p (census) | 0 | 9 | 14 |
| rosetta | 2026-11-27 | ed977d6f | s543p (census) | 0 | 4 | 18 |
| rosetta | 2026-11-27 | 34f3c13f | s543p (census) | 0 | 4 | 22 |
| rosetta | 2026-11-27 | 05f7f962 | s543p (census) | 0 | 4 | 26 |
| rosetta | 2026-11-28 | 5d511ff8 | s543 | 1 | 2 | 27 |
| rosetta | 2026-11-28 | 64bb4a0d | s543q (census) | 0 | 2 | 29 |
| rosetta | 2026-11-28 | 853db9a7 | s543q (census) | 0 | 4 | 33 |
| rosetta | 2026-11-28 | de929bec | s543q (census) | 1 | 18 | 50 |
| rosetta | 2026-11-28 | 11d2ff0d | s543t | 1 | 0 | 49 |
| rosetta | 2026-11-28 | b4b8b514 | s543t | 1 | 0 | 48 |
| rosetta | 2026-11-28 | a5a2be02 | s543t | 1 | 0 | 47 |
| rosetta | 2026-11-28 | c41c12c2 | s543t | 1 | 0 | 46 |
| rosetta | 2026-11-28 | fa369788 | s543t | 1 | 0 | 45 |
| rosetta | 2026-11-28 | 912c862d | s543t | 1 | 0 | 44 |
| rosetta | 2026-11-28 | 50191783 | s543w | 4 | 1 | 41 |
| rosetta | 2026-11-28 | 8a0da6c3 | s543u | 3 | 0 | 38 |
| rosetta | 2026-11-28 | a04e9811 | s543u | 1 | 0 | 37 |
| rosetta | 2026-11-28 | 8d4465a0 | s543v | 3 | 0 | 34 |
| rosetta | 2026-11-28 | 35bd245c | s543x | 4 | 0 | 30 |
| rosetta | 2026-11-28 | 8ed13f4d | s543y | 5 | 0 | 25 |
| rosetta | 2026-11-28 | 958aeeea | s543z | 7 | 0 | 18 |
| rosetta | 2026-11-28 | daf0cc58 | s543aa | 1 | 0 | 17 |
| rosetta | 2026-11-28 | 9ff5ba54 | s543aa | 1 | 0 | 16 |
| rosetta | 2026-11-28 | b9b202da | s543aa | 1 | 0 | 15 |
| rosetta | 2026-11-28 | c017e7b1 | s543aa | 1 | 0 | 14 |
| rosetta | 2026-11-28 | c680a8af | s543aa | 1 | 0 | 13 |
| rosetta | 2026-11-28 | 228892f4 | s543aa | 1 | 0 | 12 |
| rosetta | 2026-11-29 | 7603c9e2 | s543ab | 4 | 0 | 8 |
| rosetta | 2026-12-19 | 4e9d1e5e | s552d | 1 | 1 | 8 |
| pwc | 2026-12-01 | c2afbf01 | s544c (census) | 0 | 20 | 20 |
| pwc | 2026-12-04 | 4b5148be | s545b | 3 | 2 | 19 |
| pwc | 2026-12-04 | 40d6395c | s545c | 8 | 1 | 12 |
| pwc | 2026-12-05 | 601704b5 | s546a | 3 | 0 | 9 |
| pwc | 2026-12-19 | 4e9d1e5e | s552d | 1 | 1 | 9 |
| pwcin | 2026-12-05 | fe516cde | s545d (census) | 0 | 7 | 7 |
| pwcin | 2026-12-05 | 38a8314f | s546a | 1 | 0 | 6 |
| pwcin | 2026-12-05 | 43c86b0b | s546b | 2 | 1 | 5 |
| pwcin | 2026-12-12 | 0d29f763 | s550b | 1 | 1 | 5 |
| cpanr | 2026-12-06 | cac032ad | s547a (census) | 0 | 40 | 40 |
| cpanr | 2026-12-06 | f591d325 | s547a (census) | 1 | 1 | 40 |
| cpanr | 2026-12-08 | 0cda4c6b | s548c | 7 | 3 | 36 |
| cpanr | 2026-12-12 | ab9103fe | s548d | 5 | 1 | 32 |
| cpanr | 2026-12-12 | 3a65cf98 | s548d | 0 | 1 | 33 |
| cpanr | 2026-12-12 | 1e0faf24 | s550a | 5 | 4 | 32 |
| cpanr | 2026-12-12 | 0d29f763 | s550b | 1 | 0 | 31 |
| cpanr | 2026-12-12 | 2a6d09d0 | s550e | 2 | 0 | 29 |
| cpanr | 2026-12-12 | 8ae0959f | s550c | 2 | 4 | 31 |
| cpanr | 2026-12-12 | 450aeb82 | s550c | 2 | 0 | 29 |
| cpanr | 2026-12-13 | 303acf1a | s550f | 5 | 0 | 24 |
| cpanr | 2026-12-13 | 37cd5175 | s551a | 1 | 0 | 23 |
| cpand | 2026-12-19 | 85bb5186 | s551f (census) | 0 | 35 | 35 |
| cpand | 2026-12-19 | 4a9f2890 | s552b | 3 | 0 | 32 |
| cpand | 2026-12-19 | 350e8624 | s552c | 2 | 3 | 33 |
| cpand | 2026-12-19 | e7f53938 | s552c | 1 | 3 | 35 |
| cpand | 2026-12-19 | 250e4569 | s552d | 1 | 4 | 38 |

Per cause key that left a table, the later edits brought in 0.09 (Rosetta) to 0.50 (PWC-IN) keys not seen before,
0.43 in CPAN-R and 1.43 in CPAN-D.  CPAN-D's figure rests on 7 keys that left.

**The Mojolicious chain: 17 layers, 7 fixed, 1 listed, 1 open, 8 stopped; batches named: s552a s552c s552d s552e s552h s552i**

| layer | what stopped a program | task | batch | state |
|---|---|---|---|---|
| 0 | IO::Socket::IP / Mojo::Util want names core Socket's shim lacks | #6635 | s552d | fixed |
| 0 | IO::Socket::IP imports POSIX's dup2 | #6646 | s552d | fixed |
| 0 | Mojo::Util loads Unicode::Normalize (XS) | #6647 | s552d | fixed |
| 0 | Mojo::DynamicMethods loads Hash::Util::FieldHash (XS) | #6634 | s552c | fixed |
| 2 | names installed at run time with monkey_patch are announced | #2610 | s552a | listed |
| 3 | a value-position local whose right side reads its target (Mojo::JSON) | #6706 | s552h | stopped |
| 4 | a method call on an unloaded class name loads it (Mojo::Reactor::EV) | #6485 | s552h | stopped |
| 5 | a bareword naming a run-time installed sub is a string (the loop's clock) | #6695 | s552c | fixed |
| 7 | can() with a qualified SUPER name | #334 | s552h | stopped |
| 8 | the image halts at about 3,500 package variables | #6704 | s552e | stopped |
| 9 | next::method does not exist | #6709 | s552h | stopped |
| 11 | IO::Handle::blocking, non-blocking reads | #2011 | s552d | fixed |
| 13 | a class name whose module defines a constant of the same last word | #6707 | s552i | stopped |
| 14 | IO::Poll's XS half | (no task) | s552d | fixed |
| 15 | a Test::More function called through a code ref with an array | #6708 | s552h | stopped |
| 16 | ${^POSTMATCH} is empty: every route answers as "/" | #1718 | s552i | stopped |
| 17 | a module's use lines run twice on its first build | #6710 | - | open |

The chain as one row: 17 layers; 7 fixed by two merged batches (s552c, s552d), 1 listed, 8 in three batches that are
not merged (s552e, s552h, s552i), 1 without a batch.  What the merged part moved in the sample (s552d's whole run,
2026-12-19): 5 files and 1 distribution, Mojo-DOM-Role-Style; 27 rows stopped at their next layer (`docs/rosetta-plan.md`
section 10).

NOT MEASURABLE TODAY:

- **How many causes stand behind the first one of a failing distribution.**  Decided by: walking a random ten of the 45
  failing CPAN-D distributions with stand-ins, as s552d walked Mojolicious.
- **A projection in batches per point for CPAN-D.**  Three batches have edited its table, on one day.  Decided by: the
  CPAN-D run after s552e, s552h and s552i.

### (d) The ceiling

Command: `tools/where-we-are.pl ceiling`; the last column of the second table of (c).

**XS on CPAN, counted over the two walks**

| population | size | what | count | % |
|---|---|---|---|---|
| names of CPAN in random order (the kind 3 walk) | 1500 | own XS | 122 | 8.1 |
| names of the same order (the kind 4 walk) | 4000 | own XS | 320 | 8.0 |
| pure-Perl distributions with a non-core dependency, closure taken to a verdict | 2365 | an XS distribution in the closure (runtime, build or test requires) | 1833 | 77.5 |
| those stopped candidates | 1833 | every XS distribution reached has a PCL shim or a plain-Perl twin (upper bound) | 198 | 10.8 |

**The fifteen XS distributions that stop the most candidates**

| distribution | candidates that reach it | stopped by it alone | class | how |
|---|---|---|---|---|
| Clone | 967 | 45 | shim | lib/Clone.pm |
| HTML-Parser | 673 | 0 | - |  |
| Params-SomeUtil | 610 | 26 | - |  |
| Params-Util | 508 | 8 | fallback | Params/Util/PP.pm in the distribution |
| Class-Load-XS | 396 | 0 | fallback | Class::Load has a PP implementation |
| Moose | 396 | 0 | - |  |
| Package-Stash-XS | 396 | 0 | fallback | Package::Stash::PP (and lib/Package/Stash/PP.pm) |
| Params-Validate | 354 | 9 | fallback | Params/Validate/PP.pm in the distribution |
| DateTime | 289 | 0 | fallback | DateTime/PP.pm in the distribution |
| List-MoreUtils-XS | 230 | 21 | fallback | List::MoreUtils::PP in the using distribution |
| DBI | 209 | 24 | fallback | DBI/PurePerl.pm in the distribution (the DBD drivers stay XS) |
| Net-SSLeay | 197 | 11 | - |  |
| IO-Tty | 173 | 29 | - |  |
| PerlIO-utf8_strict | 162 | 0 | - |  |
| XML-Parser | 151 | 11 | - |  |

**The text shapes of the not-supported entries, UPPER BOUNDS (most uses of a construct work): files of the CPAN-D sample and its closures (7419), sample distributions with the shape in their own files (94), PWC-A programs (472)**

| entry | CPAN-D files | % | distributions | % | PWC-A programs | % |
|---|---|---|---|---|---|---|
| ns-sig-die-warn | 257 | 3.5 | 13 | 13.8 | 0 | 0.0 |
| ns-destroy-gc | 115 | 1.6 | 12 | 12.8 | 0 | 0.0 |
| ns-weaken-no-free | 89 | 1.2 | 8 | 8.5 | 0 | 0.0 |
| ns-local-elements-globs | 136 | 1.8 | 7 | 7.4 | 1 | 0.2 |
| ns-sig | 63 | 0.8 | 7 | 7.4 | 0 | 0.0 |
| ns-warnings | 110 | 1.5 | 6 | 6.4 | 6 | 1.3 |
| ns-caller-fidelity | 125 | 1.7 | 4 | 4.3 | 0 | 0.0 |
| ns-posix | 42 | 0.6 | 4 | 4.3 | 9 | 1.9 |
| ns-use-english | 41 | 0.6 | 4 | 4.3 | 7 | 1.5 |
| ns-reset | 32 | 0.4 | 3 | 3.2 | 0 | 0.0 |
| ns-indirect-object-scalar | 9 | 0.1 | 3 | 3.2 | 0 | 0.0 |
| ns-use-integer | 126 | 1.7 | 2 | 2.1 | 2 | 0.4 |
| ns-b | 54 | 0.7 | 2 | 2.1 | 0 | 0.0 |
| ns-typeglob-internals | 32 | 0.4 | 2 | 2.1 | 0 | 0.0 |
| ns-source-filters | 20 | 0.3 | 2 | 2.1 | 0 | 0.0 |
| ns-computed-goto | 14 | 0.2 | 2 | 2.1 | 0 | 0.0 |
| ns-storable | 13 | 0.2 | 2 | 2.1 | 0 | 0.0 |
| ns-autodie | 7 | 0.1 | 2 | 2.1 | 5 | 1.1 |
| ns-use-bytes | 5 | 0.1 | 2 | 2.1 | 0 | 0.0 |
| ns-fork | 42 | 0.6 | 1 | 1.1 | 0 | 0.0 |
| ns-regex-code-blocks | 39 | 0.5 | 1 | 1.1 | 2 | 0.4 |
| ns-builtin-override | 38 | 0.5 | 1 | 1.1 | 0 | 0.0 |
| ns-live-stash-hashes | 37 | 0.5 | 1 | 1.1 | 0 | 0.0 |
| ns-given-when | 32 | 0.4 | 1 | 1.1 | 2 | 0.4 |
| ns-tie-filehandle | 30 | 0.4 | 1 | 1.1 | 0 | 0.0 |
| ns-current-sub | 10 | 0.1 | 1 | 1.1 | 0 | 0.0 |
| ns-goto-nested-block | 8 | 0.1 | 1 | 1.1 | 0 | 0.0 |
| ns-mro | 8 | 0.1 | 1 | 1.1 | 0 | 0.0 |
| ns-nonblocking-read | 8 | 0.1 | 1 | 1.1 | 0 | 0.0 |
| ns-dollar-zero | 5 | 0.1 | 1 | 1.1 | 0 | 0.0 |
| ns-bigint | 1 | 0.0 | 1 | 1.1 | 3 | 0.6 |
| ns-perlio-layers | 17 | 0.2 | 0 | 0.0 | 0 | 0.0 |
| ns-xs | 16 | 0.2 | 0 | 0.0 | 0 | 0.0 |
| ns-lvalue-subs | 9 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-zlib | 9 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-operator-named-subs | 8 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-format-write | 5 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-hash-util | 5 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-env-tz | 4 | 0.1 | 0 | 0.0 | 0 | 0.0 |
| ns-regex-control-verbs | 4 | 0.1 | 0 | 0.0 | 1 | 0.2 |
| ns-regex-recursion | 4 | 0.1 | 0 | 0.0 | 1 | 0.2 |
| ns-undef-glob-slot | 3 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-unicode-normalize | 3 | 0.0 | 0 | 0.0 | 3 | 0.6 |
| ns-variable-attributes | 3 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-attributes | 2 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-class-syntax | 2 | 0.0 | 0 | 0.0 | 1 | 0.2 |
| ns-fcntl-struct | 2 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-pack-pointers | 2 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-builtins-ruled-out | 1 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-hex-float | 1 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-hires-timers | 1 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-defer | 0 | 0.0 | 0 | 0.0 | 0 | 0.0 |
| ns-diagnostics-explanations | 0 | 0.0 | 0 | 0.0 | 2 | 0.4 |

**Entries**

| live entries of docs/not-supported.md | with a text shape | without one (not countable by a scan) |
|---|---|---|
| 161 | 53 | 108 |

XS: 8 % of CPAN's names are XS themselves.  Of 2,365 pure-Perl distributions with a non-core dependency whose closure
was taken, 1,833 (77.5 %) reach an XS distribution through a runtime, build or test requirement; for 198 of those
(10.8 %) every XS distribution reached is known to have a PCL shim or a plain-Perl twin.  CPAN-D and CPAN-R contain
none of the 1,833, so their percentages are of the rest.  The class column is a reading of 14 distributions; the
others count as having no twin.

Listed divergences: 16 of 135 CPAN-R units and 9 of 94 CPAN-D units fail only for a listed reason today.  The widest
construct among the listed entries that a scan can see is a `__DIE__` / `__WARN__` handler, in 13 of 94 distributions'
own files; `DESTROY` is in 12.  The scan finds constructs, and most uses of them work.

A static parse: 4 of the 426 CPAN-R files and none of the 372 CPAN-D files carry #2610 (perl knows a parse fact only by
running code) as their first cause.  Of 18 valid probe programs built for the question, 10 were identical and 8 differed
(`docs/static-parse-limits-review-s512.md`, 2026-10-07).  In the CPAN-R sample 410 `use` lines are unresolved statically;
with the opt-in flag perl answered all but 18 of them in 8 s (the same document, section 5, 2026-12-19).

The first run, medians of 3 on 2026-12-19 (v2-20600): one line 0.20 s, 2,000 lines 17.1 s, a program that loads Moo 19.1 s
(the bench tables under Q3).

NOT MEASURABLE TODAY:

- **How many of the 1,833 would run if PCL used the plain-Perl twins.**  A twin that exists is not one shown to run.
  Decided by: building the CPAN-D closure walk with the shim and twin list as "not XS" and running what it admits.
- **How many distributions meet a listed divergence, not only its construct**: 108 of the 161 live entries have no text
  shape at all.  Decided by: nothing short of running them; the CPAN-D cause table is that measurement for 94.

### (e) Converges, plateaus, diverges

[s558r1, 2027-01-02: CPAN-R5 on MAIN-READY-220: 116 of 143 identical (81.1 %); the three draws before it 75.5 %.
`docs/rosetta-plan.md` 9o.]

The one measurement that tells the three apart is a **fresh draw of a kind already worked**: the first run, by the same rule,
of units nobody has read.  CPAN-R's half B is reserved for it.  Read against half A's first run (46.3 %) and its last
(77.8 %):

| the first run of half B gives | what it means |
|---|---|
| near half A's last score | fixes carry over to units they were not made from: converges, at the rate of (a) |
| between the two, with most failures on listed keys | plateaus, at the listed share of (d) |
| near half A's first score, with causes not seen before | each draw brings its own causes: diverges for that kind |

**Taken 2026-12-22 (CPAN-R2): 70.1 % -- between the two, 47 % of the failures on listed keys: the middle row, with the caveat of "The answers" (the fair first-run figure of half A is 62.5 %, and the intervals overlap).**

It has been taken once ACROSS kinds: from Rosetta's census 4.3 % of fresh programs were predicted to fail for an unseen
cause, and 15.5 % did (`docs/method-review-s545.md` section 3).  It has not been taken WITHIN a kind
(`docs/method-review-s550.md` section 5).

What has changed since `docs/production-readiness-review-s513.md` (2026-10-10):

| fact | then | now |
|---|---|---|
| open tasks | 770 | 1,008 |
| closed / filed a day | 13 / 18 (six days) | 10.8 / 14.0 (W41 to W51) |
| silent wrongs inside the subset | 105, undivided | 5 ordinary and 134 rare |
| EVERYDAY | 114 of 122 | 116 of 122 |
| CPAN board | 183 files, 1,941 ok, 251 not ok | 967 files, 113,199 ok, 1,181 not ok (another population, with Moo and recovery load) |
| samples of programs not written here | Rosetta only, one unrecorded run (478 of 655; `docs/supported-subset.md` 5) | five, each with a recorded history |
| core XS modules "none of these load" | Encode, Storable, Digest::MD5, Hash::Util, Unicode::Normalize, File::Glob, Compress::Zlib | a file under `lib/` for each (six since 2026-10-10 / 15, Unicode::Normalize since 2026-12-19; Compress::Raw::Zlib for the last) |
| `DESTROY` | not run | run at program exit, not at scope exit |
| `caller` | file and line not perl's | perl's by default since MAIN-READY-99 |
| the soak test | not run | run; the server's second hour passes the proposed points |
| its estimate for unsupervised scripts | 2 to 3 months | 10 weeks have passed; criterion 1 stands at 5, not 0 |
| its estimate for pure-Perl CPAN applications | 3 to 5 months | CPAN-D 52.1 % |

## Q3: will it be faster than perl?

Command: `tools/where-we-are.pl bench`, `classes`, `bounds`.  The bench is the recorded exclusive leg of 2026-12-19
(three rounds, best of 3 each), its base tree v2-20600, MAIN-READY-151's code; no new leg was run.  All 77 rows are
appendix B.

**The bench by band (77 rows, median of three rounds, start-up subtracted)**

| band | rows | % | which |
|---|---|---|---|
| faster than perl (< 1x) | 31 | 40.3 | intloop+= 0.31 intloop= 0.29 cfor 0.24 arith 0.25 useint 0.24 arrhash 0.66 fib(27)x 0.25 gcdrec 0.42 fibret 0.24 gcdret 0.35 subret 0.37 methret 0.94 collatz 0.19 strcat 0.99 arrfill 0.59 listcopy 0.34 pushloc 0.29 sortstr 0.75 feread 0.30 feread2 0.30 feread3 0.28 symref 0.73 shiftq 0.38 hashcopy 0.27 boolsum 0.27 boolif 0.26 localvar 0.97 boxarith 0.78 ucshort 0.75 sigarith 0.18 endanch 0.14 |
| 1x to 1.5x | 20 | 26.0 | arrhash-k 1.13 anoncall 1.36 sliceasgn 1.27 sortnum 1.47 json-rt 1.35 regexg 1.25 unshiftq 1.42 splice0 1.41 catmod 1.44 catself 1.09 mapmulti 1.20 mapsingle 1.12 powdigit 1.03 splitcomma 1.20 splitspace 1.39 splitstrre 1.33 fprint 1.49 grepcnt 1.36 listdeclcat 1.27 refderef 1.11 |
| 1.5x to 5x | 21 | 27.3 | methinh 3.98 methpoly 3.66 slices 1.66 fhprint 1.75 fhread 2.69 fhopen 1.70 feargs 2.21 ovlsub 2.67 textproc 2.00 subste 1.88 tiehash 1.56 emptysub 1.56 joinarr 1.64 passarr 1.72 lcbytes 2.91 accum 4.71 accumread 4.38 refderefov 2.04 blessnew 2.39 blessnew-d 2.88 blessdes 1.94 |
| beyond 5x | 5 | 6.5 | methinh3 7.59 moo-objs 5.60 pack 125.14 ovlbool 6.23 packunpk 124.86 |

**Whole processes, median of 3**

| program | wall s | peak MB |
|---|---|---|
| hello | 0.20 | 51 |
| l2000 | 17.06 | 135 |
| moo | 19.06 | 394 |
| moowarm | 4.85 | 432 |
| big300 | 2.13 | 583 |

31 of 77 bench rows (40 %) run faster than perl and 51 (66 %) within 1.5x; 5 are beyond 5x.  The rows are chosen for the
compiler's work and are not weighted by how often a program does each thing.  Start-up is outside them: a warm `hello` is
0.040 s at 27 MB in the same leg, perl's 1.4 to 2.5 ms (`docs/speed-review-s509.md` section 1).

**Speed by class of program**

| class | population | pcl / perl | what the clock holds | date | tree | source |
|---|---|---|---|---|---|---|
| numeric and call-heavy loops | bench rows arith, useint, cfor, fib, collatz, gcdrec | 0.19-0.42x | run only, start-up subtracted | 2026-12-19 | v2-20600 | bench.tsv |
| text processing | bench rows textproc, json-rt | 2.00x, 1.35x | run only | 2026-12-19 | v2-20600 | bench.tsv |
| object code | bench rows methinh, methpoly, moo-objs, ovlbool | 3.98x, 3.66x, 5.60x, 6.23x | run only | 2026-12-19 | v2-20600 | bench.tsv |
| small ordinary programs | 101 everyday programs, warm | median 10.1x | the whole process; 56 % of PCL's time is start-up | 2026-09-27 | v2-2080 | docs/faster-codegen-suggestions.md 0.2r |
| small algorithm programs | 499 Rosetta programs, warm | median 10.2x; 71.7 s against 29.9 s = 2.4x in sum | the whole process | 2026-09-27 | v2-2080 | docs/faster-codegen-suggestions.md 0.2r |
| CPAN test files, run phase | 659 board files | 4.2x in sum; 3.2x without late compiles | transpile, compile and load excluded | 2026-11-16 | c1fe4930 v2-14900 | docs/cpan-runtime-comparison-s541.md 0 |
| CPAN test files, whole file | the board | 33.2x | everything, on a warm cache; a module under -I was compiled from its text at every run then | 2026-11-15 | 381d9063 v2-13750 (MAIN-READY-89) | docs/cpan-speed-comparison-s540.md 0 |
| long-running services | tools/soak, three programs, an hour each | no ratio in time is recorded; the server's second hour passes the five points | memory and descriptors | 2026-12-19 | MAIN-READY-148's batch | docs/soak-test.md |

Whole small programs were at a median of about 10x perl, with 56 % of PCL's time in start-up; the board's run phase was at
4.2x, 29 % of it compiling at run time.

**The known bounds, their levers and the size a document gives**

| bound | lever | size | status | source |
|---|---|---|---|---|
| the regex engine (cl-ppcre) | PCRE2 in place of cl-ppcre | 10-27 % of the profile of json-rt / textproc / podtext; the spike with JIT: 0.915x, 0.880x, 0.972x (subste) and 1.134x (regexg) of today's time | parked | docs/speed-low-hanging-review-s540.md "Not low-hanging"; #71 |
| a string eval is compiled natively on every execution | the cheap compile policy or an interpreter for run-once evals; a compiled-eval cache | 28.1 s of 137.7 s of the CPAN board's run phase; the cheap policy -40 .. -84 % on the files where evals are the run | parked | docs/cpan-runtime-comparison-s541.md 0, 4; #2421 #1410 #2191 |
| JSON::PP's spread profile (boxes, EQUAL tables, per-character work) | none single | about 44 s of the board's 105.3 s excess; 3.2x perl on the micro benchmark | open | docs/cpan-runtime-comparison-s541.md 4 row 1; #4967 |
| modules first required at run time | cheaper validation of a cache entry | 8.0 s of the board's run phase (perl 2.0 s) | open | docs/cpan-runtime-comparison-s541.md 4 row 3; #5065 |
| inherited method lookup by name at each call | a method cache for inherited methods | 3.9-7.9x perl; the measured fix 1.3-1.7x faster | decision | docs/method-lookup-eval-s534.md; #4523-#4525 |
| a lexical that holds a reference is a box | a raw slot holding a reference | boxes are 3-17 % of every profile; 32 % of scalar names are raw today | decision | docs/speed-low-hanging-review-s540.md "Not low-hanging" |
| reference identity through a weak table | an id slot on the referent | refaddr 145 ns, perl 16 ns | decision | docs/speed-low-hanging-review-s540.md "Not low-hanging" |
| Digest::SHA in plain Perl | a host implementation | 706 us per KB, perl's C 1.2 us | open | docs/speed-low-hanging-review-s540.md "Not low-hanging" |
| the launcher before SBCL starts | remember the core name, no version spawn, lazy loads | about 30 ms of a 43-53 ms start | parked | docs/faster-codegen-suggestions.md 0.2r; #2422 |
| the first run after an edit | load existing fasls in a script's build; skip `defpackage` recompiles | everyday first runs 84.8 -> 37.3 s with #2420 | parked | docs/faster-codegen-suggestions.md 0.2r; #2420 #2423 |
| pack / unpack in plain Perl | a rewrite | 125-132x perl on the two bench rows | open | baselines/where-we-are-s553/bench.tsv; docs/speed-review-s509.md 3 |
| the 1 GB heap | none designed | a split into 9.2 million one-character elements dies, perl needs 0.8 GB; 1.3 million: 373 MB against 124 MB | limit | #5518 |
| the binding stack | none in SBCL without a rebuild | recursion ends about 15,000 calls deep | limit | docs/not-supported.md ns-deep-recursion |
| thread-local storage | a run-time option of the image | a program assigning about 3,500 distinct package variables halts | open | #6704 |
| one giant top-level form after a file-level `my` | lifted chunks | superlinear compile; 300 statements 583 MB peak | decision | docs/scaling-review-s552.md 5.2 F1; #6760 |
| SBCL's constraint propagation on a much-assigned raw lexical | `sb-c::*reoptimize-limit*` | superlinear compile; no population figure | decision | docs/scaling-review-s552.md 5.3; #6593 |
| a module's compile keeps its forms' IR until the file ends | split the fasl build | a memory peak; no saving is measured | decision | #6762 |
| the file-lexical promotion pass | done in part (cubic -> per declaration) | Perl::Tidy::Formatter timed out, now 448 s | open | docs/scaling-review-s552.md 4.2 F1; #6741 #6801 |
| runtime scaling (whole-buffer copies, keys in scalar position, value-keyed tables never freed) | the runtime scaling fix batch | per-axis exponents only; no share of a real program's time is measured | open | tasks #6780-#6791 |
| a boxed aggregate element | raw by default since s455 | done | done | docs/boxed-aggregates-design-s455.md |
| two-argument generic arithmetic on unproved numbers | numeric-range facts from the compiler | no measurement exists | open | docs/js-target-plan.md II.1 (the numeric RANGE row) |
| code size and the instruction cache | none designed | no measurement exists | open | - |
| garbage collection share | nursery sizing | 6.8 s of the board's 137.7 s run phase | open | docs/cpan-runtime-comparison-s541.md 0; docs/where-the-time-goes.md 5.14 |

NOT MEASURABLE TODAY:

- **What share of ordinary programs runs faster than perl.**  The two whole-program measurements date from v2-2080
  (2026-09-27).  Decided by: `tools/board-timing.pl`'s method over the everyday and Rosetta programs on main.
- **Memory against perl over a population.**  Single programs only (#5518).  Decided by: the peak RSS column in the same run.
- **The size of three levers**: numeric-range facts, code size and the instruction cache, the fasl build's retention.  No
  experiment exists.
- **Services**: the soak records memory and pauses, no time against perl.  Decided by: a ratio column in `tools/soak.pl`.

## Q4: another target?

Command: `tools/where-we-are.pl layers`, `sizes`, `jshost`.

**Tasks with a closing date from 2026-09-22 on: 829, of them 74 that no commit subject names with a file of a layer; commits in the span: 3387, without a task number in the subject: 1568**

| layer | tasks whose changed lines are mostly here | % of the attributed | tasks that touch it |
|---|---|---|---|
| parser and scoping | 123 | 16.3 | 224 |
| code generation | 170 | 22.5 | 288 |
| runtime | 266 | 35.2 | 447 |
| shims | 52 | 6.9 | 77 |
| harness and tools | 59 | 7.8 | 117 |
| docs | 85 | 11.3 | 85 |

Of 829 tasks closed since 2026-09-22, 74 could not be attributed; of the rest 38.8 % changed mostly the parser, the scoping or
the code generator, 35.2 % the runtime, 6.9 % a shim.  A task's layer is where most of its commits' changed lines are, tests and
generated files left out; a commit naming several tasks is shared between them.  "docs" = no other layer was touched.

**Lines by group**

| group | lines |
|---|---|
| cl: runtime | 51644 |
| Pl: code generation | 32772 |
| Pl: parser and scoping | 31828 |
| cl: generated or data | 13927 |
| cl: test layer | 3267 |
| Pl: other | 184 |

**The twenty longest files**

| file | lines | group |
|---|---|---|
| cl/pcl-runtime.lisp | 50317 | cl: runtime |
| Pl/Parser2.pm | 18199 | Pl: code generation |
| Pl/Parser.pm | 13027 | Pl: parser and scoping |
| cl/pcl-uniprops.lisp | 8539 | cl: generated or data |
| Pl/PExpr.pm | 8323 | Pl: parser and scoping |
| Pl/ExprToCL.pm | 7891 | Pl: code generation |
| cl/pcl-pack.lisp | 4942 | cl: generated or data |
| Pl/VarAnnotator.pm | 2759 | Pl: code generation |
| cl/pcl-test.lisp | 2547 | cl: test layer |
| Pl/Environment.pm | 1960 | Pl: parser and scoping |
| Pl/PPIExpect.pm | 1537 | Pl: parser and scoping |
| Pl/Binder.pm | 1504 | Pl: parser and scoping |
| Pl/PPIBugs.pm | 1179 | Pl: parser and scoping |
| cl/pcl-xs.lisp | 1163 | cl: runtime |
| Pl/Stmt.pm | 1038 | Pl: code generation |
| Pl/InterpScan.pm | 922 | Pl: parser and scoping |
| Pl/PExpr/StringInterpolation.pm | 841 | Pl: parser and scoping |
| Pl/PExpr/Config.pm | 824 | Pl: parser and scoping |
| Pl/ProtoCache.pm | 762 | Pl: parser and scoping |
| cl/skip-registry.lisp | 720 | cl: test layer |

The front end up to and with the code generator is about 64,800 lines, the runtime 51,600.

**What a JavaScript host gives and lacks, as docs/js-target-plan.md says it**

| need | verdict | what the document says | section |
|---|---|---|---|
| boxes, closures, fresh loop bindings | gives | a `let` in a for header is fresh per iteration; closures capture by reference; a box is one small class | Part I "What a Perl variable becomes"; II.1 |
| package variables | gives | plain string keys in a registry: no case folding or escaping of names | Part I |
| `local` | lacks | no dynamic binding: an explicit save and restore in try / finally | Part I |
| exceptions, loop control, return | gives | native `return`, labelled loops, try / catch | II.3 |
| strings and `.=` | gives | V8 ropes make `+=` cheap | II.1 |
| characters above U+FFFF | lacks | strings are UTF-16: an open design item | II.8 |
| integers above 2^53 | lacks | doubles only: BigInt in the corners, and the compiler has no numeric-range fact to choose with | II.1, II.8 item 1 |
| regular expressions | partly | native RegExp for a common subset, PCRE2 (WASM first) for the rest, loud refusals for code blocks: "the single largest item of work" | Part I; II.8 item 3 |
| string eval | partly | on Node the Perl transpiler as a subprocess; in a browser no answer yet | Part I "The honest hard parts" |
| files, processes, descriptors | partly | solid on Node; absent in a browser | Part I |
| start-up and first-run cost | not stated | the document gives no figure for either | - |
| typed numeric loops | partly | int32 / typed arrays need range and homogeneity facts PCL does not prove today | II.1 |
| object identity | gives | identity is the reference itself | II.1 |
| reuse of the present runtime | lacks | the runtime is written again as one .mjs module; its size is not estimated | II.6 |

NOT MEASURABLE TODAY:

- **The size of a JavaScript runtime and its speed.**  The plan document gives neither.  Decided by: its own milestone M0 (a
  reader, a walker and a minimal runtime over the simplest cases; `docs/js-target-plan.md` II.9), scored by
  `tools/ir-conform --backend`, and the numeric bench rows run on it.
- **Which of today's failures another host would remove.**  Decided by: marking each of CPAN-D's 38 cause keys as front end,
  Perl semantics or host; only the keys marked host would go.

## Q5: a working compiler to an intermediate code?

Command: `tools/where-we-are.pl hostshape`; `tools/ir-host-leak.pl` and `tools/ir-inventory.pl` run on 2026-12-22;
`baselines/where-we-are-s553/seam-census.md` is `tools/v2-census.pl`'s output of the same day.
The text pieces and the occurrences are `tools/where-we-are.pl scan-ir`'s, taken the same day on this batch's own commit, whose `Pl/` and `cl/`
are those of `8b9794fa`.

The data form (`pl2cl --emit-sexp`) was printed for all 705 programs of three populations without a refusal by the tool.  The
conformance corpus holds 345 cases: 337 pass on PCL's own target and 8 are listed in `ir-conform/known-fail.tsv` (337 / 0 is
CLAUDE.md "Test Status"); no other backend has run it.

**Pieces of Lisp TEXT the data form of the IR still carries (p-cl-text, at any depth), per population**

| population | files | refused | top-level forms | comment or `use` note | container initialiser | code | files with an initialiser or code | % | files with code | % |
|---|---|---|---|---|---|---|---|---|---|---|
| everyday | 122 | 0 | 1989 | 260 | 439 | 281 | 116 | 95.1 | 62 | 50.8 |
| perl-tests | 111 | 0 | 13729 | 963 | 2312 | 3694 | 106 | 95.5 | 106 | 95.5 |
| pwc | 472 | 0 | 10261 | 1264 | 1561 | 1526 | 458 | 97.0 | 357 | 75.6 |

**The exported vocabulary (788 names, 73 with a Contract tail) by how its meaning is given: names, names met in the three populations, their occurrences**

| the meaning is given by | names | names met | occurrences | % of occurrences |
|---|---|---|---|---|
| a meaning row in ir-spec 10 | 243 | 204 | 40304 | 33.6 |
| an ir-spec 10 row that defines it by its Lisp expansion | 13 | 11 | 21517 | 17.9 |
| no row; the inventory points at another ir-spec section | 532 | 216 | 58206 | 48.5 |
| no row and no pointer | 0 | 0 | 0 | 0.0 |

**Plain host (Common Lisp) or compiler-made names in head position: 55 names, 13614 occurrences; the fifteen most frequent**

| name | occurrences |
|---|---|
| block | 2638 |
| vector | 2041 |
| cons | 1531 |
| let | 1526 |
| progn | 1401 |
| tagbody | 977 |
| lambda | 973 |
| catch | 641 |
| list | 516 |
| setf | 473 |
| quote | 285 |
| make-array | 181 |
| funcall | 104 |
| length | 100 |
| eq | 27 |

**Statements lowered through the v1 text seam (perl-tests): 649 beside 20160 expressions**

| kind | statements |
|---|---|
| Include:use | 230 |
| Scheduled:BEGIN | 146 |
| Include:no | 124 |
| Sub:sub | 89 |
| Include:require | 34 |
| Break:return | 11 |
| End:__END__ | 4 |
| Data:__DATA__ | 3 |
| Scheduled:END | 3 |
| Plain:do | 2 |
| Plain:push | 2 |
| Plain | 1 |

**Call sites that wrap Lisp text as a form (Pl::CLForm raw / raw_wrap, fully named)**

| file | sites |
|---|---|
| Pl/DataForm.pm | 1 |
| Pl/ExprToCL.pm | 3 |
| Pl/Parser.pm | 5 |
| Pl/Parser2.pm | 2 |

- `tools/ir-host-leak.pl`: 111 files, 257,245 tokens, **31 distinct leaked host symbols** (`-` 29 occurrences, `eq` 22, `1+` 16,
  the rest 7 or fewer).
- `tools/ir-inventory.pl`: 788 exported names in 56 families; 73 carry a `Contract:` tail; 19 names have no family.  The host
  kernel a backend must supply is 100 names, 68 constructs (`docs/ir-spec.md` 11b).
- The text seam: 649 statements beside 20,160 expressions over 111 files, against 1,058 beside 20,825 over 120 files at s526
  (`docs/codegen-review-s526.md` section 7).  503 of the 649 are `use`, `no`, `BEGIN` and `END`.
- A piece of Lisp code as TEXT, not a tree, is still in the data form of 50.8 % of the everyday programs, 75.6 % of PWC-A and 95.5 % of
  perl-tests; with container initialisers (`(make-array ...)` as a string) counted too it is 95.1, 97.0 and 95.5 %.
- Of the 120,027 occurrences of a runtime name, 33.6 % have a row in ir-spec section 10 that gives a meaning, 17.9 % a row that
  defines the name by its Lisp expansion, and 48.5 % no row there but a pointer to another section.  The rule is per FAMILY as
  `docs/ir-op-inventory.md` states it; whether each pointed-at section suffices for a backend was not checked.
- Compile-phase forms: 149 of the 649 seam statements are `BEGIN` / `END`.  ir-spec section 11 says a target without a phase split
  may run `eval-when` wrappers in order.

NOT MEASURABLE TODAY:

- **Whether the IR is enough to run a program without Common Lisp.**  Nothing but PCL's own target has consumed it.  Decided by:
  a second consumer over `ir-conform/cases/*.ir`, scored by `tools/ir-conform --backend`.
- **How many conformance cases a backend that cannot read Lisp could reach.**  Upper bounds are at hand: 38 of the 345 `.ir`
  files hold no Lisp text but comments, 237 none but container initialisers.  Decided by: the same consumer.

## Appendix A: the whole series

`tools/where-we-are.pl series --md`.  `s503` .. `s517b` are merges before the MAIN-READY names; `board_on` is the merge the
board was measured on.

**One row per merge (MAIN-READY-N): number/denominator as the status paragraph of that merge states it; empty = not stated; board and companion are measured per ROUND and carried between rounds (board_on = the merge it was measured on)**

| merge | date | gate_rows | sweep | everyday | rosetta | pwc_a | pwc_in | cpan_r | cpan_r_files | cpan_d | cpan_d_files | board_pass | board_on | companion_ok | silent_ord | silent_rare | population changed | source |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| s503 | 2026-10-01 | 9428 | 18714 | 108/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s506 | 2026-10-04 | 9576 | 18728 | 110/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s507 | 2026-10-04 | 9740 | 18731 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s509 | 2026-10-06 | 9770 | 18731 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s510 | 2026-10-06 | 9840 | 18735 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s510b | 2026-10-08 | 9848 | 18735 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s510f | 2026-10-08 | 9893 | 18735 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513a | 2026-10-08 | 9904 | 18736 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s510c | 2026-10-09 | 9980 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s512p | 2026-10-09 | 9986 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513b | 2026-10-09 | 10010 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513c | 2026-10-09 | 10020 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513d | 2026-10-09 | 10052 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513e | 2026-10-09 | 10060 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513f | 2026-10-10 | 10091 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513h | 2026-10-10 | 10091 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513g | 2026-10-10 | 10091 | 18740 | 114/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514a | 2026-10-10 | 10193 | 18740 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514b | 2026-10-10 | 10212 | 18740 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514c | 2026-10-10 | 10214 | 18740 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s513i | 2026-10-10 | 10300 | 18741 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514d | 2026-10-10 | 10320 | 18741 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514e | 2026-10-11 | 10320 | 18741 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s514f | 2026-10-11 | 10320 | 18741 | 115/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s515b | 2026-10-11 | 10492 | 18745 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s515a | 2026-10-12 | 10492 | 18745 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s515c | 2026-10-12 | 10495 | 18745 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s516b | 2026-10-13 | 10504 | 18745 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s516a | 2026-10-13 | 10541 | 18745 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s517b | 2026-10-17 | 10643 | 18746 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -34 | 2026-10-18 | 11043 | 18758 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -36 | 2026-10-18 | 11070 | 18759 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -38 | 2026-10-20 | 11090 | 18759 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -40 | 2026-10-20 | 11190 | 18758 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -43 | 2026-10-22 | 11286 | 18759 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| s527 | 2026-10-24 | 11462 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -44 | 2026-10-24 | 11362 | 18759 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -45 | 2026-10-24 | 11437 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -46 | 2026-10-24 | 11454 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -48 | 2026-10-25 | 11469 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -49 | 2026-10-31 | 11480 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -50 | 2026-10-31 | 11493 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -51 | 2026-10-31 | 11488 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -52 | 2026-10-31 | 11534 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -53 | 2026-10-31 | 11543 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -55 | 2026-10-31 | 11580 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -56 | 2026-10-31 | 11595 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -57 | 2026-10-31 | 11644 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -58 | 2026-10-31 | 11649 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -59 | 2026-10-31 | 11654 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -60 | 2026-10-31 | 11660 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -61 | 2026-11-01 | 11685 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -62 | 2026-11-01 | 11692 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -63 | 2026-11-01 | 11704 | 18761 | 116/122 |  |  |  |  |  |  |  |  |  |  |  |  |  | git: CLAUDE.md |
| -64 | 2026-11-02 | 11711 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -65 | 2026-11-02 | 11722 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -66 | 2026-11-02 | 11733 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -67 | 2026-11-03 | 11745 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -68 | 2026-11-04 | 11819 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -69 | 2026-11-05 | 11832 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -70 | 2026-11-06 | 11847 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -71 | 2026-11-08 | 11860 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -72 | 2026-11-08 | 11878 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -74 | 2026-11-08 | 11888 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -75 | 2026-11-08 | 11903 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -76 | 2026-11-08 | 11910 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -77 | 2026-11-08 | 11932 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -78 | 2026-11-08 | 11942 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -79 | 2026-11-08 | 11950 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -80 | 2026-11-08 | 11956 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -81 | 2026-11-08 | 11957 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -82 | 2026-11-08 | 11963 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -83 | 2026-11-08 | 11975 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -84 | 2026-11-10 | 11990 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -85 | 2026-11-10 | 11998 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -86 | 2026-11-11 | 12009 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -87 | 2026-11-11 | 12018 | 18761 | 116/122 |  |  |  |  |  |  |  | 596/896 |  |  |  |  |  | git: CLAUDE.md |
| -88 | 2026-11-13 | 12047 | 18761 | 116/122 |  |  |  |  |  |  |  | 641/896 |  |  |  |  |  | git: CLAUDE.md |
| -89 | 2026-11-13 | 12077 | 18761 | 116/122 |  |  |  |  |  |  |  | 641/896 |  |  |  |  |  | git: CLAUDE.md |
| -90 | 2026-11-13 | 12084 | 18761 | 116/122 |  |  |  |  |  |  |  | 641/896 |  |  |  |  |  | git: CLAUDE.md |
| -91 | 2026-11-13 | 12121 | 18761 | 116/122 |  |  |  |  |  |  |  | 641/896 |  |  |  |  |  | git: CLAUDE.md |
| -92 | 2026-11-13 | 12131 | 18761 | 115/122 |  |  |  |  |  |  |  | 641/896 |  |  |  |  |  | HISTORY.md |
| -93 | 2026-11-15 | 12156 | 18803 | 115/122 |  |  |  |  |  |  |  | 641/896 | -85 |  |  |  |  | HISTORY.md |
| -94 | 2026-11-15 | 12193 | 18803 | 115/122 |  |  |  |  |  |  |  | 641/896 | -85 |  |  |  |  | HISTORY.md |
| -95 | 2026-11-15 | 12259 | 18803 | 115/122 |  |  |  |  |  |  |  | 641/896 | -85 |  |  |  |  | HISTORY.md |
| -96 | 2026-11-16 | 12277 | 18803 | 115/122 |  |  |  |  |  |  |  | 641/896 | -85 |  |  |  |  | HISTORY.md |
| -97 | 2026-11-16 | 12283 | 18803 | 115/122 |  |  |  |  |  |  |  | 641/896 | -85 |  |  |  |  | HISTORY.md |
| -98 | 2026-11-16 | 12303 | 18803 | 115/122 |  |  |  |  |  |  |  | 661/896 | -95 | 127/528 |  |  |  | HISTORY.md |
| -99 | 2026-11-21 | 12313 | 18808 | 116/122 |  |  |  |  |  |  |  | 661/896 | -95 | 127/528 |  |  |  | HISTORY.md |
| -100 | 2026-11-21 | 12336 | 18808 | 116/122 |  |  |  |  |  |  |  | 661/896 | -95 | 127/528 |  |  |  | HISTORY.md |
| -101 | 2026-11-21 | 12364 | 18808 | 116/122 |  |  |  |  |  |  |  | 661/896 | -95 | 127/528 |  |  |  | HISTORY.md |
| -102 | 2026-11-21 | 12364 | 18808 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -103 | 2026-11-21 | 12372 | 18808 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -104 | 2026-11-21 | 12380 | 18807 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -105 | 2026-11-22 | 12397 | 18807 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -106 | 2026-11-22 | 12418 | 18807 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -107 | 2026-11-22 | 12450 | 18807 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -108 | 2026-11-22 | 12458 | 18807 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -109 | 2026-11-23 | 12471 | 18808 | 116/122 |  |  |  |  |  |  |  | 668/896 | -100 | 128/528 |  |  |  | HISTORY.md |
| -110 | 2026-11-24 | 12490 | 18808 | 116/122 |  |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 20 | 66 |  | HISTORY.md |
| -111 | 2026-11-27 | 12499 | 18808 | 116/122 |  |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 17 | 60 |  | HISTORY.md |
| -113 | 2026-11-27 | 12540 | 18808 | 116/122 | 547/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 24 | 67 |  | HISTORY.md |
| -114 | 2026-11-27 | 12558 | 18808 | 116/122 | 547/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 41 | 61 |  | HISTORY.md |
| -115 | 2026-11-28 | 12573 | 18810 | 116/122 | 561/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 36 | 63 |  | HISTORY.md |
| -116 | 2026-11-28 | 12590 | 18810 | 116/122 | 569/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 35 | 64 |  | HISTORY.md |
| -117 | 2026-11-28 | 12605 | 18810 | 116/122 | 586/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 32 | 62 |  | HISTORY.md |
| -118 | 2026-11-28 | 12608 | 18809 | 116/122 | 591/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 29 | 63 |  | HISTORY.md |
| -119 | 2026-11-28 | 12611 | 18809 | 116/122 | 591/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 29 | 63 |  | HISTORY.md |
| -120 | 2026-11-28 | 12621 | 18809 | 116/122 | 596/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 27 | 62 |  | HISTORY.md |
| -121 | 2026-11-28 | 12645 | 18821 | 116/122 | 606/650 |  |  |  |  |  |  | 670/896 | -108 | 130/528 | 22 | 69 |  | HISTORY.md |
| -122 | 2026-11-29 | 12667 | 18826 | 116/122 | 614/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 19 | 86 |  | HISTORY.md |
| -123 | 2026-11-30 | 12696 | 18826 | 116/122 | 622/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 16 | 90 |  | HISTORY.md |
| -124 | 2026-11-30 | 12715 | 18826 | 116/122 | 626/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 14 | 96 |  | HISTORY.md |
| -125 | 2026-11-30 | 12729 | 18826 | 116/122 | 626/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 13 | 100 |  | HISTORY.md |
| -126 | 2026-12-01 | 12734 | 18829 | 116/122 | 626/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 12 | 102 |  | HISTORY.md |
| -127 | 2026-12-01 | 12735 | 18829 | 116/122 | 626/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 14 | 104 |  | HISTORY.md |
| -128 | 2026-12-01 | 12743 | 18829 | 116/122 | 626/650 |  |  |  |  |  |  | 672/896 | -120 | 132/528 | 13 | 103 |  | HISTORY.md |
| -129 | 2026-12-01 | 12750 | 18829 | 116/122 | 626/650 |  |  |  |  |  |  | 673/896 | -128 | 134/528 | 12 | 108 |  | HISTORY.md |
| -130 | 2026-12-01 | 12760 | 18834 | 116/122 | 626/650 |  |  |  |  |  |  | 673/896 | -128 | 134/528 | 17 | 106 |  | HISTORY.md |
| -131 | 2026-12-01 | 12767 | 18834 | 116/122 | 626/650 | 386/472 |  |  |  |  |  | 673/896 | -128 | 134/528 | 17 | 106 |  | HISTORY.md |
| -132 | 2026-12-04 | 12789 | 18834 | 116/122 | 626/650 | 441/472 |  |  |  |  |  | 673/896 | -128 | 134/528 | 16 | 106 |  | HISTORY.md |
| -133 | 2026-12-05 | 12800 | 18834 | 116/122 | 626/650 | 450/472 |  |  |  |  |  | 673/896 | -128 | 134/528 | 12 | 106 |  | HISTORY.md |
| -134 | 2026-12-05 | 12807 | 18834 | 116/122 | 626/650 | 450/472 | 230/242 |  |  |  |  | 673/896 | -128 | 134/528 | 12 | 106 |  | HISTORY.md |
| -135 | 2026-12-05 | 12818 | 18834 | 116/122 | 626/650 | 457/472 | 235/242 |  |  |  |  | 673/896 | -128 | 134/528 | 12 | 107 |  | HISTORY.md |
| -136 | 2026-12-06 | 12828 | 18834 | 116/122 | 626/650 | 457/472 | 236/242 |  |  |  |  | 675/896 | -136 | 135/528 | 9 | 108 |  | HISTORY.md |
| -137 | 2026-12-07 | 12840 | 18836 | 116/122 | 626/650 | 457/472 | 236/242 | 63/136 | 252/430 |  |  | 675/896 | -136 | 135/528 | 12 | 109 |  | HISTORY.md |
| -138 | 2026-12-07 | 12845 | 18836 | 116/122 | 626/650 | 457/472 | 236/242 | 63/136 | 252/430 |  |  | 675/896 | -136 | 135/528 | 8 | 109 |  | HISTORY.md |
| -139 | 2026-12-09 | 12860 | 18836 | 116/122 | 626/650 | 457/472 | 236/242 | 91/136 | 304/431 |  |  | 675/896 | -136 | 135/528 | 6 | 109 | cpan_r_files 430 -> 431 | HISTORY.md |
| -140 | 2026-12-12 | 12872 | 18836 | 116/122 | 626/650 | 457/472 | 236/242 | 94/136 | 317/430 |  |  | 675/896 | -136 | 135/528 | 4 | 112 | cpan_r_files 431 -> 430 | HISTORY.md |
| -141 | 2026-12-12 | 12879 | 18837 | 116/122 | 626/650 | 457/472 | 236/242 | 99/135 | 331/426 |  |  | 726/967 | -140 | 135/528 | 5 | 112 | cpan_r 136 -> 135; cpan_r_files 430 -> 426; board_pass 896 -> 967 | HISTORY.md |
| -142 | 2026-12-12 | 12890 | 18837 | 116/122 | 626/650 | 457/472 | 236/242 | 99/135 | 331/426 |  |  | 733/967 | -141 | 135/528 | 3 | 114 |  | HISTORY.md |
| -143 | 2026-12-12 | 12895 | 18840 | 116/122 | 626/650 | 457/472 | 236/242 | 99/135 | 331/426 |  |  | 733/967 | -141 | 135/528 | 2 | 114 |  | HISTORY.md |
| -144 | 2026-12-13 | 12930 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 |  |  | 733/967 | -144 | 135/528 | 1 | 115 |  | HISTORY.md |
| -145 | 2026-12-13 | 12952 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 |  |  | 733/967 | -144 | 135/528 | 1 | 116 |  | HISTORY.md |
| -146 | 2026-12-13 | 12971 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 |  |  | 733/967 | -144 | 135/528 | 0 | 119 |  | HISTORY.md |
| -147 | 2026-12-13 | 12976 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 |  |  | 733/967 | -144 | 135/528 | 1 | 120 |  | HISTORY.md |
| -148 | 2026-12-19 | 12994 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 38/94 | 188/372 | 733/967 | -144 | 135/528 | 5 | 128 |  | HISTORY.md |
| -149 | 2026-12-19 | 13003 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 38/94 | 188/372 | 733/967 | -144 | 135/528 | 5 | 128 |  | HISTORY.md |
| -150 | 2026-12-19 | 13028 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 38/94 | 188/372 | 733/967 | -144 | 135/528 | 6 | 131 |  | HISTORY.md |
| -151 | 2026-12-19 | 13041 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 41/94 | 193/372 | 733/967 | -144 | 135/528 | 3 | 131 |  | HISTORY.md |
| -152 | 2026-12-19 | 13078 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 49/94 | 227/372 | 733/967 | -144 | 135/528 | 4 | 131 |  | HISTORY.md |
| -153 | 2026-12-19 | 13086 | 18842 | 116/122 | 626/650 | 457/472 | 236/242 | 105/135 | 360/426 | 49/94 | 227/372 | 733/967 | -144 | 135/528 | 4 | 131 |  | HISTORY.md |
| -154 | 2026-12-19 | 13167 | 18842 | 116/122 | 627/650 | 457/472 | 236/242 | 105/135 | 360/426 | 49/94 | 230/372 | 733/967 | -144 | 135/528 | 5 | 134 |  | CLAUDE.md |

## Appendix B: every bench row

**Every bench row**

| bench | perl s | pcl s | pcl/perl |
|---|---|---|---|
| endanch | 0.0860 | 0.0118 | 0.14 |
| sigarith | 0.1084 | 0.0190 | 0.18 |
| collatz | 1.9570 | 0.3671 | 0.19 |
| cfor | 0.1052 | 0.0250 | 0.24 |
| useint | 0.0970 | 0.0236 | 0.24 |
| fibret | 1.4980 | 0.3657 | 0.24 |
| arith | 0.1499 | 0.0373 | 0.25 |
| fib(27)x | 1.4739 | 0.3634 | 0.25 |
| boolif | 0.2190 | 0.0577 | 0.26 |
| hashcopy | 0.6909 | 0.1895 | 0.27 |
| boolsum | 0.1332 | 0.0358 | 0.27 |
| feread3 | 0.4245 | 0.1178 | 0.28 |
| intloop= | 0.0645 | 0.0190 | 0.29 |
| pushloc | 0.1012 | 0.0298 | 0.29 |
| feread | 0.4166 | 0.1268 | 0.30 |
| feread2 | 0.4126 | 0.1227 | 0.30 |
| intloop+= | 0.0657 | 0.0206 | 0.31 |
| listcopy | 0.5101 | 0.1719 | 0.34 |
| gcdret | 0.1917 | 0.0678 | 0.35 |
| subret | 0.2103 | 0.0780 | 0.37 |
| shiftq | 0.1245 | 0.0471 | 0.38 |
| gcdrec | 0.1903 | 0.0790 | 0.42 |
| arrfill | 0.0490 | 0.0288 | 0.59 |
| arrhash | 0.1309 | 0.0861 | 0.66 |
| symref | 0.0220 | 0.0161 | 0.73 |
| sortstr | 0.0668 | 0.0502 | 0.75 |
| ucshort | 0.1506 | 0.1122 | 0.75 |
| boxarith | 0.1699 | 0.1325 | 0.78 |
| methret | 0.0896 | 0.0840 | 0.94 |
| localvar | 0.1530 | 0.1490 | 0.97 |
| strcat | 0.3011 | 0.2974 | 0.99 |
| powdigit | 0.1556 | 0.1604 | 1.03 |
| catself | 0.1761 | 0.1920 | 1.09 |
| refderef | 0.1075 | 0.1191 | 1.11 |
| mapsingle | 0.9554 | 1.0727 | 1.12 |
| arrhash-k | 0.0565 | 0.0641 | 1.13 |
| mapmulti | 0.6470 | 0.7748 | 1.20 |
| splitcomma | 0.1359 | 0.1627 | 1.20 |
| regexg | 0.3665 | 0.4564 | 1.25 |
| sliceasgn | 0.0261 | 0.0331 | 1.27 |
| listdeclcat | 0.1143 | 0.1455 | 1.27 |
| splitstrre | 0.1349 | 0.1792 | 1.33 |
| json-rt | 0.8886 | 1.2039 | 1.35 |
| anoncall | 0.1548 | 0.2105 | 1.36 |
| grepcnt | 0.0583 | 0.0792 | 1.36 |
| splitspace | 0.1408 | 0.1958 | 1.39 |
| splice0 | 0.0927 | 0.1310 | 1.41 |
| unshiftq | 0.0449 | 0.0636 | 1.42 |
| catmod | 0.1401 | 0.2023 | 1.44 |
| sortnum | 0.0251 | 0.0369 | 1.47 |
| fprint | 0.1379 | 0.2059 | 1.49 |
| tiehash | 0.1539 | 0.2396 | 1.56 |
| emptysub | 0.2224 | 0.3473 | 1.56 |
| joinarr | 0.0686 | 0.1123 | 1.64 |
| slices | 0.0686 | 0.1140 | 1.66 |
| fhopen | 0.5416 | 0.9228 | 1.70 |
| passarr | 0.0987 | 0.1701 | 1.72 |
| fhprint | 0.0620 | 0.1088 | 1.75 |
| subste | 0.0568 | 0.1068 | 1.88 |
| blessdes | 0.2311 | 0.4481 | 1.94 |
| textproc | 0.4371 | 0.8733 | 2.00 |
| refderefov | 0.1088 | 0.2224 | 2.04 |
| feargs | 0.0247 | 0.0547 | 2.21 |
| blessnew | 0.1660 | 0.3970 | 2.39 |
| ovlsub | 0.0396 | 0.1056 | 2.67 |
| fhread | 0.0324 | 0.0872 | 2.69 |
| blessnew-d | 0.1630 | 0.4688 | 2.88 |
| lcbytes | 0.0475 | 0.1383 | 2.91 |
| methpoly | 0.1102 | 0.4036 | 3.66 |
| methinh | 0.0913 | 0.3632 | 3.98 |
| accumread | 0.0024 | 0.0105 | 4.38 |
| accum | 0.0014 | 0.0066 | 4.71 |
| moo-objs | 0.0389 | 0.2178 | 5.60 |
| ovlbool | 0.0710 | 0.4421 | 6.23 |
| methinh3 | 0.0951 | 0.7219 | 7.59 |
| packunpk | 0.0043 | 0.5369 | 124.86 |
| pack | 0.0043 | 0.5381 | 125.14 |
