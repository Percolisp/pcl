# The details plan (s556, #8504): how "getting all the details right" is finished

**READ THIS WHEN THE QUESTION COMES BACK** -- "is PCL viable?", "does this converge?", "why do we find a bug for
every one we fix?", "what is left?".  It was asked by the owner on 2026-12-26 (s556) and has been asked before
(the bug mountain, #5740, 2026-11-28; `docs/where-we-are-s553.md`; the method reviews).  This file is where the
MEASURED answer is kept and updated; `tools/review-calendar.pl` brings it up every third session (row
`details-plan`): the reader then retakes the numbers of section 1 and says which moved.

## 0. Where this stands (updated in place; last: 2026-12-27, s556, main = MAIN-READY-195)

- **The question**, paraphrased: the parser and the compiler are more or less done, what is left is details;
  everything thought of has been tried and a fix still seems to find another bug -- how is this solved?
- **THE TARGET OF THE REVIEW (the owner, 2026-12-27, paraphrased): when everything is evaluated, section 1 must
  give a VERDICT -- is PCL possible at all -- and, if it is, the way there.**  Not a list of methods: a yes, a
  no, or a yes-for-this-and-no-for-that, each with the numbers it rests on and with what would change it.  The
  verdict is given PER KIND of program (plain scripts; scripts with input; CPAN code with core-only
  dependencies; with a pure-Perl closure; with XS in the closure), because the measurements differ by kind, and
  it names the finish line it is judged against (`docs/supported-subset.md`'s exit criteria, or the one this
  plan proposes in their place) and the work and time to reach it.  A "no" for a kind is a legitimate result.
- **The task**: #8504 (the plan), with eight studies #8505 .. #8512.  Each study is a measurement, no fix.
- **Done**: study 1 (section 2, where the bugs come from), study 2 (section 3, how many are left), study 3
  (section 4, the parse compared with perl's own: 13,683 statements of 190 files, none of PCL's groups an
  operator differently -- below 0.22 per 1,000), study 4 (section 5, perl's operator table as a generated matrix:
  20 operators, 10,711 cells, 88.6 % identical, 5 new causes of which 1 ordinary), study 7 (section 8, one
  answerer per question: 21 structural changes ranked, five of them hold 97 of the 203 tasks one change would
  have made impossible), study 6 (section 7, perl's own suite as a worklist: 87 IN tasks own 12,093 rows, two
  of them 92 %; the suite finds about 1 ordinary cause in 16), study 5 (section 6, feature interactions: every place form in
  every place position, 4,966 of 6,126 cells equal perl = 81.1 %, 12 new causes, all rare; the two old fuzzers
  found nothing in 111,460 cases).  **ALL SEVEN MEASURING STUDIES ARE IN** (2026-12-27 01:38).
  **Found on the way and in a fix batch (s556e)**: two ordinary silent wrongs, #8527 (`return X or Y`) and #8540
  (a file name is characters, not bytes).  Study 8 (what "done" means, what each channel costs) is section 9.
- **WRITTEN 2026-12-27: section 1, THE VERDICT AND THE WAY THERE, and section 9 (what "done" means, what a channel
  costs).  ACCEPTED BY THE OWNER the same night (1f): the points and the way stand; the structural changes are all
  to be done; scope-exit `DESTROY` comes back to the owner later; XS is on the stack for when pure Perl works.  THE
  PLAN IS NOW THE QUEUE: its batches are launched in the order of 1c (5).**  THE VERDICT IN TWO LINES: PCL is possible as a Perl for programs that
  need core Perl and pure-Perl modules -- reached for scripts to within its list of limits, a bounded amount of
  work for pure-Perl CPAN code to a stated RATE, never "everything"; it is NOT possible, on this road, as "a Perl
  that runs CPAN", because two thirds of CPAN reaches compiled (XS) code and no detail fixing moves that.  The
  paragraph below is the evidence in short; section 1 is the text to read.
- **The short answer so far** (studies 1 and 2; `docs/method-review-s556.md` section 1):
  - "A bug for every one we fix" is true as a COUNT (0.82 found per fixed) and false for ORDINARY bugs (0.22 and
    falling): what grows is the list of RARE differences (133 -> 210 open), and our own probes and tables file
    most of it -- neighbour probes alone 45 %.  Programs find ordinary bugs (57 % of what they find is ordinary).
  - Plain scripts CONVERGE: the last fresh draws found 1 new cause and then 0 (PWC-A2: 120 of 124); the chance
    that one more draw of plain scripts is clean is about 74 %.
  - Code with dependencies does NOT visibly converge: 2.7 new ordinary silent wrongs per 100 core-only CPAN
    distributions and 4.3 per 100 with a pure-Perl closure; "a draw finds none" is not in sight there, a RATE
    ("below 3 per 100": 100 unread distributions with none, or 158 with one) is measurable.
  - "Details" is not one thing: of 465 wrong behaviours found since s545, 45 % are a missing case of something
    perl has as a closed set, 20 % an interaction of two features that each work, 14 % one question answered in
    two places (but 29 % of the ordinary silent ones), 8 % lexing, 8 % a limit we chose.  No class is over half:
    the plan has three roads -- enumerate by generation, one answerer per question, generated cross products --
    and today's hand tables reach little of it (29 of 208 closed-set bugs, 1 of 92 interactions).
  - "The parser is finished" HOLDS for what could be measured (study 3): operator and list-operator grouping
    agrees with perl's own parse on every one of 13,683 statements of held code.  It is a statement about the
    shapes real files hold: the one real parse bug of the study (`return X or Y`, #8527) came from a hand-written
    line, and bareword, block-or-hash and call-context decisions were not compared.
  - Generating cells from perl's own operator table works and is cheap (study 4), and finds mostly RARE causes:
    it can replace hand tables and neighbour probes, not the draw of real programs.
  - A structural change PAYS when every asker of the question is moved, and not otherwise (study 7): overload
    dispatch as one function took its cluster from 10 of 194 filed tasks to 2 of 490, with no ordinary silent
    wrong since; the builtin class table did not lower its cluster (11 of 198 -> 23 of 486), because readers
    remain that never ask the table (`return` is one: #8527).  So a structural batch's bar is the list of
    askers before and after, plus a guard against a new one.  The rank: place (#7072), bareword (#7073), the
    binding record (#7302), the term reducer (#7670; perl has it as data, `perly.y`), the import record (#7300).
  - Perl's own suite is NOT the road (study 6): of its failing and hidden rows that sit on tasks inside the
    supported subset, two tasks hold 92 % (one huge top-level form, #6760; UTF-16 source, #1693), 79 of the 87
    tasks are rare spellings no held program met, and none of the open ordinary silent wrongs owns a row.  It is
    evidence against "impossible" for the core language -- every stop read is a ruling, a task or a small
    unnamed shape -- and no evidence for "done": the verdict rests on the draws of real programs.  (324,376 of
    the 422,648 rows PCL never prints are ten Unicode-property files our own runner never runs: #8561.)
  - Interactions CAN be generated (study 5): two lists (138 place forms x 54 positions) gave 37 causes, and the
    same grammar would have shown both bugs of tonight's place batch before a program met them.  But all 12 new
    causes are rare: in this cluster generation gives a COVERAGE NUMBER and a GUARD for a structural fix, it does
    not find ordinary bugs.  The two old fuzzers can stop (the eval fuzzer knows 163 shapes and repeats them).
  - THE PATTERN OVER ALL STUDIES: every generated or enumerated method (tables, the operator matrix, the cross
    product, perl's own suite) finds mostly RARE differences, at 0 to 1.4 ordinary per agent-hour; real programs
    find ordinary ones (3.0 per agent-hour on a CPAN draw).  So the ordinary bugs are found by DRAWS, and
    generation is how a class is shown finished and kept finished.
  - Not known yet: whether the CPAN rate falls (two or three draws are not a trend) -- the verdict for code with
    dependencies turns on it.

## 1. THE VERDICT, AND THE WAY THERE (the reviewing session, 2026-12-27; ACCEPTED by the owner the same night: 1f)

Written from sections 2 to 9.  Every number names its section; nothing here was measured again.  The verdict is given
per kind of program because the measurements differ by kind, and a "no" is written as plainly as a "yes".

### 1a. The verdict

**PCL is possible as a Perl for programs that need core Perl and pure-Perl modules.  It is not possible, by the road
this project is on, as "a Perl that runs CPAN".**  The first is close for scripts and a bounded, countable amount of
work for pure-Perl CPAN code, to a stated RATE and never to "everything".  The second is stopped by compiled (XS)
code, not by details: no amount of detail fixing moves it.

| kind of program | today | verdict | it rests on | what would overturn it |
|---|---|---|---|---|
| 1. plain scripts | 96.5 - 97.0 % identical to perl (Rosetta 627 of 650, PWC-A 458 of 472, PWC-A2 120 of 124) | **POSSIBLE, and reached to within its list** | the last fresh draw found NO new cause in 124 programs (3a: 0, interval 0 - 3.0 per 100); what still differs is almost all LISTED (36 of 41 failures in s553's reading; 3 of PWC-A2's 4) | a fresh draw from a DIFFERENT source finding 3 or more new ordinary silent wrongs in 100 |
| 2. scripts with input | 97.3 - 97.9 % (PWC-IN 237 of 242, PWC-FED 290 of 298) | **POSSIBLE, one or two draws from shown** | 1 new ordinary silent wrong in 125 unread programs (3a: 0.8, 0.02 - 4.5) | the same |
| 3. CPAN, core-only dependencies | 75 - 81 % of distributions pass ALL their own tests (CPAN-R 109 of 135; fresh draws 95 of 127, 98 of 128) | **POSSIBLE TO A RATE; "a draw finds nothing" is not in sight** | 2.7 new ordinary silent wrongs per 100 unread distributions (3a: 1.1 - 5.7); at least 151 causes of ours left in that population, 25 seen (3c: 63 - 435); every cause read so far is a detail, none a wall (2, 7h) | three further draw-and-fix rounds after which the rate is not lower (1c gives the rule that ends this without waiting for a trend) |
| 4. CPAN, pure-Perl closure | 64 - 68 % (CPAN-D 60 of 94; fresh 63 of 93) | **POSSIBLE TO A RATE, further away** | 4.3 per 100 (3a: 1.2 - 11.0); at least 77 causes left, 21 seen (3c: 38 - 210); 49 % of the once-met causes sit in the distribution's own code, 37 % in a dependency few others load (3e) | the same; and a widely loaded module whose SECOND cause is a wall (not seen by any count here: 3e) |
| 5. CPAN, XS in the closure | 73 - 74 of 100 pass, but only 38 - 39 of the 59 whose tests load their own code | **NOT POSSIBLE by fixing details** | 56 % of CPAN reaches an XS distribution and 10 % is XS itself (`docs/where-we-are-s553.md` Q2); a random distribution works in about 18 % of draws today and about 25 % with EVERY open task fixed; of those perl could judge with nothing compiled, 31 - 52 % work | a working XS bridge (`pclxs`, parked) or a decision to shim the few XS modules most closures load -- a different project, whose size nothing here measures |

**Three things the question assumed, measured:**
- **"The parser is finished": TRUE for what could be measured.**  PCL groups operators and list operators as perl's
  own parser does on every one of 13,683 statements of 190 held files (4: below 0.22 per 1,000 at 95 %).  Not measured:
  barewords, block-or-hash, call context; and the one parse bug the study found came from a hand-written line.
- **"What is left is details": TRUE, and "details" is three things, not one.**  Of 465 wrong behaviours found since s545
  (2): 45 % a missing case of something perl has as a CLOSED SET, 20 % an INTERACTION of two features that each work,
  14 % ONE QUESTION ANSWERED IN TWO PLACES (29 % of the ordinary silent ones).  Lexing is 8 %, limits we chose 8 %.
- **"We find a bug for every one we fix": TRUE AS A COUNT, FALSE FOR WHAT MATTERS.**  Ordinary bugs: 0.22 found per fixed,
  4 open.  Rare spellings: the list grows (133 -> 214) and OUR OWN finders feed it -- neighbour probes filed 45 % of it
  (2), and every generating method tried this session found rare causes almost only (5, 6, 7).  The mountain is the list
  of rare differences; it is not a queue and it never empties, by construction.

**What "possible" does not include, and never will on this design** (each is a LISTED limit, `docs/not-supported.md`, and
each is a choice of representation, class 4 of 2): `DESTROY` at program exit and not at scope exit; no UTF-8 flag on a
string; recursion about 15,000 deep; 8,192 thread-local slots; perl's regex engine reproduced by translation (code
blocks, backtracking control).  They are 8 % of the wrong behaviours found and almost all of what still differs in
scripts.  A program that depends on one of them does not run right, and no plan below changes that; changing one is
its own decision (the DESTROY one is the owner's open decision #2370).

**Not evaluated here:** speed and memory (`docs/cpan-runtime-comparison-s541.md`: the board's run phase is 4.2 times
perl's; `docs/scaling-review-s552.md`).  Nothing in them was read as "impossible", and nothing in this plan improves them.

### 1b. Why fixing has felt endless, in one paragraph

Two different flows were counted as one.  The flow that decides whether a program runs right -- ordinary bugs -- is found
by RUNNING PROGRAMS WE DID NOT WRITE (57 % of what programs find is ordinary; 3.0 ordinary causes per agent-hour on a
CPAN draw) and it falls.  The flow that makes the task count grow is found by OUR OWN ENUMERATION (tables 11 %
ordinary, neighbour probes 18 %, the operator matrix 1 in 5, the cross product 0 in 12, perl's own suite about 1 in 16)
and it is, for practical purposes, infinite: perl is defined by its implementation, and every enumeration of a corner
finds differences nobody's program has.  Each fix batch probed its neighbours and filed what it found, so each fix
"found" bugs.  The cure is not a better finder.  It is to stop treating the second flow as work to be finished.

### 1c. The way there

**(1) The finders are split by what they are for.**
- **DRAWS FIND.**  The main loop stays the sample of a kind (`docs/rosetta-plan.md`): draw by a fixed rule, one confined
  run, census, fix every ordinary silent wrong and every cause that breaks two or more units.  It moves to WHERE THE RATE
  IS: kinds 3 and 4.  Kinds 1 and 2 get one more fresh draw each from a source not yet read, and then only the round's
  re-run.  Added to the census (3g): the walk with stand-ins for a distribution that stops at a dependency, so the
  causes BEHIND the first are seen.
- **GENERATION SHOWS A CLASS FINISHED AND KEEPS IT FINISHED.**  It replaces hand tables and neighbour probes.  The
  operator matrix (5) is run once whole (about 2.3 CPU-hours and 4 agent-hours; forecast about 60 new causes, about 12
  ordinary with the interval 0 - 67) and then stands in the round as a coverage number per operator.  The place cross
  product (6) is the GUARD of the place change below.  The parse comparer (4) joins the round (four minutes).  What a
  generated table finds that no program has met is a ROW OF THAT TABLE with its cause, not a task.
- **STRUCTURE PREVENTS.**  One answerer per question, in the order of 8b taken by what PROGRAMS met: the bareword
  (#7073), the binding record (#7302), the import record (#7300), the place (#7072), the term reducer (#7670; perl has
  it as data, `perly.y`).  Together they hold 25 of the period's 83 ordinary silent wrongs.  ONE at a time, beside the
  draws.  THE BAR of such a batch (8a, 8e): the list of every asker of the question before and after, all moved, and a
  guard that refuses a new asker -- overload dispatch met that bar and its cluster went from 6 ordinary silent wrongs
  to 0; the builtin class table did not (a reader of `return` never asked it: #8527) and its cluster did not fall.

**(2) What stops.**  New hand tables.  Neighbour probes beyond "the same missing line" (already the rule; now also: a
rare neighbour is NOT filed as a task unless it is silent AND a generated table cannot hold it).  The two old fuzzers
(6: 111,460 cases, nothing new; the eval fuzzer knows 163 shapes).  Perl's own suite as a worklist (7): only #6760 and
the two harness fixes (#8561 #8562) serve anything but its own number.  The sample canary (#8450: measured no).

**(3) The rare list is a LIST.**  A rare difference is listed with an example (a row of a generated table, or an entry
of `docs/not-supported.md`) and is fixed in three cases only: a program meets it (then it is ordinary), a structural
change makes it free, or it is silent and costs a line.  Its count leaves the status line; what is reported is the
coverage number of each table.

**(4) The finish line is a number per kind, and the CPAN line has a rule that ENDS** (section 9 has the table).
- Kinds 1 and 2: two consecutive fresh draws, from different sources, with no new ordinary silent wrong.  Kind 1 has
  one of the two.
- Kinds 3 and 4: a RATE -- fewer than 3 new ordinary silent wrongs per 100 unread distributions, shown at 95 %: 100 with
  none or 158 with one (3f).  Because a falling rate cannot be shown in any affordable number of draws (3g: about 1,900
  units a side), the rule is a BUDGET and not a trend: **four draw-and-fix rounds per kind, about 100 unread
  distributions each; the last round and a half is the measurement.**  If it shows the rate, the claim for that kind is
  made WITH the rate.  If it does not, the rate it shows is written into `docs/STATUS.md` as what a user can expect, and
  the owner decides whether that product is worth more rounds.  Either way it ends.
- Kind 5 is outside the claim.  Its number is reported, counted on the distributions whose tests load their own code.

**(5) The order, as batches.**  Nothing below is launched before the owner's answers to 1e.
1. NOW RUNNING, unaffected: the fix batch of the two ordinary silent wrongs the studies found (s556e: #8527, #8540);
   s555ae (the last two of this morning's four).  After them criterion 1 reads 0 for the first time, if nothing new lands.
2. The round on the merged tip (owed), with the parse comparer added.
3. Draw round 1 of kind 3 and of kind 4 (two batches side by side), each followed by its fix batch.
4. The first structural batch: the bareword (#7073), with the asker-list bar.
5. The operator matrix whole, once (one batch: run, key every differing cell, file only the ordinary).
6. Draw rounds 2 to 4 with a structural batch between each pair: binding, import, place (with the cross product as
   its guard), term reducer.
7. One fresh draw each for kinds 1 and 2 from a new source (the meta review picks it).
8. The harness fixes of perl's own suite (#8562, #8561) and #6760, as one batch when a slot is free: they are the only
   lines of that worklist that serve the exit criteria or expose rows nobody has seen (324,376 of them).

**(6) What it costs, as far as the records say** (section 9).  A fix batch closes a task in a median of 0.83 hours of
wall time (26 batches); a draw with its census is 0.6 to 2.3 agent-hours; a study or a structural design about 300,000
tokens.  Four rounds for two kinds with their fix batches, five structural batches and the matrix are of the order of
25 to 35 batches: about what s555 and s556 merged together.  **That is two to four sessions like this one to the END of
the rule in (4)**, not to "CPAN works".  The hopeful reading of 3a (the rate falls as causes are fixed) puts a clean
kind-3 draw at the 8th further draw (2nd to 18th): the budget of four rounds will most likely end on a stated rate, not
on zero.  That is the expected outcome and it is said here in advance.

### 1d. What would change this verdict

- **For the better:** a fresh draw of kind 3 or 4 after two rounds with no new ordinary silent wrong; the operator
  matrix whole finding few ordinary causes (the surface is then nearly covered); a structural batch whose cluster goes
  to zero as overload's did.
- **For the worse:** a cause BEHIND a first cause, in a module many closures load, that needs something listed as a
  limit (scope-exit `DESTROY` is the candidate: `Scope::Guard`-shaped code, file handles closed by a destructor);
  the rate of kinds 3 and 4 the same after the budget; a kind-1 draw from a new source well below 96 %.
- **Not by any of this:** kind 5.  It changes only with compiled code or shims.

### 1e. The owner's decisions

1. **Is the product "core Perl and pure-Perl modules, to a stated rate"?**  It is what the evidence says is reachable.
   If the product must be "CPAN", the work that decides it is the XS bridge, and this plan is the wrong plan.
2. **The finish line per kind as worded in 1c (4) and section 9** -- in particular the BUDGET for kinds 3 and 4 (four
   rounds each, then the rate is published and the question "more rounds?" is the owner's), replacing exit criterion 2's
   "a held-out sample finds no new silent wrong" for those kinds (line 23 of THE ONE LIST).
3. **Rare differences are LISTED, not queued** (1c (3)): the count of rare silent wrongs leaves the status line; a rare
   neighbour is no longer filed as a task when a generated table holds it.
4. **The order of the structural changes** (by what programs met: bareword, binding, import, place, term reducer) and
   that they run ONE at a time with the asker-list bar.
5. **Scope-exit `DESTROY`** (#2370, open since s539) is the one listed limit that could turn a "possible to a rate"
   into a wall for kind 4.  Recommendation: decide it AFTER draw round 1 of kind 4 has been walked with stand-ins, on
   the count of distributions that stop for it -- a number that does not exist today.
6. **What to do with kind 5**: report its number and leave it, or start the separate evaluation of the XS road (which
   modules, a bridge or shims, what size).  Not part of this plan either way.

### 1f. The owner's answers (2026-12-27, about 01:55; paraphrased)

- **The points and the way are ACCEPTED.**  Decisions 1, 2 and 3 stand as written: the product is core Perl and
  pure-Perl modules to a stated rate; the finish line per kind, with the budget of four rounds for kinds 3 and 4;
  rare differences are listed and not queued.
- **Decision 4 (the order of the structural changes): the order does not matter to the owner -- they all need to be
  done.**  So the five are WORK TO DO, not candidates; the order of 1c stays as the working order.
- **Decision 5 (scope-exit `DESTROY`): to be brought to the owner LATER**, with the count from draw round 1 of kind 4.
- **Decision 6 (XS): ON THE STACK for when pure Perl works.**  Nothing is started; the kind-5 number is reported.
- **The owner's question on decision 3**, and the answer given: is it then not realistic to make PCL more like perl
  itself and so REMOVE the rare differences?  It is realistic for a class that has a finite table (section 1g); what
  is not realistic is emptying a list that our own finders refill.

### 1g. Removing rare differences: what is realistic (the answer to the owner's question)

"Listed, not queued" is about HOW a rare difference is worked, not a statement that PCL stays as far from perl as it is.
- **One at a time, as filed tasks: NOT realistic.**  That is the mountain: 5.3 found per one fixed (s553), and the finders are ours.
- **By the cause, through a generated table: REALISTIC, and it ends per table.**  The twenty operators of section 5
  differ from perl in 1,223 cells that come from only 21 causes (16 known, 5 new); the place cross product of section 6
  differs in 1,160 cells from 37 causes.  Fixing a cause closes all its cells, and the table's number can reach "every
  cell agrees or is ruled".  The whole operator table is forecast at about 60 further causes (19 to 140).  With the
  rare tasks already open that is of the order of 300 causes: at the measured 0.83 hours a task, about as much work as
  everything s555 merged, twice.  It is finite; it serves no exit criterion (no program met these), so it runs BESIDE
  the draws, the causes taken in the order of cells they close.
- **By structure: REALISTIC, and it is the cheapest per difference.**  The 21 structural changes of section 8 would
  have made 203 of the 465 wrong behaviours impossible, most of them rare; where perl has the answer as DATA
  (`perly.y`, `regen/opcodes`, `regen/keywords.pl`, `pod/perldiag.pod`) the port removes the class, not its members.
- **NOT removable on this design:** what follows from a representation we chose (no UTF-8 flag, `DESTROY` at exit, no
  reference counts) -- 8 % of what was found -- and the long tail no table holds, because perl is defined by its
  implementation and not by a specification.

## 2. Where the bugs come from (study s556p1, #8505)

Every task FOUND since s545, one row each: `baselines/details-plan-s556/found-by-class.tsv`.  Read from the task
store on 2026-12-27, tree `33d8ca4a4`.  Records only, nothing was run.

**In short.**  A missing case of a closed set is the largest class, 208 of the 465 rows that are a wrong behaviour
(45 %), not a clear majority.  Interactions are 92 (20 %), second answerers 64 (14 %, an undercount).  The rare list
is not one class.  What sets it apart is who finds it: neighbour probes filed 45 % of it.

### The population

645 tasks have a `created` of 2026-12-01 or later (the day s545 opened; the field has no hour, so that day's s543
and s544 tasks are in), or no `created` and a number of 5960 or above.  Left out: 55 designs, orders, decisions and
method tasks, 9 duplicates, 27 October tasks whose date is text and sorts wrongly.  **554 rows** (262 fixed, 292
open), not the 600 the task expected.
`found_by` is missing in 82: the finder was read from the description.  `frequency` is missing in 30 (`none`; 11 are
harness tasks).  A fixed task is classed from what the fix changed, an open one from its text (column `basis`).  Read for
each: the subject, the mechanism line and an excerpt of the closing note or the cause, not the whole description.

### The classes: the first rule that fits

| class | rule |
|---|---|
| harness | only an instrument, runner, baseline or gate row was wrong |
| other: speed-size | the answer is right; it takes too long or too much memory |
| second-answerer | the question had, or got by the fix, one right answerer, and the fix made a private copy ask it |
| lexing | the source is grouped wrongly: tokens, an operand's extent, a term with no arm in the parser |
| representation | follows from a chosen data model or from what a static compile can know |
| interaction | two features of different tables, or a state such as "first run", each right alone |
| closed-set | a missing or wrong cell of something perl fixes: operator x operand shape, a builtin's answer, a name, a module's surface |
| other: defect | none of these: a coding error, a portability break, not reduced |

**The double pass.**  A random 60 (seed 8505) were classed twice before the rest: **56 of 60 equal, kappa 0.92**.
Three of the four differences were `interaction` in the first pass (two became closed-set, one defect), the fourth lexing against closed-set.
The rule for `interaction` was then tightened: both features must be nameable.  **The two passes were not
independent**: one agent made both in one session (agents launch no agents), with the second in another order, the numbers hidden and
another excerpt shown.  Read 0.92 as an upper bound.

### Table 1: class x channel

| class | program | neighbour probe | audit, read | review probe | table | bar | total |
|---|---|---|---|---|---|---|---|
| closed-set | 84 | 76 | 3 | 15 | 29 | 1 | 208 |
| interaction | 39 | 38 | 1 | 11 | 1 | 2 | 92 |
| second-answerer | 25 | 21 | 11 | 4 | 3 | 0 | 64 |
| representation | 12 | 17 | 3 | 2 | 1 | 1 | 36 |
| lexing | 14 | 15 | 3 | 2 | 1 | 0 | 35 |
| other: defect | 12 | 4 | 6 | 4 | 1 | 3 | 30 |
| *wrong behaviour* | *186* | *171* | *27* | *38* | *36* | *7* | *465* |
| other: speed-size | 18 | 8 | 22 | 3 | 0 | 16 | 67 |
| harness | 6 | 1 | 1 | 1 | 0 | 13 | 22 |
| total | 210 | 180 | 50 | 42 | 36 | 36 | 554 |

program = a sample, a census, the soak, or a re-run of their rows; bar = gate, sweep, companion, CI, bench or
instrument; audit = a source read, the scaling reviews, the audit of not-supported.md.

- Programs and neighbour probes find the classes in nearly the same proportions (closed-set 45 % and 44 % of the
  wrong behaviours, interaction 21 % and 22 %).  What differs is how ordinary the finds are (table 2).
- Tables find their own class almost alone (29 of 36) and ONE interaction.
- Reading the source finds second answerers: 11 of its 27 wrong behaviours.

### Table 2: class x frequency, and silent or loud

| class | rare | ordinary | none | silent | ordinary AND silent | rare, silent, still open |
|---|---|---|---|---|---|---|
| closed-set | 134 | 65 | 9 | 124 | 32 | 65 |
| interaction | 59 | 31 | 2 | 47 | 15 | 30 |
| second-answerer | 33 | 29 | 2 | 51 | 24 | 12 |
| representation | 29 | 6 | 1 | 14 | 2 | 12 |
| lexing | 22 | 11 | 2 | 13 | 4 | 9 |
| other: defect | 17 | 13 | 0 | 10 | 6 | 2 |
| speed-size, harness | 34 | 41 | 14 | -- | -- | -- |
| total | 328 | 196 | 30 | 259 | 83 | 130 |

- **The rare list is not mostly one class**: closed-set is 41 % of it, and half of its silent, still open part (65 of
  130).
- **It is mostly one or two CHANNELS**: neighbour probes filed 147 of the 328 rare tasks (45 %), programs 70 (21 %).
  Ordinary is 57 % of what programs find, 18 % of what neighbour probes find, 11 % of what tables find.
- Second answerers are 14 % of the wrong behaviours and 29 % of the ordinary silent ones (24 of 83); 51 of the 64 are silent.

### Table 3: class x mechanism, the largest clusters

| mechanism | closed-set | interaction | second-answerer | representation | lexing | other | total |
|---|---|---|---|---|---|---|---|
| place-lowering | 30 | 7 | 5 | 1 | 0 | 4 | 47 |
| builtin-answers | 28 | 1 | 1 | 0 | 0 | 1 | 31 |
| static-import-facts | 8 | 6 | 8 | 5 | 0 | 1 | 28 |
| shipped-module-surface | 24 | 0 | 1 | 1 | 0 | 1 | 27 |
| glob-stash-model | 8 | 6 | 1 | 9 | 0 | 2 | 26 |
| raw-slot-verdict | 7 | 4 | 9 | 0 | 0 | 1 | 21 |
| bareword-resolution | 2 | 6 | 9 | 0 | 2 | 2 | 21 |
| tap-layer | 12 | 5 | 2 | 2 | 0 | 0 | 21 |
| operand-grammar | 2 | 1 | 2 | 0 | 16 | 0 | 21 |

Four share the sixth place; `speed` (47) and `tooling` (21) are not clusters of wrong behaviour.  Three clusters are
closed sets almost alone (builtin-answers, shipped-module-surface, place-lowering: 82 of 105), and hold 39 % of the
class.  raw-slot-verdict and bareword-resolution are second answerers first; glob-stash-model is a representation.

### What a fix closed beside its own task

| class | fixed | other tasks closed by the same fix | fixes that closed any | per fix |
|---|---|---|---|---|
| closed-set | 110 | 13 | 12 | 0.12 |
| second-answerer | 46 | 9 | 7 | 0.20 |
| interaction | 34 | 5 | 4 | 0.15 |
| lexing | 15 | 6 | 3 | 0.40 |
| the rest | 57 | 3 | 3 | 0.05 |

29 fixes closed 36 others, 14 of them older than the period or
duplicates.  A closing note must NAME the other task to be counted, so this is a lower bound.  A second-answerer fix closes little more
than a missing-case fix; the lexing row rests on three fixes.

### What it says for the plan

- **#8508 (tables) has the largest share to reach: 45 % of the wrong behaviours, 41 % of the rare list.**  "Over
  half", the task's condition for making it the main road alone, is not met, and is too close to rule out: at the second pass's
  shift (3 of 60 more to closed-set) the share would be about 51 %.
- **The tables we have caught 29 of the 208.**  84 were found first by a program.  How many of those lie in a cell a
  table could hold is not in the records.
- **#8509 (generated programs) can reach 20 %**, and the tables found one of those 92.
- **#8511 (one answerer) can reach at least 14 %, and 29 % of the ordinary silent wrongs.**  The class shows only when
  a fix is made: 46 of the 224 fixed wrong behaviours (21 %) but 18 of the 241 open ones (7 %).  Some of that gap is
  selection, since several batches of s555 went looking for second answerers.
- **#8507 (the parser)**: grouping errors are still 8 %, 11 of the 35 ordinary.
- No single cure is shown to reach half.  The three together reach at most 364 of 465 (78 %).

### What the records cannot say

- Whether a class is running dry: a class count needs a denominator (cells, sites, pairs), which #8508, #8509 and
  #8511 measure.
- How reproducible the classes are to another reader: a second agent classing the same 60 would tell.
- How much the channels' shares are effort: hours or tokens per channel are not recorded by task (#8512).

Table 1 again: `perl -F'\t' -lane 'next if /^#/; $n{$F[1]}{$F[2]}++; END { for $c (sort keys %n) { print join " ", $c, map { "$_=$n{$c}{$_}" } sort keys %{$n{$c}} } }' baselines/details-plan-s556/found-by-class.tsv`
(the file's header names the columns; the classes are hand work and live only there).

## 3. How many are left: a forecast from the draws (#8506, s556p2, 2026-12-27)

**Records only; nothing was run.**  Every number is a row of `baselines/details-plan-s556/forecast.tsv`, made by
`tools/draw-forecast.pl` (tree `33d8ca4a4`; the task store of 2026-12-27) from the cause tables AS THEIR CENSUS WROTE THEM
(`git show`, because later edits take fixed rows out), the manifests and the tasks' own silent / frequency marks.  The tool is
in `tools/` because the rate below has to be taken again at every draw: a new draw is one line of its table.
A unit is a program (kinds 1, 2) or a distribution (3 to 5); a cause is a key of the cause column, duplicates merged, harness rows left out.
Intervals are 95 %.

### 3a. The answer, per kind

"New" = an ordinary silent wrong the census of a draw FILED, with a row of its own or found behind one.

| kind | newest draws | new ordinary silent wrongs per 100 units | chance that one more draw is clean at that rate | forecast |
|---|---|---:|---:|---|
| 1 plain scripts | PWC-A2: 0 in 124 | 0 (0 - 3.0) | 74 % of 100 programs | **more likely clean than not; it already was once** |
| 2 input scripts | PWC-FED: 1 in 125 unseen programs | 0.8 (0.02 - 4.5) | 41 % of 100 | about even; one find is no rate |
| 1 + 2 | 1 in 249 | 0.4 (0.01 - 2.2) | 60 % of 100 | |
| 3 CPAN, core only | R2 + R3: 7 in 255 | **2.7 (1.1 - 5.7)** | 5 % of 128 | **not in sight at this rate** |
| 4 CPAN, pure closure | D2: 4 in 93 | **4.3 (1.2 - 11.0)** | 4 % of 93 | **not in sight at this rate** |
| 5 CPAN, XS closure | X2: 0 in 100 | 0 (0 - 3.7) | 71 % of 100 | not forecastable: one clean draw, and 41 of its 100 distributions are admitted by files that load none of their code |
| 3 to 5 | 11 in 448 | 2.5 (1.2 - 4.4) | 10 % of 100 | X2's 0 is no evidence of a lower rate than the others' (chance 9 %) |

**Is the CPAN rate falling?  The records cannot say.**  The first draws of kinds 3 to 5 filed 15 in 330 units (4.5 per 100; 2.5 -
7.5), the later ones 11 in 448 (2.5; 1.2 - 4.4): lower, with overlapping intervals (one-sided chance about 9 %), and three of the 15 were
PCL's own Test::More.  Kind 3 alone reads 5.9, 1.6, 3.9.  Two or three draws of a kind are not a trend.

**How many draws away, then?**  It rests on an assumption the data do not test.  If the rate stays: never, except by luck (about one draw in
twenty for kinds 3 and 4).  If it falls as 1 / (units read), which is what a long flat tail gives when every cause met is fixed and none is
added (the hopeful assumption), the first draw as likely clean as not is the **8th further one for kind 3 (interval: 2nd to 18th)**, the **7th for kind 4 (1st to
20th)**, and the 1st to the 7th for kind 5.

### 3b. The discovery curves: how many causes after how many units

In the order the rule drew the units (Rosetta: the task's number); in brackets the mean over random orders.

| draw | units | after 1/4 | 1/2 | 3/4 | all | of all: ordinary silent |
|---|---:|---:|---:|---:|---:|---:|
| Rosetta | 650 | 21 (20) | 34 (33) | 42 (43) | 51 | 30 |
| PWC-A | 472 | 4 (8) | 11 (12) | 17 (16) | 19 | 6 |
| CPAN-R | 137 | 9 (14) | 20 (24) | 32 (32) | 39 | 8 |
| CPAN-R2 | 132 | 13 (11) | 20 (20) | 31 (29) | 37 | 2 |
| CPAN-R3 | 134 | 14 (10) | 19 (19) | 24 (27) | 35 | 5 |
| CPAN-D | 94 | 6 (12) | 17 (20) | 30 (28) | 35 | 3 |
| CPAN-D2 | 93 | 10 (10) | 21 (20) | 26 (28) | 35 | 3 |
| CPAN-X | 100 | 11 (10) | 22 (18) | 29 (25) | 31 | 4 |
| CPAN-X2 | 100 | 6 (6) | 12 (11) | 16 (15) | 19 | 0 |

PWC-A2, PWC-IN and PWC-FED (3, 7 and 6 causes) are in the data file.  No CPAN curve bends inside a draw by more than a random order would: the
last quarter of the units still brings 2 to 11 causes.

### 3c. Seen once, seen twice, and the estimate of the unseen

Chao = the bias-corrected incidence form, S + ((m-1)/m) Q1(Q1-1) / (2(Q2+1)); a LOWER bound by construction.  Good-Turing = Q1/m, the
unseen causes the next units meet.  "Ours" = tasks; the listed entries are apart.

| draw | causes met in 1 / 2 / 3+ units | f1/n: next meeting is a new cause | ours seen | ours in all, at least | unseen causes per 100 further units, ours | listed |
|---|---|---:|---:|---:|---:|---:|
| Rosetta | 29 / 10 / 12 | 26 % | 46 | 84 (61 - 144) | 4.3 | 0.2 |
| PWC-A | 10 / 6 / 3 | 12 % | 12 | 17 (13 - 40) | 1.5 | 0.6 |
| PWC-A2 | 2 / 1 / 0 | too few | 1 | no estimate | 0.8 | 0.8 |
| PWC-IN | 5 / 1 / 1 | 42 % | 3 | 4 (3 - 18) | 0.8 | 1.2 |
| PWC-FED | 4 / 0 / 2 | 31 % | 2 | no estimate | 0.3 | 1.0 |
| CPAN-R | 27 / 5 / 7 | 30 % | 22 | 45 (28 - 104) | 10 | 10 |
| CPAN-R2 | 32 / 3 / 2 | 71 % | 22 | 85 (41 - 229) | 16 | 9 |
| CPAN-R3 | 30 / 3 / 2 | 71 % | 25 | 151 (63 - 435) | 18 | 5 |
| CPAN-D | 27 / 4 / 4 | 40 % | 24 | 58 (34 - 137) | 18 | 11 |
| CPAN-D2 | 29 / 4 / 2 | 63 % | 21 | 77 (38 - 210) | 20 | 11 |
| CPAN-X | 22 / 8 / 1 | 54 % | 26 | 41 (31 - 74) | 17 | 5 |
| CPAN-X2 | 13 / 5 / 1 | 50 % | 14 | 25 (17 - 61) | 10 | 3 |

Read: in the later draws of kinds 3 and 4 about two of three failures are by a cause met once.  The heads are gone; what is left has no repeats to select by.

**The split (tasks only), causes seen, of them met once:**

| draw | ordinary silent | ordinary loud | rare silent | rare loud |
|---|---:|---:|---:|---:|
| CPAN-R | 8, 6 | 13, 8 | 0 | 1, 0 |
| CPAN-R2 | 2, 1 | 10, 9 | 4, 4 | 6, 6 |
| CPAN-R3 | 5, 5 | 3, 3 | 10, 8 | 7, 7 |
| CPAN-D | 3, 2 | 14, 9 | 5, 5 | 2, 1 |
| CPAN-D2 | 3, 2 | 11, 10 | 2, 2 | 5, 5 |
| CPAN-X | 4, 2 | 16, 9 | 4, 4 | 2, 2 |
| CPAN-X2 | 0 | 7, 3 | 4, 4 | 3, 3 |

**An estimate of the ordinary silent wrongs left is not forecastable from these records**: per draw it rests on 0 to 6 causes met once
(CPAN-R3: 15 in all, interval 7 to 59).  It would take a draw that meets several of them twice; no CPAN draw met more than two.

**What the estimators assume, and why it is shaky here.**
- *Units are independent.*  They are not.  With the AUTHOR as the unit PWC-A's estimate goes from 25 to 38 causes (24 - 91), so a
  script estimate is too low by about a third.  The closures of kinds 4 and 5 share most of their code (3e).
- *One population.*  Each draw is of other code than the draw before.  A cause fixed between two draws cannot be met twice, so draws must NOT
  be pooled for f1 and f2; every estimate above is within one draw.
- *A failing unit shows all its causes.*  It shows the first per file.  Causes that entered a table AFTER its census, by edit, against
  the census's own: CPAN-D 29 beside 35, CPAN-R 15 beside 39, CPAN-X 10 beside 31; scripts 0 to 4.  Some are regressions and re-keyings.
  For CPAN every count here is therefore low once more, for kind 4 by up to a factor near two.
- *The marks are today's*, and frequency was given more freely as `rare` from CPAN-R2 on (0 rare silent in CPAN-R, 10 in CPAN-R3): the
  fall of the ORDINARY rate after the first draw may be partly the mark.

### 3d. Does the estimate hold?  Scored on the draw that followed

The causes the second draw should show that the first did not (Good-Toulmin), and what it showed:

| pair | predicted, all | shown | predicted, ours | shown | predicted, listed | shown |
|---|---:|---:|---:|---:|---:|---:|
| PWC-A -> A2 | 2.2 +- 1.7 | 2 | 1.6 +- 1.4 | 1 | 0.6 +- 0.9 | 1 |
| PWC-IN -> FED (125 unseen programs) | 2.4 +- 2.3 | 3 | 1.1 +- 1.4 | 2 | 1.3 +- 1.8 | 1 |
| CPAN-R -> R2 | 23.9 +- 10.9 | 31 | 11.9 +- 8.1 | 22 | 12.0 +- 7.4 | 9 |
| CPAN-R2 -> R3 | 29.0 +- 11.9 | 29 | 18.0 +- 9.2 | 23 | 11.0 +- 7.6 | 6 |
| CPAN-D -> D2 | 24.8 +- 11.4 | 27 | 15.9 +- 9.4 | 19 | 8.9 +- 6.4 | 8 |
| CPAN-X -> X2 | 15.0 +- 10.9 | 13 | 10.0 +- 10.0 | 10 | 5.0 +- 4.4 | 3 |
| CPAN-X2 -> X3 | 8.9 +- 8.4 | 9 | 7.9 +- 7.2 | 5 | 1.0 +- 4.3 | 4 |

**For all causes together it holds in six pairs of six** (the four CPAN pairs: 93 predicted, 100 shown), so f1 is a usable forecast of the
next draw's TOTAL.  For our own causes it reads low (56 predicted, 74 shown in the CPAN pairs; CPAN-R -> R2 outside its interval), and for the ordinary silent ones it fails (R2 -> R3: 0
predicted, 5 shown).  It also says that the work between two draws from other sources (the board, tables, probes) did not visibly thin what the next draw finds.
**The listed entries are a small set**: they are seldom fixed, so two draws are close to a clean recapture (Chapman): about 34 to 40 entries in kind 3,
25 in kind 4, 11 in kind 5 (15, 14 and 5 seen in one draw).

### 3e. Where the unseen mass sits: the dependencies against the distribution's own code

Kind 3 has no dependency but core perl.  For kinds 4 and 5 each (distribution, cause) pair was read by hand
(`forecast-where.tsv`; the rule: the innermost perl file, not PCL's, whose statement goes wrong).

| draw | all meetings: own / closure / core / unknown | causes met ONCE: own / closure / core / unknown |
|---|---:|---:|
| CPAN-D | 20 / 41 / 6 / 1 | 16 / 10 / 0 / 1 |
| CPAN-D2 | 23 / 13 / 3 / 7 | 11 / 10 / 3 / 5 |
| CPAN-X | 14 / 20 / 6 / 1 | 11 / 9 / 1 / 1 |
| CPAN-X2 | 12 / 12 / 1 / 1 | 7 / 5 / 1 / 0 |
| all | 69 / 86 / 16 / 10 (48 % closure) | 45 / 34 / 5 / 7 (**37 % closure, 49 % own**) |

**The weight**: over the 387 closures of the four manifests, how many load the culprit.  In the first draws 6 of 18 and 6 of 14 culprits are loaded by ten closures
or more (Moo 93, Package-Stash 79, B-Hooks-EndOfScope 61, Type-Tiny 48, Sub-Exporter 34, Mojolicious 25); in the second 1 of 11
(strictures 14) and 2 of 10 (URI 63, a listed cause; Class-Data-Inheritable 21).  The median culprit is loaded by 3 to 7.  384 of the 707
dependencies stand in one closure only, but a dependency that a further closure loads is one no closure held in only 9 % of the loads.
So the widely loaded modules have been met and their first causes found; the unseen mass is the distributions' own code and
dependencies few others load.  A cause BEHIND the first one in a widely loaded module is not seen by this count.

**The check of the hand reading.**  One reader; NOT classed twice blind before the rest, which departs from the frame.  In its place a
program classed every pair from the census note alone: 146 of 171 agree (85 %).  The 25 others were read again; in most the note does not
name the module and the task or the closure line does, and the hand reading was kept.  Ten pairs are `unknown`.

### 3f. What it says for exit criterion 2 (line 23 of THE ONE LIST)

- **Kinds 1 and 2**: "a draw finds none" is a form that can be met, and kind 1 met it once.  With the two draws together the rate is below 2.2 per 100.
- **Kinds 3 to 5**: "a draw finds none" would be met by luck or after many draws.  A RATE can be measured.  The units it takes to
  show one with 95 % confidence (one-sided):

| the rate to be shown | units when none is found | when one is found |
|---|---:|---:|
| below 5 per 100 | 60 | 95 |
| below 3 per 100 | 100 | 158 |
| below 2 per 100 | 150 | 237 |
| below 1 per 100 | 300 | 474 |

  Today's records already show kinds 3 to 5 together below 4.4 per 100; one draw of about 100 can show nothing lower than 3.

### 3g. What is not forecastable from these records, and what would make it so

- **Whether the CPAN rate falls**: one more draw per kind does not settle it.  To tell 2.5 per 100 from half of it (80 % power, two-sided 5 %)
  takes about 1,900 units on each side; to tell 4.5 from 2.5, about 1,370.  A decision that waits for a trend waits for ever.
- **Kind 5's rate**: a second draw of 100 counted on the distributions whose tests load their own code.
- **Kind 1 for unread authors**: only the reserved part can say; it was not read, counted or listed.
- **The depth behind the first cause**: the walk with stand-ins (`docs/method-review-s553.md` 3), done once (Mojolicious) and never as a census step.

## 4. Is the parser finished: PCL's grouping against perl's own (study s556p3, #8507)

A feasibility measurement on 200 files and ONE fact, how operators and list operators group.  Taken 2026-12-27 on
MAIN-READY-194 (`4b876416d`).  One row per file: `baselines/details-plan-s556/parse-compare.tsv`.

**In short.**  It can be measured, and cheaply.  **13,683 statements of 190 files were compared; 1 differs, and the difference is
Deparse's own rewriting; 0 are PCL's.**  With 95 % confidence that is fewer than 0.22 mis-groupings per 1,000 statements of code like this.
"Finished" does not follow: the comparer's own smoke program, written by hand, held an ordinary silent mis-grouping that none of the
200 files contains (`return X or Y`, #8527), and of five known open wrongs of nesting it saw one and a half.

### How it compares

`docs/method-review-s545.md` 4 found whole trees not comparable: Deparse's text and PCL's are too far apart.  That holds for comparing
the two texts.  Here **both sides are perl's text**: PCL's tree is written back into the SOURCE as parentheses, and `perl -MO=Deparse,-p,-l`
prints the file with and without them.  Where PCL groups as perl does, the parentheses change nothing and the two texts are equal, so every
rewriting of Deparse (folded constants, turned modifiers) cancels.  No table of normalisations, nothing tied to the emitted Lisp.

- PCL's side: a module loaded into `pl2cl` from outside (`-MPclTree`, nothing under `Pl/` changed) sees each expression node that is
  LOWERED, finds its tokens' places in the file, and puts `( )` around each operator with its operands and around a list operator's arguments.
- The s545 prototype compares decisions (which word is a call, `/` as division) through about 40 rules tied to the emitter, and is blind to nesting.
  This one compares nesting.  They complement each other.

### The files, and how much of them is compared

The rule, written before the draw: 50 files of each stratum by SHA-256 of `s556p3:<stratum>:<path>`, at most 5 per board distribution, none replaced.

| | Rosetta | PWC-A | PCL's `lib/` | board dists' `lib/` | all |
|---|---:|---:|---:|---:|---:|
| files | 50 | 50 | 50 | 50 | 200 |
| perl cannot compile it standing alone | 0 | 0 | 5 | 5 | 10 |
| statements compared (perl's count) | 1,294 | 960 | 5,589 | 5,840 | 13,683 |
| parentheses written from PCL's trees | 1,210 | 805 | 4,860 | 4,485 | 11,360 |
| operators in those files | 1,261 | 644 | 4,053 | 3,512 | 9,470 |
| ... grouped by a tree and compared | 996 | 432 | 2,907 | 2,260 | 6,595 |
| ... `=` split off at the statement level | 187 | 178 | 1,085 | 1,215 | 2,665 |
| ... not compared | 78 | 34 | 61 | 37 | 210 |
| **statements that differ** | 0 | 0 | 0 | 1 | **1** |

- The ten: 3 need a newer compiled module than the box has, 2 a module not installed, 5 are shims with constructs only PCL has.
- perl's two outputs had the same number of statements in all 190 files, so they align without a rule.
- A right side after a statement-level `=` is parenthesised as one unit (1,789, all files).  Not compared: `foreach` ranges (85), statement-level `OP=`, and
  a few `use constant` bodies.  One file (names outside ASCII) gave no tree positions; its 12 statements count as compared but carry no parentheses.

### Every disagreement, read

| pass | what was shown | count | verdict |
|---|---|---:|---|
| first two | the program missed the end of `map {...} qw(...)`: perl refused the text | 12 | the comparer: fixed |
| | a missed ternary; `bless({}, $c)->m` read past its `)` | 2 | the comparer: fixed |
| | only the `#line` number moved; addresses of code references in `%^H` | 3 | the comparer: fixed |
| last | `index(...) >= 0` as a condition | 1 | **Deparse's rewriting**: it prints `!= -1` and an extra pair of parentheses |
| all | a grouping of PCL's that is wrong | 0 | -- |
| the smoke program | `return X or die` | 1 | **PCL wrong: #8527**, ordinary, silent |

#8527: perl reads `(return X) or Y`; PCL returns the value of `X or Y`.  Five of the held copies of Test::Builder's `_is_dualvar` have it
(`return $numval != 0 and ...`), and a line search of the held source found no other harmful one: ordinary code, but not frequent.

### Would it have seen an error?

**Planted errors.**  The compiler's own tables were bent in memory and the 150 files of the three foreign strata run again (144 can report a difference; 5 cannot compile, 1 has no tree):

| planted | files whose grouping changed | of them reported | reported statements |
|---|---:|---:|---:|
| `||` binds tighter than `+` | 17 | 17 | 25, and 3 refused by perl |
| `defined` takes a list | 11 | 11 | 30, and 1 refused |
| `ref` takes a list | 9 | 9 | 30 |
| `.` binds tighter than `*` | 2 | 2 | 2 |
| `scalar` takes a list | 2 | 2 | 2 |
| `&&` looser than `||`; `eq` tighter than `==` | 0 | -- | -- |

**All 41 were reported.**  The last row is the warning: in 144 files no statement mixes `&&` and `||` without parentheses, so an error there
would have been invisible.  A sample measures the shapes it holds.  (A sixth plant, `==` below `?:`, sent the bent compiler out of memory; void.)

**Known open wrongs of nesting**, one line each: seen #6309 and half of #8202 (`$#$r--`, not `$#{ $r }++`); not seen #404 (filetests
through parentheses), #5700 = #7781 (`&$c->(...)`), #1692 (`=~` over a ternary).  The reasons: a postfix chain's own nesting is taken from the text, not from
PCL's tree, and a tree built from made-up tokens has no place in the file.  The first can be written out (`(&$c)->(...)`); the second is a blind spot.

### The other facts of the task

| fact | perl's side | PCL's side | sites in the 200 files |
|---|---|---|---:|
| grouping of operators | parentheses of `Deparse -p` | the tree | 10,321; measured above |
| where a list operator ends | the same | the call node's last argument | 2,546; measured above (2,423 written out) |
| `/ % & * <` operator or term | the same; a wrong reading does not compile | the operator node | 867; measured where PCL says operator |
| what a bareword became | `f()`, `'f'`, `'F'->`, a handle | funcall, string, class, filehandle node | 750; same device: respell it as `f()`, `'f'`, `F::->`, `*F` |
| block or anonymous hash | `+{` against a block | `hash_init` or a compiled block | 346; same device: write `+{` or `{;` |
| the context of a call | flags in `B::Concise`; no spelling in the source | the node's context | 7,826; `scalar(...)` covers one direction only, the rest needs `Concise` and a match by line and name |

The sites are token counts (upper bounds) over all 200 files.  The last three rows are designs, NOT measured.

### What it adds to the prior work

- The #2610 detector (`docs/detector-measurement-s513d.md`) works at RUN time and only for a sub installed while compiling.  Here perl has
  run the `use` lines before it prints, so a wrong extent from a missing prototype shows with nothing run beyond compilation, for every operator.
- Of the families in `docs/static-parse-limits-review-s512.md` it should show A, B, C and F where they change a grouping (argued, not measured); not D (the filtered
  text is another text), not E, and not string evals.  Code inside an interpolated string is not compared.

### All held source: what it would cost and show (an ESTIMATE from the 200)

| | |
|---|---|
| held `.pl .pm .t`, unique by content (the samples, their closures, the board's build directories, `lib/`, `perl-tests/`, `everyday/`) | 16,124 files, 1.50 M code lines |
| statements, at 0.80 per code line | about 1.2 M |
| time, at 1.13 s a file (0.94 PCL, 0.19 perl; shared box, confined) | about 5 hours in one process |
| differences by Deparse's rewriting, at 0.07 per 1,000 | about 90, probably of few kinds |
| mis-groupings of PCL | none expected from this sample; at most about 260 (95 %), about 440 if only the foreign strata count |
| the comparer's own errors | 17 in 13,683 at first contact, 0 after the corrections; new shapes will bring more |

The 200 files are half scripts by count and mostly modules by statement; two thirds of the held files are tests (`.t`), a stratum not sampled.

### Which way it points

- **"Parsing is done" can be stated with a number** -- so many statements compared, so many differ, each listed -- for grouping and list-operator
  extent.  Today's number is 13,683 / 1 / 0.  It is a number about the shapes held, not about the grammar.
- **For the round**: it needs no expected output and no table that follows the emitter, and 200 files take four minutes.  What it lacks is what a
  tool needs: a baseline of read rows, the postfix chain written out, the bareword and block facts.
- **Its yield on held code looks low**; its first find came from a program written for the grammar.  The device takes any source, so
  generated statements (perl's own `perly.y` productions crossed) can be its input as well as files.
- It says nothing about lowering: a right tree lowered wrongly is the matrix's question (section 5).

**Not measurable here**: the rate in test files (draw a stratum of them); bareword, block and context disagreements (the table's designs built);
trees with no place in the file (PExpr would have to keep the origin of the tokens it makes).

## 5. The semantic surface as a matrix (study s556p4, #8508)

perl's operator table x operand value x context, twenty operators of it generated and run against perl.  Taken on
2026-12-27, tree `323f4fbdf` (generation v2-25150), perl 5.40.3.  Data: `baselines/details-plan-s556/op-surface.tsv`
(all ops) and `op-matrix-20.tsv` (the twenty).

**In short.**  Generation is cheap to run: 10,711 cells cost 13 CPU-minutes.  It found five causes that no task held,
one of them ordinary.  Most of what differs is already known: 1,223 cells differ, and 1,031 of them have one of eleven
open tasks or a ruling as their cause.  The whole table is about 120,000 cells and 2.5 CPU-hours.  What it costs is
the reading of its causes, not the run.

### The operator table

`regen/opcodes` of perl 5.40.3 has **422 ops**.  The class was given by hand, one spelling per op; perl's own optree
confirmed that the spelling reaches the op for all but three (the `class` feature's).

| class | ops | no closed-set table has cells about it |
|---|---|---|
| an operator with operands (`$x + $y`, `rename`, `-g`) | 291 | 66 |
| spelled, no operand (`time`, `wantarray`) | 30 | 17 |
| control or declaration syntax (`return`, `last`, a signature) | 31 | 26 |
| perl's own variant of another op's spelling (`i_add`, `schop`) | 36 | 36 |
| internal: no program spells it | 34 | 34 |

- Of the 291, 34 more have cells only with an OVERLOADED operand (`+`, `<`, `eq` ...): what they do with a plain number
  or string is in no table.  So 100 of 291 lack cells with ordinary operands.
- 49 of the 291 occur in no cell at all, not even as scaffolding (a constant-folded op is not seen, so a few of these
  may be there).
- 262 names of PCL's runtime implement the 291.  25 ops have none: 15 are ruled out (SysV IPC, `ioctl`, `syscall`, DBM
  files, `chroot`), 3 are reference aliasing, 7 are `builtin::` functions kept in `lib/`.

### The size

The pool has 30 values: the 26 of the task (its integer beyond 64 bits taken as a number and as a string, its
references as six kinds) and four ordinary ones (3, -3.7, an existing file's name, a directory handle).  There are 8
contexts: void, scalar, list, boolean, in a string, a `foreach` alias that is written, assigned to, `local`.

238 operators can be run; 53 are left out by the tables' own exclusion list (processes, sockets, SysV IPC, network
names) or by a ruling (`~~`, reference aliasing).

| | cells |
|---|---|
| every operand x every operand x context | 48.8 million (nearly all from the 7 operators with four operands) |
| pairwise: every pair of two operands, and of operand and context | about 124,000 |
| the same in the contexts perl accepts | about 116,000 |
| in today's tables, about the twenty operators below | 506 |

### The twenty operators

Rule, fixed before the first run: the 238 in perl's order, every eleventh.  An operator with one operand got all its
cells, one with two the pairwise cover.  `chop` and `sort` are list operators and got two operands.

| operator | cells | same | ruled | open | causes of the open cells |
|---|---|---|---|---|---|
| `oct`, `stat` | 360 | 360 | 0 | 0 | |
| `*`, `~.`, `pack` | 1,980 | 1,768 | 212 | 0 | |
| `>`, `ne`, `print`, `-g`, `-C` | 2,340 | 1,866 | 72 | 387 | #1391 (and 15 cells of the clock) |
| `bless` | 900 | 891 | 0 | 9 | #2015 |
| `chop` | 841 | 728 | 0 | 112 | #7853, #7098 (and 1 cell where perl is wrong) |
| `ucfirst` | 180 | 176 | 0 | 4 | #2092 |
| `keys @$x` | 180 | 168 | 0 | 12 | #5161 |
| `sort` | 900 | 856 | 0 | 44 | #1391, #5620, **new** |
| `&&=` | 870 | 763 | 0 | 107 | **new**, **new** |
| `fileno` | 180 | 145 | 0 | 35 | #1391, #220, #5123, #5759 |
| `rename` | 900 | 899 | 0 | 1 | **new** |
| `closedir` | 180 | 40 | 0 | 140 | #5813, #1391, #220 |
| `getservbyport` | 900 | 828 | 14 | 58 | **new** |
| **total** | **10,711** | **9,488 (88.6 %)** | **298** | **909** | 11 known, 5 new |

- "Ruled" is the address of a reference used as a number (272), integers without a 64-bit limit (17), `pack`'s pointers (9).
- 435 of the 909 open cells are ONE known cause: an operator's constant result is read-only in perl (#1391).
- Five operators are done (nothing open), and five more differ only by #1391.

**The five new causes:**

| cause | cells | frequency | where it is kept |
|---|---|---|---|
| a file name is characters, not bytes: `readdir` and `glob` of `café.txt` print a wrong byte, `-e "café.txt"` misses it, `open ">"` creates a doubly encoded name | 1 | **ordinary**, silent | #8540 |
| `local ($x &&= 1) = 2` is a dropped statement | 106 | rare, loud | here |
| infinity or NaN as an integer operand dies with SBCL's own message (`getservbyport(9**9**9, "tcp")`, also `chr`) | 58 | rare, loud | here |
| `sort(KON, $y)` with a constant first: perl sorts the string "KON", PCL takes it as the comparator and loses it | 10 | rare, silent | here |
| `$1 = $1` dies; perl lets it pass | 1 | rare, loud | here |

The ordinary one was half known: #2685 asks since October whether strings from the system are bytes, for `@ARGV` only, and
calls it low.  Nobody had measured a file name.  Two known ones deserve a second look: `use constant CLASS => "Foo"; bless {}, CLASS` makes an
object of class "CLASS" (#2015, no frequency set), and #2092.

### The yield

| finder | new causes | ordinary | machine | agent |
|---|---|---|---|---|
| this matrix, 20 operators | 5 | 1 | 0.22 CPU-h | about 0.7 h, the generator included |
| hand table, builtins' failure values (s555e) | 12 | 1 | not recorded | about 1.7 h |
| fresh draw CPAN-R3 (s555c) | 16 | 7 | not recorded | about 2.3 h |
| fresh draw PWC-A2 (s556d) | 0 | 0 | not recorded | 0.6 h |

Per CPU-hour the matrix gives 23 new causes, 4.6 of them ordinary; per agent-hour 7 and 1.4.  CPAN-R3 gives 7 and 3.0
per agent-hour, s555e 7 and 0.6.  The hours of s555c and s555e run from their brief's commit to their last one.  **One
ordinary find is one find**: its 95 % interval is 0.03 to 5.6 per twenty operators.

### What it says for the plan

- **Generation can replace HAND TABLES and neighbour probes for rare causes; it does not replace the draw.**  It finds new
  causes as fast as a CPAN draw, but one in five is ordinary against seven in sixteen.
- **The coverage number exists**: per operator, cells that agree or are ruled, of cells generated.  Today: 5 of 20 done.
- **The whole table**: about 116,000 cells, 2.3 CPU-hours, under 1.5 hours at four jobs beside other work.  Scaled from the
  twenty, 238 operators would give about 60 new causes (19 to 140) and about 12 ordinary (0 to 67).  That assumes that
  causes do not repeat between operators; 14 of the 16 open ones were seen in one operator only, so it is not far off, but
  the sample is small.  The keying took about 20 minutes for twenty operators, so roughly 4 agent-hours for all.
- **Two changes before a full run**: the `foreach` alias context as a table of its own (it repeats #1391 in every
  operator with a constant result), and a reference's address kept out of arithmetic.

### What it cannot say

- Warnings and messages: a cell compares output and "it died".  77 cells differ on stderr alone and were not read.
- The SPELLING of an operand: every value sits in a `my` variable (or `$1`, `$_`, a constant).  A literal, a package
  variable, an element or a call compile to other code in PCL and were not varied; `places` does that for writers.
- `use integer`, control syntax, and interactions of two operators (#8509).
- `=` and `local` as contexts: perl refuses them for 19 of the twenty.
- How often a listed cause was assigned wrongly: the keys are rules over operator and operand (each rule read on a few
  of its cells), not a reading of all 1,223.

**Made with** `scratch/s556p4/` of the study's worktree: `ops-spelling.txt` and `choose.pl` (the list, the rule),
`gen.pl` (pool, contexts, cells; it runs on `tools/closed-set/ClosedSet.pm`: 219 batches, none lost), `diffs.pl` and
`key.pl` (causes), `opwalk2.pl`, `pclmap.pl` and `subj.pl` (the operator table), `size.pl`.

### The whole table (s556m, 2026-12-27, #8539)

All 238 operators, 99,563 cells, 75 minutes in three legs at four jobs, 1.9 CPU-hours.  The section above is the study's and unchanged; the tool, the commands and the list of
causes are in `docs/closed-set-reads-s543.md` "s556m", the data in `baselines/op-matrix.tsv`.

| | the twenty (study 4) | the whole table |
|---|---|---|
| cells perl accepts | 10,711 | 98,987 |
| identical | 88.6 % | 86.5 % |
| identical or ruled | 91.4 % | **92.5 %** |
| operators done | 5 of 20 | **138 of 238** |
| causes in all | 21 | 77 |

The twenty held 435 cells of one cause (#1391, the `foreach` alias); that context is a table of its own now (op-alias: 1,640 cells, 951 identical, 491 of
the 689 others are #1391).

**The forecast, scored.**

| | forecast | measured |
|---|---|---|
| new causes | about 60 (19 to 140) | 50: the study's 5 and 45 more |
| ordinary among them | about 12 (0 to 67) | **2**: the study's #8540 and #8587 |
| CPU | 2.3 hours | 1.9 hours (and 0.6 for operators run again after a merge) |
| keying | about 4 agent-hours | about 1.3 |

- **The number of new causes held, a little under the estimate; the number of ordinary ones is inside its interval and far under its middle.**  The interval
  came from one find in twenty operators.  The 218 other operators gave one.
- The 45 are 41 causes of the matrix, 3 that only the alias table shows, and one that s556e repaired while this batch ran
  (a user name with a wide character); #8587 is one of the 41 and is fixed since (s556f).  Of the 41, 28 were seen in one operator only, so the assumption that causes do not repeat was roughly right.
- **10 causes hold 81 % of the differing cells.**  The first is a ruling (`strict refs` through a string).
- What it says for the plan: what is left sits, the two ordinary causes apart, in operands a program rarely passes (infinity, a
  number beyond 64 bits, a string where a handle belongs), and more than half of the unruled cells are LOUD (3,958 of 7,392).
- For removing rare differences by the cause (1g): `#8538`'s integer coercion (1,733 cells in 29 operators) and the numbers out of a system call's range
  (340 cells, 9 operators) are one helper each; `#661` and `#5813`, a builtin on something that is no handle, are one question (1,241 cells).
- The matrix also scored three merges.  The whole run stood on MAIN-READY-195 and the 55 file and handle operators were run again on -197: s556e's #8540 made 59
  cells right and 49 wrong, all 49 the names of bytes that are not UTF-8 which it had listed (`ns-system-string-flag`).  No other cell of the 55 changed class.
  78 operators (files, handles, and those whose operand may be a bare word) were run once more on -199: s556f (#8587) and s556s1 (#7073) made 22 cells right,
  in `bless`, `sort` and `open`, and none wrong.  The other 160 operators are checked on -199 by the standing sixteenth: 5,989 of its 6,920 cells identical, 0 new, 0 fixed.

## 6. Feature interactions: the two fuzzers, and a cross product for one cluster (study s556p5, #8509)

Taken on 2026-12-27, tree `323f4fbdf` (generation v2-25150), perl 5.40.3.  **s556b's place fixes of 2026-12-26 are in
this tree**; a second run is of `dfb63fda3`, before them.  The grammar: `tools/closed-set/place-cross.pl` (not in
`run-all`).  Data: `baselines/details-plan-s556/place-cross-lists.tsv` (the two lists, written before the first run) and
`place-cross.tsv` (every differing cell with its cause).

**In short.**  The two old fuzzers are used up: the whole list of one and a CPU-hour of the other show nothing new.  The cross product of place
forms and place positions finds much and nothing ordinary: 1,160 of 6,126 cells differ, from 37 causes, 12 of them new
and all 12 rare.  On the tree before s556b the same lists show both bugs that batch was made for.  So a cross product is
a good COVERAGE number and guard for a cluster under repair; in this cluster it is not a source of ordinary bugs.

### The two fuzzers we have

| | programs | cases | differ | causes | new | CPU |
|---|---|---|---|---|---|---|
| `difftest-ops.pl` (a fixed list) | 1,060 | 1,060 | 1 | 1 (`ns-split-lhs-limit`) | 0 | 0.10 h, the whole list |
| `difftest-eval.pl` (random, seeds 1 to 276) | 276 | 110,400 | 0 | 0 | 0 | 1.00 h |

- The first has no second hour: its list is fixed, and 11 more snippets are refused by perl.
- The second repeats itself.  With names and numbers erased it knows 163 shapes; 104 come with the first seed, all 163
  within twenty seeds, none in the next eighty.  Its seven axes are seven templates.
- Noise: none.  Both compare a value printed in brackets or behind a tag, and references are masked.
- Both ran confined, one process at a time.

### The grammar of place-lowering

138 forms x 54 positions = 7,452 cells, generated, 50 to a program.

- **Forms**: 26 atoms (`my`, `our`, a captured variable, `$_`, `$_[0]`, elements, missing elements, dereference chains,
  `$#a`, `substr`); 21 wrappers (parentheses, three ternaries, an assignment, one in a ternary arm, one assigned again,
  `.=`, `||=`, `++`, `do`, `||`, `&&`, `//`, `local`, `local` with a value, two lists, a list slice, `x`, `scalar`), each on
  4 atoms; 28 aggregates, slices and lists.
- **Positions**: 3 reads, 11 assignments, `local`, `undef`, 9 `foreach`, 7 `map` / `grep` / `first`, 7 arguments, `++`, `=~`,
  `chomp`, `chop`, `push`, `splice`, `->{x} =`, `\`, `substr`.

| | cells |
|---|---|
| perl refuses the cell | 1,326 |
| **equal to perl** | **4,966 of 6,126 (81.1 %)** |
| differ | 1,160: 925 silent, 222 loud, 13 dropped statements |
| ... of a known open task (23 causes) | 886 |
| ... listed in `not-supported.md` (2 causes) | 118 |
| ... **new (12 causes)** | **134** |
| ... noise: the cell names one place twice in a statement | 22 |

18 of the 53 open tasks of the cluster come out of the lists unaided.  Eight causes hold two thirds of the
cells: a wrapper that hands on a copy fails in every position that writes (`||` / `&&` / `//` 138, a third store #8421 137,
a refused `local` 116, strict refs #2103 100, `do { }` #1008 97, `x` #7873 77, a list slice #8141 73, #7850 46).

**The new causes, all rare:**

| cause | cells | |
|---|---|---|
| a list or aggregate assignment as the operand of a modifying operator: `(@a = (5, 6)) .= 7` dies, `(@h{"k","j"} = (5, 6))++` counts wrong | 35 | both |
| `substr($h{k} = "abc", 0, 1) = "z"` writes a copy (a plain variable is right) | 24 | silent |
| a list as a scalar operand: `($y, ($h{k})) .= 7` dies; perl takes the last item | 24 | both |
| a ternary of SLICES as a target or operand | 9 | silent |
| `($c ? ($x \|\|= 5) : $y) = 7`, and an assigning ternary, inside another ternary target: dies | 8 | loud |
| `push @{ @a }, 7`: perl dies under strict refs, PCL pushes | 7 | silent |
| `(@a, $h{k}) = (7, 8)`: an element or slice after an array dies with a Lisp type error (a plain variable is right) | 6 | loud |
| `my @l = (@a[0, 1] = (7))` gives one item, perl two | 6 | silent |
| `my ($m, $o) .= 7` refuses the whole program with an internal message | 5 | loud |
| `(($h{k} \|\|= 5)) = (7, 8)` stores 7, perl 8 | 4 | silent |
| `($h{k})->{x} = 7` with the element missing dies; without the parentheses it is right | 3 | loud |
| `for (++$x) { $_ = 7 }` on a `my` scalar writes a copy | 3 | silent |

"Rare" was checked and not assumed: patterns for the shapes that look like code somebody writes (`s/^\s+// for ($h{a}, $h{b}) =
split ...`, which is #7850, the same over a slice, `chomp` of either, `substr` of an assignment, `(@a, $h{k}) =`,
`($h{k})->{x} =`, `\(my (...))`, `for (++$x)`) hit their control lines and no place in the samples' sources, the
installed perl libraries and the CPAN build directories.  **No task was filed.**

### Would it have found s556b's bugs?

| | |
|---|---|
| s556b's 147 probe forms: the grammar makes the same tree | 63 |
| ... the same wrapper and position on a sibling atom or operator | 35 |
| ... not made | 49 |
| cells of the `places` table inside the cross product | 532 of 1,416 |
| cells that differ on `dfb63fda3` and are right today | 450 |
| cells that are right on `dfb63fda3` and differ today | 3 (`((P = 5) = 6)->{x} = 7`: perl dies, PCL now lives) |

- **Both of the batch's bugs are in the 450**: #7742 (an assigning ternary as a target) and #8143 (a parenthesised `map` / `grep` list),
  the second in every element form.  The three tasks (#7742 #8143 #8234) are marked rare.
- The 49 not made: two wrappers at once 11, a reading block 9, statement modifiers and string evals 8, scalar or tail
  context 6, tied 5, the untaken arm 4, evaluation counts 3, others 3.  Two wrappers at once would be about 95,000 cells and 2 CPU-hours.
- The mapping of the 147 is by hand and was done once.  The author had read the batch's summary, not its probes, before
  writing the lists: "unaided" is meant with that limit.

### The yield

| finder | new causes | ordinary | machine | agent |
|---|---|---|---|---|
| `difftest-ops.pl`, all of it | 0 | 0 | 0.10 CPU-h | minutes |
| `difftest-eval.pl` | 0 | 0 | 1.00 CPU-h | minutes |
| **the cross product** | **12** | **0** | 0.14 CPU-h | about 0.4 h, lists and causes included |
| the operator matrix (section 5) | 5 | 1 | 0.22 CPU-h | about 0.7 h |
| fresh draws of CPAN kinds, four together | 53 | 28 | 3.0 h of legs | not recorded for all |
| ... CPAN-R3 alone (s555c) | 16 | 7 | 0.67 h of leg | about 2.3 h |
| fresh draw PWC-A2 (s556d) | 0 | 0 | not recorded | 0.6 h |

Per CPU-hour the cross product gives 84 new causes, per agent-hour 30, ordinary none.  The rates are not a speed that lasts: the
product is finite, and a second run finds nothing.  A CPAN draw gives 9 ordinary ones per hour of leg.  Zero ordinary of twelve
leaves, at 95 %, a share of up to 22 %.

### What it says for the plan

- **Interactions CAN be generated**: 37 causes from two lists, where the ten tables had caught one interaction in all.
- **It is a method for closing a cluster, not for finding ordinary bugs.**  Its finds go to the rare list, which the plan
  wants shorter.  Its use is the number: *every place form in every place position, 4,966 of 6,126 equal*.  A structural
  fix (one `lvalue -> place` function, `docs/mechanism-clusters-s553.md`) should move it by hundreds of cells, and 450
  moved with one batch.
- **The two fuzzers can stop.**  Neither earns a place in the calendar; the first is a cheap guard (6 minutes).
- **Which cluster next**, if any: the clusters with the most ordinary interactions in section 2's data are `lexical-cell-identity` (9
  interactions, 3 ordinary, all silent), `bareword-resolution` and `phase-model` (6 and 3 each).  `place-lowering` had 7 and 1.

### What it cannot say

- Whether another cluster would give ordinary finds: one cluster was measured.
- Warnings: 147 cells differ on stderr alone and were not read; 143 of them are deaths with another text or line.
- Every cell runs in a sub, on `my` containers mostly.  File scope, `our` and tied containers are one atom or none.
- One cell per cause was read closely, the rest assigned by a rule over form and position (40 drawn at random: 39 right, the other
  corrected); a second cause hidden under a
  known one would not show.

## 7. Perl's own suite as a worklist (study s556p6, #8510)

Records first, 2026-12-27, tree `b15d9d008` (the code of MAIN-READY-195), then 26 one-file runs (`tools/run-perl-suite.pl --jobs 1`) of
the files where a count or a cause mattered.  Data: `baselines/details-plan-s556/suite-worklist.tsv` (kinds `task`, `file`, `unexplained`;
its header says how each number is made).  Nothing was fixed and no baseline row edited.

**In short.**  87 IN tasks own 12,093 rows of perl's suite, and two of them own 92 %: #6760 (one file of 6,891 rows that never runs) and #1693
(source files in UTF-16, 4,192).  The other 85 own 1,010, a median of 4 each: there is no cheap head after the second line.  Almost none of it
serves the exit criteria: 79 of the 87 were never met by a program we hold.  The suite's largest number, 327,949 rows, is our runner's, not PCL's.

### 7a. What the rows are

| | rows that run and fail: listed | not listed (1) | rows never produced |
|---|---|---|---|
| IN tasks (87) | 987 | 3,716 | 8,516, of which 1,126 stop elsewhere (7c) |
| tasks that are OUT (13) | 374 | 7,641 | 50,721 |
| tasks for the owner's decision (4) | 50 | 1 | 7 |
| tooling tasks (13), the harness among them | 42 | 0 | 327,983 |
| not supported, parked | 3,747 | 1,818 | 35,242 |
| closed tasks, no key, unexplained | 44 | 1,974 | 209 |

(1) The baseline lists at most 500 rows of a file and none of a file that times out; these come from the per-file counts (1,854 in the last line are thread files that perl skips).  The task's "1,446 rows
keyed on IN tasks" is 1,508 today by the same count, listed failing and listed missing rows together: a floor.

### 7b. The IN tasks, ranked by rows a fix would pass or expose

"Hidden" = never produced; **what those rows will be is unknown**.  Weight: the task's own `frequency`; without one, the task's rule: rare unless a
row of a sample, the CPAN board or EVERYDAY is keyed on it.

| | task | fail | hidden | weight | the file still stops there? |
|---|---|---|---|---|---|
| 1 | #6760 one large form exhausts the heap | 0 | 6,891 | **ordinary** | yes (`re/reg_fold.t`, one string eval of 6,891 statements) |
| 2 | #1693 a UTF-16 source file | 4,192 | 0 | rare | runs; every UTF-16 row fails |
| 3 | #1648 `= state (LIST)` in mid-statement | 6 | 177 | rare | yes; #1649 stands behind it |
| 4 | #1582 `my %h = (..), my (..) = f({%h})` | 0 | 106 | rare | yes, the whole file is refused; one rule with #1583 (7 rows) |
| 5 | #1694 five dropped statements of `comp/parser.t` | 0 | 93 | rare | yes, at the first of the five |
| 6 | #1710 a bundle: `io/`, `run/` | 65 | 0 | rare | -- |
| 7 | #1816 a `-X` overload under stacking | 57 | 0 | rare | -- |
| 8 | #8563 lexical subs, seven shapes | 24 | 10 | rare | yes |
| 9 | #1717 `Tie::Hash::NamedCapture` | 17 | 14 | rare | yes |
| 10 | #2054 `*CORE::GLOBAL::require`, `do`, `readline` | 11 | 14 | met by a program (CPAN-X) | one of two stops |

Lines 1 to 10 are 11,677 of the 12,093 rows; 3 to 10 are 594.

| weight | tasks | fail | hidden |
|---|---|---|---|
| ordinary by its field | 1 (#6760) | 0 | 6,891 |
| met by a program | 4 (#2054 #1436 #1290 #1391) | 15 | 17 |
| rare by its field, met once or twice | 3 (#1924 #1929 #1685) | 3 | 17 |
| rare, met by none | 79 | 4,685 | 465 |

- **Exit criterion 1 (ordinary silent wrongs) gets nothing from this list**: none of the four that were open this morning (#7562 #7563 #8527 #8540) owns a
  row of perl's suite.  The fifth is new and came from an unexplained row (7e).
- **#6760 is the one line that serves both**: programs meet it (a distribution of CPAN-D did, until s555k), and its fix lets 6,891 rows of case folding run.  Case folding
  is partly a listed limit, so many of them may fail.
- The rule can be wrong per task.  A text search of the held samples for 25 of the spellings found most in 0 to 5 distributions or programs; the
  frequent ones (`/o` 37, four-argument `select` 40, `(caller N)[3]` 17) are mostly not the failing case.

### 7c. The recorded cause of a stop is often old

The files of 16 IN tasks with hidden rows were run (two only transpiled; 1,618 rows; `re/reg_fold.t`, read by s556u, is not among them).  The counts were exact in every file but one
(`op/inccode.t`, two rows better).  The CAUSE was not: **four tasks hold 1,126 of the 1,618 hidden rows, 70 %, that stand behind something else today**.

| task, file | hidden | what stops the file |
|---|---|---|
| #1720, `re/pat.t` | 974 | `(?(?{ code })yes\|no)`, a ruled limit (ns-regex-code-blocks), not "one failing assertion" |
| #1682, `comp/proto.t` | 121 | `f +(@a), @b` under a `\@` prototype passes the first ELEMENT (silent, rare, no task), not a bareword |
| #1721, `re/pat_rt_report.t` | 28 | `(*:B)`, ruled (ns-regex-control-verbs) |
| #1922, `op/pos.t` | 3 | `(?{ })`, ruled |

Two more outside the IN tasks: `base/lex.t` (120, recorded as code blocks, which are only announced: the refusal is `s/${s|||;\""}not //`, line 330) and
`op/lvref.t` (201, keyed on the closed #1579; today #4823).  A shortfall row should be read again when the file's abort message changes.

### 7d. The files that stop, time out or never run

| file | exposes | what stops it, what unblocks it |
|---|---|---|
| `re/uniprops01-10.t` | 324,376 | HARNESS #8561.  Linking the one missing file is not enough: with it in reach no row came in 600 s (a 170,050-line file), so it must be split too |
| `re/reg_mesg.t` | 3,348 | HARNESS #8562: a helper of about 25 lines.  Unknown what the rows will be; the helper and ONE run would tell |
| `lib/croak.t` | 225 | HARNESS #6460, a second missing helper |
| `re/reg_fold.t` | 6,891 | timeout; #6760 |
| `re/regexp*.t` (6) | 7,584 | timeout; #1714, OUT: `.X(.+)+X` takes 2^n in the regex engine; a step limit would unblock all six.  They run the same table, so about 1,264 different tests |
| `uni/variables.t` | 42,387 | timeout; #1750, OUT; one string eval per code point, one rule |
| `op/gv.t`, `uni/gv.t` | 231 | timeout; the listed internals of a typeglob, #1651 |
| `re/speed.t` | 4 | timeout; parked, an optimisation |
| `op/lvref.t` | 201 | not transpiled; #4823, proposed OUT; a second refusal behind it |
| `base/lex.t` | 120 | not transpiled; line 330; no task of its own (#382 names it) |
| `run/runenv.t`, `comp/our.t` | 113 | not transpiled; #1582 and #1583, one rule |
| `run/switchd-78586.t` | 2 | not transpiled; `-d`, ruled |
| `op/taint.t` | 0 | not transpiled (a form over 64,000 characters); nothing to gain, this perl skips the file |
| `op/pack.t`, `op/list.t` | 14,722 and 73 | never run since s320 (#160) and **in no count of the suite**; `pack.t` only because it stood behind `list.t` |

**What the `uniprops` rows would be is partly known** (s556u's sample, in #8561): of 5,484 rows taken from the generated file PCL passes 2,388 (44 %).  In the 2,653 rows
that test a property, 2,011 pass and every other one is a refusal to compile, never a wrong set.  The kinds were sampled at different rates, so 44 % must not be
scaled to the whole.  Rulings hide rows too: 34,912, of which `uni/fold.t` 18,072 behind one call of `charnames::viacode`.

### 7e. The 52 unexplained rows, read

Fifteen are `$/` set to a forbidden value (#2405, rare).  Fifteen are `@INC` hooks and a tied `@INC` element (rare, no task).  Eight, in two files, are five
further causes: #1693, `require(v5.5.630)` dying with an SBCL type error, `use bytes`, the order of a tied FETCH, a glob assigned a string that starts with `*`.  Seven are the
instrument's (numbering, unstable pairs), two pass today, one is a different error text, one a row perl itself fails.  **Three belong to one ordinary silent wrong, filed as #8580**: `local(*name) = @_;` with one name does not alias the caller's glob, so perlsub's own
example (`doubleary(*foo)`) leaves the array unchanged.

### 7f. Is the suite a better finder than the samples?

No, for ordinary bugs.  Two readings:

| | causes | ordinary | met by a program |
|---|---|---|---|
| this study's reading (52 rows and the wrong stops of 7c) | about 16 | 1 (6 %) | none known |
| the open IN tasks of the systematic reading of the suite (#1501, September) | 63 | not judged; 46 are marked rare in the task | 3 |
| for comparison (section 2, table 2): programs, neighbour probes, tables | | 57 %, 18 %, 11 % | |

- Of 144 tasks from #1501, 62 are closed and 82 open.  The samples since then, about 2,500 programs and distributions, ran into three of the 63 IN ones.
- The suite does find what programs did not: #8580 is in perlsub and no sample showed it.  It was found by READING an unexplained row; a count hid it.
- So of the classes of section 2 it is a finder for closed-set corners, and a dear one: one file, one grab-bag.  The generated tables (section 5) reach that class with a denominator.

### 7g. What it says for the plan

- **If the suite's number is to move**: the two harness fixes (#8562, then #8561 with the split file), then #6760, #1693, and #1582 with #1583.  Everything after that is a median of 4 rows a task.
- **For the exit criteria**: #6760 and #8580, and nothing else of this list.  The other 86 tasks belong to line 23's question, what "done" means for a rare spelling.
- **Cheap and worth keeping**: reading each unexplained row once (52 rows took one sitting and gave an ordinary bug), and reading a stop again when its message changes.

### 7h. What perl's own suite can and cannot tell about "is PCL possible"

- It CAN show that no part of the core language is missing without a name: 528 files, and each stop read here is a ruled limit, a task, or one of the few unnamed shapes above.  No stop asked
  for a different design; the two that come nearest are the regex engine (backtracking, code blocks) and the size of one compiled form.
- It CANNOT give a share.  PCL passes 119,250 of the 567,384 rows perl prints (21 %), but the ten `uniprops` files hold 57 % of all rows and never ran, and `uni/variables.t` and `uni/fold.t` hold another 15 %.
  The percentage says how perl's tests are generated.
- It CANNOT say how near a real program is: 79 of 87 open IN causes were never met by one, and the four ordinary silent wrongs open this morning have no row in it.
- It says nothing about modules, load time, speed or memory, where section 3 puts the unseen part of code with dependencies.
- So it is evidence AGAINST "impossible" for the core language, and no evidence for "done".  The verdict has to rest on the draws of real programs.

**Made with** `scratch/s556p6/` of the study's worktree: `rank.pl` (the ledger per file and key), `build.pl` (the data file, with the stops read by hand), `grep.pl` (the spellings in the samples),
`yield.pl` (7f), `leg1.sh` to `leg3.sh` (the runs).

## 8. One answerer per question: the structural changes ranked (study s556p7, #8511)

Records and source reading only, 2026-12-27, tree `7e4b31115`; nothing was run.  Data: `baselines/details-plan-s556/structural-rank.tsv`
(rows `done`, `change`, `task`; its header says how each number is made).  This section ranks; it designs nothing.

**In short.**  Of the structural batches already merged ONE can be shown to have lowered its cluster's rate: overload dispatch, 10 tasks
of 194 filed before it, 2 of 490 after, and none ordinary and silent (6 before).  The builtin class table did not lower its cluster's
rate, although it answers its own question.  Every batch of s555 is too young: 17 tasks have been filed since.  Five changes hold 97 of the
203 tasks a structural change would have made impossible: the place, the bareword, the binding, the term, the import record.

### 8a. Did the structural batches pay?

Filed = the cluster's tasks of all tasks filed in the window (without the slugs tooling, speed, design and the like); os = ordinary silent, the same way; found / fixed = by fix batches.
Before starts on 2026-11-15 (tasks closed earlier carry no mechanism).  The batch's own finds are in neither window (for the s555 batches they are in "before").

| batch, merged | cluster | before: filed; os; found / fixed | after: filed; os; found / fixed | verdict |
|---|---|---|---|---|
| overload dispatch, s543af, 12-01 | overload-dispatch | 10 of 194; 6 of 31; 4 / 5 | **2 of 490; 0 of 87; 1 / 5** | **lowered** (chance 0.0001) |
| builtin class table, s543ag, 12-01 | operand-grammar | 11 of 198; 3 of 31; 5 / 5 | 23 of 486; 5 of 87; 12 / 16 | not lowered (5.6 % and 4.7 % of what is filed) |
| the same | builtin-answers | 5 of 198; 0 of 31; 2 / 2 | 28 of 486; 3 of 87; 13 / 16 | not its question (8b) |
| one key rule for a handle's name, s543n, 11-27 | handle-layer | 4 of 106; 0 of 17; 0 / 4 | 18 of 579; 1 of 101; 11 / 7 | too few before |
| handlers at a safe point, s554f, 12-25 | signals-processes | 7 of 499; 3 of 89; 6 / 5 | 2 of 183; 0 of 26; 0 / 1 | too few |
| who writes this variable, s555k + s555y, 12-25 | raw-slot-verdict | 22 of 672; 13 of 117; 14 / 11 | 0 of 17; 0 of 1 | NOT MEASURABLE yet (the order within 12-25 is not in the field) |
| the ancestors of a class, s555w, 12-25 | method-resolution | 13 of 672; 1 of 117; 8 / 10 | 0 of 17; 0 of 1 | NOT MEASURABLE yet |
| a comma written once, s555k, 12-26 | context-propagation | 20 of 672; 8 of 117; 6 / 11 | 1 of 17; 0 of 1 | NOT MEASURABLE yet |
| a glob body shared by its aliases, s555ac, 12-26 | glob-stash-model | 27 of 672; 3 of 117; 19 / 8 | 1 of 17; 0 of 1 | NOT MEASURABLE yet |
| one resolver for detector, rewriter, promoter (the rule of s372, 08-09, and s438) | lexical-cell-identity | no mechanism on tasks of that time | -- | NOT MEASURABLE from the records |

**The bareword change (s556s1, #7073, 2026-12-27; too young to judge by the found rate).**  Its bar was the list of askers: 38 at compile time and
2 at run time before, one of each after, all moved, with a guard that finds a new one.  Its table went from 2,656 to 3,038 of 3,241 cells; the 203
left are eight causes, four of them words that only the running program can place.

Two corrections to the task's list: `p-chain` was never built, only its batch 0, `p-comma` (#6883); and "the builtin class table" holds how a
keyword PARSES, not what it answers.

**What the two old enough to judge say.**
- **Overload**: neither task filed after it is about dispatch (#5832 reads a `use overload` list, #6156 is a timeout).  Its table
  agrees: 696 to 1,183 of 1,433 cells the same.  But later batches took only single tasks there (five fixed, one found),
  and a cluster nobody works in is not probed: part of the fall may be that.  The programs kept running (Rosetta, the CPAN samples) and filed one.
- **The class table**: the question it answers is where a KEYWORD's operand ends.  Four of the 11 tasks before were that (#5373 #5751 #5752
  #5753), two of the 23 after: #7260 (`not(X) OP Y`) and #8527 (`return X or Y`, ordinary, silent, open).  **Both words have the right class in the
  table; the reader did not ask it** (`Pl::Stmt::break_shape` takes everything after `return`).  The other 21 are other questions:
  the indirect object (7), the cast run and the arrow (6), single cells.
- So a structural batch closes a QUESTION, not a cluster.  It pays in the cluster's rate when the cluster is one question (overload) and
  every asker is moved; one asker left outside is the next ordinary silent wrong.
- **It can also cost**: "a store into what is no box dies" (s555w) turned silent losses into two loud regressions the same
  day (#7740 ordinary, #7742 rare); #7741 (ordinary) came with s555s, another of the three batches on who writes a variable.

### 8b. The changes, ranked

Tasks = rows of section 2's table the change would have made impossible, with the change built as its design task words it.  377 rows of 24 clusters were read and 203
marked.  A random 40 were marked twice first, from the subject and then from the description: 35 equal, kappa 0.83, one reader (an upper bound).
Size = existing functions and tables replaced / their uses elsewhere, counted by grep.  Stock = all open tasks of the cluster, NOT judged.

| order | change (design) | tasks: open + closed | ordinary; ordinary silent | first met by a program | size: functions / uses | stock | perl has it as data |
|---|---|---|---|---|---|---|---|
| 1 | lvalue node to place, the raw verdict asks it (#7072) | **18 + 25** | 15; **14** | 7 | 15 / 171 | 76 | no: `op.c` `op_lvalue_flags` is a switch |
| 2 | one function (word, slot, site) (#7073) | 7 + 11 | 7; 2 | **11** | 11 / 54 | 28 | partly: `regen/keywords.pl`, `regen/opcodes` (operands of kind F) |
| 3 | storage in the binding record (#7302) | 6 + 7 | 7; 4 | 8 | 9 / 43 | 33 | no: `pad.c` |
| 4 | one term reducer, one indirect-object function (#7670) | 5 + 7 | 3; 1 | 4 | 12 / 26 | 25 | **yes: `perly.y`**, the productions of `term` and `indirob` |
| 5 | one import record per `use` line (#7300) | 3 + 8 | 7; 4 | 8 | 9 / 35 | 32 | no: it exists when the import has run |
| beside | the guard `shim-exports` (#7071) | 1 + 7 | 3; 0 | 7 | a test, no product code | 37 | **yes: `ext/POSIX/lib/POSIX.pm`, `cpan/Socket/Makefile.PL`, `ext/Errno/Errno_pm.PL`** |
| in flight | Test::More as a module (#7671, s555ae) | 8 + 11 | 10; 6 | 15 | `cl/pcl-test.lisp` | 10 | yes, as Perl code: `cpan/Test-Simple/lib` |
| member | one scalar or a list (none) | 3 + 2 | 2; 2 | 1 | 10 / 24 | 21 | partly: `regen/opcodes` flag `s` (293 of 422 ops always give a scalar) |
| member | prototype character to argument (none) | 3 + 1 | 0; 0 | 1 | 2 / 5 | 7 | no: `op.c` `ck_entersub_args_proto` |
| member | one hash access for %ENV %INC %SIG (none) | 1 + 2 | 2; 1 | 2 | 2 / 67 | 5 | partly: `regen/mg_vtable.pl` |
| member | one raise function, a warnings bit (#8534) | 3 + 0 | 1; 0 | 0 | 3 / 192 | 38 | **yes: `pod/perldiag.pod`** (1,107 entries with class), `regen/warnings.pl` |
| done | return convention, one flattener (#7672) | 2 + 8 | 2; 2 | 0 | 14 / 170 | 38 | partly: `regen/opcodes`; the failure value is code in `pp_sys.c` |
| not now | a handle record (#5802) | 11 + 3 | 2; 2 | 2 | 17 / 181 | 51 | no: `perlio.c` |
| not now | a glob object (#5802) | 9 + 3 | 2; 2 | 1 | 11 / 218 | 40 | no: `gv.h` `struct gp` |
| not now | a tagged reference | 4 + 2 | 1; 1 | 3 | 12 / 196 | 33 | no: `sv.c` `sv_reftype` |
| no | `local` as an expression (#8535) | 3 + 6 | 5; 2 | 4 | 117 / 344 | 23 | partly: `regen/scope_types.pl`, what can be saved |
| no | string readers (#8536) | 1 + 3 | 1; 1 | 1 | 5 / 18 | 20 | no: `toke.c` |
| no | a table of magic variables (#7074) | 2 + 0 | 0; 0 | 0 | 4 / 52 | 27 | partly: `gv.c` `S_gv_magicalize`, `regen/mg_vtable.pl` |
| no | one FETCH at each entry (#7075) | 2 + 0 | 0; 0 | 0 | 1 / 5 (283 `unbox` calls to read) | 22 | yes, as expected counts: `t/op/tie_fetch_count.t` |
| no | phase bodies by the ordinary path (none) | 1 + 1 | 1; 0 | 1 | 5 / 19 | 17 | no: `op.c` |
| the owner | a frame per call form (#8534, #233) | 2 + 1 | 0; 0 | 0 | 3 / 25 | 38 | no: `pp_ctl.c` |

The clusters over 1.0 found per fixed today (`tools/task-triage.pl --mechanisms`, all sessions): tie 8 / 1, glob 21 / 10, location 8 / 5, lifetime 15 / 10, referent 6 / 4, phase 8 / 6, handle 14 / 11,
magic 5 / 4, place 36 / 31, interpolation 9 / 8 (numeric 4 / 2 is too thin).  Of s553's list bareword (14 / 17), builtin answers (17 / 19) and lexical cells (11 / 12) have fallen below it.
`lifetime-without-refcounts` has no structural change to rank: #2370 covers what a compiler can prove, the rest is listed.

**How the order was made: by the ordinary tasks made impossible, then by all of them.**  Per unit of work it is another order: tasks per 100 uses are term 46,
bareword 33, import 31, binding 30, place 25 (small ones: prototype 80, one FETCH 40, string readers 22, one-or-list 21, on 5 to 24 uses).  The five are close; the rest, 1.6 to 12, are not.
- The five hold 97 tasks, 39 open: 25 of the 83 ordinary silent wrongs of the period, 22 of its 64 second answerers.  All 21 changes hold 203 of the 465 wrong
  behaviours (44 %) and 44 of the 83 ordinary silent ones.
- **The place is first by tasks and by ordinary silent wrongs, not by programs**: 32 of the cluster's 47 tasks came from neighbour probes.
  The bareword, the binding and the import record were met by programs more often (11, 8, 8).  Counted by programs alone the order is 2, 3, 5, 1, 4.
- `binding`: five suffix families are left in the code, not seven (`__cond__` and `__emb__` are gone).
- Handle and glob together are 20 open tasks for 399 uses, and four of their 26 were ordinary.  s555ac's shared body is one more side table (`**p-glob-bodies**`), not the object.
- The answers are drained: five of the eight closed ones were one ordinary batch (s555b) working from a table; no structure was built.

### 8c. The ten duplicate questions with the most open tasks (`docs/duplicate-implementations-s555.md` 4)

The tasks that document names per row, by their status today (a cluster named instead of tasks: the change of 8b).

| question | open + closed | the change |
|---|---|---|
| C11 is this place written | 5 + 6 | place; its verdict half is done (`written_by`, s555y) |
| R5 which handle | 9 + 0 | the handle record |
| R7 R6 ancestors, method lookup | 3 + 4 | done (s555w) |
| R13 flatten a list | 3 + 1 | a batch member |
| C13 one scalar or a list | 5 + 0 | a batch member |
| R18 a builtin's failure value | 3 + 2 | done but for single cells |
| R16 the entries of %ENV %INC %SIG | 5 + 0 | a batch member |
| C6 bareword, C22 captures, C26 imports | clusters: 28, 33, 32 open | 2, 3, 5 of 8b |

### 8d. Which instrument would see a regression

Place: the tables `places` and `local`, the sweep, the wide A/B, the bench of element stores.  Bareword and binding: the sweep and the gate-set scan over both
populations; the `barewords` table does not exist and comes first.  Term: corpus-diff, the gate-set scan, the drop census.  Import: the CPAN samples and the
module cache; its table does not exist either.  The guard moves no product code.  The other rows: the data file.

### 8e. What it points at, and what it cannot say

- **The method works where the change is one question with every asker moved**; the evidence is one batch, and the second shows what a left-out asker costs.  So a structural batch's bar
  is the list of askers before and after, with a guard that refuses a new one, not the cluster's ratio.
- "Impossible" was judged on tasks FOUND.  What a change would prevent in future assumes the same rate and the same finders.
- Uses are not effort: the arms inside `p-setf` and the emission a change moves are not in the count (`def_lines` in the data file is a second reading: place 980, `local` 2,070).
- Whether the batches of s555 paid: take rows `done` again after about 200 more filed tasks, the size of overload's "before".
- The open tasks older than December (most of the stock) were not judged; classing them by the same rule would say how much stock each change drains.

## 9. What "done" means, and what each finding channel costs (study 8, #8512; the reviewing session, 2026-12-27)

Written from sections 2 to 8, `baselines/batch-cost.tsv` (one evening: 18 rows) and `docs/method-review-s556.md` 6.
Nothing was run.  One question per row; the recommendation comes first and is the owner's to accept or change (1e).

### 9a. The stop rule per class, as a number, and what it says today

| what | recommended wording of "done" | today | met? |
|---|---|---|---|
| plain scripts (kind 1) | two consecutive fresh draws from DIFFERENT sources with no new ordinary silent wrong | PWC-A2: 0 in 124 (3a) | one of two |
| scripts with input (kind 2) | the same | PWC-FED: 1 in 125 | none of two |
| CPAN, core only (kind 3) | fewer than 3 new ordinary silent wrongs per 100 unread distributions at 95 % (100 with none, 158 with one), measured on the last round and a half of a BUDGET of four draw-and-fix rounds; if not shown, the measured rate is published and the owner decides on more rounds | 7 in 255 = 2.7 (1.1 - 5.7) | no: the point estimate is below 3, the interval is not |
| CPAN, pure closure (kind 4) | the same | 4 in 93 = 4.3 (1.2 - 11.0) | no |
| CPAN, XS closure (kind 5) | outside the claim; its number is reported on the distributions whose tests load their own code | 38 - 39 of 59 | -- |
| closed sets (45 % of the wrong behaviours) | per operator of perl's table: every generated cell agrees with perl or carries a key (a task, an `ns-` id); the number reported is operators done of operators that can be run | 20 of 238 run; 5 of the 20 done, 5 more differ only by #1391 (5); 66 of 291 operators have no cell anywhere | no |
| interactions (20 %) | per cluster that has a grammar: every cell of the cross product agrees or carries a key | one cluster: 4,966 of 6,126 = 81.1 %, 37 causes, 12 of them without a key (6) | no |
| two answerers (14 %; 29 % of the ordinary silent) | per QUESTION: one answerer, the list of askers before and after, a guard that refuses a new one | of two done batches judged, one met it (overload), one did not (the class table) (8a); 21 questions ranked, none of the first five started | no |
| the parser | the comparer of section 4 in the round: no statement of the drawn files groups differently from perl | 0 of 13,683 | yes, for grouping |
| rare differences | LISTED with an example, not queued; fixed when a program meets one, when a structural change makes it free, or when it is silent and costs a line; no ceiling, and the count is not a status number | 214 open tasks marked rare silent | a decision, not a measurement |
| exit criterion 1 (no open ordinary silent wrong) | unchanged | 4 open, all four in running batches (s555ae, s556e) | no |

**What each rule would have said on the way here.**  Kind 1's rule would have read "none of two" until tonight (PWC-A's
second half was spent as a tuning set: `docs/method-review-s556.md` 4).  The rate rule for kinds 3 to 5 together reads
"below 4.4 shown" today (3f) and could not have read "below 3" on any single draw of about 100 unless it found at most
one.  The closed-set rule did not exist: the hand tables counted cells identical (`CLOSED-SETS: N of 10,796`) with no
denominator from perl.  The two-answerer rule would have stopped the class-table batch from being called done.

### 9b. What a channel costs per ordinary cause

| channel | ordinary causes per agent-hour | share of what it finds that is ordinary | source |
|---|---:|---:|---|
| a fresh CPAN draw with its census (CPAN-R3) | 3.0 | 7 of 16 | 5 "The yield" |
| the four CPAN fresh draws together | 28 ordinary in 3.0 hours of legs | 28 of 53 | 6 "The yield" |
| a fresh draw of plain scripts (PWC-A2) | 0 | 0 of 0: nothing new at all | 5; 3a |
| the operator matrix, twenty operators | 1.4 | 1 of 5 | 5 |
| a hand table (s555e) | 0.6 | 1 of 12 | 5 |
| the place cross product | 0 | 0 of 12 | 6 |
| the two fuzzers | 0 | 0 of 0 in 111,460 cases | 6 |
| perl's own suite, its unexplained and re-keyed rows | not timed | about 1 of 16 | 7f |
| neighbour probes of fix batches | not timed | 18 % | 2, Table 1 |
| programs, all channels of that kind | not timed | 57 % | 2, Table 1 |

**Per ordinary cause CLOSED**: a median of 0.83 hours of wall time per fixed task over 26 batches (method review 6); a
third of what those batches closed was rare (its 7), so about 1.2 hours per ordinary one.  In tokens, from tonight's
rows only: the five fix batches that merged closed 13 tasks for 849,345 tokens of their resuming or executing agents,
65,000 a task, with a range of 35,000 to 231,000; a measuring study cost 300,000 to 350,000.  **These are 18 rows of one
evening**: enough to say a draw is the cheapest way to an ordinary bug by a factor of two or more, not enough for a
budget in tokens.

### 9c. What this section cannot say

- The cost of a STRUCTURAL batch: none has a row in the cost table; 8b gives its size as functions and uses, not hours.
- Whether a rare difference is cheaper listed than fixed, per difference: nobody has timed the listing.
- Agent-hours of a draw are read from commit times (5), CPU time of draws and hand tables is in no record.

## 10. The rounds

The draw-and-fix rounds of 1c (4), one row per draw.  "New" = the ordinary silent wrongs its census FILED; the rate is over the
fresh draws of the kind (`tools/draw-forecast.pl`, line `rate`); the last column is what would show "below 3 per 100".

| round | kind | draw | on | the number | new ordinary silent wrongs | the kind's rate per 100 | units still needed |
|---|---|---|---|---:|---:|---|---|
| 1 | 3, CPAN core only | CPAN-R4 (`docs/rosetta-plan.md` 9n) | MAIN-READY-197 | 95 of 132 (72.0 %) | 4: #8620 #8621 #8622 #8623 | R2 + R3 + R4: 11 in 387 = 2.8 (1.4 - 5.1) | 100 with none found, 158 with one: this draw does not count towards it |
| 1 | 4, CPAN pure closure | CPAN-D3 (`docs/rosetta-plan.md` 10i) | MAIN-READY-197 | 63 of 90 (70.0 %) | 6: #8651 .. #8656 | D2 + D3: 10 in 183 = 5.5 (2.6 - 10.1) | 100 with none found, 158 with one: this draw does not count towards it; 9a: NOT met |
| 1 | 5, XS closure | CPAN-X3 (`docs/rosetta-plan.md` 11h) | MAIN-READY-217 | 79 of 99 (79.8 %) | 2: #9360 #9363 | X2 + X3: 2 in 199 = 1.0 (0.1 - 3.6) | outside the claim (kind 5 is on the stack: 1f) |
| 2 | 3, CPAN core only | CPAN-R5 (`docs/rosetta-plan.md` 9o) | MAIN-READY-220 | 116 of 143 (81.1 %) | 3: #9400 #9401 #9408 | R2 + R3 + R4 + R5: 15 in 530 = 2.8 (1.6 - 4.7) | 100 with none found, 158 with one: this draw does not count towards it |
| 2 | 4, CPAN pure closure | CPAN-D4 (`docs/rosetta-plan.md` 10j) | MAIN-READY-220 | 55 of 85 (64.7 %) | 1: #9431 | D2 + D3 + D4: 11 in 268 = 4.1 (2.1 - 7.3) | 158 with this one counted, so 73 more with none (a new count: 100 with none); 9a: NOT met |

After round 1 the three fresh draws of kind 3 read 1.6, 3.9 and 3.0: no fall to be seen.
After round 2 the four read 1.6, 3.9, 3.8 (#8628 counts since) and 2.1: no fall the error of +- 2 would show; the share of identical distributions rose
(75.5 % over the first three, 81.1 % on -220).
After round 1 the two fresh draws of kind 4 read 4.3 and 6.7: no fall to be seen, though the share of identical distributions rose
(59.1 % on -166, 70.0 % on -197).
After round 2 the three read 4.3, 6.7 and 1.2: the lowest yet, and inside the error of all three being 4.1.  The share of identical distributions did
not rise (64.7 % on -220, printed by a loaded box; 74.1 % with the ten files that only timed out): about 69 %, three times measured.

* **Depth** (the walk with stand-ins, 20 failing distributions of CPAN-D3): 14 reach perl's output, 12 of them after the FIRST cause
  alone; five causes met behind a first one, one of them new.  A failing distribution hides little behind its first cause.
* **DESTROY** (the same draw and walk): 0 of 90 distributions fail by a destructor perl runs at scope exit, 0 more in a walked layer;
  CPAN-D2 had 5 of 93.  Together 5 of 183.
  Round 2 (CPAN-D4): 1 of 85 (MIME::Parser's header reader; only reference counting answers it).  Together **6 of 268**.

**The round s556z on MAIN-READY-197, against the levels of 1a**.  Kind 1: PWC-A 460 of 472 (458 in 1a), PWC-A2 120 of 124.
Kind 2: PWC-IN 237 of 242, PWC-FED 290 of 298, both as in 1a.  Kind 4: CPAN-D 67 of 94 (71.3 %; 60 in 1a), but that corpus was fixed against and is no fresh
draw; CPAN-D2 66 of 93 (71.0 %; 63 in 1a).  The scripts do not move, as 1a says.  The board found what no draw did: an ordinary LOUD regression 19 merges old (#8690, `Algorithm::Diff->new`).
Kind 3: CPAN-R 108 of 135 (109 in 1a), CPAN-R2 96 of 127 (95), CPAN-R3 101 of 128 (98).  Kind 5: CPAN-X 73 of 100 (74), CPAN-X2 74 of 100 (73); with the files the loaded box timed out, 78 and 83.
Eighteen merges moved kinds 3 and 5 by one to three distributions.  The samples brought one loud regression 15 merges old (#8691) and one old silent wrong of ordinary code (#1206).
The parse comparer again shows 0 mis-groupings, in 13,926 statements (section 4: 13,683).
