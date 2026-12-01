# The method review of s545: is there a better way to get at the remaining incompatibilities?

*Ordered by the project's owner on 2026-12-01 ("it will never work" -- step back).  Task #5808.  Written by the
reviewing session from six measured work packages; every number names where it was measured.  The work packages'
own reports, scripts and data are under `~/pcl-agent-scratch/s545/method/wpN/` (not in the repository: they are
working material, this document is the record).*

## 1. The answer

**Yes, there is a better way, and the present one would indeed not have got there.**  The measurements say three
things plainly:

1. **Bugs come by KIND OF PROGRAM, not by language feature.**  A population of real programs that PCL has never
   seen fails for a few big causes and a long tail of one-off causes -- and a *different* population fails for a
   *different* set.  Rosetta's programs and the Weekly Challenge programs share **no** in-scope cause at all.  The
   fresh sample's 86 failures are 20 causes, and **two of them hold 60**: a test module that does not run, and a
   plan line printed twice on a script's first run.
2. **What we spent most of our effort on finds what real programs rarely meet.**  Probing similar spellings next
   to each fix produced 273 of the last 643 tasks; it had found 8 of the 45 causes that held-out programs actually
   hit.  The census of one held-out sample -- two agent-hours -- found 30 causes nobody had filed, and the fix
   batches it picked moved the steering number more than the two months before it.
3. **Our own judgement of what is "ordinary" is not good enough to set priorities.**  The cause that breaks 27 of
   472 fresh programs had been in the task store for a month, marked low.  Nothing we measured was hitting it,
   because none of our test runners starts a script the way a user does.

So the better way is to turn the loop around: **draw a sample of a kind of real program, run it once, read its
failures for causes, fix the few big ones, and move to the next kind** -- instead of fixing what our own tests show
and probing around each fix.  Within one kind this converges (Rosetta went from 84 % to 96 % in nine fix batches;
the fresh sample starts at 82 % and two causes hold 70 % of its failures); what does not converge is the tail of
one-off causes, about 4 % of programs within a kind, and no reimplementation of any language has ever closed that
tail.  They list it.

"All remaining incompatibilities" is therefore the wrong target, and the survey of other projects (section 6) says
so for every one of them.  The reachable target is: **ordinary programs of the kinds we have sampled work at 95 %
or better; the rest is a published list; and a regression is caught before it reaches main.**

How sure: the first two findings rest on two independent samples and a ledger of 643 tasks, and one prediction
made from the first sample was tested on the second and FAILED in the direction the finding says (section 3) --
that is strong.  The claim "each further kind converges as fast" rests on two kinds only; the next two samples
test it, and the next look from above (due about s547-s548) should read exactly that.

## 2. What each method bought (WP1, the ledger; sessions s521-s545, 643 tasks, 112 batches)

| method | tasks found | ordinary / rare / unmarked | what it moved |
|---|---:|---|---|
| probing next to a fix, and the review's own probes | 273 | 13 / 92 / 168 | nothing directly; a by-product of 37 batches |
| the CPAN board | 138 | 3 / 4 / 131 | PASS files 550 -> 661; then +7, +2, +2, +1 per round |
| PPI fixed at its source | 40 | 1 / 2 / 37 | none of its own (it removed a family) |
| the held-out census (Rosetta) | 33 | **32** / 1 / 0 | **ROSETTA +79 in nine batches** |
| perl's own `t/` (the companion) | 27 | 1 / 5 / 21 | 6 of the 10 regressions that reached main |
| reading perl's source against PCL, cell by cell | 22 | 4 / 18 / 0 | sized two structural batches |
| the structural batches themselves | 8 | 1 / 7 / 0 | sweep +3 |
| the perl-tests sweep | 8 | 0 / 0 / 8 | +73 rows in the whole window (0.4 %) |
| the everyday battery | 3 | -- | 116 of 122 on every run since mid-October |

Read across: the two methods that run **real programs nobody tuned for** (the census, and earlier the board while
it was new) are the ones that found ordinary bugs; the methods that look at **our own tests or at neighbouring
spellings** find rare ones.  Three instruments have stopped paying as *finders* (the sweep, the everyday battery,
the board); they are still worth having as *guards*.

Two more facts from the same record:

- **Regressions.**  Ten reached main in the window.  Perl's own test suite, run once per round, found 6; the
  round's board 2; a diff review 2.  **The batches' own bars found none of them.**  A regression sat on main for
  one to nine merges before the round saw it.
- **Bars.**  In s543-s545 the full gate caught 6 things the cheaper checks before it had missed, the full sweep
  2, the review's probes 3; the everyday run, the Rosetta run and corpus-diff's silent-drop line caught 0.

## 3. How much is left (WP2) -- and the test the estimate failed

From the Rosetta census alone (650 programs, 45 in-scope causes, 28 of them breaking exactly one program) the
standard estimators say: about 94 in-scope causes exist for programs *of that kind* (range 63-176), and about
**4.3 % of fresh programs would fail for a cause the census never saw** (3.2-6.0 %).

That prediction was written down before the fresh sample's causes were known.  **Measured on the fresh sample:
15.5 %** (73 of 472 programs; 9.5 % for causes not even in the task store).  The estimate is wrong by a factor of
three and a half -- and the reason is the finding: the fresh sample is a different kind of program (its authors
print results through `Test::More` and `Test2`; Rosetta's print directly), and it brought its own causes.  The
overlap tables say the same from every side: board x Rosetta share 1 of 101 in-scope causes; the fresh sample x
Rosetta share none; the whole task store held 13 of Rosetta's 45.

What this means for planning:

- **Within a kind** the curve is short: fix the causes that break two or more programs and a sample goes from
  about 86 % to about 95.7 % of in-scope programs; after that each fix buys one program.
- **Across kinds** nothing transfers.  How much is left is "how many kinds of ordinary program have we not
  sampled", and that is a small number one can write down (section 7).
- **A stopping rule** that can be read off a run: *a kind is done when a fresh draw of 1,000 programs shows at
  most 12 failures with a cause not seen before* (that is the 98 % level at 95 % confidence; 4 failures for
  99 %).  The unread half B of the Weekly Challenge repository is exactly such a draw for its kind.

## 4. Finding mis-parses without running anything (WP4) -- works, at one level

The one family of causes that is large in every view is the parse: what a word or a term is at a position.  Perl
can be asked how *it* parsed a file.  The prototype (733 lines, nothing of PCL changed, perl's tree is not PCL's
front end) compares, statement by statement, only the **decisions** PCL has to guess -- is this word a call and
with how many arguments, a method, is `/` a division or a match, is `{` a hash or a block, an operator or a term,
a print handle -- read from perl's op tree on one side and from PCL's emitted code on the other.

- On today's tree: **0 false flags on 626 correct Rosetta programs**; of 27 known *silent* mis-parses it finds 19
  (22 with builtin arity added); 0.42 core-seconds per program.
- Its limits: about 40 normalisation rules tied to PCL's emitted vocabulary (on a five-day-old emitter it flagged
  2.4 % of correct programs falsely -- it must be kept current); blind to decisions PCL makes at run time, to
  `eval STRING` bodies, to import lists, to nesting; a foreign program must be compiled inside the sandbox, because
  perl's compile step runs its `BEGIN` code.
- It found nothing new on our own corpora -- their parse bugs were already fixed.  Its yield on unseen code is an
  ESTIMATE: 140-200 real mis-parses in 19,000 programs, against 100-500 false flags.

Comparing whole trees (`B::Deparse` text) is not workable: the two are too far apart.

## 5. Flagging what is unverified instead of answering wrong (WP7) -- mostly no

The hope was: record which constructs occur in programs known identical to perl, and warn when a new program
steps outside.  Measured on both held-out samples, each way round:

- At the level of **modules, import lists and regex features** it works for failures that arrive with something no
  passing program uses: built from Rosetta it flags all 33 `Test2::V0` programs and all 27 plan-twice programs;
  built from the fresh sample it flags Rosetta's `\K` / `\X` / `(?{ })` programs.
- But it also flags **19-50 % of correct programs**, and for the one-off tail it names the actual cause in a third
  to a half of cases.  Finer signatures (builtin x arity, operator x operand kinds, the emitted operators) are no
  better than "flag long programs".  And **one harmless use verifies a broken construct for everyone**: a single
  Rosetta program that uses `\K` where it does not matter hid 11 of the 12 real `\K` failures.
- False alarms fall as the verified set grows only when it is fed programs of the same kind as the one tested.

So the tail cannot in general be turned into warnings: its causes are ordinary constructs in unusual
combinations.  What the numbers support is small: an **opt-in** notice (`--check-verified`: one stderr line naming
up to three modules / import forms / regex features that no verified program has used), generated from the
corpus runs like a baseline.  Its silence would not mean "correct".  A refusal mode is not supported by the data.

## 6. What other reimplementations did (WP6)

Fourteen projects, from their own documentation and repositories (PyPy, Jython, IronPython, GraalPy; JRuby,
TruffleRuby, Rubinius; perlcc / B::C, Perlito, RPerl, PerlOnJava, WebPerl; HHVM, test262).

- **Nobody converged by fixing differences one at a time.**  The ones that reached 85-98 % of their reference's own
  tests did it by sharing what the reference let them share (its standard library, its test suite with a
  per-test tag file, its grammar; Ruby's implementations now share one parser) and by measuring themselves
  **unattended on other people's test suites at scale**: HHVM ran 21 frameworks hourly, GraalPy runs the 600
  most-depended-on packages daily, PerlOnJava runs a random sample of 10,000 CPAN modules.
- **Every one then sat on a flat tail for years** (TruffleRuby: 97.05 % -> 97.8 % of ruby/spec in six years).
- **The honest ones state the tail as a closed list**: PyPy -- "differences that are not listed here should be
  considered bugs."  PerlOnJava requires every figure to name its corpus, date, pass count and total.
- **Sharing perl's own front end failed for Perl specifically**: B::C needed about six months to catch up with
  each perl release and was dropped from core; perl's experiment in keeping its full parse tree was removed as
  "seriously diverged".  That supports the ruling of 2026-10-24.  An enforced subset that refuses dynamic features
  (RPerl dropped `eval STRING`) stalled.
- **The closest peer is PerlOnJava** (Perl to the JVM, one author, AI-assisted, since 2024): it reports 68 % on
  its random CPAN sample.  Self-reported and counted per file, so not comparable with our numbers -- but its
  random tester and its import of perl's own tests are the first things to read.

Already ours, and stricter than anyone's: every exclusion of a perl test is keyed to a cause; perl itself is the
oracle on every row; fixes to the parser library go to its source.

## 7. Reading failures by machine (WP3) -- it works well enough to change the scale

A prototype that shrinks a failing program automatically (delete statements and parts of statements while PCL
still fails in the same way and perl still runs clean), names the first statement at which the two sides part,
and groups the results -- measured against the 51 causes the Rosetta census found by hand, on the tree of that
day (all 103 failures reproduced there first).

- **Reduction**: 99 of the 103 programs shrink to a median of **6 lines** (from 16) in a median of 10 seconds;
  all of them in 20 minutes.  The four it does not touch are the timeout / out-of-memory programs.
- **Slippage** (the classic trap: the shrunk program shows a *different* bug): 6 of 99.
- **Reach**: the machine arrives at **39 of the 51 known causes unaided**, each as a program of at most 20 lines
  (43 at any size).  Not reached: three resource causes, three slips, two causes hidden behind another cause of
  the same program (it keeps only the first), four whose reduction stays long.
- **First divergence** (a per-statement trace on both sides): it names the cause`s line or statement in 32 of 70
  programs and comes within three lines in 47.  It sees control flow and output order only -- not values.
- **Grouping**: 64 groups for the 103 programs; reading the smallest member of each covers 38 distinct causes.
- **Cost of a rule it needs**: 3.3 % of the candidates it generates run away (a deleted statement was the loop`s
  exit); each must die by its own memory limit.  That is built in now.
- **The human census was cheaper than assumed**: about 4 agent-minutes and 4,700 tokens per program by the census
  agents` own logs (this review`s brief had said 12,000).

What stays with a person or an agent: naming the mechanism, searching the task store, the second cause of a
program.  So the reducer does not replace the census; it hands the census a six-line program instead of a
sixty-line one and lets a sample be several times larger for the same reading.  **Recommendation: build it into
the corpus tool and run it before every census** (it is part of the next sample`s batch).
(WP5 of the outline -- generating the operator-by-operand matrix from perl's own tables -- was NOT run: the ledger
shows that reading perl's source cell by cell finds rare spellings at 18 to 4, and the ruling of 2026-12-01 lists
rare spellings instead of fixing them.  It stays a candidate for one narrow use: generating the listed-differences
text, so the list is complete by construction.)

## 8. The recommended way of working

**A. The main loop is a sample of a KIND of real program.**  For each kind: fix the rule of the draw before
looking, run once in the sandbox, read every failure for its cause (wrong answers first), fix the causes that
break two or more programs, list what is rare, then check on a fresh draw.  The kinds, in the order I would take
them:

| kind | why | what it needs |
|---|---|---|
| scripts that print results (Rosetta; Weekly Challenge A) | done / in flight: two fix batches are running on A's causes | the unread half B is the exit check |
| **scripts that READ input** (arguments, STDIN, files) | the biggest blind spot: the sample's filter refused 2,585 candidates for it, 1,643 for `@ARGV` alone -- and reading input is what most real scripts do | a harness that feeds fixed arguments / STDIN / a scratch directory inside the sandbox |
| **a RANDOM sample of pure-Perl CPAN distributions' own tests** | the board is 30 hand-picked dists and has stopped finding things; a random draw is what GraalPy, HHVM and PerlOnJava measure by | the sandbox (built today), dependency installation for perl's side, "skipped because perl itself fails" |
| the SYNOPSIS of the most-depended-on modules | "does `use X` and the documented first example work" is what a user tries first | extraction from POD; an expected output from perl |
| one-liners and the command-line switches (`-n -p -i -a -l -e`) | a whole way of using perl that no instrument of ours runs | a corpus (perlrun's own examples, cookbook collections) |

The cost per kind, from the two we have: one census (about one agent-hour per 40 failing programs) and between
two and nine fix batches -- Rosetta took nine, the fresh sample`s head is two causes.

**B. Run programs the way a user does.**  The sample's largest silent cause and both cache faults of today
(#4282, #4904, #5880) live on the path our runners skip: `pcl script.pl`, first run, cold cache.  Every corpus
instrument gets a first-run variant, and the first-run path becomes a tested path.

**C. Stop probing around fixes.**  Keep exactly one probe per fix: the shape the fix itself could break (it caught
real regressions).  The neighbouring spellings are not tried; a rare difference met by accident is listed per
family (ruled 2026-12-01).  Reading perl's source for a family (#5801-#5804 in the queue) is done **only where a
sample shows that family** -- the rule already set for #5805, made general.

**D. Catch regressions before main.**  Perl's own test suite in its quick form (25 minutes) runs at **every code
merge**, not once per round; the tuned corpora (Rosetta's 650, the Weekly Challenge's 472) run at every merge as
they already do for Rosetta.  The round keeps the slow instruments (the board, the full companion).

**E. Lighter batches.**  Per batch: the targeted gate, the full gate, the sweep (it caught two), the review's
breaking-shape probe.  The everyday run and the Rosetta run move to the merge gate only (they caught nothing per
batch that the merge gate would not have).

**F. State the contract the way PyPy does.**  "A difference from perl that `docs/not-supported.md` does not list
is a bug"; every published number names its corpus, date, pass count and total.

**G. Three tools.**  The REDUCER of section 7 goes into the corpus tool now and runs before every census.  The
parse-agreement check is run once, as the prototype it is, over the next new corpus before its one run -- to
replace its estimated yield by a measured one (it costs half a second a program and needs upkeep with the
emitter).  The opt-in unverified notice of section 5 waits.

## 9. The decisions that are the owner's

1. **Adopt A as the main loop** -- which re-orders the queue of 2026-12-01: the reads against perl's source
   (#5801-#5804) move behind the samples and happen on demand.
2. **Which kinds, in which order** (the table in A is a proposal).
3. **The contract sentence** (F): it is a public claim.
4. **Companion-quick at every code merge** (D): 25 more minutes per merge.
5. **The lighter per-batch bars** (E).
6. **The tools** (G): the reducer now; the parse check once more as a measurement; the notice deferred.
7. **Sample B**: keep it unread for the exit (my recommendation), or spend it now.

## 10. What this review could not measure

- Token costs are not recorded anywhere: cost is in batches and wall hours, which include stops and waits.
- "Ordinary" was not a field before 2026-11-24; older tasks are unmarked.
- The claim that every kind converges like the first two rests on two kinds.
- The parse check's yield on unseen programs and the unverified notice's false-alarm rate beyond about 1,000
  verified programs are extrapolations, marked as such where they appear.
- PerlOnJava's numbers are its own; nobody here re-ran them.
