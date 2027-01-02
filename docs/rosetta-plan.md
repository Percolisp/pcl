# The Rosetta plan -- the held-out sample (exit criterion 2)

**Written s543, 2026-11-24, by the reviewing session on the USER's word: "prepare
a plan for Rosetta; start with that seriously next session".  Task #2104.  This
file is the plan and its running state; the rulings are in `docs/DECIDED.md`
(s543, 2026-11-24), the subset's exit criteria in `docs/supported-subset.md`
section 5.**

## 1. Why this, why now

For months the project counted its own bug list and the list did not shrink:
every fix batch probes the neighbouring spellings against perl and files each
difference, so the count measures how hard we look, not how well programs run.
The USER's rulings of 2026-11-24 change the question from "how many
differences can we find" to **"does a program somebody else wrote run right"**:

* exit criterion 1 counts silent wrongs of ORDINARY code only (21 on the day;
  the 64 rare-spelling ones are listed known divergences);
* a neighbour found by a batch's own probes does not extend the batch unless
  it is ordinary;
* **the evidence for "ordinary" is a real program that holds the shape** --
  and the Rosetta corpus is 650 such programs (652 until s543o) that PCL was never tuned on.

So the corpus does two jobs: it is the measurement of criterion 2, and it is
the source of the next briefs -- a cause that breaks a Rosetta program is
ordinary by definition.

## 2. The corpus

* **What:** the Perl solutions of Rosetta Code (`github.com/acmeism/RosettaCodeData`,
  commit `1d475861d`, 2,239 Perl files), filtered STATICALLY to programs that
  touch no file, process, network, clock or chance, then admitted only if perl
  runs them to completion, deterministically, with output, in under 8 s (the
  s493 selection): 655.  Re-admitted on 2026-11-24 by
  `tools/everyday-smoke.pl --bless-expect` (three perl runs each, one from
  another path): 652 (three refused: two hash-order nondeterministic -- the
  bless said "depends on where the file is" because its third run was the one
  that differed -- and one perl itself exits 255 on under `LC_ALL=C`).  Since
  s543o both steps are one recipe, `tools/rosetta-corpus build`, and the corpus
  is **650**: two of the 652 were broken probes (section 3).
* **Where:** outside every checkout, in `PCLPaths::rosetta_dir` --
  `$PCL_ROSETTA_DIR` when set, else `~/.pcl-cache/rosetta` (beside the module
  cache; `pcl --clear-cache` leaves it alone, a hand `rm -rf ~/.pcl-cache/*`
  does not, and `build` makes it again).  It holds `corpus/rosetta/NNNN-task.pl`
  with its `.expect` (perl's STDOUT) and, for a non-zero exit, `.rc`;
  `refused/` what the admission refused, with `REASONS.tsv`; `work/` the clone;
  `BUILD-INFO` and `build.log`.  On the development box it holds s543o's
  verified build (2026-11-27).  Until s543o the corpus existed only as
  scratch files built by hand (`~/pcl-agent-scratch/s493/angles/rosetta/select.pl`,
  then `~/pcl-agent-scratch/s543/rosetta/`, which holds the 652 and so fails
  `verify` by the two broken probes of section 3).
* **The recipe -- `tools/rosetta-corpus`** (s543o; the rules in
  `tools/lib/PCLRosetta.pm`):
  `build` fetches the pinned commit (`1d475861d7141ef2fafff293d9339f56e4b0f5db`;
  a shallow, blob-less, sparse fetch of `/Task/*/Perl/*`), selects STATICALLY
  with the s493 word filter (verbatim; a candidate's number is its place among
  the candidates in sorted path order), and admits through
  `tools/everyday-smoke.pl --bless-expect --timeout 8` under `ulimit -v 4000000`
  (three perl runs, one a copy at another path from another cwd), refusing
  what printed nothing or more than 200,000 bytes, then re-runs every admitted
  program once, minutes later (the runner's `--verify-with-perl`): a DRIFT is an
  answer that holds the clock or chance, and is refused.  A REBUILD (the
  manifest describes the commit) decides two things the definition decided
  once: the programs the manifest names get the runner's 60 s, not 8 (the 8 s
  rule is a wall clock: 0478 runs 7.8 s here and timed out at load 15), and a
  program admitted here that the manifest does not name is refused with that
  reason (three URL programs use URI, installed here after s493; 0574 0896
  1107 1150 run 4.8-6.6 s on a quiet box, and the clock refused them at s493
  and at load 15) -- THE MANIFEST IS THE CORPUS.  `verify` compares a corpus
  with the MANIFEST `baselines/rosetta-corpus.tsv` (one row per program: name,
  sha256 of the `.pl`, sha256 of the `.expect`, the exit status -- names and
  digests only); `classify` reads a run's outdir and prints each differing
  program's verdict, line and CLASS (section 3's eight).
* **How to run:** `tools/rosetta-corpus run` -- as ONE bounded `heavy.sh` leg
  (3 min 48 s at `--jobs 2` on MAIN-READY-111).  It verifies the corpus against the
  manifest (and refuses to run one that differs), then runs
  `tools/everyday-smoke.pl` on it with `--label ROSETTA`, the cause table
  `baselines/rosetta-causes.tsv` as `--baseline`, `--history
  baselines/rosetta-history.tsv`, `--jobs 2 --timeout 60 --outdir <root>/.rosetta`;
  runner options after it win (`--record`, `--jobs`, a program).  The line a
  batch quotes, BEFORE -> AFTER beside `EVERYDAY:`, is the last one:
  `ROSETTA: N of 650 identical to perl (P %) -- <sha> gen <generation>`, and
  the buckets are the battery's (NEW = a regression; FIXED = the row leaves by
  edit).  `--record` on a clean tree appends a row to the history.
* **What it is NOT:** it has no I/O, no processes, no modules beyond the core
  ones a computation uses.  Files, pipes, sockets and CPAN modules are the
  everyday battery's and the board's.  A good Rosetta number says "the
  language core computes right", nothing more.
* **Licence:** Rosetta Code's text is GFDL 1.2.  **No program and no expected
  output is ever checked into this repository.**  Checked in are: the recipe
  that rebuilds the corpus, the manifest of names and digests, the cause table (program NAME -> verdict -> cause)
  and the history of the number.

## 3. Where it stands (measured 2026-11-24 on MAIN-READY-110 `26d0dac4`, v2-16000)

**547 of 652 identical to perl (83.9 %).**  On 2026-09-20 (v2-1660) the same
selection read 478 of 655 (73.0 %) with 77 silent.  Nobody worked on the
corpus in between: the 69 programs came from the general fixes.

The 105 that differ, by FIRST complaint (`classify.pl`; a class is where the
narrowing starts, not a cause):

| class | programs | what it is |
|---|---:|---|
| SILENT -- exit status as perl's, nothing on stderr, other output | **43** | the list is in `classes.tsv`; the first work |
| LOUD -- dies where perl does not | 28 | 5 are `try` / `e` / `INFINITY` "not exported" by `bigint` / `bignum` / POSIX; 2 are `List::Util` `max` / `min` undefined; 3 are raw Lisp conditions (an untidy error is a bug of its own); the rest one each |
| announced not-supported | 12 | 11 regex code blocks `(?{...})` (ruled), 1 `use bigrat` |
| statement dropped / refused | 11 | 2 are `given` / `when` (ruled); 2 a Unicode variable name; 7 are drops to narrow |
| module missing | 4 | `Unicode::Normalize` (XS) |
| other output with a PCL notice on stderr | 3 | `$SIG{FPE}`, `local` in an expression position, `Internals::SvREADONLY` |
| timeout at 60 s (perl under 8 s) | 2 | `Cycle-detection`, `Power-set` |
| heap / binding stack exhausted | 2 | |

18 of the 105 are outside the subset as it is written today (11 regex
code blocks, 2 `given` / `when`, 4 XS, 1 `bigrat`), which leaves **87 programs
that are ours**, 43 of them silent.  Those two numbers are the starting line.

**s543o (2026-11-27): THE CORPUS IS 650.**  Rebuilding it found two of the
105 to be broken probes, not PCL's: `0359-Distinct-palindromes-within-decimal-numb`
prints one of two outputs, half and half (hash order; its five admission runs
agreed by chance), and `1442-Text-to-HTML`'s expected output holds the date of
its bless (its three runs fell inside one second) -- a SILENT row no fix could
ever clear.  Both left the manifest and the cause table by edit.  On
MAIN-READY-111 the corpus reads **547 of 650**; the starting line is **86
programs that are ours, 42 of them silent** (17 out of the subset: 10 regex
code blocks, 2 `given` / `when`, 4 XS, 1 `bigrat`), each a row of
`baselines/rosetta-causes.tsv` with its class.

## 4. The work, in order (next session)

**Step 0 -- before anything else:** merge whatever of s543l / s543m / s543n is
MERGE-READY (or resume them: `s543/PAUSE-s543.md`, last section), then re-run
the corpus once on that main.  The census starts from that run, not from
this file's table.

**Step 1 -- THE CENSUS (measurement; no fix).  Two agents, the classes split
between them:** agent A takes the 43 SILENT programs, agent B the 44 LOUD /
dropped / notice / timeout / heap ones (42 and 44 since s543o: 1442 left the
corpus).  For every program:

1. reduce it to the smallest reproducer that still differs, perl against PCL
   (the program's own text shrunk; never a guess from the diff);
2. grep the task store, `docs/DECIDED.md` and `docs/not-supported.md` BEFORE
   filing -- expect a third or more to be known tasks, several of them among
   the 64 marked `rare`;
3. one task per CAUSE, not per program: class word first, `triage`,
   `frequency: ordinary` with the program's name as the evidence; an existing
   `rare` task that a program holds is MOVED to `ordinary` with that name;
4. a cause outside the subset is keyed on its `docs/not-supported.md` id and
   not filed again.

The census's product is `baselines/rosetta-causes.tsv`: one row per differing
program -- name, verdict, first differing line, class, the cause in the
board's grammar (`#N`, `NS:<id>`, `UNREDUCED #N`).  It is ALSO the run's
baseline, so it has the runner's columns (name, verdict, line, cause) with the
class inserted before the cause (s543o; the format is in the file's header).
s543o seeds it: one row per differing program, its class from `classify`, its
cause `UNREDUCED #2104` (the 18 outside the subset keyed on their
not-supported id); a census agent edits the cause column row by row, and
`Pl/t/verdict-register-01.t` checks every key, the five fields, the class and
the name.  The bar for "done": every silent program has a cause; every
other one at least a class and a first reproducer; the cause table sums to the
run.  A COUNT is not a finding: each row was re-run for its cause.

**Step 2 -- the instrument (tooling, small, alongside step 1):**
`tools/rosetta-corpus` (the recipe: clone at the pinned commit, select, bless
-- so the corpus can be rebuilt on another machine); `everyday-smoke.pl`
takes the cause table as its `--baseline`, so a run reports NEW / FIXED
against it like the everyday battery does; a history file
`baselines/rosetta-history.tsv` (date, sha, generation, N of M) -- `--record`
refuses a non-default corpus today.  **DONE (s543o, 2026-11-27; the tool landed
in `25b73daf`)**: section 2 is the recipe as built; the cause table is seeded
(103 rows, the census edits its cause column); `tools/rosetta-corpus run
--record` writes the history.

**Step 3 -- THE FIX BATCHES, by cause, largest first.**  Rank the causes by
the number of programs each one breaks; silent before dropped before loud
(the s538 order).  A brief takes a cluster of causes that share a mechanism,
exactly as today's briefs do, with two changes: the members are chosen by
PROGRAMS BROKEN, and every batch quotes `ROSETTA: N of 650` BEFORE -> AFTER
beside its `EVERYDAY:` line.  The probe discipline stays (perl -> base ->
tree, the shape the fix would break), but under the new rule a probe-found
neighbour is filed with its frequency and left unless it is ordinary.

* batch 1 (s543t, 2026-11-28): overloading as the big-number classes use it
  and the bigint / bignum shims -- #5465 (a handler's scalar context), #5468
  (an array operand's count), #5467 (`int`), #2560 (= #932's sub half: the
  capture variables are scoped to the sub frame), #5500 (the import list),
  #5501 (the assignment keys; with #5544, the `=` copy constructor) --
  fourteen programs, **ROSETTA 547 -> 561 of 650**, buckets 0.
* batch 2 (s543w, 2026-11-28): the lexer's term position -- #650 (a word list
  written as a glob: PPI groups BJ BK), #5508 (an anonymous hash after an
  operator: BL), #5509 (`CONST*$var`: the prototype table), #1292 (a glob of
  three interpolation pieces): eight programs, **ROSETTA 561 -> 569 of 650**
  (547 -> 555 on its own base), buckets 0; the eight programs 0473
  1011 1364 0316 0422 0493 0556 0445 `same`; 0119 0649 0710 keyed on what they
  still hold (#5502, #5560, #5507).
* **batch 3 (s543u, 2026-11-28): regex escapes** -- `\K` #5560 (0107 0774 0818
  0838 0923 0925 0927 0933 1050 1298 1306 0266), `\G` in s/// #5461 + a list
  `\G//gc` keeps pos #5462 (0996 1297, and 0071: #5462 was its visible half,
  #5460 no longer shows in it), `\b{wb}` #5561 (1561), and 0649 (its last cause after s543w was `\K`): SEVENTEEN
  programs `same`; 0119 0710 keep their other cause (#5502, #5507): **ROSETTA 569 -> 586
  of 650** on top of batches 1 and 2, buckets 0 (the session log, s543u).
* batch 4 (s543v, 2026-11-28): THE SLICE FAMILY -- #5466 (a slice under a
  modifying scalar operator is its last element, every element vivified),
  #5464 (the right operand of every `OP=` is scalar context), #5469 (a slice
  store from the same array copies it first) -- five programs (0190 0243 0808
  0887 1198), **ROSETTA 561 -> 566 of 650** on its own base 38420fae,
  buckets 0 (three load TIMEOUTs re-run alone); **586 -> 591 of 650** on top of
  batches 1-3 (the session log, s543v).
* batch 5 (s543x, 2026-11-28): A LIST OPERATOR'S FIRST OPERAND -- #5510 (after
  `sort` a scalar is the comparator only when a term follows it: PPI group BN),
  #5504 (an anonymous `sub { }` as map's / grep's EXPR is an expression),
  #5513 (split's defaults have one owner: `map split, LIST`), #5515 (a
  declarator word before `=>` is a string in a paren-less list; `f state => 7;`
  had vanished without a word) -- five programs (0841 1308 0220 1359 1502),
  **ROSETTA 591 -> 596 of 650** on top of batches 1-4 and s543t2, buckets 0
  (the session log, s543x).
* batch 6 (s543y, 2026-11-28): UNICODE IN NAMES, STRINGS AND PATTERNS -- #5514
  (a non-ASCII lexical's write sites: 1497 0313), #5470 (a high byte after an
  interpolated name without `use utf8`: 1336), #1494 (`\N{NAME}` by perl's own
  charnames at transpile time: 0670 1436 1495), #2440 (`\d \s \w \b
  [[:NAME:]]` by Unicode rules: 0641), #2381 (`\X` as UAX #29: 1178 1342 1376)
  -- ten programs, **ROSETTA 596 -> 606 of 650** (the session log, s543y);
  1498 1499 hold `NS:ns-lvalue-subs`, another mechanism.
* batch 7 (s543z, 2026-11-28): THE RUNTIME AND SHIM SINGLES -- #5502
  (`builtin::` is perl 5.40.3's list: 0294 0119), #5506 (POSIX is perl's
  export list: 0399 1049), #5516 (a vec update answers the stored field:
  1053), #5471 (a package scalar holds a named aggregate's ref: 1480), #1716
  (DATA is the source file: 1118), #1475 (sprintf keeps -0.0's sign: 0442),
  #5511 (a short-circuit operand in a modifying deref is a read: 1093, which
  keeps #5463) -- eight programs `same`, **ROSETTA 606 -> 614 of 650** on
  top of batches 1-6 (buckets 0, `scratch/s543z/legs/r1.log` on the tree rebased over MAIN-READY-121; the session log, s543z).
* batch 8 (s543aa, 2026-11-28 / 29): THE EXPRESSION AND LOWERING SINGLES --
  #5463 (a builtin as an array subscript is the call: 0129; 1093's second
  cause), #4807 (`&$_(ARGS)`: 0333), #1594 (a lone bareword in a bare paren
  list is the string: 0523), #1285 (`NAME { ... }` after a no-prototype sub is
  an anonymous hash: 0903), #5503 (a nested lvalue group is flat: 0188), #5460
  (the comma operator's non-last operands: no program since s543u), #5517 (a
  foreach over a range counts in every form: 0557 1291) -- eight programs
  `same`, 1093 with them (its #5511 half was batch 7's), **ROSETTA 614 -> 622
  of 650** on top of batches 1-7 (buckets 0, `scratch/s543aa/legs/rosetta-after.log`
  on the tree rebased over MAIN-READY-122; the session log, s543aa).
* batch 9 (s543ab, 2026-11-29 / 30): THE SCOPING SINGLES -- #2644 (a `my` a `my sub`
  captures is a new variable at every execution of its declaration: 1432),
  #5507 (a signature sub's `state` has one name for its nested named subs:
  0710), #5505 (`my VAR, TAIL;` is `my VAR; TAIL;`: 0306), #5512 (a `local`
  in a void ternary arm: 1259) -- four programs `same`, **ROSETTA 622 -> 626
  of 650** on top of batches 1-8 (buckets 0, `scratch/s543ab/legs/after-tree-86300605.log`
  on the tree rebased over MAIN-READY-123, after an untimed warm-up of 0015 / 0033
  for the generation bump; the session log, s543ab).

**Step 4 -- beside it, one slot:** the ordinary silent wrongs that no Rosetta
program holds but the board or perl's documentation does (the 21 of the first
pass, less what s543l / s543m / s543n close).

**Step 5 -- the exit, and the truly held-out sample.**  When no Rosetta
program inside the subset is SILENTLY wrong and every other differing one
carries a cause, Rosetta has stopped being held out -- we will have tuned on
it.  Criterion 2 then asks for a FRESH sample, run ONCE: programs by other
authors that nobody here has looked at.  The source, **accepted by the USER
(2026-11-24)**: the Perl solutions of the Perl Weekly Challenge
(`github.com/manwar/perlweeklychallenge-club`: thousands of small programs by
hundreds of authors, many of which read arguments and files, so it covers
what Rosetta's filter threw out), selected by the same recipe.  It is fetched
only when step 3 is done, so that it stays unseen.  What it shows decides
whether the freeze ends: a silent wrong in it reopens criterion 1, not the
subset.

## 5. What would change this plan

* If the census finds that most of the 43 silent programs share a handful of
  causes, step 3 is two or three batches and the exit is near.  If it finds
  43 different causes, the tail is long and the USER decides how far down it
  the claim needs to go -- a number such as "95 % identical, no silent wrong
  in the subset" is a legitimate place to stop.
* The two timeouts and the heap cases are speed and memory, which the subset
  file puts outside the correctness claim; they are listed, sized, and not
  first.
* The 18 out-of-subset programs are the cheapest evidence there is for the
  USER's open boundary questions (`docs/supported-subset.md` section 6):
  eleven of them are regex code blocks.

## 6. The census (step 1)

### 6a. The silent programs (s543p, 2026-11-27, CODE `496df8b1` = MAIN-READY-113)

**42 programs, 21 causes, 10 of them known before the census** (8 open tasks
and 2 not-supported ids); **0 FIXED-BY a merge** since the -111 run (all 42
re-run after s543m's merge: unchanged).  Every program was re-run, reduced to
a neutral reproducer that still differs, and its cause confirmed by a
perl-equivalent rewrite in a scratch copy that makes the program identical to
perl (two programs hold two causes: 0071, 0195).  No program is UNREDUCED.
Program names only (GFDL: no text, no output); the reproducers are in the
tasks.

| cause | class | programs | names | task | known before | IN / OUT | with |
|---|---|---:|---|---|---|---|---|
| `\K` (11) and `\b{wb}` (1) never match: escapes passed to cl-ppcre untranslated | SILENT | 12 | 0107 0774 0818 0838 0923 0925 0927 0933 1050 1298 1306 1561 | #5560 (`\K`, 11) #5561 (`\b{wb}`, 1); was `NS:ns-regex-escapes` | yes (ns) | **IN (ruled by the reviewing session 2026-11-28, DECIDED s543: the subset's "regexes within cl-ppcre's reach"; the ns row was an audit, not a ruling; flagged to the USER)** | #2381 #2440 #1494 |
| an overloaded operator's handler runs in the caller's (dynamic) LIST context: Math::BigInt/BigRat `/` returns quotient and remainder | SILENT | 3 | 0195 0567 1473 | #5465 | new | IN | #5468 #5467 #2560 |
| a slice as the operand of a modifying scalar op (`@h{LIST}++`, `undef @h{LIST}`, `@$r[$i] += x`) does nothing | SILENT | 3 | 0243 0808 0887 | #5466 | new | IN | #5464 #5469 |
| `\X` is base + combining marks, not UAX #29 (flags, ZWJ emoji, Hangul jamo) | SILENT | 3 | 1178 1342 1376 | #2381 | yes (moved to ordinary) | IN | ns-regex-escapes |
| integers are unbounded: no 64-bit wrap, no NV past 2**64, `%d` of a UV | SILENT | 3 | 0477 0672 1479 | `NS:ns-integers-unbounded` | yes (ns, by design #1513) | OUT (by design) | -- |
| `Math::BigRat->new("N/D")` is 1 | SILENT | 2 | 0195 0545 | #2560 | yes (ordinary) | IN | #5465 |
| `\G` in a substitution is a literal `G` | SILENT | 2 | 0071 0996 | #5461 | new | IN | #5462 (rare) #5460 |
| `int($obj)` ignores the class's `int` overload (BigInt becomes a plain number) | SILENT | 2 | 0351 1122 | #5467 | new (#1005 left `int` out) | IN | #5465 #5468 |
| `\N{NAME}` is not implemented (literal text) | SILENT | 2 | 0670 1436 | #1494 | yes (ordinary) | IN | ns-regex-escapes |
| a non-last comma operand in void / scalar context runs in LIST context | SILENT | 1 | 0071 | #5460 | new | IN | #5462 (rare) |
| a bare builtin (`length`) as an array subscript is autoquoted to index 0 | SILENT | 1 | 0129 | #5463 | new | IN | #246, #1285 |
| an ELEMENT `+=` a slice adds the slice's count | SILENT | 1 | 0190 | #5464 | new | IN | #5466 |
| printf float conversions drop the sign of `-0.0` | SILENT | 1 | 0442 | #1475 | yes (moved to ordinary; #2532 item 1 is the same) | IN | -- |
| POSIX bracket classes `[[:lower:]]` etc. are ASCII ranges | SILENT | 1 | 0641 | #2440 | yes (ordinary) | IN | ns-regex-escapes |
| `f { 'key' => ... }` with a no-prototype sub passes the block's value, not an anon hash | SILENT | 1 | 0903 | #1285 | yes (moved rare -> ordinary) | IN | #5463 |
| an ARRAY operand of an overloaded op is its first element, not its count (`use bigint`) | SILENT | 1 | 0904 | #5468 | new | IN | #5465 |
| `seek DATA, 0, 0` rewinds to the data section, not the source file | SILENT | 1 | 1118 | #1716 | yes (moved to ordinary) | IN | -- |
| a slice assignment from the same whole array reads it while writing | SILENT | 1 | 1198 | #5469 | new | IN | #5466 |
| without `use utf8`, a high byte after an interpolated `$name` is read into the name | SILENT | 1 | 1336 | #5470 | new | IN | -- |
| a no-initialiser `my` captured by a `my sub` keeps the first call's value | SILENT | 1 | 1432 | #2644 | yes (moved to ordinary) | IN | -- |
| `ref(\$s)` is SCALAR (perl REF) for a package `$s` holding a ref to a named aggregate | SILENT | 1 | 1480 | #5471 | new | IN | -- |

Found on the way and filed as `rare` (no program depends on it alone):
#5462, a list-context `\G` match ignores `/c` (0071 reaches it only through
#5460).  The fix batches this table suggests, largest first: **overload
dispatch** (#5465 #5468 #5467, with #2560: 7 programs), **the slice family**
(#5466 #5464 #5469: 5), **regex escapes and Unicode** (#2381 #2440 #1494 and
the `\K` / `\b{wb}` decision: 6 IN + 12 if `\K` comes in), **`\G` and
context** (#5461 #5460 #5462: 2), then the singles.

### 6b. The loud, dropped and resource programs (s543q, 2026-11-28, CODE `6a1301ed` = MAIN-READY-114)

**44 programs, 30 causes, 11 of them known before census B** (6 older open
tasks, 4 filed the same day by census A and the reviewing session, 1
not-supported id); **19 new tasks, #5500-#5518; 0 FIXED-BY a merge** (all 44
re-run on s543m's tree, the `local` / `%SIG` ones again after s543l's merge:
unchanged); **0 UNREDUCED**.  Every program was re-run, reduced to a neutral
reproducer, and its cause CONFIRMED by a perl-equivalent rewrite of that
spelling in a scratch copy that makes the program identical to perl; four
programs hold two or three causes (0119 0649 0710 1093), so the table counts
50 program-causes.  The two TIMEOUT programs are NOT slow: both are endless
loops of a correctness cause (#5514, #5516) -- no `SLOW:` task; the two
EXHAUSTED ones were sized through one bounded leg (#1929, #5518).  Six
programs end in a raw Lisp condition: that FORM is #1427's (and #2556's for
the two resource deaths), the cause is in the table.  Program names only
(GFDL); the reproducers are in the tasks.

| cause | class | programs | names | task | known before | IN / OUT | with |
|---|---|---:|---|---|---|---|---|
| a word list written as a glob, `<a b>`: after `use Module` it imports nothing (PPI: an operator; PCL's rebuild drops the spaces and makes a readline), after `[` a spaced `< a b >` drops the statement | LOUD 6, DROPPED 2 | 8 | 0119 0316 0422 0473 0649 0710 1011 1364 | #650 | yes (moved rare -> ordinary) | IN -- PPI: **needs the USER's word** (the PPI program is closed); the import half has a few-line PCL fix | #1292 #5508 |
| `use bigint try => LIB` / `lib =>` and `use bignum qw(e PI)`: the shims hand every import argument to Exporter and die | LOUD | 4 | 0033 0715 0998 0161 | #5500 | new | IN | s543t's batch |
| `\K` never matches (here the 2nd / 3rd cause of three LOUD programs, the only stdout cause of 0266) | LOUD, NOTICE | 4 | 0119 0266 0649 0710 | #5560 | yes (census A: 11 silent programs) | IN (ruled 2026-11-28) | s543u's batch |
| an ARRAY operand of an overloaded op is its first element (`@rows == 2` under bigint dies in objectify; Math::Complex `/ @_`) | LOUD, NOTICE | 2 | 0110 0466 | #5468 | yes (census A) | IN | s543t, #5501 |
| `builtin::indexed` is not implemented (the import skips it, the call dies) | LOUD | 2 | 0294 0119 | #5502 | new | IN | -- |
| lib/POSIX.pm lacks `getenv` and `INFINITY` (and the C99 constants / math functions) | LOUD | 2 | 0399 1049 | #5506 | new | IN | #5500 (a shim's import) |
| `sort $scalar OP ...` takes the scalar as the comparator: a drop (`=~`, `$_ > 0 ?`) or a raw `NIL is undefined` | DROPPED | 2 | 0841 1308 | #5510 | new | IN | #1427 |
| a non-ASCII lexical's WRITE sites emit an unescaped symbol (:invert reads it as another name): unbound, or an endless loop | LOUD, TIMEOUT | 2 | 1497 0313 | #5514 | new | IN | -- |
| a foreach range is materialized in the modifier form and with a `use constant` end: `for 1 .. Inf` dies out of memory | LOUD | 2 | 0557 1291 | #5517 | new | IN | #1427 (the raw die) |
| an `:lvalue` sub assigned to | DROPPED | 2 | 1498 1499 | `NS:ns-lvalue-subs` | yes (ns, deferred #930) | OUT | -- |
| `$a[shift]`: a builtin name as a subscript is autoquoted (1093's 2nd cause) | LOUD | 1 | 1093 | #5463 | yes (census A) | IN | #5511 |
| `\G` in a substitution is a literal G | LOUD | 1 | 1297 | #5461 | yes (census A) | IN | s543u's batch; #3414 (its notice) |
| a `state` variable of a SIGNATURE sub is invisible to a named sub nested in it (0710's 2nd cause) | LOUD | 1 | 0710 | #5507 | new | IN | -- |
| `pop @{ $h{k} \|\| [] }` / `shift @{ $a[-1] // [] }` fetch the element as an LVALUE: the key is created, an empty array dies | LOUD | 1 | 1093 | #5511 | new | IN | #165 (the inverse) |
| an overloaded ASSIGNMENT operator (`+=` `-=` `.=`) is never called | LOUD | 1 | 1253 | #5501 | new | IN | s543t, #5468 |
| nested paren groups on a list-assignment LHS are not flattened | LOUD | 1 | 0188 | #5503 | new | IN | -- |
| `map(sub { ... }, LIST)` (the EXPR form) runs the sub's body per element | LOUD | 1 | 0220 | #5504 | new | IN | #5513 (map's EXPR path) |
| `my $x, $y;` in a block whose named sub uses $x refuses the file ("possibly captured") | LOUD | 1 | 0306 | #5505 | new | IN | #318 #2058 |
| PPI lexes `{` after `not` / `!` as a block: the anon hash is dereferenced as a list | LOUD | 1 | 0493 | #5508 | new | IN -- PPI: needs the USER's word | #650 #286 |
| `CONST*$var` (no space) is lexed as a glob cast after a bareword: a drop (PCL's prototype table knows CONST) | DROPPED | 1 | 0556 | #5509 | new | IN | ppi-upstream-bugs §12 (`_repair_glob_multiply`) |
| a `local` in a TERNARY arm is refused (#3370's closed refusal) | DROPPED | 1 | 1259 | #5512 | new | IN | #3414 |
| `map split, LIST` emits a one-argument split: a raw arity condition | LOUD | 1 | 1359 | #5513 | new | IN | #5504, #1427 |
| `state` / `my` / `our` / `local` before `=>` in a paren-less argument list is dropped | LOUD | 1 | 1502 | #5515 | new | IN | -- |
| the value of `++vec(...)` / `vec(...) = V` is the untruncated number: the counter never carries (an endless redo) | TIMEOUT | 1 | 1053 | #5516 | new | IN | -- |
| `&$_(ARGS)` is dropped | DROPPED | 1 | 0333 | #4807 | yes | IN | -- |
| `(Bareword)[i]` in a list is called, not the string | LOUD | 1 | 0523 | #1594 | yes | IN | -- |
| a spaced `< $var >` glob emits a 3-argument `p-.` (a raw arity condition) | LOUD | 1 | 0445 | #1292 | yes | IN | #650, #1427 |
| `\N{name}` is literal text (and charnames' script list is not found) | NOTICE | 1 | 1495 | #1494 | yes | IN | census A (0670 1436) |
| recursion deeper than ~10,000 exhausts the binding stack (perl: 100,000 in 0.4 s) | EXHAUSTED | 1 | 0293 | #1929 | yes | IN (criterion 4) | #2556 (the form) |
| SBCL's fixed 1 GB heap; a foreach over `split //` costs 1.2-3x perl's memory (perl needs 2.1 GB here) | EXHAUSTED | 1 | 0478 | #5518 | new | IN (criterion 4) | #2556 (the form), #1590 |

**Frequency:** #650 moved rare -> ordinary (eight programs); #4807 #1594 #1292
#3414 #1427 #1929 #2556, which had no field (= ordinary), now name their
programs.  `tools/task-triage.pl` on the live store: 33 ordinary + 62 rare
(after census A) -> **41 ordinary + 61 rare** (#650 and the seven new silent
shapes: #5503 #5504 #5507 #5511 #5514 #5515 #5516).  **No duplicate with
census A**: its #5463 #5468 #5461 and the reviewing session's #5560 were
appended, not refiled.

**The fix batches this table suggests, largest first:** **the lexer's term
position** (#650 #5508 #5509, with #1292: 11 programs; #650 and #5508 need the
USER's word on the closed PPI program, but #650's six import programs need
only PCL's rebuild to keep the spaces); **overloading and the big-number
shims** (#5500 #5501 #5468, already in s543t: 7 programs); **regex escapes**
(#5560 #5461, already in s543u: 5); **list operators' first operand** (#5510
sort, #5504 / #5513 map's EXPR form, #5515 the paren-less list: 5 programs,
one parser area); **the shims' missing names** (#5502 builtin::indexed, #5506
POSIX: 4); then the singles, and the two resource tasks for the criterion-4
decision.

### 6c. How many of the causes were new (the reviewing session, 2026-11-28; counted from the table as it stood at the census's end, `749eaf0e`)

103 differing programs, **51 distinct causes** (a program can hold two or three, so the program column adds up to more than 103):

| what the cause was | causes | programs |
|---|---:|---:|
| NEW, not in the task store -- a silent wrong | 19 | 28 |
| NEW, not in the task store -- loud, dropped or a resource | 11 | 18 |
| a row of the not-supported AUDIT with no task and no owner (`\K`, `\b{wb}`) -- silent | 2 | 16 |
| a task existed -- silent | 6 | 16 |
| a task existed -- loud or other | 7 | 9 |
| a not-supported id, out of the subset | 6 | 22 |

* **30 of the 45 causes that are ours were not known at all** (32 with the two audit rows), 19 of them silent wrongs of ordinary code that the gate, perl's own tests and the CPAN board had never shown.
* The largest single cause, `\K` (15 programs), was "known" only as a row of an audit table; the second, the word list written as a glob (8), was marked rare.  Of the 13 causes that had a task, 8 were marked rare or carried no frequency.
* The tail is long: 34 of the 51 causes break exactly one program.
* The fix batches found MORE while fixing (eleven tasks): two ordinary bugs fixed on the spot (#5544 `use bigint` and a C-style loop; #5600 a comparison rebuilt as a glob), the core bug behind #2560 (captures leaking out of a called sub, #932's sub half), eight rare ones filed (#5541 #5542 #5543 #5563 #5564 #5565 #5601 #5602) and one cost (#5545).
* What it says about the method: the count of open silent wrongs had stood at about 105 for six weeks while batches fixed and filed in step; one night on programs nobody here had written named about forty bugs that were in nobody's list.  That is the case for the plan's step 5 (the fresh sample) and for running a held-out corpus as a standing instrument.

## 7. The fresh sample (step 5; s544c, 2026-12-01)

Exit criterion 2 asks for programs nobody here has looked at, run ONCE.
After nine fix batches the Rosetta corpus is no longer held out (we tuned
on it), so the second corpus is the Perl solutions of the Perl Weekly
Challenge, selected by a rule written down before anyone fetched or looked
at the repository, built by the Rosetta recipe and measured by one run.

### 7a. The rule of the sample (fixed in `briefs-and-rules-for-claude-subagents/s544/s544c-prompt.md` before the fetch)

1. **Source**: `https://github.com/manwar/perlweeklychallenge-club` (accepted
   by the USER, 2026-11-24); the commit is the head of its default branch at
   the fetch, written into `tools/lib/PCLRosetta.pm` as the pin -- every name
   and digest is a fact of that commit.  **The pin**: `a0c5b7336f19f646f5f6a5dd45ea704d2c1db21b`
   (`git ls-remote ... HEAD`, 2026-12-01 18:16:18 EET, taken once).  Fetched as the Rosetta recipe fetches
   (shallow, blob-less, sparse: only the candidate paths), anonymously, into
   `PCLPaths::pwc_dir` (`$PCL_PWC_DIR`, else `<cache root>/pwc`).
2. **Candidates**: every path matching `^challenge-\d+/[^/]+/perl/[^/]+\.pl$`;
   the AUTHOR is the second path component.
3. **Order**: by the hexadecimal SHA-256 of `<commit sha>:<path>`, ascending
   -- nobody chose it and nobody can tune it.
4. **Static selection**: `PCLRosetta::static_refusal` verbatim (the s493 word
   filter), so the two numbers are comparable; refusals counted by word.
5. **Admission**: exactly the Rosetta admission (three perl runs, one a copy
   at another path from another cwd, all agreeing in STDOUT and exit status;
   no arguments, stdin `/dev/null`, `--timeout 8`, `ulimit -v 4000000`;
   refused when it printed nothing or more than 200,000 bytes; a program whose
   perl run exits non-zero is REFUSED (`perl-fails`) unless its own text
   declares `# expect-rc: N`), then the drift pass.
6. **Breadth** (as reset, N2): at most FIVE admitted programs per author in a
   sample; a later candidate of that author is skipped (`author-cap`: neither
   admitted nor refused).
7. **SAMPLE A** (as reset, N1 / N3 / N4): the candidates whose order key
   begins with a hex digit 0-7 form HALF A; sample A = the first 500 admitted
   of half A in the order of 3 under 4-6 -- or, if the half runs out first,
   EVERYTHING it admits (not an error: the number reads `PWC-A: n of N` with the
   N the build produced, fixed before the one run, never adjusted).  The walk
   stops there and the stop position (the order position of the last admitted)
   is recorded; a program's NAME keeps its position in the whole order.
8. **SAMPLE B is RESERVED and UNSEEN** (as reset, N1): HALF B, the keys 8-f,
   with its own author cap -- never read, built, run or named until the exit;
   it is the sample for the exit, after the causes sample A shows are dealt with.
9. **Nothing of a program enters the repository**: the repository holds this
   rule, the MANIFEST `baselines/pwc-corpus.tsv` (names, the two digests, the
   exit status), the CAUSE TABLE `baselines/pwc-causes.tsv` and the HISTORY
   `baselines/pwc-history.tsv`; a task's reproducer is rewritten to the
   mechanism, never an excerpt.

**The reset of clauses 6-8 (N5).**  The brief said 1,000 programs at three per
author, A a prefix of the order and B what follows it; both numbers were
written before the repository had been seen.  At the pin the candidate rule
matches 19,315 paths of only 215 authors, so three per author held at most 576
(a bound from path counts alone, before any program was read or run).  The
reviewing session reset clauses 6-8 from those counts the same hour (2026-12-01
18:3x): two halves by the order key, five per author, 500 or all of half A.

**The rule as applied** (the reviewing session's three rulings of 2026-12-01,
asked before any fetch; binding):

* clause 5 is the Rosetta admission UNCHANGED: a non-zero perl exit is a
  refusal (`perl-fails`, counted) unless the program declares `# expect-rc: N`
  (the brief's first text said such a program was admitted with its `.rc`;
  that misread the Rosetta `.rc` files and was struck before the fetch).  A
  program that prints a usage line and exits 0 is admitted -- it is a program
  perl runs -- and is counted for the report only, by a rough word test after
  the run;
* clause 6 counts ADMITTED programs: a candidate is `author-cap` once its
  author already has the cap (five since the reset) admitted; a static or admission refusal uses up
  nothing; the cap is checked FIRST, so a capped candidate is never read;
* clauses 7 / 8 are applied as a lazy walk in PREFIX chunks
  (`PCLRosetta::plan_chunk`): a chunk never holds more pending candidates than
  programs still needed, and is cut BEFORE the first candidate whose cap
  status is undecided (its author's admitted count plus the author's pending
  candidates in the chunk reach the cap).  So the chunked walk admits exactly
  the set the strictly sequential walk admits, and nothing after the stop is
  read or run.  The drift pass runs after the walk; a drifted program is a
  refusal, and the walk is re-taken over the cached verdicts until nothing
  drifts (the same set as a sequential walk with the drift in the verdict).

**The tooling: ONE recipe, two corpora (rule 11).**  `tools/rosetta-corpus
--corpus rosetta|pwc` (default `rosetta`, the switch before or after the
command word); a corpus is a DESCRIPTOR in `tools/lib/PCLRosetta.pm`
(`corpus()`, `corpora()`: upstream and pin, candidate rule, order, selection
`all` | `walk`, sample size and author cap, home, manifest / cause table /
history, result label).  The static filter, the admission, the drift pass,
`verify`, `run` and `classify` are the same code; only the selection differs
(Rosetta: every candidate numbered in sorted path order; pwc: the walk).  A
rebuild against a manifest for the pinned commit admits exactly the named
programs (THE MANIFEST IS THE CORPUS; no walk).  The pwc walk takes only its
half (`PCLRosetta::in_half`); the other half is counted and never read.
`fetch` is the build's first step alone (the clone, nothing selected, read or
run).  `Pl/t/verdict-register-01.t`
checks both cause tables by one loop over `corpora()`; `tools/t/rosetta-corpus.t`
drives the walk on a synthetic clone (the order, the half, the cap, the drift
re-walk, the stop, a half that runs out, nothing after the stop and nothing of
the other half read).

**The confinement (the reviewing session's ruling of 2026-12-01 18:4x; KEPT at 20:1x in the owner's absence; one
commit of its own, so the owner can still drop it).**  The programs are public contributions nobody vetted, and the
static word filter is not a security boundary, so EVERY execution of one -- perl's admission runs, the drift pass,
PCL's transpile + run, a census re-run, a hand probe -- runs under bubblewrap (`tools/lib/PCLConfine.pm`): no network,
its own pid and ipc namespaces, the filesystem read-only, `/tmp` `/run` and the home directory empty tmpfs with only
the checkout, the program's directory and perl's prefix shown read-only, an environment whitelist, its own PCL cache
root `PCLPaths::confined_dir` (nothing unconfined loads from it); a self-test first, no unconfined fallback.  One exec
point (the runner's `--confine`), switched by the descriptor (`confine => 1` for pwc; `run --confine` once for Rosetta,
whose programs were never vetted either but have run here since s493); `tools/pcl-confined CMD` for a hand probe.  A
confined run is ONE program at a time: every sandbox is pid 2 and PCL's cache temp names are per pid (#5880).

**The heap of a sample program (s555af, #5518).**  Every step of `tools/rosetta-corpus` sets `PCL_DYNAMIC_SPACE_MB=3072`
unless the caller names a heap: a sample number since s555af means "the program on a 3 GB heap", where the numbers
before it were on SBCL's 1 GB (`docs/caching.md` 1c).

**The proof that the confinement does not move the measurement.**  The first confined Rosetta run read 623 of 650
(beside another batch's gate, load ~9): two `use bigint` programs timed out compiling Math::BigInt into the new, empty
confined cache, and 1212-SHA-1 died of an SBCL assertion at Digest::SHA's first load -- two sandboxes, both pid 2,
had written one cache temp file (#5880).  The three re-run alone on the warm cache matched perl, and the second full
confined run read **626 of 650, buckets 0** (248 s at load ~8).

**The world holds Test2's seed (#6001; the reviewing session's ruling of 2026-12-02, built by s545b 2026-12-04).**  A
program that says `use Test2::V0` (without `-no_srand`) loads Test2::Plugin::SRand, which seeds `srand` from the LOCAL
DATE and prints `# Seeded srand with seed 'YYYYMMDD' from local date.` on STDOUT -- so 24 expectations of sample A held
the admission's day, and the admission's three runs on one day cannot see a dependence on the day.  The rule: **the
runner's one world (`child_env`, `tools/lib/PCLEveryday.pm` since s545d, used by perl's side, PCL's and the reducer alike; the confinement's
whitelist keeps it) sets `T2_RAND_SEED=20261201`** -- the admission day's own seed, so `srand` is seeded as it was then
and the note reads `... from environment variable.` on both sides.  The 24 were re-recorded under it (perl only,
confined, one at a time, the admission's `--bless-expect` with its limits): each differs from its old expectation in
the note line alone; their `.expect` digests in `baselines/pwc-corpus.tsv` changed BY EDIT, keyed #6001 in its header.
**The procedure for a corpus built before this rule** (s545d's `pwcin` build): a word test of the admitted `.expect`
files for `Seeded srand`, then exactly those re-recorded the same way and their digests edited, keyed #6001.  A program
whose expectation holds the date by any other road is named by the drift pass (`--verify-with-perl`, confined) at a
run and is judged `drifted`, not `differ`; on 2026-12-04 the drift pass over all 472 named ONE program, by hash order
(`pwc/06892`, already a `HARNESS #5883` row), none by the date.  No faked clock: none is installed and none is added.

### 7b. The build (2026-12-01 20:43-20:46, an exclusive leg, the admission confined)

The first build died after 360 admitted: a program printed gigabytes in its eight seconds and the runner ran out of
memory reading them -- not a build; the runner now reads at most 64 MB of a program's output (more is refused as
huge output) and the admission adds `ulimit -f`.  The second: **19,315 candidates** of 215 authors in 400 challenges;
half A 9,668 candidates, half B 9,647 (counted, never read); the walk went to the end of half A -- **it ran out: N =
472 admitted**, of 136 authors and 231 challenges, the last at position 9,630 of the order.  Refused on the way:
author-cap 6,292; the static filter 2,585 (ARGV 1,643, `$0` 301, `<>` 112, time 101, times 72, STDIN 47, `$$` 44,
open 43, dump 41, rand 28, the rest under 28 each); the admission 319 (perl fails 274, no output 30, nondeterministic
13, drift 1, huge output 1).  `verify` passes; the first and the last program rebuilt by hand from the commit match
the manifest.  No admitted program prints a usage line (the clause 5 count: 0).

**The warm-up (between the build and the run; the ruling's W2).**  Programs of OUR OWN (`use M; print "ok\n"`,
confined, twice each) for the 34 modules on a `use` / `require` line of the 472 and the 40 more under `lib/`: 70
loaded, 4 failed (B::Deparse, Unicode::Normalize, Unicode::UCD, diagnostics); Test2::V0's first compile took 67 s,
past the 60 s a program gets.  A record, not a lever: nothing changed because of it.

### 7c. THE NUMBER

**`PWC-A: 386 of 472 identical to perl (81.8 %) -- fe532724 gen v2-18100`** -- THE ONE RUN, 2026-12-01 20:59-21:04,
an exclusive leg, confined, one program at a time, on the warm confined cache, code MAIN-READY-129; written down
before any differing program was read; `baselines/pwc-history.tsv` row 1.  (Rosetta on the same code: 626 of 650,
96.3 %.)

### 7d. The classes (`tools/rosetta-corpus --corpus pwc classify`)

| class | programs |
|---|---:|
| SILENT -- exit status as perl's, nothing on stderr, other output | **32** |
| LOUD -- dies where perl does not | 38 |
| other output with a PCL notice on stderr | 5 |
| statement dropped / refused | 4 |
| module missing | 4 |
| announced not-supported | 2 |
| timeout at 60 s | 1 |

### 7e. The causes, by programs broken (`baselines/pwc-causes.tsv`; s544c's census, every row reduced, none UNREDUCED)

| cause | class | programs | key | known before |
|---|---|---:|---|---|
| Test2::V0 does not run (the release() context error; an import list's raw `pl-plan`; a run-time installed `is`) | LOUD 31, NOT-SUPPORTED 1, + 1 beside #5887 | 33 | #5881 | new |
| the declared plan (`tests => N`) is printed again at the end of a FIRST run | SILENT 23, NOTICE 4 | 27 | #4282 | yes (an open task with no frequency: moved to ordinary, labelled silent) |
| Unicode::Normalize is XS | MODULE-MISSING | 4 | NS:ns-xs | yes (listed) |
| an inconsistent (boolean) sort comparator orders unlike perl's merge sort | SILENT 1, LOUD 1 | 2 | #5885 | new |
| a list-context call as `is_deeply`'s argument arrives as one array (`Dumper` as the name) | SILENT | 2 | #5882 | new |
| `use diagnostics` dies at load | LOUD | 2 | #5889 | new |
| `@ARG` inside a sub under `use English` | SILENT | 2 | NS:ns-use-english | yes (listed, #502) |
| regex code blocks | LOUD 1, NOT-SUPPORTED 1 | 2 | NS:ns-regex-code-blocks | yes (listed) |
| smart match / given-when | DROPPED | 2 | NS:ns-given-when | yes (listed) |
| a sub ending in `COND ? X : ()` gives one element in a parenthesized list / push | SILENT | 1 | #5884 | new |
| strftime `%V` in late December of a 53-week year | SILENT | 1 | #5886 | new |
| perl's own hash order: the program was admitted by chance | SILENT | 1 | HARNESS #5883 | new (the admission's) |
| a named sub nested in a sub ("will not stay shared") | SILENT | 1 | NS:ns-will-not-stay-shared | yes (listed) |
| the left operand of `//` evaluated in list context | NOTICE | 1 | #5757 | yes (an open task) |
| `$h{@_}` in a sub is not the count of `@_` | LOUD (by its failed rows) | 1 | #5888 | new |
| `use builtin qw/true false/` imports nothing | LOUD | 1 | #5887 | new |
| regex recursion `(?&name)` | LOUD | 1 | NS:ns-regex-recursion | yes (listed) |
| a `local` in a C-style for's init is refused | DROPPED | 1 | #5890 | new |
| `class` / `field` / `method` | DROPPED | 1 | NS:ns-class-syntax | yes (listed) |
| an eval STRING of a ~23,000-term sum: perl 0.09 s, PCL past 60 s | TIMEOUT | 1 | #5891 (SLOW, out) | new |

**Where each cause was known (for the method review, #5808)**: (a) in the Rosetta census's table -- ns-xs, ns-regex-code-blocks, ns-given-when (8 programs); (b) an open task before today -- #4282, #5757 (28; #502 behind ns-use-english); (c) listed not supported -- ns-xs, ns-use-english, ns-regex-code-blocks, ns-given-when, ns-will-not-stay-shared, ns-regex-recursion, ns-class-syntax (13); (d) new -- #5881-#5891 (45 programs, 9.5 % of the 472; 43 without the admission's hash-order row and the SLOW one).  41 programs fail only for causes known before.

**20 causes** (pwc/01911 holds two, so the column adds to 87 for 86 programs); **9 known before** (2 open tasks, 7 listed non-support), **11 new** (#5881-#5891; plus #5880, the
confinement's cache collision, found by the proof).  13 programs are outside the subset by a listed id, 1 is the
admission's (#5883); **72 are ours**.  Two causes hold 60 of the 86: #5881 (Test2::V0) and #4282 (the first run's
second plan line) -- the fix batches this table picks, largest first; then the singles.  No rare cause needed a new
listed entry (ruling B): every new cause is ordinary by its program.  Of the 32 SILENT programs, 23 are #4282, which
only a FIRST run shows -- and every run of a held-out program is a first run (when its tree's compiler fingerprint or
the run's `--outdir` is new: a re-run of the same code into the same outdir is a WARM run, #6002).

Every cause's reduced reproducer was run once more on MAIN-READY-130 (merged while the census ran): none answers as
perl there, so no row is `fixed by -130`; the number stays the one run's, on -129.

**What sample B is**: the other half of the order (keys 8-f, 9,647 candidates, its own cap of five per author), never
read, built or run; the sample for the exit (supported-subset criterion 2), after the causes above are dealt with.

### 7f. The first fix batch: s545b (2026-12-01/02, resumed and closed 2026-12-04) -- #4282, #5881, #5882; SAMPLE A IS NOW A TUNED CORPUS

The batch the cause table picked (the owner's queue item 2): the two causes that held 60 of the 86 failures, and
#5882 (2 programs) added by the reviewing session.  Fixed from reproducers of our own; the sample was the bar at the
end, each run confined, one program at a time, a FIRST run (a fresh `--outdir`: #6002), under the world of 7a
(`T2_RAND_SEED`, #6001).

**`PWC-A` BEFORE -> AFTER: `386 of 472` (the base, code MAIN-READY-131) -> `PWC-A: 441 of 472 identical to perl
(93.4 %)`** (`baselines/pwc-history.tsv` row 2; buckets NEW 0, MOVED 0; 55 rows left the cause table).

* **#4282** (27 programs, all left): the exit-time build of a script re-ran every `use`'s import; it now evaluates
  nothing of a text that has already run (ir-spec 9).  Two of the 27 also had `done_testing` after `tests => N`, which
  printed the plan again on every run (fixed in the TAP layer).
* **#5881** (32 programs, 26 left): perl's own Test2 stack runs (three generic fixes; `not-supported.md` ns-test2
  lists what differs).  Of the six that stay: pwc/00824 now runs into Test2's own call of `B::CV::FILE` (NS:ns-b);
  the five `qw( is plan )` programs have the `use` INSIDE a sub body, where the calls are read before the import
  shadows main's name and reach pcl's inherited TAP symbol, a raw undefined `pl-plan` (#6003, filed).
* **#5882** (2 programs, both left): is_deeply flattens its argument list.

The classes now: SILENT 7, LOUD 12, NOT-SUPPORTED 2, DROPPED 4, MODULE-MISSING 4, NOTICE 1, TIMEOUT 1 (31 programs).
**Sample A is from now on a TUNED corpus**, like Rosetta after its fix batches: its number is no longer a held-out
measurement.  Sample B stays unread.

### 7g. The second fix batch: s545c (2026-12-01/02, resumed and closed 2026-12-04) -- seven small causes of 7e

Batch s545c fixed seven causes of 7e, each from reproducers of its own (the sample ran only at the end, as the bar, under
the world of 7a and as a first run with a fresh `--outdir`): #5884 (a sub ending in `COND ? X : ()` in a list), #5888
(`$h{@_}`), #5886 (strftime `%V`; the first days of a year starting on a Thursday were wrong too), #5887 (`use builtin
qw/.../`), #5889 (`use diagnostics`: a no-op shim, the explanations listed), #5890 (a `local` in a C-style for's init)
and #5885 (an inconsistent sort comparator: perl's merge sort PORTED, the ruling's measurement allowing it).

**`PWC-A` BEFORE -> AFTER: `441 of 472` (main, s545b's AFTER) -> `PWC-A: 450 of 472 identical to perl (95.3 %)`**
(`baselines/pwc-history.tsv` row 3, code ea689626, v2-18400; buckets NEW 0, FIXED 9, MOVED 2).

* **Left the table (9)**: eight of the nine programs the seven causes held (all but pwc/02906), and pwc/00824 -- keyed NS:ns-b after s545b,
  its sub ends in `(COND ? [$x] : (), map ...)`: #5884's extra element sent Test2 down its failure path into
  `B::CV::FILE`; with #5884 fixed the test passes.  pwc/01911 is identical (its `use Test2::V0` inside a sub did not
  reach #6003).
* **Moved (2)**: pwc/02906 (#5890) now runs its loop and TIMES OUT: its `next unless is_happy` calls a `(_)`-prototyped
  sub bare, and PCL passes no argument where perl passes `$_` -- #260, open since s361, a prototype gap of main as well
  (re-keyed).  pwc/04881 (NS:ns-class-syntax) died at `true` before (#5887); its output now matches and only the exit
  status differs (`class` is still refused).

The classes now: SILENT 4, LOUD 7, NOT-SUPPORTED 1, DROPPED 3, MODULE-MISSING 4, NOTICE 1, TIMEOUT 2 (22 programs).
Sample A stays a TUNED corpus; sample B stays unread.

### 7h. The third fix batch: s546a (2026-12-04/05, resumed and closed 2026-12-05) -- the last four in-scope causes of the first sample

Batch s546a fixed the four causes of 7e / 7g that were still open tasks, each from reproducers of its own (the samples
ran only at the end, as the bar, each a first run with a fresh `--outdir`, after a confined warm-up of one-line
programs of our own): #6003 (a `use M qw(is plan)` inside a sub body: a sub definition's interleave position is its
body's closing brace, as perl installs it; and for a signature sub the old compiler writes -- the five programs' `sub
MAIN()` -- the nested `use` is hoisted ahead of the sub's form and the definition joins the interleave), #5757 (the
LEFT operand of `||` `//` `&&` `or` `and` is one scalar also where the value is read as a list), #260 (a declared
sub's `_` prototype slot passes `$_`) and #6000 (a prototyped anon sub in a loop in BEGIN reads its own `my`).  An
intermediate run on the code before #6003's old-compiler path (`452 of 472`, 3b30808f) showed the five programs still
failing, tidily; its history row was replaced by the final run's (one row per batch).

**`PWC-A` BEFORE -> AFTER: `450 of 472` (main, s545c's AFTER) -> `PWC-A: 457 of 472 identical to perl (96.8 %)`**
(`baselines/pwc-history.tsv` row 4, code 2ae55920, v2-18510; buckets NEW 0, FIXED 7, MOVED 0).

* **Left the table (7)**: the five #6003 programs (01966 03591 04020 05379 05836, one author's `sub MAIN() { use
  Test2::V0 qw( is plan ); ... }`), pwc/00260 (#5757: `(grep ...) // 0` passed the list) and pwc/02906 (#260: `next
  unless is_happy` -- a bare call of a `(_)` sub -- now gets `$_`, and the loop ends).
* **Stayed (15)**, none keyed on a task of this batch: SILENT 4, LOUD 2, NOT-SUPPORTED 1, DROPPED 3, MODULE-MISSING 4,
  TIMEOUT 1.

Sample A stays a TUNED corpus; sample B stays unread.

### 7i. The fresh draw of kind 1 (PWC-Z, s554d, 2026-12-24) -- ONE program: the draw cannot be read

The scripts the first sample refused for naming `$0`, both sides started under one script name (#6881;
`briefs-and-rules-for-claude-subagents/s554/s554d-prompt.md`).  `tools/rosetta-corpus --corpus pwcz`.

**The rule as applied**: 7a word for word (the pin, half A, the order, five per author, 500 or all, the admission, the
drift pass, the confinement), except: the kind is a text whose ONLY word of the static filter's list is `$0`
(`PCLRosetta::name_kind_refusal`); every execution on both sides starts the program as `prog.pl` from a directory of its
own, with no path (the runner's `--as prog.pl`: the admission, the drift pass, the run, the reducer); a candidate an
earlier sample's manifest names is refused as `seen`, asked after the kind test (0).  **The start was proved first** on a
program of our own: `$0`, `__FILE__`, FindBin's Script, `caller`, a `die` text and a `warn` text are the same bytes on both sides.

**The build** (2026-12-24 03:09, a bounded leg):

| count | programs |
|---|---:|
| half A, walked whole (it RAN OUT) | 9,668 |
| static: unrefused (the first sample's kind) | 4,778 |
| static: refused by another word, counted by the first such word (`ARGV` 3,114, `STDIN` 244, `time` 244, `times` 170, `$$` 169, `<>` 168, `open` 148, `rand` 129, ...) or unreadable (1) | 4,872 |
| author cap / seen | 0 / 0 |
| **of this kind** (10 authors) | **18** |
| refused: perl fails (a usage death with no arguments) 16, nondeterministic 1 | 17 |
| **admitted N** | **1** |

**Why so few.**  The counts the draw was planned from (301 refusals by `$0` in 7b, 786 in 8c) are of the FIRST word that
refused a text, not of its only one.  In half A 1,062 texts name `$0`: 881 of them also name input and nothing else
(17 authors: at most 53 programs under the cap, before any admission), 163 another word, 18 nothing else.

**THE ONE RUN** (2026-12-24 03:26, exclusive, confined, a fresh `--outdir`), exactly as printed:

```
PWC-Z: 1 of 1 identical to perl (100.0 %) -- a03b857b4 gen v2-21550
```

The compiler and the runtime are those of MAIN-READY-162 (`8499c9ba1`).  Warm-up: 61 modules, each twice, 60 loaded (B::Deparse not).

**The reading.**  The brief's thresholds (93 % / 86 %) were written for N near 200.  One program falls in the first row by
arithmetic and says nothing: **this draw does not answer whether the fixes carry to unread scripts of kind 1**.  The census is
empty (no differing program).  What it does show: starting both sides under one name works, and `$0` itself is right.
A draw that could answer needs a kind that holds more programs; that rule is the reviewing session's.

**Measured again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900): **PWC-A 460 of 472 (97.5 %)**, no mover; the one TIMEOUT is 01688 (#5891), alone too.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **PWC-A 458 of 472 (97.0 %)**; the two missing are TIMEOUTs, 02257 and 04122, identical when run alone (some 6,500 string evals each, at the 60 s limit): no rows.

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **PWC-A 460 of 472 (97.5 %)**, no mover.

### 7j. The fresh draw that can be read (PWC-A2, s556d, 2026-12-26) -- unread scripts of read authors

The first sample's own kind, from the same half, BEHIND its cap of five per author (#8458 part a;
`briefs-and-rules-for-claude-subagents/s556/s556d-prompt.md`).  `tools/rosetta-corpus --corpus pwcb`.

**The rule as applied**: 7a word for word (the pin, half A, the order, the static filter, the admission, the drift pass, the
confinement), except: a candidate any earlier manifest names (`pwc`, `pwcin`, `pwcz`, `pwcfed`) is refused as `seen`, by name,
before the cap and unread; a cap of TWO admitted per author, this draw's own; the first 300 admitted, or all.

**The build** (2026-12-26 22:56-22:59, a bounded leg, all executions confined):

| count | programs |
|---|---:|
| half A, walked whole (it RAN OUT) | 9,668 |
| seen (472 + 242 + 1 + 125) | 840 |
| over the author cap | 5,719 |
| static: refused by a word (`ARGV` 1,578, `$0` 307, `<>` 131, `time` 113, ...) or unreadable (1) | 2,609 |
| refused at admission: perl fails 320, no output 35, nondeterministic 14, path-dependent 3, timeout 3, huge output 1 | 376 |
| **admitted N** (67 authors, 103 challenges) | **124** |

**N is 124, not about 300.**  Only 71 authors have five programs in PWC-A, so the 3,987 programs behind that cap could give at
most 142 at two each; all 67 authors here are among the 71.  Half A holds no further draw of this kind by this rule.  The 3
timeouts are of the 8 s admission on a loaded box.  Drift 0 of 124; the first and the last program were rebuilt by hand from the
commit and agree with the manifest.  Warm-up: 73 modules, each twice, 71 loaded (Bit::Fast, B::Deparse not).

**THE ONE RUN** (2026-12-26 23:12-23:17, a bounded leg at load about 15, confined, a fresh `--outdir`), exactly as printed:

```
PWC-A2: 120 of 124 identical to perl (96.8 %) -- 31da9df24 gen v2-24800
```

The compiler and the runtime are those of MAIN-READY-192.  One of the four is a TIMEOUT; run alone afterwards (load about 18) it
times out again, so **with the programs that time out only under load the number is the same, 120 of 124**.

**The reading, by the row fixed before the run**: 96.8 %, at or above 93 % -- **the fixes CARRY to scripts they were not made
from: for plain scripts the work converges, and PWC-A's score (97.0 %) describes an unread script of these authors.**  The
thresholds were written for N near 300; at 124 one standard deviation near 95 % is 2.0 points (a 95 % interval of the number is
about 92 to 99 %).  What it does not say, as written before the run: anything about unread AUTHORS; those are in half B only.

**The census** (every differing program read, `baselines/pwcb-causes.tsv`; SILENT 3, TIMEOUT 1; the reducer: 2 CONVERGED, the
time-out not a candidate, 1 it cannot round-trip through PPI -- both read whole):

| cause | class | programs | key | origin |
|---|---|---:|---|---|
| an integer past 2**64 stays exact: a printed product; and a product of 1 .. 999999 that never ends (behind it the 10-million-element list exhausts the default heap, #5518) | SILENT 1, TIMEOUT 1 | 2 | NS:ns-integers-unbounded | listed |
| `@ARG` of `use English` inside a sub | SILENT | 1 | NS:ns-use-english | listed |
| the old package separator (`$main'x`) in a list-form `local` and as a `foreach` variable | SILENT | 1 | #1685 | open key (no batch in flight holds it) |

Origins beside PWC-FED's census (8j):

| origin | PWC-A2 | share | PWC-FED (8j) | share |
|---|---:|---:|---:|---:|
| known before the run: an open key | 1 | 25 % | 5 | 38 % |
| known before the run: listed | 3 | 75 % | 7 | 54 % |
| a key already fixed (a regression) | 0 | 0 | 0 | 0 |
| new | 0 | 0 | 1 | 8 % |
| harness | 0 | 0 | 0 | 0 |
| **differing** | **4** | | **13** | |

**What it says.**  No new cause in 124 programs and no fixed one back; three of the four are by design.

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **PWC-A2 120 of 124 (96.8 %)**, no mover.

## 8. The second kind: scripts that refer to input (s545d, 2026-12-02 .. 12-05)

The method review (`docs/method-review-s545.md`) found that bugs come by KIND of program, and the project's owner made
"a sample of a kind of real program" the main loop (DECIDED `## s545`).  The fresh sample's word filter refused every
candidate that mentions `@ARGV`, STDIN or `<>`, and reading input is what most real scripts do.  So the second kind is
those scripts, from the SAME half A, run the same way.

### 8a. The rule of the draw (fixed in `briefs-and-rules-for-claude-subagents/s545/s545d-prompt.md` before anything was read or run)

1. **Source and half**: the repository and pin of section 7 (`a0c5b733...`, the clone fetched by s544c), the same
   candidate rule and order key, HALF A only (first hex digit 0-7); half B is never read, run, counted by name or listed.
2. **The kind**: a candidate belongs when the static word filter (`PCLRosetta::static_refusal`'s list, unchanged)
   refuses it AND every word of the list its text matches is an INPUT word -- `ARGV` (the filter's bare word, so
   `@ARGV` and `$ARGV` too), `STDIN`, `<>` (so `<<>>` too), `readline`, `getc`; a bare `shift` is not in the list and
   does not count.  A candidate that also matches another word (a file, a process, the network, the clock, chance,
   `$0`) is refused as before and counted by that word; one the filter does not refuse belongs to the first kind.
   In code: `PCLRosetta::input_kind_refusal` over `static_words` (every word the filter matches, a look-ahead scan --
   empty exactly when `static_refusal` is undef); the descriptor `pwcin` beside `pwc` over the ONE recipe (its
   `static`, its own author cap, pwc's clone through `clone_dir_fn`: nothing fetched).
3. **How it is run**: no arguments, an empty STDIN (`/dev/null`), exactly as the first sample -- "does a script that is
   written to take input do what perl does when it gets none".  Feeding input is a later step.
4. **Admission**: the Rosetta admission unchanged (three perl runs, one a copy at another path from another cwd, all
   agreeing in STDOUT and exit status; a non-zero exit refused as `perl-fails`; the 64 MB output cap, `ulimit -f`).
5. **Breadth and size**: at most FIVE admitted per author (a fresh cap), the first 500 admitted of the half in the
   order, or all if the half runs out; the number reads `PWC-IN: n of N` with the build's N, fixed before the one run.
6. **Confinement**: every execution of a candidate or a sample program inside `PCLConfine`, one confined PCL process
   at a time; a perl process that may run away is capped by `ulimit -v` in its own shell, never by a cgroup limit.
   This batch's confined runs (the warm-up, the one run, the reductions) use a cache root of their OWN
   (`PCL_CONFINED_DIR`), so no other batch's sandbox -- every one of them pid 2 (#5880) -- can share it.
7. **The warm-up**: one-line programs of our own for every module the admitted programs name and every module under
   `lib/`, each twice, into the confined cache -- a record, never a lever.
8. **When**: after both fix batches of the first sample merged (s545b, s545c), on that code.

**The world (#6001, 7a)**: the build ran on 2026-12-04, before the runner's world held `T2_RAND_SEED`.  A word test of
the 242 admitted expectations found Test2's date-seeded note in 5 (one author's); exactly those were re-recorded under
the world at the run order (perl only, confined, each differing in the note line alone), their digests edited keyed
#6001 in `baselines/pwcin-corpus.tsv`'s header; the drift pass over all 242 then named none.

### 8b. The reducer in the corpus tool

`tools/rosetta-corpus --corpus NAME reduce [PROGRAM ...]` (`tools/lib/PCLReduce.pm`, ported from the method review's
prototype, section 7 there): for each DIFFERING program of the last run (its outdir read as `classify` reads it --
one `run_reading` for both), delta debugging over the PPI statements level by level, then inside statements (a list
element, an elsif / else clause, a compound statement's head); a candidate is kept when perl runs it clean on two hash
seeds (same exit status, no new stderr line, no error text or address on STDOUT) and PCL shows the run's class and,
for a class with a complaint, the same first complaint line (the path made neutral, the line kept: deleted statements
are blanked to their newlines).  Perl candidates under `ulimit -v` at four times the original's peak (256-600 MB); a
runaway (out of memory, past its timeout, an SBCL heap / stack exhaustion) is rejected and counted, a process killed
from outside counted apart; a budget of 200 PCL runs / 600 s a program; TIMEOUT / EXHAUSTED not reduced.  A confined
corpus runs every candidate confined, one program at a time.  Output beside the run's: `<outdir>/reduced/<name>/`
(reduced.pl, compact.pl, log.tsv, result.json) and SUMMARY.tsv -- never in the repository; resumable.  The runner's
`child_env` moved to `tools/lib/PCLEveryday.pm` so the reducer runs a program in the one world the run defines.

**Its proof** (the prototype's extracted Rosetta census tree, the same 103 programs, 2026-12-02): all 99 reductions
BYTE-IDENTICAL to the prototype's (so its 6 slips carry over), 97 converged / 2 at the budget / 4 resource programs
skipped, lines median 16 -> 6, PCL runs median 16 (the prototype 17), 150 runaway candidates in 16 programs, 0 kernel
kills.

### 8c. The build (2026-12-04 22:25-22:29, an exclusive leg, the admission confined)

| count | programs |
|---|---:|
| candidates at the pin (215 authors) | 19,315 |
| half A (half B: 9,647, never read or run) | 9,668 |
| walked -- the half RAN OUT; the last admitted at order position 9,565 | 9,668 |
| author cap (five; capped before the static read) | 3,135 |
| static: unrefused (the FIRST kind's) | 3,700 |
| static: refused by a non-input word (`$0` 786, `time` 181, `times` 136, `rand` 127, `open` 116, `$$` 115, `Time::` 76, `dump` 57, `File::` 49, backtick 42, ...) | 1,844 |
| **of this kind** | **989** |
| refused at admission: perl fails (exit not 0) | 655 |
| -- of them, by the first stderr line (a confined re-run, a word test): a module this box lacks (Modern::Perl 211, Algorithm::Combinatorics 14, utf8::all 13, List::MoreUtils 13, ...) | 372 |
| -- asks for input (arguments, input, expected, ...) | 159 |
| -- a usage line | 56 |
| -- other / no stderr | 63 / 5 |
| refused: no output 85, timeout 3, huge output 2, path-dependent 2, drift 0 | 92 |
| **admitted N** (84 authors, 142 challenges) | **242** |

The manifest `baselines/pwcin-corpus.tsv` (names and digests); `verify` rc 0; the first and the last program rebuilt
by hand from the commit, digests equal.

### 8d. THE NUMBER

**`PWC-IN: 230 of 242 identical to perl (95.0 %) -- 9a34c36b gen v2-18400`** -- THE ONE RUN, 2026-12-05 00:14-00:16,
an exclusive leg, confined, one program at a time, a fresh `--outdir` (a first run, #6002), on the batch's own warm
confined cache, code MAIN-READY-133 (`fe5aa8dc`) + the tooling; written down before any differing program was read;
`baselines/pwcin-history.tsv` row 1.  (Rosetta on the same tree: 626 of 650, buckets 0.)  **What the sample is**: the
input scripts that RUN under perl with no arguments and an empty STDIN on a box without their modules -- 655 of the
989 candidates of the kind fail under perl itself (372 for a missing module).

### 8e. The census (every differing program reduced and read; `baselines/pwcin-causes.tsv`)

The classes: SILENT 0, LOUD 8, DROPPED 3, MODULE-MISSING 1.  The reducer: 12 of 12 CONVERGED, lines median 31 -> 16
(457 -> 191; the five Test2 programs barely shrink -- their tests are the plan), PCL runs median 16, 20 runaway
candidates in 3 programs (perl memory 3, perl time 17), 0 killed, 0 kernel kills; **0 slips** (every reproducer of
our own shows the original's first complaint).  Reading cost: ~5 minutes and ~27k tokens for the 12 (~2.3k a
program; `scratch/s545d/census/log.tsv` in the batch's worktree) -- the Rosetta census agents read ~4 minutes and
~4.7k tokens a program unreduced; s544c kept no per-program log (86 programs in an 11-minute pass, 27 hand
reproducers).

| cause | class | programs | key | origin |
|---|---|---:|---|---|
| `use Test2::V0 qw( is plan )` inside a sub body: a raw undefined `pl-plan` | LOUD | 5 | #6003 | (a) the first sample's table (one author's habit) |
| smart match / given-when | DROPPED | 2 | NS:ns-given-when | (a) |
| Params::Util is XS-only on the box | MODULE-MISSING | 1 | NS:ns-xs | (a) the same key (Unicode::Normalize there) |
| `@ARG` inside a sub under `use English`, interpolated into a character class | LOUD | 1 | NS:ns-use-english | (a) (#502) |
| a bare `/re/` first inside an anon array (`[ /b/g ]`) is lexed by PPI as two divides: the statement dropped | DROPPED | 1 | #6040 | (e) new; ORDINARY; the lexer family |
| a file lexical, another sub's same-named lexical of another sigil, and an eval STRING: the whole file refused | LOUD | 1 | #6041 | (e) new; ORDINARY; the sigil-blind capture family (#3061) |
| a hash in a C-style `for`'s init `my` list: an untidy type-error | LOUD | 1 | NS:ns-cfor-init-my-hash | (e) new; RARE, listed |

**9 of the 12 fail by causes the first sample had already shown; 3 by new ones, each one program.**  None is about
input: with no arguments and an empty STDIN these scripts take their default path (a built-in example, their tests),
which is ordinary Perl of the first kind.

### 8f. The parse-agreement check, measured once (blind, before the run)

The prototype `~/pcl-agent-scratch/s545/method/wp4/v5/` (`--level2`), unchanged but for its exec point (the sandbox has
no systemd scope: `ulimit` + `timeout`) and its opcode table's path, over the 242 admitted programs, each in a sandbox
of its own (2026-12-04 22:29-22:31, 74 s); its verdicts were opened only after the census.  242 checked: FLAG 6,
FLAG-loudonly 2, clean 233, PCL failed 1 (the #6041 refusal).  **Of the 8 flagged: 1 failed for a parse cause, 1 for
another cause, 6 passed (false flags -- all six of the FLAG level; both loud-only flags failed).  Of the 1 program
that failed for a parse cause (#6040), 1 was flagged (loud-only).**  On this sample the silent level found nothing
the run did not, and flagged six passing programs.

### 8g. What the second kind says

A new kind brought few new causes: 3 of its 12 failures, each one program, against the first sample's 20 causes in 86
(before its two fix batches).  The kind as drawn is thin -- two thirds of its candidates fail under perl itself without
input or their modules -- so the next measurement of input scripts is the one that FEEDS input (a later step, not
taken here).  #6040 and #6041 are ordinary tasks; ns-cfor-init-my-hash is listed.

### 8h. After the fix batch s546a (2026-12-05)

**`PWC-IN` BEFORE -> AFTER: `230 of 242` (8d) -> `PWC-IN: 235 of 242 identical to perl (97.1 %)`** (`baselines/pwcin-history.tsv`
row 2, code 2ae55920, v2-18510; a first run with a fresh `--outdir`, confined, an exclusive leg; buckets NEW 0, FIXED 5,
MOVED 0).  The five #6003 programs of 8e left the table; the seven others stay (#6040 and #6041 are the next batch's,
s546b).  The kind was not re-read: the run is the first sample's fix measured on the second.

### 8i. The fix batch s546b (2026-12-05, two parts around s546a's merge) -- the kind's two new ordinary causes, #6040 and #6041

Batch s546b fixed the two NEW ordinary causes of 8e, each from a reproducer of its own (the sample ran only at the end,
as the bar: confined, one program at a time, a first run with a fresh `--outdir`, under the world of 7a), on the tree
rebased over s546a's merge (the rule of 7f / s546: a second batch on one sample takes its AFTER there, with BEFORE =
the first batch's recorded row).

**`PWC-IN` BEFORE -> AFTER: `235 of 242` (8h, s546a's row in `baselines/pwcin-history.tsv`) -> `PWC-IN: 236 of 242 identical to perl (97.5 %)`** (`baselines/
pwcin-history.tsv` row 3, code e426096b, v2-18600; buckets NEW 0, FIXED 1, MOVED 1).  **`PWC-A: 457 of 472 identical to
perl (96.8 %)`** on the same code -- held (a lexer change, an identity change and a verdict change reach every sample;
every bucket 0).

* **#6040** (pwcin/00679, MOVED, not left): after an opening `[` -- an anonymous array's first element, a subscript's index -- a
  `/` opens a match, as in perl; PPI lexed `[ /b/g ]` as two divides and the statement was dropped.  Fixed on PCL's
  PPI branch (group BO, `docs/ppi-upstream-bugs.md` 81): the `/` arm asks the predicate section 77 already used for
  `<` after `[`.  The token-signature A/B over the wide list, Rosetta and the shapes: 0 files changed (no other
  program we hold has the shape).  The program then runs to a PRE-EXISTING silent difference, #684: perl restores
  the match variables after each element of a map EXPR, PCL keeps them, so the interpolated postmatch `$'` goes empty
  after the first element and the empty pattern matches everywhere (the empty-pattern rule, #1916, is the second
  half).  The row stays, re-keyed `#684`, class SILENT.
* **#6041** (pwcin/03774, left): a file `my %tab` read by one sub, another sub's own `my ($tab)` and an eval STRING
  refused the whole file; the capture promoter counted declarations of the BARE name, so `%tab` looked declared
  twice and its fallback refused the container beside the eval.  The count, and the capture gates' waiver beside it,
  are per sigil + name now (ir-spec §2b.3).  A same-SIGIL shadow with a dynamic eval stays refused (loud; #2641).
  Its knock-on -- VarAnnotator read an element's own `$x` (of `$x{k}`) as a use of the scalar `$x`, so `my $x = $x{..}`
  lost its string freeze beside the now identity-named `%x` (+16.6 % on a hot loop of that shape) -- was taken in the
  same batch: VarAnnotator asks the binder's resolver (no cost left).

Left of the kind after both batches: six programs -- ns-given-when 2, ns-xs 1, ns-use-english 1, ns-cfor-init-my-hash 1,
all listed, and #684 1, the one silent program (an IN task, pre-existing).  The classes now: DROPPED 2, LOUD 2, MODULE-MISSING 1, SILENT 1.

**Measured again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900): **PWC-IN 237 of 242 (97.9 %)**, no mover: four listed rows of `ns-` ids and one XS module are left.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **PWC-IN 237 of 242 (97.9 %)**, no mover.

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **PWC-IN 237 of 242 (97.9 %)**, no mover.

### 8j. The fresh draw of kind 2 (PWC-FED, s554d, 2026-12-24) -- the kind's scripts, each GIVEN input

`pwcin` ran every script with no arguments and an empty STDIN, so most took their built-in example or died of a usage
line.  This draw feeds them (#6881; `briefs-and-rules-for-claude-subagents/s554/s554d-prompt.md`).
`tools/rosetta-corpus --corpus pwcfed`.

**The rule as applied**: 8a word for word (pin, half A, order, kind, five per author, 500 or all, admission, drift pass,
confinement), except: each program is tried with five fixed inputs in order (arguments AND a STDIN file, the same bytes on
both sides), and the FIRST under which perl admits it AND its output is not its no-input output is its input, recorded as the
manifest's fifth column.  The vectors (`PCLRosetta::@INPUT_VECTORS`) were fixed before anything was run.  Readings the brief
left open: the empty STDIN of V5 is an empty file; the author cap counts the programs `pwcin` holds too; a no-input run that
perl refuses or that is not deterministic counts as different; an admitted output equal to the no-input output under every
vector is refused as `input-unread`.  The programs `pwcin` holds too are admitted and counted APART: **the reading is on the
others.**

**The build** (2026-12-24 03:35-03:46, a bounded leg, all executions confined):

| count | programs |
|---|---:|
| half A, walked whole (it RAN OUT) | 9,668 |
| over the author cap (asked first) | 3,769 |
| static: not of the kind (unrefused 3,467, `$0` 745, `time` 153, `times` 125, `rand` 121, `open` 103, `$$` 101, ...) | 5,172 |
| **of this kind** | **727** |
| refused: perl fails 395, input unread 21, no output 9, timeout 2, huge output 1, nondeterministic 1 | 429 |
| **admitted N** (103 authors, 158 challenges) | **298** |
| by vector: V1 / V2 / V3 / V4 / V5 | 243 / 23 / 9 / 17 / 6 |
| also in `pwcin` / **not in it** | 173 / **125** |

Of the 395 perl failures 336 are a module this box lacks (Modern::Perl 211), 29 a script asking for other input, 30 the rest
(perl alone, the first stderr line of each under V1).  Drift 0 of 298; the first and the last program were rebuilt by hand
from the commit and agree with the manifest.  Warm-up: 73 modules, each twice, 71 loaded (Params::Util, B::Deparse not).

**THE ONE RUN** (2026-12-24 04:30-04:32, exclusive, confined, a fresh `--outdir`), exactly as printed:

```
PWC-FED: 285 of 298 identical to perl (95.6 %) -- 7938d7657 gen v2-21550
also-in-pwcin: 166 of 173
not-in-pwcin: 119 of 125
```

The compiler and the runtime are those of MAIN-READY-162 (`8499c9ba1`).

**The reading, by the row fixed before the draw**: 119 of 125 = 95.2 %, at or above 93 % -- **the fixes carry; a script that
takes input behaves as one that takes none.**

**The census** (every differing program read, `baselines/pwcfed-causes.tsv`; SILENT 5, DROPPED 4, LOUD 2, MODULE-MISSING 1,
EXHAUSTED 1; no timeout; the reducer: 12 of 13 CONVERGED, lines median 33 -> 9 (437 -> 174), PCL runs median 18, 21 runaway candidates in 4 programs, 0 killed; the heap program is not a candidate and was read whole):

| cause | class | programs | not in `pwcin` | key | origin |
|---|---|---:|---:|---|---|
| Data::Dumper prints a string of digits bare; perl's XS half quotes it | SILENT | 5 | 2 | #2955 | open key |
| smart match / given-when | DROPPED | 4 | 2 | NS:ns-given-when | listed |
| `(?&name)` | LOUD | 1 | 1 | NS:ns-regex-recursion | listed |
| Params::Util is XS-only on the box | MODULE-MISSING | 1 | 0 | NS:ns-xs | listed |
| a hash in a C-style `for`'s init `my` list | LOUD | 1 | 0 | NS:ns-cfor-init-my-hash | listed |
| `@a = (0 .. @a)`: the array is emptied before the bound is read (here an endless loop, then the heap) | EXHAUSTED | 1 | 1 | **#7320** | **new; ORDINARY; silent in itself** |

Origins beside the parents' first censuses (programs):

| origin | PWC-IN (8e, first run) | PWC-FED | of them not in `pwcin` | PWC-Z (7i) |
|---|---:|---:|---:|---:|
| known before the run: an open key | 5 | 5 | 2 | 0 |
| known before the run: listed | 4 | 7 | 3 | 0 |
| a key already fixed (a regression) | 0 | 0 | 0 | 0 |
| new | 3 | 1 | 1 | 0 |
| harness | 0 | 0 | 0 | 0 |
| **differing** | **12** | **13** | **6** | **0** |

**What it says.**  The one thing feeding did change is WHICH known cause is at the head: #2955 was one program of `pwcin` and
filed as rare; an input script gets its numbers as TEXT (arguments, STDIN, `split`), prints them with Data::Dumper, and
differs -- five programs, all silent, nothing else wrong in any of them.  It is counted ordinary now.  One new cause in 298
programs; no fixed cause came back.  With #2955 and #7320 fixed what is left of the draw is listed or a module the box lacks.
Both are fixed by s554v (290 of 298: 287 in its cold run, whose three TIMEOUTs match warm): 03731 entered, keyed on
#7370 (a digit string that WAS used as a number, which perl prints bare).

**Measured again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900; a bounded leg): **PWC-FED 290 of 298**.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **PWC-FED 290 of 298 (97.3 %)**, no mover.

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **PWC-FED 290 of 298 (97.3 %)**, no mover.

## 9. The third kind: a random sample of pure-Perl CPAN distributions' own tests (s547a, 2026-12-05 .. 12-06)

The method review's table (`docs/method-review-s545.md` 8A) names a RANDOM draw of CPAN distributions' own tests as
the third kind: the board is thirty hand-picked distributions the tree is tuned for, and a random draw is what other
implementations of a language measure by.  **This first step of the kind is the distributions that need NOTHING but
core perl**: it separates "does PCL run this code and its tests" from "can a dependency tree be installed" (no
installer, no `Makefile.PL` / `Build.PL` on either side).  Every quotation of the number says so.

### 9a. The rule of the draw (fixed in `briefs-and-rules-for-claude-subagents/s547/s547a-prompt.md` before anything was fetched)

1. **The frame**: `modules/02packages.details.txt.gz` of `https://cpan.metacpan.org`, fetched once (2026-12-05
   19:33 UTC); sha256 `a507d9df...c9c341c`, `Last-Updated: Sat, 05 Dec 2026 18:29:03 GMT` (both in
   `baselines/cpanr-corpus.tsv`'s header).  275,531 package lines, 42,654 distribution NAMES (a path without its author
   directories, version and suffix: `PCLRosetta::cpan_dist_name`), 1,817 of them under more than one path (the path
   with the most package lines wins, ties by the greater path: `cpanr_frame`).
2. **The order**: ascending sha256 of `cpanr-s547:<name>`; HALF A = first hex digit 0-7 (21,271 names); half B
   (21,383 names) is never fetched, read, run, counted by name or listed.
3. **Refused by name** before any fetch: a CPAN-board distribution (`board`), `perl` (`perl-core`) -- none met in the walk.
4. **The walk**: each candidate's tarball fetched (one request at a time, retried once; sha256 kept), unpacked into its
   own new empty directory (an absolute or `..` entry -- or a link whose target is one -- refuses the archive:
   `unpack`); the first 150 admitted, or all admitted among the first 1,500 walked; at most two per author directory.
5. **The kind** (static, the first reason that applies): `xs`, `no-lib`, `no-tests`, `pcl-ships-it`, `no-meta`,
   `non-core-dep` (`PCLRosetta::cpanr_kind`; `Module::CoreList` of the build's perl, v5.40.3).
6. **Admission per test file** (perl only, confined): THE ONE @INC rule of a distribution's test file
   (`PCLDistPrereq::dist_inc_dirs`, tools/run-dist-t.pl's perl oracle's: `-I t/lib -I lib`), from a fresh copy of
   the distribution's root, no arguments, STDIN /dev/null, the runner's world (`T2_RAND_SEED`, TZ=UTC, the four
   `*_TESTING` unset); three runs agree (two in place, one in a copy at another path), exit 0, 60 s, under the 64 MB
   cap, not a `1..0` skip-all.  A distribution is admitted with one file; its first 20 admitted files in name order.
7. **The number**: a distribution is IDENTICAL when every admitted file gives perl's STDOUT and exit status under PCL,
   byte for byte: `CPAN-R: n of N distributions identical to perl`, under it `files: f of F`; the census counts a
   cause by the distributions it breaks.
8. **Confinement**: every execution of a fetched file (admission, the drift pass, the one run, census re-runs,
   reductions) inside `PCLConfine`, one confined PCL process at a time (#5880), its own cache root
   (`PCL_CONFINED_DIR=~/.pcl-cache/confined-cpanr`); a fetched file's text never enters the repository.

**AMENDMENT 1** (the reviewing session, after the first walk, before any PCL run on the sample): the taint switch of
a test file's first line is passed on the command line, to perl and to PCL alike -- what `make test` passes (core
`TAP::Parser::SourceHandler::Perl->get_taint`; under taint the run's PERL5LIB follows as -I).  The first walk, by
clause 6 as written, lost 146 files to perl's own refusal (`"-T" is on the #! line, it must also be used on the
command line`): 22 of its 34 `perl-fails` distributions, files in 16 admitted ones.  The same 1,500 were walked
again in the same order from the kept tarballs (no fetch): +20 distributions (all `perl-fails` -> admitted), +73
files; 80 admitted files run tainted, in 35 distributions.  One rule, `PCLDistPrereq::dist_perl_switches`, shared
by the corpus runner (admission, run, reducer) and the board's perl oracle (`tools/run-dist-t.pl`: 1 of the board's
896 files carries the switch, Scalar-List-Utils `t/tainted.t`, keyed #1571).  PCL does not check taint (listed).

**THE DRIFT PASS** (the reviewing session's ruling at the run order, `briefs-and-rules-for-claude-subagents/s548/
s547a-run-order.md`; the re-walk had changed two admitted files' expectations only in a clock line): the recipe's
drift pass is part of this sample as of the two before it.  Just before the one run, perl runs every admitted file
once more, confined (`tools/rosetta-corpus run` itself, by the runner's `--verify-with-perl`); a file whose perl
output or exit status moved against its expectation is judged DRIFTED, never a difference -- it is not run and leaves
F; a distribution whose every file drifted leaves N; the headline reads over what is left and a `drifted:` line under
the files line counts what left (`<outdir>/DRIFTED.tsv`; the runner's `--drifted`; `classify` and `reduce` read it).
A file that passes the drift pass and then differs under PCL only in a clock line is a difference of its own class.

**The rule's reading where it was silent** (made by the first walk, accepted by the reviewing session): a link whose
target is absolute or holds `..` refuses the archive, as does an archive that cannot be unpacked whole (1: a hard
link to an entry the archive does not hold); the author cap is decided before the fetch (a candidate of an author
directory with two admitted is `author-cap` whatever its kind); a timeout of any of the three runs is `timeout`, a
copy that differs is `nondeterministic`; clause 6's tie of file reasons goes by the order the clause lists them.

**The tooling** (`tools/rosetta-corpus --corpus cpanr`): a fourth descriptor over the ONE recipe.  What it needed that
the three earlier corpora did not, generalised rather than copied:
* a program has a GROUP: the runner's `--layout dist` (`tools/everyday-smoke.pl`): a program is
  `cpanr/<Name>/t/<file>.t` with its expectation beside it, run from a fresh copy of its distribution
  (`PCLEveryday::dist_copy` / `dist_command`, used by the admission, the run and the reducer alike); the headline
  counts groups, classify prints the group line;
* the walk FETCHES: `build` is resumable (`work/journal.jsonl`, one record per decided candidate, `work/params.json`)
  and bounded (`--slice SECONDS`: exit 3 after the candidate in hand);
* the manifest's header pins the frame and carries one `# dist:` line per distribution (frame path, tarball sha256,
  a digest of the unpacked tree), so `verify` checks the trees as well as the expectations;
* ONE @INC rule (rule 11): `PCLDistPrereq::dist_inc_dirs`, now called by run-dist-t.pl, board-timing.pl and the
  corpus runner; the drift pass of a run (above).

### 9b. The build (2026-12-05; the re-walk 23:04-23:10, perl only, confined)

| count | |
|---|---:|
| names in the frame / in half A (half B 21,383: never fetched, read or run) | 42,654 / 21,271 |
| walked (the walk's bound: 1,500 candidates; 137 admitted, under the 150 cap, so the bound ended the walk) | 1,500 |
| refused by name (board, perl-core) | 0 |
| author-cap (decided before the fetch) | 101 |
| non-core-dep | 874 |
| xs | 122 |
| no-lib / no-tests / no-meta / pcl-ships-it / unpack | 116 / 78 / 54 / 1 / 1 |
| refused at admission: perl-fails 14, nondeterministic 2 (every file) | 16 |
| files refused: nondeterministic 218 (Latin2 alone 202), skip-all 138, perl-fails 54; past the file cap 31 | |
| **admitted N** (126 authors) | **137** |
| **admitted files F** | **433** |
| tarballs fetched (by the first walk) | 1,399 (123.4 MB) |

**The modules that refuse the most distributions** (clause 5's `non-core-dep`; 1,933 distinct modules; a later step
that installs dependencies would carry these first): Moo 102, Moose 96, Test::Exception 89, LWP::UserAgent 80, URI
63, JSON 62, DateTime 58, Try::Tiny 52, Module::Build 46, Test::Most 45, namespace::autoclean 44, namespace::clean 39,
List::MoreUtils 36, Mojolicious 34, Path::Tiny 33, Test::Deep 32, Test::Fatal 31, DBI 29, File::Slurp 29,
HTTP::Request::Common 27.

`verify` rc 0; two distributions rebuilt by hand (Apache-Yaalr, Simple-Accessor: tarball sha, tree digest and each
file's expectation the manifest's).

**The warm-up** (the brief's member 2, before the run; a record, not a lever): one-line programs of our own for the
162 modules the admitted files name (104 of them the distributions' own, loaded confined with the distribution's -I)
and the 33 under `lib/`, each twice, into the confined cache, for v2-18600: 169 loaded, 26 failed (B::Deparse, I18N::Langinfo, Time::Piece and five names that live in no lib/ or t/lib/ of a
distribution; 18 modules of the distributions' own) -- each failure is a distribution whose files will show it; the
stage-1 warm-up of v2-18400 read 159 + 12 loaded).  Nothing changed because of it.

### 9c. THE NUMBER

**`CPAN-R: 63 of 136 distributions identical to perl (46.3 %) -- dcfeb5a5 gen v2-18600`**, under it **`files: 252 of
430`** and **`drifted: 3 files of 3 distributions left F, 1 distribution (every file drifted) left N`** -- THE ONE RUN,
2026-12-06 21:22-22:00, an exclusive leg (load 1.22 / 1.66 / 2.18 at its start, the holder list this leg alone),
confined, one file at a time, a fresh `--outdir` (a first run, #6002), on the batch's warm confined cache, code
MAIN-READY-136 (`ade6c029`) + the tooling (`dcfeb5a5`); written down before any differing file was opened;
`baselines/cpanr-history.tsv` row 1.  The drift pass (perl, confined, 433 files, 21:22-21:23) judged three files
drifted (Sub-NamedParams `t/params.t`, Tie-Locked `t/test.t`, Test-Harness `t/multiplexer.t`: a line of perl's own
output moved), so N = 137 - 1 and F = 433 - 3.  (Rosetta on the same tree just before: 626 of 650, buckets 0.)

**What the sample is**: the test files of pure-Perl CPAN distributions that need nothing but core perl, drawn at
random from half A of the pinned index, each run as `make test` would run it.  A distribution is identical only
when EVERY admitted file is -- a stricter reading than the first two kinds' one program per row.  **What it holds
that the number hides**: 24 of the 73 differing distributions differ ONLY by output that is not PCL running the
module wrong -- 22 by PCL's Test::More writing `diag` lines to STDOUT where perl's writes them to STDERR (#6140, a
design for the board, the owner's decision) and 2 by the run's copy being read in another directory order than
perl's (#6150, this kind's own tooling).  The number is quoted as printed; with both away it would read 87 of 136.

### 9d. The classes and the reducer

The classes (`tools/rosetta-corpus --corpus cpanr classify`, over the 178 differing files): SILENT 22, LOUD 67,
DROPPED 14, MODULE-MISSING 11, NOTICE 30, TIMEOUT 9, EXHAUSTED 25; and the kind's own class -- **the TAP verdicts are
perl's, a comment line on STDOUT differs**: 33 files of 32 distributions (all of them `diag`, #6140).  The reducer
(one leg, confined, one per group of a distribution's files with one first complaint, silent first, 300 s a file):
63 representatives, 49 reduced before the leg was stopped to free the box (the 14 left were drops and missing
modules whose message names the statement): CONVERGED 39, BUDGET 3, PPI-ROUNDTRIP-FAILS 6 (List-Gen 3, Math-PRBS,
Win32-PerlExe-Env, Acme-MyPeek), BASELINE-MISMATCH 1 (CPAN-Porters `t/pod.t`: the reducer's own copy gave perl's
order -- what found #6150); lines median 30 -> 16 (3,439 -> 2,104), PCL runs median 12, 0 runaway candidates.
Every cause below but #6156 has a reproducer of the census's own (none of a distribution's text), probed perl vs PCL.

### 9e. The census: the causes, by distributions broken (`baselines/cpanr-causes.tsv`)

Origins: (a) in the first sample's table, (b) in the second's, (c) in the Rosetta census, (d) keyed on the CPAN board
(`baselines/cpan-board14-fails.tsv`), (e) in the task store before this run, (f) listed not supported, (g) new.  A
distribution with several causes counts under each.

| cause | class | dists | files | key | origin |
|---|---|---:|---:|---|---|
| PCL's Test::More writes `diag` to STDOUT (perl: STDERR); the TAP verdicts are perl's | COMMENT | 32 | 33 | #6140 | (e) by design (`%tap-out`, #3241); a DECISION now |
| one generated form too large for SBCL's compile heap: the 64,000-char cap refuses a data table or a package block; a large sub body (eval'd unrolled hash rounds) is not capped and aborts; a form at half the cap can exhaust the heap | LOUD / EXHAUSTED | 5 | 26 | #6154 | (f) ns-form-above-64k (its revisit condition MET), (g) two new faces; ORDINARY |
| the run's copy is read in another directory order than the perl side's (ext4 vs tmpfs): POD file lists | SILENT (harness) | 5 | 5 | HARNESS #6150 | (g) new; tooling |
| `isa_ok($obj, $class, NAME)` names the test with the bare NAME (perl: `'NAME' isa 'CLASS'`) | SILENT | 4 | 10 | #6141 | (g) new; ORDINARY; the Test::More shim |
| Unicode::Normalize, Time::Piece (core, XS) | MODULE-MISSING | 3 | 11 | NS:ns-xs | (f), (a) (b) (c) (d) |
| a test name holding `#` or a newline is printed raw (perl escapes `\#`, continues a newline with `# `) | SILENT | 3 | 6 | #6143 | (g) new; ORDINARY; the Test::More shim |
| a block-form or prototype imported at run time (a string-eval `use` in BEGIN, a glob-tag re-export, autouse) is unknown to the static parse | LOUD / DROPPED | 3 | 5 | #2610 | (e) (#2610, the detector's family) |
| Filter::Simple / Filter::Util::Call | LOUD | 3 | 3 | NS:ns-source-filters | (f), (d) |
| PCL's version.pm has no `declare` and does not export `qv` | LOUD | 2 | 10 | #6145 | (g) new; ORDINARY |
| a bareword in a `use` import list is called as a sub | LOUD | 2 | 4 | #6148 | (g) new; ORDINARY |
| `new $class(...)`, `OPEN $FH ...` | LOUD | 2 | 3 | NS:ns-indirect-object-scalar | (f) |
| `%Config` is a subset (no `obj_ext`; `tied(%Config)` undef) | LOUD | 2 | 2 | #1924 | (e) |
| a stash walk (`keys %main::`, `*{"main::$_"}{CODE}`) | SILENT / LOUD | 2 | 2 | NS:ns-live-stash-hashes | (f) |
| a compound assignment as a C-for condition (`$x >>= 1`) stores nothing on a raw slot: an endless load | TIMEOUT | 1 | 8 | #6149 | (g) new; ORDINARY |
| `%^H` lexical hints | SILENT | 1 | 6 | NS:ns-compile-hints | (f) |
| a computed `use constant \%h` defines nothing (dropped silently) | SILENT | 1 | 5 | #6147 | (g) new; ORDINARY |
| measured as #2500: a `qr//` interpolated into an `/x` pattern takes the outer /x, TAP::Parser parses no `not ok` line | SILENT | 1 | 4 | #6158 | (e) #2500, FIXED by s548b after the run; confirm at the next run |
| a module's first build runs its import twice | LOUD | 1 | 4 | NS:ns-first-run | (f) |
| a regex code block as a condition, `(?(?{...})yes|no)` (after a heap abort at the default 1 GB) | EXHAUSTED | 1 | 4 | NS:ns-regex-code-blocks | (f) |
| subs named `\`, `+`; hyper-operator spellings (List::Gen) | LOUD | 1 | 3 | NS:ns-operator-named-subs | (g) new; RARE, listed |
| `$SIG{CHLD} = 'IGNORE'` does not reap | SILENT | 1 | 3 | NS:ns-sig | (f) |
| `caller` is empty at a used module's top level (a modulino's `unless caller` runs) | SILENT | 1 | 2 | #2266 | (e) |
| a typeglob value called as code | SILENT | 1 | 2 | NS:ns-glob-value-ops | (g) new; RARE, listed |
| a bareword package name before `->{` is called as a sub | LOUD | 1 | 1 | #1436 | (e) |
| `isa_ok` on an unblessed reference (the reftype rule) | SILENT | 1 | 1 | #206 | (e), (d) |
| Test::More's `new_ok` is missing | LOUD | 1 | 1 | #6142 | (g) new; ORDINARY |
| a forked child of a `done_testing` test runs the TAP ending and exits 254 | LOUD | 1 | 1 | #6144 | (g) new; ORDINARY |
| Socket lacks `IP_TOS` / `IP_TTL` / `getnameinfo`: core Net::Ping does not load | LOUD | 1 | 1 | #6146 | (g) new; ORDINARY |
| `package NAME;` inside a block or sub + an interpolated `$$r{k}` / `@$r[..]`: an internal binder error | LOUD | 1 | 1 | #6151 | (g) new; ORDINARY |
| `last if ($k) = f();` is compiled as a scalar assignment | SILENT | 1 | 1 | #6152 | (g) new; ORDINARY |
| ~100 nested autovivifying stores through one `my` scalar exhaust the heap at compile time (quadratic) | EXHAUSTED | 1 | 1 | #6153 | (g) new; ORDINARY |
| a never-assigned `my` passed to a `my ($class, %args) = @_` constructor vanishes: the key/value pairs shift | SILENT | 1 | 1 | #6155 | (g) new; ORDINARY |
| not reduced: a template document compile runs past 60 s | TIMEOUT | 1 | 1 | #6156 | (g) new; UNREDUCED |
| B's SV flags | LOUD | 1 | 1 | NS:ns-b | (f), (a) (d) |
| a string eval's `\N{}` does not inherit `:loose` | LOUD | 1 | 1 | NS:ns-charnames-runtime | (f), a new paragraph |
| a guard object's DESTROY at scope exit | SILENT | 1 | 1 | NS:ns-destroy-gc | (f), (d) |
| big5 | LOUD | 1 | 1 | NS:ns-encode-codecs | (f) |
| no 64-bit wrap | SILENT | 1 | 1 | NS:ns-integers-unbounded | (f), (c) |
| `scalar(%h)` of an empty tied hash without SCALAR | SILENT | 1 | 1 | NS:ns-tied-hash-scalar | (g) new; RARE, listed |
| `utf8::is_utf8` answers 1 | LOUD | 1 | 1 | NS:ns-unicode-semantics | (f), (d) |



**Known against new, by distributions**: of the 73 differing distributions, 45 differ only by causes known before
the run (a task in the store, a listed entry, or the Test::More design of #6140) and 28 by at least one new cause (18
by new causes alone).  24 differ ONLY by the two harness causes (#6140 22, #6150 2).  **New**: sixteen tasks --
fifteen ordinary (#6141-#6149, #6151-#6153, #6155, #6157; #6154's two new faces) and one not reduced (#6156); #6150 is
tooling; three listed entries (`ns-glob-value-ops`, `ns-tied-hash-scalar`, `ns-operator-named-subs`) and a paragraph
of `ns-charnames-runtime`.  **Known**: six tasks (#206, #1436, #1924, #2266, #2500 -- its four rows now keyed #6158, below --, #2610; #2266 got its
`frequency: ordinary` from this face) and thirteen listed families; `ns-form-above-64k`'s own revisit condition is
met (three distributions) and its rows moved to #6154.  **The silent ones** (the SILENT class's causes; the brief's
"silent first"): #6141, #6143, #6147, #6152, #6155, #6157 (new, ordinary); #206, #2266, #2500 (known; #6158); #6150 (harness); the
listed rare ones.  **Every reproducer is the census's own** (`scratch/s547a/census/repro/` in the s547a worktree, none
of a distribution's text), probed perl vs PCL; the distributions' own files ran only confined (the run, the reducer,
three probe legs).  **Behind a first difference** (a row is keyed on its first differing line; the census read the not-ok rows behind the test-name causes): #2500 (fixed by s548b after the run) in Test-Harness `t/bailout.t` and `t/parse.t` (the file stops at row 37 of 294), **#6157 (new, ordinary: is_deeply fails a blessed hash against an equal plain hash)** in `t/grammar.t`, a process iterator that skips a line in `t/iterators.t` (rows 8-10, not reduced), and #6155 in Text-MediaWiki-Parser `t/02-roundtrip.t` -- each named in its row's note.


### 9f. What the third kind says

**Against the first two kinds.**  The first sample (PWC-A, 472 programs) read 386 on its one run: 86 programs differed by
20 causes, most of them the language's core.  The second kind (PWC-IN, 242) read 230: 12 differed, 9 by causes the
first had shown and 3 by new ones, one program each.  The third kind reads 63 of 136 distributions and 252 of 430 test
files (58.6 % of the files, against 81.8 % and 95.0 % of the programs before it) -- and it is the first kind whose
failures are mostly NOT the language's core:

* **PCL's own Test::More is the largest single surface** (six causes, 37 distributions): `diag` on STDOUT (#6140, 32
  distributions, 22 of them by nothing else), the `isa_ok` NAME (#6141), test names holding `#` or a newline (#6143),
  `new_ok` (#6142), a forked child running the TAP ending (#6144), `is_deeply` on a blessed hash (#6157, behind a first difference).  The first two kinds printed no TAP.
* **The library surface a module needs at load** (five causes, 8 distributions): version.pm's `declare` / `qv`
  (#6145), a bareword in a `use` import list (#6148), Socket's constants (#6146), a computed `use constant` (#6147),
  `%Config` (#1924).
* **Size** (two causes, 4 distributions): the 64k form cap meets real modules (#6154, the listed entry's revisit
  condition) and a run of nested stores compiles quadratically (#6153).
* **The compiler proper** (five new causes, one distribution each): #6149 (an endless load), #6151 (an internal error at
  compile time), #6152 (silent), #6155 (silent: a never-assigned lexical vanishes from a hash unpack), #6147 (silent, a
  drop the census found, not the drop census).
* **Known and listed families** carry the rest (the XS modules, source filters, stash walks, indirect objects, the
  first-run double import, lexical hints, signals, B, codecs, DESTROY).

The kind is the most expensive to read so far (a distribution is up to twenty files and its module), and the most
productive: fifteen new ordinary tasks from one run, against three from the second kind.  It also found two
measurement artefacts that the program kinds could not show -- the Test::More diag stream and the run's directory
order -- both now tasks, and neither changed after the run.


### 9g. After the run: a fix batch merged before this table did (2026-12-06 23:5x)

s548b merged as `689bfe1d` (generation v2-18800) while the census was being written, and the s547a branch was rebased
onto it.  **THE NUMBER STANDS as measured on MAIN-READY-136** (the reviewing session: the sample is not re-run on the
new main, not for a check).  Two consequences, both by edit:

* s548b fixed and CLOSED #2500, the cause of four Test-Harness rows (`t/aggregator.t`, `t/callbacks.t`, `t/errors.t`,
  `t/file.t`).  CLOSE-WITH-ROWS needs them re-caused, and a run may not confirm them, so they are keyed on **#6158**
  ("confirm at the next CPAN-R run"), their note keeping the measured cause.  The census's own `qr//`-in-`/x`
  reproducers differed on -136 and are identical to perl on `689bfe1d`.
* every other task's reproducer (`scratch/s547a/census/repro/` in the s547a worktree) was run ONCE more, perl against
  the rebased tree (`legs/recheck.sh`, END rc=0 23:52:39): **each still differs** -- #6140-#6149, #6151-#6155,
  #6157 and #2266.

### 9h. s548c: PCL's own Test::More, the first fix batch measured on the sample (2026-12-08)

s548c (members #6141 #6143 #6157 #6142 #6144, and #6140 as the owner's amendment) took ONE tuned run at its end, an
exclusive leg, confined, one file at a time, a fresh `--outdir`, on a warm confined cache of its own, code 8ee923c7
(on 4b29da03 = MAIN-READY-138 + records) + records: **`CPAN-R: 91 of 136 distributions identical to perl (66.9 %) --
4d501f10 gen v2-18900`**, **`files: 304 of 431`**, `drifted: 2 files of 2 distributions left F, 1 distribution
(every file drifted) left N`; buckets NEW 1, FIXED 52, MOVED 4, UNEXPLAINED 0, STALE 0 (log
`~/pcl-agent-scratch/s548/s548c/cpanr-run.log`).  Against 9c: 63 -> 91 distributions, 252 of 430 -> 304 of 431 files
(F grew by one: perl's drift pass moved on one file fewer, Test-Harness `t/multiplexer.t`).

* **52 rows left by edit**: #6140 33, #6141 8, #6143 4, #6158 4 (s548b's #2500 fix, confirmed: #6158 closed with
  them), #206 1, #6142 1, #6144 1.  **The 28 distributions now identical**, by the keys their rows had: #6140 alone
  22 (the diagnostics on perl's STDERR -- the census's "22 of them by nothing else", exactly), #6140 with #6141 1,
  #6140 with #6144 1, #206 1, #6141 1, #6142 1, #6143 1.  The 9c estimate "87 of 136 with #6140 and #6150 away" is
  passed without #6150.
* **4 MOVED, re-keyed to the next cause behind the fix** (each with a reproducer of the batch's own): String-Prettify
  `t/02_filename.t` -> #684 (a match at a module's file scope leaks its `$1` into a later sub whose own `s///`
  fails; silent), Text-MediaWiki-Parser `t/02-roundtrip.t` -> #6155 (already named behind it), Test-Harness
  `t/iterators.t` -> **#6262** (`open FH, MODE, @empty` is a three-argument open with no path, so IPC::Open3's merged
  STDERR fails in the child), Test-Harness `t/parse.t` -> **#6263** (`undef->()` dies `Undefined subroutine &PKG::
  called`; the test matches perl's `Can't use`; ns-error-text's own carve-out).
* **1 NEW, no row**: Test-Harness `t/multiplexer.t` -- every row `ok`, the NAMES of rows 57-77 carry the line that
  arrived next from three forked sources (IO::Select); s547a's drift pass judged the same file drifted (perl's own
  order moved), here perl's did not and PCL's did; three one-file re-runs of the tree are identical to perl.  A
  timing property of the file, not a regression: **#6264** (tooling).

What the kind now says: the Test::More surface of 9f is gone from the table except the text of a failing
assertion's got / expected lines (listed, `ns-tap-layer-rare`: STDERR outside a TODO, and no file of the sample
has a TODO block); what remains is the library surface, size, the compiler causes (s548d's batch) and the listed
families.

### 9i. s548d: five compiler causes of the census, the second fix batch measured on the sample (2026-12-12)

s548d (members #6155 #6152 #6149 #6147 #6151: a never-assigned `my` in an argument list, a modifier's one-variable
list assignment, a compound assignment as a C-for condition, a computed `use constant`, a string's short deref in a
block that switches package) took ONE tuned run at its end, an exclusive leg, confined, one file at a time, a fresh
`--outdir`, on a warm confined cache of its own, code `7e2b16fa` (on `33a4aa82` = MAIN-READY-139 + records) + records:
**`CPAN-R: 94 of 136 distributions identical to perl (69.1 %) -- 67a76378 gen v2-19100`**, **`files: 317 of 430`**,
`drifted: 3 files of 3 distributions left F, 1 distribution (every file drifted) left N`; buckets NEW 0, FIXED 13,
MOVED 4, UNEXPLAINED 0, STALE 0 (log `~/pcl-agent-scratch/s548/s548d/cpanr-run-s550.log`).  Against 9h: 91 -> 94
distributions, 304 of 431 -> 317 of 430 files (F fell by one: perl's own drift pass moved on Test-Harness
`t/multiplexer.t` this time, the timing property of #6264).

* **13 rows left by edit**: #6147 5 (ZMQ-Constants, all five files: a computed `use constant \%c`), #6149 5
  (Data-Float `class` `copysign` `id_cmp` `nextafter` `parts`: the load-time range probe's C-for condition
  `$x >>= 1` ends now), #6155 2 (Text-MediaWiki-Parser, both files), #6152 1 (Win32-PerlExe-Env).  **The 3
  distributions now identical**: ZMQ-Constants, Text-MediaWiki-Parser, Win32-PerlExe-Env.
* **4 MOVED, re-keyed by probe to the next cause behind the fix** (reproducers of the batch's own, perl / base /
  tree): Data-Float `t/const.t` -> NS:ns-integers-unbounded (row 10: the test's own `$a += $a`, 1023 doublings,
  stays an exact integer; behind it row 16, `significand_bits+1` of a glob-installed `sub ()` read as a call with
  argument `+1`), `t/hex.t` -> **#2013** (hex_float's first forward `goto GOT_MAG` stands before `my @limbs`, an
  aggregate outside the decl-hoist subset, so it lowers as a bare `(go)` beside the catch / throw of the two later
  gotos and SBCL dies at the call with a backtrace -- the two lowerings #2013 names; the base does the same),
  `t/pow2.t` -> **#4793** (`max_finite_exp+1` of the module's glob-installed `sub ()` constants, installed while the
  test's BEGIN-time `use_ok` loads it, reads as a call that swallows `+1`, so `pow2` does not croak; the detector is
  silent); List-Gen `t/listgen_lazy_haskell.t` -> **#2610** (it compiles now; its block forms re-exported by
  `use List::Gen::Haskell '*'` are dropped, as `t/listgen_lazy.t`'s).  Data-Float stays different on these three
  files.

The table after the edit: 113 rows of 42 distributions, none keyed on s548d's five tasks.  By distributions broken,
the keys that hold more than one: #6154 5, HARNESS #6150 5, #2610 3, NS:ns-source-filters 3, NS:ns-xs 3, and two each
for #1924, #6145, #6148, NS:ns-indirect-object-scalar, NS:ns-integers-unbounded, NS:ns-live-stash-hashes.

### 9j. s550a: the rest of the census's in-scope head, and the harness on one filesystem (2026-12-12)

s550a (members #6145 #6148 #6150 #6310 #6311: version's `qv` / `declare`, a no-strict bareword in a `use` list, the
harness's copies on one filesystem, `$SIG{CHLD} = 'IGNORE'` reaps, a walk down the stash tree) took ONE tuned run at
its end, an exclusive leg, confined, one file at a time, a fresh `--outdir`, on a warm confined cache of its own,
code `a0d78cdd` (on `61cc4dae` = MAIN-READY-140 + records): **`CPAN-R: 99 of 135 distributions identical to perl
(73.3 %) -- ed17c9ea+dirty gen v2-19200`**, **`files: 331 of 426`**, `drifted: 7 files of 7 distributions left F, 2
distributions (every file drifted) left N`; buckets NEW 1, FIXED 14, MOVED 2, UNEXPLAINED 0, STALE 0 (log
`~/pcl-agent-scratch/s550/s550a/cpanr-run.log`).  Against 9i: 94 of 136 -> 99 of 135 distributions, 317 of 430 ->
331 of 426 files.  (`+dirty`: record files only; the code is the commit's.)

**PCL's moves**: 14 rows left by edit -- #6145 10 (Math-PRBS 8 files: `version->declare`; Path-Trim 2: `qv`), #6148 3
(Class-Constant: `use Class::Constant ZERO, ONE, ...`), #6311 1 (Module-Locate `t/04isloaded.t`: the walk
`$t = $t->{"Test::"}` down `%main::`).  **The 4 distributions now identical by PCL's change**: Class-Constant, Math-PRBS,
Module-Locate, Path-Trim.  2 MOVED, re-keyed by probe (reproducers of the batch's own, perl / base / tree):
Alvis-Pipeline `t/0-creation.t` line 7 -> 9 (#6310 reaps now; next: `$!` is empty after a refused
`IO::Socket::INET->new`, **#6332**), Class-Role `t/Class-Role.t` line 2 -> 5 (#6148 passes the package name now; next:
`$self->PARENTCLASS::foz`, a qualified method name whose package has only an AUTOLOAD, **#6331** -- core NEXT.pm
depends on the same fallback).  Re-keyed without a move: Alvis-Pipeline `t/1-read.t` and `t/2-unicode.t` from ns-sig to
**HARNESS #6333** (their first difference was always the line printing the forked child's pid: inside the sandbox's pid
namespace perl's is 3 on every run, PCL's launcher and SBCL's threads take pids first), List-Gen `t/04-load.t` from
ns-live-stash-hashes to **#1689** (`use List::Gen 0` never calls `List::Gen->VERSION(0)`).

**The harness's moves (#6150)**: perl's side of a run (the drift pass) and the admission's third run now copy a
distribution under the run's `--outdir`, on the filesystem of PCL's copies; before, perl read its copies on `/tmp` (a
tmpfs) and the expectations of five Test::Pod files hold that order.  So perl's own drift pass moves on all five now
(Astro-Sunrise `t/13testpod.t`, CPAN-Porters `t/pod.t`, DataWarehouse `t/pod.t`, List-Gen `t/pod.t`, Template-Direct
`t/pod.t`): they are judged drifted, not run, and their 5 HARNESS #6150 rows leave; CPAN-Porters is identical (its other
file is), DataWarehouse (one file) leaves N.  The next build of a corpus refuses such a file: the admission's third run is on the
run's filesystem now and its first two on the temporary one, so a file printing in readdir order disagrees with
itself.  Test-Harness `t/multiplexer.t` was not judged drifted this
time, ran, and differed (NEW 1, no row: #6264, the order of three forked sources; identical to perl in 2 of 4 one-file
re-runs of the tree and 4 of 4 of the base, timing on both sides).  Sub-NamedParams `t/params.t` and Tie-Locked
`t/test.t` drift as in every run.

The table after the edit: 94 rows of 36 distributions, none keyed on s550a's five tasks.  By distributions broken,
the keys that hold more than one: #6154 5, #2610 3, NS:ns-source-filters 3, NS:ns-xs 3, and two each for #1924,
NS:ns-indirect-object-scalar, NS:ns-integers-unbounded.

### 9k. s550c: the files that do not transpile, measured by one-file runs (2026-12-12)

s550c (#6372's first batch: #6154's three faces and #6153, `docs/session-log.md` s550c) did NOT take a tuned run: its
bar was the 27 rows keyed on #6154 and #6153, each run ONE FILE through the corpus tool, confined, tree vs base, on the
tree rebased onto `67f6f93b` (s550b merged; log `~/pcl-agent-scratch/s550/s550c/cpanr-onefile-rebased.log`): **23 of
the 27 identical to perl** on the tree, the base 0 of 27 (every row as keyed); buckets NEW 0, FIXED 0, MOVED 0,
UNEXPLAINED 0, STALE 0 after the edit.

* **23 rows left by edit**: Digest-SHA-PurePerl 17 (one large sub body compiled at the cheap policy: the cold run
  24.2 s / 534 MB, warm 3.1 s, perl 0.01 s -- the cost flag), Parse-IASLog 2 (a large constant table is
  data), Geography-States 1 (#6153: an init sub of ~120 nested stores through one `my`), Text-Template-Compact `t/00`
  and `t/02` (the operator-table block split on a second attempt), Time-Normalize `t/ymd.t` (60 eval blocks after a
  file-level `my` promote it).  **The 3 distributions now identical**: Geography-States, Parse-IASLog, Time-Normalize.
* **4 re-keyed to the cause behind the fix** (reproducers of the batch's own, perl / base / tree): Digest-SHA-PurePerl
  `t/base64.t` -> **#6403** (line 1, LOUD), `t/methods.t` -> **#6402** (line 7, SILENT), Net-Domain-TLD `t/01_ini.t` ->
  **#6400** (line 2, LOUD: PPI lexes a spaced `%` cast as an operator), Text-Template-Compact `t/01_fromtext.t` ->
  **UNREDUCED #6401** (line 21, SILENT).

Expected at the next tuned run, from the edit (not measured whole): **103 of 135 distributions, about 355 of 426
files** (9j's 331 + s550b's String-Prettify `t/02_filename.t` + these 23).  The table after the edit: 70 rows of 32
distributions, none keyed on #6154 or #6153.  By distributions broken, the keys that hold more than one: #2610 3,
NS:ns-source-filters 3, NS:ns-xs 3, and two each for #1924, NS:ns-indirect-object-scalar, NS:ns-integers-unbounded.

After the rebase onto `04e9e8e6` (s550e merged: #6402 and #6403 fixed), the two Digest-SHA-PurePerl rows re-keyed
above were run again one-file, confined, on the tree `3f60bc79` (log `~/pcl-agent-scratch/s550/s550c/guard-6480-cpanr.log`):
**both identical to perl**, and they leave the table -- Digest-SHA-PurePerl has no row left.  With s550e's own two
(Class-Role `t/Class-Role.t`, Alvis-Pipeline `t/0-creation.t`; Class-Role had no other row), the expectation at the next
tuned run becomes **105 of 135 distributions, about 360 of 426 files** (not measured whole; 135 - 30 distributions with a row, 426 - 66 rows); the
table 66 rows of 30 distributions.

**Measured whole again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900; a bounded leg): **CPAN-R 110 of 135 (81.5 %), files 368 of 426**.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **CPAN-R 109 of 135 (80.7 %), files 367 of 426** (110 / 368).  Four files timed out in the run and are identical alone (List-Gen 00-load 01-load 02-load, Test-Harness perl5lib); Object-ArrayType-New basic.t was the regression #7740 of MAIN-READY-178, right again since -181.

**Measured again** (the round s556z, 2027-01-01, `33a26b53f` = the code of MAIN-READY-197, v2-25400; a bounded leg on a box at load 9 to 28): **CPAN-R 108 of 135 (80.0 %), files 363 of 424** (109 / 367); with the files that timed out run again, 110.  In: Template-Direct, the regression #8691 of MAIN-READY-182.  Out: Latin2's four rows (its `(?(?{...})yes|no)` condition compiles now).

### 9l. The fresh draw (CPAN-R2, s553d, 2026-12-22)

The one measurement that tells "the fixes carry over" from "each draw brings its own causes" is the first run, by the
same rule, of units nobody has read (`docs/where-we-are-s553.md` (e)).  `tools/rosetta-corpus --corpus cpanrb`.

**The rule as applied** (`briefs-and-rules-for-claude-subagents/s553/s553d-prompt.md`): 9a word for word, with
Amendment 1, the drift pass and the accepted readings, except:

* the frame is READ from kind 3's directory (sha256 `a507d9df...c9c341c` checked against `baselines/cpanr-corpus.tsv`),
  never fetched; the order is the same; **the part walked is B1 = first hex digit 8-b** (10,696 names).  **B2 = c-f
  (10,687 names) stays RESERVED** for the next fresh draw;
* a third refusal by name, **`seen-as-dep`**: a distribution `baselines/cpand-corpus.tsv` lists as a dependency (174, 51
  of them in B1) has run under PCL and is not an unread unit.

The descriptor `cpanrb` is `cpanr`'s with its names, digits, borrowed frame and that refusal; what the recipe gained is two
functions (`borrowed_frame`, shared with the CPAN-D walk, and `deps_seen`).

**The build** (2026-12-22 19:53-20:12, perl only, confined), beside half A's (9b):

| count | B1 | half A |
|---|---:|---:|
| walked (the walk's bound ended both) | 1,500 | 1,500 |
| refused by name: board, perl-core / seen-as-dep | 0 / 5 | 0 / - |
| author-cap | 105 | 101 |
| non-core-dep | 876 | 874 |
| xs | 122 | 122 |
| no-lib / no-tests / no-meta / pcl-ships-it / unpack / fetch | 131 / 58 / 49 / 1 / 2 / 0 | 116 / 78 / 54 / 1 / 1 / 0 |
| refused at admission: perl-fails / nondeterministic / skip-all | 15 / 3 / 1 | 14 / 2 / 0 |
| files refused: nondeterministic / perl-fails / skip-all; past the file cap | 322 / 64 / 93; 32 | 218 / 54 / 138; 31 |
| **admitted N** (authors) | **132** (120) | **137** (126) |
| **admitted files F** | **383** | **433** |
| tarballs fetched | 1,390 (154.4 MB) | 1,399 (123.4 MB) |

**The twenty modules that refuse the most distributions** (`non-core-dep`): Moose 96, Moo 90, Test::Exception 76,
LWP::UserAgent 62, JSON 60, URI 53, Module::Build 48, Try::Tiny 45, namespace::autoclean 43, DBI 42, DateTime 37,
Path::Tiny 36, namespace::clean 35, Test::Deep 33, Mojolicious 31, File::Slurp 29, Test::Fatal 29, Test::Pod 29,
List::MoreUtils 28, URI::Escape 26.

`verify` rc 0; two distributions rebuilt by hand (Text-Levenshtein, Algorithm-RabinKarp: tarball sha, tree digest and all
11 expectations the manifest's).  The warm-up: 167 modules, each twice, 143 loaded, 24 failed (a record, nothing changed).
ROSETTA on the same tree just before the run: 627 of 650, buckets 0.

**THE ONE RUN** (2026-12-22 21:34-22:14, a bounded leg on a shared box, load 4.3-8.5, `~/pcl-agent-scratch/s553/cpanrb/run1`),
exactly as printed:

```
CPAN-R2: 89 of 127 distributions identical to perl (70.1 %) -- 6fd36bf6 gen v2-20900
files: 284 of 364
drifted: 19 files of 9 distributions left F, 5 distributions (every file drifted) left N -- perl's own re-run moved; judged drifted, not run
```

The compiler and the runtime are those of MAIN-READY-155 (`51f0cc23`).  The three timeouts were run once more alone: **0 of the 3
give perl's output** (Doit `open3.t` hangs; List-Prefixed `_large.t` is past the clock, perl itself takes 12 s; UTF2 `020`
finishes and differs), so the number does not move.

**The reading.**  The brief fixed it before the build: 70 % or more = the fixes CARRY to units nobody read, 55 % or less =
each draw brings its own causes.  70.1 % is on the CARRY side by ONE distribution (88 of 127 is 69.3 %; the 95 % interval
of 89 of 127 is 61.6-77.4 %).  Beside half A: 46.3 % at its first run, 77.8 % (105 of 135) at its last.

**What the comparison with 46.3 % hides.**  Of half A's 73 failing distributions, 22 failed by ONE cause alone, #6140
(PCL's Test::More wrote its comments to STDOUT), a property of the test layer that any distribution can meet, one
fix for all of them.  Without it half A's first run is 85 of 136 (62.5 %).  Against that, 70.1 % is 7.6 points better and the two
intervals overlap (54.1-70.2 and 61.6-77.4): this draw does not show that the fixes of the OTHER causes moved a fresh draw,
nor that they did not.

**The census: failing distributions by the origin of their first cause** (the first differing file in name order):

| origin | CPAN-R2 (38) | half A's first census (73) | half A without the #6140 ones (41) |
|---|---:|---:|---:|
| open-key: a task open before the run | 6 (15.8 %) | 37 (50.7 %; #6140 32) | 5 (12.2 %) |
| fixed-key: a closed task's symptom again | 1 (2.6 %) | 0 | 0 |
| listed: docs/not-supported.md | 18 (47.4 %) | 19 (26.0 %) | 19 (46.3 %) |
| new | 12 (31.6 %) | 15 (20.5 %) | 15 (36.6 %) |
| harness | 1 (2.6 %) | 2 (2.7 %) | 2 (4.9 %) |

The failing distributions are 38 of 127 = 29.9 % of the draw; half A's 41 were 30.1 % of its 136.  By FIRST cause the two
draws look alike once #6140 is out: about half listed, a third new.  (41 counts the first cause only; 51 of half A's 73
had some cause other than #6140.)

**The causes** (`baselines/cpanrb-causes.tsv`; a distribution with several causes counts under each):

| cause | class | dists | files | key | origin |
|---|---|---:|---:|---|---|
| core XS modules without a build (Encode::Unicode, Devel::Peek, Unicode::Collate; Params::Util behind PPI) | loud / silent | 4 | 4 | NS:ns-xs | listed |
| source filters | loud | 3 | 3 | NS:ns-source-filters | listed |
| a reference to the `my` of a `while` condition is one variable every round | silent | 2 | 2 | #6970 | fixed-key (#3374) |
| `@UNIVERSAL::ISA` is ignored: core Attribute::Handlers is unusable | loud | 2 | 2 | #6974 | new; ORDINARY |
| DESTROY at the last reference | silent | 2 | 4 | NS:ns-destroy-gc | listed |
| a branch-reset group `(?|...)` | loud | 1 | 14 | #5564 | open-key |
| `bytes::substr` is absent | loud | 1 | 13 | NS:ns-use-bytes, #6984 | listed, on a premise this refutes; ORDINARY |
| a generated form over the 64k cap | loud | 1 | 3 | NS:ns-form-above-64k | listed |
| the depth-first method order, the mro API | loud | 1 | 3 | NS:ns-mro | listed |
| an assignment to a ternary of elements stores nothing | silent | 1 | 2 | #6973 | new; ORDINARY |
| the compile of one big sub exhausts the heap | loud | 1 | 2 | UNREDUCED #6372 | open-key |
| `local` of an element used as a value | loud | 1 | 2 | #6706 | open-key (s552i holds it) |
| `use base` / `use parent` loads the parent before the `use lib` above it | loud | 1 | 1 | #6972 | new; ORDINARY |
| a `\$` prototype given an element or a dereference passes the value | loud | 1 | 1 | #6982 | new; ORDINARY |
| a parser that eats its text from the front is quadratic | loud (time) | 1 | 1 | #6780 | open-key (s553b holds it) |
| `caller` in an import reached by `use` | silent | 1 | 1 | #5101 | open-key |
| CORE::GLOBAL::exit and a module compiled later | loud | 1 | 1 | #3820 | open-key |
| no BEGIN key in the stash view | silent | 1 | 1 | #6694 | open-key |
| rare, one file each: #6971 (loud), #6975 (silent), #6976 (silent), #6977 (drop), #6978 (silent), #6979 (silent), #6980 (loud), #6981 (the compiler dies), #6983 (loud) | | 9 | 9 | | new; rare |
| listed, one file each: ns-args-aliasing, ns-b, ns-builtin-override, ns-caller-fidelity, ns-compile-hints, ns-escaping-filehandle, ns-given-when, ns-sig, ns-storable, ns-variable-attributes | | 10 | 10 | | listed |
| two processes race at one second (Dir-Flock: alone, 4 times of 4, it gives perl's output; the number stays as printed) | loud | 1 | 1 | HARNESS #5440 | harness |

**What it says for the next fix batch**: only two unlisted causes break 2 distributions (#6970, #6974); the other ordinary
ones (#6972 #6973 #6982 #6984) break one each.  There is no head like #6140 left in this kind.

### 9m. The second fresh draw (CPAN-R3, s555c, 2026-12-24)

The question 9l left open: is 70 % the level of an unread distribution of this kind, or did one distribution decide it?
`tools/rosetta-corpus --corpus cpanrc`.

**The rule as applied** (`briefs-and-rules-for-claude-subagents/s555/s555c-prompt.md`): 9l's word for word, except: **the
part walked is B2a = first hex digit c, d** (5,287 names); **e, f (5,400 names) stay RESERVED**, unread; and `seen-as-dep`
refuses the dependencies of the CPAN-X closures too, beside CPAN-D's.  The descriptor is `cpanrb`'s with its names, digits
and that second list (`refuse_deps_of` is now a list).

**The build** (2026-12-24, perl only, confined), beside the two earlier parts:

| count | B2a | B1 (9l) | half A (9b) |
|---|---:|---:|---:|
| walked (the walk's bound ended all three) | 1,500 | 1,500 | 1,500 |
| refused by name: board, perl-core / seen-as-dep | 0 / 10 | 0 / 5 | 0 / - |
| author-cap | 96 | 105 | 101 |
| non-core-dep | 869 | 876 | 874 |
| xs | 113 | 122 | 122 |
| no-lib / no-tests / no-meta / pcl-ships-it / unpack / fetch | 133 / 74 / 48 / 2 / 2 / 0 | 131 / 58 / 49 / 1 / 2 / 0 | 116 / 78 / 54 / 1 / 1 / 0 |
| refused at admission: perl-fails / nondeterministic / skip-all | 15 / 4 / 0 | 15 / 3 / 1 | 14 / 2 / 0 |
| files refused: nondeterministic / perl-fails / skip-all; past the file cap | 19 / 61 / 154; 13 | 322 / 64 / 93; 32 | 218 / 54 / 138; 31 |
| **admitted N** (authors) | **134** (124) | **132** (120) | **137** (126) |
| **admitted files F** | **431** | **383** | **433** |
| tarballs fetched | 1,394 (333.3 MB) | 1,390 (154.4 MB) | 1,399 (123.4 MB) |

**The twenty modules that refuse the most distributions** (`non-core-dep`): Moose 89, Moo 85, Test::Exception 80,
LWP::UserAgent 54, Module::Build 53, JSON 49, DateTime 46, Try::Tiny 43, URI 43, namespace::autoclean 43, Mojolicious 34,
Test::Pod 34, namespace::clean 30, Test::Deep 29, DBI 28, Path::Tiny 28, Test::Fatal 27, Test::Most 26, Log::Any 25,
HTTP::Request 24.

`verify` rc 0; two distributions rebuilt by hand (Mail-POP3Client, User-AccountChecker: tarball, tree digest and the 5
expectations the manifest's).  The warm-up: 184 modules, each twice, 167 loaded, 17 failed.  ROSETTA on the same tree just
before the run: 626 of 650 with one NEW row, `Ackermann-function`, a TIMEOUT at load 5.5; alone it gives perl's output in 1 s
(twice), so 627.  It was started by hand after that reading.

**THE ONE RUN** (2026-12-24 23:00-23:40, a bounded leg beside two others, load 5.0-5.1, `~/pcl-agent-scratch/s555/cpanrc/run1`),
exactly as printed:

```
CPAN-R3: 94 of 128 distributions identical to perl (73.4 %) -- 60d2956e8 gen v2-21900
files: 319 of 414
drifted: 17 files of 7 distributions left F, 6 distributions (every file drifted) left N -- perl's own re-run moved; judged drifted, not run
```

The compiler and the runtime are those of MAIN-READY-166 (`91ea2e504`).  The seven timeouts were run once more alone: **0 of
the 7 give perl's output** (Acme-Magic-Pony finishes in 56 s and differs; the six of Math-BigInt-Lite never end).

**The reading**, fixed in the brief before the build: between 62 and 74 % = "the level of an unread distribution of this kind is
about 70 %, twice measured".  95 % intervals: 65.2-80.3 for this draw, 61.6-77.4 for 9l's, 65.9-76.9 for the two together
(183 of 255, 71.8 %).  The two draws ran on different code (MAIN-READY-155 and -166), so the 3.3 points between them say
nothing about the fixes in between.

**The census: failing distributions by the origin of their first cause** (the first differing file in name order):

| origin | CPAN-R3 (34) | CPAN-R2 (38) | half A's first census (73) | half A without the #6140 ones (41) |
|---|---:|---:|---:|---:|
| open-key: a task open before the run | 10 (29.4 %) | 6 (15.8 %) | 37 (50.7 %) | 5 (12.2 %) |
| fixed-key: a closed task's symptom again | 0 | 1 (2.6 %) | 0 | 0 |
| listed: docs/not-supported.md | 11 (32.4 %) | 18 (47.4 %) | 19 (26.0 %) | 19 (46.3 %) |
| new | 13 (38.2 %) | 12 (31.6 %) | 15 (20.5 %) | 15 (36.6 %) |
| harness | 0 | 1 (2.6 %) | 2 (2.7 %) | 2 (4.9 %) |

**The causes** (`baselines/cpanrc-causes.tsv`; a distribution with several causes counts under each):

| cause | class | dists | files | key | origin |
|---|---|---:|---:|---|---|
| an assignment to an `:lvalue` sub called as a METHOD is lost (no word of it) | loud in the tests | 3 | 7 | #6979 | open-key |
| XS without a build (Opcode twice, IPC::SysV) | loud | 3 | 8 | NS:ns-xs | listed |
| a glob assignment used as a value is empty (`*f = sub {...} or die`, `return *{$n} = $code`) | loud | 2 | 11 | #7004 | open-key |
| a sub with a prototype from the module's own import (block calls dropped) | dropped | 2 | 12 | NS:ns-begin-installed-parse | listed |
| overload::constant: the `q` kind, an anonymous handler | loud | 2 | 2 | NS:ns-bigint | listed |
| recursion in a pattern, `(?&NAME)` | loud | 1 | 6 | NS:ns-regex-recursion | listed |
| `$^X` (the real perl) is handed PCL's own @INC | loud | 1 | 6 | #6308 | open-key |
| a loop that waits for a double to lose digits never ends | timeout | 1 | 6 | NS:ns-integers-unbounded | listed |
| a NUL ends a value stored in %ENV | loud | 1 | 5 | #7405 | new; rare |
| STDERR re-opened from a dup on descriptor 2 shares it | loud | 1 | 4 | #7414 | new; rare |
| `${ $h->{k} } = ...` on an undefined element dies | loud | 1 | 3 | #7170 | open-key (until now known from a probe alone) |
| a branch-reset group `(?|...)` | loud | 1 | 2 | #5564 | open-key |
| `recv` doubles every octet above 0x7F | silent | 1 | 1 | #7400 | new; ORDINARY |
| `+(LIST) x N` repeats a string | silent | 1 | 1 | #7401 | new; ORDINARY |
| a `my sub` under a signature with a default sees its parameters as undef | silent | 1 | 1 | #7403 | new; ORDINARY |
| File::Spec->rel2abs does not clean the path | silent | 1 | 1 | #7404 | new; ORDINARY |
| `$fh->tell` / `->seek` / `->getpos` on a plain handle | loud | 1 | 1 | #7407 | new; ORDINARY |
| `use re qw(regexp_pattern)` imports nothing | loud | 1 | 1 | #7412 | new; ORDINARY |
| rare, one file each: #7402 (silent), #7406 (silent), #7408 (the test layer), #7409 (silent), #7410 (loud), #7411 (silent), #7413 (silent), #7415 (loud) | | 8 | 8 | | new; rare |
| open, one file each: #1685 #4582 #6260 #6303 | loud / silent | 4 | 4 | | open-key |
| listed, one file each: ns-b, ns-given-when, ns-posix, ns-source-filters, ns-stash-alias-symbolic | | 5 | 5 | | listed |

**What it says for the next fix batch**: no unlisted NEW cause breaks 2 distributions; of the open ones #6979 breaks 3 (and
CPAN-R2 one) and #7004 breaks 2 (and the CPAN-X census filed it): both are marked rare in the store, and this draw is evidence
about that mark.  The four ordinary silent wrongs (#7400 #7401 #7404, and #7403 behind another cause) break
one distribution each.

**Measured again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900; a bounded leg): **CPAN-R2 93 of 127 (73.2 %), files 304 of 364**.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **CPAN-R2 95 of 127 (74.8 %), files 306 of 363**; one cause left the table, 00config.t (#6983, fixed by s555k).  **CPAN-R3 98 of 128 (76.6 %), files 330 of 414** (94 / 319 in 9m); DB-Handy 1012 (TIMEOUT) and Acme-Shining pod.t are identical alone.

**Measured again** (the round s556z, 2027-01-01, `33a26b53f` = the code of MAIN-READY-197, v2-25400; a bounded leg on a box at load 9 to 28): **CPAN-R2 96 of 127 (75.6 %), files 310 of 364** (95 / 306), 97 with UTF2, whose 13 files passed the 60 s limit under load (identical at 300 s).  **CPAN-R3 101 of 128 (78.9 %), files 314 of 414** (98 / 330), 103 with DB-Handy (20 files, each compiling one module of 8,248 lines) and Test-Magic.  No row moved in either.

### 9n. Draw round 1 of the budget (CPAN-R4, s556r1, 2026-12-27)

The first of the four draw-and-fix rounds of `docs/details-plan-s556.md` 1c (4) for this kind.  `tools/rosetta-corpus --corpus cpanrd`.

**The rule as applied** (`briefs-and-rules-for-claude-subagents/s556/s556r1-prompt.md`): 9m's word for word, except: **the part
walked is B2b1 = first hex digit e** (2,696 names); **f (2,704 names) stays RESERVED**, unread; and `seen-as-dep` refuses the
dependencies of the CPAN-D2 and CPAN-X2 closures too.

**The build** (2026-12-27 03:29-03:44, perl only, confined), beside the three earlier parts:

| count | B2b1 (e) | B2a (9m) | B1 (9l) | half A (9b) |
|---|---:|---:|---:|---:|
| walked (the walk's bound ended all four) | 1,500 | 1,500 | 1,500 | 1,500 |
| refused by name: board, perl-core / seen-as-dep | 0 / 26 | 0 / 10 | 0 / 5 | 0 / - |
| author-cap | 109 | 96 | 105 | 101 |
| non-core-dep | 837 | 869 | 876 | 874 |
| xs | 116 | 113 | 122 | 122 |
| no-lib / no-tests / no-meta / pcl-ships-it / unpack / fetch | 120 / 77 / 60 / 0 / 1 / 0 | 133 / 74 / 48 / 2 / 2 / 0 | 131 / 58 / 49 / 1 / 2 / 0 | 116 / 78 / 54 / 1 / 1 / 0 |
| refused at admission: perl-fails / nondeterministic / skip-all | 17 / 1 / 2 | 15 / 4 / 0 | 15 / 3 / 1 | 14 / 2 / 0 |
| files refused: nondeterministic / perl-fails / skip-all / timeout; past the file cap | 48 / 90 / 171 / 4; 127 | 19 / 61 / 154 / 0; 13 | 322 / 64 / 93 / 0; 32 | 218 / 54 / 138 / 0; 31 |
| **admitted N** (authors) | **134** (126) | **134** (124) | **132** (120) | **137** (126) |
| **admitted files F** | **446** | **431** | **383** | **433** |
| tarballs fetched | 1,365 (111.0 MB) | 1,394 (333.3 MB) | 1,390 (154.4 MB) | 1,399 (123.4 MB) |

**The twenty modules that refuse the most distributions** (`non-core-dep`): Moose 93, Moo 91, Test::Exception 69, JSON 58,
namespace::autoclean 50, Try::Tiny 43, LWP::UserAgent 42, Module::Build 42, Test::Deep 39, Path::Tiny 37, Test::Fatal 32, URI 32,
DBI 31, DateTime 31, File::Slurp 28, Moose::Role 28, Test::Most 27, Test::Pod 27, namespace::clean 24, Capture::Tiny 22.

**THE NUMBER** (one run, 2026-12-27 05:22-06:26, a bounded leg beside other batches at load 8-12, on `708391600` = the code of
MAIN-READY-197, generation v2-25400), as printed:

    CPAN-R4: 95 of 132 distributions identical to perl (72.0 %) -- 708391600 gen v2-25400
    files: 368 of 440
    drifted: 6 files of 4 distributions left F, 2 distributions (every file drifted) left N -- perl's own re-run moved; judged drifted, not run

**The reading, fixed before the run** (81 % or more: the fixes carry over; 68 % or less: a regression or a lucky draw; between:
the level): **the level of an unread distribution of this kind is about 75 %, now three times measured** -- 74.8, 76.6, 72.0.
Alone and one after another, 1 of the 15 files that timed out gives perl's output inside 60 s; the number stays as printed.
The Rosetta corpus beside it: 625 of 650 in one run at load 11, its two NEW rows time-outs that are identical alone.

**The census** (72 files of 37 distributions, every one read directly from its output and its source, the reducer not used;
`baselines/cpanrd-causes.tsv`).  Origin of each distribution's first cause, judged on the store and the entries as they stood
before the run, beside 9m's first census:

| origin | CPAN-R4 (37) | CPAN-R3 (34) |
|---|---:|---:|
| open-key: a task open before the run | 4 | 10 |
| fixed-key: a task closed before the run | **0** | 0 |
| listed: an entry of `docs/not-supported.md` | **24** | 11 |
| new | 9 | 13 |
| harness | 0 | 0 |

- **Two thirds of the failing distributions fail on something PCL lists**: a CPAN author's test asks for a warning text, `DESTROY`,
  a weak reference, a prototype that only running code installs, a stash walk, an XS module.  Fixing the 13 others would read
  108 of 132 (81.8 %).  That is the ceiling of detail fixing on this draw, as far as the FIRST cause tells.
- **NEW ORDINARY SILENT WRONGS: 4** (#8620 #8621 #8622 #8623) in 132 distributions, 3.0 per 100 (0.8 - 7.8).
- **Not one failing distribution stands on a cause a task had claimed fixed.**

**THE HEAD** (distributions broken; o = ordinary, r = rare; s = silent, l = loud):

| breaks | cause | key | |
|---:|---|---|---|
| 3 | a stash element of a sub is a code reference, not its glob: core NEXT, a stash walk, `*{$stash->{f}}{CODE}` | ns-live-stash-hashes, #8628 | r s |
| 3 | the prototype of an import the parse cannot read (a tag computed from `@EXPORT_OK`, `use_ok(...),`, export_to_level) | ns-begin-installed-parse; the import record, #7300 | l |
| 3 | a warning perl raises and PCL does not (uninitialized twice, odd number of elements) | ns-warnings | s |
| 1 | a backslashed delimiter inside `q{}` keeps its backslash | #8620 | **o s** |
| 1 | `$INC{"M.pm"}` is not set while M.pm runs | #8621 | **o s** |
| 1 | a file lexical captured in the arguments of a `use` line is another variable | #8622 (the binding record, #7302) | **o s** |
| 1 | an eval text that starts with `package T;` does not know T's prototypes | #8623 | **o s** |
| 1 | `%overload::ops`; minus on `$^E`; STORE's `$_[1]`; an attribute on a `my sub`; the IO slot of a dirhandle | #8624 #8625 #8626 #8627 #8631 | r s |
| 1 | `eval { use X }` in a module's sub; an @ISA order without a C3 order (a Lisp backtrace) | #8629 #8630 | r l |
| 1 | old keys met by a program: `<>` overloading #5541, `:via` #6980, `\& name` #6601, `$Config{obj_ext}` #1924, `\w` on bytes #2092, a cold first load #7433 | | |

(The last three lines: each cause breaks one.)  Bareword (#7073), place (#7072) and the term reducer (#7670) own none of these.

**Spreadsheet-Engine's 15 time-outs are one cause, #7433**: 13,300 lines of its own modules take some 80 s to transpile and compile
on the first run (5,355 of them one file: 32 s) and 1.4 s from the cache; each test file runs in a tree of its own, so
none finds what another compiled.

**What is left of the frame**: part f (2,704 names, unread, RESERVED: about 134 distributions for one walk of 1,500, about 100
behind it).  The walks of the earlier draws also stopped at their bound: the positions behind it were never fetched -- half A
17,271 names, B1 6,696, c-d 3,787 (less what CPAN-D3 walks), e 1,196.  An index of 2026-12-26 holds 163 names ours does not: no
new frame.  So the frame is not spent, but its next part needs a rule that names such a tail.

### 9o. Draw round 2 of the budget (CPAN-R5, s558r1, 2027-01-02)

The second of the four draw-and-fix rounds of `docs/details-plan-s556.md` 1c (4) for this kind.  `tools/rosetta-corpus --corpus cpanre`.

**The rule as applied** (`briefs-and-rules-for-claude-subagents/s558/s558r1-prompt.md`): 9n's word for word, except: **the part
walked is B2b2 = first hex digit f** (2,704 names), the last reserved one, and `seen-as-dep` refuses the dependencies of the
CPAN-D3 closures too.

**The build** (2027-01-02 11:42-12:30, perl only, confined), beside the four earlier parts:

| count | B2b2 (f) | B2b1 (9n) | B2a (9m) | B1 (9l) | half A (9b) |
|---|---:|---:|---:|---:|---:|
| walked (the walk's bound ended all five) | 1,500 | 1,500 | 1,500 | 1,500 | 1,500 |
| refused by name: board, perl-core / seen-as-dep | 1 / 19 | 0 / 26 | 0 / 10 | 0 / 5 | 0 / - |
| author-cap | 131 | 109 | 96 | 105 | 101 |
| non-core-dep | 828 | 837 | 869 | 876 | 874 |
| xs | 125 | 116 | 113 | 122 | 122 |
| no-lib / no-tests / no-meta / pcl-ships-it / unpack | 129 / 50 / 49 / 0 / 1 | 120 / 77 / 60 / 0 / 1 | 133 / 74 / 48 / 2 / 2 | 131 / 58 / 49 / 1 / 2 | 116 / 78 / 54 / 1 / 1 |
| **fetch** | **0** (276 before the fix) | 0 | 0 | 0 | 0 |
| refused at admission: perl-fails / nondeterministic / skip-all | 12 / 3 / 4 | 17 / 1 / 2 | 15 / 4 / 0 | 15 / 3 / 1 | 14 / 2 / 0 |
| files refused: nondeterministic / perl-fails / skip-all / timeout; past the file cap | 33 / 73 / 129 / 1; 8 | 48 / 90 / 171 / 4; 127 | 19 / 61 / 154 / 0; 13 | 322 / 64 / 93 / 0; 32 | 218 / 54 / 138 / 0; 31 |
| **admitted N** (authors) | **148** (130) | **134** (126) | **134** (124) | **132** (120) | **137** (126) |
| **admitted files F** | **542** | **446** | **431** | **383** | **433** |
| tarballs fetched | 1,349 (144.7 MB) | 1,365 (111.0 MB) | 1,394 (333.3 MB) | 1,390 (154.4 MB) | 1,399 (123.4 MB) |

**The outage.**  In the first walk (11:42-11:56) `cpan.metacpan.org` answered 503 for every tarball outside its cache and 276 of the 1,500
positions read `fetch`; the outage check asked for the index, which was cached.  Before any PCL run a tarball is now asked of
`www.cpan.org` too, an outage stops the walk undecided, and the part was walked again: 274 tarballs came from the second mirror, 1 from the
first, 1,074 were kept (sha256 as recorded).  All 276 were decided; two OTHER positions changed, 25 (WordListBundle-ID-ByCategory) and 50
(Sah-Schemas-Binary), both to `author-cap`: position 9 of the same author is now admitted, and the cap is applied in order.

**The twenty modules that refuse the most distributions** (`non-core-dep`): Moose 92, Moo 76, Test::Exception 73, LWP::UserAgent 62,
Module::Build 48, JSON 45, URI 43, Try::Tiny 42, Mojolicious 40, namespace::autoclean 40, namespace::clean 37, DateTime 34,
Path::Tiny 28, Test::Deep 28, Test::Fatal 28, Test::Most 28, List::MoreUtils 26, Test::Pod 26, File::Slurp 25, HTTP::Request::Common 25.

**THE NUMBER** (one run, 2027-01-02 13:14-13:49, a bounded leg beside other batches at load 8-18, no file timed out; the code of
MAIN-READY-220, generation v2-26800: the term reducer's steps 4 and 5 are in it, the interpolation tail s557u and the import
record s557p are not), as printed (the sha is the manifest commit before its rebase):

    CPAN-R5: 116 of 143 distributions identical to perl (81.1 %) -- dccd9d208 gen v2-26800
    files: 430 of 520
    drifted: 22 files of 7 distributions left F, 5 distributions (every file drifted) left N -- perl's own re-run moved; judged drifted, not run

**The reading, fixed before the run** (77 % or more: a standard deviation above the level of the three): **the fixes since
MAIN-READY-197 carry into distributions nobody has read**: 81.1 against 74.8, 76.6 and 72.0 (292 of 387 = 75.5 % together).
The Rosetta corpus beside it: 627 of 650 in one run at load 17-20, its three NEW rows time-outs that are identical alone (630).

**The census** (90 files of 27 distributions, every one read directly from its output and its source, the reducer not used;
`baselines/cpanre-causes.tsv`).  Origin of each distribution's first cause, judged on the store and the entries as they stood before the run:

| origin | CPAN-R5 (27) | CPAN-R4 (37) | CPAN-R3 (34) |
|---|---:|---:|---:|
| open-key: a task open before the run | 5 | 4 | 10 |
| fixed-key: a task closed before the run | **0** | 0 | 0 |
| listed: an entry of `docs/not-supported.md` | **14** | 24 | 11 |
| new | 8 | 9 | 13 |
| harness | 0 | 0 | 0 |

- **NEW ORDINARY SILENT WRONGS: 3** (#9400 #9401 #9408) in 143 distributions, 2.1 per 100 (0.4 - 6.1); kind 3 over its four fresh
  draws: 15 in 530 = 2.8 (1.6 - 4.7).  #9408 is loud in the form its distribution uses; the silent form is its two-argument sibling.
- Half of the failing distributions fail on something PCL lists; fixing the 13 others would read 129 of 143 (90.2 %), as far as the FIRST cause tells.
- No cause that is not listed breaks two distributions (#9410 is a pool of two unrelated shapes).

**THE HEAD** (distributions broken; o = ordinary, r = rare; s = silent, l = loud):

| breaks | cause | key | |
|---:|---|---|---|
| 3 | a sub or prototype the parse cannot read from the module (a loop over a table, an eval of a text, an import that compiles one) | ns-begin-installed-parse; the import record, #7300 | l |
| 1 | `unpack "Z*..."`: everything behind a `Z*` is lost | #9400 | **o s** |
| 1 | `\&f` taken before `sub f` is defined is not the `\&f` taken later | #9401 | **o s** |
| 1 | `open` with `>>&`: two arguments write a file named `&STDOUT`, three die | #9408 | **o s** |
| 1 | an integer product above 1.8e308 dies with a Lisp backtrace (perl: Inf) | #9407 | o l |
| 1 | `POSIX::NAME` for an unknown name: the text IPC::System::Simple reads (14 files) | #9409 | o l |
| 1 | map and a dualvar; `package main::X`; a list constant overwritten in a BEGIN; a locked element through `$_[0]` | #9402 #9403 #9404 #9405 | r s |
| 1 | `->can't`; a module's own encoding as a layer | #9410 | r l |
| 1 | old keys met by a program: one-argument open #8401, `$Config` #1924, an inlined constant #6502, `:via` #6980, constant::import #7413, CORE::GLOBAL in a module #3820 | | |
| 2 | each: source filters, `:lvalue` subs, `DESTROY`, B::Deparse | listed | |

(The `1` lines: each cause breaks one.)  #9404 is a bareword answer (#7073), the first line the import record's (#7300); binding (#7302), place (#7072)
and the term reducer (#7670) own none.  #9406 (`ref` of a reference to a tied scalar calls FETCH) was met behind a listed cause.

**What is left of the frame**: no reserved part.  The tails behind the walk bounds were never fetched by this kind: half A 17,271 names,
B1 6,696, c-d 1,287 (behind CPAN-D3's 4,000), e 1,196 and f 1,204.  The order is a hash of the name and the bound was a position, so a
tail name is as unread as a reserved one.  Kind 4 walked half A, B1 and c-d up to position 4,000 and read those distributions statically.
PROPOSED for rounds 3 and 4: half A from position 4,001, 1,500 names a round (4,001-5,500, then 5,501-7,000); all else as here.

## 10. The fourth kind: CPAN distributions whose whole dependency closure is pure Perl (s551f, 2026-12-13)

Kind 3 measured the distributions that need NOTHING but core perl; 874 of its 1,500 walked (58 %) were refused as
`non-core-dep` -- the distributions real code is made of.  **The fourth kind takes those**: a distribution whose whole
dependency closure is pure Perl, its own tests run with the closure on `@INC`, the dependencies unpacked and NOTHING
BUILT (no `Makefile.PL` / `Build.PL` is run on either side, no installer).  It measures "does PCL run this code, its
tests and the pure-Perl code it stands on"; it does not measure installing.  Moo's users are their own stratum (M).

### 10a. The rule of the draw (fixed in `briefs-and-rules-for-claude-subagents/s551/s551f-prompt.md` before anything was fetched), as applied

1. **The frame and the order are kind 3's** (9a 1-2): its pinned index, NOT re-fetched -- the build reads the CPAN-R
   corpus's frame file and checks its sha256 against `baselines/cpanr-corpus.tsv`'s header (`a507d9df...c9c341c`) --,
   the order sha256(`cpanr-s547:<name>`), half A.  **The candidates are kind 3's `non-core-dep`**, in its order, from
   its journal and its kept tarballs (each tarball's sha256 checked against kind 3's journal); a position kind 3
   walked with any other verdict is not a candidate (its 101 `author-cap` were never fetched by kind 3 and stay
   out, as written).  Past kind 3's 1,500 the walk goes on in the same order (fetching, one request at a time,
   retried once, sha256 kept), each position judged by kind 3's own steps (`board` / `perl-core` by name, the
   fetch, the unpack, the static kind of 9a 5) WITHOUT kind 3's author cap (that cap was kind 3's sample's; this
   kind's cap is clause 4's); a distribution of no reason there is `core-only` (kind 3's kind, not a candidate).  A
   candidate on the CPAN board or in the CPAN-R corpus is refused by name (`board`, `cpanr`).
2. **The closure** (`PCLDistPrereq::closure`): the candidate's `runtime`, `build` and `test` `requires` (META.json,
   else META.yml -- read by core `JSON::PP` / `CPAN::Meta::YAML`, one reader `PCLDistPrereq::meta_prereqs`; a
   META.json that does not decode falls to META.yml; ranges read by core `CPAN::Meta::Requirements`); configure,
   develop, recommends and suggests are never followed.  A module perl v5.40.3 ships (`Module::CoreList`, named, not
   the box's `$]`) in a satisfying version adds nothing; every other is resolved to its distribution through THE
   PINNED INDEX (the module's own index path) and that distribution's own RUNTIME requires are followed, to the
   fixed point; a requirement that resolves to the candidate's own distribution adds nothing.  A module the index
   gives to `perl` itself at a version above 5.40.3's core is not fetched: perl's sources are C, so `xs-dep`.
3. **The refusals, the first that applies** (`@PCLDistPrereq::CLOSURE_REFUSALS`): `unresolved` (a module the index
   does not hold), `dep-fetch` / `dep-unpack` (a dependency's tarball cannot be fetched / unpacked by 9a 4's rules --
   the clause is silent on them; they are placed where a closure cannot be known), `xs-dep` (a closure distribution
   holds a `.xs` / `.c` / `.h` file outside `t/` and `xt/` -- kind 3's reading of "holds", so a C file under
   `example/` or `corpus/` counts -- or the closure requires an `Inline` module), `needs-build` (no `lib/` holding a
   `.pm`, a `*.PL` under `lib/` or a `*.pm.PL`, or a `Makefile.PL` / `Build.PL` listing a non-empty `PL_FILES`),
   `no-meta` (a dependency's META cannot be read), `too-large` (more than 40 distributions), `perl-version` (a
   requirement of perl above 5.40.3, the candidate's own included).  Each refusal names its culprits and BLAMES the
   candidate's direct requirements whose own part of the closure holds one (`REFUSALS.tsv`, below).
4. **The strata**: M = a candidate whose closure holds the distribution `Moo`; O = every other admitted; the first 60
   admitted of each, at most two per author directory WITHIN a stratum (`author-cap`, decided after the closure, which
   decides the stratum); the walk ends when both are full or at 4,000 positions.
5. **The dependencies**: fetched by the index's path (kind 3's kept tarball first), one request at a time, retried
   once, the sha256 kept (`work/deps.jsonl`, the manifest's `# dep:` lines), each unpacked into its own new empty
   directory by kind 3's archive refusals; a dependency's own tests are never run.
6. **THE ONE @INC RULE**: `-I t/lib -I lib` of the candidate, then the `lib/` of every closure distribution in closure
   order (breadth-first from the candidate, a level's distributions by name) -- the same list to perl and to PCL
   (`PCLEveryday::dist_command`'s closure argument; the runner's `--dist-inc`).
7. **Admission per test file**: kind 3's clause 6 as amended (perl only, confined, three runs agree, exit 0, 60 s, not a
   `1..0` skip-all, the taint switch of the first line passed), the address space capped at **256 MB** (`ulimit -v
   262144` on the admission's and the drift pass's perl runs).  Measured before the walk: a Moo program of our own (a
   class, a subclass, a role, a lazy attribute, an `around`, 1,000 objects) runs under perl 5.40.3 in 20 MB of address
   space and fails at 16 MB, confined or not (max RSS 10.5 MB).  **A correction of the brief's wording**: kind 3's
   memory cap was not 64 MB -- its admission ran at `ulimit -v 4000000` (PCLRosetta `$ADDRESS_SPACE_KB`); 64 MB is the
   runner's STDOUT cap (`huge-output`), which 9a 6 above calls "the 64 MB cap".
8. **The number**: `CPAN-D: n of N distributions identical to perl`, under it `files: f of F`, then `M: n of N` and
   `O: n of N` (the runner's `--strata`); taken once, exclusive, confined, a fresh `--outdir`, after the drift pass.
9. **Confinement** as kind 3's, its own cache root (`PCL_CONFINED_DIR=~/.pcl-cache/confined-cpand`).

**A reading of clause 1 against clause 5, RULED by the reviewing session (s552)**: "half B is never fetched, read,
run, counted by name or listed" is a rule about the CANDIDATES (clause 1 is the sample's frame and order).  A
DEPENDENCY that falls in half B is fetched and loaded like any other (clause 5 fetches every dependency by the index's
path; clause 3's refusals are closed and name no half-B reason), the closures that reach half B are counted (BUILD-INFO
`closures-reaching-the-reserved-half`, `CLOSURES.tsv` column 5), and **every half-B distribution loaded as a
dependency is MARKED in the corpus table**: its `# dep:` line ends in `seen-as-dep` and the header counts them
(`verify` checks the mark both ways), so that a later fresh draw from half B can flag a distribution whose code this
corpus already ran.  No half-B CANDIDATE is ever walked.  The ruling matters to the strata: **Moo itself lies in half
B** (its order key begins `9ff7`), so every closure of stratum M reaches half B.  The second reading, also RULED: a
`.xs` / `.c` / `.h` file outside `t/` and `xt/` makes a closure `xs-dep`, as kind 3 read "holds" (clause 3).

**The tooling** (`tools/rosetta-corpus --corpus cpand`, a fifth descriptor over the ONE recipe): what kind 3's code
did not have, generalised rather than copied -- kind 3's walk split into `tarball_of` / `fetch_and_kind` /
`admit_dist` (kind 3's behaviour unchanged; its rows in `tools/t/rosetta-corpus.t` and `--corpus cpanr verify`
unchanged), the closure walk `build_closures` beside kind 3's `build_dists`; the resolver
`PCLDistPrereq::closure` (unit rows in `tools/t/dist-prereq.t`: a core-satisfied requirement, a version above
core's, a cycle, an unresolved module, an XS dependency two levels down, the order, the reasons' order);
`PCLRosetta::cpand_dep_facts`; the manifest's `# closure:` and `# dep:` lines, `verify` checking `DIR/deps` as it
checks the corpus; the runner's `--dist-inc` (the closure's directories, on both sides and shown read-only to the
confinement) and `--strata` (the per-stratum lines and the history's ` M=m/N O=o/N`); the reducer runs a candidate
with its closure.

### 10b. The build (2026-12-13 .. 12-18; perl only, confined; resumed in s552 and ended 2026-12-18 22:44 UTC)

| count | |
|---|---:|
| names in the frame / in half A (half B 21,383: no candidate of it walked) | 42,654 / 21,271 |
| positions walked (the walk's bound: 4,000; kind 3's 1,500 from its journal and kept tarballs, 2,500 more fetched) | 4,000 |
| not candidates, kind 3's verdicts of its 1,500: admitted 137, xs 122, no-lib 116, author-cap 101, no-tests 78, no-meta 54, perl-fails 14, nondeterministic 2, pcl-ships-it 1, unpack 1 | 626 |
| not candidates past 1,500 (kind 3's static kind): core-only 306, no-lib 208, xs 198, no-tests 100, no-meta 89, unpack 3 | 904 |
| **CANDIDATES** (874 of kind 3's `non-core-dep` + 1,596 past its walk) | **2,470** |
| refused by name: board 1, cpanr 0 | 1 |
| **refused by the closure** (clause 3, the first reason that applies): **xs-dep 1,833**, unresolved 95, needs-build 81, no-meta 9, perl-version 5; dep-fetch 0, dep-unpack 0, too-large 0 | 2,023 |
| clean closures (446): M 45, O 401 | |
| ... of them `stratum-full` (O was full at position 747) / `author-cap` (M 7, O 2) | 332 / 9 |
| ... refused at admission (every file): perl-fails 6, skip-all 3, nondeterministic 2 | 11 |
| files refused: skip-all 104, perl-fails 47, nondeterministic 24, timeout 1; past the file cap 65 | |
| **admitted N** (80 authors): **M 34 (SHORT: 60 asked), O 60** | **94** |
| **admitted files F** | **382** |
| dependency distributions of the admitted closures (`DIR/deps`; 98 of them in half B, marked `seen-as-dep`) | 174 |
| dependency tarballs unpacked for all closures (523.3 MB; 4,286 fetched by this walk, the rest kind 3's) | 4,485 |
| closures reaching a half-B distribution: candidates / admitted | 2,299 / 82 |

`verify` rc 0 (382 files of 94 distributions, 174 dependencies).  The walk ran in four slices (the first two in s551,
cut at position 274 by the session's end; the last two in s552, 28 minutes for 3,726 positions on a warm dependency
store).  **Stratum M stays short**: 45 clean closures holding Moo in 4,000 positions (one in about 90), 7 of them over the
author cap and 4 refused at admission, so M is 34 (its 34th at position 3,942).  That is the kind as
ruled ("the whole closure pure Perl"), not a fault of the walk.

**THE %INC AUDIT** (clause 6, #6308; `scratch/s551f/inc-audit.pl`: every admitted file once more under perl, confined,
by the admission's own command, an audit module of ours writing `%INC` at END): **0 loads from the checkout** -- perl's
side loads nothing from a PCL directory.  Where the 382 files' modules came from: perl's core 32,987 loads (323
modules), the closures 5,374 (453; Moo's own files in about 110 files each), the distributions' own `lib/` and `t/lib`
1,020 (276), and **perl's `site_perl` 360 loads of 14 modules in 149 files of 48 distributions** -- modules installed on
the box (PPI's dependencies, Moo's stack, a few more) that no closure holds: `Class::XSAccessor` 109 files (Moo's
optional XS accessor generator), `Cpanel::JSON::XS` 40 (Mojo::JSON's optional XS), `Role::Tiny` 26 (Mojo::Base's
optional roles), `Params::Util` 22, `Clone` 17, `Test::Pod` 9 (optional POD tests), `URI` 1.  PCL's `@INC` holds the
same `site_perl` directories, so both sides SEE the same files; an XS one fails to load under PCL ("Can't locate" for
an XS module without a shim) and its caller takes its pure-Perl path, as on a perl without it.  Said here because a
difference it causes is the box's, not the closure's.

**Which copy each side loads** (clause 6's measurement; `scratch/s551f/trytiny.sh`, confined): of the 174 dependencies
only Try-Tiny has a module at a path PCL's `lib/` also holds (`Try/Tiny.pm`, not must-win).  With the CGI-Cookie-Splitter
closure on `-I`, perl AND PCL both load the closure's `Try-Tiny-0.32/lib/Try/Tiny.pm` (a `-I` directory comes before
PCL's `lib/`, as in perl); without a closure PCL loads its own `lib/Try/Tiny.pm`.  `Test::More` is perl's core copy on
perl's side and PCL's own (`lib/Test/More.pm`, must-win: PCL's TAP implementation) on PCL's, whatever `@INC` says;
no admitted closure holds Test-Simple.

**THE REFUSAL ROAD MAP: which XS dependencies stand between PCL and the most distributions.**  74 % of the
candidates (1,833 of 2,470) are refused `xs-dep`; 510 distinct XS distributions are culprits; 429 of the 1,833 closures
have exactly one.  From the journal (`scratch/s551f/roadmap.pl`; a closure refused `xs-dep` was refused by the FIRST
reason that applies, so clearing its XS culprits does not prove the rest of it clean):

| XS distribution | closures it is in | closures it ALONE refuses | how it is reached (a dependency that requires it) |
|---|---:|---:|---|
| Clone | 967 | 45 | HTTP-Message (all of LWP / HTTP), Data-Compare, Dancer2, Catmandu, ... (34 dependencies) -- **PCL SHIPS a Clone shim (must-win)**; the rule refuses it anyway |
| HTML-Parser | 673 | 0 | CGI, Catalyst-Runtime, HTML-Tree, HTML-Mason, ... (30 dependencies require `HTML::Entities`, 14 `HTML::Parser`) |
| Params-SomeUtil | 610 | 26 | **Sub-Exporter 0.992 and Data-OptList 0.115 require it** (their newer releases left Params-Util) |
| Params-Util | 508 | 8 | Moose, Package-DeprecationManager, Perl-PrereqScanner, Log-Dispatchouli, ... (25 dependencies; an XS distribution with a pure-Perl fallback: refused by clause 3) |
| Class-Load-XS, Package-Stash-XS, Moose | 396 each | 0 | the Moose stack |
| Params-Validate | 354 | 9 | DateTime and its family |
| DateTime | 289 | 0 | |
| List-MoreUtils-XS | 230 | 21 | List-MoreUtils |
| DBI | 209 | 24 | |
| Net-SSLeay | 197 | 11 | IO-Socket-SSL, LWP-Protocol-https |
| IO-Tty | 173 | 29 | IPC-Run, Expect |
| PerlIO-utf8_strict | 162 | 0 | Mixin-Linewise, Catalyst-Runtime, utf8-all |
| XML-Parser | 151 | 11 | |
| Template-Toolkit | 128 | 23 | (its optional XS stash; PCL runs TT on the board from its own source) |
| TermReadKey, DBD-SQLite, XML-LibXML, Sub-Name, PadWalker, YAML-LibYAML, JSON-XS | 102, 97, 94, 89, 87, 83, 80 | 6, 0, 8, 3, 5, 2, 4 | |

Taken greedily (the culprit in the most closures not yet cleared, then the next), the first ten -- Clone, HTML-Parser,
Params-SomeUtil, Params-Util, Class-Load-XS, Moose, Package-Stash-XS, Params-Validate, DateTime, List-MoreUtils-XS --
leave 414 closures with no XS culprit, the first twenty 820, the first twenty-five 903.  The DIRECT requirements
blamed by the most refused closures (a module a candidate `use`s whose part of the closure holds a culprit): Moose 283,
LWP::UserAgent 163, DateTime 122, DBI 91, List::MoreUtils 78, HTTP::Request::Common 60, Template 59, Moose::Role 54,
Moose::Util::TypeConstraints 49, DBD::SQLite 46.  Against kind 3's twenty modules (9b: Moo 102, Moose 96,
Test::Exception 89, LWP::UserAgent 80, ...): Moo and Test::Exception are no obstacle here (pure-Perl closures), and the
road map is Moose, LWP's Clone and HTML-Parser, and RJBS's Params-SomeUtil under Sub-Exporter.  **What a later kind
could do with it** (a proposal, not this rule): admit a closure whose only XS culprits are modules PCL already ships a
shim for (Clone alone clears 45 closures; Scalar-List-Utils is in 14).

### 10c. THE NUMBER

**`CPAN-D: 38 of 94 distributions identical to perl (40.4 %) -- a1f74087 gen v2-20400`**, under it **`files: 188 of
372`**, **`M: 10 of 34`**, **`O: 28 of 60`** and **`drifted: 10 files of 1 distribution left F, 0 distributions
(every file drifted) left N`** -- THE ONE RUN, 2026-12-18 23:27 .. 2026-12-19 00:16 UTC, an exclusive bench leg (load
1.67 at its start, the holder list this leg alone; `heavy.sh ... END rc=1`, the rc of a first run's NEW bucket),
confined, one file at a time, a fresh `--outdir`, on the confined cache the warm-up leg had filled (every module an
admitted file names, loaded once), code MAIN-READY-148 (`95819ac3`, v2-20400) + the s551f tooling (`a1f74087`);
written into the batch's STOP file and `baselines/cpand-history.tsv` row 1 before any differing file was opened.  The
drift pass (perl, confined, the 382 files) judged 10 files drifted, all of Algorithm-CheckDigits (perl's own re-run
printed another STDOUT line), so F = 382 - 10 and N = 94.  (Rosetta on the same tree just before: 626 of 650, buckets
0.)  Under kind 3's first run (63 of 136, 46.3 %; files 58.6 %) by six points, and the files by eight (50.5 %).

**A property of the instrument (s552b)**: the warm-up leg is what made that run read true.  On a fresh tree's COLD
confined cache the first file that loads Test2::V0 is killed by its own 60 s clock inside the one-time compile of
Test2::V0's closure (127 modules, 90-124 s cold; no single module), and a file killed mid-compile leaves the cache
unfinished, so the next run is killed the same way: s552b's run (`41 of 94`, files 193 of 372, on `4aa2d5af`) read
App-supertouch's two files as TIMEOUT, both baseline verdicts once warm.  The runner's own confine-warmup builds only
the core; until it loads the admitted files' modules (#6666), a run on a fresh tree reads its TIMEOUTs against a warm
re-run.

**A second property (s552c): a distribution's OWN modules always run FIRST-RUN.**  The corpus tool copies each test
file's distribution to its own work path (`<outdir>/work/cpand/<dist>/<file>/<dist>/lib/...`), and a module's cache
key holds its path (`docs/caching.md` section 2), so every CPAN-D / CPAN-R file transpiles and builds the distribution's
own modules afresh; only the closure under `~/.pcl-cache/cpand/deps` is warm (the confined module cache holds one
entry per run directory and test file for the same `Compress/LZW/Compressor.pm`).  What that means for the number: for
the distribution's own code the sample measures what a user sees on the FIRST run after an install, not on the runs
after it, and a bug of the first (cache-building) run only -- the compile pass's family, #6690 and #6699 (Compress-LZW
`t/01_basic.t`, `t/10_large.t`: a variable imported in a circular `use` is unaliased on that run) -- counts once per
file that loads the module, while a user meets it once per install.  The tool is not changed (the reviewing session,
s552c): a row of that family names it in its cause.

**What it holds that the number hides**: (1) the 184 differing files are not 184 findings -- 20 are one
distribution's (Getopt-Euclid) and one cause (#6630, the first load of a 48,605-line module), 18 are YAML's behind one
source filter; (2) **25 of the 56 differing distributions stop at their first module load on two causes of core
modules' surface, not of the language**: Hash::Util::FieldHash, a core XS module PCL has no build of (16: what
namespace::clean / namespace::autoclean stand on, and Mojolicious), and four names core Socket lacks (9, every
Mojolicious distribution); (3) the strata differ: **M (the closure holds Moo) reads 10 of 34 (29 %), O 28 of 60 (47
%)** -- Moo's own stack brings namespace::autoclean, Type::Tiny (#6624) and Moo's generated `local @_ = ($value)`
checks (#6620, silent); (4) **kind 3's head is gone**: no differing file of this run differs by a TAP comment line
alone (kind 3's 33 files, #6140, closed by s548c) -- the one file whose verdict lines agree with perl's
(Cache-Scalar-WithExpiry `t/02`) lacks Test::Time's `# sleep 1` notes because the override was never installed
(`ns-builtin-override`).

### 10d. The classes, the census's method, the reducer

The classes (`tools/rosetta-corpus --corpus cpand classify`, over the 184 differing files): SILENT 1, LOUD 124,
NOT-SUPPORTED 2, DROPPED 8, MODULE-MISSING 19, NOTICE 2, TIMEOUT 22, EXHAUSTED 6.  The verdicts: DIFF 162, TIMEOUT 22,
RC 0.  **How the census read them** (light, capped, confined probes only, one at a time, during another batch's
exclusive soak hour; `scratch/s551f/`): each file's first complaint; an `Attempt to reload X aborted` chain (124 LOUD
files hold many: a module's failure is swallowed by an eval and the NEXT `require` of it reports only the reload)
followed by a `require` probe of the distribution's closure, one module at a time, down to the first real error
(`descend.sh`); then the cause reproduced by a program of the census's own (`repro/r1` .. `r32`, none of a
distribution's text), probed perl vs PCL, and the reproducer written into the cause's task.  Two files needed more:
Log-Procmail's TIMEOUT (a scratch copy of the distribution with trace lines in its module, run confined and never
committed: the loop was the reader's `while (<$fh>)` under a statement-modifier `for`; one line rewritten as a block
`for my $k (...)` passed all 63 rows, and `PCL_OPT=-raw-topic` named the lever, #6641), and Barcode-DataMatrix's two
BASE256 rows (found by reading the encoder, #6640).  **The tool's reducer ran on ONE file** (`--corpus cpand reduce`,
Barcode-DataMatrix `t/01-encoding.t`, the only file no probe had explained when its leg was queued): it reached its
budget -- 9 PCL runs of about 65 s, 601 s, 16 lines to 16, nothing removed, since every try re-runs a 1,000-line
encoder -- and the cause was found by reading meanwhile; the same leg's four other files had been explained by
probes before their turn, so the reducer was stopped there.  **This departs from the brief's "every differing
distribution REDUCED (the tool's reducer)"**: the census reduced by hand, a reproducer of its own of at most 15
lines per cause, smaller than the reducer's output and free of any distribution's text, and kept the reducer for
the file a probe could not explain (flagged in the batch's report).

### 10e. The census: the causes, by distributions broken (`baselines/cpand-causes.tsv`)

A row is keyed on its file's FIRST cause (the first failure in load order; what stands behind it is named in the task
when a probe showed it).  Origins: (e) in the task store before this run, (f) listed not supported, (g) new
(#6620-#6647, each with a reproducer of the census's own; #6631, #6633 and #6643-#6647 key no row: a NOTICE, and
causes found BEHIND a row's first cause).  A distribution with several causes counts under each.  The last numeric
column and the one after it are the measurement the next fix briefs are ordered by -- read the paragraph under the
table.

| cause | label | distributions | files | of them only this cause | identical if it alone were fixed | origin |
|---|---|---:|---:|---:|---|---|
| #6634 | loud (ordinary) | 16 | 45 | 12 | 1 of 16 (stand-in) | g |
| #6635 | loud (ordinary) | 9 | 26 | 7 | 0 of 9 (stand-in) | g |
| #6623 | loud (ordinary) | 5 | 5 | 1 | 0 of 5 (stand-in) | g |
| #6621 | loud (ordinary) | 3 | 5 | 2 | 1 of 3 (stand-in) | g |
| #6630 | loud (rare) | 2 | 21 | 2 | <= 2 (read) | g |
| #6622 | loud (ordinary) | 2 | 5 | 1 | 1 of 2 (stand-in 1, read 1) | g |
| #6620 | silent wrong (ordinary) | 2 | 4 | 2 | 2 of 2 (stand-in) | g |
| NS:ns-builtin-override | listed | 2 | 3 | 2 | <= 2 (read) | f |
| NS:ns-source-filters | listed | 1 | 18 | 0 | 0 (read) | f |
| #6642 | loud (ordinary) | 1 | 6 | 1 | <= 1 (read) | g |
| #6625 | silent wrong (rare) | 1 | 5 | 1 | <= 1 (read) | g |
| NS:ns-xs | listed | 1 | 5 | 1 | <= 1 (read) | f |
| #495 | - | 1 | 3 | 0 | 0 (read) | e |
| #6627 | loud (ordinary) | 1 | 3 | 0 | 0 (read) | g |
| NS:ns-form-above-64k | listed | 1 | 3 | 0 | 0 (read) | f |
| NS:ns-regex-recursion | listed | 1 | 3 | 1 | <= 1 (read) | f |
| #6624 | loud (ordinary) | 1 | 2 | 1 | <= 1 (read) | g |
| #6629 | loud (rare) | 1 | 2 | 1 | <= 1 (read) | g |
| #6637 | silent wrong (rare) | 1 | 2 | 1 | <= 1 (read) | g |
| NS:ns-indirect-object-scalar | listed | 1 | 2 | 0 | 0 (read) | f |
| NS:ns-live-stash-hashes | listed | 1 | 2 | 1 | <= 1 (read) | f |
| #5101 | - | 1 | 1 | 1 | <= 1 (read) | e |
| #6308 | (ordinary) | 1 | 1 | 1 | <= 1 (read) | e |
| #6626 | loud (ordinary) | 1 | 1 | 0 | 0 (read) | g |
| #6628 | loud (rare) | 1 | 1 | 0 | 0 (read) | g |
| #6632 | silent wrong (rare) | 1 | 1 | 1 | <= 1 (read) | g |
| #6636 | loud (ordinary) | 1 | 1 | 0 | 0 (read) | g |
| #6638 | silent wrong (ordinary) | 1 | 1 | 0 | 0 (read) | g |
| #6639 | silent wrong (rare) | 1 | 1 | 0 | 0 (read) | g |
| #6640 | silent wrong (rare) | 1 | 1 | 1 | <= 1 (read) | g |
| #6641 | silent wrong (ordinary) | 1 | 1 | 1 | 1 of 1 (stand-in) | g |
| NS:ns-destroy-gc | listed | 1 | 1 | 0 | 0 (read) | f |
| NS:ns-given-when | listed | 1 | 1 | 1 | <= 1 (read) | f |
| NS:ns-invalid-perl | listed | 1 | 1 | 1 | <= 1 (read) | f |
| NS:ns-mro | listed | 1 | 1 | 1 | <= 1 (read) | f |

**IDENTICAL IF IT ALONE WERE FIXED** (the reviewing session's question, s552: this number, not the row count, orders
the next fix briefs).  Measured where a STAND-IN was cheap: every file of the cause's distributions run again (the
same confined one-file runs, `tools/rosetta-corpus --corpus cpand run --outdir NEW --pcl "pcl -I<stand-in> ..." DIST
...`), with a stand-in on PCL's side only -- a plain-Perl substitute of the missing core module, or a copy of the
culprit module changed at its one spelling, put on `-I` (the `--pcl` switches come before the closure's `-I` in the
command); perl's side is the corpus's expectation.  A stand-in is not a fix (a plain hash for a field hash, the
identity for a normalization): it shows how far the files get with that one cause out of the way.  A file that then
runs on to its next cause still differs, so the number is small where a load chain is long.  Where no stand-in was
cheap the number is READ: the distributions whose every differing row is that cause (an upper bound; the files'
next cause unknown).  The stand-ins and runs: `scratch/s551f/standin/`, `legs/standin.sh` and `legs/standin2.sh`
(logs `logs/standin-leg.log`, `logs/standin2-leg.log`), never committed.

**The single causes, measured**: #6620 alone makes both its distributions identical (Crypt-XkcdPassword,
String-Sections: 6 of 6 files); #6641 its one (Log-Procmail: the test's one statement-modifier `for` rewritten as a
block `for my $k`, in a scratch copy -- STDOUT identical, 63 rows); #6621 one of three (BioUtil; SVN-ACL and YAML then
stop at YAML::Mo's `has`, undefined when YAML.pm calls it -- the next layer, not explained; YAML's other 18 files stand
behind the source filter); #6622 one of two (Freecell-App; MooX-Emulate also holds #6634 rows); **#6634 alone one of
16** (HealthCheck-Parallel; files 3 -> 4); **#6635 alone none of 9** (files 2 -> 2); #6623 alone none of 5 (its four
`00-report-prereqs` files become identical, files 0 -> 4, but each of their distributions has another cause, and
Test-CheckDeps's own file then stops at Test::Builder's `todo_start`, #4886).

**What stands behind the two heads: LOAD CHAINS**, each layer found by a confined probe with the layers above it stood
in:
- **namespace::clean / namespace::autoclean** (12 of #6634's 16 distributions): #6634 (Hash::Util::FieldHash) ->
  **#6643** (Sub::Exporter::Progressive does not transpile: its import installs an anonymous sub that re-declares
  `my (..., @args)`; the one-line form `my @a = (1); my @r = map { my @a = ($_, $_); scalar @a } 1 .. 2;` fails the
  same way) -> **#6644** (B::Hooks::EndOfScope declares its export with `use Sub::Exporter::Progressive VERSION -setup
  => {...}`, and PCL hands the version to import: nothing is exported; SILENT in general) -> **#6600** (the s552a
  batch's task: `goto &f` from an anonymous sub leaves `caller` at that sub's package, so Sub::Exporter::Progressive's
  hand-over to Exporter's import exports into its own package -- filed there as rare, ORDINARY here) -> #6622
  (Package::Stash::PP's tail value) -> `ns-live-stash-hashes` (Package::Stash::PP aliases a stash through a glob;
  stood in by its own pre-5.13 symbolic-glob path) -> **#6645** (namespace::clean's `on_scope_end { ... }` block
  calls: the `(&)` prototype arrives at BEGIN through Module::Implementation, `ns-begin-installed-parse`; a facts
  overlay is the fix) -> namespace::clean loads.  It then does not clean at the end of the scope (the PP
  implementation needs the field hash's entry freed with `%^H`; the plain-hash stand-in never frees it), so a test
  that checks that an imported function is gone would still differ.  The seven stood in together (run EOS, taken by s552d: confined,
  on `d2b5f0da`, each stand-in proven loaded from its directory first): **3 of 12 distributions identical, files 28 of
  46** (M 3 of 10, O 0 of 2; MooX-Emulate-Class-Accessor-Fast, Text-Graph, WWW-OpenBao; 5 files TIMEOUT on a box at
  load 7-8).  s552c's first run of EOS (0 of 12, files 1 of 46) is VOID: the confinement did not show its stand-in
  directories, so it measured the bare chain (#6700, refused by the tool since s552d).
- **Mojolicious** (#6635's 9, and 3 of #6634's through Mojo::DynamicMethods): #6635 (Socket's names) -> #6634
  (Mojo::DynamicMethods) -> **#6646** (core IO::Socket::IP imports POSIX's `dup2`, left out by ns-posix) -> **#6647**
  (Mojo::Util loads core Unicode::Normalize: XS, no build; SBCL has the four normalizations).  Runs AB (FieldHash +
  Socket) and ABD (+ a `dup2` that loads): none of 11; every Mojolicious file of ABD stops at Unicode::Normalize.
  Both chains stood in, with an identity Unicode::Normalize (run ALL, the 24 distributions of #6634 and #6635;
  taken by s552d with run EOS): **6 of 24 distributions identical, files 38 of 83** (M 4 of 13, O 2 of 11; the three
  of EOS and CGI-Cookie-Splitter, HealthCheck-Parallel, Mojo-DOM-Role-Style).  No Mojolicious application loads yet:
  past the four stand-ins, Mojo::Loader / Mojo::Reactor::Poll die on the #2610 detector (Mojo::Util's imports, which
  `--ask-perl-about-imports` may read), Mojo-OBS-Client halts the Lisp image (`Thread local storage exhausted`), and
  six files TIMEOUT -- s552d's walk (10g) names each layer.

### 10f. What the fourth kind says, and THE HEAD

**Against kind 3.**  Kind 3 drew distributions that need NOTHING but core perl; its first run read 63 of 136 (46.3 %;
files 58.6 %), and four fix batches later 105 of 135 (77.8 %, ceiling near 85 %).  The fourth kind lets the closure
in, and starts six points lower (40.4 %; files 50.5 %).  The difference is not the language: kind 3's head was PCL's
own Test::More (#6140, gone since s548c -- no file of this run differs by a TAP comment line alone), while this head
is **the core-module surface a dependency stack needs at load** -- Hash::Util::FieldHash, Socket, POSIX's `dup2`,
Unicode::Normalize, all core, all XS or absent in PCL -- and **compiler causes met only inside such stacks**:
Sub::Exporter::Progressive's array shadow (#6643), the version before `-setup` (#6644), the anonymous goto (#6600),
Package::Stash::PP's tail and stash alias (#6622, ns-live-stash-hashes), Moo's generated checks (#6620 silent, #6642
the heap).  Kind 3 could not see them: a closure is where namespace::clean and Mojolicious live.

**The strata say the same**: M (the closure holds Moo) 10 of 34, O 28 of 60.  Moo itself loads; what fails is what Moo
users also load (namespace::autoclean, Type::Tiny #6624) and Moo's generated code under PCL (#6620, #6642).

**Silent wrongs**: the classifier's first complaint named ONE file SILENT; the census filed NINE silent causes, found
behind louder first complaints -- ordinary #6620 #6638 #6641 #6644, rare #6625 #6632 #6637 #6639 #6640 -- and met a
tenth (#6600, ordinary here).  A census that stopped at the class would have missed all of them but one file.

**THE HEAD for the next fix briefs, by the number that orders them** (identical if fixed alone, measured; a chain counts
as one brief when no single member moves a distribution):
1. **#6620** (silent, ordinary: `local @_ = ($ref)` flattens; Moo's isa / coerce checks): 2 of 2 alone, one lowering.
   With it the other ordinary compiler causes of this sample: #6641 (silent: the raw-topic licence, 1 of 1 alone);
   #6644 (silent: the version before `-word`) and #6643 (the array / hash seam shadow -- a one-line program fails),
   which key no row (both stand behind #6634) but are ordinary in themselves; #6638 (silent: the utf8 pragma turned on
   by an import; 0 of 1 alone -- its distribution's other file is ns-destroy-gc); #6621 + #6623 (the bareword rule
   does not read source position; 1 of 3 and 0 of 5 alone, 10 file rows together).
2. **The namespace::clean chain** as one brief: #6634 + #6643 + #6644 + #6600 + #6622 + #6645 and a decision on
   ns-live-stash-hashes for Package::Stash::PP -- the count with the seven stood in **3 of 12** (run EOS; #6634 alone: 1 of 16).
3. **The Mojolicious chain** as one brief: #6635 + #6646 + #6647 (+ #6634 for Mojo::DynamicMethods) -- the count
   with both chains stood in **6 of 24** (run ALL, 3 more than EOS; #6635 alone: 0 of 9; no Mojolicious application
   loads yet -- 10e).
Proposed next fix brief: (1), the compiler causes, because each is ordinary, four are silent, and #6620 alone moves
two distributions (the reviewing session wrote it as s552b: #6620 #6641 #6644 #6638 #6643); then (2) and (3), each a
module-surface batch whose stand-ins here are the acceptance probe.

**Flags.** The census reduced by hand and kept the tool's reducer for a file no probe explained (10d). The run copies
a distribution per test file and the module cache is keyed by path, so a distribution's own modules compile for every
file (a harness property, written into #6630; it turns a big own module into a TIMEOUT per file). 149 files load
optional XS from perl's site_perl outside the closure (10b's audit); a module that tries XS first and falls back to
PP takes the PP path under PCL either way, so the verdicts stand, but perl's side may run the XS path.

### 10g. s552d: the Mojolicious walk, layer by layer (2026-12-19)

After its fixes (Socket's names #6635, the socket numbers #6701, `dup2` #6646, Unicode::Normalize #6647), batch
s552d walked Mojolicious 9.54 (the sample's version, from its closure), one module at a time.  It used eleven
programs of its own (`scratch/s552d/m4/NN-*.pl`):
- a class with `has`; five Mojo::Util functions; a DOM query; a JSON round trip; a URL taken apart; a template;
- three IOLoop timer ticks; a UserAgent transaction against an embedded app;
- a Mojolicious route; a Lite app with two routes;
- a Test::Mojo GET of a Lite app's text route and its JSON route (`get_ok`, `status_is`, `content_is`,
  `json_is`).

Each program ran under perl and under PCL, CONFINED.  s551f's Hash::Util::FieldHash stand-in was on PCL's `-I`,
because s552c's real shim was not merged when the walk ran.  A layer the walk did not fix was STOOD IN (a scratch
copy of the one Mojolicious file, an environment variable, or a module on `-M`; never in the repository), and the
walk went on.  A row's last column names every stand-in it needed: **the follow-up batch has to remove the layers
in this order.**  After the reviewing session's ruling (rows 13-14), no further layer was fixed here: the later
ones are filed and stood in.

| step | program (module) | first failure, by mechanism | task | fixed here / filed / listed | stand-ins needed to reach it |
|---|---|---|---|---|---|
| 0 | every Mojo module | Socket's names; IO::Socket::IP's `dup2`; Mojo::Util's Unicode::Normalize; Mojo::DynamicMethods' Hash::Util::FieldHash | #6635 #6646 #6647; #6634 | the first three **fixed here**; FieldHash is s552c's | FieldHash (fh) |
| 1 | 01 Mojo::Base, 03 Mojo::DOM, 05 Mojo::URL, 06 Mojo::Template | none: identical | -- | -- | fh |
| 2 | 02 Mojo::Util | stdout identical; stderr carries a #2610 detector line (`b64_encode` and the other names Mojo::Util installs at run time with `monkey_patch`; 17 such lines by step 15) | #2610 | listed (the announce; `pcl --ask-perl-about-imports` may answer it, s552a) | fh |
| 3 | 04 Mojo::JSON | `(local $DEPTH = $DEPTH + 1) > MAX_DEPTH`: a value-position `local` whose right side reads its target is refused (#3370's guard), so every decode of an object or array dies | #6706 | filed (ordinary by reach) | fh |
| 4 | 07 Mojo::IOLoop | "Undefined subroutine &Mojo::Reactor::EV::new": `Mojo::Reactor::EV->can('new')` AUTO-REQUIRES the class (p-method-call's run-time require) and so picks an EV reactor that cannot load | #6485 | filed (ordinary by reach; the auto-require measurement is in the task) | fh, #6706 (JSON copy) |
| 5 | 07 Mojo::IOLoop | stdout identical, but the loop takes 379-654 s: `$min - steady_time` reads `steady_time` (installed by `monkey_patch`) as a STRING, so every timeout is the process's age | #6695 | filed (s552c's member) | fh, #6706, #6485 (`MOJO_REACTOR=Mojo::Reactor::Poll`) |
| 6 | 08 Mojo::UserAgent | as 4 and 5 | #6485 #6695 | -- | as 5 |
| 7 | 09 Mojolicious, 10 Lite, 11 Test::Mojo | "Can't locate object method "" via package "Mojolicious"" at Mojo/DynamicMethods.pm line 17: `can` with a QUALIFIED name (`UNIVERSAL::can($class, 'SUPER::can')`) looks the name up literally | #334 | filed (ordinary by reach) | fh, #6706, #6485 |
| 8 | 09, 10, 11 | "Thread local storage exhausted": the image halts at ~3,530 package variables | #6704 | filed (s552e's) | + #334 (a Mojo/DynamicMethods.pm copy) |
| 9 | 09, 10, 11 | "Can't locate object method "method" via package "next"": Mojo::Base's `weak => 1` attributes call `shift->next::method(@_)` from a set_subname'd ANONYMOUS `new` | #6709 | filed (ns-mro "until needed": now IN, by ruling) | + #6704 (`--tls-limit 16384` RAISED BY HAND through a PATH wrapper, for the measurement only) |
| 10 | 09 Mojolicious, 10 Lite | none: stdout and exit status identical (stderr: the #2610 lines of step 2) | -- | -- | + #6709 (a next::method written from perl's rule, on `-M`; plus one `caller(0)` line in a Mojo/Base.pm copy, which makes the anonymous sub a frame) |
| 11 | 11 Test::Mojo | "IO::Handle::blocking is not implemented under PCL (no fcntl)" at Mojo/IOLoop/Server.pm line 74 | #2011 | **fixed here** (`builtin::blocking`; non-blocking `sysread` answers EAGAIN) | as 10 |
| 12 | 11 | the loop hangs: every `next_tick` waits the process's age (step 5's cause) | #6695 | filed (s552c's) | as 10 |
| 13 | 11 | "Undefined subroutine &Mojo::IOLoop::TLS" at Server.pm line 77: `Mojo::IOLoop::TLS->can_tls` compiles as a CALL of `&Mojo::IOLoop::TLS`, because the module's own `use constant TLS` (an empty prototype named like its package's last part) is found for the class name | #6707 | filed (ordinary by reach) | + #6695 (`steady_time()` in a Mojo/Reactor/Poll.pm copy) |
| 14 | 11 | "Undefined subroutine &IO::Poll::POLLIN": IO::Poll's XS half (the `POLL*` bits, `_poll`) was missing | -- | **fixed here** (lib/IO.pm + `builtin::poll`) | + #6707 (`Mojo::IOLoop::TLS::->` in Server.pm and Client.pm copies) |
| 15 | 11 | THE REQUEST RUNS, then `ok 1` with no name and "invalid number of arguments: 1" in the harness: `Test::More->can($name)->(@args)` hands the array UNFLATTENED to the harness's native functions -- a FAILING test PASSES this way | #6708 | filed (SILENT WRONG, high) | as 14 |
| 16 | 11 | 5 of 6 pass; `json_is('/a/1')` gets undef: GET /j is answered by the "/" route, because `${^POSTMATCH}` is EMPTY under PCL and Mojolicious::Routes::Pattern consumes the whole path with it | #1718 | filed (now ordinary by reach: a SILENT misroute) | + #6708 (an `&Test::More::NAME(@args)` call in a Test/Mojo.pm copy) |
| 17 | 11, on the FIRST run after a module's fasl is rebuilt | "Inconsistent hierarchy during C3 merge of 'Mojolicious::Routes::Route'": the compile pass and the load both run the module's `use` lines, so Mojo::Base `-base` and Mojo::DynamicMethods `-dispatch` each edit `@ISA` twice; the death comes through step 10's stand-in (mro::get_linear_isa) | #6710 | filed (#6690's first-run family) | + #1718 (`substr($$pathref, $+[0])` in a Mojolicious/Routes/Pattern.pm copy) |
| **END** | 11 Test::Mojo | **none: `ok 1 - GET /` .. `ok 6`, `1..6`, exit 0, as under perl** | -- | -- | all of the above, on a second (warm) run |

**THE END STATE (run 5, all stand-ins, a warm cache):** all eleven programs have perl's stdout and exit status.
Their only stderr is the #2610 detector lines: 0, 1, 0, 0, 0, 0, 2, 14, 17, 17, 17 for programs 01-11.  With
#6695 stood in, 07 Mojo::IOLoop takes 5 s (it took 379-654 s).  The order in which the layers must fall for a
Mojolicious application to run without stand-ins:
- FieldHash (s552c);
- #6706, #6485, #334;
- #6704 (s552e);
- #6709 (next::method and the anonymous frame);
- #6695 (s552c);
- #6707;
- #6708 and #1718, the two SILENT ones;
- #6710 (first run only).

Steps 1-10 were reached on the rebased tree (928daf3d).  Steps 9 and later ran with the TLS limit raised by hand.
The compile time of a cold module cache is large: about 150 Mojolicious files compile in two to three runs of
110 s each.

**THE WALK RE-TAKEN on the tree rebased on MAIN-READY-152 (s552c's must-win Hash::Util::FieldHash, B::Hooks::EndOfScope
and Package::Stash::PP merged; 2026-12-19, `scratch/s552d/m4/walk5.sh`).**
- With every stand-in of run 5 except s551f's FieldHash, all eleven programs have perl's stdout and exit status,
  on the warm run and on the measured one.  s552c's shim takes the stand-in's place.
- With NO stand-in at all, 01 02 03 05 06 are identical.  The others fail as follows:
  - 04 Mojo::JSON stops at #6706.
  - 07 Mojo::IOLoop stops at #6485 ("Undefined subroutine &Mojo::Reactor::EV::new").
  - 08 Mojo::UserAgent stops at 07's failure, through "Attempt to reload Mojo/IOLoop.pm".
  - 09, 10 and 11 stop at #334 ("Can't locate object method "" via package "Mojolicious"").
- **THE WALK'S HEAD IS NOW #6706, #6485 and #334**: the brief after s552d.  #6704 (s552e) is not reached without
  stand-ins, because #334 stops the load first.  The rest of the order stands: #6709, #2610 (below), #6707, #6708 and #1718 (the two silent ones),
  #6710.
- **STEP 12 RE-CHECKED without its Poll.pm stand-in** (#6695 merged with s552c).  07 Mojo::IOLoop is identical in 4 s:
  `$min - steady_time` now calls.  11 Test::Mojo fails all six (`# Connect timeout`).  The cause is Mojo/Reactor/Poll.pm lines 14
  and 135, `steady_time + $after`.  Mojo::Util installs `steady_time` with an EMPTY prototype through `monkey_patch` at
  run time.  The static parse cannot know that prototype, so it reads a list-operator call that takes `+$after` as its
  argument, and every timer's deadline is "now".  This is #2610, announced on stderr ("installed a sub with
  prototype () (the parse gave that call arguments").  So the stand-in stays, keyed #2610 now, not #6695.
  Whether the opt-in `pcl --ask-perl-about-imports` (s552a) answers it was not measured: its first run recompiles
  every module and timed out at 110 s.  The probe was stopped to keep the box free for the exclusive leg.

**THE WALK RE-TAKEN on the s552h tree (2026-12-22/23, v2-21100; `scratch/s552h/walk`).**  With stand-ins for #6706 and #6707 only,
programs 01-10 have perl's stdout and exit status: #6485, #334, #6709 and #6708 are gone from the list.  Program 11 (Test::Mojo) stops at
the Poll.pm layer above ("Connect timeout", now #6849); with `pcl --ask-perl-about-imports` it answers 5 of its 6 assertions
(first run 823 s on a loaded box, second 19 s), the sixth being #1718.  On MAIN-READY-158 + the batch
(v2-21250) programs 07-10 are perl's with NO stand-in; 11 stops at Server.pm line 77 again (#6850: the unit also uses the PARENT
package Mojo::IOLoop, whose facts hold the constant).  THE HEAD IS NOW #6850, then #6849.

**THE WHOLE CPAN-D RUN on the s552d tree (2026-12-19 18:15-19:13, exclusive, confined; 01c26190 = MAIN-READY-152 +
the batch, v2-20700; `scratch/s552d/excl/cpand.log`): `CPAN-D: 49 of 94 distributions identical to perl (52.1 %)`,
`files: 230 of 372`** (BEFORE 49 / 227).
- FIXED 5: Mojo-DOM-Role-Style's four files (the distribution is now identical) and Mojolicious-Plugin-Fondation
  13-merge.  All five were keyed #6635 (Socket's names).
- The other 27 rows keyed #6635 now stop at the walk's head, read from each file's first error: #6485 in 20 files
  (Mojo::Loader's `->can('new')` loads Mojo::Reactor::EV, so the reactor is EV) and #334 in 5.  One stops at #6704
  (Mojo-OBS-Client) and one at ns-class-syntax (Struct::Dumb's `class`, under Mojo-DB-Results-Role-Struct).  No
  distribution of the Mojolicious chain beyond Mojo-DOM-Role-Style becomes identical until #6485 and #334 are fixed.
- NEW 2.  Mooish-Base base.t fails only on the run that first BUILDS Types/Common.pm, and this run was one: a new
  runtime rebuilds every fasl.  On an empty cache the first run fails and the second is identical, on the tree and
  on base 22b66e5a alike.  `use Types::Common` alone, on a first run, dies "Coercion Join already exists in this
  library": its `use Type::Library -extends => [...]` import is not idempotent and runs twice on that run (#6710's
  family; the test shows only "Attempt to reload Types/Common.pm").  The row is keyed #6710.  App-supertouch
  00_diag.t was a TIMEOUT and is identical in two one-file runs.  Mooish-Base fell in the run, so the distribution
  count did not move; on warm runs it is 50 of 94, files 232.

**Measured again** (the round s555z, 2026-12-25, `0862bb6c9` = the code of MAIN-READY-173, v2-22500; a bounded leg): **CPAN-D 60 of 94 (63.8 %), files 266 of 372** (56 / 259); M 20 of 34, O 40 of 60.  Out: Authorization 01-functional (#7268 through #7011), Fondation error-pages (#7267 through #7423).  HealthCheck-Parallel (26 s in perl), String-Sections 000 and Parallel-Subs timeout.t (it prints elapsed seconds) are identical alone.

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **CPAN-D 67 of 94 (71.3 %), files 279 of 372** (60 / 266); M 24 of 34, O 43 of 60; 70 with the files that timed out run again.  No row moved.

### 10h. The fresh draw (CPAN-D2, s555d, 2026-12-24 / 25)

Kind 4's first sample went from 40.4 % to 59.6 % under fix batches made from its own census.  This is the first run, by the
same rule, of distributions nobody has read.  `tools/rosetta-corpus --corpus cpandb`.

**The rule as applied** (`briefs-and-rules-for-claude-subagents/s555/s555d-prompt.md`): 10a with its two ruled readings, except:

* the order's part is **B1 (first hex digit 8-b)**, whose first 1,500 positions the CPAN-R2 walk (9l) had read: its journal
  gives their candidates (`non-core-dep`), and its frame is the frame.  Half A is not walked again; B2 (c-f) is not touched;
* refused by name besides 10a's: every CPAN-R and CPAN-R2 member, and `seen-as-dep`: every distribution the CPAN-D or
  CPAN-X manifest lists as a dependency (483 names).

The descriptor `cpandb` is `cpand`'s with its walk, its refusals and its tarball stores; no part of the recipe is copied.

**The build** (perl only, confined; 1,375 dependency tarballs fetched one request at a time.  The s555c and s555x draws fetched
from the same mirror the same day):

| step | count |
|---|---:|
| positions walked (the bound ended it) | 4,000 of 10,696 |
| candidates (`non-core-dep`) | 2,479 |
| refused by name: board / CPAN-R member / seen-as-dep | 6 / 0 / 29 |
| refused by the closure: xs-dep / needs-build / unresolved / no-meta / perl-version | 1,833 / 85 / 74 / 11 / 2 |
| clean closures holding Moo: admitted / author-cap / perl-fails | **33** / 1 / 1 |
| other clean closures: admitted / perl-fails / skip-all / author-cap, nondeterministic, timeout | **60** / 4 / 2 / 1 each |
| N / test files / authors | **93 / 364 / 84** |

**M is 33, short of 60** (the first sample: 34): one candidate in 71 has a clean closure with Moo.  O filled at position 717.
147 dependency distributions, 74 of them also in the first sample's closures.  **43 of the 93 closures hold no distribution the
first sample's closures did not**, 32 hold some, 18 share none: a fresh draw of distributions, half a fresh draw of code.

**The road map**: the modules whose absence as pure Perl refuses the most closures: Moose 255, LWP::UserAgent 171, DateTime 108,
DBI 100, List::MoreUtils 69, HTTP::Request 59, Template 57, HTTP::Request::Common 56, DBD::SQLite 50, LWP::Protocol::https 47.
The XS distributions met first on the way: Clone 1,003, HTML-Parser 674, Params-SomeUtil 587, Params-Util 475, Package-Stash-XS
381, Class-Load-XS 380, Moose 380, Params-Validate 358, DateTime 292, List-MoreUtils-XS 241, DBI 233, Net-SSLeay 215.

**THE NUMBER** (one confined run, `--jobs 2`, 2026-12-24 23:18 - 00:22, on 707b3f7e8 = the code of MAIN-READY-166, v2-21900):

    CPAN-D2: 55 of 93 distributions identical to perl (59.1 %) -- 707b3f7e8 gen v2-21900
    files: 233 of 364
    drifted: 0 files of 0 distributions left F, 0 distributions (every file drifted) left N
    M: 20 of 33
    O: 35 of 60

**The reading, by the table fixed before the run** (55 % or more: the fixes carry): **the fixes CARRY to closures they were not
made from, and the first sample's 59.6 % is a fair description of a distribution of this kind nobody has read.**  Per stratum,
M 60.6 % and O 58.3 %: both over the line.  95 % intervals (Wilson): all 49 - 69 %, M 44 - 75 %, O 46 - 70 %, so the lower
half of every interval lies below the line.  The first sample's own first run was 40.4 %.

**The 18 timeouts, once more alone** (the number stays as printed): 10-nodes.t of Text-Nunjucks identical to perl; its
10-runtime.t and Net-ACME's Net-ACME-Crypt.t end and differ; 15 time out again.

**The census** (`baselines/cpandb-causes.tsv`: 131 differing files, 130 rows).  Each failing distribution by the origin of the
first cause of its first differing file, beside the same split of the first sample's first census (`85bb51868`):

| origin | CPAN-D2, 38 failing | | CPAN-D's first census, 56 failing | |
|---|---:|---:|---:|---:|
| open-key | 5 | 13 % | 2 | 4 % |
| fixed-key | 0 | 0 % | 0 | 0 % |
| listed | 18 | 47 % | 8 | 14 % |
| new | 15 | 39 % | 46 | 82 % |
| harness | 0 | 0 % | 0 | 0 % |

**No closed task's symptom came back.**  15 distributions fail by 15 different new causes; the first sample's 46 fell to 19
causes, three of which held 26.  The head is gone and a flat tail is left: a fix batch over it gains about one distribution
per cause.  47 % fail by what PCL has decided not to do, `ns-destroy-gc` first (5).

**The causes** (distributions whose first cause it is; `+` also met behind another cause or in a later file):

| key | distributions | what |
|---|---:|---|
| ns-destroy-gc | 5 + 1 | File-Set-Writer, Lock-Socket, Sub-Override, Test-MethodFixtures, Test-SharedObject |
| ns-escaping-filehandle | 2 | Data-Resolver, PHP-Session |
| ns-b, ns-begin-installed-parse | 2 each | B::Deparse; imports that code builds at BEGIN time |
| #6696 | 2 | Test::Differences does not find Test::Builder in `%INC` |
| **#7422** | 1 + 1 | `is_deeply { f() }, {...}` without parentheses flattens the hash (silent) |
| **#7424** | 1 + 1 | no File::Spec::Unix behind PCL's File::Spec; core Module::Load::Conditional dies |
| **#7421** | 1 | `($ref) x N` turns the reference into text (silent) |
| **#7420** | 0 + 1 | a write through `$_[N]` is lost when the call stands in `eval { }` or a closure (silent) |
| #7423 #7425 #7426 #7427 #7428 #7431 | 1 each | ordinary: a class name taken for main's sub; a module refused; one-argument `isa`; IO::Socket::UNIX; an indirect-object call; `use M VERSION -word` |
| #7429 #7430 #7432 #7433 | 1 each | rare |
| #7440 #7442 | 1 each | filed the same day by the CPAN-X2 census |
| other listed ids, #6260 #6642 #7011 | 1 each | see the table |

Method: the tool's reducer was not run; every failing distribution was reduced by hand to a program of our own, as in 10d.  Read in the
source and not probed: Data-Resolver's handle, Text-MicroTemplate-Extended's undeclared variable, Smart-Comments, Petal-Mail and
the other causes that a listed module names itself.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **CPAN-D2 63 of 93 (67.7 %), files 275 of 364** (55 / 233 in 10h); M 24 of 33, O 39 of 60.  New: Collection-Categorized, the regression #7741 of MAIN-READY-176, right again since -185; Beam-Emitter method-modifiers.t at the edge of the heap (#6642, right again since -187).

**Measured again** (the round s556z, 2026-12-27, `33a26b53f` = the code of MAIN-READY-197, v2-25400; bounded or in the exclusive window): **CPAN-D2 66 of 93 (71.0 %), files 300 of 364** (63 / 275); M 24 of 33, O 42 of 60.  Out: Distribution-Cooker (#8055), inside the 60 s now.

### 10i. Draw round 1 of the budget (CPAN-D3, s556r2, 2026-12-27)

The first of the four draw-and-fix rounds `docs/details-plan-s556.md` 9a allows kind 4: by the same rule, distributions nobody has
read, and then two questions the census alone cannot answer: what stands BEHIND a first cause, and how often it is a destructor.
`tools/rosetta-corpus --corpus cpandc`.  Brief: `briefs-and-rules-for-claude-subagents/s556/s556r2-prompt.md`.

**The rule as applied**: 10h's, on the part **B2a (first hex digit c or d)** of the order, whose candidates come from the CPAN-R3
walk's journal; refused by name besides: every CPAN-R, -R2, -R3 member, and every dependency the kind 4 and 5 manifests list.
Digits e and f are not touched.

**The build** (perl only, confined; 913 dependency tarballs fetched one request at a time, while the CPAN-R4 draw fetched from the
same mirror):

| step | count |
|---|---:|
| positions walked (the bound ended it) | 4,000 of 5,287 |
| candidates (`non-core-dep`) | 2,434 |
| refused by name: board / CPAN-R member / seen-as-dep | 0 / 0 / 43 |
| refused by the closure: xs-dep / needs-build / unresolved / no-meta / perl-version | 1,787 / 82 / 82 / 6 / 1 |
| clean closures holding Moo: admitted / author-cap / perl-fails, nondeterministic, skip-all | **31** / 5 / 1 each |
| other clean closures: admitted / perl-fails / skip-all / author-cap / stratum-full | **60** / 8 / 3 / 1 / 322 |
| N / test files / authors | **91 / 280 / 78** |

**M is 31, short of 60**, for the third time.  139 dependency distributions, 69 of them also in the first sample's closures; 46 of the
91 closures hold nothing the earlier closures did not.  **What is left of the frame**: 1,287 positions of c-d and the 5,400 of e-f,
about 1.7 walks of 4,000 (the CPAN-R4 draw has since read 1,500 of e for kind 3); O filled long before the bound (322 more were clean), M never fills.

**The road map**, the modules whose absence as pure Perl refuses the most closures: Moose 238, LWP::UserAgent 158, DateTime 137,
DBI 97, DBD::SQLite 67, HTTP::Request::Common 61, List::MoreUtils 60, HTTP::Request 55, Moose::Role 52, Template 48.

**THE NUMBER** (one confined run, `--jobs 2`, 2026-12-27 05:31 - 06:08, on db3a4ad57 = the code of MAIN-READY-197, v2-25400):

    CPAN-D3: 63 of 90 distributions identical to perl (70.0 %) -- db3a4ad57 gen v2-25400
    files: 212 of 276
    drifted: 4 files of 4 distributions left F, 1 distribution (every file drifted) left N
    M: 26 of 31
    O: 37 of 59

**The reading, by the table fixed before the run** (73 % or more: above the last draw; 58 % or less: below it): 70.0 % is between, so
**the level of a distribution of this kind nobody has read is about two in three, twice measured.**  95 % (Wilson): all 60 - 78 %,
M 67 - 93 %, O 50 - 74 %.  The 4 TIMEOUT files are TIMEOUT alone too.

**The census** (`baselines/cpandc-causes.tsv`, 64 files of 27 distributions), each failing distribution by the origin of the first cause of
its first differing file:

| origin | CPAN-D3, 27 failing | | CPAN-D2, 38 failing | | CPAN-D's first census, 56 failing | |
|---|---:|---:|---:|---:|---:|---:|
| open-key | 4 | 15 % | 5 | 13 % | 2 | 4 % |
| fixed-key | 1 | 4 % | 0 | 0 % | 0 | 0 % |
| listed | 10 | 37 % | 18 | 47 % | 8 | 14 % |
| new | 11 | 41 % | 15 | 39 % | 46 | 82 % |
| harness | 1 | 4 % | 0 | 0 % | 0 | 0 % |

**fixed-key**: App-HL7-Compare, #8658, the symptom of #3397 and #3393 by a path neither reached (a call `X::Y->of` where a sub and a
later loaded package share the name).  Its reproducers print perl's output on MAIN-READY-199 (s556s1), measured after the run.

**No cause is the first one of two distributions except listed ones** (NS:ns-b, NS:ns-source-filters): the tail is flat, as in 10h.

| key | what | silent / loud | distributions |
|---|---|---|---|
| **#8651** | a `my` in a condition whose initialiser reads the outer variable of its name | silent | Path-Class-Each |
| **#8652** | the prototype of an import applied in another package of the file | silent | Throwable-SugarFactory (third file) |
| **#8653** | `caller` names a sub renamed by set_subname by its old name | silent | RxPerl-Mojo |
| **#8654** | a required file without a `package` line lands in main | silent, then loud | Microarray-ExprSet |
| **#8655** | an embedded `my` in the initialiser of a `local` is one cell | silent | CGI-Builder, behind #8656 |
| **#8656** | the prototypes of a module named `IO::...` are never read | silent, then loud | CGI-Builder |
| **#8650** | a module's own `%INC` entry is missing while it loads | silent | none: met by a probe; a duplicate of #8621 (CPAN-R4, the same hour), not counted |
| #8657 #8658 #8659 #8660 #8666 | `throw Class(...)`; above; a `use` inside a `use` argument; a file lexical refused; `use M -word` | loud, ordinary | one each |
| #8661 #8662 #8663 #8665 | a tied %ENV element; $Config{perlpath}; reftype of a blessed substr reference; the pool of rare loud shapes | rare | one each |
| #490 #1457 #2634 #3201 #5643 | open before the run | | one each; #5643 one more behind a cause |
| listed ids | ns-b 2, ns-source-filters 2, ns-warnings 1 + 1, begin-installed-parse, bigint, live-stash-hashes, number-flag, regex-code-blocks | | 1 each |
| HARNESS #8664 | the admission's memory limit kept pandoc from starting, so perl's expectation says skipped | | Text-ANSI-Highlight, whose every row passes |

**NEW ORDINARY SILENT WRONGS: 6 in 90 distributions = 6.7 per 100 (2.5 - 14.5)** (#8651 .. #8656).  CPAN-D2 filed 4 in 93.  Kind 4's
two fresh draws together: 10 in 183 = 5.5 (2.6 - 10.1).

#### The walk with stand-ins (`baselines/cpandc-walk.tsv`)

The failing statement of a distribution was given a small stand-in in an unpacked copy (never in `lib/`, never in PCL) and the
distribution ran again, unrecorded.  **The rule, written before the run**: a failing distribution whose first cause stands in a
dependency or on a task open before the run, those whose culprit the most closures of the five kind 4 / 5 manifests load first; then the
others in the sample's order; twenty in all; to depth 5, to perl's output, or to a layer no small patch stands in for.

| | distributions |
|---|---:|
| chosen | 20 |
| perl's output, all their files | **14** |
| stopped at a layer without a small stand-in, at depth 1 / 2 | 4 / 2 |

Of the 14, **twelve had nothing behind the first cause** and two had one more (CGI-Builder #8655; CXC-Types-Astro-Coords #5643).
Over all 20: 25 layers at depth 1, 5 at depth 2, none at depth 3.  **The causes behind a first cause: 5 meetings, 4 causes, 1 of them new
(#8655), the rest already known** (#5643, and the listed ns-posix twice and ns-warnings).
So a first cause HIDES little here: a distribution that fails is, in this kind, as a rule one cause away from perl.
The caveat: a stand-in changes one statement, not the cause, and the six that stopped may hide more.

#### The DESTROY count

**0 of 90 distributions fail by a destructor that runs too late: 0 of the 27 failing at depth 1, 0 more in any layer of the walk.**
Read, not grepped: every one of the 64 differing files has its failing statement named in the table, and none is a guard, a temporary
file, a count of DESTROY calls or a weak reference.  The question whether a compile-time proof would do or only reference counting
therefore has no case in this draw.  Three facts stand beside it:

* 48 of the 91 closures hold a module with a destructor that does something (Mojolicious, Class::Tiny, Try::Tiny, Type::Tiny,
  Log::Log4perl, ...); 39 of those distributions are perl's to the byte, 9 fail by something else.
* in the failing nine the destructor plays no part in a failing row: the one that would do work, MooX::CaptainHook's, waits for Moose.
* CPAN-D2 had it as the first cause of 5 of 38 (ns-destroy-gc, 10h), so over the two draws it is 5 of 183.  Thirteen of the 27 are unread
  behind their first cause: the six the walk stopped at and the seven beyond its twenty.

### 10j. Draw round 2 of the budget (CPAN-D4, s558r2, 2027-01-02)

The second of the four draw-and-fix rounds `docs/details-plan-s556.md` 9a allows kind 4.  `tools/rosetta-corpus --corpus cpandd`.
Brief: `briefs-and-rules-for-claude-subagents/s558/s558r2-prompt.md`.  The walk with stand-ins is not repeated.

**The rule as applied**: 10h's, on the part **B2b1 (first hex digit e)** of the order: the 1,500 positions the CPAN-R4 walk decided, then
the rest of the part.  Refused by name besides: every CPAN-R, -R2, -R3, -R4 member, and every dependency the kind 4 and 5 manifests list.
Digit f is not touched.

**The build** (perl only, confined; 3,329 dependency tarballs, 428 of them fetched):

| step | count |
|---|---:|
| positions walked (**the part ran out**; the bound is 4,000) | 2,696 |
| candidates (`non-core-dep`) | 1,597 |
| refused by name: board / CPAN-R member / seen-as-dep | 0 / 0 / 26 |
| refused by the closure: xs-dep / needs-build / unresolved / no-meta / dep-fetch | 1,165 / 55 / 52 / 3 / **0** |
| clean closures holding Moo: admitted / author-cap / perl-fails | **27** / 1 / 1 |
| other clean closures: admitted / perl-fails / skip-all / author-cap / stratum-full | **60** / 3 / 1 / 1 / 202 |
| N / test files / authors | **87 / 284 / 81** |

**M is 27, short of 60**, for the fourth time, and here the part itself ended.  156 dependency distributions, 74 of them also in the first
sample's closures.

**The outage** (9o has the same one): in the first walk `cpan.metacpan.org` answered 503 for tarballs outside its cache, and 32 closures
read `dep-fetch`.  The build was stopped, s558r1's second mirror taken over, and the part walked again from position 1 before any PCL run.
Of the 1,308 positions both walks decided **32 changed, and every one of them had been `dep-fetch`** (29 `xs-dep`, 2 `needs-build`,
1 `stratum-full`); two admitted distributions kept their verdict and hold one test file fewer (`nondeterministic`).

**What is left of the frame**: digit f's 2,704 positions (CPAN-R5 has walked 1,500 of them for kind 3), then the 1,287 of c-d behind
CPAN-D3's bound.  One round of this size reads one of them; O fills in either, M in neither.

**The road map**, the modules whose absence as pure Perl refuses the most closures: Moose 181, LWP::UserAgent 90, DateTime 66, DBI 53,
List::MoreUtils 44, Moose::Role 44, HTTP::Request::Common 39, IO::Socket::SSL 31, DBD::SQLite 30, Template 30.

**THE NUMBER** (one confined run, `--jobs 2`, 2027-01-02 13:40 - 15:08, a bounded leg beside other batches at load 12 - 30; the code of
MAIN-READY-220, generation v2-26800: the term reducer's steps 4 and 5 are in it, the interpolation tail s557u, the import record s557p and
the line register s558a are not), as printed (the sha is the manifest commit before its rebase):

    CPAN-D4: 55 of 85 distributions identical to perl (64.7 %) -- 97e58091b gen v2-26800
    files: 196 of 278
    drifted: 6 files of 3 distributions left F, 2 distributions (every file drifted) left N
    M: 18 of 27
    O: 37 of 58

**The reading, by the table fixed before the run** (75 % or more: the fixes since -197 carry; 60 % or less: a regression, or part e differs):
64.7 % is between, so **the level of a distribution of this kind nobody has read is about 69 %, three times measured.**  95 % (Wilson): all
54 - 74 %, M 48 - 81 %, O 51 - 75 %.

**The load is in the number.**  26 files timed out at 60 s.  One at a time, 12 of them give perl's output, one differs and 13 time out again.
**Eight distributions fail by nothing but ten of those 12 files: with them 63 of 85 (74.1 %)**, still between.  The number stays as printed.  Each
file runs in a tree of its own, so a distribution compiles its own modules once per test file (#6666, #7433).

**The census** (`baselines/cpandd-causes.tsv`, 82 files of 30 distributions, each read from its output and its source), each failing
distribution by the origin of the first cause of its first differing file:

| origin | CPAN-D4, 30 failing | | CPAN-D3, 27 failing | | CPAN-D2, 38 failing | |
|---|---:|---:|---:|---:|---:|---:|
| open-key | 6 | 20 % | 4 | 15 % | 5 | 13 % |
| fixed-key | **0** | 0 % | 1 | 4 % | 0 | 0 % |
| listed | 9 | 30 % | 10 | 37 % | 18 | 47 % |
| new | 6 | 20 % | 11 | 41 % | 15 | 39 % |
| harness (the time limit: the eight above and MooX-PluginKit) | 9 | 30 % | 1 | 4 % | 0 | 0 % |

**NEW ORDINARY SILENT WRONGS: 1 in 85 distributions = 1.2 per 100 (0.03 - 6.6)** (#9431).  CPAN-D2 filed 4 in 93, CPAN-D3 6 in 90.  Kind 4's three
fresh draws together: 11 in 268 = 4.1 (2.1 - 7.3).

**THE HEAD** (distributions broken; o = ordinary, r = rare; s = silent, l = loud):

| breaks | cause | key | |
|---:|---|---|---|
| 2 | `$r++ while ($n >>= 1)`: an assignment in parentheses as a condition dies "Modification of a read-only value" | **#9430** | o l |
| 1 | in a sub whose signature has a default, a closure's `return $x` gives the OUTER `$x` | **#9431** | **o s** |
| 1 | `defined &$g`, $g a reference to a glob, dies | **#9432** | o l |
| 1 | `use base` in a class with an `isa` of its own (11 files): a sub not yet defined hides the parent's | **#9433** | o l |
| 1 | `%constant::declared` is empty | #9434 | r s |
| 1 | an Exporter::Tiny tag that names other tags | #9435 | r l |
| 2 | each: a block prototype installed by running code; Safe, that is Opcode (XS) | listed | |
| 1 | each: a destructor; Test::Tester's depth; a file read back before its writer is closed; POSIX::pause; regex recursion; `\p{Line_Break=...}` | listed | |
| 1 | each, open before the run: #8830 #9340 #9083 (o s, o s, r s), #7432 (r s), #6710 #6308 (o l), #1924 #7433 (r l) | | |

#9430 and #9431 belong to variable binding and the raw-slot verdict (#7302, #8980), #9435 and the two prototypes to the import record (#7300);
bareword (#7073), place (#7072) and the term reducer (#7670) own none.  #7432 (`map $$_, 1..$#+`, Pegex's parser) was met in CPAN-D2 too: it
is the one rare silent cause two draws of this kind share.
Since the run: #9340 (s558a) and this spelling of #9083 (s557u) are fixed, so Test-SubCalls gives perl`s output on MAIN-READY-222 (one file, by hand); the rows left.

#### The DESTROY count

**1 of 85 distributions fails by a destructor that runs too late, at depth 1**: Mail-DeliveryStatus-BounceParser, 10 of its 12 differing files.
MIME::Parser's header reader puts its end marker into a table it shares with its parent and takes it out in DESTROY, which perl runs at
`$hdr_rdr = undef`.  Here the marker stays, so every later body ends at its first empty line and a multipart message has no parts: a SILENT
wrong of ordinary code, in a module much mail software loads.  Proved: with that one destructor called by hand all ten files are perl's.
A compile-time proof would have to follow the object through two method calls (`spawn` stores the parent in the child, `read_chunk` takes the
child), so in practice **only reference counting answers it**.  One more stands BEHIND a first cause: App-Codeowners' formatters write their
output from DESTROY (behind #8830).
Over the three fresh draws it is **6 of 268** (5 of 93, 0 of 90, 1 of 85).

## 11. The fifth kind: distributions whose closure reaches XS, nothing built (s553x, 2026-12-22)

Kind 4 refused 1,833 of its 2,470 candidates (74 %) as `xs-dep`: a distribution of the closure holds a C file.  That
says what a closure CONTAINS, not what its code NEEDS: many XS distributions carry a plain-Perl half, and many are
required and never used.  **The fifth kind (`cpanx`, CPAN-X) asks perl**: the same closures are unpacked, NOTHING IS
BUILT, and a candidate counts when perl passes its tests without one compiled module beside its own core.

### 11a. The rule (fixed in `briefs-and-rules-for-claude-subagents/s553/s553x-prompt.md` before the walk), as applied

1. **The candidates** are the positions kind 4's journal gives `xs-dep`, in kind 4's order, from its kept tarballs (each
   sha256 checked).  Half A only; a half-B dependency is marked `seen-as-dep` as in 10a.
2. **`xs-dep` is not a refusal**: an XS distribution's `lib/` goes on `@INC` by THE ONE @INC RULE, unbuilt, and the
   manifest's `# closure:` line names it (`xs-unbuilt:`).  Still refused, the first that applies: `unresolved`,
   `dep-fetch`, `dep-unpack`, `inline` (the closure requires an `Inline` module), `perl-source` (a module the index
   gives to perl itself), `needs-build`, `no-meta`, `too-large`, `perl-version` (`@PCLDistPrereq::UNBUILT_REFUSALS`).
   RULED: `needs-build` is not asked of an XS distribution (it puts on `@INC` what it has); a staging of root-layout
   distributions is not built (#6990).
3. **perl decides**: kind 4's admission as written (10a 7).  One admitted file admits the candidate.  When every file is
   refused and the refusal is `perl-fails`, the FIRST failing file's STDERR is read: a loadable object, a loader error or
   a missing `.pm` of an `xs-unbuilt` distribution is `needs-xs`, anything else `perl-fails-other`.
4. **The admission's perl sees no compiled module beside its core.**  This box has eight installed (Clone,
   Params::Util, B::COW, Cpanel::JSON::XS, Template::Stash::XS, Devel::NYTProf, Class::XSAccessor, Test::LeakTrace),
   all in one directory; `PCLConfine::compiled_inc_dirs` finds every `@INC` directory with a non-core `auto/**.so` and
   the confinement mounts an empty directory over it (`--hide-compiled`; admission, drift pass, the reducer's perl).
   The controls: the unpacked Clone alone fails (`Can't locate loadable object for module Clone`); the unpacked
   Params-Util fails without its switch and prints `ok` with `PERL_PARAMS_UTIL_PP=1`.  PCL's side is not hidden and
   cannot admit falsely: PCL loads no shared object of perl's (a confined `require Clone` through PCL loads PCL's own
   `lib/Clone.pm`), and the transpiler's own Clone / Params::Util are the compiler's, not the program's.
5. **The sample**: the first 100 admitted, at most two per author directory over all, or all admitted among the first 600
   candidates; at most 20 files a distribution.  M (the closure holds Moo) is a column, not a stratum.
6. **PCL's side is PCL as it ships**, its `lib/` shims winning where they do today.
7. **A second, perl-only pass** (`tools/rosetta-corpus --corpus cpanx switched`; ruled): the `needs-xs` candidates once
   more with 47 environment switches set, each one a variable a module's own code reads to select its plain-Perl half
   (`baselines/cpanx-switches.tsv`, with file and line, committed before the walk).  Never in the corpus, never in a run.

The tables below are `tools/cpanx-wall.pl`'s, from the walk's journals.

### 11b. THE WALL (perl only, before any PCL run)

The walk ended at the sample size: 100 admitted (255 files, 91 authors, M 10) after **474** of the 1,833 candidates, no
tarball fetched.  **193** of the 474 reached perl; the share is given of both.  The error is one binomial standard error.

| of the candidates walked | n | of 474 walked | of 193 decided | projected on 1,833 |
|---|---:|---:|---:|---:|
| **admitted** (perl passes a test file with nothing compiled) | 100 | 21.1 % +- 1.9 | 51.8 % +- 3.6 | 387 +- 34 |
| **needs-xs** | 51 | 10.8 % +- 1.4 | 26.4 % +- 3.2 | 197 +- 26 |
| ... admitted with the switches | 1 | | | |
| ... still needs-xs with them | 50 | | | |
| ... every named culprit has a PCL shim (static; no perl oracle, not run) | 12 | | | |
| skip-all (no file passes, most print a `1..0` plan) | 29 | 6.1 % +- 1.1 | 15.0 % +- 2.6 | 112 +- 20 |
| perl-fails-other | 12 | 2.5 % +- 0.7 | 6.2 % +- 1.7 | 46 +- 13 |
| nondeterministic | 1 | 0.2 % | 0.5 % | 4 +- 4 |
| *undecided:* **needs-build** | 206 | 43.5 % +- 2.3 | | 797 +- 42 |
| *undecided:* too-large | 53 | 11.2 % +- 1.4 | | 205 +- 27 |
| *undecided:* no-meta 9, inline 8, author-cap 3, perl-version 2 | 22 | 4.6 % | | |

**The refused part is UNDECIDED, not "not XS"**: 281 of the 474 (59 %) never reach perl, most of them for a
dependency's layout.

**"Admitted" is an upper reading.**  One passing file admits, and a passing file need not load the distribution: in 41
of the 100 no admitted file names a module of the distribution (a static scan: POD, boilerplate and version checks), and
30 of those 41 have another file that fails on compiled code.  By the rule they are admitted.  Counting by what
stops the code instead -- `needs-xs` 51, those 30, and 23 `skip-all` / `perl-fails-other` candidates with a file
that fails on compiled code -- **104 candidates stop on compiled code: 21.9 % +- 1.9 of walked, 53.9 % +- 3.6 of
decided**.  So the honest answer is a range: of the candidates perl can judge, between a third (59 admitted whose passing
tests name their own modules, 30.6 %) and a half (100, 51.8 %) need no compiled code.

**What the first failing file of the 51 shows**: 21 a missing loadable object; **27 a missing `.pm`**, because the
unbuilt distribution keeps it at its root (Clone, DBI, Tk, PadWalker, Digest-SHA1: rule 2's price, #6990); 3 a missing
`.pm` in a child perl the test starts without the closure's `-I` (a property of the harness, kind 4's too).  Of the 12
`perl-fails-other`, four are `Alien::` distributions with no share directory, and two miss a file an XS
distribution generates at build time (AnyEvent's constants, Marpa::R2::Version).

### 11c. What stops the most

| XS distribution (needs-xs) | candidates | alone | PCL shim for every module asked | admitted with switches |
|---|---:|---:|---|---:|
| Clone | 12 | 12 | yes | 0 |
| Params-Util | 6 | 5 | no | 1 |
| DBI | 4 | 3 | no | 0 |
| Tk | 3 | 3 | no | 0 |
| Digest-SHA1, Function-Parameters, GD, PadWalker | 2 each | 2 each | no | 0 |
| HTML-Parser, Moose | 2 each | 1 each | no | 0 |
| 17 more (XML-LibXML, Object-Pad, Sub-Name, Guard, Time-Moment, ...) | 1 each | | no | 0 |

**Clone is the only culprit PCL already answers**: 12 candidates (24 % of `needs-xs`) have no other.  They have no perl
oracle under this rule and are not run.  The rest is a long flat tail; no second shim would move this table by more than
six candidates.  The switches moved one candidate (Oz, by Params::Util's); the other five Params-Util candidates then stop
at Moose, which has no plain-Perl half.  35 of the 100 admitted closures hold a distribution PCL ships a shim for, Clone in every case.

| needs-build culprit | candidates | alone | reason |
|---|---:|---:|---|
| common-sense | 45 | 6 | no `lib/` holding a `.pm` |
| Test-Warn | 43 | 27 | no `lib/` |
| Types-Serialiser | 32 | 0 | no `lib/` |
| IO-String | 25 | 2 | no `lib/` |
| Pod-Parser | 24 | 7 | its Makefile.PL lists `PL_FILES` |
| Module-Find | 20 | 7 | no `lib/` |
| POE | 18 | 13 | its Makefile.PL lists `PL_FILES` |
| XML-SAX-Expat | 18 | 6 | no `lib/` |
| Unicode-Regex-Set | 11 | 11 | no `lib/` |
| 76 more | 1 to 8 | | mostly no `lib/` |

Of the 206, 161 have only root-layout culprits, 78 of those within the 40-distribution limit: a static staging rule
(#6990, not built) would let perl decide those 78.

### 11d. THE NUMBER

THE ONE RUN, 2026-12-22, on `54fda568` (v2-20900), as printed:

```
CPAN-X: 62 of 100 distributions identical to perl (62.0 %) -- 54fda568 gen v2-20900
files: 170 of 254
drifted: 1 file of 1 distribution left F, 0 distributions (every file drifted) left N
M: 5 of 10
O: 57 of 90
```

(M: the closure holds Moo, which is 10 distributions; O: the others.)  Unlike the runs of kinds 3 and 4 it was a BOUNDED leg beside other work,
on the reviewing session's order: 32 minutes, load 4.8 before and 9.8 after, about 10 GB available throughout.  The
drifted file is one of Git-Repository's: perl's own second run differed.  **Of the 5 timeouts, 2 give perl's output
when run once more alone** (Data-Couplet, Marlin-X-Clone); with those the line would read 64 of 100 and 172 of 254.
The number of record is the printed one.  A third, Math-Symbolic-Custom-ToTallString, timed out in that rerun too and
gave perl's output in a later one-file run, once its closure's modules were compiled.

**Read three ways** (11b: in 41 of the 100 no admitted file loads a module of the distribution, so such a file
measures the test tools or a prerequisite list):

| the distributions | identical | files identical |
|---|---:|---:|
| all 100 (the number of record) | 62 (62.0 %) | 170 of 254 |
| the 59 with an admitted file that loads their own code (`own-code`) | 28 (47.5 %) | 129 of 205 |
| the other 41 | 34 (82.9 %) | 41 of 49 |

`own-code` is a static scan of the admitted files for a module of the distribution.  **The 47.5 % is the reading that
says how much of such a distribution works**; the 62.0 % holds the same rule as kinds 3 and 4, whose shares were not
split this way, so neither figure here ranks kind 5 against them.

**Measured again** (the round s553r, 2026-12-25, `747c1a652` = the code of MAIN-READY-166, v2-21900; a bounded leg): **CPAN-X 73 of 100, files 201 of 253**; the 59 with their own code 36 (61.0 %; files 156 of 204), the other 41: 37 (45 of 49).  Three files of Set-Equivalence are a regression of MAIN-READY-163 (#7191).

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **CPAN-X 74 of 100, files 214 of 253** (73 / 201); the 59 with their own code 38 (64.4 %; files 170 of 204), the other 41: 36 (44 of 49).  New: IIIF magick.t, the regression #7742 of MAIN-READY-178; Date-Holidays-KR 02 (TIMEOUT, also alone: loading DateTime, #7743); Mojo-WebSocket-PubSub 20-plugin.t timed out in the run and is identical alone.

**Measured again** (the round s556z, 2027-01-01, `33a26b53f` = the code of MAIN-READY-197, v2-25400; a bounded leg on a box at load 9 to 28): **CPAN-X 73 of 100, files 211 of 253** (74 / 214); M 7 of 10, O 66 of 90; the 59 with their own code 37 (62.7 %; files 167 of 204), the other 41: 36 (44 of 49).  78 with the files that timed out run again; no row moved.

### 11e. The census: the causes, by distributions broken (`baselines/cpanx-causes.tsv`)

84 files of 38 distributions differ.  The classes: LOUD 63, NOT-SUPPORTED 7, MODULE-MISSING 7, TIMEOUT 5, DROPPED 1,
NOTICE 1, **SILENT 0**.  A row is keyed on its file's FIRST cause.  `origin`: `open-key` a task open before the run,
`fixed-key` a task closed before it whose symptom is back, `listed` a `not-supported.md` id, `new` filed by this
census, `harness` a property of the rule or the runner.  `in-xs-twin`: the failing code is the plain-Perl half of an
unbuilt XS distribution.  "Only this" counts the distributions whose every differing row is that cause: an upper
bound of what its fix alone makes identical, READ and not measured with a stand-in (10e's lesson: the true figure
is much smaller where a load chain is long).

| cause | label | distributions | files | only this | origin | in-xs-twin | own-code |
|---|---|---:|---:|---:|---|---|---|
| #6623 | loud; in flight: s553e | 3 | 3 | 2 | open-key | no | no |
| HARNESS #6666 | not a PCL defect | 3 | 3 | 3 | harness | no | yes 1, no 2 |
| #271 | loud | 2 | 8 | 1 | open-key | no | yes |
| #6624 | loud; in flight: s553e | 2 | 5 | 2 | open-key | no | yes |
| #6992 | silent wrong (ordinary) | 2 | 5 | 2 | new | no | yes |
| #6996 | loud (ordinary) | 2 | 5 | 2 | new | no | yes |
| #6485 | silent wrong (ordinary); in flight: s552h | 2 | 4 | 2 | open-key | no | yes |
| #6621 | loud; in flight: s553e | 2 | 4 | 1 | open-key | no | yes |
| #2199 | loud | 2 | 2 | 1 | open-key | no | yes |
| #6308 | loud; the owner`s decision | 2 | 2 | 1 | open-key | no | no |
| #6997 | drop (ordinary) | 1 | 6 | 1 | new | no | yes |
| #6993 | silent wrong (ordinary) | 1 | 5 | 1 | new | no | yes |
| #6995 | loud (ordinary) | 1 | 4 | 0 | new | no | yes |
| #2610 | silent wrong | 1 | 3 | 1 | open-key | yes | yes |
| #6999 | drop (ordinary) | 1 | 3 | 1 | new | yes | yes |
| #6260 | loud (rare) | 1 | 2 | 1 | open-key | no | yes |
| #6998 | drop (ordinary) | 1 | 2 | 1 | new | no | yes |
| #7000 | loud (ordinary) | 1 | 2 | 0 | new | no | yes |
| #7003 | silent wrong (rare) | 1 | 2 | 1 | new | no | yes |
| #5121 | silent wrong (rare) | 1 | 1 | 1 | open-key | no | yes |
| #6627 | loud; in flight: s553e | 1 | 1 | 0 | open-key | no | yes |
| #6630 | loud (rare) | 1 | 1 | 1 | open-key | no | yes |
| #6664 | silent wrong (rare) | 1 | 1 | 1 | open-key | no | yes |
| #6973 (= #6991) | silent wrong (ordinary) | 1 | 1 | 1 | new | no | yes |
| #7001 | loud (ordinary) | 1 | 1 | 1 | new | no | yes |
| #7002 | silent wrong (rare) | 1 | 1 | 1 | new | no | yes |
| #984 | silent wrong | 1 | 1 | 0 | open-key | no | yes |
| HARNESS #7005 | not a PCL defect | 1 | 1 | 1 | harness | no | no |
| NS:ns-class-syntax | listed | 1 | 1 | 0 | listed | no | yes |
| NS:ns-destroy-gc | listed | 1 | 1 | 0 | listed | no | yes |
| NS:ns-form-above-64k | listed | 1 | 1 | 1 | listed | no | yes |
| NS:ns-source-filters | listed | 1 | 1 | 1 | listed | no | yes |
| NS:ns-xs | listed | 1 | 1 | 0 | listed | no | yes |

**How it was read.**  By probes of the census's own (perl vs PCL), and by `require` probes down the closure, as in
10d.  The tool's reducer ran on six files whose cause had been read in the module and not shown by a run: all six converged,
App-get_flash_videos 18 to 16 lines, Shebangml 64 to 64, CGI-Application-Plugin-View-HTML-Template 24 to 22,
Parallel-WorkUnit `07` 102 to 14, Time-Checkpoint 6 to 6, Net-Proxy 73 to 58.  Only Parallel-WorkUnit's says more than
the file did (it keeps the child that dies first: the hole of #984).  A distribution's test is short and its cause sits
in the module, which the reducer does not cut, so here as in 10d the probes did the work: the other 32 distributions
were NOT put through it, which departs from the brief's "the reducer first".

**No first cause is a `fixed-key`.**  By origin: `new` 12 causes, 37 files, 14 distributions; `open-key` 14 causes,
38 files, 20 distributions (four of the causes, 13 files, are in the brief of s553e, in flight); `listed` 5 and 5;
`harness` 2 causes, 4 files.  Filed without a row: #6994 (`{ %ENV }` holds nothing: silent, ordinary) and #7004
(rare), both found by a probe.  Three of the twelve were filed the same evening by s553d from CPAN-R2, found
independently: #6991 = #6973, #6996 = #6974, #6997 = #6977 (one fix each; the first keys its row on #6973, the other two keep this census's numbers).

### 11f. What the fifth kind says

- **The compiled half is not what breaks these.**  The plain-Perl half of an XS distribution is the first cause in 2 of
  the 38 differing distributions (6 files): List::MoreUtils::PP, and the subs of Params::Validate::PP, whose prototypes a
  loader module installs at run time, so its compiled half would meet the same.  One more file needs a core XS module.
  The rest are ordinary compiler and runtime causes, of the same sort as kinds 3 and 4.
- **The tail is flat.**  No cause breaks more than 3 distributions, and 23 of the 33 keys break one.  Fixing the
  largest open one moves at most 2 distributions by itself.
- **Two samples drawn by different rules met the same causes**: 3 of the 12 new ones were found the same evening on
  CPAN-R2 (11e), so #6996 breaks distributions in both.
- **No differing FILE is silent, but three of the new causes are silent wrongs of ordinary code** (#6991, #6992, #6993):
  here each was made loud by something downstream.  #6992 is the widest: DateTime 1.68 does not load on it.
- **What it says about the wall** (11b): of the 193 candidates perl could judge, 100 need no compiled code for a test
  file, and the 62 identical ones are 32 % of those 193.  It is an upper reading for the reason above, and it says
  nothing of the 281 candidates left undecided.

### 11g. The fresh draw (CPAN-X2, s555x)

**The rule as applied.**  Kind 5's own (11a), on the next positions of the same candidate list: `cpanxb` in
`tools/lib/PCLRosetta.pm` is made from `cpanx` and differs in its name, its label, its start (`after => 'cpanx'`: the
first position the first walk did not judge, 1058) and one refusal (`seen-as-dep`: a candidate that is a dependency
in `cpand`'s or `cpanx`'s closures).  Both controls were shown again: an unpacked, unbuilt Clone does not load, and
Params-Util loads only with its switch.  The readings were fixed by the reviewing session before the walk.

**The wall, measured twice.**  429 candidates walked (1058 to 2056), 211 reached perl, no tarball fetched.

| of the candidates | CPAN-X2: n | of 429 walked | of 211 decided | CPAN-X: of 474 walked | of 193 decided |
|---|---:|---:|---:|---:|---:|
| **admitted** | 100 | **23.3 % +- 2.0** | 47.4 % +- 3.4 | 21.1 % +- 1.9 | 51.8 % +- 3.6 |
| **needs-xs** | 62 | 14.5 % | 29.4 % | 10.8 % | 26.4 % |
| skip-all | 27 | 6.3 % | 12.8 % | 6.1 % | 15.0 % |
| perl-fails-other | 19 | 4.4 % | 9.0 % | 2.5 % | 6.2 % |
| nondeterministic | 3 | 0.7 % | 1.4 % | 0.2 % | 0.5 % |
| *undecided:* needs-build | 159 | 37.1 % | | 43.5 % | |
| *undecided:* too-large | 50 | 11.7 % | | 11.2 % | |
| *undecided:* the rest (author-cap 3, no-meta 2, seen-as-dep 2, inline 1, perl-version 1) | 9 | 2.1 % | | 4.6 % | |

**Reading: 23.3 % is inside the first walk's 95 % interval (17.7 to 25.0), so the wall's size is measured twice and
stands.**  Both walks together: 200 of 903 = 22.1 % +- 1.4, projected 406 +- 25 of the 1,833.  Again 41 of the 100 are
admitted by files that name none of their modules; 110 candidates stop on compiled code (25.6 % of walked, 52.1 % of
decided; first 21.9 and 53.9).  Clone is again the first culprit (16, all alone), then Params-Util 11, DBI 5; the
switches again rescue one candidate.  The largest `needs-build` culprits are the first walk's: Test-Warn 33,
common-sense 30, Types-Serialiser 23, Pod-Parser 18, Module-Find 17, IO-String 16, POE 11.  The two samples share dependencies: 239 of the
419 in these closures are in `cpanx`'s too, so the draw is fresh in its distributions, not in all of the code it runs.

**The number**, the one run, on 88b6cd6b1 (the code of MAIN-READY-166, v2-21900):

    CPAN-X2: 76 of 100 distributions identical to perl (76.0 %) -- 88b6cd6b1 gen v2-21900
    files: 172 of 246
    M: 13 of 16
    O: 63 of 84

| the distributions | CPAN-X2 identical | files | CPAN-X, first run (MAIN-READY-155) | files |
|---|---:|---:|---:|---:|
| all 100 (the number of record) | **76 (76.0 %)** | 172 of 246 | 62 (62.0 %) | 170 of 254 |
| the 59 with an admitted file that loads their own code | **37 (62.7 %)** | 130 of 202 | 28 (47.5 %) | 129 of 205 |
| the other 41 | 39 (95.1 %) | 42 of 44 | 34 (82.9 %) | 41 of 49 |

(One file, MooseX-Collect `01-use.t`, drifted under perl itself and was not run.)

**Reading: 76 % is over the 67 % written before the walk: a standard deviation above the first draw, the fixes of the
other kinds carry into this one.**  Read by the same thresholds the sub-count of own code, 62.7 %, is "between"; against
its own first value (47.5 %, one standard deviation about 6.5 points) it is 15 points up.

**The census** (`baselines/cpanxb-causes.tsv`): 74 files of 24 distributions differ.  Classes: LOUD 48, MODULE-MISSING 12,
NOT-SUPPORTED 6, DROPPED 4, SILENT 2, NOTICE 1, TIMEOUT 1.

| origin | CPAN-X2: causes | files | distributions | CPAN-X: causes | files | distributions |
|---|---:|---:|---:|---:|---:|---:|
| `open-key` | 6 | 21 | 9 | 14 | 38 | 20 |
| `listed` | 6 | 33 | 8 | 5 | 5 | 4 |
| `new` | 7 | 20 | 9 | 12 | 37 | 14 |
| `fixed-key` | 0 | 0 | 0 | 0 | 0 | 0 |
| `harness` | 0 | 0 | 0 | 2 | 4 | 4 |
| of all, `in-xs-twin` yes | 1 | 9 | 3 | 2 | 6 | 2 |

(A distribution with two causes counts under both origins.)

| cause | label | distributions | files | origin | in-xs-twin | own-code |
|---|---|---:|---:|---|---|---|
| #2610 a prototype installed at run time by a loader module | silent wrong | 3 | 9 | open-key | yes | yes |
| #271 `pipe my (...)` in System::Command | loud | 2 | 2 | open-key | no | yes |
| #7440 a glob is not callable (Class::Data::Inheritable) | loud (ordinary) | 2 | 3 | new | no | yes |
| #7441 Test::More loaded late beside an imported `subtest` | loud in `$@` (ordinary) | 2 | 2 | new | no | no |
| NS:ns-source-filters | listed | 2 | 14 | listed | no | yes |
| NS:ns-xs (Time::Piece, Devel::Peek) | listed | 2 | 2 | listed | no | yes |
| NS:ns-lvalue-subs | listed | 1 | 13 | listed | no | yes |
| #7442 `use base $VAR` | silent wrong (rare) | 1 | 9 | new | no | yes |
| #6636 `import CLASS` | loud | 1 | 6 | open-key | no | yes |
| #6664 `\(@$ref)` (HTML::Template) | silent wrong (rare) | 1 | 2 | open-key | no | yes |
| #7443 `goto &each`, the package's own | loud (rare) | 1 | 2 | new | no | yes |
| #7444 `try` through Feature::Compat::Try | loud (ordinary) | 1 | 2 | new | no | yes |
| NS:ns-defer | listed | 1 | 2 | listed | no | yes |
| #5778 Time::HiRes::alarm (Plack's server) | loud (rare) | 1 | 1 | open-key | no | yes |
| #6260 Test::Tester | loud (rare) | 1 | 1 | open-key | no | yes |
| #7445 `note(undef)` | silent wrong (rare) | 1 | 1 | new | no | yes |
| #7446 `$fh->sync` | loud (ordinary) | 1 | 1 | new | no | yes |
| NS:ns-regex-code-blocks | listed | 1 | 1 | listed | no | yes |
| NS:ns-unicode-semantics (`utf8::is_utf8`; #1389) | listed | 1 | 1 | listed | no | yes |

The one TIMEOUT, Number-Phone-JP `home.t` (42,692 test lines, one statement each), was run alone: past 60 s again; at
400 s it ends and differs as its siblings do, so it is keyed with them.  Straight-line code costs about 3 ms a line,
linear (4,000 lines 11.7 s, 8,000 lines 25.4 s), so that file stays over the limit when its cause is fixed.

**What it says.**  No first cause is a `fixed-key`.  The compiled half is again not what breaks these: the only
`in-xs-twin` cause is #2610, where the prototype comes from the LOADER (Module::Implementation), so the compiled half
would meet it too.  It is the widest cause here (3 distributions) and was in the first sample (1).  #271, #6260, #6664
and the two source-filter / core-XS entries are in both samples; #271 breaks two in each.  The two SILENT rows are one cause, #7441: an
optional POD test skips itself because its module dies under PCL.  **How it was read:** by probes of the census's own
(perl vs PCL); the reducer was not used, since in each file the first cause was named by its own output and shown by a
probe of a few lines.  No stand-in was run, so a row that a fix clears may have a second cause behind it.

**Measured again** (the round s555z, 2026-12-25, `95230470d` = the code of MAIN-READY-179, v2-23200; a bounded leg): **CPAN-X2 73 of 100, files 172 of 246** (76 / 172); M 15 of 16, O 58 of 84; the 59 with their own code 39 (66.1 %; files 135 of 202), the other 41: 34 (37 of 44).  Ten files timed out NEW in the run; eight, each the only differing file of its distribution, are identical alone (with them 81 of 100).  The two others: DateTime-Format-MSSQL basic.t (#7743), Marlin-XAttribute-Lvalue 00start.t (HARNESS #6666).  Out: CXC-Data-Visitor sort.t (#7444).

**Measured again** (the round s556z, 2027-01-01, `33a26b53f` = the code of MAIN-READY-197, v2-25400; a bounded leg on a box at load 9 to 28): **CPAN-X2 74 of 100, files 170 of 246** (73 / 172); M 14 of 16, O 60 of 84; the 59 with their own code 37 (62.7 %; files 130 of 202), the other 41: 37 (40 of 44).  21 files timed out NEW and are identical again (83 of 100 with them).  New: WWW-PGXN, a slice assignment where a scalar is wanted (#1206, an old silent wrong the Perl Test::More shows).

### 11h. The second fresh draw (CPAN-X3, s558x)

**The rule as applied.**  Kind 5's own (11a), on the next positions of the same list: `cpanxc` in `tools/lib/PCLRosetta.pm`
starts at the first position neither earlier walk judged (2058; `after` may now name several walks) and refuses a
candidate that is a dependency in any of the five closure corpora (`seen-as-dep`).  Both controls were shown again (an
unpacked, unbuilt Clone does not load; Params-Util loads only with its switch).  The readings were fixed before the walk.
CPAN's mirror was down in part that day; it did not touch the walk: no fetch failed and none was needed, every tarball
was kept from kind 4.

**The wall, measured a third time.**  533 candidates walked (2058 to 3222), 244 reached perl; 397 of the list are left.

| of the candidates | CPAN-X3: n | of 533 walked | of 244 decided | CPAN-X2: walked, decided | CPAN-X: walked, decided |
|---|---:|---:|---:|---:|---:|
| **admitted** | 100 | **18.8 % +- 1.7** | 41.0 % +- 3.1 | 23.3 %, 47.4 % | 21.1 %, 51.8 % |
| **needs-xs** | 94 | 17.6 % | 38.5 % | 14.5 %, 29.4 % | 10.8 %, 26.4 % |
| perl-fails-other | 30 | 5.6 % | 12.3 % | 4.4 %, 9.0 % | 2.5 %, 6.2 % |
| skip-all | 20 | 3.8 % | 8.2 % | 6.3 %, 12.8 % | 6.1 %, 15.0 % |
| *undecided:* needs-build | 216 | 40.5 % | | 37.1 % | 43.5 % |
| *undecided:* too-large | 51 | 9.6 % | | 11.7 % | 11.2 % |
| *undecided:* the rest (seen-as-dep 8, author-cap 5, no-meta 5, perl-version 3, inline 1) | 22 | 4.1 % | | 2.1 % | 4.6 % |

**Reading: 18.8 % is inside the first walk's 95 % interval (17.7 to 25.0) and UNDER the second's (19.6 to 27.5): by the
rule fixed before the walk it is outside, and lower.**  The three walks together: 300 of 1,436 = 20.9 % +- 1.1, projected
383 +- 20 of the 1,833.  What moved is `needs-xs`, 10.8, 14.5, 17.6 % of the walked.  Two things are not the candidates':
`seen-as-dep` refuses more with each walk (without it 19.0 %).  47 of the 100 are admitted by files that name none of their
modules (41 and 41 before); 147 candidates stop on compiled code (27.6 % of walked, 60.2 % of decided).  First culprits:
Clone 18, Params-Util 12, DBI 8, HTML-Parser 7, XML-LibXML 5; the switches rescue none.  Of the 379 dependencies 242 are in
an earlier kind-5 sample's closures.

**The number**, the one run, on 4076cbd74 (the code of MAIN-READY-217, v2-26650):

    CPAN-X3: 79 of 99 distributions identical to perl (79.8 %) -- 4076cbd74 gen v2-26650
    files: 142 of 201
    drifted: 1 file of 1 distribution left F, 1 distribution (every file drifted) left N
    M: 8 of 8
    O: 71 of 91

| the distributions | CPAN-X3 identical | files | CPAN-X2, first run (-166) | CPAN-X, first run (-155) |
|---|---:|---:|---:|---:|
| all 99 (the number of record) | **79 (79.8 %)** | 142 of 201 | 76 of 100 | 62 of 100 |
| the 52 with an admitted file that loads their own code | **33 (63.5 %)** | 91 of 149 | 37 of 59 (62.7 %) | 28 of 59 (47.5 %) |
| the other 47 | 46 (97.9 %) | 51 of 52 | 39 of 41 (95.1 %) | 34 of 41 (82.9 %) |

(Statistics-Contingency `t/01-basic.t` drifted under perl itself and was not run.)

**Reading: 79.8 % is over the 79 % written before the walk: above the level, the fixes since -166 carry into unread
distributions of this kind.**  It is over by less than one distribution.  The sub-count of own code, 63.5 %, is "between" and where CPAN-X2
stood at its first run.  Eleven files ended at the 60 s limit beside other legs; run again alone, 7 are perl's output and 4
differ.  With the 7, 84 of 99 distributions are identical (37 of the 52); the number of record stays as printed.

**The census** (`baselines/cpanxc-causes.tsv`): 52 files of 15 distributions, 13 causes.  Classes: LOUD 28, MODULE-MISSING 20,
NOT-SUPPORTED 4.

| origin | CPAN-X3: causes | files | distributions | CPAN-X2 (c / f / d) | CPAN-X (c / f / d) |
|---|---:|---:|---:|---:|---:|
| `open-key` | 4 | 7 | 5 | 6 / 21 / 9 | 14 / 38 / 20 |
| `listed` | 6 | 23 | 7 | 6 / 33 / 8 | 5 / 5 / 4 |
| `new` | 3 | 22 | 3 | 7 / 20 / 9 | 12 / 37 / 14 |
| `fixed-key` | 0 | 0 | 0 | 0 | 0 |
| `harness` (no rows here: the 7 files above) | 0 | 0 | 0 | 0 | 2 / 4 / 4 |
| of all, `in-xs-twin` yes | 1 | 3 | 1 | 1 / 9 / 3 | 2 / 6 / 2 |

| cause | label | distributions | files | origin |
|---|---|---:|---:|---|
| #2610 a prototype installed at run time (Params::Validate, MouseX::Types) | silent wrong | 2 | 4 | open-key |
| NS:ns-pack-pointers: IPC::Run asks `length(pack 'P', undef)` while it loads | listed | 2 | 4 | listed |
| #9360 a package made without a `package` statement is no key of its parent's stash (Mouse) | **silent wrong (ordinary)** | 1 | 20 | new |
| NS:ns-regex-recursion (Regexp::Common::balanced) | listed | 1 | 10 | listed |
| NS:ns-class-syntax | listed | 1 | 6 | listed |
| #9363 `unpack 'Z*Z*'`: Z* swallows the rest of the string | **silent wrong (ordinary)** | 1 | 1 | new |
| #6664 `\(@$ref)` (HTML::Template) | silent wrong (rare) | 1 | 1 | open-key |
| #6400 a spaced hash cast, here behind a backslash | loud (rare) | 1 | 1 | open-key |
| #6710 an import that pushes onto @ISA runs twice on the first build | first run only | 1 | 1 | open-key |
| #9361 `overload::OVERLOAD` by name (Badger) | loud (rare) | 1 | 1 | new |
| NS:ns-posix (`uname`), NS:ns-source-filters, NS:ns-unicode-semantics (#1389) | listed | 1 each | 1 each | listed |

**What it says.**  No `fixed-key` again, and the compiled half is again not what breaks these (#2610 is the loader's).
The census of CPAN-X2 forecast, before the run, 9 (+- 8.5) causes CPAN-X2 did not show: there are 9.  It forecast no new
ordinary silent wrong, with a 71 % chance of none (kind 5 alone; 4 % at the rate of kinds 3 to 5): there are **two, #9360 and #9363**.
Kind 5's fresh draws now read 2 in 199, kinds 3 to 5 together 24 in 769 = 3.1 per 100 (2.0 to 4.6).
#9363 stood behind a time limit: the recorded run shows its file only as a TIMEOUT.  #6710 shows in every run of the
harness, since each test file builds the distribution's own modules in a fresh place.  #9362 (a parenthesis-less
`UNIVERSAL::isa $x, ...` inside a list) was met behind IPC::Run's first cause, `POSIX::close` behind that.  **How it was
read:** by probes of the census's own (perl vs PCL); #9360 and IPC::Run were carried one step further with an edited copy;
the other rows may have a second cause behind them.
