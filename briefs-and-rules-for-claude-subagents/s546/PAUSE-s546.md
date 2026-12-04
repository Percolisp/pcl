# s546 -- running notes of the reviewing session (2026-12-04, opened 21:5x), newest at the bottom

## 21:5x  Opened from `s545/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep` empty, `HEAVY.holder` empty, the queue's tail is stale text of 2026-12-02 00:4x); main =
  `origin/main` = `a4c8720e` = CODE MAIN-READY-131 `b71c3dcd` (v2-18200) + records (`git diff b71c3dcd..a4c8720e` over
  `Pl cl lib vendor tools baselines` is empty); CI: the last six pushes green, the hand-over's last commit included.
  12 GB box, 8 GB available, 223 GB of disk free.
* The three worktrees are as the hand-over says: s545b `4b3154b4`, s545c `21584d19`, s545d `b272af35`, each clean, each
  with its STOP.md and `claude-opus-5-5` in MODEL.txt.

## 22:0x  The resume brief: `s546/resume-1204.md`
* TWO at a time (the default): s545b and s545c first, s545d in the slot that frees first.
* What the brief changes against the STOP.md files: the `TZ` trick is dead (two days have passed) -> s545b implements
  the #6001 ruling in the corpus runner (`T2_RAND_SEED` for both sides, the 24 expectations re-recorded, BEFORE must
  still read 386); s545c works in TWO parts (the sort re-bench and conform now; rebase, gate, sweep, PWC-A AFTER after
  s545b's merge, so the sample is run once and its BEFORE is s545b's AFTER); the EVERYDAY and ROSETTA runs are the merge
  gate's (decision 5's default); the companion quick is taken once by each fix batch on its final tree, which is the
  merge's code (decision 4's default); s545d's reducer proof is not re-taken, its build runs today WITHOUT the variable
  and it re-records its own `Seeded srand` programs at the run order.
* The uncommitted tasks #6000 #6001 in main's store stay uncommitted until s545b's merge.

## 22:0x  s545b and s545c RESUMED (new Opus agents, `resume-1204.md`); s545d waits for the first free slot
* Both rebased onto `b7b7b82b` (records only) and updated their STOP.md.  s545c's re-bench held the box 21:59 -- 22:03
  (exclusive), then its conform leg.

## 22:1x -- 22:3x  THE REVIEW PROBES of both fix batches, taken ahead of the merges (perl -> main -> tree; one shape per fix: the one it could break)
Probe files and outputs: `~/pcl-agent-scratch/s546/review/pb/` (s545b), `pc/` (s545c).
* **s545b** (tree `4b3154b4` rebased): `q1` a bareword after a unary under strict (`+foo => 1`, `+Foo->new`, `!!Foo->can`,
  `not Foo->can`, `$g{+KEY}`, `\Foo->new`, a later-defined sub after `+`, `-foo`): perl = main = tree.  `q2` phase
  blocks of a second package with string evals inside (END / INIT / CHECK): main DIFFERS (the bug: the eval answered
  package main), tree = perl.  `q3` `is_deeply` with undef / '' / nested undef / no name, `pass()`: STDOUT and exit
  status perl = main = tree (the failing rows' diagnostic text differs on both, as before).  `q4` THE SHAPE THE
  EXIT-TIME BUILD COULD BREAK -- a script that calls `exit` before a helper package with its own `use` lines and a
  BEGIN: cold and warm through `pcl`, perl = main = tree three runs each, and `PCL_FASL_DEBUG` reads `fasl at exit
  built` on the tree (the build does not need the compile-time `use`: the text has run).
* **s545c** (tree `21584d19` rebased): `c1` `()` in an inherited-context tail under SCALAR readers inside a sub called
  in LIST context (`my $x = do { $c ? 5 : () }`, the eval block, `||`, a hash-list slot, `"a" . do {...}`, an `if`/`else`
  tail, `unless`): STDOUT perl = main = tree.  `c2` `$h{@_}`, multi-key, `$h{%k}`, `$h{lst()}`; a `local` in a
  C-style for's init (in a block, recursive, labelled); the boolean comparator; three consistent comparators: main
  refuses the three loops and differs on four keys, tree = perl throughout.
* Read: both code diffs.  Nothing to send back.  For the merge of s545c: its sort port's functions are within rule 10's
  length; the re-bench decides keep / flag / revert.
* NOT this batch's, seen in `c1`: perl's two warnings on STDERR (`Odd number of elements in hash assignment`, the
  uninitialized concatenation) are printed by neither main nor the tree.

## 22:3x  THE FOUR UNFILED FINDINGS of the method review's study agents, each probed ONCE on main (`review/q6/`)
| finding | on main | verdict |
|---|---|---|
| a sub whose ONLY statement is a `my sub` declaration returns a value | CONFIRMED: `sub f { my sub inner { 42 } }` returns one element (1); perl: the empty list.  With a statement before it both return that statement's value | silent, RARE (a body that only declares): one listed entry |
| `my $x,;` with a captured `$x` refused | NOT reproduced (`my $x,; $x = 5; my $c = sub { $x + 1 }` = perl) | dropped; the study's exact shape is not on disk |
| a `local` in a returned ternary arm refused | CONFIRMED, LOUD: `return $c ? (local $g = "set") : "no"` is refused (#3370's message); the `do { local ... }` arm works | rare: a line in `docs/local-known-differences.md` |
| `IO::Handle->ioctl` overflows the stack | CONFIRMED: `Binding stack exhausted` (perl: undef, no die).  The shim's method calls the builtin `ioctl`, which is ruled out, so the call finds the method itself | rare (ioctl is listed OUT), but the crash is not TIDY: a small fix or a listed line -- with the entries below |
* The three entries are written AFTER s545b's and s545c's merges: both batches edit `docs/not-supported.md` and
  `docs/local-known-differences.md`.

## 22:1x  s545c PART 1 DONE: `WAITING FOR "main is now <sha>"` at `b1a02ac5` (12 commits over `b7b7b82b`, clean)
* **THE SORT PORT IS KEPT** by the rule written before the re-bench (`scratch/s545c/legs/m7-bench.log`, END rc=0
  22:03:09; best of 5, tree against base, wall, CPU in brackets): the brief's three shapes s1 +2.7 % (0.0), s2 -0.2 %
  (+2.0), s3 +4.6 % (+7.7: one 10 ms tick on a 0.14 s row; the three compile to the same code on base and tree); the
  generic path the port replaced g1 -8.7 % (-8.9), g2 -9.2 % (-9.1), g3 +4.0 % (+4.6).  Nothing over 5 % on a row
  long enough to read: no flag, no revert.
* ir-conform 337 / 0 fail / 0 stale (END 22:06:25); the five companion `op/` files base = tree, 0 new / 0 fixed / 0
  lost each (END 22:08:59).
* **Row 16 of `Pl/t/rename-binder-01.t` REVIEWED and ACCEPTED** (the expectation-rewrite rule): the old text compared a
  number with a reference's address (a listed difference) and passed only through the old sort; the new text
  (`$b->[0]`, four elements) is perl-probed and stronger; the agent added the missing GUARD, row 17 (`my $b = 3`
  beside `sort { $a <=> $b }`: the lexical is read, in perl's merge-sort order `1 2 4 5 3 0 6`); copied onto the base
  exactly rows 16 and 17 fail.
* Part 2 (rebase, artifacts, corpus-diff / emission-ab against the new base, the full gate, the sweep, the warm-up,
  PWC-A AFTER, the companion quick, the records) starts on my message after s545b's merge.

## 22:2x  s545d RESUMED in the freed slot (a new Opus agent): the build (exclusive) and the blind parse check; its ONE RUN waits

## 22:3x  s545d: `WAITING FOR THE RUN ORDER` at `23a016c7` (4 commits over `017d72b3`, clean); THE ONE RUN NOT TAKEN
* **THE BUILD: N = 242** (84 authors, 142 challenges; `scratch/s545d/pwcin-build.log` END rc=0 22:29:15).  Half A was
  walked to its end (9,668 candidates): 3,135 cut by the five-per-author cap, 3,700 of the FIRST kind (not refused by
  the word filter), 1,844 refused for a non-input word (`$0` 786, `time` 181, ..), 989 of THIS kind.  The admission
  refused 747 of the 989: perl failed 655 (a module not installed 372 -- Modern::Perl alone 211 --, asks for input 159,
  a usage message 56, other 63, no stderr 5), no output 85, timeout 3, huge output 2, path-dependent 2, drift 0.
  The sample is therefore the input scripts that RUN with no arguments and an empty STDIN on a box without their
  modules: say so wherever `PWC-IN` is quoted.
* `Seeded srand` in 5 of the 242 expectations (one author): re-recorded under `T2_RAND_SEED` at the run order.
* The blind parse check ran (`pcheck.log` END rc=0 22:31:06); unopened.  Seen by the agent in passing: PCL fails to
  transpile 1 of the 242.

## 23:0x -- 23:2x  s545b MERGED = MAIN-READY-132 `57f9a88d` (fast-forward; v2-18300)
* Its report: `MERGE-READY: 57f9a88d`; **PWC-A 386 -> 441 of 472 (93.4 %)**, buckets NEW 0 / FIXED 55 / UNEXPLAINED 0;
  the full gate 382 / 12,789 PASS (END 22:59:35); the companion quick 135 OK / 104 XDIFF, 0 NEW / 0 FIXED / 0 LOST
  (END rc=1 22:53:02: rc 1 = unexplained files exist, as on -130); tasks #4282 #5881 #5882 #6001 closed; filed #6000
  #6002 #6003.  **`T2_RAND_SEED=20261201` sits in `tools/everyday-smoke.pl` `child_env` (the one world of all three
  corpus instruments) and in `PCLConfine`'s whitelist.**
* Read before the merge: the runner change, the history row, the seven re-keyed cause rows, the listed entries
  (`ns-tap-layer-rare`, `ns-no-module-unimport`, the rewritten "import twice" paragraph: what is left is a MODULE's own
  first build).
* THE MERGE GATE on merged main (`review/legs/merge-gate-132.log`, `=== heavy.sh s546 leg END rc=0 2026-12-04
  23:16:05`): `Files=382, Tests=12789`, `Result: PASS`; `ROSETTA: 626 of 650`, buckets 0; `EVERYDAY: 116 of 122` on
  both runs, buckets 0.
* Records: `review/apply-132.pl` (CLAUDE.md 39,748 characters after SHORTENING the state sentence and the PWC clause;
  STATUS.md's gate row; HISTORY.md gets the old paragraph), the session log `## Session 546`, DECIDED `## s546`, memory's
  STATE line, the marker `~/pcl-agent-scratch/s513/MAIN-READY-132`, the task store (#4282 #5881 #5882 #6000 .. #6003).
* **s545c got "main is now 57f9a88d" at 23:0x** (part 2).  s545d waits for s545c's merge.
* NOT DONE YET, on purpose: the three listed entries for the study findings (after s545c's merge).
* 23:3x CI of the -132 push (`dc6e896c`): `completed success` (run 47427107051), read before the next merge.

## 23:5x -- 00:1x  s545c MERGED = MAIN-READY-133 `fe5aa8dc` (fast-forward; v2-18400)
* Its report: `MERGE-READY: fe5aa8dc` (rebased twice, over `57f9a88d` and over my record commit `dc6e896c`; conflicts
  in the generation line, DECIDED and the session log resolved by hand, both texts kept); **PWC-A 441 -> 450 of 472
  (95.3 %)**, buckets NEW 0 / FIXED 9 / MOVED 2 / UNEXPLAINED 0 (fresh outdir, `--record`, no `TZ`; END 23:26:39); the
  full gate 382 / 12,800 PASS (END 23:13:03); the sweep 18,834, GATE clean (END 23:18:21); ir-conform 337 / 0;
  corpus-diff + emission-ab the same 3 + 5 files; the companion quick 0 NEW / 0 FIXED / 0 LOST (END rc=1 23:53:27, as
  on main).  Tasks #5884 .. #5890 closed.  Triage 12 + 106.
* **pwc/02906 moved from a loud refusal to a TIMEOUT keyed #260** (a bare call of a `(_)` sub passes no argument; perl
  passes `$_`): a silent wrong of an OLD task that a real program now reaches -- a candidate for the next fix batch.
* THE MERGE GATE on merged main (`review/legs/merge-gate-133.log`, `=== heavy.sh s546 leg END rc=0 2026-12-05
  00:04:41`): `Files=382, Tests=12800`, `Result: PASS`; `ROSETTA: 626 of 650`, buckets 0; `EVERYDAY: 116 of 122` on
  both runs, buckets 0.
* Records: `review/apply-133.pl` (CLAUDE.md, STATUS.md, HISTORY.md), the session log, memory, the marker
  `MAIN-READY-133`, the task store; the three listed entries and #5809 (the `ioctl` finding: the cause is the name
  resolution of a ruled-out builtin -- a `CORE::` call included -- inside a package with a same-named sub).
* **s545d gets "main is now <sha>: take the run" with this commit's sha.**

## 00:1x -- 00:3x  s545d has its run order (`72093a18`); the free slot gets a fix batch: **s546a** (`s546/s546a-prompt.md`)
* Sample A after the two merges: 22 rows -- 13 listed non-support, the harness row #5883, #5891 (OUT), and FOUR IN
  causes behind 8 programs: #6003 (5; a nested `use` whose import names a TAP-layer sub), #5757 (the left operand of
  `||` / `//` in list context; pwc/00260 + four closed-set cells), #260 (the `_` prototype's `$_` default; pwc/02906),
  #6000 (a prototyped anonymous sub in a `for` inside BEGIN reads its `my` as undef; found by s545b's probe table,
  ordinary, name resolution -- capped: a structural cause goes to #3694, not into the batch).
* s546a: generation v2-18500, IDs 6100-6119, a NEW worktree; the lighter bars; it starts nothing while s545d's
  exclusive run holds or waits.
* THE ROUND is owed (five merges since the round on -128): it is taken after s546a's merge and s545d's run, on that
  main -- not beside the one run of a sample.
* 00:3x CI of the -133 push (`72093a18`): `completed success` (run 47434848732).

## 00:3x -- 00:5x  s545d MERGED = MAIN-READY-134 `14d17cd8` (tooling; v2-18400 stays)
* Its report: `MERGE-READY: 3597e21e`; I rebased the branch over my one record commit (rc 0, no conflict) -> `14d17cd8`,
  fast-forward.  **`PWC-IN: 230 of 242 identical to perl (95.0 %) -- 9a34c36b gen v2-18400`** (END rc=1 00:16:16: rc 1 =
  NEW 12 against a cause table that was still empty; the 12 are the census).  The census, the reducer's numbers and
  the parse check's four numbers: the session log's Session 546 block and `docs/rosetta-plan.md` 8.
* **WHAT THE SECOND KIND SAYS (for the meta review due about s547-s548): 9 of its 12 failures are causes the first
  sample had already shown, none is about input, none is silent** -- the first two kinds of this source converge on
  one list.  Its three new causes: #6040 #6041 (ordinary, the next fix batch) and one listed rare.
* THE MERGE GATE on merged main (`review/legs/merge-gate-134.log`, `=== heavy.sh s546 leg END rc=0 2026-12-05
  00:46:50`): `Files=382, Tests=12807`, `Result: PASS`; `ROSETTA: 626 of 650`, buckets 0; `EVERYDAY: 116 of 122` both
  runs, buckets 0 (taken beside s546a's bounded legs).
* Records: `review/apply-134.pl` (CLAUDE.md: the PWC-IN clause, the quick-reference line, the deep-dive line, two
  clauses shortened to stay under the limit; REFERENCE.md's line; HISTORY.md), STATUS's gate row, the session log,
  memory, the marker, tasks #6040 #6041.
* **s546a gets "main is now <sha>"**: rebase before its sample run, and take PWC-IN AFTER as well (5 of its 12 rows
  are #6003).
* NEXT FIX BATCH (after s546a): #6040 (a PPI mis-lex: fixed on the vendored branch, rule 13) and #6041 (a sigil-blind
  capture refusal: "delete or rename, never narrow").

## 00:5x -- 01:0x  The free slot: **s546b** (`s546/s546b-prompt.md`) -- kind 2's two new ordinary causes
* #6040 (a PPI mis-lex: `/` first inside `[ ]` read as a divide; fixed on the vendored branch by the PPI-batch
  protocol, the predicate of section 77 asked by the `/` arm) and #6041 (the capture check on the eval-STRING path is
  sigil-blind: a whole file refused).  Generation v2-18600, IDs 6120-6139, a NEW worktree.  It merges AFTER s546a
  (one "main is now" message); its sample runs are pwcin AND pwc (a lexer change is measured on every corpus), plus
  one Rosetta run.
* After its merge I push the PPI fork and refresh pull request #459 (the standing rule for a batch with a PPI fix).
* 01:0x CI of the -134 push (`9f8aca79`): `completed success` (run 47441281143).

## 01:1x  THE REVIEW PROBES of s546a, taken ahead of its merge (`~/pcl-agent-scratch/s546/review/pa/`; perl -> main -> tree)
* All four members are committed on its branch (#6000 was small: two near-duplicate "is this block an anonymous sub's
  body?" predicates made one, about 25 lines, no new walk).  Read: its `Pl/Parser2.pm` and `Pl/ExprToCL.pm` diffs.
* `a1` (a sub is defined at the END of its body): a BEGIN inside a sub sees the sub undefined, a nested `use constant`
  / `use List::Util` / `use POSIX` / `use Scalar::Util` / `use integer` / `no strict 'refs'`, a nested named sub, a
  recursive sub, a forward-declared prototyped sub -- main DIFFERS, tree = perl.
* `a2` (the left operand of a short-circuit operator): `(@b || @c)` both ways, `&&`, `or`, `wantarray` inside a left and
  a right operand, a hash-list slot with an empty-returning sub, `//`, `keys || 9`, `grep // 0`, `map { $_ || () }`,
  a tail `$_[0] || ()`, `return @_ || "empty"`, `||=` / `//=`, `push`, `print`, a `?:` -- main DIFFERS, tree = perl.
* `a3` (the `_` prototype): bare / `()` / an argument / `(f || 5)` / in a `for` / the alias `inc` / `($;_)` / `(;_)` /
  `&f()` and `&f` (no default) / in `map` / through a reference / subs without a prototype -- main DIFFERS, tree = perl.
* `a4` (a prototyped anonymous sub's `my`): in a loop outside BEGIN, in BEGIN with `($;@)`, `()`, a closure returning a
  closure, a `do` block and a `map` block beside it in a loop body, `: lvalue` -- main DIFFERS, tree = perl.
* Nothing to send back.  Its bars (the wide A/B, the two sample runs, the companion quick, the full gate) are running.

## 01:2x -- 01:5x  THE SESSION ENDED on the owner's word -- both batches STOPPED ON ORDER
* Stop orders sent to s546a and s546b (no new leg, waiting legs withdrawn, running legs left to end, everything
  committed, STOP.md rewritten for a new agent).  Both reported; both worktrees clean; both MODEL.txt `claude-opus-5-5`.
* **s546a `c42cf7bc`, NOT merge-ready**: four members committed; #6003 covers only the new compiler path -- the five
  sample programs define a SIGNATURE sub (`use v5.36; sub MAIN() { use Test2::V0 ...; }`), which the old path still
  lowers with the nested `use` inside the body.  Planned fix in `_with_bucket`, unwritten.  An intermediate
  `PWC-A: 452 of 472` is recorded as WIP (its history row is replaced at the final run).  No leg of its own runs.
* **s546b `c2c475e7`**: both members committed; the PPI fix on `pcl-s546b` `3cd86dab` in its clone, the mirror not
  moved.  Two legs of its own were still running when this was written (01:50): `legs/abwide.log` (the wide emission
  A/B) and `legs/gateset.log` (the gate-set scan read `diff lines: 0`; its drop census and ir-host-leak halves had not
  printed).  They are left to end; the next session judges each by its END line or re-takes it.
* Records: `s546/resume-after-stop.md` (THE HAND-OVER), CLAUDE.md's state sentence, the session log's Session 546,
  memory's STATE line.  Main = MAIN-READY-134 + records, pushed.
