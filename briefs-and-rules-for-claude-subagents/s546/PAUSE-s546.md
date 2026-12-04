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
