# s547 -- running notes of the reviewing session (2026-12-05, opened 20:5x), newest at the bottom

## 20:5x  Opened from `s546/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep` empty); main = `origin/main` = `a7fd59f9` = CODE MAIN-READY-134 `14d17cd8` (v2-18400)
  + records (`git diff 701914a6..a7fd59f9` over `Pl cl lib vendor tools baselines` is empty); CI: the last five pushes
  green, the hand-over's commit included.  12 GB box, 4 GB available at the opening, 221 GB of disk free.
* **The box was shut down after the stop** (up since 16:35).  `HEAVY.holder` still named s546b's two legs of 01:32
  (pids dead): the two slot files removed and the holder emptied by hand.  Neither leg has an END line
  (`abwide.log` holds its START line only; `gateset.log` reached "gateset diff lines: 0" and stops before the drop
  census): both are re-taken.
* The two worktrees are as the hand-over says: s546a `c42cf7bc`, s546b `c2c475e7`, each clean but for `scratch/`,
  each with its STOP.md and `claude-opus-5-5` in MODEL.txt.

## 21:0x  The resume brief: `s547/resume-1205.md`
* TWO at a time (the default): both batches now, s546a merges first, s546b works in two parts around that merge.
* What the brief rules beyond the STOP.md files:
  - s546a's owed fix (#6003 for a v1-owned signature sub) is APPROVED as planned in `_with_bucket` (the nested named
    sub's hoist as one mechanism), with its breaking shape named -- a compile-time form inside the sub that names one
    of the sub's lexicals -- and the decision rule fixed before the measurement (base = perl and tree not: narrow or
    stop; base wrong and tree tidy: one listed entry; tree silently wrong where base was loud: stop).
  - **s546a's generation moves v2-18500 -> v2-18510**: the fix changes emission after module caches were written at
    v2-18500 by the intermediate tree (the confined warm-up, `~/.pcl-cache`); a run reading one would measure the old
    compiler.  The warm-up is re-taken.
  - The intermediate `PWC-A: 452` history row is replaced by edit with the final run's.
  - s546b part 1 (no rebase): the two legs again, the seven one-file companion runs, ir-conform, the record drafts;
    part 2 after "main is now <sha>": rebase, v2-18600, corpus-diff / emission-ab against the new base (the wide A/B
    stands when they read the same one file), sweep, PWC-IN and PWC-A, the companion quick, the full gate, then the
    mirror.  Its Rosetta run is dropped (the merge gate's).
  - The companion runs take `PCL_SESSION=s547`.

## 21:1x  s546a and s546b RESUMED (new Opus agents on `resume-1205.md`); the brief commit pushed (`8d90639d`)

## 21:2x  THE REVIEW PROBES of s546b, taken ahead of its merge (perl -> main -> tree `c2c475e7`; one shape per fix: the one it could break)
Probe files and outputs: `~/pcl-agent-scratch/s547/review/pb/`.
* `b1` (#6040): divides after every closer I could spell (`$a[0] /2;  my $q = 1/ 2;` on one line, a hash subscript's
  `}`, `@{$r}[0] / 2`, `$#{$r} / 1`, a list slice, `do { 8 } / 2`, `sub { 8 }->() / 2`, a `/` inside a string and a
  comment after a divide) and matches after an opening `[` (constructor, subscript, nested, beside a divide in the
  same brackets).  perl = tree on every row but one; main DROPS three statements (the bug).  **The one row:
  `[ //, 1 ]` after an earlier successful match -- perl reuses the last successful pattern (`a 1`), PCL matches the
  empty pattern (`1 1`): task #1916, open, a listed quirk of the empty pattern; main cannot reach the row.  Not this
  batch's.**
* `b2` (#6041): one name under three sigils, each declared once, each captured by a sub and named in eval texts in
  every spelling of an element (`$h[0]` `$#h` `@h{'a'}` `${h}->[0]` `$$h[0]` `"$h[1]$h{a}$$h[0]"`), and closures made
  in a loop over three fresh sigils of one name with an eval text: main REFUSES (`file lexical 'h' captured by sub
  fa`), tree = perl.
* `b3` (what the refusal exists for): `my $n` declared twice, each declaration captured, beside `@n`: main and tree
  both REFUSE loudly (`captured by sub g1`); perl prints `1232`.  The refusal stayed where it is needed.

## 21:4x  KIND 3's RULE OF THE DRAW fixed and briefed: `s547/s547a-prompt.md` (nothing fetched yet)
* Read first, as the method review's section 6 asks: PerlOnJava's `dev/tools/cpan_random_tester.pl` (2,628 lines) and
  its report directory.  It draws random MODULES from `02packages`, installs each through its own CPAN client with
  its dependencies (each dependency a data point), keeps per-module PASS / FAIL / SKIP / PERL-FAIL files that are
  updated on re-test, and runs standard perl as the oracle for the failures only.
* What the brief keeps of it: the index as the frame, a perl oracle, "perl itself fails" as a bucket, hard caps.
  What it changes: the unit is the DISTRIBUTION (a module draw weights by package count and by being depended on);
  the sample is a hash order over distribution names, run ONCE, half B never fetched; perl runs every file BEFORE
  PCL does (an expectation); the comparison is perl's output byte for byte, per file, counted per distribution.
* The first step of the kind is the distributions that need nothing but core perl (no XS, `lib/` + `t/*.t`, every
  `requires` of runtime / build / test core in this perl): no installer on either side, no `Makefile.PL` run.  The
  build reports which twenty modules refuse the most distributions -- the list a later step with dependencies starts
  from.  150 distributions admitted or 1,500 walked; two per author; twenty files per distribution.
* It starts when a slot frees (TWO at a time); its one run waits for both fix batches' merges AND the round.
