# s548c AMENDMENT (s549, 2026-12-08) -- member 6: **#6140**, `diag` and every failure diagnostic go where perl's go

Ruled by the owner at the end of s548 (the task `~/.claude/tasks/pcl/6140.json` holds the ruling: read it WHOLE first).
This file ADDS a sixth member to `s548/s548c-prompt.md`; everything in that brief holds, and where the two differ this
file wins.  Member 6 comes AFTER member 5 and BEFORE the end bars, so every end bar of the brief (the sweep, the
companion quick, the board files, the ONE tuned CPAN-R run, the full gate) is taken once, on the tree that has all six.
Cap: ~40k tokens of reduction; past it, write what you measured into the task as "what NOT to retry", FLAG it, go on
with the bars for members 1-5.

## What changes
PCL's TAP layer writes every line, diagnostics included, to ONE stream (`cl/pcl-test.lisp` `%tap-out`; `*tap-stream*`
= Test::More's dup of descriptor 1).  perl writes them to TWO.  The new DEFAULT is perl's:

| line | perl (read the source, do exactly this) | stream |
|---|---|---|
| `ok` / `not ok` / the plan / `Bail out!` / a skip reason / `# Subtest: NAME` / `note` | Test::Builder `output` | STDOUT side, as today |
| `diag`; a FAILING row's `#   Failed test ...` and its got / expected lines; the ending's `# Looks like ...`, `# No tests run!`, `# Tests were run but no plan ...` | `failure_output` | **the STDERR side** |
| the same lines for a row inside a TODO (`diag` under `$TODO` too) | `todo_output` | STDOUT side |

* **The STDERR side, per personality -- the SAME split `*tap-stream*` already makes for STDOUT.**  Test::More /
  Test::Simple: a dup of descriptor 2 taken where the dup of descriptor 1 is taken (`%tap-open-stream`: Test::Builder
  does `open $Testerr, ">&STDERR"` at load), autoflushed.  perl's core `t/test.pl` personality: the CURRENT STDERR
  (its `_diag` is `$TODO ? _print : _print_stderr`).  Both sides are flushed per line, so a run with `2>&1` keeps
  perl's order.
* **ONE decision point.**  `%tap-out` stays the one writer; the choice of stream is ONE function (kind of line + TODO
  state + the switch -> stream) that the ~18 diagnostic call sites reach by saying WHAT they write, not WHERE (rule 11:
  no second writer, no per-site `if`).  The subtest indentation is unchanged on both streams.
* The ORACLE for which line is which: perl's own `Test::Builder` / `Test2::Formatter::TAP` (`print` picks `OUT_ERR`
  for debug info unless the event has amnesty = TODO) and `t/test.pl`'s `_diag`.  Known and NOT a goal: Test2's extra
  `"\n"` on STDERR before a failure under `HARNESS_ACTIVE` -- port it only if it is one line at the decision point,
  else say so in `docs/tap-assertion-audit.md`.
* s548c's own note under member 2 ("Not this member: `#   Failed (TODO) test` lines on STDOUT for a failing TODO row")
  IS this member now: print what perl prints, on the stream perl uses.

## THE SWITCH -- the three instruments keep today's stream, so no baseline moves
`PCL_TAP_DIAG=stdout` puts every diagnostic back on the TAP stream, byte for byte as today; `stderr` (or unset) is
the default above; any other value DIES at the first TAP line naming the two legal values (as `PCL_OPT` does for a
typo).  It is an ENVIRONMENT variable on purpose: a test's child processes inherit it.  Read once per process.
* Set (`$ENV{PCL_TAP_DIAG} //= 'stdout';`, with one comment line citing #6140 / #3241) by exactly the runners whose
  verdicts read diagnostics from the TAP stream: `tools/sweep-perl-tests.pl`, `tools/run-perl-suite.pl`, and the
  board's `tools/run-dist-t.pl` / `tools/cpan-scoreboard.pl` (find the ONE place each of them builds a child's
  environment; if two of them share a library call for that, set it there once).  NOT in `tools/lib/PCLSbcl.pm`, and
  NOT in `tools/everyday-smoke.pl`, `tools/rosetta-corpus`, `tools/ir-conform`, `./pcl`, `./runpcl`: those measure
  or are the product, and get perl's behaviour.
* NOT the other shape (runners reading STDERR): ruled out -- a diagnostic can no longer be tied to its row by position
  once the streams are separate.

## TO PROBE FIRST (before any edit): a program that REDIRECTS the builder's output
`Test::Builder->failure_output` / `todo_output` / `output` are stubs today (`cl/pcl-test.lisp` ~line 2031: they ignore
their argument and answer the box "STDOUT" / "STDERR").  While everything went to STDOUT, a test that says
`Test::More->builder->failure_output(\*STDOUT)` was right by accident; with the new default an IGNORED setter becomes a
silent wrong.  The cheap measurement first, written into STOP.md:
1. Count the CALLS WITH AN ARGUMENT, per spelling of the argument (`\*STDOUT`, `*STDERR`, a lexical handle, a file
   name, a scalar reference) in: the board distributions' `t/` and `lib/` (`cpan-tests/`: 21 files name these
   methods), `perl-tests/`, perl's own `t/`, the CPAN-R corpus (`~/.pcl-cache/cpanr/corpus/cpanr`), the two PWC
   corpora and Rosetta.  Also who calls `Test::Builder::Tester` / `Test::Tester` (PCL ships no shim for either:
   say what happens today when one is `use`d -- perl's own copy transpiled, or a refusal).
2. The rule that follows (rule 12's boundary: an effect that is not carried out ANNOUNCES itself):
   * a setter given a FILEHANDLE (a glob, a glob reference, an IO object, a lexical handle) is made REAL: the three
     outputs become three settable streams read by the decision point, and the getter answers what was set (the
     `binmode(Test::More->builder->failure_output, ':utf8')` idiom must keep working -- probe it on perl first);
   * a spelling you count in FEWER than 2 programs (a file name, a scalar reference -- perl's `_new_fh` opens them)
     may be left: then the setter ANNOUNCES once on STDERR (`PCL: Test::Builder->failure_output(<kind>) is not
     supported ...`), gets a `docs/not-supported.md` entry (an `ns-` id) and a task in your range with `frequency`;
   * with the switch on (`PCL_TAP_DIAG=stdout`) a redirected output behaves as it does on the BASE (ignored: the
     instruments' baselines were measured that way) -- say so in the entry.
3. `Test::Builder::Tester`: measure only (does a board / CPAN-R file that uses it move, with the switch on and off);
   making it work is NOT this member -- a task in your range with the reproducer if it differs.

## The probe table (ONE, perl / base / tree, STDOUT and STDERR compared SEPARATELY, and exit status)
{`diag`, `note`, a failing `ok` / `is` / `like` / `is_deeply` / `isa_ok` / `cmp_ok`, `pass`, `fail`, `BAIL_OUT`,
`skip`, `todo_skip`, `explain` through `diag`} x {top level, inside a subtest, inside a `TODO:` block with `local
$TODO`, inside `todo_start` / `todo_end` if the layer has them} x {`tests => N` right, too few run, too many run,
`done_testing`, `no_plan`, no tests run, `skip_all`, a `die` before the end, `exit 3`}; a program that re-opens or
closes STDERR before a failing row (the dup must survive, as #3530's does for STDOUT); `2>&1` order for three
interleaved `ok` / `diag` pairs; a child (`system`, a pipe open) that runs a failing Test::More program; the redirect
spellings of "TO PROBE FIRST"; the `t/test.pl` personality: `diag`, `note`, a failing `is`, the same under `$TODO`.
The census's own reproducer (`repro/t2.t` in the archive the brief names) is row one.
**The inverse, with the switch ON:** over this table, over your probe tables m1 .. m5 and over the board files of the
brief's bar, STDOUT and STDERR of the tree are byte-identical to the tree at the commit BEFORE member 6.  That
identity, not a verdict count, is what shows the instruments cannot move.

## Rows that assert the old stream (the expectation-rewrite rule holds word for word)
About eight rows in `Pl/t/tap-assert-01.t` / `Pl/t/tap-exit-01.t` assert diagnostics on STDOUT; the full gate may show
more (a `test_transpile` row whose subject uses Test::More and now AGREES with perl is a FIXED row, say which).  Each
rewritten row: the new text is perl-probed, the diff is exactly the stream, the row is STRENGTHENED (it asserts BOTH
streams' content, not only that STDOUT lost a line), and a guard row lands in the same commit: (a) the census
reproducer, STDOUT and STDERR against perl; (b) the switch: `PCL_TAP_DIAG=stdout` gives the old single stream;
(c) a typo'd value dies naming the legal ones; (d) a failing row inside TODO keeps its diagnostics on STDOUT.  Each
new row fails on the base.  An `ir-conform` fixture whose recorded STDOUT held a diagnostic is re-recorded only after
perl agrees with the new STDOUT (say which fixtures).

## Bars this member ADDS to the brief's
* The RUNNER row of WHAT TO RUN WHEN (three runners changed by one line each): `PCL_SHOW_SBCL=1` before / after for
  one file of each -- the SBCL command is unchanged, the environment gains the one variable.
* The sweep and the companion quick are already yours: both with **ZERO movers** from this member.  A mover is read
  for its cause; "a child lost the switch" (a test that empties `%ENV` before it spawns) is a cause to name, not to
  bless.
* The board: the brief's one-file runs (at most 40 files) base vs tree, plus the raw-STDOUT identity above for them.
  The whole board's tree half is the ROUND's (the reviewing session, on merged main), not yours.
* The tuned CPAN-R run (the brief's ONE run, now after member 6): the 33 comment-only files of 32 distributions are
  expected identical -- every `#6140` row of `baselines/cpanr-causes.tsv` leaves by edit, or is re-keyed to the NEXT
  cause it shows (an existing key, or a task in your range with a reproducer of your own).  Report `CPAN-R:` and
  `files:` BEFORE -> AFTER, and how much of the movement is this member's (the census estimated 63 -> about 85).

## Records this member adds
`docs/tap-assertion-audit.md` (the two streams, the decision point, the switch, the redirect rule);
`docs/test-infrastructure.md` (the switch and who sets it); `docs/DECIDED.md` `## s548c` (one line: #6140, default =
perl's streams, `PCL_TAP_DIAG=stdout` for the three instruments); the `%tap-out` docstring (it says the opposite
today); `docs/not-supported.md` for an announced redirect spelling; the task #6140 DONE with its rows.  In your final
report: the ONE line `CLAUDE.md` "Quick Reference" should gain for the switch (the reviewing session adds it).
