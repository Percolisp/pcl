# s558h -- THE HARNESS BATCH: **#9184** (an uncaught PCL-internal error is ONE tidy line; RULED s557), **#8562** (the test.pl stub lacks `display_rx`: 3,348 rows of perl's `t/re/reg_mesg.t` never print), **#8561** (perl's `t/re/uniprops01.t` .. `10.t` never run: the shadow tree offers an empty `../lib`).  A RUNNER AND HARNESS change: it moves what the instruments print, so it merges BEFORE the session's round and its companion bar is `--all --quick`.

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558h**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9490-9509**.  Generation **v2-27050** (reserved: taken only
if what the compiler emits changes; say which it was).

**Your frame is `briefs-and-rules-for-claude-subagents/s556/fix-frame-r1.md`: read it WHOLE first** -- with these
changes: the box's MEMORY rules are those of `s556/resume-after-kill.md` "The frame" (every probe through
`~/pcl-agent-scratch/s513/probe.sh CMD`, ONE at a time; every gate / sweep / companion / table run through
`HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s558h-<name> leg LOG CMD` in the background, ONE leg of yours
running or queued at a time; sweeps `--jobs 4`; the companion `--all --quick --jobs 4` as ONE bounded leg, never
exclusive today); the rulebook `s473/COMMON.md` WHOLE; FIRST ACTION your exact model id into
`scratch/s558h/MODEL.txt`; keep `scratch/s558h/STOP.md` current after every step.  **Your worktree was cut from an
OLD commit: your first git command is `git -c rerere.enabled=false rebase main`** (alone in its command; main is
MAIN-READY-220 `bc6b0e2ba`, v2-26800, or later).

**READ, in this order:** #9184, #8562, #8561 WHOLE (`~/.claude/tasks/pcl/NNNN.json`); #1427 and #9300 (what s557y
did and left); `docs/uncaught-errors.md` WHOLE (the census: 177 sites, 138 INTERNAL; s557y's conversion of the PERL
ones); `docs/tap-assertion-audit.md` and `docs/test-infrastructure.md` (before touching `cl/pcl-test.lisp` or
`perl-tests/t/test.pl`); CLAUDE.md "WHAT TO RUN WHEN" rows `harness` and `runners` and the same rows of
`docs/claude-md/REFERENCE.md`; `tools/lib/PCLSbcl.pm` (a runner chooses WHAT to load, never HOW SBCL starts);
`docs/test-debugging-runbook.md` section 6 (baselines are edited ROW BY ROW).

## The members, each its own commits, in this order

1. **#9184** (runtime + runners, ONE commit for the pair as the ruling says): an uncaught INTERNAL error prints ONE
   line `PCL internal error: <first line of the condition's text> at FILE line N.`; the backtrace only under
   `PCL_BACKTRACE=1`; exit status 1 KEPT; inside an `eval` nothing changes; the hook is armed at START (today it is
   armed in `%p-die-error`).  `tools/sweep-perl-tests.pl` and `tools/run-perl-suite.pl` learn the new words for
   NAMING a crash in the same commit and set `PCL_BACKTRACE=1`; `tools/rosetta-corpus`, `tools/run-dist-t.pl`,
   `tools/everyday-smoke.pl` and `tools/closed-set/ClosedSet.pm` are READ for the old text (`Unhandled ...`,
   `While evaluating the form`) and taught where they key on it.  THE THREE ENTRY POINTS must agree: `./runpcl`
   (a `--load` of emitted text), `pcl` / `pclperl` (the cached script road), and the module / `require` road -- a
   table of an internal error raised at file level, in a sub, in a `BEGIN`, in a required file, in an `eval` (must
   be trapped as today), under `PCL_BACKTRACE=1` and without: text on STDERR, exit status, nothing on STDOUT lost
   (buffered output before the error is flushed as perl would: say what perl does for a die there and match it).
   **A way to RAISE an internal error in a test without test code in production files** (the owner's rule): find a
   real one (a rule-12 die with an input the gate can build -- the census lists them), do not add a hook.
   Guard rows in the `Pl/t` file that holds s557y's uncaught-error rows.
2. **#8562**: perl's `display_rx` into the stub `perl-tests/t/test.pl` (a diagnostic, never a verdict), then the
   ONE-FILE run of `re/reg_mesg.t` (`tools/run-perl-suite.pl --jobs 1`): the rows that appear get their OWN causes
   in `baselines/perl-suite-fails.tsv` BY EDIT (a cause per cluster: an open task, an `ns-` id, or ONE new task per
   new cause with its smallest reproducer -- most of the file tests the TEXT of regex compile errors: read
   `docs/not-supported.md` on error-message text before filing; a count is not a finding).  `re/pat_advanced.t`
   beside it (#1590: every stub line cost it heap): its row counts before and after.
3. **#8561**: decide by MEASUREMENT what the ten files can be -- with `lib/unicore/TestProp.pl` in reach of the
   shadow (that ONE file, not perl's `lib/`: #136's reason stands), one chunk (`TESTCHUNK=1`) under a generous
   timeout registered in `baselines/perl-suite-timeouts.tsv`: does it print rows at all, in what time and memory
   (a bounded leg; it was 600 s without a row in s556u)?  If a chunk runs: the ten files enter the companion with
   their rows' causes.  If the wall stands (one 9.8 MB file transpiled whole): the ten files are keyed ONCE, at
   file level, on a task that says what the wall is (the transpile time and heap of a 170,050-line file: a
   `size-limits` task with the measurement -- look for an existing one first), and the 324,376-row shortfall is
   re-keyed off the stale causes.  Either is a good result; do not start a compiler change for it.

## Bars (a harness AND a runtime change: both rows of the table apply)

- Per member the targeted gate; at the end, one leg at a time: the FULL gate; the FULL sweep (`--jobs 4`; the
  sweep's verdicts compared FILE BY FILE against main's: a file whose crash NAME changed because of #9184 is
  named, and `baselines/fail-baseline.tsv` rows are edited one by one where the recorded text changed);
  **the companion `--all --quick --jobs 4`** with every mover named and its cause (a `--quick` NOT-RUN row is never
  a mover); `PCL_SHOW_SBCL=1` before / after diff for both runners (no change in HOW SBCL starts beyond the one
  environment variable); `tools/ir-conform --jobs 2`; everyday on the SECOND run; Rosetta at `--jobs 2` (NEW 0);
  closed sets `--quick` under a `timeout`; `prove tools/t/` files of every tool you touched.
- `docs/uncaught-errors.md` (the internal half: what prints, the switch), `docs/test-infrastructure.md`, one line
  each in `docs/DECIDED.md`, a session-log section.  An agent never sets a task `completed`: `fixed_by` + a DONE
  note.  A neighbour is FILED (your range), not fixed.
- Batches in flight in your files: s558b (`cl/pcl-runtime.lisp`, the stash), s557u and s557p (runtime, other
  regions), s558a (`p-loc-save`).  None touches the runners or the test layer.  THE STACK RULE: your sweep runs on
  a tree that holds every batch merged before it; rebase when otherwise finished.

Final message SHORT, `TRAIN-READY: <sha>` first (or `NOT READY` / `QUESTION:`): per member what was built and its
table / counts (#9184: the entry-point table; #8562: rows that appeared, by cause; #8561: runs or the wall, with
the measurement); the sweep's file-by-file verdict changes; the companion's movers; each bar with its number and
the sha it ran on; which of main's batches your sweep held; what you could not verify.
