# s558e -- THE HEAD OF CPAN-D4 (the fresh draw of kind 4 run today, `docs/rosetta-plan.md` 10j): four ORDINARY causes -- **#9431** (SILENT: in a sub whose SIGNATURE has a DEFAULT, an inner anonymous sub with its own `my $x` returns the OUTER `$x`), **#9430** (LOUD, breaks 2 distributions: an assignment to a `my` inside parentheses as the condition of a statement modifier, `$r++ while ($n >>= 1);`, dies "Modification of a read-only value attempted"), **#9432** (LOUD: `defined &$g` / `exists &$g` with `$g` a reference to a glob die "Not a subroutine reference"), **#9433** (LOUD, 11 files: a method called during a module's compile phase that the class itself defines further down dies "Undefined subroutine" instead of reaching the parent's -- `package P; use base 'B'; sub isa {...}`).

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558e**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9550-9569**.  Generation **v2-27200** (taken if what the
compiler emits changes: members 1 and 2 will; say which it was).

**Your frame is `briefs-and-rules-for-claude-subagents/s556/fix-frame-r1.md`: read it WHOLE first** -- with these
changes: the box's MEMORY rules are those of `s556/resume-after-kill.md` "The frame" (every probe through
`~/pcl-agent-scratch/s513/probe.sh CMD`, ONE at a time; every gate / sweep / table run through `HEAVY_BOUNDED=1
~/pcl-agent-scratch/s513/heavy.sh s558e-<name> leg LOG CMD` in the background, ONE leg of yours running or queued at
a time; sweeps `--jobs 4`); the rulebook `s473/COMMON.md` WHOLE; FIRST ACTION your exact model id into
`scratch/s558e/MODEL.txt`; keep `scratch/s558e/STOP.md` current after every step.  **Your worktree was cut from an
OLD commit: your first git command is `git -c rerere.enabled=false rebase main`** (alone in its command; main is
MAIN-READY-222 `05138564b`, v2-26950, or later).

**READ, in this order:** the four tasks WHOLE (`~/.claude/tasks/pcl/NNNN.json`: each holds its smallest reproducer;
its WHERE is a lead); `docs/rosetta-plan.md` 10j and `baselines/cpandd-causes.tsv` (the rows keyed on them); then
per member, BEFORE probing, by CLAUDE.md's lookup order (DECIDED, not-supported, the deep-dive):
- **#9431** (mechanism `lexical-cell-identity`): `docs/var-handling-review-s379.md`, `docs/closure-lexical-scoping.md`,
  `docs/parser-review-s525.md` section 5 (STANDING RULE: no new scope walk, no new suffix family, no new repair
  pass -- the fix is in the ONE resolver / `Pl/Binder.pm`, found by asking why the signature default changes what
  scope the inner `my` is declared in), and s558a's commit on main (`git log --oneline --grep s558a`: it touched
  how a sub with a signature default is lowered, #9341 -- read what it did; your bug is older, but the code moved).
- **#9430** (mechanism `raw-slot-verdict`): `docs/raw-slot-verdict-design-s557.md` WHOLE and VarAnnotator's verdict
  (`docs/codegen-review-s526.md` on its verdicts): a `my` that is WRITTEN in a condition must not get a read-only
  or raw rendering there -- find which asker says "not written" for `( ASSIGN-OP )` under a modifier; the standing
  rule: a detector, its rewriter and its promoter share ONE resolver.
- **#9432**: `docs/method-lookup-eval-s534.md`; the runtime's `defined &X` / `exists &X` entry -- rule 12: the
  referent kinds are a closed set (a code ref, a glob, a glob ref, a name, a stub): the table says which perl
  answers and which it dies on.
- **#9433**: `docs/declaration-ordering.md`, `docs/method-lookup-eval-s534.md`, CLAUDE.md rule 3 (compile-time
  visibility): what is visible of a class's OWN later subs while its `use` lines run -- perl: nothing yet, so the
  parent's method is reached; PCL: find whether a stub of the later sub is already installed and shadows the parent.

## The members, each its own commits, each probed perl -> base -> tree

0. **A cell table per member FIRST, on the base** (perl 5.40.3 the oracle, by VALUE; a line that is not valid perl
   is no cell).  #9431: signature with / without a default, the default a constant / an expression / a call / a
   closure; the inner sub anonymous / named / a `do` block / a `map` block / an `eval` block, each with its own
   `my` of the outer name, of another name, none; the outer variable declared before / after the inner sub, a
   parameter itself shadowed; read, written, returned in a list, captured by a third sub.  #9430: every assignment
   operator (`=`, `+=`, `-=`, `>>=`, `.=`, `||=`, `//=`, `++`, `--`) of a `my` scalar / an element / a global, in
   the condition of `while` / `until` / `if` / `unless` as a MODIFIER and as a block statement, with one pair of
   parentheses, two, none; the variable read after the loop.  #9432: `defined` / `exists` of `&$x` for `$x` a code
   ref, `\*foo`, `*foo`, a name string (strict refs off and on), `*foo{CODE}`, undef, a glob with no sub, a blessed
   code ref, an object with `&{}` overloading.  #9433: the later sub's name called as a class method / an instance
   method / `can` / `SUPER::` in a `use` line's import, a BEGIN block, a `use base` / `use parent` line, at file
   level before the definition (run time: the sub IS defined then -- the cell that must not change).  Counts on the
   base: equal / silent / loud.
1. **#9431**, 2. **#9430**, 3. **#9432**, 4. **#9433** -- a member whose bar is not green is left out and said so,
   with its measured cause in the task.  For 1 and 2: `tools/corpus-diff.pl` with EVERY moved file explained (a fix
   of a wrong verdict moves only the shapes the table names; READ the SILENT-DROP line) and `tools/emission-ab.pl
   --ref <base sha> lib/**/*.pm`; the hot paths must not move -- a `while ($i < $n)` loop over a raw `my`, a sub
   with a plain signature: name the bench rows and give base / tree ratios, interleaved three times.
   For 4: if the cause is WHEN a named sub becomes visible (rule 3's `eval-when`), the change is at the heart of
   compile-time visibility: state the rule in `docs/ir-spec.md` and probe the cases it would BREAK (a BEGIN block
   that calls a sub defined ABOVE it must still work; a sub called before its definition at RUN time; `use
   constant` names used below; prototypes of subs defined later are NOT applied to earlier calls in perl).

## Bars

- Per member the targeted gate and guard rows by VALUE in an existing `Pl/t` file of its area (each fails on the
  base; rule 6: watch the file's run time).  At the end, one leg at a time: the FULL sweep (`--jobs 4`; name
  resolution and scoping changed: THE SWEEP IS THE GATE; read `TOTAL passing`, LOST, DROPS); the FULL gate;
  `tools/gate-set-scan.pl` base against tree over both populations if a checker or a refusal widened;
  `tools/ir-conform --jobs 2`; `tools/ir-host-leak.pl`; everyday on the SECOND run; Rosetta `--jobs 2` NEW 0; closed
  sets `--quick` under a `timeout`; the ONE-FILE re-runs of the `cpandd-causes.tsv` rows keyed on your tasks
  (CONFINED, as that corpus runs): an identical row LEAVES by edit citing s558e, one that still differs gets its
  NEXT cause.  All three artifacts regenerated on the final rebased tree.
- `docs/ir-spec.md` for a semantic change, one line each in `docs/DECIDED.md`, a session-log section.  An agent
  never sets a task `completed`: `fixed_by` + a DONE note.  A neighbour is FILED (your range), not fixed.
- In flight in your files: s558d (place lowering step 3: `Pl/ExprToCL.pm`'s backslash code, `Pl/Place.pm`), s557p
  (imports: `Pl/Environment.pm`), s558b / s558c / s558h (`cl/pcl-runtime.lisp`: the stash maker; `open` modes,
  numeric coercion, **the sub value #9401 -- `\&f` before `sub f`: it meets your member 4 if the answer is a stub;
  read its STOP.md in the worktree list before you design member 4, and say in your report what you found**).
  THE STACK RULE: your sweep runs on a tree that holds every batch merged before it; rebase when otherwise finished.

Final message SHORT, `TRAIN-READY: <sha>` first (or `NOT READY` / `QUESTION:`): per member the table's counts
base -> tree and what was built or why it stopped; corpus-diff's moved files; the cost ratios; each bar with its
number and the sha it ran on; which of main's batches your sweep held; the sample rows that left; what you could
not verify.
