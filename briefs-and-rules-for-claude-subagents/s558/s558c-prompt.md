# s558c -- THE HEAD OF CPAN-R5 (the fresh draw of kind 3 run today, `docs/rosetta-plan.md` 9o): four ORDINARY causes, two of them SILENT WRONGS -- **#9401** (`\&f` taken BEFORE `sub f` is another reference than `\&f` taken after: a hash keyed by the reference misses), **#9408** (an append-dup: two-argument `open $g, ">>&STDOUT"` writes a FILE named `&STDOUT`; the three-argument `'>>&'` / `'>>&='` die "Unknown open() mode"), **#9407** (an integer product past 1.8e308 ends in a raw Lisp FLOATING-POINT-OVERFLOW with a backtrace; perl: Inf), **#9409** (an unknown `POSIX::NAME` dies with another text than perl's, and IPC::System::Simple reads that text: 14 files).  RUNTIME and SHIM; nothing in the parser.

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558c**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9510-9529**.  Generation **v2-27100** (reserved: taken ONLY
if what the compiler emits changes or a cached module's meaning does -- say which it was).

**Your frame is `briefs-and-rules-for-claude-subagents/s556/fix-frame-r1.md`: read it WHOLE first** -- with these
changes: the box's MEMORY rules are those of `s556/resume-after-kill.md` "The frame" (every probe through
`~/pcl-agent-scratch/s513/probe.sh CMD`, ONE at a time; every gate / sweep / table run through `HEAVY_BOUNDED=1
~/pcl-agent-scratch/s513/heavy.sh s558c-<name> leg LOG CMD` in the background, ONE leg of yours running or queued at
a time; sweeps `--jobs 4`); the rulebook `s473/COMMON.md` WHOLE; FIRST ACTION your exact model id into
`scratch/s558c/MODEL.txt`; keep `scratch/s558c/STOP.md` current after every step.  **Your worktree was cut from an
OLD commit: your first git command is `git -c rerere.enabled=false rebase main`** (alone in its command; main is
MAIN-READY-221 `364218058`, v2-26850, or later).

**READ, in this order:** the four tasks WHOLE (`~/.claude/tasks/pcl/NNNN.json`: each holds its smallest
reproducer and a WHERE that is a lead, not a finding); `docs/rosetta-plan.md` 9o (the census these came from) and
`baselines/cpanre-causes.tsv` (the rows keyed on them); per member the doc of its area BEFORE probing, by the
lookup order of CLAUDE.md (DECIDED, not-supported, the deep-dive): **#9401** -- `grep -n 'coderef identity\|code
cell\|sub value' docs/DECIDED.md`, `docs/ir-spec.md` on a sub's value (the function cell, `p-sub`, what `\&f`
returns for a sub not yet defined: a STUB that perl later fills IN PLACE -- the reference stays the same object),
`docs/method-lookup-eval-s534.md`, `docs/declaration-ordering.md`; **#9408** -- `docs/tie-aggregates.md` (an I/O
builtin's entry), the open-mode dispatch in `cl/pcl-runtime.lisp` (rule 12: the mode table is a closed set -- read
perl's `perlfunc` open for EVERY dup spelling: `>&`, `<&`, `>>&`, `+<&`, `+>&`, `+>>&`, each with `=`, with a
handle, a bareword, a number, and two- and three-argument forms; `docs/closed-set-reads-s543.md` if a table of
open modes exists -- ADD cells there in a tools-only commit and key the differing ones); **#9407** --
`docs/uncaught-errors.md` and the numeric model in `docs/ir-spec.md` (integers are bignums in PCL where perl
overflows to a double: `docs/not-supported.md` on integer width -- what is LISTED stays listed; the bug here is
the untidy raise and the missing Inf at the coercion to a double, not the bignum); **#9409** --
`docs/shipped-modules.md` and `lib/POSIX.pm` (rule 9a: one module's behaviour lives in its shim; the text perl's
POSIX AUTOLOAD croaks is the shim's to say).

## The members, each its own commits, each probed perl -> base -> tree

0. **A cell table per member FIRST, on the base** (perl 5.40.3 the oracle, by VALUE; a line that is not valid perl
   is no cell): #9401 -- `\&f` before / after the definition, at file level, in a `BEGIN`, in another sub, through
   `\&{"f"}`, `\&P::f` of another package, `*f{CODE}`, `defined &f` / `exists &f` before and after, a sub defined by
   a glob assignment later (`*f = sub {...}`: perl gives ANOTHER reference -- the cell that must NOT become equal),
   a sub REdefined (`sub f` twice, `no warnings 'redefine'`: same reference in perl), a forward declaration
   `sub f;`, calling through the early reference after the definition, `==`, `eq`, as a hash key, `refaddr`;
   #9408 -- the dup table above crossed with what is then written and where it lands; #9407 -- where a too-large
   integer meets a double (`+ 0.5`, `* 1.0`, `/`, `**`, `sqrt`, `sprintf '%g'` / `'%e'` / `'%d'`, `int`, a
   comparison with a float, `pack 'd'`) and the negative side; #9409 -- the unknown name called as a function, as
   a method, through `POSIX->can`, imported by name (perl dies at `use` with ANOTHER text: probe), and a known name.
   Counts on the base: equal / silent / loud.
1. **#9401** FIRST and alone, because it may be structural: if the fix is "the early reference and the later
   definition share ONE function object" at the one place a named sub is installed, build it with its breaking
   cells green (the glob-assignment cell stays different; a redefinition keeps identity; speed of a CALL through a
   name unchanged -- say the emission or runtime path touched and time a 2M-call loop base against tree, best of
   4).  If the table shows it needs a change to what the compiler EMITS for every sub, STOP that member: write the
   design into the task (what is emitted today, what would be, the cost), and go on -- it is then the owner's
   generated-code talk, not yours.
2. **#9408**: the missing arms of the open-mode dispatch, every one from the table; a mode outside perl's set dies
   as perl does (rule 12).  The two-argument form must never create a file named after a dup spelling.
3. **#9407**: a tidy, perl-shaped result at the coercion (Inf / -Inf as perl gives for the same program), never a
   Lisp condition; no cost on the fixnum or double fast paths (say where the check sits and why a hot loop does
   not meet it).
4. **#9409**: the shim says what perl's POSIX says, in the places the table shows.

## Bars

- Per member the targeted gate and guard rows by VALUE in an existing `Pl/t` file of its area (each row fails on the
  base).  At the end, one leg at a time: the FULL gate; the FULL sweep (`--jobs 4`; read `TOTAL passing`, LOST,
  DROPS); `tools/ir-conform --jobs 2`; corpus-diff and emission-ab only if anything under `Pl/` changed; everyday on
  the SECOND run; Rosetta `--jobs 2` NEW 0; the ONE-FILE re-runs of the `cpanre-causes.tsv` rows keyed on your
  tasks (`tools/rosetta-corpus --corpus cpanre run <file>` CONFINED as that corpus runs) -- a row that is now
  identical LEAVES the table by edit citing s558c, one that still differs gets its NEXT cause; closed sets
  `--quick` under a `timeout`.
- `docs/ir-spec.md` for any semantic runtime change, one line each in `docs/DECIDED.md`, a session-log section.
  An agent never sets a task `completed`: `fixed_by` + a DONE note.  A neighbour is FILED (your range), not fixed.
- In flight in your files: s558b (`cl/pcl-runtime.lisp`, the stash maker), s558h (the uncaught INTERNAL error's one
  line: #9407's raise is a PERL-level result after your fix, not an internal error -- do not build a second
  printer), s557p (imports).  THE STACK RULE: your sweep runs on a tree that holds every batch merged before it;
  rebase when otherwise finished.

Final message SHORT, `TRAIN-READY: <sha>` first (or `NOT READY` / `QUESTION:`): per member the table's counts
base -> tree and what was built or why it stopped; the cost numbers; each bar with its number and the sha it ran
on; which of main's batches your sweep held; the sample rows that left; what you could not verify.
