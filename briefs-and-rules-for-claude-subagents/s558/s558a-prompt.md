# s558a -- THE LINE REGISTER, what s557x left: **#9290** and **#9291**, two ORDINARY SILENT WRONGS (`caller`, `die`, `warn`, `__LINE__` name the wrong line), with **#9292** (the same rule, rare) and **#9293** (rare) if they fall to the same place

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558a**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9340-9359**.  Generation **v2-26950**.

**Your frame is `briefs-and-rules-for-claude-subagents/s556/fix-frame-r1.md`: read it WHOLE first** -- with these
changes: the box's MEMORY rules are those of `s556/resume-after-kill.md` "The frame" (every probe through
`~/pcl-agent-scratch/s513/probe.sh CMD`, ONE at a time; every gate / sweep / table / sample run through
`HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s558a-<name> leg LOG CMD` in the background, ONE leg of yours
running or queued at a time; sweeps `--jobs 4`); the rulebook `s473/COMMON.md` WHOLE; FIRST ACTION your exact model
id into `scratch/s558a/MODEL.txt`; keep `scratch/s558a/STOP.md` current after every step (another agent must be able
to resume from it).

**Your worktree was cut from an OLD commit: your first git command is `git -c rerere.enabled=false rebase main`**
(alone in its command; main is `2e7fb5178` or later and holds s557x = #9200, v2-26650).  Verify with
`git log --oneline -1 main` and `git merge-base HEAD main`.

**READ, in this order:** #9290, #9291, #9292, #9293 WHOLE (`~/.claude/tasks/pcl/NNNN.json`; their WHERE and leads are
by the hand that built #9200 -- a lead, not a specification); s557x's STOP file and scratch,
`/home/bernt/pcl/.claude/worktrees/agent-ad9ef85a84d03bb23/scratch/s557x/` (READ-ONLY for you: `STOP.md` has the
design in three lines; `cells.pl`, `perl.out`, `run.pl`, `cmp.pl`, `leg.sh` are THE CELL TABLE of 720 cells -- COPY
the generator and the runner into your own `scratch/s558a/` and extend them, do not write a second table);
`docs/caller-implementation.md`, `docs/point4-decisions-s539.md` (the register, the cost table,
`PCL_OPT=-line-track`); `docs/ir-spec.md` on `p-line` / `p-loc-save`; s557x's session-log section.

## The work

0. **The table first, on the base (main's tree, your merge-base).**  s557x's 720 cells + what these tasks need: for
   #9291 the CODE cells widened (a block of several lines in argument position: `map`, `grep`, `sort`, `first`-style
   `(&@)` subs, `do { }`, a `do` with an `if`, an anonymous sub CALLED in place, a ternary whose arm spans lines, a
   nested pair of them; the call AFTER the block in the same statement, and the NEXT statement); for #9290 a lone
   expression on a later line of a string, a here-doc (`<<E`, `<<"E"`, `<<~E`), a pattern, a plain replacement, and
   (must NOT move) inside `s///e` code; for #9292 the one-statement block and the `if` body.  perl is the oracle,
   compared by VALUE.  Counts on the base: equal / differing by kind.
1. **#9290**: ONE `(p-line N)` in front of a lone expression of a literal when N is not the statement's line (the
   place is known since s557x: `fragment_doc`'s `at`, `src_location`), and `_loc_saved` restores after the literal.
   NOT inside `s///e` code (perl keeps the statement's line there).  **What must not move:** a literal whose
   expressions all stand on the statement's own line emits BYTE-IDENTICALLY.
2. **#9291**: after a block of several lines in the same statement the register is the statement's again (perl's
   LEAVE).  The lead is the `p-loc-save` wrapper s557x put around a literal's code, used at the ONE place an
   argument-position block is lowered -- not a wrapper at each of `map` / `grep` / `sort` / `do` (rule 11: count the
   roads a block arrives by and push the fix to the place they all pass; if there is no such place, say so in a
   QUESTION before you write the copies).  Emit it ONLY when the block writes a line other than the statement's.
   Keep clear of the shapes other passes match (`Pl/ClassicSort.pm`, the `map` fast paths of `Pl/Passes.pm`: a
   shape that stops matching is a speed regression -- `tools/corpus-diff.pl`'s shape line and a timed row tell you).
   **THE COST IS MEASURED AND FLAGGED, and the fix is kept** (the owner's rule: correctness over a fix's speed
   cost): a hot loop over a multi-line `map` / `grep` / `sort` block, base against tree, `8 * perl + 0.5 s` style
   bound in the timed row, the ratio in your report as a cost-flag line.
3. **#9292** (perl nulls the line of a ONE-statement block; the `if` body on the line after its condition): fix it
   where the same decision is made if that is one predicate ("this block's only statement does not write a line");
   if it needs a second mechanism, LEAVE it, say why in the task, and it stays a listed rare difference for the
   reviewing session to rule.  **#9293** (a signature default's block): only if handing `fragment_doc` the place is
   a few lines; else left with a note.
4. Guard rows in `Pl/t/caller-fidelity-01.t` (watch its run time with `prove --timer`: it is near 30 s; past the
   slowest file of the gate start `Pl/t/caller-fidelity-02.t`), each failing on the base.
5. The companion: `t/comp/parser.t`'s row `line number inside qq/<newline>${...}/` is keyed #9290 -- a ONE-FILE run
   (`tools/run-perl-suite.pl --jobs 1 comp/parser.t`) base -> tree; a row that turns `ok` leaves
   `baselines/perl-suite-fails.tsv` BY EDIT.  (s557r, unmerged, re-keys that row too: if it is not on main when you
   finish, say which form of the row your tree has.)

- **Batches in flight in your files**, all merging BEFORE you: s557s (place lowering: `Pl/Parser2.pm`), s557r (the
  term reducer: `Pl/ExprToCL.pm`, `Pl/PExpr/StringInterpolation.pm`, `Pl/PExpr.pm`), s557u (interpolation:
  `Pl/InterpScan.pm`), s557p (imports), s557aa (a slice store: one emitter line).  Keep your diff to the location
  reading and the one lowering place; rebase over main when you are otherwise finished and again if main moved
  before your sweep.  **THE STACK RULE: your full sweep runs on a tree that holds every batch merged before it.**
- An agent never sets a task `completed`: `fixed_by` and a DONE note.  A neighbour that is wrong and not this cause
  is FILED (your id range), with `triage`, `frequency`, `found_by`, `mechanism`.
- Bars on your final rebased tip, one leg at a time: the targeted guard files; `tools/corpus-diff.pl` (EVERY moved
  file named and explained; read its SILENT-DROP and shape lines) + `tools/emission-ab.pl --ref <main's sha>
  lib/**/*.pm`; `PCL_OPT=-line-track` and `PCL_OPT=none` still run your cells identically to each other where the
  register is not read; the FULL sweep (`--jobs 4`, `TOTAL passing` and the buckets); the FULL gate;
  `tools/ir-conform --jobs 2`; `tools/ir-host-leak.pl`; everyday on the SECOND run; Rosetta at `--jobs 2` (a low
  first run is run again; NEW 0); closed sets `--quick` under a `timeout` (#9185: a `--quick` leg hung once in the
  `term` table -- if yours hangs, name the cell in #9185).  The three artifacts regenerated on the final tree;
  `docs/ir-spec.md`, `docs/caller-implementation.md`, one line in `docs/DECIDED.md`, a session-log section.

Final message SHORT, `TRAIN-READY: <sha>` first (or `NOT READY` / `QUESTION:`): the table on the base and after
(cells, equal, differing, by kind); the place(s) changed; the corpus-diff files; the cost-flag line with its numbers;
#9292 / #9293 fixed or left and why; each bar with its number and the sha it ran on; which of main's batches your
sweep held; what you could not verify.
