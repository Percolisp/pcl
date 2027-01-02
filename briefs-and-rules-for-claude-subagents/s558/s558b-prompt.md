# s558b -- **#9360**, an ORDINARY SILENT WRONG the fresh draw CPAN-X3 found today: a package that exists WITHOUT a `package` statement (made by `*{"P::f"} = sub ...`, `sub P::f {...}`, `$P::x = 1`, `@P::ISA = ...`, `bless {}, "P"`) has no `P::` key in its parent's stash -- `exists $::{"P::"}` is false, so a class loader (Mouse::Util::is_class_loaded, and every `Class::Load`-shaped test) says a loaded class is not loaded.  RUNTIME ONLY (`cl/pcl-runtime.lisp`).

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler), batch **s558b**, in a NEW worktree of
your own.  Status word `TRAIN-READY: <sha>`.  Task ids **9470-9489**.  Generation **v2-27000** (reserved: taken ONLY
if what the compiler emits changes or a cached module's meaning does; a runtime-functions-only batch has none --
say which it was).

**Your frame is `briefs-and-rules-for-claude-subagents/s556/fix-frame-r1.md`: read it WHOLE first** -- with these
changes: the box's MEMORY rules are those of `s556/resume-after-kill.md` "The frame" (every probe through
`~/pcl-agent-scratch/s513/probe.sh CMD`, ONE at a time; every gate / sweep / table run through `HEAVY_BOUNDED=1
~/pcl-agent-scratch/s513/heavy.sh s558b-<name> leg LOG CMD` in the background, ONE leg of yours running or queued at
a time; sweeps `--jobs 4`); the rulebook `s473/COMMON.md` WHOLE; FIRST ACTION your exact model id into
`scratch/s558b/MODEL.txt`; keep `scratch/s558b/STOP.md` current after every step.  **Your worktree was cut from an
OLD commit: your first git command is `git -c rerere.enabled=false rebase main`** (alone in its command; main is
MAIN-READY-220 `bc6b0e2ba`, v2-26800, or later).

**READ, in this order:** #9360 WHOLE (`~/.claude/tasks/pcl/9360.json`: its WHERE is "read, not profiled" -- a lead);
#6311 (closed: the VALUE of a child's key) and #8628 (s556k: a sub's stash element is its glob); `docs/ir-spec.md`
on the stash ("The HASH slot of a stash glob", the package registry `*pcl-pkg-name-map*`, `%p-make-package` the
ONE maker of a Perl package: DECIDED line 636); `docs/not-supported.md` `ns-live-stash-hashes` WHOLE (what is
promised about a stash read and what is listed); `docs/caching.md` "A package under the fasl loader";
`cl/pcl-runtime.lisp` around `%p-stash-add-child-namespaces` and every caller of `%p-make-package`; the guards
`Pl/t/stash-hash-01.t`, `Pl/t/stash-delete-code-01.t`.

## The work

0. **The table first, on the base.**  WAYS A PACKAGE COMES TO EXIST without a `package` statement -- a glob
   assignment through a string (`*{"P::f"} = sub`, `= \$x`, `= \@a`), a qualified `sub P::f {}`, a qualified
   variable written or merely NAMED (`$P::x = 1`; `@P::ISA = ...`; `our`-less read `$P::y` -- perl creates the
   stash at COMPILE time for a name it parses: probe it), `bless {}, "P"`, `P->can("x")` / `P->isa("Q")` /
   `"P"->method` under `eval` (perl: does a failed method call create it? probe), a symbolic write under `no strict
   'refs'`, `local *P::g`, a string `eval "package P; 1"`, `require` of a file that never says `package P` -- each
   at one level (`P`), two (`P::Q`: BOTH `P::` in `%main::` and `Q::` in `%P::`) and three; at file level, in a
   `BEGIN`, in a sub called later; crossed with THE QUESTIONS ASKED: `exists $::{"P::"}`, `defined`, `keys %main::`
   holding it, `exists $P::{"Q::"}`, `ref \$::{"P::"}`, `%{"P::"}` as a hash (its keys), `scalar(%P::)`,
   `P->can('f')`, and the shapes real loaders use (read Mouse::Util::is_class_loaded, Class::Load::PP's and
   Module::Runtime's tests in your perl's `@INC` if installed -- their LOGIC as cells of your own, no module text in
   the repository).  perl 5.40.3 is the oracle, compared by VALUE.  Counts on the base: equal / silent / loud.
1. **The fix, at the ONE place a package comes to exist at run time** (the maker, or the registry the stash read
   walks -- decide from the table WHICH: if the children are listed from `*pcl-pkg-name-map*`, then either every
   road registers there, or the read asks the thing that is always true; rule 11: not a registration call at each
   of nine sites).  A package that perl does NOT create (your table says which spellings) must stay absent: a
   fix that makes `exists $::{"Kz::"}` true for a name only mentioned in a string is a new silent wrong.
2. **What must not move:** the VALUE of a child key (#6311), a sub's element (#8628), `keys %P::` for a package
   WITH a statement, deleting a stash key (`stash-delete-code-01.t`), and the speed of a method call and of
   `bless` (a registration on the hot path of `bless` is a cost: measure `bless {}, "P"` in a loop of a million,
   base against tree, and say the ratio; if it costs more than 2 %, find the place that pays once per NAME).
3. Guard rows in `Pl/t/stash-hash-01.t` (rule 6: watch its run time), each failing on the base.
4. `docs/ir-spec.md` (the stash section: when a package exists), one line in `docs/DECIDED.md`, `docs/not-supported.md`
   only if a spelling is LEFT and listed (bring it as a QUESTION first: a listing is the reviewing session's).

- **NOT YOURS: #9363** (`unpack "Z*Z*"`, found by the same draw): pack / unpack is parked by the owner; it waits
  for the owner's word.  Do not touch `cl/pack-impl.pl`.
- Batches in flight in `cl/pcl-runtime.lisp` (all merge before you; other regions): s557u (interpolation), s557p
  (imports: the module-loading and prototype code -- READ its diff of the package / import functions before you
  choose your place: `git -C /home/bernt/pcl/.claude/worktrees/agent-a20faaa556ed25b49 diff main --stat -- cl/`),
  s558a (`p-loc-save`).  Rebase over main when you are otherwise finished and again if main moved before your
  sweep; THE STACK RULE: your full sweep runs on a tree that holds every batch merged before it.
- An agent never sets a task `completed`: `fixed_by` and a DONE note.  A neighbour that is wrong and not this cause
  is FILED (your range), with `triage`, `frequency`, `found_by`, `mechanism`.
- Bars on your final rebased tip, one leg at a time: the targeted guard files (`Pl/t/stash-*.t`, `Pl/t/glob-*.t`,
  `Pl/t/local-glob-*.t`, the method-resolution files); the rule-12 read of every dispatch you touched; the FULL
  sweep (`--jobs 4`; `TOTAL passing` and the buckets); the FULL gate; `tools/ir-conform --jobs 2`;
  `tools/ir-inventory.pl` if an export moved; everyday on the SECOND run; Rosetta at `--jobs 2` (a low first run is
  run again; NEW 0); closed sets `--quick` under a `timeout`; a ONE-FILE confined run of the distribution it was
  found in (`tools/rosetta-corpus --corpus cpanxc ...` exists only on s558x's branch: instead build the smallest
  program of your own that does what MouseX-AttributeHelpers does -- a class made by glob assignment, then the
  loader's question -- and say so).  The companion: one-file runs (`tools/run-perl-suite.pl --jobs 1`) of
  `op/stash.t`, `uni/stash.t`, `op/universal.t`, `mro/package_aliases.t` base -> tree; a row that turns `ok` leaves
  its baseline BY EDIT, a row that turns `not ok` is your regression.

Final message SHORT, `TRAIN-READY: <sha>` first (or `NOT READY` / `QUESTION:`): the table on the base and after
(cells, equal, silent, loud; by way of making and by question asked); the ONE place changed and why that one; the
`bless` / method-call timing; spellings left and why; each bar with its number and the sha it ran on; which of
main's batches your sweep held; what you could not verify.
