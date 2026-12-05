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

## 21:2x  s546b PART 1 DONE -- `WAITING FOR "main is now <sha>"` (tree `c2c475e7`, not rebased)
* Wide A/B: `files=2703 SAME=2682 DIFF=21 RCDIFF=1`; all 21 are member 2's (#6041), NONE a lexer diff (no `/` that
  perl divides opens a match).  18 files: the identity cell alone (`X__file__N` -> `X` beside a same-named
  declaration of another sigil).  2 files: the cell AND a changed binding -- `B/Xref.pm` `my $code = $code{$ev}`
  loses its `:str` binding and becomes a box, `Socket.pm` `my $errstr` becomes a `p-box-init` binding (VarAnnotator
  keys its verdict on the bare name); both probed perl = base = tree.  **RULED: a possible cost, to be TIMED in part
  2 (one bench leg, its second run) and flagged by the s536 rule; the fix stays.**
* The one RCDIFF: `Attribute/Handlers.pm`, base refused (#3165: `%global_phases` beside `@global_phases`), the tree
  transpiles it and the load then stops loudly at the next blocker (`Invalid CODE attribute: ATTR(...)`, #322).  A
  refusal removed, nothing silent: **ACCEPTED; in part 2 the `op/attrhand.t` cause texts move to #322 row by row and
  #3165 is closed with its rows.**
* Gate-set scan 0 diff lines over 638 files; drop census 75 = 75; ir-host-leak 31; the seven one-file companion runs
  identical base vs tree; ir-conform 337 / 0.  Record drafts in its `scratch/s546b/drafts/`.

## 21:3x  s547a STARTED (kind 3's tooling and build; a new worktree; stage 1 only, its run waits for the order)

## 21:3x  s546a's owed fix READ ahead of its merge (tree `9c42467f`; not MERGE-READY yet)
* The fix is NOT the one approved, and the agent measured why before writing it: writing the hoisted form to
  `declarations` put it ahead of every top-level `use` of the section (`use lib DIR; sub MAIN() { use M ... }` then
  could not find `M`: base = perl, that variant not).  What it wrote: `_with_bucket` hoists the form to just AHEAD of
  the open sub's own form in `definitions` (`_hoist_ahead_of_sub`, spliced in when the sub's form is complete so an
  index taken while the body is written does not move), and the old compiler's signature sub joins the definition
  interleave at its closing brace.  The exception is the nested named sub's, by the SAME predicate
  (`text_refs_let_bound`, now a third asker; its pattern also matches a renamed spelling): a form that names one of
  the sub's lexicals stays in place -- one listed rare entry (`ns-compile-form-names-sub-lexical`).
* Read: one mechanism, one predicate, no new scope walk.  A sub that itself sits inside a block with a `my` is not
  hoisted (as before the fix): no regression, the shape stays as loud as it was.

## 21:4x -- 22:0x  THE REVIEW PROBES of s546a's owed fix, ahead of its merge (perl -> main -> tree `9c42467f`; `~/pcl-agent-scratch/s547/review/pa/`)
* `a1` (last session's probe of member 1) again: tree = perl, default and `PCL_OPT=none`.
* `a5` (mine; a module of my own that exports `plan is ok note`): an empty signature, a defaulted one, a `use` in a
  loop body inside the sub, a labelled loop with `next LABEL` after a `use`, a `use` in an anonymous signature sub
  inside the sub, `use constant` + a BEGIN that asks `defined &konst`, a BEGIN that names the sub's lexical, a `use`
  in a named sub nested in a signature sub, a method with a signature in a package block.  Default build: main dies
  with a Lisp condition (the bug), **tree = perl on every value**.
* **`PCL_OPT=none`, three differences on the tree, read one by one:**
  1. `sub outer($a) { sub innernamed { use M qw(note); note("in") } ... }` -- a `use` inside a NAMED sub nested in a
     signature sub: `Undefined subroutine &main::note` (tidy); main dies untidily on the same line.  The nested named
     sub is written to another bucket, so the new hoist does not see it.  NOT a regression, and a non-default switch: **FILED #5961 (loud, rare); the
     batch is not extended by it** (a probe-found neighbour extends a batch only when it is ordinary).
  2. A BEGIN that names the sub's lexical answers `d` where perl answers `u` (it stays in the sub and runs at the
     call): main the same -- the batch's listed entry `ns-compile-form-names-sub-lexical`.
  3. `$q + LIMIT` after `use constant LIMIT => 7` in a signature sub reads 1 where perl reads 8 -- SILENT.  Reduced
     (`bis/min1.pl`): needs an EARLIER signature sub holding an anonymous signature sub, and `PCL_OPT=-sig-classic`
     alone shows it.  **main answers 1 too: pre-existing, not s546a's.  FILED #5960** (silent, rare: a non-default
     switch; the emission reads the bareword as a string).

## 22:3x -- 22:5x  s546a MERGED = MAIN-READY-135 `68b2bad4` (fast-forward; v2-18510)
* Its report: `MERGE-READY: a5034a2f` (rebased by me over the two record commits -> `68b2bad4`); **PWC-A 450 -> 457 of
  472 (96.8 %)**, buckets NEW 0 / FIXED 7; **PWC-IN 230 -> 235 of 242 (97.1 %)**, NEW 0 / FIXED 5; the full gate 382 /
  12,818 PASS (END 22:36:00); the sweep 18,834, GATE clean; ir-conform 337 / 0; ir-host-leak 31; census 75; the wide
  A/B 247 of 2,047 in the classes of the run before the fix (the fix itself moves 2 files, both `signatures.t`); the
  companion quick 135 OK / 104 XDIFF, 0 NEW / 0 FIXED / 0 LOST (END rc=1 22:23:44, as on main); no cost flag.  Tasks
  #6003 #5757 #260 #6000 closed.  One listed entry, `ns-compile-form-names-sub-lexical`.
* The code is the code my probes ran on (`git diff 9c42467f..a5034a2f` over `Pl cl lib vendor tools` is empty).
* THE MERGE GATE on merged main (`review/legs/merge-gate-135.log`, `=== heavy.sh s547 leg END rc=0 2026-12-05
  22:48:26`): `Files=382, Tests=12818`, `Result: PASS`; `ROSETTA: 626 of 650`, buckets 0; `EVERYDAY: 116 of 122` on
  both runs, buckets 0.
* Records: `review/apply-135.pl` (CLAUDE.md 39,920 characters, STATUS.md, HISTORY.md), the session log's `## Session
  547`, memory, the marker `MAIN-READY-135`, the task store.  Triage 12 ordinary + 107 rare (#5960).
* **s546b has "main is now 68b2bad4"** (sent while the merge gate ran; with the rulings on its part 1: #3165 closes
  with its rows, the boxed binding is timed -- and fixed in VarAnnotator if that is one line through the same
  resolver, else filed and flagged).

## 23:0x  THE ROUND briefed ahead: `s547/s547r-prompt.md` (it starts after s546b's merge, on the main that holds both)
* The shape is s543ah's, by reference; eight merges unrounded (-129 .. -136, six code).  Its first-class question:
  s546a's definition order (a sub defined at the end of its body, a nested `use` / BEGIN before its sub's form, the
  old compiler's signature subs at their source position: 215 of 2,047 files changed order in the wide A/B, none its
  exit status) -- every NEW row of a file with a BEGIN block or a `use` inside a sub is bisected to -135 first; and a
  row that passed by calling PCL's own `plan` / `is` / `ok` in a file that never imported it is a finding.
* Task IDs 6200-6219; the round's directory `~/pcl-agent-scratch/s547/round5/`; `PCL_SESSION=s547`.  The start facts
  (the sha, -136's line, the numbers) go into its start message.

## 23:1x  s547a STAGE 1 REPORTED (`WAITING FOR THE RUN ORDER`, `5ab8797d`), and ONE AMENDMENT of the rule before any PCL run
* The first walk: frame 42,654 distribution names (275,531 package lines; half A 21,271, half B never touched); 1,500
  walked, the walk's bound decided; refused: non-core-dep 874, xs 122, no-lib 116, author-cap 101 (89 one author),
  no-tests 78, no-meta 54, pcl-ships-it 1, unpack 1, by their files perl-fails 34 and nondeterministic 2;
  **admitted N = 117 distributions, F = 360 files**, 107 authors; 1,399 tarballs, 123 MB.  The twenty modules that
  refuse the most: Moo 102, Moose 96, Test::Exception 89, LWP::UserAgent 80, URI 63, JSON 62, DateTime 58, Try::Tiny
  52, Module::Build 46, Test::Most 45, namespace::autoclean 44, namespace::clean 39, List::MoreUtils 36, Mojolicious
  34, Path::Tiny 33, Test::Deep 32, Test::Fatal 31, DBI 29, File::Slurp 29, HTTP::Request::Common 27.
* What it generalised: a `dist` layout of the runner (programs grouped by distribution, the headline counts groups),
  ONE `@INC` rule shared with `tools/run-dist-t.pl` and `tools/board-timing.pl`, a resumable sliced walk, the reducer
  over groups.  Tool tests 576 rows PASS; Rosetta 626 of 650 on its tree.
* **Its question, RULED (AMENDMENT 1 in the brief):** the rule as written passed no switch of the `#!` line, so perl
  itself refused 146 `#!perl -T` files (22 of the 34 perl-fails distributions).  `make test` passes the taint switch
  (core `TAP::Parser::SourceHandler::Perl->get_taint`; checked: perl applies `-w` from the line by itself and refuses
  `-T`).  So the taint switch is passed to perl and PCL alike, through the one shared rule; the same 1,500 are walked
  again from the cached tarballs.  Made before any PCL run on the sample, knowing perl's counts only.  The board
  shares the rule: the agent lists the board files with a taint first line and their keys, edits no board baseline;
  the round after s547a's merge reads those rows.
* 23:1x CI on the -135 push (`f9e66cb7`, run 47567625471): green.

## 23:2x  s547a: the RE-WALK under AMENDMENT 1 -- `WAITING FOR THE RUN ORDER` at `92484bf0`
* The same 1,500 in the same order, no tarball fetched: **N = 137 distributions, F = 433 files**, 126 authors (+20
  distributions, all from perl-fails; +73 files; none lost to the author cap; 80 admitted files run tainted, in 35
  distributions).  Every static refusal count and the twenty-module table unchanged.  Files refused: nondeterministic
  218, skip-all 138, perl-fails 54; the file cap leaves 31 unrun.  `verify` matches; tool tests 587 rows PASS.
* The shared rule: `PCLDistPrereq::dist_perl_switches` (core `get_taint`), used by the corpus, `run-dist-t.pl`'s
  oracle and `board-timing.pl`.  ON THE BOARD exactly ONE of 896 files carries a taint first line
  (`Scalar-List-Utils t/tainted.t`, three rows keyed #1571): the oracle cache is invalidated for that file only.
* Two admitted files print the current time on STDOUT (`Sub-NamedParams t/params.t`, `Tie-Locked t/test.t`): admitted
  because the three runs fell in one second.  TO RULE AT THE RUN ORDER: the recipe's drift pass (perl again, just
  before the one run) judges a file whose perl output moved `drifted`, as in the two earlier samples.

## 23:3x  The slot s547a's wait freed: **s547w** = task #5807, the README PROPOSAL (a new Opus agent, its own worktree)
* The task is its brief; added in the start message: the contract sentence (a difference not listed is a bug), the
  three sample numbers with what each measures, no number for kind 3, every command the README shows run in a scratch
  directory.  It delivers the proposed README on its branch and a note for the owner in its scratch (what was cut,
  what changed with its source, the questions only the owner can answer); it replaces nothing on main.

## 23:4x  THE OWNER: no more subtasks are started (this session)
* In flight and left to finish what they are on: s546b (part 2: the companion quick, the full gate, the mirror), s547w
  (the README proposal: its full gate is queued), s547a (idle, `WAITING FOR THE RUN ORDER`).
* NOT started: THE ROUND (`s547r-prompt.md` is ready).  s547a's run order is therefore NOT sent either -- its rule
  places the one run after the round, and stage 2 is new agent work.  Both wait for the owner's word.
* Mine, without an agent: s546b's merge when it reports (probes taken, the merge gate, records, the PPI fork push and
  pull request #459), the README proposal shown to the owner.

## 00:0x (12-06)  s547w: `PROPOSAL-READY: 08051779` -- the README proposal (#5807), for the owner to read
* Branch `worktree-agent-acd6b3d9378d84f68` (one commit over `0a13f7fc`): README.md 482 -> 521 lines; its gate 382
  files / 12,818 rows PASS (END rc=0 00:00:28).  The note for the owner (not committed):
  `.claude/worktrees/agent-acd6b3d9378d84f68/scratch/s547w/NOTE-FOR-OWNER.md`, eight questions, each with a
  recommended answer.  Read by me: the opening answers "can I use it" in one paragraph with the first-run number (386
  of 472) and the tuned one beside it; the contract sentence heads "What does not work"; no everyday sentence, no
  number for kind 3.
* Three statements of the old README were stale and are corrected in the proposal: the Quick look's compiler output
  (line tracking is on by default), `$ENV{_PCL_RUNTIME_}`'s example value, and **`format` / `write` "refused with a
  message" -- in fact `write` prints nothing, exit 0, stderr empty.  Re-measured on main; FILED #5962 (rule 12: an
  effect that is dropped announces itself; rare).**
* For the records, when the README is accepted: `docs/STATUS.md` line 106 says most wrong programs exit 0 silently --
  the samples measure 32 of 86, 43 of 105 and 0 of 12; STATUS has no row for the three samples;
  `baselines/rosetta-history.tsv` ends at 547 of 650 (2026-11-27): the 626 was never `--record`ed.
* The PWC-IN number in the proposal (235) becomes 236 with s546b's merge: one digit to change at acceptance.

## 00:0x -- 00:2x (12-06)  s546b MERGED = MAIN-READY-136 `ade6c029` (fast-forward; v2-18600)
* Its report: `MERGE-READY: ade6c029` (on main `cc3a4b97`: no rebase needed by me).  corpus-diff the same ONE file
  (`pack.t`), lib 55 SAME; the sweep 18,834, GATE clean; ir-conform 337 / 0; **PWC-IN 235 -> 236 of 242 (97.5 %)**, NEW
  0 / FIXED 1 / MOVED 1; **PWC-A held, 457 of 472**, buckets 0; the companion quick 135 OK / 104 XDIFF, 0 NEW / 0 FIXED /
  0 LOST, no file's counts differ from s546a's run; the full gate 382 / 12,828 PASS (END 00:01:29).
* **`pwcin/00679` did not leave**: #6040's drop is fixed and the program then meets #684 (perl restores the match
  variables after each element of a `map EXPR`; PCL keeps them) with #1916 behind it -- SILENT where it was loud,
  re-keyed by edit.  Its spelling (`$'` interpolated into a pattern inside a map) is rare; **#684 itself carries no
  `frequency` yet: to settle when the next fix batch is picked** (the `while (//g) {}` then `$1` idiom is its common
  face).
* MEMBER 3 (my ruling 2 on part 1): the boxed binding was timed, **+16.6 % wall with member 2 alone**, and taken away
  by one line in `Pl/VarAnnotator.pm` through the binder's one resolver (`_sym_canon`): -1.1 % after, NO cost flag.
  Its own wide A/B: 8 of 2,703 differ, all the unfreeze (`:box` -> `:str` / `:num`); the one RCDIFF (`App/Cpan.pm`)
  is the same refusal on both sides.  Guard rows `Pl/t/raw-verdict-01.t` 79-80 fail on the base.
* MY PROBE of member 3 (`review/pb/b5`): a scalar beside a same-named array and hash, read and written in every
  element spelling (`$code [2]`, `$$code[1]`, `${$code}[0]`, `$#{$code}`, `"${code}x"`, `@code{qw(a b)}`), typed
  scalars whose same-named aggregate takes strings, a scalar written through a reference: tree = perl on every value
  (the one differing byte is an address my probe printed).  `b1` `b2` `b3` again on the final tree: as before.
* #3165 closed with its rows (`op/attrhand.t` now stops at #322).  Triage 10 ordinary + 107 rare.
* THE PPI BRANCH: the mirror's `pcl` = `3cd86dab` (fast-forward by the agent at MERGE-READY), `vendor/PPI` re-vendored
  as `pcl`; 163 commits over upstream, 83 fix commits, 67 groups, 78 catalogued mis-lexes.
* THE MERGE GATE on merged main (`review/legs/merge-gate-136.log`, `=== heavy.sh s547 leg END rc=0 2026-12-06
  00:16:24`): `Files=382, Tests=12828`, `Result: PASS`; `ROSETTA: 626 of 650`, buckets 0; `EVERYDAY: 116 of 122` on
  both runs, buckets 0.
* Records: `review/apply-136.pl` (CLAUDE.md, STATUS.md, HISTORY.md), the session log, memory, the marker
  `MAIN-READY-136`, the task store.
* 00:2x: pushed (`674a97a6`).  **The PPI fork pushed** (`Percolisp/PPI` `pcl`: `a8178635..3cd86dab`, a fast-forward
  from the bare mirror) **and upstream pull request #459 refreshed** (title and text: 163 commits, 67 groups, 732
  cases, the row of group BO; read back byte for byte).

## 00:3x -- 00:4x (12-06)  CI of the -136 push; THE WORKTREE CLEANUP (the owner's order)
* **CI run 47576010268 FAILED on ONE row, not the merge's**: `Pl/t/posix-01.t` row 15 prints `sleep(0)`; perl answered 1
  on the runner (the second ticked inside the call), PCL 0.  Both local gates of the same tree passed.  FILED #5963
  (tooling: the row prints a clock-dependent value); the failed job re-run.
* **The owner found `pcl/` at 52 GB: 100 agent worktrees, 97 merged, 46.6 GB of it their `scratch/`.  REMOVED 97**
  (`git worktree remove --force` + `git branch -d`; `pcl/` is 790 MB now).  Before each removal: HEAD on main, no
  uncommitted change outside `scratch/`, the scratch's small files (under 1 MB, three levels: STOP.md, MODEL.txt,
  drafts, `legs/*.log`) copied to `~/pcl-agent-scratch/wt-archive/<worktree>/`.  Four PPI clones held superseded
  (pre-rebase) branches the mirror did not have: kept in the bare mirror under `refs/archive/<label>/`; one scratch
  clone of PCL (s539b `d1tree`) kept as a bundle in its archive directory.
* KEPT: `agent-a18dd59322ce9e320` (s547a, waiting for the run order), `agent-acd6b3d9378d84f68` (s547w, the README
  proposal; a copy of the proposal, its note and the old README is in `~/pcl-agent-scratch/s547/readme-proposal/`),
  `agent-a2e094e8f372e5f03` (s523c, 2026-10-22: its branch has commits that are not on main).
* **STANDING RULE from now (the owner): a worktree is removed when its batch is merged**, as part of the merge step
  (memory `feedback_remove_old_worktrees`).  A log a record cites under a removed worktree's `scratch/<label>/legs/`
  is now under `~/pcl-agent-scratch/wt-archive/<worktree>/<label>/legs/`.

## 00:5x (12-06)  END OF SESSION (the owner)
* The owner read the README proposal: one place is odd -- the text about the AI working files being on GitHub, which
  the owner finds clumsy, was only taken away from the top, not replaced by something better.  **To bring up FIRST
  next session.**  The hand-over: `s547/resume-after-stop.md`.
* Nothing running; s547a waits; the round and kind 3's run are held.
