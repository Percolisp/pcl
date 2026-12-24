# s554 -- running notes (newest section last)

Started 2026-12-24 from `session-start.md` and `s553/resume-after-stop.md`.  Main at the start: records tip
`cc63bb24f`, code MAIN-READY-162 `8499c9ba1`, generation v2-21550.

## START (2026-12-24)

- **The owner at the start:** continue; the machine is ours, as many tasks as needed (for this session).
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 22 due, 1 soon of 33 -- session s554, MAIN-READY-162`.
  DUE: round-board, round-companion-quick, round-companion-full, sample-pwc, sample-pwcin, sample-cpanr (all `grace
  s554`: the round s553r, resumed first), mechanism-cluster (3 flagged clusters without a design task:
  static-import-facts, shipped-module-surface, lexical-cell-identity), sample-cpanrb, sample-cpanx,
  fresh-draw-scripts (10 of 6 sessions), fresh-draw-input (9 of 6), parser-review (26,690 of 24,000 lines),
  task-sweep (11 of 10), sample-cpand, fresh-draw-cpand (2 of 2), scaling-map, closed-sets-quick,
  closed-sets-whole, mechanism-read, ppi-upstream, ci-read, worktree-cleanup.  SOON: soak.  No BROKEN row.
  `Pl/t/review-calendar-01.t` passes at the start.
- **CI:** green on the tip `cc63bb24f` and on -162's push; the scheduled install matrix of 2026-12-21 green.
  `--done ci-read --session s554` run.
- **PPI pull request #459:** no new comment since 2026-12-12.  Upstream: the maintainer MERGED four more of his own
  ports on 2026-12-22 / 23 -- #494 (`v1 =>`), #492 (`_` as a hash key / before `=>` / as a sub name), #488 (a comment
  between a quote operator and its delimiter), #490 (`<...>` after `unlink` and friends); OPEN: #489 (a regex after a
  block's `}`), #486 (`${$}`), #480, #483.  My reading is unchanged: no rebase batch until his ports are in.
  `--done ppi-upstream --session s554` run.
- **The heavy queue:** `HEAVY.holder` held four lines of the stopped session (s553e-alone, s553g-5gate, s553i-compq,
  s553r-board-c); all four pids dead; removed by hand.
- **STEP 6: THIS IS A REVIEW SESSION** (pieces due: the round; fresh-draw-scripts; fresh-draw-input;
  fresh-draw-cpand; parser-review; task-sweep = six).  No NEW fix batch is launched.  What waits is finished first
  (step 4); then the due reviews in the order of their overshoot: fresh-draw-scripts, fresh-draw-input,
  parser-review, task-sweep (its second half needs the round's baseline edits in), fresh-draw-cpand.

## The stopped batches RESUMED IN PLACE (five new Opus agents; launch messages = `s554/resume-launches.md`)

- **s553r THE ROUND** (stays on `a73a4de95` = -162): board chunks c b a g, closed sets `--record`, companion quick +
  full, the samples cpanr / cpanrb / cpanx / pwc / pwcin, the rows owed; `--done` lines with `--session s554`.
- **s553g** (-163, v2-21600): rebase on main's records tip, the four bars, the six PWC programs alone base / tree,
  `MERGE-READY`; it writes `~/pcl-agent-scratch/s554/TIP-s553g`.
- **s553e**: the `CPAND-ROWS` commit.  RULED: Fondation `04-priority.t`'s row leaves; Mooish-Base `base.t` stays
  keyed #6710 if pass 2 is identical; the two TIME-only files get no cause row.
- **s553i** (v2-21800): STACKED on s553g's tip; the early steps first, then the bars on the rebased tip; writes
  `TIP-s553i`.
- **s553h** (v2-21700, or v2-21900 when s553i is under it): members 3 4 5 6 now; 1 and 2 when s553g's tip is
  announced; final bars stacked on s553i.
- NOT YET LAUNCHED: the instruments batch **s554i** (after -163 is on main: it measures the train's tip, the round
  measures -162; IDs 7280-7299; `{{SAMPLE}}` = none -- the round has the worked samples, the fresh draw gets its
  own brief); **s553q** (the tip bench + the one-hour soak: when -163 is on main and the round's exclusive legs
  leave room).

## The owner's question: is SBCL's blow-up known upstream, and do we send it?

- Answered: the FAMILY (compile time / memory superlinear in one function) is known and taken report by report
  (Launchpad 313226 Won't Fix, 2032030, 1886818; the study's section 3.1 list); the SPECIFIC leak s553c found (an
  LVAR keyed in the fasl output's EQ table) has no report I could find in one search.  RECOMMENDED: send that one,
  after a re-run of the repro on the newest SBCL and one more tracker search; it goes out under the owner's name.
  NOT ANSWERED YET by the owner.

## The calendar's `mechanism-cluster` row served; the fresh draws of the script kinds briefed

- **Three design tasks filed** (IDs 7300-7319 are the reviewing session's this session): **#7300**
  `static-import-facts` (one import record per `use` line, an explicit "not known"; first step = a closed-set
  table `import-facts`; asking perl stays opt-in, the owner's s552a ruling), **#7301** `shipped-module-surface`
  (NOT a design: the guard #7071 + two data moves; holds the two questions left; #7071 needs no word of the
  owner), **#7302** `lexical-cell-identity` (the storage decision in the Binder's record, no renames; to the
  owner before any batch, after place-lowering #7072; the fresh-cell half may go alone).  The calendar row
  reads `0 of 1 ... (6 flagged, each has one)`: 19 due.
- **`s554/s554d-prompt.md`** = #6881 as the two overdue fresh draws (IDs 7320-7339): `PWC-Z` (half A's scripts
  whose only filter word is `$0`, both sides started as `prog.pl` from its own directory; the start is PROVED on
  a program of our own before the build, a difference stops the batch with a QUESTION) and `PWC-FED` (kind 2
  fed).  **RULED: the input is the first of FIVE fixed vectors under which perl admits the program and its
  output differs from the no-input run** -- nobody picks an input per program; "the challenge's own example"
  (s550's wording) is not automatable without reading each program.  Thresholds fixed in the brief: 93 % or more
  = the fixes carry, 86 % or less = each draw pays again.  Half B stays reserved for the exit.

## s553e's CPAN-D rows LANDED (`694a631bb`, fast-forward; its worktree archived)

- **CPAN-D 56 of 94 distributions, files 257 of 372** (was 50 / 242): the whole run on -160 (`1e5cc943`,
  v2-21400); the history row is in, the calendar's `sample-cpand` row dates itself from it.  CLAUDE.md "Test
  Status" carries the number (docs/STATUS.md has no CPAN-D line).  NOT measured on -161 / -162.
- Rows: Future-Mojo `promisify.t` out (#6485), Fondation `04-priority.t` out (#6630: identical three times),
  Test-CheckDeps `10-basics.t` back in (#4886; lost in -160's rebase), Mooish-Base `base.t` stays #6710 (its own
  reproducer still dies on a first run, runs 2 and 3 equal perl).  Two files ran into the 60 s limit in the whole
  run only (Fondation `01-load.t`, String-Sections `000-report-versions-tiny.t`: modules built for the first time
  inside that minute); no cause row.
- **#6724 CLOSED** (no row keyed on it).  **NOT closed, CLOSE-WITH-ROWS:** #6624 (5 rows) #6623 (3) #6621 (4)
  #6627 (1) #6485 (4) still key rows of `baselines/cpanx-causes.tsv`: they wait for the round's CPAN-X run.
- ALSO LAUNCHED: **s554d** (the two fresh draws of the script kinds, a new worktree) and **s554p** (the parser
  review's measuring half, read-only, no slot; report in `~/pcl-agent-scratch/s554/parser-inv/REPORT.md`).

## #6903's design RULED and briefed; the `unclear` tasks ruled; DECIDED `## s554` opened

- **#6903** (the one ordinary silent wrong in no batch): a handler runs at a SAFE POINT (perl's rule, from
  `PERL_ASYNC_CHECK`'s sites in 5.40.3).  Brief `s554/s554f-prompt.md` (v2-22000, IDs 7350-7369, TWO stages:
  measure the loop forms, the poll's cost and the probes first).  **NOT LAUNCHED**: this is a review session and
  the train is three deep; launch it when s553g and s553i are on main, or first thing in s555.
- **The eleven `unclear` tasks stay `unclear`** (pools and unreduced residues); owed item closed.
- s553g: its repeat gate PASSED (383 files / 13,306 rows; the cut-off log's failures were the kill); sweep running.

## The review of s553g BEFORE its MERGE-READY (my probes: perl -> base `8499c9ba1` -> its tree)

- Set 1 (24 shapes of an element reached through a reference as an argument: read, write, `++`, `//=`, nested,
  array elements, a code reference, a method, two aliases of one element, an element deleted by the callee, a
  `foreach` alias, `map`, a slice swap, `local $_[0]`, `\$_[0]`): **tree 24 of 24 = perl; base wrong in 11**
  (the probe reaches the bug).  No element is vivified by a reading callee.
- Set 2 (29 callees whose write is hard to see: `goto &`, `&callee;`, `wr(@_)`, `for @_`, `\$_[0]`, `s///`,
  `chomp(@_)`, `open($_[0], ...)`, a shifted invocant, `map` over `@_`, `\@_`, a sub defined after the call,
  AUTOLOAD, `read`, autovivification through `$_[0]`, `@_ = (...)`, `shift` then write): **tree 26 of 29**.
  The three that differ are wrong ON THE BASE TOO with a plain `my $v` argument (set 3, 20 rows: base = tree):
  `$_[N]` inside a parenthesised list-assignment target, a string eval in the callee, a sub replaced at run time
  by a glob assignment.  Holes of the EXISTING `writes_args` resolver (#189), not of s553g.  **Filed #7303, RARE**
  (0 files in lib/, the board dists and Rosetta hold the list-assignment shape; perl's own library 1).  The train
  is not held for it.  Probe files: `~/pcl-agent-scratch/s554/review-probe-{elem,writes}-args.pl`.
- **The triage count reads 7 ordinary** (CLAUDE.md says 6): the seventh is **#7243**, filed by s553i (`package
  main;` in a string eval run from another package is ignored; blocks core Attribute::Handlers).  GIVEN TO s553h
  as its MEMBER 7 (a message; after its members 3-6).
- `fresh-draw-cpand` (2 of 2 sessions; the guard fails at 4 = s556): NOT this session -- kind 4's worked half
  still moves (56 of 94 on -160; #6849's ten rows are in s553h; the constructors wait on the owner's decision 5,
  #6883); a fresh draw is read against a half that has stopped moving.  Take it in s555.
- A TRAP I WALKED INTO AGAIN: one command started `cd <agent's worktree> && grep ...` at its top level and moved
  this session into s553g's worktree; noticed from the environment note, `cd /home/bernt/pcl` at once, nothing
  was written there.  Only `git -C`, absolute paths or a subshell.

## The parser review's second look DONE (calendar `parser-review` dated s554 / `8499c9ba1`); the SBCL checks launched

- s554p (read-only) reported `INVENTORY-READY`: `~/pcl-agent-scratch/s554/parser-inv/REPORT.md`.  My reading =
  `docs/parser-review-s525.md` section 10 + DECIDED: what the program touched got better (scope walks 18 -> 12,
  re-parsing passes 18 -> 11, repair subs 20 -> 9); the size did not notice (+15,700 lines a quarter, passes
  69 -> 67, none of section 5's bars reached); NO new program -- its unfinished half is the design tasks #7073
  #7300 #7302 after #7072; a declaration-dependent re-lex belongs in the class / extent function; `PPI::Node::find`
  is 47 % of a transpile (the next speed round).  #7304 filed (two stale registry handlers).
  REFERENCE.md's line for the doc is unchanged (a section was added, the description holds).
- **The owner: go ahead with the SBCL report's checks, send nothing, a model trained for writing.**  **s554s
  LAUNCHED** (Opus; brief `s554/s554s-prompt.md`; writes only under `~/pcl-agent-scratch/s554/sbcl/`): known
  upstream?  the newest SBCL (built in scratch, never installed), every claim of the draft verified, the repro
  shrunk, the final text + a cover note.  When it reports: I read it, copy it to `/home/bernt/mds/`, tell the owner.
- s553g: tip `71f80d490` announced (gate + sweep green); conformance and sample legs running.
- The calendar: 17 due, 2 soon.

## The SBCL report: ALREADY REPORTED AND FIXED UPSTREAM -- nothing is sent (s554s)

- **Launchpad 2190994** ("compile-file retains every component's IR for the whole file (heap exhaustion)"), filed
  by someone else on 2026-12-07, Fix Committed; the fix `f4c541c3f` ("Don't attempt to make load-forms for
  compiler structures") is on master and in NO release (I checked the commit in the agent's clone: no tag
  contains it; the newest release tag is 2.6.11).  Measured with the draft's repro, 400 functions: 2.6.0 40.5 MB
  held / 400 LVAR keys; 2.6.11 39.3 / 400; the fix's parent 37.2 / 400; master 0.72 / 0.
- Our draft's title was wrong: no loop is needed (a dynamic-extent `let` that is not the last form).
- `%p-drop-dx-constant-keys` (#6762) STAYS: needed on every release so far.
- NOT searched: the `sbcl-bugs` / `sbcl-devel` archives (SourceForge refuses automated reading).
- The cover note: `~/pcl-agent-scratch/s554/sbcl/COVER-NOTE.md`.  `/home/bernt/mds/` (where the owner's reports
  were copied in s553) DOES NOT EXIST today: not re-created; the owner is told the path.
- The builds (1.2 GB) under `~/pcl-agent-scratch/s554/sbcl/build/` are KEPT for s554c; delete at its end.
- **A second finding: the study's decision 8 is stale** (`nconc-new` gone since 2.6.9; `find-vars` changed in
  2.6.4).  **s554c LAUNCHED** (Opus; brief `s554/s554c-prompt.md`; measurement only, writes under
  `~/pcl-agent-scratch/s554/sbclcells/`): the study's nine cliff cells on 2.6.0 (control) / 2.6.11 / master, PCL
  from a `git archive` extraction.  Its table is read before the owner's decisions 1 and 8; the note is in
  `docs/one-form-design-s553.md` section 9.

## MAIN-READY-163 = s553g MERGED (code `55b70d38d`, v2-21600)

- s553g reported `MERGE-READY: 71f80d490` (bars on that tip: gate 383 / 13,306 PASS; **THE TRAIN'S TIP SWEEP: TOTAL
  passing 18,843 (+1), 0 new, 0 fixed, 2 unstable (`magic.t`, `method.t`), drops 5 (+0), GATE clean**; ir-conform
  337 / 0 / 8 known / 0 stale; host-leak 31; closed sets NEW 0; everyday 116; Rosetta 627).  The six PWC-A
  programs alone, base / tree: all twelve runs equal perl; four pass 60 s on the base too (eval-heavy), two take
  seconds (their TIMEOUTs were load).
- My rebase onto main's records: TWO conflicts, both records, resolved by hand -- `docs/DECIDED.md` (both
  sections kept) and `baselines/cpand-causes.tsv` (s553g's ten rows re-keyed #6849 kept; the Fondation
  `04-priority.t` row s553e's commit removed stays removed).  `Pl/ cl/ lib/ tools/ vendor/` byte-identical to the
  tested tip (`git diff --stat 71f80d490 HEAD` empty).  THE REBASED TIP IS `55b70d38d`, not `71f80d490`: the
  stacked batches transplant with `git rebase --onto main 71f80d490`.
- **The calendar before the gate:** `sample-cpanrb` and `sample-cpanx` would have reached TWICE their threshold
  at -163 (8 of 4 merges) and failed the guard: both got a grace for s554 with the reason (the round runs both).
- **A slip:** I started the merge gate under `nohup` (memory: never; `%SIG{HUP}` then reads defined in the perl
  oracle); killed inside a minute (process group, the stale holder line removed, the log kept as
  `merge-gate-163.nohup-killed.log`), restarted with the harness's background run.
- **THE MERGE GATE** (`~/pcl-agent-scratch/s554/review/merge-gate-163.log`, END rc=0 04:22:24): **383 files /
  13,306 rows `Result: PASS`; ROSETTA 627 of 650, buckets 0; EVERYDAY 116 of 122 (both runs), buckets 0**; the two
  history rows committed by the gate.
- **CLOSED** (no baseline row keyed on any; the ten CPAN-D Mojolicious rows are keyed #6849 and only MENTION
  #6850 / #6848): **#7090 #7091 #7050 #6850 #6848 #860 #486**.  Open from it: #7170 #7171 #7172 (rare), #6849.
- **The triage count: 5 ordinary + 159 rare.**  #6485 (fixed, four CPAN-X rows wait for the round), #6903
  (designed, s554f not launched), #7243 (s553h member 7), and TWO NEW ONES FILED BY s553h: **#7260** (`not(X) OP
  Y` is read `not (X OP Y)`) and **#7265** (a never-assigned scalar stored in an array element VANISHES from a
  list: `my %h = map { $_->[0] => $_->[1] } @pairs` shifts the later items; Sub::Exporter / Data::OptList).
- Records: CLAUDE.md "Test Status" (39,835 characters), HISTORY, STATUS.md's row count, the cost flag in
  REFERENCE (#860: +0.11 us once per element; 00046's 251 -> 309 s NOT settled, for s553q).

## After -163: what is running

- s553g's worktree archived (`wt-archive/s553g-agent-a99a442ea451026ec`, 287 MB) and removed with its branch.
- s553i and s553h TOLD (messages queued): main's code tip `55b70d38d` = `71f80d490` rebased, code byte-identical;
  no bar repeats; s553i transplants with `git rebase --onto main 71f80d490` and reports both shas.  s553i's tip
  moves to `67666158c` (one runtime regression it found: `delete local $SIG{X}`), its gate + sweep running.
  s553h was ASKED whether #7260 and #7265 are members of its batch or only filed.
- **s554i LAUNCHED** (the instruments batch, own worktree, on -163; IDs 7280-7299; its sample = CPAN-D, due at 4
  of 4 merges).  ITS BRIEF HAD BEEN COMMITTED AS ITS LAST PARAGRAPH ONLY (398 bytes): rebuilt from the template
  before the launch (`03a166c05`).
- **s554c** (the cliff cells on newer SBCLs): both controls done (main's tree and the study's own tree on 2.6.0),
  the 2.6.11 leg queued.  No REPORT.md yet.
- s553r (the round): its board lane still running.  s554d (fresh draws): the PWC-FED run.
- NOT LAUNCHED: s554f (#6903; after s553i is on main: both are runtime batches), s553q (the tip bench + the hour's
  soak: needs the box's exclusive slot, after the round).
- CI of the -163 push (`44c2bada4`): in progress when this was written -- READ IT BEFORE -164.

## The round's board (interim) and #6711 RULED + s554v launched

- CI GREEN on the -163 push (`44c2bada4`) and on the notes push (`34ac9e662`): -164 is not blocked by CI.
- s553r's board, all seven chunks done, on -162 (rows not yet edited): **693 PASS / 182 PARTIAL / 30 FAIL / 62
  SKIP; 94,304 ok / 1,181 not ok** (s551r on -144: 733 / 150 / 17 / 67; 113,199 / 1,181).  202 NEW rows: 192 =
  IO-Compress (#6711, as predicted), nine timeouts and one heap exhaustion (being re-run alone); 41 FIXED
  (Log4perl 25, Data-Dumper 10, Moo 6).  THE WHOLE LOSS OF PASSING ROWS IS #6711.
- **#6711 RULED** (DECIDED s554, the task's note): the s551 ruling stays the default; a must-win shim whose
  `$VERSION` fails a requirement takes the displaced `@INC` copy's version (read statically, failing arm only).
  This is a fix batch started in a review session: my call, because it is a regression on main that costs 60 board
  files, and the ruling was mine to correct.  **s554v LAUNCHED** (own worktree, IDs 7370-7379, v2-22100 reserved;
  targeted bars on main, tip bars once after s553h's tip is announced -> the train's fourth member, -166).
- s554i (instruments): 1-4 done, NOTHING MOVED (everyday 116 by the alone re-runs; closed-sets quick 2887 of
  3192, NEW 0; no cluster newly flagged; `static-import-facts` at 29 of 30).  The stale `#6920` line of
  `causes-list-items.tsv` is s553r's to take out (both told).
- s553h: #7260 and #7265 are MEMBERS (fixed, with rows); told to rebase onto s553i's `67666158c` before its gate /
  sweep / samples; asked for #7265's read-path cost + why not the writer, and #7260's breaking-case probes.

## s554d MERGED (the fresh draws; `01999d308`, a MERGE commit: its history rows cite its own shas)

- **PWC-FED 285 of 298 (95.6 %)** on -162's code; **119 of 125 (95.2 %)** on the programs `pwcin` does not hold:
  over the 93 % written before the run -- KIND 2 CARRIES.  13 differing: #2955 5, `ns-given-when` 4, one each
  `ns-regex-recursion`, `ns-xs`, `ns-cfor-init-my-hash`, #7320.  No fixed key came back.
- **PWC-Z 1 of 1: NOT READABLE** (18 scripts of the kind in half A, perl admits one).  RULED (DECIDED s554): the
  calendar row is closed all the same, no calendar row for PWC-Z, the next kind-1 fresh draw needs a new source
  -> THE NEXT METHOD REVIEW (~s556).
- **Two new ORDINARY silent wrongs, both probed by me perl vs main:** #7320 (`@a = (0 .. @a)` answers `0`; only a
  bare array as the bound of a range assigned to itself -- `$#a`, `scalar(@a)`, `(1, @a)`, another target are
  right) and #2955 (Dumper: `"123"`, split fields, `"-3"` print bare; perl's XS Dumper quotes strings).  BOTH
  SENT TO s554v AS MEMBERS 2 AND 3 (separable commits; #2955's bar = everyday + Rosetta before -> after, the
  breaking case = every expectation of a bare number from Dumper).  **Count: 7 ordinary + 159 rare.**
- My merge checks: `tools/t/rosetta-corpus.t`, `tools/t/everyday-smoke.t`, verdict-register, calendar,
  no-hardcoded-paths, license-tag, size guard: PASS.  The branch's own full gate: 383 / 13,294 PASS on -162
  (+14 rows over 13,280): **main's gate should read 13,320 at the next merge gate** (not measured on merged main).
- **THE RUNNER CHANGED** (`tools/everyday-smoke.pl`: `--as`, `NAME.args`, strata in the flat layout): one control
  run on merged main, everyday + Rosetta, not recorded -> `~/pcl-agent-scratch/s554/review/runner-check.log`
  (expected: 116 / 627, buckets 0).  READ IT BEFORE -164.
- Calendar: `fresh-draw-input`, `fresh-draw-scripts` done; `sample-pwcfed` added (with the round).  17 due.
  #6881 closed.  CLAUDE.md: PWC-FED in "Test Status", `pwcfed` in the Quick Reference line.
- **The runner control READ** (`runner-check.log`, END rc=0 05:11:10, on merged main): **EVERYDAY 116 of 122, ROSETTA 627 of 650, buckets 0 in both** -- the changed runner gives the same verdicts as the -163 merge gate.

## s554c DONE (the cliff cells on newer SBCLs) -- and PCL DID NOT LOAD ON SBCL 2.6.11

- `CELLS-READY`; report `~/pcl-agent-scratch/s554/sbclcells/REPORT.md` (not in the repo; the table is copied into
  `docs/one-form-design-s553.md` section 9).  **A newer SBCL alone does not cure the cliffs.**
- **#7305 FILED (mine): `sb-ext:make-weak-vector` unexported in 2.6.11 -> no core, no program.**  Verified on the
  two builds.  MEMBER 4 OF s554v (one load-time lookup; bars under 2.6.11 and master from a `git archive`
  extraction).  **#7306 FILED: nothing tests the newest SBCL** (not in a batch; a platform-touching change).
- #2955 RULED for s554v (DECIDED): quote every string; the numeric-use residue is an open rare task.
- THE BUILDS under `~/pcl-agent-scratch/s554/sbcl/build/` (1.2 GB) STAY until s554v is merged (its member 4 uses
  them); `sbclcells/` holds two 36 MB cores + caches: delete both at session end.
- At the s554v merge CLAUDE.md "Dependencies" needs nothing new unless the owner wants a CEILING stated; the
  floor line is unchanged.
- s554v so far: members 1-3 committed with rows; `Pl/t` Dumper files 30 of 30 pass with no expectation edited;
  IO-Compress `000prereq.t` 18 failing rows -> 5, `cz-14gzopen.t` runs whole; board leg running.

## s553h TRAIN-READY `a2ff4a410` (v2-21900, on TIP-s553i `90788ae2e`) -- waits for s553i (-164), then -165

- Bars (tested sha `cf2931551` over `67666158c`; code identical to the tip): gate 383 / 13,345 PASS; **sweep TOTAL
  18,847, 0 new**, failing rows = s553i's own sweep; everyday 116, Rosetta 627, PWC-IN 236, PWC-A 456 + 4 first-run
  timeouts (warm: all four equal perl -- MY MERGE GATE MAY SEE THEM on a cold cache: run the sample warm before
  reading it); corpus-diff 2 of 111 (the parent load moved), emission-ab 62 of 62 same, ir-conform 337 / 0,
  gate-set 638 files nothing moved, drop census base = tree, companion nine one-files base = tree (at the queue's
  front on my word; s553r withdrew its exclusive waiter and re-queues by a look-first script).
- Sample rows: 17 left (cpanrb 2, cpanx 8, cpand 7), 8 re-keyed (#7266, #7264 x3, #984, #7267 x2, #7268).  By the
  cause tables: CPAN-R2 +1, CPAN-X +2, CPAN-D +4 distributions -- NO whole run taken (the numbers move at the
  next recorded run, not at the merge).
- Cost flag #7265: none measurable (the two readers' last, cold arm).
- **MY REVIEW PROBES (perl -> main -> tree; `scratchpad/h/h1..h5.pl`):** #7265 with a boxed slot (base `1,3` /
  `9=U,k=z`, tree = perl), #7260 eight shapes (base wrong on five, tree = perl), #6977 four method-name operands
  (base DROPS the statement, tree = perl), #6972's phase order (tree = perl).  My #7243 / #7014 probes did not
  reach the bug (base = perl): the agent's own tables are the evidence there.
- **FOUND BY THE PROBE, PRE-EXISTING: #7307** -- `use base 'Par'` / `use parent 'Par'` call `Par->import()`; perl
  never does.  Rare (needs a parent whose import acts on no arguments); filed, in no batch.
- Its new tasks: **#7267 ORDINARY, LOUD** (`app->mode` with an imported `app` read as a class when the sub is called
  from another package: Mojolicious::Lite; design in the task; NOT in a batch -- it moves the emission of every
  unknown class name), #7266 #7268 #7261-#7264 rare.  Four companion baseline rows read FIXED on base and tree
  (op/method.t x3, comp/use.t #59): the round's.
- s553i: its companion `--all --quick` (the harness changed: #6860) is running since 05:17; sweep and gate done on
  `67666158c`; transplanted to `90788ae2e`.  Not yet TRAIN-READY.
- THE QUEUE: an exclusive waiter stops EVERY bounded leg from starting (not only "passes" them).  The round now
  looks first (no s553h / s553i leg, no waiting ticket, 25 minutes at most) before each exclusive leg.

## s554v TRAIN-READY `fee5bf763` (four members; on TIP-s553h `419ceb21a`; NO generation bump: the tree carries v2-21900)

- Tip bars (END rc=0 07:31:38): **gate 383 / 13,376 PASS; sweep TOTAL 18,847 (+5), 0 new, 2 unstable (magic.t,
  method.t), drops +0, GATE clean**; ir-conform 337 / 0 / 0; host-leak 31.
- #6711: probes perl / base / tree in its report; the 93 IO-Compress board files 47 PASS / 30 PARTIAL / 2 FAIL /
  14 SKIP, all 162 failing rows already in the board baseline (**the round's 192 NEW rows leave at this merge**;
  five baseline rows did not appear -- `105oneshot-{deflate,gzip,rawdeflate,zip}.t` `*PLAN*`, `112utf8-zip.t` --
  noted as heap / clock dependent: NOT edited, mine to judge at the merge).  A computed `$VERSION` in the
  displaced copy: the die stays (listed).  **RUNNER CHANGE** (`tools/run-dist-t.pl`: the transpile gets the built
  prerequisites on PERL5LIB as the oracle has them): `RUNNER-CHECK` -- of the board's 31 distributions ONLY
  IO-Compress has a built prerequisite, the new line is a no-op for the other 30; the runner's own tests 57 PASS.
- #7320: 22 probe lines = perl (base wrong on 11).
- #2955: `lib/Data/Dumper.pm` = perl's own 2.189 file with the XS half in Perl (45 changed lines; not must-win);
  `builtin::used_as_number` beside the existing `builtin::created_as_integer` (the B shim's precedent).  EVERYDAY
  116 -> 116, ROSETTA 627 -> 627, **PWC-FED 285 -> 290, PWC-IN 236 -> 237, PWC-A 457 -> 460** (five first-run
  TIMEOUTs re-run warm, counted as same).  **COST FLAG: Dumper about 5 % slower.**  Residue = #7370 (rare, open).
- #7305: core + 6 files / 678 tests PASS under 2.6.11 and master; floor test 10 of 10.  No full gate there.
- Rows edited by it: pwcfed-causes loses six, gains 03731 (#7370); pwcin-causes loses 00679 (a join with s553r).
- AT ITS MERGE (-166): rebase `--onto` the merged main; close #6711 #7320 #2955 #7305 after the row check; the
  cost flag; "Test Status" (ordinary count, the sample numbers only from a RECORDED run); delete the SBCL builds.

## MAIN-READY-164 = s553i MERGED (code `efdc27469`, v2-21800)

- s553i `TRAIN-READY: ca6e94378`; its tip had moved once more (its whole companion `--all --quick` found two
  regressions of its member 3 the sweep cannot see -- `op/inccode.t` rows 31 35, `op/require_gh20577.t`: an
  object in `%INC` passed to a sub lost its class; fixed in `%p-marker-elem-box`, which I read).  Bars: gate
  383 / 13,340 PASS on the final tip; **sweep TOTAL 18,847 (+5), 0 new, 2 unstable, drops 5, GATE clean** on its
  parent (same code); hash-readers 823 of 900 NEW 0; ir-conform 337 / 0 / 0; everyday 116; Rosetta 627 (on
  `67666158c`); corpus-diff IDENTICAL, emission-ab 88 SAME (on `3dc2941c0`).  Companion one-files: attrhand
  0/0 -> 4/0 OK, universal 132/12 -> 134/10, method 108/18 -> 111/15, ref 216/29 -> 217/28, inccode 79/10 -> 80/9.
- NOT VERIFIED by it: `signals-01.t` row 26 failed ONCE in a gate under load (then 0 of 60 under load on each
  tree, and my merge gate is green); Rosetta / whole companion / corpus-diff not re-run after the `%INC` fix.
- My rebase onto main: clean (records joined by git), code identical to `ca6e94378`.  **THE MERGE GATE**
  (`merge-gate-164.log`, END rc=0 07:57:11): **383 files / 13,340 rows PASS; ROSETTA 627 of 650, buckets 0;
  EVERYDAY 116 of 122 (both runs), buckets 0.**
- CLOSED (no row keyed on any; the rows that name #6974 / #6995 are notes): **#6974 #6996 #6984 #6995 #6860 #6884
  #7101 #7240 #1485 #2061**.  Open from it: #7102, #1819, #2407, #7244 (rare).  Count: 7 ordinary + 163 rare.
- THE TRAIN AFTER IT: s553h RESTACKED `2cb29ccf8` (targeted rows 7 files / 341 PASS; code = its tested tip +
  s553i's hunk); s554v restacked `62fe02d1d` and TAKES THE TRAIN'S TIP GATE + SWEEP ONCE (for both).  -165 = s553h
  is merged on its restack + my merge gate; -166 = s554v on its tip bars.
- ROUND-GO NOT YET CREATED: the round's exclusive legs wait until the train is through (-166 pushed).
- The companion movers s553i names for the round: 27 files moved against the -144 snapshot; five edited by it,
  ten the same on s553g's tree (`current_sub lexsub hints signatures gmagic subval use leaky-magic fs subst`).

## MAIN-READY-165 = s553h MERGED LOCALLY (code `5ec79cc4e`, v2-21900) -- PUSH AFTER -164's CI IS READ

- Restacked `2cb29ccf8` -> rebased onto main `5ec79cc4e`, code identical.  **THE TRAIN'S TIP BARS (s554v on top of
  it, `62fe02d1d`, END rc=0 08:01:11): gate 383 / 13,376 PASS; sweep TOTAL 18,847 (+5), 0 new, 2 unstable, drops
  5, GATE clean.**  s553h's own bars (on the older s553i tip) are in its section above.
- **THE MERGE GATE** (`merge-gate-165.log`, END rc=0 08:11:27): **383 files / 13,359 rows PASS; ROSETTA 627,
  buckets 0; EVERYDAY 116 (both runs), buckets 0.**
- CLOSED (no keyed row): **#6972 #6977 #6997 #6999 #7260 #7001 #7243 #6849 #7014 #7000 #7265**.
  **Count: 4 ordinary (#6485 rows open, #6903, #2955 + #7320 fixed in s554v) + 162 rare.**
- No cost flag (#7265: none measurable).  The cause tables say CPAN-R2 +1, CPAN-X +2, CPAN-D +4 distributions:
  NOT in "Test Status" until a recorded run (s554i's CPAN-D run is on -163; the round's are on -162).

## MAIN-READY-166 = s554v MERGED (code `91ea2e504`, v2-21900 unchanged) -- THE TRAIN IS THROUGH

- CI of the -164 push (`73a148854`): SUCCESS (read before pushing -165 and -166, which go out in one push).
- s554v rebased `--onto main 2cb29ccf8`: clean, code identical to `62fe02d1d` (the tip-bars sha).  **THE MERGE
  GATE** (`merge-gate-166.log`, END rc=0 08:22:50): **383 files / 13,376 rows PASS; ROSETTA 627, buckets 0;
  EVERYDAY 116 (both runs), buckets 0.**
- CLOSED: **#6711 #7320 #2955 #7305** (no keyed row ON MAIN; the round's branch holds 192 IO-Compress rows keyed
  #6711 from its -162 run: told to take them out before ROUND-READY, see below).  Open from it: #7370 (rare; the
  Dumper residue), #7306 (the newest-SBCL test leg).
- **Count: 2 ordinary (#6485 fixed, four CPAN-X rows wait for the round's run; #6903 designed, s554f not
  launched) + 162 rare.**
- Cost flag in REFERENCE: Dumper about 5 % slower.  The sample numbers s554v read (PWC-FED 290, PWC-IN 237,
  PWC-A 460) are NOT in "Test Status": no recorded run of the merged tree yet.
- **ROUND-GO CREATED** after the push: the box is the round's (companion quick, full companion, the samples).
- Worktrees of s553h and s554v archived and removed; the SBCL builds and `sbclcells` cores deleted.

## s554f (#6903) STAGE 1 `MEASURED:` -- my rulings sent; stage 2 starts BY ITSELF if the cost leg meets the bounds

- Loop forms: all loops end in `%p-loop-driver` / `%p-do-loop`; NOT covered by loop edges: `p-redo`, dynamic redo,
  `p-goto-region`'s loop (all `cl/`), and a raw `(go :LABEL)` (`ExprToCL.pm` ~3437; 15 labels in the corpora).
- Probes perl / base: `sig2.pl` base `bad=1,2,3` (the bug); the base PASSES alarm + die in recursion / redo / goto
  / regex -- loop edges alone would BREAK those.  Differences found on main: the same signal NESTS (perl: no),
  another signal WAITS (perl: nests), arrival order (perl: signal number), a second pending handler runs after the
  first died (perl: not), `$!` / `$@` leak from a handler (#7350), accept / recv / flock restart (#7351), a die
  swallowed by syswrite / send / pipe close (#7352), `sleep`'s value one short (#7353, rare).
- **RULED (DECIDED s554): the set = loop edges + SUB ENTRY** (+ the cl-only forms, block-builtin elements, s///e
  rounds, before a `%SIG` store, before fork / exec / exit / system, region / held-write / eval ends, after kill);
  `goto LABEL` polls at its one emission site (the one `Pl/` change, allowed); **a regex match stays a
  direct-delivery region**; delivery as perl; #7350 #7351 #7352 are members; the poll = one `defglobal` read.
  NOT the statement marker (the agent's recommendation): it polls where nothing can run long, +4-9 % code size.
- Preliminary cost (not exclusive; layout moves a tight loop by ~6 %): no verdict.  THE COST LEG IS OWED
  (exclusive, between the round's legs): base / L / LS on its micro rows AND `tools/bench-exec.pl`, 8 layouts.
  **GO if every bench row <= +2 %, micro rows with a body <= +2 %, empty loop and call rows <= +3 %; else it
  STOPS with `COST:` and I decide.**  Generation v2-22000.
- **The count is 5 ordinary until stage 2 lands** (#6485 rows open, #6903, #7350 #7351 #7352 all in s554f);
  CLAUDE.md "Test Status" says 2: corrected at the next records commit.

## CI RED on the -166 push: the calendar guard (my miss), fixed

- `Pl/t/review-calendar-01.t` row 4 failed on CI for `3db75f939` and the two pushes after it: `closed-sets-whole` reached 8 of 4 merges (twice its threshold) when the status paragraph was bumped to -166.  My pre-merge guard run was BEFORE the bump, and the merge gate runs before the records commit.  Nothing else failed in that CI run.
- Fixed by a grace for s554 on `closed-sets-whole` (the round ran it on -162, recorded on its branch) and on `sample-cpand` (s554i ran it on -163; it would have reached twice at the next merge).
- **THE RULE FOR THE MERGE STEP: run `prove Pl/t/review-calendar-01.t Pl/t/claude-md-size-01.t Pl/t/verdict-register-01.t` AFTER the status bump, before the records commit** (the merge count the calendar reads is the paragraph`s MAIN-READY number).

## SESSION END 2026-12-24 about 11:05 (the owner's word, ten minutes' notice)

The three running agents (s553r, s554f, s554i) were told to stop clean: queue nothing, commit finished records on
their branch (s554f: stage 2 as ONE WIP commit, unreviewed), write their STOP file.  The hand-over is
`s554/resume-after-stop.md`.  Nothing was merged after -166; CI is green on `523e6b71c`.
