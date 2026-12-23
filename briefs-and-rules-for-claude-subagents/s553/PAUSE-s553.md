# s553 -- the running notes of the reviewing session (2026-12-22; newest at the bottom)

## 18:25  START from `s552/resume-after-stop.md`
* The owner at the start: continue; FOUR tasks at a time (for this session; the number counts review agents); the
  box is ours alone (rebooted minutes before; nothing running, the heavy queue empty).
* CI: green on `05bf8cd3` (the head) and the pushes before it; the scheduled install matrix of 2026-12-21 green.
* **PPI pull request #459: no new comment since 2026-12-12.**  Upstream: the maintainer's ports #491 (a `-` after
  `)` or `]`) and #495 (a `-` after a module version) are MERGED (2026-12-19), #484 (caret variables) and #476
  merged 2026-12-15; open: #486 #488 #489 #490 #492 #494 (+ #480 #483).  #488 is his fix for the comment between
  a quote operator and its delimiter (our #6583's family), #494 for `v1 =>` (his issue #482).  My reading is
  unchanged: no rebase batch until his ports are in; told to the owner at the session's first report.

## 18:30  THE SOAK FIRST (the owner's word at the end of s552)
* s552e resumed by a NEW Opus agent on `agent-a9fea2894e0e5c509`, alone on the box: the soak (objchurn 10 minutes,
  exclusive) started 18:31:18; then the rebase onto `05bf8cd3` (records only), the targeted guards, the three record
  steps, MERGE-READY.  Nothing else is launched until the leg has ended.

## 18:30 - 18:45  Written while the soak held the box (reading and writing only)
* **`s553/s553a-prompt.md`** -- the runtime scaling fix batch, part 1: #6787 (a failing `\G` scans to the end),
  #6786 (the pos / `each` tables weak), #6791 (the scanner cache's bound) and the soak's server learning the request
  shape of the review's 6.8.  RULED in the brief: #6791 = `clrhash` at a cap C taken from the population (a
  two-generation table only if a C + 1 round-robin shows a recompile storm); a pos slot on the box is NOT built
  (a number above 3 % on the `//g` or `each` loop comes back to me).  Runtime only: no generation.  Ids 6900-6919.
* **`s553/s553b-prompt.md`** -- part 2, strings: #6780 (c) (a read at the buffer's end is an append), #6783
  (`rindex`), #6789 shape (ii) (RULED on the review's measurements: the readers take the box through the existing
  compiler-macro mechanism; no displaced view), #6788 (`readdir`), #6784 (`sprintf`), #6781 (A) the lazy snapshot
  (kept only if the bench's call rows hold within 1 %, else reverted), #6780 (a) as a design note only.  Ids
  6920-6939.  OUT, for the owner's code-generator decision: #6785 (`keys` counted: an emission change) and #6782.
* **`s553/s553w-prompt.md`** -- #6880's collecting half: one read-only agent, `tools/where-we-are.pl` + the
  evidence sections of `docs/where-we-are-s553.md`; the answers page, the options and the recommendation are mine.
  Ids 6940-6949.
* **RULED for s552h** (the ruling owed, rule 12): (a) the prepared fix IS APPLIED (`pending/p3.pl` + `r25.pl`: an
  anonymous sub that calls through a code reference is a frame; +2.2 % of the closure's anonymous subs, +3.5 ns a
  call each -- correctness over a fix's cost, the cost flagged); (b) #6845 stays filed rare and is listed in
  ns-mro (`pending/ns2.pl`).
* THE ORDER OF THE FOUR PLACES: s552e (finishing) + s552s (rebase + gate) + s552h + s552i now; s553a and s553w take
  the places s552e and s552s free; s553b the next.  The round (-145 .. -155) and the meta review are mine, after.

## 19:05  THE SOAK HAS RUN; three more agents launched (four at a time)
* s552e's first soak leg (18:31) ran on a COLD cache (the box had just rebooted); the agent repeated it warm:
  **18:42 - 18:52, objchurn 10 minutes: 456,383 iterations, 760.6 it/s, RSS 53.1 / 94.2 / 81.5 MB, fds 33 / 1,024,
  exit 0** (s551c's row: 437,130, 729 it/s) -- the judgement and the cold comparison (a third exclusive leg,
  19:00) are in its report.
* LAUNCHED at 19:04, each told the box is held by `s552e-cold` until about 19:10:
  - **s552s** resumed in place (rebase onto `39159312`, the full gate, a smoke cell of the probe for s553a / s553b);
  - **s552h** resumed in place with the ruling (p3 + r25 applied, ns2 listed, the ir-spec drafts); it rebases when
    I send "main is now" after -155, then every bar on the final tree;
  - **s552i** in a new worktree (the compiler half: #6706 #6707 #6592 #1718 #6842), BEFORE numbers in its launch
    message; #6592 half (b) waits for s552h's merge.

## 19:10  THE MODEL: the `opus` pin now gives `claude-opus-5-6`
* All agents wrote `claude-opus-5-6` to MODEL.txt; s552i stopped itself on the frame's "requires claude-opus-5-5".
  The Agent tool has no pin for 5.5.  ACCEPTED on my reading of the s501 ruling (the current Opus, not an older one,
  not the launcher's model); told to the owner at once; every launch message now carries the sentence.  Memory
  `feedback_subagents_must_pin_model` updated.

## 19:05 - 19:18  THE BOX SAT IDLE FOR 12 MINUTES (the owner saw it: three agents "waiting for a shell")
* s552e queued an exclusive comparison I had not asked for (`cold2`: why its first soak leg ran at half pace).  An
  exclusive leg blocks every bounded leg from starting once queued, then waits up to 20 minutes for a 1-minute
  load below 2 -- and with five agents the others' light work keeps the load at 2.5.  Nothing ran.
* DONE: the leg withdrawn by message (s552e to MERGE-READY on what it had); **heavy.sh: a bench leg waits at most
  5 minutes for a quiet box (was 20)**; the old script is `heavy.sh.four-slot-s552`.  Every launch message now
  says: exclusive legs back to back near the end, none the brief does not ask for, a timing is A/B inside ONE leg.
* The owner then allowed FIVE in parallel "if it is faster": the fifth place went to s553w (light, read-only).

## 19:20  MERGED: s552s (no number) and s552e = MAIN-READY-155
* **s552s** `e4be2649` (rebased onto main, gate 382 / 13,167 PASS on its tree, scaling-probe.t 279): fast-forward;
  CLAUDE.md's Deep-Dives line and REFERENCE's description gain Part 3; DECIDED's soak line names the merge; #6590
  closed; worktree archived (646 MB: `wt-archive/s552s-agent-a14550cbc06272b56/`, the tasks' `scratch/s552s/...`).
* **s552e** `51f0cc23` (MERGE-READY `254dbb87` rebased): the soak PASS WITH A LISTED LIMIT (456,383 iterations,
  761 it/s; RSS 51.8 / 92.0 / 79.6 MB; live heap 26.4 MB flat; GC pauses 13 / 11 ms).  The merge gate runs.
  - **#6802 is NOT random** (its finding): the row dies as a function of the core image and the LENGTH of the work
    directory's path (this core: 13-15 characters fatal; the row's tempdir is 15); the base has the window at 44.
    The s552 log's "15 of 15 on each side" used long directories and could not see it.
  - **#6726** (new): the first soak leg, minutes after the reboot, ran at half pace for its ten minutes (22 MB
    more live heap, cause unknown).  I took its discriminating comparison as a BOUNDED leg (base vs merged tree):
    first run 244 vs 225 it/s, warm 166 vs 197 under load 10-19 -- the tree is not slower than its base; the
    quiet-box measurement stays owed (its move-aside step never worked: a glob over 291,770 cache entries).
* LAUNCHED 19:21: **s553a** and **s553b** (new worktrees, base `51f0cc23`); s552h and s552i told "main is now".

## 19:45 .. 20:00 -- MAIN-READY-155's records, s553w merged, the review written, s553d launched

- **-155 (s552e)**: the merge gate on main `Files=382, Tests=13180`, `Result: PASS`; ROSETTA 627 of 650; EVERYDAY 116 of
  122 twice.  The Rosetta history row was lost twice to a "dirty" tree (my notes file, then agents' task files) and is in
  now (`e05fb8b7`), after `tools/everyday-smoke.pl` `git_state` stopped counting `dot-claude-in-home-dir/` (#6587
  closed; tools tests 586 rows PASS).  Records `6dcd07c7`, pushed.  s552e's worktree archived
  (`wt-archive/s552e-agent-a9fea2894e0e5c509/`, 408 MB) and removed.
- **s553w merged without a number** (`f98c7bfc`; tools + docs + baselines only: six guard files 108 rows PASS on main;
  the full gate comes with -156).  The judgement half of `docs/where-we-are-s553.md` is mine and is written: answers,
  seven options, a recommendation, EIGHT decisions for the owner (D1 .. D8).  The population split behind "18 % of
  all distributions" is computed from `docs/rosetta-plan.md` 10b's counts (3,249 with a verdict of 4,000 walked).
- **s553d launched** (the fresh draw of kind 3, CPAN-R2; `s553/s553d-prompt.md`; task IDs 6970-6989; ONE exclusive leg,
  its run; on -155's code, no rebase before the run).  Thresholds fixed in the brief.  Five agents on the box now:
  s552h (at `bars2`), s552i, s553a, s553b, s553d.
- **The triage count reads 7 ordinary**: s553b filed #6920 (`push @r, eval { die }` leaves an undef) and #6921
  (`sprintf("%s", $aref)` spreads the array).  Both are to be read at its report: found, or made?
- **STILL WITH THE OWNER**: the code generator's small fixes as one batch (the draft
  `s553c`: #6785 #6782 #6720 #6593 #6762 (i)) -- asked, not answered; nothing launched.
- CLAUDE.md is at 39,801 of 40,000 bytes: -156's "Test Status" edit needs a trim first.

## 19:55 .. 20:00 -- the third method review; ONE list of the owner's decisions; the round's place

- **`docs/method-review-s553.md`** written (mine, on s553w's tables): layers in dependency code (found per fixed 1.09
  since s550; ordinary 0.40 against 0.09), the two steps without a merge slipped again, three rules followed to the
  letter, the decisions spread over five places.  Its rulings are in DECIDED `## s553`.  #6881 filed (the script
  samples' widening, promised at s550 and lost).
- **THE ONE LIST of open owner decisions**: `docs/plan-post-s433.md` section 4 (fifteen lines; D1 .. D8 of the #6880
  review are its line 1; the code generator's small fixes line 2).  The hand-over note quotes it and nothing else.
- **THE ROUND is a batch with a place from now on** (s553r; brief = `s547/s547r-prompt.md` + a start note as
  `s551/s551r-start.md`).  It is launched when this session's merges are in and the box has a lull -- it needs
  exclusive legs for hours and five agents hold the box now.  Unrounded code merges: -145 `cf7a20f2` (s550f), -146
  `0039940c` (s551a), -147 `3593afd1` (s551e), -148 `95819ac3` (s551d), -149 `3ff5d35e` (s551c), -150 `f709a4da`
  (s552a), -151 (s552b), -152 (s552c), -153 (s552f), -154 `250e4569` (s552d), -155 `51f0cc23` (s552e); runners and
  tools: `85bb5186` (s551f), `e4be2649` (s552s), `f98c7bfc` (s553w), `6dcd07c7` (`git_state`).
- **A MISTAKE OF MINE**: `prove ... | tail -1 && git commit && git push` -- the pipe hid a failing guard row
  (`claude-md-size-01.t` 9: the Deep-Dives index wants whole file names) and the commit went out; fixed one commit
  later (`CLAUDE.md` 39,826 bytes).  The CI run of the commit between them will be red on that row.  The rule
  exists (read `$?`, no pipe before a commit); I broke it.
- From this session on a batch's merge note carries its agent's tokens, tool calls and wall time (s552h's resume so
  far: 318,033 tokens, 62 tool calls, 47 minutes at its first green bars).

## 20:02 -- RULED for s553a (its QUESTION: weak tables cost 1.2x .. 4.6x on the loops that touch them)

- **#6786: the SCRUB stays** (strong tables; past a limit on entries or on heap, at an entry's creation, the entries
  move to weak tables, the young generations are collected, the survivors move back; a full collection if too much
  survives).  Weak tables are not taken; perl's own shape (a position on the scalar, an iterator field on the
  container) is filed as a decision task, not built.  The bar reads "bounded by the stated limits", not "about 0".
  Conditions: no scrub while anything walks a table (every walking site listed); a row that a live position survives
  a scrub that really ran; the pause (233 -> 448 ms at 400 MB live) is a cost flag and member 4's two soak legs
  decide whether it comes back to me.
- **#6791: two generations at a cap of 4,096**, both tables (the scanner table and `*p-regex-op-cache*`): the storm at
  cap + 1 is real (6.02 s with `clrhash`, 0.67 s with two generations, perl 1.16 s).  THE CONDITION: an evicted entry
  holds no semantic state -- rows for `/o`, `m?PAT?` + `reset`, the empty pattern, a kept `qr//`, the last match's
  variables, each cycling more than two generations in between; state found there moves to the op's own cell.
- Member 1 is done (#6787: 28 s -> 0.04 s on the 20,000-token lexer) and fixed a silent wrong on its way (a list
  `\G` match dropped unmatched groups): its own task and row.
- s553a so far: 352,982 tokens, 74 tool calls, 38 minutes.

## 20:06 -- #6920 and #6921 are FOUND, not made (probed on -155's code)

- perl / main: `push @r, eval { die }` -> 0 / 1 elements; `sprintf("%s %s", [7, 8], "x")` -> `ARRAY(0x..) x` / `7 8`;
  `sprintf("%d-%s", 3, [1])` -> `3-ARRAY(0x..)` / `3-1`.  Both ordinary; criterion 1 reads 7.
- **s553b fixes #6921 inside its sprintf member** (told; if the spread is in the call's lowering and not in sprintf, it
  stops on the member and says so).  #6920 goes to the next fix batch.
- WHY NO SAMPLE SAW #6921: admission needs three identical perl runs, so a program that prints an address is never
  admitted.  Written into `docs/method-review-s553.md` section 8; the recipe change (mask addresses on both sides)
  rides with #6881.

## 20:10 .. 20:16 -- s552i waits for -156; s553x launched (the XS wall measured)

- **s552i: `WAITING FOR MAIN`** (WIP `58e3fbc7` on `51f0cc23`, v2-21200; all five members written; guard rows fail on
  the base; corpus-diff identical at `b464d264`; `re/reg_pmod.t` 4 / 24 -> 87 / 1; Moo `no-moo.t` 16 / 0).  Not
  MERGE-READY.  It needs s552h's merge for #6592 half (b), the walk with no stand-ins and Data-Queue (its one-file
  run timed out at 60 s on base and tree: a 400 s run is owed).  Its walk's programs 07-11 stop on
  `Mojo::Reactor::EV->can('new')` being true for a class never loaded -- to check against s552h's tree at its merge.
  New from it: `no Test2::IPC` and `no autovivification` now DIE where the base ignored the line (#6861; the second
  is XS).  So far 141,722 tokens, 210 tool calls, 67 minutes.
- **s553x launched** (`s553/s553x-prompt.md`, task IDs 6990-7009): kind 5, CPAN-X -- kind 4's 1,833 `xs-dep` refusals
  walked with the closure unpacked and NOTHING built; perl's admission decides what needs compiled code (the wall as
  a number), then a sample of 100 and ONE run on my order.  Its first clause to settle: the confined perl must see no
  installed XS module (two controls: Clone must fail, Params::Util must work).  It is decision D3's measurement, taken
  on my default; no code changes.  It stops at `WAITING FOR THE RUN ORDER`.
- s553d: the build is done, the warm-up and the Rosetta proof run; its one exclusive run is queued after them.
- Agents now: s552h (bars2), s552i (waiting), s553a, s553b, s553d, s553x.

## 20:20 -- RULED for s553x (two questions before its walk)

- **The confined perl's view**: one `@INC` directory (`site_perl/5.40.3/x86_64-linux`) holds 8 non-core compiled
  modules; an empty mount over it hides them (`PCLConfine::hide`, `--hide-compiled`), for the perl oracle only.  The
  Clone control fails as it must.  Params-Util 1.102 ALWAYS loads its XS half unless `PERL_PARAMS_UTIL_PP` is set, so
  the second control reads "fails without the switch, `ok` with it".
- **Q1: no switch in the walk and the sample** (perl decides with nothing helped), **plus ONE second perl-only pass**
  over the walk's `needs-xs` candidates with a fixed list of the modules' own environment switches (a variable or
  nothing: no patch, no stub).  Two bounds: nothing done; the authors' own twins switched on.
- **Q2: reading B**: `needs-build` is not applied to an unbuilt XS distribution (Clone 0.51 keeps `Clone.pm` at its
  root: as written the layout would refuse 1,392 of the 1,833 before perl decided anything).  Under B about 872
  reach perl, 723 stay refused for a pure-Perl dependency's layout (undecided, not "not XS": a culprit table and a
  tooling task for a static staging rule), 205 are too large.  Reading C (stage root-layout modules) is not built.
- Its load test, nothing built: Params::SomeUtil, Package::Stash, Class::Load, Params::Validate, DateTime,
  List::MoreUtils, Template, Mouse, Sub::Identify, Text::CSV and JSON LOAD; Params::Util (so Moose), HTML::Parser,
  Net::SSLeay, Class::XSAccessor and Set::Object do not; DBI, JSON::XS and Clone (so HTTP::Message, LWP) have no `lib/`.
- CI at 20:21: green on `6dcd07c7` (-155's records), `6cb7b95a` and `0f104316`; RED on `c37680f7` as expected (the
  index-line guard row a pipe hid; fixed by the next commit, which is green).  (The clock times of the last five
  headings were written from memory and were up to 25 minutes late; corrected here from `date`.)

## 20:36 -- s553d's sample is built; THE ORDER OF THE EXCLUSIVE LEGS

- **s553d: `WAITING FOR THE RUN ORDER`** (worktree clean at `6fd36bf6`, the code of -155).  B1 walked 1,500 of 10,696
  names; refused: `seen-as-dep` 5, author-cap 105, non-core-dep 876, no-lib 131, xs 122, no-tests 58, no-meta 49,
  unpack 2, pcl-ships-it 1; at admission perl-fails 15, nondeterministic 3, skip-all 1.  **Admitted N = 132
  distributions, F = 383 files, 120 authors** (half A: 137 / 433).  Half A's FIRST census by origin, for the
  comparison: 73 failing = open-key 37 (32 of them #6140, PCL's Test::More), listed 19, new 15, harness 2.
  Its report so far: 307,670 tokens, 55 tool calls, 44 minutes.
- **THE BOX DOES ONE EXCLUSIVE LEG AT A TIME and five batches have some**: s553b two benches (queued 20:33), s552h
  the whole CPAN-D run + a bench, s553d its run (40 min), s553a two soaks + a bench, s552i a CPAN-D record + a
  bench, s553x its run, then the round.  ORDER: s553b's benches (already in), s552h (its merge unblocks s552i and the
  rebases of s553a / s553b), then s553d's run on my word.  To cut the exclusive time: **a whole sample run that is
  compared row by row against a known table is a BOUNDED leg** (s552h's CPAN-D run, told; s552i's the same), a
  timeout in it re-run alone; a FIRST run of a sample (s553d, s553x) stays exclusive; a bench's rounds are ONE leg.
- s552h is asked for one probe before MERGE-READY: `Never::Loaded->can('new')` with the file on `@INC` (s552i's walk
  saw it true for Mojo::Reactor::EV with stand-ins).

## 20:50 -- s553x stage 1: THE XS WALL, perl only (`WAITING FOR THE RUN ORDER`, head `54fda568` on `33c22580`)

- Walked 474 of the 1,833 (stopped at 100 admitted, 255 files; nothing fetched).  281 (59 %) UNDECIDED: needs-build
  206 (common-sense 45, Test-Warn 43, Types-Serialiser 32, IO-String 25, Pod-Parser 24 ... -- a static staging rule
  would decide 78: #6990), too-large 53, others 22.  Of the 193 perl judged: **admitted 100 (51.8 %), needs-xs 51
  (26.4 %)**, skip-all 29, perl-fails-other 12, nondeterministic 1.
- CAVEATS (the agent's, both right): in 41 of the 100 no admitted file loads the distribution's own code (POD and
  boilerplate tests), so "works with nothing compiled" is 31 % .. 52 % of the judged; 27 of the 51 needs-xs miss a
  root-layout `.pm` (Clone, DBI, Tk), not an object -- reading B's consequence.
- The switches (47, `baselines/cpanx-switches.tsv`) rescue ONE of the 51.  Culprits: Clone 12 (alone in all 12; PCL
  ships a shim), Params-Util 6, DBI 4, Tk 3.  35 of the 100 admitted closures hold Clone.
- Written into `docs/where-we-are-s553.md` Q2: the addressable part of CPAN moves from 28 % to 35 .. 40 % on what
  was judged.  THE RUN ORDER comes after s553d's run; its census is to carry an "own code" column (does an admitted
  file load a module of the distribution), so that the number can be read on the 59 as well as on the 100.
  So far 206,701 tokens, 43 tool calls, 18 minutes (two stops for rulings).

## 21:08 -- exclusive legs chained and starved s552h; stopped by message

- Since 20:33 five exclusive legs of TWO batches ran back to back (s553b bench3, bench6, s553a bench, s553b ctl,
  s553a soakB), each queued while another ran: a bounded leg cannot start while one is queued, so **s552h's warm-up
  waited from 20:45** -- the batch whose merge the others wait for.  Told s553a (finish the soak pair, then none) and
  s553b (none) to queue no exclusive leg until "exclusive legs are open again".
- THE QUEUE'S RULE TO CHANGE (not tonight, mid-flight): an exclusive leg should not pass a bounded leg that was
  queued before it.  As it is, "near its end, back to back" in every brief adds up to a chain when three batches end
  together.  For the next session: either that order rule in `heavy.sh`, or exclusive legs only on the reviewing
  session's word (as s553d and s553x already have it).
- **s553b member 6 (#6781) STAYS** (ruled): the bench cannot resolve 1 % on `anoncall` (the same pair: -9.9 % then
  -1.5 %; a control core that never calls the new function: -6.3 %; the function is called 0 times in those rows;
  the leave site is 73 instructions both ways).  The 1 % bar reads "no loss that survives a control".  Open from its
  member 3: `ovlbool` -4.8 %, `json-rt` -3.4 %, to a control.

## 21:20 .. 21:40 -- the owner: use the free processor and memory; a fifth slot; s553d's run taken; s553e launched; s553a's soak pair

- **THE BOX WAS UNDERUSED** (21:31: load 3 on 16 cores, 10 GB available, four slots full of light legs).  **A FIFTH
  BOUNDED SLOT** in `~/pcl-agent-scratch/s513/heavy.sh` (opens at 7 GB `MemAvailable`, `HEAVY_SLOT5_MIN_KB`; an
  exclusive leg locks all five; the old script is `heavy.sh.four-slot-s553`; tested in a scratch `HEAVY_DIR` with six
  bounded legs and one exclusive; installed by an atomic `mv` at 21:32).
- **s553d's run is taken NOW as a BOUNDED leg** (my change to its clause 5: one confined process at a time on 16
  cores; a timeout is re-run alone and both numbers reported; the box's state written before and after).
- **s553e launched** (`s553/s553e-prompt.md`, v2-21400, IDs 7010-7029): #6920 (the ordinary silent wrong), #6623 +
  #6621 (the bareword rule reads position under strict: 10 CPAN-D distributions), #6624, #6627 (shim), #6724
  (measurement first).  Member 2 last if s552i has not merged.  Seven agents now.
- **s553a: `WAITING FOR MAIN`** (head `423df43f`, WIP).  THE SOAK PAIR, ten minutes each, the server with the 6.8
  request shape: **the BASE FAILS point 3 (live heap +116 MB from Q2 to Q4, about 23 MB a minute); the tree passes
  all five (-14 MB)**; longest pause 89 ms base, 98 ms tree (the scrub's one full collection 25 s in, 361 -> 35 MB,
  on a leg that had compiled the program itself; 24 ms after it).  So criterion 3 is NOT met on main with a real
  request shape: the owner-decisions line 5 says so now.  Accepted: one more warm tree leg for a like-for-like pause.
  Bench: `textproc` +10.5 % from the scrub's limit check, changed to every 16th entry (+2.5 % on a shared box; the
  exclusive re-run owed); small loops 3-9 % in the exclusive leg, a padded base moves as much (layout; the control
  decides).  More than 8,192 patterns in rotation recompile at every match (1.0 s against 0.05-0.09 s): a cost
  flag, rare.  Condition 2 met (`%p-side-collect` holds the only walks; a scrub due inside a `%SIG` handler waits).
  Condition 8 met for eviction; `/o` (#1723), `m?PAT?` (ns-reset) and the empty pattern (#1916) are wrong on the
  base too and unchanged.  Cap: the largest program holds 84 patterns; both tables full 25-32 MB.  Lexer cell
  30.75 s -> 0.04 s.  Tasks: #6900 (the list `\G` wrong, fixed), #6901 (the position on the scalar: decision),
  #6902 (rare), **#6903: a `%SIG` handler can run in the middle of a hash insert -- the base lost entries silently
  in one run of three and died with a Lisp error in another.  RULED: ordinary and IN; it counts for criterion 1**
  (a handler that touches a hash is what a server's `CHLD` / `ALRM` handler does).  It needs a design (perl defers a
  handler to a safe point): the next batch's, not s553a's.
  So far 322,159 tokens, 194 tool calls, 134 minutes.
- Criterion 1 as of now: #1718 #6485 #6592 #6708 #6842 (in s552h / s552i), #6921 (fixed in s553b), #6920 (s553e),
  #6903 (no batch) = 8 open on main.

## 22:45 -- THE TWO FIRST RUNS ARE IN (both on the code of -155, both as bounded legs beside each other)

- **CPAN-R2 (the fresh draw, B1): 89 of 127 distributions (70.1 %), files 284 of 364** (s553d; 5 distributions left
  N and 19 files left F as drifted).  By the thresholds fixed before the run: >= 70 % = THE FIXES CARRY -- by ONE
  distribution (88 would read 69.3 %).  Half A was 46.3 % at its first run and is 77.8 % now.  The timeouts are being
  re-run alone; the census (origin column) decides how the gap to 77.8 % reads.
- **CPAN-X (kind 5, the XS closures, nothing built): 62 of 100 distributions (62.0 %), files 170 of 254** (s553x; 1
  file drifted).  The three-way split (own-code / not) and the timeouts alone are owed with its census.
- **s553e REVIEWED WHILE ITS BARS RUN** (all five members committed 35 minutes after launch; head `5ba1bcfb`).
  My probes, perl -> main -> tree, lines differing from perl: member 1 (24 list positions of a dying `eval`) 16 -> 0;
  member 2 `Name->m` with the sub declared later (`version`, `Carp`, `constant`) 7 -> 0; a `use strict` further
  down (the task's two programs + four bareword positions) 9 -> 0; strict regions that must STAY right (`no strict
  'subs'` in a block, in a sub, in an eval text, a known sub in four positions) 0 -> 0.  NOTE FOR A PROBE WRITER: a
  file that holds any `no strict` was lenient as a whole on the base, so such a probe never reaches #6621.  Member 3:
  the task's program right; a SCALAR and a HASH target are announced and ignored as on main (not this batch).  The
  diff: `_premerge_strict_pragma` and the three setters of the file-level pragma are DELETED, one reader
  (`_strict_subs_here` over `lexical_region_at_token`, shared with strict refs).  Its `cl/pcl-test.lisp` change
  (member 4) owes the companion `--all --quick`: ONE exclusive leg after its LAST rebase, on my word.
  Met on the way, same on main: `main->can("fwd")` after a bare `sub fwd;` is false (perl: true) -- rare, not filed
  by me (no neighbour hunt); `exists &P::after` inside a BEGIN above the sub is true (rule 3's early definition).

## 23:08 -- the owner: is the run optimized for memory and processors?  NO: three batches idled; THE MERGE TRAIN

- **MEASURED 23:04**: load 12.4 on 16 cores (66 % user + 10 % system, 24 % idle), 7.7 GB available of 13.2, four
  slots held (two whole / keyed CPAN-D runs at one process each, two full gates), nobody queued.  So the SLOTS were
  used; the waste was elsewhere: (1) **s553a, s553b and s552i idle "WAITING FOR MAIN"** behind s552h's serial legs,
  with every bar of theirs still to run AFTER a rebase; (2) the exclusive legs still owed (s552h's bench, s553a's
  four, s553b's, s553e's companion): each stops five batches.
- **THE FIX (ruled; `docs/DECIDED.md` s553 "THE MERGE TRAIN")**: all three run their bounded bars NOW on their
  present base (= main's code); merges in the order of `TRAIN-READY` (s552h first, s553e last); after a rebase only
  what a rebase can break; my merge gate per merge; ONE sweep + ir-conform on the tip (mine); NO per-batch bench --
  ONE on the tip in the round's window, each batch's control recipe in its STOP.md (s553b's is also in
  `~/pcl-agent-scratch/s553/s553b/`); s553e's whole CPAN-D run is taken once, after its final rebase, as the tip's;
  s553e's companion `--all --quick` is the one exclusive leg left before the round, on my word.
- Not a sixth slot: memory is the limit there (a leg peaks at up to 3 GB under its 4 GB fence; GNOME's oomd killed
  the session twice at four heavy legs with a browser up).
- s553b: squashed to `27d02052`; its sweep (18,842, GATE clean, drops 5) and its 17 companion files stand on this
  code; gate + the instrument leg running.  s553d and s553x: their gates are running (tools only; they merge as they
  report, without a number).

## 23:16 -- s553d MERGED (no number: tools, baselines, docs); s553f launched; what the fresh draws say

- **s553d merged** as `e8887f9b` + records `2437f415` (pushed).  My rebase onto main was clean; on MAIN the guard
  `Pl/t/verdict-register-01.t` row 26 failed (advisory in a worktree, strict here): the two Template-Alloy rows are
  keyed `UNREDUCED #6372` and the task did not name the programs -- named them in #6372, guards PASS (632 rows of
  6 files).  Gate count is 382 / 13,187 (the new corpus's guard rows).  Worktrees of s553d and s553w archived
  (`wt-archive/s553d-agent-aec3e2c4bbb381f33`, `s553w-agent-a9691828556b42837`) and removed.
  s553d: 231,400 tokens, 110 tool calls (its last stretch), about 3 h 40 min wall from launch.
- **THE READING, written into `docs/where-we-are-s553.md` ("The answers" and (e))**: 70.1 % is "carry" by one
  distribution; the fair first-run figure of half A is 62.5 % (22 of its 73 failures were only #6140) and the
  intervals overlap; 47 % of the 38 failures are LISTED, 32 % new, no head (two unlisted causes break 2
  distributions) = a plateau with a thin tail; ceiling near 86 %.
- **THE FRESH DRAWS' OTHER USE: ordinary bugs nobody had.**  `tools/task-triage.pl` reads **14 ordinary silent
  wrongs** now: 7 in the train (#1718 #6485 #6592 #6708 #6842, #6920, #6921), #6903 (needs a design), and SIX from
  tonight's two samples: #6970, #6973 = #6991, #6992, #6993, #6994.  **s553f launched** on those plus #6982
  (`s553/s553f-prompt.md`, v2-21500, IDs 7030-7049; `local OP=` last, after s552i's #6706).
- **RULINGS OWED TO s553d, given here**: #6984 `bytes::substr` & co: IMPLEMENT (the listed entry's premise "occurs
  nowhere" is refuted by MARC::Record; the runtime has the byte-wise substr already) -- in the next batch with the
  ordinary LOUD ones of the two samples (#6972 `use lib` before `use parent`, #6974 `@UNIVERSAL::ISA`, and what
  s553x's census adds): **s553g, to write when s553x reports**.  #6980 the `:via` layer: LISTED (rare; one
  distribution) -- the entry goes into `docs/not-supported.md` with s553g.

## 00:04 (2026-12-23) -- the owner on the code generator: s553c RELEASED; #6760 measured twice; the design study s553p

- **s553c launched** (released by the owner: the hold was only the standing rule; `s553/s553c-prompt.md` with a
  merge-train addendum; v2-21300, IDs 6950-6969).
- **#6760, my two measurements (both in the task; files in `~/pcl-agent-scratch/s553/review/s6760/`)**:
  (1) declare-as-you-go scripts stay one function under the sketch's "a `my` ends a run" -- and A CORRECTION made
  the same hour: the 643 / 529 MB peaks I first reported are the TRANSPILER printing a nest 300 deep (#213), not
  SBCL; SBCL's share is 3.6 s / 266 MB against 1.0 s / 91 MB for the split twin on one shape and nothing on the
  other.  (2) THE MACRO FORM (the owner's question: can the chunks stay readable): `(p-chunk (VARS) STMT ...)` ->
  `(funcall (load-time-value (lambda (VARS) STMT ...) t) VARS)` compiles fm600 in 3.5 s / 117 MB (text load) and
  2.9 s / 111 MB (compile-file + load), right answer; a notinline `flet` 22 s / 566 MB; `progn` no output in 150 s.
- **s553p launched: A DESIGN STUDY on Fable** (the owner: comprehensive, well researched, may take time; run it on
  Fable if that is the better model for it -- design is this project's Fable work).  Brief `s553/s553p-prompt.md`;
  deliverable `docs/one-form-design-s553.md`; no code change; IDs 7050-7069.  The owner decides on its result;
  no fix batch for #6760 before that.
- **The owner asked for the new Opus on the agents**: they are on it (`claude-opus-5-6` in every MODEL.txt of
  this session).
- **s553f reviewed while its bars run** (six members committed 45 minutes after launch).  My probes, lines differing
  from perl, main -> tree: member 1 18 -> 0 (14 shapes), member 2 28 -> 2 (18), member 3 17 -> 0 (16), member 4
  22 -> 0 (22), member 5 8 -> 0 (26 consumers), member 6 13 -> 0 (10).  The one line left: a ternary of ELEMENTS as
  a sub ARGUMENT is not aliased through `$_[0]` (plain elements and a ternary of scalars are); the same on main.
  Ruled: fix it in member 2 if the place mechanism serves the argument lowering, else file it rare.
- Nine agents: s552h, s552i, s553a, s553b, s553e (the train), s553f, s553c (after it), s553x (census), s553p.

## 00:21 -- the queue starved a gate for 60 minutes: heavy.sh takes bounded legs IN ORDER now

- s553x's full gate waited 60 minutes for a slot and gave up (rc 75): nine batches on five slots, and a free slot
  went to whichever waiter polled first.  **heavy.sh (installed 00:20): each bounded waiter holds a ticket
  `HEAVY.wait.<epoch ns>.<pid>`; only the oldest live ticket may try for a slot; a dead waiter's ticket is removed;
  the wait limit is three hours (was one).**  Tested in a scratch `HEAVY_DIR` (five running, one waiter killed,
  four waiters started in their order; no ticket left).  The earlier script is `heavy.sh.five-slot-unordered-s553`.
  Waiters of the old script (queued before 00:20) have no ticket and still race until they drain.
  STILL OPEN for the next session: an exclusive leg passes bounded legs queued before it.
- s553x: told to drop its second gate (the train rule: the gate passed before the rebase onto s553d's tools merge;
  I run the tool tests and the strict guards at the merge) and to send its final report.
- s553b: everything green on `27d02052` except PWC-A 454 of 472 (six new timeouts at load 10-12); it re-runs the
  six alone, twice, base and tree, before TRAIN-READY.  The price of a full box: a sample run beside four legs
  times out.
- s553f: the ternary-as-argument line fixed (`697937fb`, guard `proto-alias-01.t` 14); it caught its own `\%`
  slot slowdown in the corpus-diff; three CPAN-R2 distributions' rows have left the causes table.

## 00:27 -- s553x MERGED (no number: tools, baselines, docs): CPAN-X 62 of 100; what is behind the XS wall

- **s553x merged** as `4ef113e6` + records `4a1469b4` (pushed).  Rebase clean; tool tests + the strict guards on
  main PASS (667 rows of 6 files; `everyday-smoke.t` + `dist-prereq.t` 102 rows).  Worktree archived
  (`wt-archive/s553x-agent-adb5f6e44e97cfc20`, 29 MB).  s553x: 192,633 tokens, 134 tool calls (last stretch),
  about 4 hours wall.
- **THE NUMBER**: CPAN-X 62 of 100 distributions, files 170 of 254 (64 / 172 with the two timeouts that pass alone);
  **own-code 28 of 59 (47.5 %)**, the rest 34 of 41.  Census: 33 first causes over 38 distributions -- 14 open keys
  (20 distributions), 12 new (14), 5 listed (4), 2 harness; none wider than 3 distributions; **the plain-Perl twin of
  an XS module is the first cause in 2 of 38**.  Written into `docs/where-we-are-s553.md` Q2 and CLAUDE.md
  (39,993 bytes: the next merge must trim before it adds).
- Duplicate pairs settled by cross notes, closed together: #6973 / #6991 (rows on #6973), #6974 / #6996, #6977 /
  #6997 (#6977 is ORDINARY now: Sub::Exporter uses `->$$name`).
- **s553g, TO WRITE, launch after s553e has merged (its road: bareword invocants)**: the ordinary LOUD causes of the
  two samples -- #6972 (`use lib` before `use parent`), #6974 / #6996 (`@UNIVERSAL::ISA`, Attribute::Handlers),
  #6984 (`bytes::substr` & co: implement), #6995 (`delete @ENV{...}`), #6977 / #6997 (`->$$name`), #6998
  (`->@* -1`), #6999 (`not` in a ternary arm), #7000 (`A::B->new` with a `sub B` in the file), #7001 (a handle
  qualified with two package parts); the `:via` layer LISTED (#6980).  Too many for one batch: two of five.
  Not launched now: eight agents on five slots, and every further `Pl/` batch deepens the train's rebases.

## 00:42 -- the session instruments: the owner's go; s553m and s553t LAUNCHED

- The owner asked for periodic reviews and analysis that happen by themselves (a quadratic cost caught; the reason
  behind hundreds of small bugs fixed, not the hundreds).  My answer = four instruments
  (`docs/method-review-s553.md` section 9); the owner's correction: they run INSIDE a session (no timer, no
  workflow, no cloud agent); then the go.
- **s553m LAUNCHED** (Opus; agent `a672524ee948c4e7b`; brief `s553/s553m-prompt.md`; IDs 7070-7089): a
  `mechanism` field on every task.  TWO STAGES: stage 1 writes no task -- the vocabulary
  (`docs/task-mechanisms.md`), a side classification, the cluster table and its READING -- and stops with
  `VOCABULARY-READY`; I ACCEPT OR CHANGE THE VOCABULARY, then stage 2 (the field, `task-triage.pl
  --mechanisms`, the guard, the rule text for COMMON.md and the task-store README, which I put in).
- **s553t LAUNCHED** (Opus; agent `acb8000bb4be7843a`; brief `s553/s553t-prompt.md`; IDs 7090-7149): the tables
  kept as generators on `tools/closed-set/` -- five new tables (places, hash-readers, decl-sites, list-items,
  proto-args), a batched run mode proved equal to the per-cell one, `tools/closed-set/run-all` with the line
  `CLOSED-SETS: N of M`, a history, EMPTY ROWS as one finding each.  When the train has merged I send it
  "main is now <sha>, re-take the baselines" (the train fixes cells under it).
- STILL TO WRITE (after those two report; small): **the review calendar** (one file of standing reviews with
  data triggers, a tool that prints what is due, a guard) and the session-start protocol's two new steps; then
  the derived scaling axes after s553p.
- Ten agents: s552h, s552i, s553a, s553b, s553e, s553f, s553c (the train), s553p (the study, Fable), s553m, s553t.
  The two new ones need almost no heavy slot (s553m one gate at its end).

## 02:32 -- MAIN-READY-156 (s553b) and -157 (s553a) merged; s553m and s553k merged (no number); the train's state

- **MAIN-READY-156 = s553b** (`37a241dd`; records `75ec6ab9`): merge gate 382 / 13,207 PASS, Rosetta 627, everyday
  116.  CI green.  #6781 #6783 #6784 #6788 #6789 #6921 closed; #6882 filed (an element buffer as an operand of
  `&&` / `||`); cost flag provisional.  s553b: 333,251 tokens (last stretch), about 6 hours wall.
- **MAIN-READY-157 = s553a** (`8e9f334b`; records `7f6cc555`): merge gate 382 / 13,215 PASS, Rosetta 627,
  everyday 116.  #6786 #6787 #6791 #6900 closed; #6901 (decision) #6902 (rare) #6903 (ordinary, needs a design)
  open.  Criterion 3: main passes the five points WITH a per-request route (ten minutes); the full hour with the
  route is owed in the round's window.  s553a: 240,824 tokens, 133 tool calls (last stretch).
- **s553m merged** (the mechanism field; `docs/task-mechanisms.md`, `docs/mechanism-clusters-s553.md`,
  `tools/task-triage.pl --mechanisms`, the guard in `verdict-register-01.t` from tasks created 2026-12-24).
  1,456 task files carry the field.  THE READING: place-lowering first (design task #7072), a glob object + a
  handle record as ONE design (#5802), then bareword-resolution (#7073); #7070 = `box-set` is silent on a
  non-box (118 calls; about a dozen sites take an unchecked place); #7071 the shim-exports guard; #7074 magic
  variables, #7075 tie dispatch.  **The place-lowering design goes to the OWNER before any batch** (code
  generator).  OWED BY ME: the 60 duplicate pairs (its report lists keepers; rows to re-key first; grep the
  baselines before each close) -- a task-sweep batch, the calendar says it is due; the 11 `unclear` tasks.
- **s553k merged** (the review calendar: `baselines/review-calendar.tsv`, `tools/review-calendar.pl`,
  `Pl/t/review-calendar-01.t`, `briefs-and-rules-for-claude-subagents/session-start.md`,
  `instruments-batch-template.md`).  Today: 12 due of 33.  The round rows have `grace s554`: THE ROUND MUST
  RUN THIS SESSION or the gate goes red at s554's start.  My rulings: the script kinds' fresh draw at SIX
  sessions (still due: #6881 first).  **`sample-cpand` reaches twice its threshold at MAIN-READY-159**: s552h
  or s553e brings a CPAN-D history row with its merge -- check the calendar BEFORE the merge gate of -159.
  At s553t's merge: `tools/review-calendar.pl --done closed-sets-quick --session s553`.
  `mechanism-cluster` shows three flagged clusters with no design task (static-import-facts,
  lexical-cell-identity, shipped-module-surface): to file or to rule.
- CLAUDE.md: 39,981 bytes after folding the four sample lines into one and shortening the limits sentence.
- **heavy.sh**: my front-ticket edit at 00:53 swallowed the ticket's creation (a comment before `; : > "$tk"`):
  the merge gate waited 22 minutes with no ticket; repaired 01:16, tested.  `HEAVY_FRONT=1` = the merge gate only.
- **THE TRAIN NOW**: s553e (TRAIN-READY; companion `--all --quick` at `--jobs 1` BOUNDED, then the whole
  CPAN-D run, then one rebase); s552i (bars running); s552h (a CPAN-D file dies of heap in the CONFINED run
  only; unconfined base peaks 618-659 MB, tree 545 MB, the constructor's Lisp identical: the confined
  comparison is running; about an hour of mro companion files left); s553f (bars queued on `cf3adcae`;
  rebases on my word); s553c (leg `m1` since 00:07); s553t (resumed after an early stop); s553p (the study).

## 04:52, 2026-12-23 -- -158, the tables, the study, a fifth batch

- **MAIN-READY-158 = s552i** (`b671757e`, v2-21200; records `cf304361`): merge gate 383 files / 13,238 rows PASS, Rosetta 627, everyday 116; CI green.  Its worktree is archived.
- **s553t MERGED** (no number; tools, baselines, docs): `tools/closed-set/run-all`, eight tables, `CLOSED-SETS: 8,472 of 9,567`; calendar rows `closed-sets-quick` / `closed-sets-whole` are live; tasks #7090-#7111 (two ORDINARY silent: #7090 #7091).  It caught a doc of s553f that claimed more than its tree did (#7111): s553f FIXED it on its tree (`ef5fc00c`) and re-runs its bars.
- **s553p MERGED** (the #6760 design study, `docs/one-form-design-s553.md`): `p-chain`; batch 0 = the one-copy comma (#6883; cures the CPAN-D constructors, #6642's rows); EIGHT decisions for the owner (its section 9), reported to the owner, NOT ANSWERED -- no code-generator batch starts before the owner's word.  My recommendation given: yes to decision 5 (the comma first).  #7050 (ordinary, loud) #7051 (rare) filed by it.
- **s553g LAUNCHED** (`a99a442ea451026ec`, brief `s553/s553g-prompt.md`, v2-21600, tasks 7170-7189): #7090, #7091, #6848 (NOT before s552h is on main: I message it the sha), #7050.  LAST in the train.
- **THE TRAIN at 04:52**: s552h (`38348814`, v2-21250, rebased over -158; leg A running, then the nine CPAN-D rows, then its full gate) -> -159; s553e (rebased; post-rebase leg running, then CPAN-D on the rebased tree + one full gate); s553f (`ef5fc00c`, un-rebased, bars re-running after the #7111 fix); s553c (`92b7b6d2`, legs running).  Main has moved by docs / tools only since -158 (`8d388332`): a member's rebase over it is trivial.
- **OWED BY ME, unchanged**: after the train ONE full sweep + ir-conform on the tip; THE ROUND (the calendar's grace ends at s554); the exclusive window (tip bench base `51f0cc23`, s553a's full-hour soak with the route); the task sweep (95 open tasks carry `duplicate_of`; 62 of them key baseline rows -- re-key AFTER the train, the unkeyed ones can close any time); a batch for the ordinary LOUD causes (#6972 #6974/#6996 #6984 #6995 #6977/#6997 #6998 #6999 #7000 #7001 #6860) when a slot frees.

## 08:15, 2026-12-23 -- -159 .. -162 merged (the stacked train), the round and a runtime batch launched

- **MERGED, each with its merge gate PASS, Rosetta 627, everyday 116, pushed, worktree archived, CI green through -161:** -159 s552h (`bd615fc5`, v2-21250; gate 13,244), -160 s553e (`1e5cc943`, v2-21400; 13,253), -161 s553f (`c0e437f5`, v2-21500; 13,263), -162 s553c (`8499c9ba1`, v2-21550; 13,280).  Main's tip: `a73a4de95`.  THE TRAIN WAS STACKED from -160 on: each member rebased onto the rebased tip of the one before it and ran its bars in parallel; a member's tip is not rewritten after it is announced.  `~/pcl-agent-scratch/s553/review/status-bump.pl N SHA GEN LABEL ROWS` does the Test Status / HISTORY / STATUS edit of a merge.
- **STILL OPEN FROM THOSE MERGES:** s553e's WHOLE CPAN-D run (on -160, in its worktree `agent-a8ef7572ee8d070b0`, agent `a8ef7572ee8d070b0`): it reports `CPAND-ROWS: <sha>` = ONE commit of cause-table edits + the history row; then close #6623 #6621 #6624 #6627 #6724 (rows keyed on them now) and archive its worktree.  #6485 is fixed in code (-159) and stays OPEN with four CPAN-X rows (the round re-keys them).
- **s553g** (`a99a442ea451026ec`, last train member, -163): rebased onto `8499c9ba1` with FIVE members (#7090 #7091 #7050 #6850 #6848(b)(c) + #860, + #486), v2-21600, tip `622334e4c` or later; final bars running (static, gate, the TIP SWEEP, companion one-files, everyday + samples).  At its merge: its cost flag (a first-call cell per element reached through a reference, +0.11 us once per element; reading calls SAME), `docs/supported-subset.md` section 4 line (the element-through-a-reference case is IN: MY ruling, FLAGGED TO THE OWNER, not answered), tasks to close #7090 #7091 #7050 #6850 #6848 #860 #486 after the row check; #7171 (the import flag itself, rare) and #6849 (TEN CPAN-D Mojolicious rows: a run-time-installed `()` prototype) stay open.
- **LAUNCHED:** **s553r THE ROUND** (`ad9edf8c9ea52fc1a`; start note `s553/s553r-start.md`; measures `a73a4de95` = -162, NOT -163; bounded members first -- board, closed sets -- then the exclusive ones); **s553i** (`a03795e95f24c33b9`; brief `s553/s553i-prompt.md`; v2-21800; tasks 7240-7259): #6974=#6996 `@UNIVERSAL::ISA`, #6984 `bytes::` functions, #6995 the writers of `%ENV`, #6860 a string plan count, #6884 the File::Glob shim rebuilt every run.
- **WRITTEN, TO LAUNCH AFTER -163:** **s553h** (brief `s553/s553h-prompt.md`; v2-21700; tasks 7260-7279; the compiler half: #6849, #7000, #6972, #6977=#6997, #6999, #7001) and **s553q** (brief `s553/s553q-prompt.md`; tasks 7230-7239; the tip bench base `51f0cc23` vs tip, control cores, the one-hour soak with the route, the measured cost-flag lines).  #6998 (`->@* -1`, a PPI lexing bug) is in NO batch: a fix is a commit on the PPI branch -- the owner's word first.
- **FOR THE OWNER, not answered:** the eight decisions of `docs/one-form-design-s553.md` section 9 (my recommendation: yes to 5, the one-copy comma #6883, now); D1-D8 of `docs/where-we-are-s553.md`; #860's move from OUT to IN; #6998 / PPI; s553c's SBCL report (`~/pcl-agent-scratch/s553/s553c/sbcl-report.md`, not sent).  The owner's reports are copied to `/home/bernt/mds/` (outside the repo, on the owner's request).
- **A TRAP I FELL INTO (in the memory notes now):** `./runpcl` never uses the module cache; I reported a cache problem that was my own cold runs, and corrected it to the owner.  What is real: a cold Mojolicious closure compiles for minutes, so confined one-file runs read TIMEOUT until the cache is warm; and #6884.
- **TASK SWEEP:** 15 row-free duplicates closed; 62 duplicates that key baseline rows are still to re-key (after the round's baseline edits, not beside them).
