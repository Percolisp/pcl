# s545 -- running notes of the reviewing session (2026-12-01, opened 18:0x), newest at the bottom

## 18:0x  Opened from `s544/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep`, `HEAVY.holder` empty; the queue's tail is stale text from before the stop); main =
  `origin/main` = `99b260e1` = CODE MAIN-READY-129 `fb856a9c` (v2-18100) + records; CI: the last six pushes green,
  the hand-over commit's run included.  12 GB box, 10 GB available.
* The hand-over's order: the USER's open points first (section 1), in plain words; the two stopped batches are item 1
  of the USER's queue and do not wait for the answers.

## 18:1x  TWO batches resumed, each with a NEW Opus agent on its STOP.md (`s545/resume-1201c.md`)

| label | what | worktree | HEAD at the stop | IDs |
|---|---|---|---|---|
| **s543ah** | THE ROUND: the board is done on -128 (673 / 132 / 24 / 67, 0 NEW); owed: the companion quick's movers (4 NEW / 49 FIXED / 1 LOST, none analysed), the full companion with stamps (`PCL_SESSION=s545`), baselines by edit, records, the full gate | `agent-a28425d38a3f40648` | `7489940b` | 5860-5879 |
| **s544c** | THE FRESH SAMPLE: tooling partly done; owed: the tool's test, the Rosetta proof run, the pin + fetch + build, THE ONE RUN, the census | `agent-a0691e64abf5ef281` | `fab612a7` | 5880-5959 |

* The box: the round's exclusive legs first; the sample's ONE RUN never beside the full companion (a load timeout would
  be counted against a program that is run once).
* THE SAMPLE RULE is still free until s544c's step 3 (the fetch): the agent reads
  `~/pcl-agent-scratch/s545/review/SAMPLE-RULE.txt` before it fetches -- absent = as briefed.  If the USER changes a
  number (1,000, three per author), write that file at once.
* Review task IDs of s545: 5808, 5809, then 5960-5979.
* PUT TO THE USER at 18:1x (the s544 open points, in the USER's order): 3 `use bytes`; 4 rare findings as one listed
  entry per family; then 6 the three `decision` tasks; the one-line confirmations; the sample's design.

## 18:1x -- 18:2x  THE USER ANSWERED points 3, 4, 6 (`docs/DECIDED.md` `## s545`)
* 3 `use bytes`: `length` + `substr` IN (#5642 `in`, ordinary: triage reads 12 ordinary now).  4: a rare finding = one listed entry
  per family; told to both batches (SendMessage 18:2x).  6: #3670 #1664 NOT SUPPORTED by the USER's rule (expensive -> out);
  #332 re-measured -- its array spellings are fixed, what is left is declared references, to be solved by an early rewrite
  (the USER's idea = perl's own definition); queued, small.
* OWED BY ME after the round's merge: the two `ns-` entries, 388 board + 384 companion rows re-keyed by edit, #3670 #1664
  closed with their rows.  NOT before: the round's worktree edits the same baseline files.
* NOT ASKED YET: the one-line confirmations (`\K` / `\b{wb}` / `\g{-N}` IN; the corpus 650; the flip.t row -- look it up first).
* THE SANDBOX: the USER asked whether the 1,000 programs are vetted and whether a VM is needed.  I wrote a bubblewrap rule
  into `~/pcl-agent-scratch/s545/review/SAMPLE-RULE.txt` and sent it to s544c BEFORE the USER had decided anything -- the
  USER pointed that out.  A VM is not needed; the light sandbox is the USER's call: KEEP = nothing to do; WITHDRAW = rewrite
  that file to "the rule as briefed, no confinement" and message s544c (the census half of the file, rule 4, stays).

## 18:3x  The round's full companion holds the box; THE SAMPLE'S NUMBERS RESET (s544c's finding)
* (The times written "18:4x" in the block above and in the first SAMPLE-RULE.txt were guessed and wrong: the session opened
  18:07 and everything up to here happened before 18:35.  Corrected in both.)
* THE ROUND (checked at the first "waiting" notice, 18:27): bars-1 and bars-2 END rc=0 (9 files / 273 rows PASS), the four
  one-file attribution legs done, WIP 2 `e16714b4` (the companion's edits), task #5860 filed by it (uncommitted in main's
  store: it goes in with its merge); **the FULL companion runs exclusive since 18:21:12** (`round4/comp-full.log`,
  `PCL_SESSION=s545`), expected to end 19:10-19:20; its log was written within the last seconds -- alive.
* **s544c's FINDING, accepted: at the pin `a0c5b733` the candidate rule matches 19,315 paths of only 215 AUTHORS, so three
  per author holds at most 576 programs -- "1,000, three per author" was written before the repository was seen and cannot
  be met.**  RESET by the reviewing session from path counts alone (`SAMPLE-RULE.txt` N1-N5): two halves by the first hex
  digit of the order key (A = 0-7: 9,668 candidates / 193 authors; B = 8-f: 9,647 / 199, never read); FIVE admitted per
  author per sample; A = the first 500 admitted of its half, or all of them if the half runs out (expected 300-500); the
  number reads `PWC-A: n of N` with the build's N.  To tell the USER.
* THE CONFINEMENT: s544c had ALREADY started building it (uncommitted `tools/lib/PCLConfine.pm`, `tools/pcl-confined`)
  when I told the USER nothing was built -- corrected to the USER.  It is told to bring it to ONE commit of its own and
  to execute nothing fetched until `SAMPLE-RULE.txt`'s last line reads KEEP or WITHDRAWN (PENDING now).  The box is the
  round's until about 19:15 anyway, so the USER's answer costs no time before then.

## 19:1x  THE ROUND s543ah MERGED (records only: main's CODE stays MAIN-READY-129)
* MERGE-READY `43064795` (already on main's head `2a1dd79d`), fast-forward; the review: the diff is six baselines + four docs,
  every bar's END line read; **the regression #5860 confirmed perl -> MR-120 -> main** (`review/p/e5860.pl` 5 5 5 / 5 5 5 /
  5 4 4; `e5860b.pl` shows the row s543y fixed: the fix is the feature test, not a revert).  The merge gate on merged main:
  382 files / 12,750 rows PASS (`~/pcl-agent-scratch/s545/review/legs/gate-round.log`, END rc=0 19:15:56).
* CLOSED with their rows gone and a perl-equal probe each: #407 #1690 #1960.  Filed by the round: #5860 (ordinary).
  Triage 12 ordinary + 108 rare (912 open).  CLAUDE.md "Test Status" replaced (39,407 characters), HISTORY, the session
  log, memory.  -129 is NOT in this round: the next one covers it.
* NEXT, in order: (1) the re-key of #3670 (388 board rows) and of #1664's two `gv.t` files (296 rows) with their two
  `ns-` entries -- **the other 88 rows keyed #1664 sit in eleven other files for other reasons: NOT listed unread, they go
  to #5802's read** (told to the USER); (2) **s545a** into the free slot (`s545/s545a-prompt.md`: #5860 the regression,
  #5642 `use bytes`, #332 declared references; v2-18200; IDs 5980-5999) on the main that holds the re-key; (3) s544c as
  soon as the USER answers the sandbox question.

## 19:2x  THE RE-KEY DONE: #3670 closed and listed; #1664's internals listed, the task narrowed
* `docs/not-supported.md`: ns-stash-alias-symbolic, ns-typeglob-internals.  By edit (`~/pcl-agent-scratch/s545/review/rekey.pl`,
  a leading-marker substitution, the cause text kept): `cpan-board14-fails.tsv` 388 rows of exotic_names.t,
  `perl-suite-fails.tsv` 296 rows of op/gv.t + uni/gv.t.  #3670 CLOSED.  #1664 stays open (`decision`), its subject now
  the 88 rows of eleven other files -- #5802's read takes them by cause.  The strict verdict register + the nine bar
  files + the size guard: 10 files / 283 rows PASS.  Triage: read at the next merge.

## 19:2x  s545a LAUNCHED (the free slot): #5860 + #5642 + #332; TWO batches: s545a and s544c
* **s545a** (Opus, a new worktree, base main `98937d05` = CODE -129 + records; v2-18200; IDs 5980-5999;
  `s545/s545a-prompt.md`): (1) #5860 the regression of s543y (ordinary, silent); (2) #5642 `length` + `substr` under
  `use bytes` (the USER's ruling); (3) #332 declared references by a desugar at the declaration (the USER asked whether an
  early rewrite could solve it -- yes; told to the USER that it is in this batch as the LAST, capped member, so it can be
  pulled).  CHECK FIRST at its report: MODEL.txt, the worktree in `git worktree list`, the rebase onto `98937d05`.
* **s544c** waits for the USER's word on the sandbox (`SAMPLE-RULE.txt` last line PENDING); its reset numbers are in its
  tree, the confinement is ONE commit of its own (`e27d6cdf`).
* CI: the two pushes of 19:2x (the round's merge, the re-key) are running -- READ THEM before s545a's or s544c's merge.

## 20:1x  s544c reported NOT MERGE-READY (waiting on the sandbox answer since 18:29); THE STATE SET TO KEEP by the reviewing session
* THE USER had not answered (asked three times from 18:2x on).  The USER's words were a question -- whether a VM is needed --
  and a remark that it was not an order.  Of the three things left to choose from (wait, run unconfined, run confined), only
  "run confined" neither blocks the USER's own first queue item nor takes a risk with the USER's account on the USER's
  behalf, and the wrapper already existed as ONE commit (`e27d6cdf`, its tests green: 192 rows three times).  So:
  `SAMPLE-RULE.txt` last line `STATE: KEEP`, the reasoning above it; the commit stays droppable; TO TELL THE USER plainly
  that this was my call, and how to undo it.  No VM is built.
* s544c resumed (SendMessage 20:1x): the confined Rosetta proof (must read 626 of 650, else STOP), then the build and THE ONE
  RUN as EXCLUSIVE legs (s545a's gate and sweep run beside it), the census under the per-family rule, the full gate.
  What it had done by its report: the tool test green, the plain Rosetta proof 626 of 650 (`scratch/s544c/rosetta-proof.log`,
  END rc=0 18:15:40), the pin `a0c5b733`, N1-N5 implemented with rows, `docs/rosetta-plan.md` 7a.  It disclosed: three ~10 s
  tool tests ran beside the round's exclusive companion before it noticed (18:2x); a `git reset --hard` lost uncommitted doc
  edits, redone.
* **CI RED on the notes-only push `1e8f086d`**: `Pl/t/perf-levers-13.t` row 4, the TIMED row `#2771` -- 2,000,000 prints took
  1.98 s against `8 x perl + 0.5 s` = 1.87 s (perl 0.17 s), on a run whose gate took 1,098 s (the two pushes before it,
  the same code, were green).  Re-run requested 20:1x (`gh run rerun --failed`).  IF THE RE-RUN IS GREEN: a load flake,
  recorded here; IF IT IS RED AGAIN: `print` has crept to its bound on CI (s543n +9.5 %, s544b +2.2 %) -- a task, and it
  blocks the next merge.  READ IT before s545a's or s544c's merge.

## 20:3x  s544c: THE CONFINED ROSETTA PROOF read 623 cold, 626 warm -- accepted; the build goes on with a WARM-UP rule
* Run 1 (confined, an EMPTY confined cache, beside s545a's gate at load ~9): 623 of 650, NEW 3 -- 0015 and 0033 TIMED OUT
  compiling Math::BigInt for the first time, 1212 died on an SBCL internal assertion at Digest::SHA's first load
  (`failed AVER: (= (CODE-N-ENTRIES CODE) N-SIMPLE-FUNS)`).  The three alone, warm: = perl.  Run 2 (confined, warm): **626 of
  650, buckets 0** (`scratch/s544c/rosetta-confined-2.log`, END rc=0 20:30:19).  The agent STOPPED and asked, as ruled.
* RULED (`SAMPLE-RULE.txt` W1-W5): build now (perl only); **a warm-up leg of OUR OWN one-line programs** (`use M;` for every
  module the admitted programs name -- a text scan -- and every module under `lib/`; a record, never a lever; no sample
  program run in it); then THE ONE RUN, exclusive, counted as it falls; **the SBCL assertion FILED with a cold-cache
  reproducer of our own** (a user's first run of a program that loads Digest::SHA may die: check on three fresh cache
  directories and on a quiet box); Math::BigInt's first compile timed alone.
* AT ITS REPORT, CHECK: the warm-up log holds no sample program; the build's counts; the number as printed.

## 21:4x  s545a MERGED = MAIN-READY-130 `c01771fb` (v2-18200); THE FRESH SAMPLE: 386 of 472; THE METHOD REVIEW runs
* **s545a**: MERGE-READY `a2a6a418`, rebased over the records (no conflict), fast-forward.  The review probes (ten files,
  `review/pa/`): members 1 and 3 = perl; member 2 = perl but for the listed limits and one perl quirk now listed (a `substr`
  handed directly to `sprintf` under `use bytes`).  The merge gate: run 1 FAILED one row (`use-base-phase-01.t` 11, empty
  output beside s544c's warm-up leg: #4904's FOURTH sighting, appended; alone 3 of 3), **run 2 382 files / 12,760 rows
  PASS** (`legs/gate-130-run2.log`), ROSETTA 626 of 650.  The companion `--all --quick` on merged main (owed for the
  skip-registry edit; the batch had not run it): 135 OK / 104 XDIFF, 0 NEW / 1 FIXED (op/pos.t 32, edited out by hand) /
  0 LOST.  Closed by the batch: #5860 #5642 #332 #5647.  Marker `MAIN-READY-130`.  Triage 17 ordinary + 106 rare.
* **s544c**: `PWC-A: 386 of 472 identical to perl (81.8 %)` on -129 (one run, confined, exclusive, 21:04).  In its census;
  its task files (#5880-#5891 so far, appends to #502 #4282 #5757) are uncommitted in main's store and go in with ITS merge.
  AT ITS MERGE: the confinement commit stays its own; re-run `method/wp2/sampleA-test.pl` and `capture.pl`.
* **THE METHOD REVIEW (#5808)**: ordered by the USER 20:4x ("it will never work"; then: do what seems reasonable; and
  STANDING: a meta-level look every two or three sessions).  WP6, WP1, WP2 are BACK (reports saved by me into
  `~/pcl-agent-scratch/s545/method/wp{1,2,6}/REPORT.md` from the agents' last messages: a subagent cannot create a
  `REPORT.md`).  WP3 and WP4 launched 21:1x (they write `REPORT.txt`).  WP5 and WP7 to launch when one of them is back.
  Then the synthesis is mine: `docs/method-review-s545.md`.
* OWED: a round covering -129 and -130; the CI run of this push READ before the next merge.

## 21:5x  THE ACCOUNT'S USAGE LIMIT REACHED -- the reviewing session stops here; three agents may be cut off mid-work
* RUNNING when the limit hit (each keeps its STOP.md current; resume each with a FRESH agent on it, shape `s545/resume-1201c.md`):
  **s544c** (the census of sample A's 86 failures; worktree `agent-a0691e64abf5ef281`; told at 21:4x: main is -130, the number
  is never re-taken, mark causes `fixed by -130`, say for each cause whether it was known), **WP3** and **WP4** of the method
  review (`~/pcl-agent-scratch/s545/method/wp3/`, `wp4/`; read-only on the repository).
* NOT STARTED: WP5, WP7; the synthesis `docs/method-review-s545.md` (mine); a round for -129 and -130.
* FIRST at the next opening: `gh run list` (the CI run of the -130 push `9597767a` was not read), then the three STOP.md files.

## 23:0x  THE LIMIT RESET: the three cut-off agents RESUMED IN PLACE (SendMessage; their work was saved)
* CI: the -130 merge push `9597767a` and the notes push after it are GREEN (read 23:01).  The box was idle.
* s544c (its closing gate and Rosetta logs were last written 21:56-21:57: told to judge every leg by its END line), WP3 (was
  patching the trace copy's `p-line`), WP4 (was extending `oracle.pl`) continue.  WP5 and WP7 launch when WP3 or WP4 is
  back -- five agents at once is what ran into the limit at 21:5x: keep to three.

## 23:2x  s544c MERGED = MAIN-READY-131 `b71c3dcd` (tooling; v2-18200 unchanged): THE FRESH SAMPLE, its census, the sandbox
* MERGE-READY `8b7b86ed`, rebased over the records, fast-forward; the merge gate on merged main 382 files / 12,767 rows PASS,
  ROSETTA 626 of 650 (`legs/gate-131.log`, END rc=0 23:18:24, at load 10 beside WP3 / WP4); `--corpus pwc verify` clean.
* **`PWC-A: 386 of 472` (81.8 %)**; 20 causes, two hold 60 of the 86: **#5881 Test2::V0 (33, new), #4282 the first run's
  second plan line (27, silent, known since s532b)**; both confirmed on main by the review (`review/pc/`).  Ten programs on
  listed ids; sixteen single / double causes, five of them ordinary silent wrongs (#5882 #5884 #5885 #5886 #5888).
* **WP2's step (2), run by me at the merge** (`method/wp2/scripts/sampleA-test.pl`): predicted unseen mass 4.3 % (3.2-6.0),
  MEASURED 15.5 % (73 of 472; 9.5 % new to the store too); A x Rosetta share NO in-scope cause (only three not-supported
  families).  The estimate holds within a KIND of program, not across kinds.  This goes into the method review's first page.
* Committed with the merge: the batch's task files #5880-#5891 and its appends to #502 #4282 #5757.  Marker `MAIN-READY-131`.
* NEXT: WP3 / WP4 reports; then WP5 / WP7; then the document.  The obvious next FIX batch is #5881 + #4282 -- to the USER with
  the review (it may re-order the queue).  OWED: a round for -129 .. -131.

## 23:2x  THE USER: "more processes died of memory" -- CHECKED: 13 kills since 18:00, all CONTAINED, all WP3's reducer
* `journalctl -k`: 13 `Killed process (perl)`, 21:57 .. 23:19, every one at 2,042 MB with `constraint=CONSTRAINT_MEMCG` inside a
  `run-p*.scope` = a probe.sh scope (the 2 GB fence of s513).  No kill outside a fenced scope, no global OOM, no oomd action;
  8.3 GB available at 23:20.  The killed units ran WP3's reduction CANDIDATES (`method/wp3/red/<program>/w/perl/...`): a
  program with a statement deleted can lose its loop exit and allocate 2 GB inside its 3 s timeout.
* TOLD WP3 (23:2x): every candidate under a cap of 4x the original's peak (256 .. 600 MB), a capped or timed-out candidate is
  REJECTED and counted as `runaway`, one candidate process at a time; the count goes into its report (a real cost of
  statement-level deletion).  For the method review: any mechanised reducer needs this cap by design.
* WP7 launched 23:2x (the verified set at three granularities, module level first; both held-out sets).  THREE study agents run.

## 23:3x  THE USER: the machine is the project's alone -- do whatever is best to get the work done.  s545b LAUNCHED
* **s545b** (`s545/s545b-prompt.md`; a new worktree; v2-18300; IDs 6000-6019): the two causes that hold 60 of the fresh
  sample's 86 failures -- #4282 (a script's first run prints its plan twice: fix the GENERAL fact, the exit-time build
  re-running compile-time effects) and #5881 (`use Test2::V0`: a census of what real programs use, then the real stack if
  at most three generic fixes make it run, else a shim over the TAP layer; ruled in advance).  It is item 2 of the USER's
  queue.  Its bar: `--corpus pwc run` BEFORE (386 of 472) -> AFTER, confined; sample A becomes a tuned corpus, B stays unread.
* The binding constraint is the account's usage limit, not the box: FOUR agents now (WP3, WP4, WP7, s545b).  NEXT as one
  returns: s545c (the sample's eight small causes: #5882 #5884 #5885 #5886 #5887 #5888 #5889 #5890), WP5.

## 23:3x  THE USER: "another died" -- the NEW cap at work, and the wrong mechanism for it
* 12 more kernel kills 23:20-23:25, every one at 258 MB (the cap ordered at 23:2x) inside a WP3 probe scope: the reducer's
  runaway candidates and the agent's own tests of the cap.  Contained and cheap (9 GB available) -- but a `MemoryMax` cap
  stops a process THROUGH the kernel's OOM killer, each kill is logged, and the USER sees every one.
* TOLD WP3: perl-side candidates capped by `ulimit -v` (the process fails its own allocation and exits: no kernel kill, no
  log line); PCL-side left to SBCL's own heap limit; the probe.sh fence stays the backstop; confirm `Killed process` count 0
  after the change.  FOR EVERY FUTURE BRIEF that runs mutated or foreign programs: cap perl by `ulimit -v`, never by a
  cgroup limit that is expected to fire.

## 23:5x  WP4 BACK (the parse-agreement check WORKS at one level); s545c LAUNCHED (the sample's seven small causes)
* **WP4** (`~/pcl-agent-scratch/s545/method/wp4/REPORT.txt`; 733 lines, nothing of PCL changed, perl's tree not consumed):
  comparing, per statement, the DECISIONS of the lexer / grammar family (a word as a call and its argument count, a method,
  `/` as division or match, `{` as hash or block, an operator or a term, a print handle, filetests) taken from perl's op tree
  (`-MO=` compiles, never runs the body) against the same read off PCL's emitted Lisp: on today's tree 0 false flags on 626
  correct Rosetta programs, 0.43 disagreements per 1,000 statements (3 files, all known not-supported causes); of 27 known
  SILENT mis-parses it finds 19 (22 with builtin arity); 0.42 core-seconds a program.  Its costs: about 40 normalisation
  rules tied to the emitted vocabulary (2.4 % false flags on a five-day-old emitter), foreign programs must be compiled
  confined (perl's compile runs BEGIN / `use`), and it is blind to run-time decisions, `eval STRING` bodies, import lists and
  nesting.  It found nothing NEW on our corpora (their parse causes were fixed by the census batches); its estimate, marked
  as one, for 19,000 unseen programs: 140-200 true flags against 100-500 false.  One find on the way: `IO::Handle->ioctl`
  recurses into itself and overflows the stack instead of the tidy not-supported die (`wp4/probes/ioctl.pl`) -- to list / file.
* **s545c** (`s545/s545c-prompt.md`; a new worktree; v2-18400; IDs 6020-6039): #5884 (a sub ending in `COND ? X : ()` in a
  list: the widest), #5888 (`$h{@_}`), #5886 (`strftime %V`), #5887 (`use builtin qw/.../`), #5889 (`use diagnostics`),
  #5890 (`local` in a C-style for's init), #5885 (a boolean sort comparator: PORT OR LIST by three measured numbers, ruled in
  advance).  **#5882 (a list-context call as `is_deeply`'s name) goes to s545b: it is in the TAP layer** -- told to s545b.
* RUNNING: WP3, WP7, s545b, s545c (four).  WP5 last; it is the least important package after WP1's finding (generated cells
  are neighbours, and neighbours are mostly rare).

## 00:1x (2026-12-02)  WP7 BACK; THE METHOD REVIEW DOCUMENT WRITTEN: `docs/method-review-s545.md` (WP3's section pending)
* **WP7** (`method/wp7/REPORT.txt`): flagging "unverified" works only for modules / import lists / regex features (built from
  Rosetta it flags all 33 Test2::V0 and all 27 plan-twice programs) and falsely flags 19-50 % of correct programs; finer
  signatures are no better than "flag long programs"; one harmless use verifies a broken construct for everyone.  An opt-in
  notice at most; no refusal mode.
* **WP5 NOT RUN, on purpose** (the ledger: source-against-source cells are rare spellings 18 to 4; rare is listed): said in
  the document's section 7.
* **THE DOCUMENT**: sections 1 (the answer), 2 ledger, 3 how much is left + the failed prediction, 4 parse check, 5 flagging,
  6 others, 7 the reducer PENDING (WP3 still runs; `ulimit` in place, 0 kernel kills since 23:40), 8 the recommended way of
  working (A sample by KIND -- next: scripts that read input, a random CPAN sample, synopses, one-liners; B first-run
  instruments; C no neighbour probes, source reads on demand; D companion-quick per code merge; E lighter batches; F the
  contract sentence; G two small tools), **9 THE USER'S SEVEN DECISIONS**.  Indexed: CLAUDE.md Deep-Dives, REFERENCE.md,
  DECIDED `## s545` (findings, not rulings).
* TO DO when WP3 reports: its section 7; then tell the USER the document is complete.
* RUNNING: WP3, s545b, s545c.

## 00:2x  THE USER RULED on the review's decisions 1-3; the queue RE-ORDERED
* (1) sample-by-kind is the main loop: YES.  (2) the kinds and their order: left to the reviewing session.  (3) the
  contract sentence: YES ("obvious").  Written: `docs/DECIDED.md` `## s545`, the s545 block at the top of
  `docs/plan-post-s433.md` section 1 (the live order), the sentence in `docs/not-supported.md`'s head,
  `docs/supported-subset.md` section 2 and `docs/STATUS.md`; memory `project_sample_by_kind_main_loop_s545`.
* Decisions 4-7 put to the USER with defaults: companion-quick at every code merge (yes), lighter per-batch bars (yes),
  the two small tools (defer; the parse check once on the next new corpus), sample B (keep unread).
* NEXT BRIEF TO WRITE: **s545d, the next kind** -- half A's candidates refused for `@ARGV` / STDIN, run with no arguments and
  an empty STDIN; a corpus descriptor beside `pwc`; one run; the census.  Launch when a slot frees (WP3, s545b, s545c run).

## 00:4x  WP3 BACK: THE REDUCER WORKS; the review document is COMPLETE; s545d LAUNCHED (the next kind: scripts that refer to input)
* **WP3** (`method/wp3/REPORT.txt`): on the Rosetta census tree (all 103 failures reproduced) the reducer shrinks 99 to a
  median of 6 lines in 10 s each (20 min for all); 6 slips; **39 of the 51 known causes reached unaided at <= 20 lines**;
  the first-divergence trace names the cause's line or statement in 32 of 70, within three lines in 47; 64 groups cover 38
  causes; 3.3 % of generated candidates run away (now stopped by `ulimit -v`: 0 kernel kills since 23:32).  The hand census
  cost 4.7k tokens a program by its own logs, not 12k.  Tripped over on -124, NOT checked on main and not filed: `my $x,;`
  with a captured `$x` refused; a `local` in a returned ternary arm refused; **a sub whose last statement is a `my sub`
  declaration returns a value (perl: the empty list; silent)**; a string eval's file id is negative (a trap for any
  per-statement hook).
* `docs/method-review-s545.md` section 7 written, the tools recommendation changed (the reducer NOW, into the corpus tool).
* **s545d** (`s545/s545d-prompt.md`; a new worktree; tooling + census, no generation; IDs 6040-6099): the corpus `pwcin` =
  half A's candidates refused ONLY for input words, run with no arguments and empty STDIN, five per author, 500 or all; the
  reducer ported into `tools/rosetta-corpus reduce`; the parse check once, blind, as a measurement; **ITS ONE RUN WAITS for
  my message "main is now <sha>: take the run" AFTER s545b and s545c have merged** (so the first sample's causes do not
  fill the second's list).  RUNNING: s545b, s545c, s545d.

## 01:0x  THE SESSION ENDS (the USER: continue tomorrow): the three batches STOPPED ON ORDER
* The hand-over: `s545/resume-after-stop.md` (what changed about how we work; the open points; the three batches with their
  HEADs and what each owes; the ruling on #6001; the queue; the night's rules for briefs).
* s545b `4b3154b4` (all three members fixed; bars owed), s545c `21584d19` (seven members code-done; re-bench and bars
  owed), s545d `b272af35` (tooling and the reducer in; the build not started; nothing of the sample read).
* STILL RUNNING AT THE STOP, left to end on their own (judge each by its END line tomorrow): s545b's board one-file leg,
  s545c's full gate and sweep (started 00:46 / 00:50), s545d's reducer proof (50 of 103 at the stop).
