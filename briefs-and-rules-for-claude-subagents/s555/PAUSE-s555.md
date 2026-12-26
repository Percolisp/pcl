# s555 -- running notes (newest section last)

Started 2026-12-24 21:28 (the box freshly rebooted) from `session-start.md` and `s554/resume-after-stop.md`.  Main at
the start: records tip `f922cae28`, code MAIN-READY-166 `91ea2e504`, generation v2-21900.

## START (2026-12-24 evening)

- **The owner at the start:** as last session -- the machine is ours, as many subtasks as fit.
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 23 due, 0 soon of 34 -- session s555, MAIN-READY-166`
  at the first run.  DUE: round-board, round-companion-quick, round-companion-full, sample-pwc, sample-pwcin,
  sample-cpanr, sample-cpanrb, sample-cpanx, closed-sets-whole (all the round s553r's), closed-sets-quick,
  mechanism-read, scaling-map, sample-cpand (all four served by s554i, merged first thing), worktree-cleanup,
  fresh-draw-cpand (3 of 2 sessions), fresh-draw-cpanr, fresh-draw-cpanx (2 of 2), soak (5,574 of 4,000 lines),
  task-sweep (12 of 10), sample-pwcfed (4 of 4 merges), merge-rosetta, ppi-upstream, ci-read.  No BROKEN row.
- **`Pl/t/review-calendar-01.t` was RED the moment this file existed** (the graces of s554 ended with s554: twelve rows
  at twice their threshold).  Decided row by row: the round's nine rows get a grace for s555 with the reason (four are
  MEASURED on -162 and wait on its branch; the five samples run this session); `sample-cpand`'s grace is removed (its
  merged history row dates it); `closed-sets-quick` / `mechanism-read` / `scaling-map` by s554i's `--done` lines
  (`--session s554 --commit 03a166c05`); `worktree-cleanup` done for s554 (below).  The guard is green; 19 due.
- **CI:** green on the tip `f922cae28` (and on `523e6b71c`; the three red runs before them are the -166 calendar
  miss of s554).  `--done ci-read --session s555` run.
- **PPI pull request #459:** no new comment since 2026-12-12.  Upstream merged two more of the maintainer's own ports
  on 2026-12-24: #489 (a regex after a block's `}`) and #486 (`${$}`); #480 and #483 stay open.  My reading is
  unchanged: no rebase batch until his ports are in.  `--done ppi-upstream --session s555` run.
- **s554i MERGED** (records only: cherry-picked as `377daa97f`; the session log's conflict kept both sections).
  CPAN-D 56 of 94, files 259 of 372 on -163: "Test Status" gets files 259 at the next status bump.
- **Worktree cleanup of s554:** `agent-a2e094e8f372e5f03` (s523c #3650: merged long ago through s531a) and
  `agent-acd6b3d9378d84f68` (s547w, the README proposal #5807) archived and removed; BOTH BRANCHES KEPT (the README
  proposal `080517796` lives on `worktree-agent-acd6b3d9378d84f68` for the owner); `~/pcl-agent-scratch/s536/rec`
  removed; the stale `/tmp` entry pruned.  **KEPT WITH A REASON: `agent-adfe63b1d822a99ae` (s554i, merged)** -- a
  top-level `cd` of mine into it pinned this session's shell there (the rule I broke is in the memory state line);
  it is archived and removed at the start of s556.  From then on every command of mine is `git -C /home/bernt/pcl`
  or an absolute path.
- **STEP 6: THIS IS A REVIEW SESSION** (pieces due: the round; fresh-draw-cpand; fresh-draw-cpanr; fresh-draw-cpanx;
  task-sweep = five).  No NEW fix batch.  s554f (#6903) is a waiting batch of step 4 and goes on.

## RULED at the start

- **The round's samples run on MAIN-READY-166, not on -162.**  Its branch is rebased on main: the cause tables are
  -166's, a -162 run would report every file -163 .. -166 fixed as NEW; and the numbers are for "Test Status".
  Board, closed sets and both companion runs stay -162 measurements (said with each number).  Six samples: pwcfed
  joins (due).
- **The three CPAN sample runs are BOUNDED legs** (two at once allowed), the three PWC runs stay exclusive: a runner
  that takes one file at a time does not need sixteen idle cores, and seven agents share the box.  The price: a
  TIMEOUT or NEW file is run again alone before it is described; the recorded number is the run's.
- **s554f's four cost legs go first** (all four re-run after the reboot: one table from one boot); its verdict is its
  own by the written bounds.
- **The three fresh draws** (DECIDED s553: one per worked kind per two sessions), each reading fixed in its brief and
  committed (`2a83b1f64`) before anything was fetched:
  - **s555c, CPAN-R3** = kind 3 on **B2a (digits c, d)**; **B2b (e, f) stays reserved** (a walk needs 1,500
    candidates of about 5,300 names).  74 % or more = above the first fresh draw; 62 % or less = below; between =
    "about 70 %, twice measured".
  - **s555d, CPAN-D2** = kind 4 from the B1 walk's `non-core-dep` positions (and that walk continued to 4,000);
    55 % or more = the fixes carry; 45 % or less = each draw pays again.
  - **s555x, CPAN-X2** = the next positions of kind 5's list; the wall a second time; 67 % / 52 %.
  All three runs are bounded legs with the re-run-alone rule.  Three descriptors land in the same two tool files:
  the later merges resolve keeping every one.
- **s555i** (instruments; IDs 7380-7399): calendar, clusters, everyday, closed sets `--quick`, Rosetta and everyday
  RECORDED on -166, s554i's two owed measurements (#7282 #7283).  No scaling map (not due).

## LAUNCHED (six Opus agents; launch messages = `s555/resume-launches.md` and the four briefs)

| batch | worktree | IDs | state |
|---|---|---|---|
| s553r the round | removed (R = `~/pcl-agent-scratch/s553/round9` kept) | 7190-7229 | MERGED 03:38 (`f3fc00604`) |
| s554f #6903 | removed | 7355-7369 | MERGED as MAIN-READY-167 `aa698badb` (v2-22000), pushed 03:23 |
| s555i instruments | removed | 7380-7399 | MERGED `888f5b36f` (records; nothing moved) |
| s555c CPAN-R3 | removed | 7400-7419 | MERGED `9a9b694f0` (94 of 128) |
| s555d CPAN-D2 | removed | 7420-7439 | MERGED `9ada301e1` (55 of 93) |
| s555x CPAN-X2 | removed | 7440-7459 | MERGED `b4a957582` (76 of 100; the wall 22 %) |
| s555f runtime + shim fixes (#7400 #7404 #7407 #7446 #7440) | removed | 7520-7539 | MERGED as MAIN-READY-172 `aecd10e12` (no generation), pushed 06:08 |
| s555g compiler fixes (#7401 #7403 #7444 #7412) | removed | 7540-7559 | MERGED as MAIN-READY-168 `4c8707452` (v2-22200), pushed 05:22 |
| s555h test layer (#7441 #7445) | removed | 7560-7569 | MERGED as MAIN-READY-169; its follow-up merged 06:04 (six cpandb rows out, one re-keyed #7564) |
| s555n audit of `docs/not-supported.md` | removed | 7570-7599 | MERGED `559d6706d` (139 TRUE, 11 GONE, 7 NARROWER, 13 WIDER) |
| s555j the regression #7191; #6979 #271 #6710 | removed | 7600-7619 | MERGED as MAIN-READY-171 `e1dbd5f35` (v2-22400), pushed 05:44 |
| s555k the kind-4 silent wrongs (#7420 #7421 #7422 #7423) | removed | 7620-7639 | MERGED as MAIN-READY-173 `98c53e8ae` (v2-22500), pushed 06:34 |
| s555l shipped modules (#7424 #7427) | removed | 7640-7649 | MERGED as MAIN-READY-170 (no generation) |
| s555m compiler (#7570 silent; #7425 #7426 #7428 #7431) | removed | 7650-7669 | MERGED as MAIN-READY-175 `929b0a31d` (v2-22900), pushed 09:29 |
| s555p three cluster DESIGN tasks (study) | removed | 7670-7679 | MERGED 03:36 (`b480b467a`) |
| s555t the task sweep (own reproducers; probes only) | removed (reproducers: `~/pcl-agent-scratch/wt-archive/s555t-agent-ab5aa17e019c69ad5/`) | 7680-7699 (unused) | MERGED 04:46 |
| s555r compiler, round two (#7641 silent; #7540 #7564) | removed | 7700-7719 | MERGED as MAIN-READY-174 `52011fbab` (v2-22800), pushed 07:30 |

The reviewing session's own IDs: 7460-7479.  NOT LAUNCHED: **s553q** (tip bench + one-hour soak; IDs 7480-7489):
after the round's samples and, if s554f reaches MERGE-READY in time, on the tip that holds it.  The task sweep's
second half: at ROUND-READY.

## s555i MERGED (records only, `888f5b36f`; 22:35) -- nothing moved

- On -166: EVERYDAY 116 of 122 and ROSETTA 627 of 650, both RECORDED, buckets 0; closed sets `--quick` 2,890 of
  3,192, NEW 0 (+3 against s554i = s553i's #7101 #7102, cause lines already edited); five clusters flagged, none new.
- #7282 and #7283 confirmed by measurement (notes in the tasks): the fasl build of 2,000 `our` variables 0.57 s ->
  3.1-4.2 s at `c7cae15d0`; 60 nested anonymous subs compile in a third of the time with `:frame` stripped.
- `--done closed-sets-quick`, `mechanism-read` run (`--session s555 --commit 2a83b1f64`); calendar 16 due.
- CI green on `37b951749` (the session-start push), read before this push.

## s554f: MY REVIEW of the WIP commit `ad9448267` (sent 21:5x; six notes A-F) and THE COST TABLE (22:09)

- Notes: A the #7352 class audited over all 32 region call sites; B `p-kill` keeps the perl-die re-signal; C
  `*p-fd-timeouts*` per descriptor and keyed on the option; D `%pcl-region-scanner` without a heap closure + two
  server-case rows with a handler installed; E the `:eintr` throw only for a `:handler` slot; F two sentences.
- **The cost verdict is OUTSIDE the written bounds** (five legs: 2 4 6 of 21:42-22:02 and leg 0 re-run 22:02 after
  s555x ran a tool-test bar beside the first one).  LS, eight layouts: empty loop +8.1, `while` +5.5, listcopy +6.3,
  collatz +7.7, feread3 +9.8, splitcomma +5.2, boolif +4.5, sortstr +3.9, anoncall +3.2 (se 0.2-3).  The table's
  `BAD-OUTPUT` marks are a false alarm of the bench script (stderr folded in).  The agent attributes the cost per poll
  and measures the server case before its `COST:` report; THE DECISION IS MINE then.
- Row 26 of `signals-01.t` (#7355): base alone 4 of 56 under load, its tree 0 of 56.  #7356 filed (rare: readline on
  a socket with SO_RCVTIMEO never times out).

## s554f `COST:` -> RULED: GO WITH LS AND A COST FLAG (23:0x)

- Its report (tip `c80e84502`, two WIP commits): 28 rows over the bounds; over 2 se: feread3 +9.8, collatz +7.7,
  listcopy +6.3, splitcomma +5.2, splitstrre +4.5, boolif +4.5, sortstr +3.9, anoncall +3.2; empty +8.1, while +5.5.
  Geomean over the rows longer than 0.3 s: L +1.4 %, LS +0.9 %.  One loop-edge poll = 0.2-0.8 ns, sub entry about
  1.2 ns a poll (an anonymous call passes two).  listcopy / split / sortstr read as code displacement, NOT separated.
- **RULED: GO.**  The owner's standing rule (s536): correctness over a fix's speed cost, keep the fix, flag the cost;
  four ordinary silent wrongs close; perl has the same check per round; sub entry alone leaves a busy loop `alarm`
  cannot end.  The bounds were my tripwire.  THE COST FLAG GOES TO THE OWNER in this session's summary and into
  REFERENCE at the merge; s553q's tip bench measures the merged tip again.
- My review notes A-E are DONE by it (A grew: about 60 call sites; flushes under `ignore-errors` outside any region
  now go through one helper `%p-flush-held`; C per descriptor by asking the kernel; D no closure, server case with a
  TERM handler: print -0.4 / regex -1.9 % LS, a bounded leg at load 4-5).
- **BEFORE ANY BAR: row 26 of `signals-01.t`** failed in both prove runs of its tree (base not run there; the program
  alone: base 4 of 56, tree 0 of 56).  Ordered: the row's program under PERL 56 times at load (is the expectation a
  race?), prove 20 times base and tree interleaved; a racy row is rewritten to a deterministic form.
- It chained its four exclusive legs without looking for waiting tickets (two builds waited 25 minutes): told.

## s555x MERGED (00:1x on 2026-12-25; fast-forward to `b4a957582`; tooling, baselines, records -- no code, no number)

- **THE WALL STANDS**: 100 of 429 walked admitted with nothing compiled = 23.3 %, inside the first walk's 17.7-25.0
  (fixed before the walk); both walks 200 of 903 = 22.1 % +- 1.4 -> 406 +- 25 of the 1,833.
- **`CPAN-X2: 76 of 100` on -166** (files 172 of 246; M 13 of 16, O 63 of 84; own code 37 of 59 against 28 of 59).
  By the brief's table (67 % or more): the fixes of the other kinds CARRY into this one.  No `fixed-key` row.
- Census: 24 differing distributions; new 7 causes / 9 distributions, open-key 6 / 9, listed 6 / 8.  Filed ordinary
  LOUD #7440 (a glob called as code; a glob assignment's value) #7441 (Test::More loaded late beside an imported
  `subtest`) #7444 (`try` turned on by a module's `feature->import`) #7446 (`$fh->sync`); rare #7442 #7443 #7445.
  ITS HEAD FOR A FIX BRIEF: #2610 (a prototype set at run time: 3 + 1 distributions), #7440 + #271, #7441.
  It proposes re-rating #5778 (Time::HiRes::alarm absent; Plack's HTTP::Server::PSGI meets it): NOT DONE -- one
  distribution is not "ordinary" by itself; decide with the next fix brief.
- Its bars: tool tests + guards + four `verify` rc 0 (23:49:23); full gate 383 files / 13,383 rows PASS (23:59:35).
  At the merge: `--done fresh-draw-cpanx --session s555 --commit 94c8f33dd`; calendar row `sample-cpanxb` added;
  `verdict-register-01.t` strict PASS on main; pushed.  Worktree archived and removed.
- OWED AT THE NEXT STATUS BUMP (CLAUDE.md is at its size limit: one edit for all three draws and the round):
  "Test Status" `CPAN-X2 76 of 100 (37 of the 59 whose tests load their own code; files 172 of 246) (its FRESH
  DRAW; 11g)`; Quick Reference `cpanxb` beside `cpanx (5)`; `docs/STATUS.md`; `docs/where-we-are-s553.md` Q2.

## The other two draws, numbers written down before any differing file was opened (not merged yet)

- **s555c `CPAN-R3: 94 of 128` (73.4 %)**, files 319 of 414, on -166: BETWEEN by the brief's table (74 % is 95 of
  128): about 70 % for an unread distribution of kind 3, twice measured (CPAN-R2's first run 70.1 %).

## s555c MERGED (00:4x; fast-forward to `9a9b694f0`; tooling, baselines, records -- no code, no number)

- **`CPAN-R3: 94 of 128` (73.4 %)**, files 319 of 414, on -166 (load 5): BETWEEN (62 .. 74): "about 70 %, twice
  measured"; with CPAN-R2 183 of 255 = 71.8 %.  No `fixed-key`.  The 7 TIMEOUT files alone: 0 give perl's output.
- By first cause (34 distributions): open 10, listed 11, new 13, harness 0.  No NEW cause breaks 2 distributions.
- **FOUR NEW ORDINARY SILENT WRONGS, one distribution each: #7400** (`recv` doubles every octet above 0x7F),
  **#7401** (`+(LIST) x N` repeats a string), **#7403** (a `my sub` in a sub whose signature has a default sees the
  parameters undef), **#7404** (`File::Spec->rel2abs` does not clean the path).  Ordinary loud: #7407 #7412; ten rare.
  **THE COUNT: 9 ordinary silent wrongs** (#6485 rows open; #6903 #7350 #7351 #7352 = s554f; these four) until
  s554f and the round land.  THEY ARE THE FIRST FIX BATCH OF s556 (a review session launches none).
- Its bars: final gate 383 files / 13,390 rows PASS (00:29:44) with the tool tests and two `verify`; its FIRST gate
  failed on `signals-01.t` row 26 alone (#7355, the base's load race).
- At the merge: `--done fresh-draw-cpanr --session s555 --commit 6a741a306`; calendar row `sample-cpanrc` added, the
  `fresh-draw-cpanr` row now says B2b (digits e, f) is what is reserved; verdict-register strict PASS (86 rows).
- OWED AT THE STATUS BUMP: `CPAN-R3 94 of 128 (73.4 %; files 319 of 414) (its SECOND FRESH DRAW; 9m)`, `cpanrc`
  in the Quick Reference and REFERENCE, STATUS.md.

## 00:3x: the shell is back on main; s554i's worktree archived and removed

- The harness reset the shell to `/home/bernt/pcl` after a command that began `cd /tmp`.  `agent-adfe63b1d822a99ae`
  (s554i, merged at the start) is archived and removed with its branch.  Worktrees left: the round's, s554f's, s555d's.
- CI: green on the s555i push and on the s555x push (`51674568040`).  I pushed the s555c merge BEFORE reading the
  s555x run (it was green; the rule is to read first).

## 00:42-00:46: THE OWNER ASKED WHETHER THE BOX IS FULL -- it was not (load 3.6, 11 GB available, three agents)

- I had held back fix batches by my own line "a review session launches none".  The owner's instruction for this
  session (as many subtasks as fit) overrides it: FOUR MORE AGENTS launched 00:46, briefs committed `0e9ad3048`.
- THE TRAIN: -167 s554f (tip now `dd2f40fa8`, its second full gate and second sweep running), then s555f (stacked
  on it; announces `~/pcl-agent-scratch/s555/TIP-s555f`), s555g, s555h.  s555n is records only.
- NOT launched as an agent: the calendar's `mechanism-cluster` row (signals-processes flagged by s554f's own
  filings): the design task is written BY ME at the -167 merge (what s554f settled; what is left: the runtime making
  its own children).  `task-sweep`'s second half waits for the round's baselines.  s553q after -167.
- ID ranges taken: 7460-7479 mine, 7480-7489 s553q, 7520-7599 the four above.

## 00:48: a fifth launch and two widenings

- **s555j** (its brief is the commit "the brief s555j"): #7191 (ordinary loud, a REGRESSION since -163 found by the
  round: `List::MoreUtils::part {...} @list` dropped), #6979 (silent, 3 distributions: `$o->lvalue_method = 5` lost;
  member = the listed die + a MEASUREMENT of assigning through), #271 (`pipe my ($r, $w)`, 2 + 2 distributions; a
  `QUESTION:` if still behind #153), #6710 (silent on the build run: an import runs twice).
- **s555h widened** (message): members 3 #7011 (TAP names defined in EVERY package: likely #7441's root) and 4 #6696
  (`Test/Builder.pm` missing from `%INC`).  **s555f widened**: #7004 = the second half of #7440.
- NINE AGENTS RUN: the round, s554f, s555d, s555f, s555g, s555h, s555j, s555n.  (Eight; the ninth slot is mine: the
  merge gate.)  Not briefed, by choice: the speed tasks (#5774 #6950: a bench needs the box alone), #2610 (a design).

## 00:50: the round's exclusive PWC leg had company; CPAN-D2's number

- s555d reported itself: census probes outside `heavy.sh` beside the round's exclusive PWC leg (00:44:46 .. about
  00:50); my five launches fell into the same minutes.  The round is told: every TIMEOUT and every NEW differing
  row of that run is re-run alone before the number is recorded.
- **`CPAN-D2: 55 of 93` (59.1 %)** on -166 (s555d, the number taken before the census): by the brief's table 55 %
  or more = the fixes CARRY into a fresh draw of kind 4 (CPAN-D reads 56 of 94 = 59.6 %).

## s555d MERGED (01:35; fast-forward to `9ada301e1`; tooling, baselines, records -- no code, no number)

- **`CPAN-D2: 55 of 93` (59.1 %)**, files 233 of 364 (M 20 of 33, O 35 of 60), on -166, a bounded leg at load 4-10;
  the 18 TIMEOUT files alone: 1 identical, 2 differ, 15 time out again (the number stays).  By the brief's table
  (55 % or more): the fixes CARRY; each 95 % interval reaches below 55 %.  No `fixed-key`.
- By first cause (38 failing): open 5, listed 18 (`ns-destroy-gc` 5 distributions), new 15 (15 different causes:
  a flat tail).  M is short: 33 of 60 admitted in 4,000 positions.
- **FOUR NEW ORDINARY SILENT WRONGS: #7420** (a write through `$_[N]` lost when the call stands in `eval {}` / a
  closure), **#7421** (`($ref) x N` makes the reference text), **#7422** (`is_deeply { f() }, {...}` without
  parentheses flattens the hash; 2 distributions), **#7423** (`Class->method` calls a SUB named like the class that
  main imported).  **THE COUNT: 13** until s554f (4) and the round (1) land.  Ordinary loud: #7424-#7428 #7431.
  #7434 (SO_RCVTIMEO / SO_SNDTIMEO missing) is fixed by s554f: close it at -167.
- Its bars: gate 383 files / 13,397 rows PASS with tool tests (750) and five `verify` (01:28:47); cpanr verify by hand.
- At the merge: `--done fresh-draw-cpand --session s555 --commit 4288a7ff6`; calendar row `sample-cpandb`; guards PASS.
- OWED AT THE STATUS BUMP: `CPAN-D2 55 of 93 distributions (59.1 %; files 233 of 364) (kind 4's FRESH DRAW; 10h)`,
  `cpandb` in the Quick Reference.
- THREE FRESH DRAWS, ONE READING: kind 3 about 70 % twice (73.4), kind 4 carries (59.1 against 59.6), kind 5 carries
  (76 against 62).  Every draw finds NEW ordinary silent wrongs (4 + 4 + 0): the level holds, the tail is not empty.
- Filed by me: #7460 (SPEED: a syswrite + sysread round trip is 11.5 microseconds, perl 2.4; s554f's timing leg).

## 01:34: two more launches (load 12 of 16); s555m held

- s555k and s555l launched from the kind-4 draw's causes; **s555m's brief is committed and NOT launched**: launch it
  when s554f has merged (-167) or the load falls under 8, whichever is first.
- RUNNING: the round, s554f, s555f, s555g, s555h, s555j, s555n, s555k, s555l = nine.
- The round's last sample (PWC-FED) is ruled a BOUNDED leg (an exclusive ticket held the queue for twenty minutes
  for a 125 s run); TIMEOUT and new rows re-run alone.
- s554f: my review of `ad9448267..dd2f40fa8` done -- ONE change asked and made (`%p-fd-timeout-ms` tests its gate
  first; tip `6a0f44d41`); round trip with a handler +9.3 % (12.9 against 11.8 microseconds), none without; #4904
  not reproduced on cold caches (16 of 16 both).  Row 26's edit accepted; #7355 (a socket in scope closed by a
  collection) is a DESIGN QUESTION FOR THE OWNER (with the files' rule, a connection dropped without `close` would
  stay open to its peer).  OWED AT -167: the cost flag's line names the round trip; close #7434 with it.

## 01:36-about 02:0x: an ACCIDENTAL EXCLUSIVE LEG (s555j-bars1) held the queue

- heavy.sh reads a leg's script: one that names `run-perl-suite.pl` (s555j put its companion one-files into its bars
  script) takes ALL FIVE slots unless queued with `HEAVY_BOUNDED=1`.  Its ticket (01:36:32) stopped every bounded leg
  from starting; it ran from 01:46:26 with the box to itself (load 3.5), seven legs behind it, s554f's soak among them.
  Left to finish.  THE RULE sent to s555f g h j k (and written into s555m's brief): companion one-files in a leg of
  their own with `HEAVY_BOUNDED=1`; read the queue's last line after queueing.  s555h's ONE `--all --quick` run is
  rightly exclusive: alone in its own leg.
- MY MISS: my five briefs said "`heavy.sh LABEL leg LOG CMD`" and named the companion one-files in the same sentence;
  the s554 briefs carried the rule in SHARED-BOX.md, which the new briefs did not cite.  NEXT BRIEFS cite it.

## 02:08: s555m launched with a member 0; the audit's first reading

- s555n (the audit, tip `b480707a7`, only its gate owed): of 186 entries TRUE 139, GONE 11, NARROWER 7, WIDER 13,
  not-a-program 16.  **ONE NEW ORDINARY SILENT WRONG: #7570** (`"$$$r"` inside a string reads `$$` as the PID; the
  code half was fixed in s390, the interpolation scan never got the rule) -> member 0 of s555m, launched 02:08.
  **THE COUNT: 14** (5 before the session + 4 + 4 + 1), every one in a running batch or closing with the round.
  Rare silent from the audit: #7571 #7573 #7577 #7580.  Its PROPOSED EDITS of the list are mine to apply at its merge.
- TEN AGENTS RUN: the round, s554f, s555f g h j k l m n.

## s555n MERGED (02:25; fast-forward to `559d6706d`; docs, one tool, tasks -- no code, no number)

- The audit `docs/not-supported-audit-s555.md`; its edits of the list APPROVED BY ME and applied by the agent
  (`a910ab21f`: six GONE notes, seven NARROWER, thirteen WIDER additions, three stale sentences; no entry deleted,
  no id changed).  `tools/ns-ids.pl --examples` makes the audit repeatable (141 entries carry an example).
- Its gate: 383 files / 13,397 rows PASS (02:17:57) on `b480707a7`; only documents differ after it; the list's guards
  re-run on the final text.  At the merge: `--done not-supported-audit --session s555 --commit 559d6706d`; guards PASS.
- OPEN, MINE: `ns-triple-deref` still carries its RETIRED marker though #7570 / #7571 are live: decide with s555m's
  proposed text at its merge (#7571 stays a listed rare difference).  #5844 is probably #7570 (s555m confirms).
  #381's subject still says CRASH (it is a silent wrong now), #2374 and #2109 have no `frequency`: the task sweep.
  23 entries nothing cites: read at the next audit.
- OWED AT THE STATUS BUMP (CLAUDE.md is at its limit): the Deep-Dives line and the REFERENCE description of the
  audit document, both in the agent's report (kept in `scratch` archive: wt-archive/s555n).
- THE TWO LINES OWED (s555n's wording): CLAUDE.md Deep-Dives, Product: "`not-supported-audit-s555.md` — every entry
  of the published list run beside perl; how to run it again (`tools/ns-ids.pl --examples`)."  REFERENCE.md: "s555n:
  the 186 entries of `not-supported.md`, one verdict each (139 TRUE, 11 GONE, 7 NARROWER, 13 WIDER, 16 not a
  program), the first differing output line, the edits applied, the 23 entries nothing cites.  A new entry carries an
  `Example:` line; `tools/ns-ids.pl --examples` prints them all for the next audit."  CI green on the s555d push.

## MAIN-READY-167 = s554f (03:23; `aa698badb`, v2-22000; records `4dda6122f`, pushed)

- Its report: gate 384 / 13,415 PASS (02:57:07), sweep TOTAL 18,847 clean, ir-conform 337 / 0, corpus-diff 3 files
  (the `goto LABEL` poll), companion 0 NEW (`io/pipe.t` 23/4 -> 24/3), everyday 116, Rosetta 627.  The ten-minute soak
  ran BOUNDED and fails point 3 by the letter (floor +20 MB Q2 -> Q4); live heap after a full collection at 1,000 /
  20,000 / 120,000 requests: base 29.7 / 47.7 / 49.1 MB, tree 29.8 / 48.1 / 49.6 = no leak.  NOT VERIFIED by it: an
  exclusive soak, the hour, macOS -> s553q's one-hour soak on the tip is OWED.
- MY MERGE GATE (front ticket, slot at 03:05:39, END rc=0 03:21:52): gate 384 files / 13,415 rows PASS; Rosetta 627
  NEW 0 (recorded); everyday 116 / 116 (recorded).
- Records: status paragraph (three fresh draws, CPAN-D files 259, **17 ordinary silent wrongs** by
  `tools/task-triage.pl --list in-silent-ordinary`: the fix batches' own probes filed #7520 #7562 #7563 #7620 #7621
  #7640 #7641 beside the nine in their briefs; + 188 rare), the cost flag in REFERENCE, the audit's lines, `cpanrc /
  cpandb / cpanxb` in both files.  Closed: #6903 #7350 #7351 #7352 #7353.  #7434 NOT closed (its cpandb row is not
  re-run: s555l asked).  Filed: #7461 (DESIGN, the process half of signals-processes; not approved), #7460.
- THE CALENDAR NOW FLAGS THREE MORE CLUSTERS without a design task: operand-grammar, tap-layer, builtin-answers
  (tonight's filings).  OWED: a design task each, or the ruling that a cluster's filings are one batch's probes.
- STATUS.md carries no sample numbers (the owner's s495 line on user-facing sentences): the agents' proposed STATUS
  sentences for the fresh draws are NOT applied; they are in each batch's archived report.
- Worktree `agent-abc8f2c6095c2cdcf` archived and removed.

## THE ROUND s553r and the study s555p MERGED (03:38; docs, baselines and tasks only; guards PASS)

- **s555p** (`b480b467a`): design tasks #7670 operand-grammar (structural in its small half: the indirect object decided
  in six places, the block in term position; Option B has no phase left), #7671 tap-layer (structural: 10 of 17 exist
  only because Test::More is Lisp functions of the runtime's package; three shapes; ONE measurement not taken -- the
  warm load time and the cost of one `ok` with perl's own Test::More over Test2), #7672 builtin-answers (a pile, 16 of
  35 single cells; next step #5804 + two columns of the `builtins` closed-set table).  Nothing approved.  Its list of
  tasks to close or re-probe, NOT probed by it: #3522 #3323 #4563 #6627 #488 #830 #147 #389 #1454; #1440 = #1011 --
  the task sweep's second half takes them.
- **The round** (`f3fc00604`, rebased by me from `709bf517b`; its gate 384 / 13,415 PASS on that tip): board
  701 / 183 / 20 / 63 (the fall is #6711 alone, fixed in -166), closed sets 8,636 of 9,567 NEW 0, companion quick
  145 / 93 / 234, full 146 / 93 / 238 -- ALL OF -162.  Samples of -166: CPAN-R 110, CPAN-R2 93, CPAN-X 73 (36 of 59),
  PWC-A 460, PWC-IN 237, PWC-FED 290.  NOT VERIFIED by it: UTF2 `318_foldcase.t` / `402_regexp_xx.t` (TIMEOUT three
  times, never on a quiet box); several companion movers have a cause but no isolated merge.
- Records by me: CLAUDE.md + STATUS.md numbers; `--done` round-board / round-companion-quick / round-companion-full
  (`a73a4de95`); five sample graces cleared.  CLOSED with rows gone: #6485 #2596 #3837 #6621 #6623 #6624.
  **Ordinary silent wrongs open: 16** (+ 187 rare).
- **THE BOARD AND COMPANION ROWS ARE DUE AGAIN AT ONCE** (5 merges since -162): the NEXT ROUND runs on the tip after
  the fix train, beside s553q (both need the box alone: one after the other).  OWED, not launched.

## s555t MERGED (04:46; the task sweep; tests, baselines, docs and tasks only)

- 163 tasks run with their own reproducers on `aa698badb`: of the 151 listed (all rare) LIVE 131, NARROWED 7,
  GONE 8, DUPLICATE 2, SKIPPED 3 (a running batch has them); of the 12 extra LIVE 3, NARROWED 2, GONE 7.
  Per task: `docs/task-sweep-s555.tsv`.  MY CHECK: five GONE reproducers re-run on main (all equal perl), three
  compared with their tasks' filed shapes, the stored outputs of 159 probes counted (19 identical to perl).
- CLOSED by me: #286 #476 #5385 #5705 #5741 #5800 #5811 #6307 #147 #389 #830 #3323 #3522 #4563 #6627 (GONE, each
  with a guard row: new ones `transpile-test-11.t` 21-23, `tap-assert-01.t` 58); #1440 (= #1011), #7106 (= #3635).
  Labels: #2774 #5644 #1454 loud; frequency rare on #2374 #2109 #1011; #381's subject set.
  **Rare silent wrongs open: 176** (was 187); ordinary 16.  `--done task-sweep`.
- NOT DONE by it: no bisect (most fixing merges unnamed); the new guard rows were not shown to fail on an older
  tree; #6585 judged live by reading, no reproducer.
- NOT APPLIED (a decision of the triage rule, for the next meta review): its proposal to re-label 25 tasks whose
  shape a `not-supported.md` entry lists (#209 #381 #3635 #5123 #5381 #5406 #5408-#5412 #5543 #5720 #5763-#5766
  #6500 #6502 #6595 #6663 #6664 #6665 #6845 #7171) -- they stay open as rare.
- Two traps it names for the next sweep: #6699 shows only under the `pcl` driver on a cold cache; #7171 only with
  the real Mojo::Base.

## MAIN-READY-168 .. -171 (05:22 and 05:44; all pushed; CI of -168 green)

- **-168 = s555g** (`4c8707452`, v2-22200): my merge gate 384 files / 13,432 rows PASS, Rosetta 627 (MOVED 1: 0193
  DIFF -> TIMEOUT, at its limit alone on base and tree alike -- s555h measured it), everyday 116 / 116.  Closed
  #7401 #7403 #7444 #7412.  Filed by it: #7540 (ordinary loud), #7541.  `op/signatures.t` 912 -> 909 with its cause.
  Compile time NOT measured (a second read of a file whose module turns on try / defer / class).
- **-169 = s555h, -170 = s555l, -171 = s555j** (`e1dbd5f35`, v2-22400): STACKED BY ME (each rebased onto the one
  before; each carries exactly the code delta its batch tested -- checked by diff) and gated ONCE on the tip: 384
  files / 13,451 rows PASS, Rosetta 627, everyday 116 / 116.  -169 has s555h's own full gate on the identical code.
  Closed: #7441 #7445; #7424 #4582 #7427 #7522 #7434; #7191 #6979 #271.  NOT closed: #7011 #6696 (seven cpandb
  rows keyed on them: s555h's follow-up re-runs them).
- s555j's LATE FIX (`+($o->m) = 5` still lost the store; found by the interaction probe I asked for) is covered by
  corpus-diff and targeted files only, NOT by a sweep.  **OWED: ONE FULL SWEEP on main when the train is in.**
- RULED: #6710 (a module's `use` lines run twice on the first run) is NOT built in s555j: the candidate (run from
  text, build the fasl after) costs +25 to +40 % CPU on a first run and is untested on the gate -- its own batch,
  the owner sees the cost first.  #930's assign-through design is a note in the task, nothing built.
- COST FLAG (s555l, to REFERENCE at the next status edit): File::Spec methods are inherited now; canonpath 0.96 ->
  1.52 us, catfile 3.4 -> 5.2 us (loaded box); the fix is #4523 (cache inherited methods).
- THE CALENDAR after nine merges since -162: every round row and sample is due; five rows passed twice their
  threshold and carry a grace for s555.  **THE NEXT ROUND (board, companion quick + full, closed sets whole, eleven
  samples, s553q's soak and bench) IS OWED ON THE TRAIN'S TIP AND MUST BE LAUNCHED BEFORE THIS SESSION ENDS**, or
  the guard is red at the next session's first minute.
- A slip of mine: one `cd` into s555j's worktree at a command's top level (caught at the next command).  And two
  status bumps run with a guessed row count before the gate's line was read (corrected before the commit).
- Open ordinary silent wrongs: 15 (#7400 #7404 #7520 #7528 = s555f's area; #7420-#7423 #7620 #7621 = s555k;
  #7570 = s555m; #7641 = s555r; #7640 (check against #7420 at s555k's merge); #7562 #7563 = the test layer, with
  the design #7671).

## MAIN-READY-172 = s555f (06:08; `aecd10e12`, no generation; pushed; CI of -171 green)

- My merge gate: 384 files / 13,457 rows PASS, Rosetta 627 NEW 0, everyday 116 / 116.  Its own full gate ran on the
  identical code.  Closed: #7400 #7404 #7407 #7446 #7440 #7004; with s555h's follow-up #7011 #6696.
- Filed by it: #7520 #7528 (ordinary silent), #7527 (ordinary loud), #7521 #7523-#7526 (rare).
- The cost flag of the inherited methods (s555l + s555f) is in REFERENCE.  #4523 (cache inherited methods) is
  worth an early slot.
- NOT VERIFIED by it: macOS, the SBCL floor; sweep / everyday / companion files not repeated after its rebase
  (the owed sweep on main covers the first).
- **A COMPANION ROW FOR THE ROUND, NOT SPLICED:** `op/method.t` line 199 (`new B: In A::eee, 4`) fails on main and
  is in no baseline; byte-identical on main and on s555k's tree (s555k's finding).  Probably s555j (-171: it
  edited that file's quick row).  The round attributes it by one-file runs before any edit.
- **Ordinary silent wrongs open: 13** (#7420-#7423 #7620 #7621 = s555k; #7570 = s555m; #7641 = s555r; #7520 #7528
  #7640 unassigned; #7562 #7563 = the test layer) + 174 rare.
- STILL RUNNING: s555k (final leg since 05:45), s555m (no report yet), s555r (instruments).

## 06:09: s555m WAS DEAD SINCE 02:09 (my miss: four hours) -- relaunched 06:10

- Signs: no commit, STOP.md "nothing done yet", its transcript not written since 02:09 (live agents' transcripts move
  at every step).  The harness listed it as running; a message to it stayed queued.  `TaskStop`, the empty worktree
  removed, a FRESH agent launched on MAIN-READY-172 with the same brief and a launch message that wins over it.
- LIKELY CAUSE: the brief's member 3 said to read `docs/not-supported.md` FIRST; that file is 445 KB.  The launch
  message now says: never read it or REFERENCE.md whole, grep for the id.  THE NEXT BRIEFS SAY THE SAME.
- Lesson saved in memory (`feedback_check_silent_agent_liveness`): check every silent agent's transcript time and
  worktree at each merge and at least hourly.

## MAIN-READY-173 = s555k (06:34; `98c53e8ae`, v2-22500; pushed; CI of -172 green) -- THE ROUND AND THE BENCH LAUNCHED 06:35

- My merge gate: 384 files / 13,466 rows PASS, Rosetta 627 NEW 0, everyday 116 / 116 twice.  Closed #7420-#7423.
  Its sweep ran on -171 (clean); the round's step 0 is the sweep of main.
- I read its diff and probed the case its brace rule could break (`is(exception { die }, ...)` with an import the
  scan cannot see): perl ok, main and tree both misread it and the #2610 detector announces it -- not worse.
- **#7640 IS FIXED by #7420** (the task's five shapes equal perl on main, run by me); NOT closed: the guard row has
  the call followed by `; 1`.  s555m is asked for one row in `Pl/t/copy-back-01.t`; close #7640 at s555m's merge.
- Filed by s555k: #7620 #7621 (ordinary silent), #7622 #7623 (rare silent), #7624 (rare loud).
- **Ordinary silent wrongs open: 9** (#7520 #7528 #7620 #7621 unassigned; #7570 = s555m; #7641 = s555r; #7640 fixed,
  row owed; #7562 #7563 = the test layer, design #7671) + 174 rare.
- **LAUNCHED 06:35, both on `0862bb6c9` (= -173):**
  - **s555z, THE ROUND** (`s555/s555z-start.md`; IDs 7740-7779; `~/pcl-agent-scratch/s555/round10/`): the owed full
    sweep, companion quick + full, the board, closed sets, ten samples.  Worktree `agent-a47a474b86e8cedde`.
  - **s553q, the tip bench and the one-hour soak** (`s553/s553q-prompt.md` + its launch message: BASE `51f0cc23`,
    IDs 7480-7489, `~/pcl-agent-scratch/s555/s553q/`).  Worktree `agent-a99931ed0e3fb3ee6`.
  - Both hold EXCLUSIVE legs and are told to let s555r's and s555m's legs start first and to alternate.
- AT ROUND-READY: numbers to CLAUDE.md / STATUS, its `--done` lines, CLEAR the five s555 graces in
  `baselines/review-calendar.tsv` (they end with s555 anyway).  NOT in the round's tree: s555r, s555m.
- STILL RUNNING: s555r (final instruments), s555m (second launch, 06:10; on its first member).

## 06:36: s555m HUNG AGAIN -- THE REAL CAUSE; resumed in place 06:37

- The relaunch's transcript stopped at 06:10:49, forty seconds into its first probe.  Its last record (and the
  first agent's last record at 02:09:56) is a Bash tool call that NEVER RAN: no result record, the directory its
  first word creates does not exist, no process in the worktree.  Both commands were long shell heredocs of Perl
  text full of the batch's own subject (three-dollar dereferences, `$#` of one, the braced form).
- So the 06:09 diagnosis above (the 445 KB read) WAS WRONG.  The harness progress line ("Writing ... test cases")
  is the agent's last intention, not a sign of life.
- Done: `TaskStop`, then a message to the same agent -- it RESUMED from its transcript (its reading kept).  Rule
  given to it: such Perl text never goes into a Bash command; probe programs and edit scripts by the Write tool,
  Bash only runs files by path.  Worktree `agent-a85f2fff080f15a11`, on -172, to rebase onto -173.
- The memory note `feedback_check_silent_agent_liveness` is rewritten with the real cause and the check.
- CHECK IT AGAIN at 06:50 and then with every other agent at each report.

## The round's step 0: THE SWEEP OF MAIN (-173, `0862bb6c9`) = TOTAL passing 18,845, gate clean, 0 new / 0 fixed, drops 5

- The owed sweep is DONE (it covers s555j's late fix and the three batches rebased with targeted files only).
- **Main's number is 18,845, not 18,847**: `dor.t` 25 and `method.t` 60 passed on a store that was lost, which
  -171 (#6979: an assignment to a call dies) turned into a die; both rows are in the baselines already.  THE NEXT
  STATUS BUMP WRITES 18,845 (CLAUDE.md and STATUS still say 18,847).
- UNSTABLE as always: `magic.t` 110, `method.t` 96.

## s555m: all five members + the #7640 row committed (07:00); MY REVIEW PROBE, before its bars

- Its diff read (PExpr: `_is_known_class_word`, `_sub_yields_to_class`, `_negated_bareword_token`,
  `is_call_head_keyword`; InterpScan: a run of casts; Parser2: `my (LIST)` registered for string evals).
- Probe of what could break (a declared sub beside a known class: `show Foo => 1`, `show 'Foo', 2`, `name('Foo')`,
  `name("x", "y")`, `new Foo`, `(name Foo)`; the unary minus: `(- base, 1)`, `(- five, 1)` with a sub, `- PI` of a
  constant, binary `$x - PI`, `$x - five`, `-bar =>`, `- Foo::Bar`; the pid forms beside three-dollar
  dereferences in one string): perl = TREE on every line; main dies at the #7428 shape, so the probe reaches it.
- NOT its bug, seen on the way: a bareword package name in the star slot of a user prototype dies on main and tree
  alike = #495 / #7264 (open, known).
- OWED from it: bars1 (instruments, keyed files), the sweep, the gate, gate-set scan, drop census, everyday twice,
  `op/lexsub.t`; then its report.

## MAIN-READY-174 = s555r (07:30; `52011fbab`, v2-22800; pushed; CI green through the 06:46 push)

- My merge gate: 384 files / 13,471 rows PASS, Rosetta 627 NEW 0, everyday 116 / 116 twice.  Its own gate and
  sweep ran on the same code (sweep 18,845 = main's).  Closed #7641 #7540 #7564 (no cause row left on them).
- CLAUDE.md now says sweep 18,845 and **8 ordinary silent wrongs** (#7520 #7528 #7620 #7621 unassigned; #7570 and
  the #7640 row = s555m; #7562 #7563 the test layer) + 177 rare.
- Filed by it: #7700 (`caller` in a phase block sees no frame), #7701 (a `use` after a TAKEN `return` in one BEGIN
  never runs: loud on the base, SILENT now; rare; accepted as listed -- the common shape works).  Both rare.
- THE CALENDAR: nine `sample-*` rows got a dated s555 grace naming the running round (they reached twice their
  threshold at this merge).  With the five older graces: FOURTEEN rows to clear when the round's runs are merged.
- s555m told: main is at v2-22800, so it takes **v2-22900**; run s555r's #7641 rows beside its own #7570 rows
  first after the rebase (both changed how a `$x[` in a pattern is read).
- s553q's bench round 1 of 3 (decides nothing alone): 38 of 79 rows slower than their noise floor, 11 faster;
  largest `feread` +33 %, `endanch` +25 %, `boolsum` +16 %, `feread2` / `regexg` +13 %.

## The round: companion `--all --quick` on -173 = 151 OK / 95 XDIFF / 227 DIFF of 528 (last round 145 / 93 / 234)

- 3 TIMEOUT, 6 TRANSPILE, 14 NOT-RUN.  Rows: 8 NEW, 10 FIXED (`op/filehandle.t` now OK, `io/iofile.t`,
  `io/errnosig.t`, ...).
- **NEW rows TO READ WHEN ATTRIBUTED** (the round runs the merge trees -166 .. -172): `op/dor.t` 25, `op/method.t`
  line 199, `op/tiearray.t`, `op/aassign.t` -- the round's first reading is s555j's #6979 (an assignment to a call
  dies).  `dor.t` 25 was passing on a lost store (the sweep's finding).  **If `tiearray.t` / `aassign.t` are
  assignments perl PERFORMS (an lvalue sub, a tied element), #6979's refusal is too wide and is a regression to
  fix, not a row to splice.**  `op/lexsub.t` two rows = #7565.
- s555m: rebased on -174 at v2-22900, `_name_reads` beside its cast runs checked (469 rows), final leg queued.

## 08:07: s555s LAUNCHED -- the four unassigned ordinary silent wrongs (#7528 #7520 #7620 #7621)

- Brief `s555/s555s-prompt.md` (built from s555r's frame; the generator is not kept).  v2-23000, IDs 7780-7799,
  worktree `agent-a22c930c227834cfb`.  Order: #7528 (a runtime macro), #7520 (the call arm asks the helper the
  subscript arm asks), #7620 and #7621 (the raw-slot verdict; COST MEASURED FIRST, a `QUESTION:` if a hot shape
  loses its raw slot).
- It reads and designs during the bench's exclusive legs and probes in the gaps.  s555m merges before it.
- With it, EVERY open ordinary silent wrong is in a batch except #7562 #7563 (the test layer, design #7671).

## 08:29: the companion's NEW rows ATTRIBUTED (the round's leg c1) -- my ruling: splice with cause, no fix

- -171 (s555j, #6979): `op/aassign.t`, `op/dor.t` 25, `op/method.t` 60 (= perl's line 199), `op/tiearray.t` 41 68 69.
  All are stores THROUGH A CALL of an `:lvalue` sub (tiearray.t line 226).  Lost silently before -171, a tidy die
  since: rule 12 working, not a regression.  The round splices them keyed on the lvalue-call task and COUNTS the
  rows each file no longer produces (aassign.t: 2) -- the argument for #930 (the assign-through design; for the owner).
- -172 (s555f): `io/iofile.t` 3 and `op/filehandle.t` whole FIXED (#1931).  -167 (s554f): `io/errnosig.t` 1 FIXED.
  `cmd/subval.t` 3: at or before -166, its second attribution leg (-162 .. -165) follows the full companion.
- THE OWNER ASKED (08:2x) how much quadratic-or-worse is left: 18 open known (7 runtime, 11 compile side; 7 of
  them ordinary code, 3 parked out), ~23 fixed; and whether larger data could find more.  MY ANSWER / PLAN, not
  yet approved as an order: (a) a measurement batch that feeds the input-reading samples (PWC-IN, PWC-FED) their
  input x10 / x100 and flags a growing PCL:perl ratio; (b) the round reads its TIMEOUTs whose perl time is under
  1 s as scaling suspects; (c) later, a generated builtin-by-size sweep from the closed-set tables.  And ONE
  runtime batch for #6780 #6591 #6950 (a string modified in place is copied) after the train.

## 08:40: THE OWNER, back at the keyboard -- three answers and two launches

- ASKED: how much quadratic-or-worse is left (18 known open; my plan above, taken as reasonable); whether low fruit
  is left in "the same mechanism as perl" (my answer: #7070 `box-set` dies; the indirect-object rule through ONE
  function in all six places; two columns in the builtins table, #5804; and the one measurement of #7671).
- SAID, paraphrased: go ahead with the Test::More measurement; do not keep several implementations of the same
  thing and sweep for them; keep looking for groups of bugs.
- **LAUNCHED 08:40: s555u** (the measurement of design #7671; `s555/s555u-prompt.md`; IDs 7800-7809; worktree
  `agent-a0a5493dcc24db5e7`; no code) **and s555v** (the sweep for second implementations;
  `s555/s555v-prompt.md`; IDs 7810-7849; worktree `agent-ada4a6d6abf9c1a22`; a study, result
  `docs/duplicate-implementations-s555.md`).
- OWED BY ME after the train (my plan, the owner called it reasonable): ONE structural batch (#7070, the
  indirect-object function for the other five places, the two builtins columns), ONE runtime batch (#6780 #6591
  #6950: a string modified in place is copied), ONE measurement batch (the input-reading samples at x10 / x100).
- SEVEN agents now: s555m (final leg), s555s, s555z (the round), s553q (bench 3, controls, soak), s555u, s555v.

## 08:47: s555u, member 1 (INTERIM): perl's own Test::More RUNS under PCL, byte for byte -- and is too slow to be shape A today

- Ten rows, one failing: STDOUT, STDERR, exit status equal perl, cold and warm; no fix was needed.  (Today's layer
  differs from perl on 2 STDERR lines: the indent of got / expected.)
- perl / the layer / the real module: ten rows warm 0.03 / 0.06 / 0.41 s (7x the layer; the task's 0.32 s for the
  layer was stale); 10,000 `ok(1)` 0.18 / 0.018 / 0.51 s; **10,000 `is($i,$i)` 0.31 / 0.015 / 14.1 s**; peak RSS
  13 / 49 / 110 MB; COLD first run 1.3 s (layer) against **89 s** (real).
- WHY `is` is slow: Test::Builder's `cmp_ok` does a string eval per row, and a REPEATED, already cached string
  eval costs about 1 ms in PCL (perl 0.002 ms) = #2191.  THAT IS A FINDING OF ITS OWN: every program that evals a
  string in a loop pays it.
- Reading so far: shape B (a thin front with real packages over the Lisp counter).  Members 2-4 to come.

## 08:58: s553q MEMBER 1 DONE -- the tip bench, three rounds, -173 against -155: 24 of 79 rows SLOWER in all three

- 50 SAME, 5 FASTER (methinh methpoly feread3 moo-objs grepcnt), 24 SLOWER beyond their floor (median 1.2 %).
- The three rounds, per cent: feread +33 / +28 / +28; endanch +25 / +47 / +37 (3-5 ms absolute); feread2 +13 / +10 /
  +10; regexg +13 / +11 / +10; boolsum +16 / +7 / +12; localvar +7 / +12 / +11; fprint +5 / +8 / +9; blessnew
  +6 / +9 / +9; subste 6 / 6 / 6; anonarr 5 / 5 / 6; json-rt 6 / 5 / 4; textproc 2 / 4 / 4; ovlbool 2 / 2 / 3.
  arrhash is bimodal (+1 / +41 / +39): no verdict.  The rest: `~/pcl-agent-scratch/s555/s553q/logs/table.txt`.
- The emitted Lisp of five slower rows is identical on both trees: the cost is in the RUNTIME.
- CAUSES NOT SEPARATED YET: the control leg (the signal poll off; a dead-weight pad; s553b's recipe) and a
  per-merge leg (-156 -157 -166 -167) are queued.  No cost-flag line is rewritten before they are in.

## 09:07: s555m at the merge gate (-175); THE SWEEP s555v IS BACK; a bench leg partly spoiled

- **s555m TRAIN-READY `d6ea53301`** (rebased by me, code identical; v2-22900): sweep 18,846, gate 384 / 13,502.  I
  regenerated mro and warnings from its final tree (one code commit came after its artifact commit): identical but
  for the license header.  At the bump: close #7570 #5844 #7425 #7426 #7428 #381 #1479 #7431 #7410 #7640; replace
  the first paragraph of `ns-triple-deref` in docs/not-supported.md with the text in its report; sweep number
  18,846.  Filed by it: #7650 #7652 (rare silent), #7651 (ordinary LOUD: infix `isa` in three positions).
- **s555v SWEPT `bd6e7c251`** (docs only; to merge after the gate; the doc needs its Deep-Dives line in CLAUDE.md
  and REFERENCE): 55 questions, 17 single, 4 agree, 28 DRIFTED, 6 not compared; tasks #7810-#7822; the cheap five
  = umbrella #7810.  **#7820 (ordinary, silent; `$#_` is -1 after `my ($x) = @_`, a bare `&name` gets an empty
  `@_`) CONFIRMED by me on main and sent to s555s as its next member**, with #7811 to check against its #7621.
  TO RULE at the merge: #7811 ordinary or rare; #7303 (a plain swap through `@_`) rare or ordinary.
- **s553q's control leg `ctlb`: the rows timed 09:04:12-09:06:51 are SPOILED** (s555u ran a scan and four
  transpiles beside it and reported itself); s553q is told to mark and re-run them.  LESSON for briefs: "check
  the holder BEFORE the run, in the same command".

## 09:31: MAIN-READY-175 = s555m (pushed 09:29; `929b0a31d`, v2-22900); s555v MERGED; s555w LAUNCHED

- My merge gate for -175: 384 files / 13,502 rows PASS, Rosetta 627 NEW 0, everyday 116 / 116 twice.  Ten tasks
  closed (#7570 #5844 #7425 #7426 #7428 #381 #1479 #7431 #7410 #7640); `ns-triple-deref` rewritten; sweep 18,846.
- **THE FIX TRAIN OF THE NIGHT IS IN: -167 .. -175, nine merges.**  Open ordinary silent wrongs: 9 = six fixed in
  s555s (#7520 #7528 #7620 #7621 #7811 #7820, unmerged), #7303 (RE-RATED ordinary by me: a swap through `@_`;
  Net::Ping and IPC::Msg hold the shape; it goes with the cheap five's item 1), #7562 #7563 (the test layer).
- **s555v merged** (`docs/duplicate-implementations-s555.md`, tasks #7810-#7822, pointer lines in CLAUDE.md and
  REFERENCE).  MY SLIP: its rebase failed on DECIDED / session-log and I fast-forwarded main in the same command
  (main got its first two commits); resolved both sides by hand, continued, fast-forwarded the rest.  No code.
  RULE: a rebase and the merge after it are TWO commands; the second only after reading the first's status.
- **s555w LAUNCHED 09:31** (`s555/s555w-prompt.md`; v2-23100 only if an expansion changes; IDs 7850-7869; worktree
  `agent-ab41c00e09d3bebfc`): ONE ANSWERER IN THE RUNTIME -- #7070 (`box-set` dies; COUNT the arrivals first),
  the number in a string, the writable array index, the ancestors of a class (speed measured first; a QUESTION
  gate).  After s555s.
- STILL OWED BY ME: the COMPILER half of the cheap five (item 1 "is this occurrence written" with #7303, item 4
  the literal token's value; the indirect-object function for the other five places) AFTER s555s merges (same
  files); the runtime scaling batch (#6780 #6591 #6950; #2191 if the owner says in); the input-multiplying
  scaling measurement; the two builtins columns (#5804).
- s555u: members 1 and 4 done (verdict leaning B: 0.41 s against the layer's 0.06 s warm, 89 s cold; a cached
  string eval costs 1 ms = #2191), the last grep waits for the box.  s553q: three rounds done, control legs
  running, the spoiled block to re-run, then the per-merge leg and the one-hour soak (Firefox is open on the box
  since 08:22; told the owner).

## 09:58: s555u MERGED (`942b6da0a` rebased; docs only) -- THE VERDICT ON #7671: shape B

- perl's own Test::More is CORRECT under PCL with no fix (ten rows byte for byte; 9 of the 10 open tap-layer tasks
  equal perl on that route, #7562 #7563 among them; the tenth keeps one row, `caller` without an eval frame), and
  TOO SLOW TO BE THE DEFAULT: one `ok` 0.27 s against the layer's 0.04 s (45 files to load), ten rows 0.41 / 0.06 s,
  110 / 49 MB, 89 s once per cache, 1.4 ms per `is` (a string eval per row = #2191).
- Member 2: 467 of 5,124 test files ask the builder for more than new / ok / diag / level, but only 8 name a
  method the layer lacks (todo_start / todo_end 5, no_ending + use_numbers 1, reset 1, carp + croak 1).
  Member 3: no emission names a TAP function through `pcl:`; 18 perl-tests files hold `main::pl-is`-style names.
- So B: real packages and a real import in front of the Lisp counter.  NOT APPROVED, NOT STARTED: asked the owner.
- The side-by-side route is KEPT: `~/pcl-agent-scratch/s555/s555u-route/` (298 MB; `side.sh perl|layer|real FILE`).
  Its worktree `agent-a0a5493dcc24db5e7` is still LOCKED by the agent's process: remove it at the session end.
- MY CORRECTION 09:53: three agents idled on "no run while an exclusive leg holds or waits" (my launch text).  The
  rule is: only a `bench` leg that HOLDS forbids light runs (`grep -q ' bench since ' HEAVY.holder`).

## 10:08: the round's FULL companion on -173 = 152 OK / 95 XDIFF / 230 DIFF of 528 (last 146 / 93 / 238)

- 11 TIMEOUT, 2 NOT-RUN; the same row diff as the quick run (8 NEW, 10 FIXED), no mover the quick run missed.
- The 11 TIMEOUTs go into its `round10/timeouts.tsv` with perl's own time (the scaling-suspect list).
- NEXT in the round: a short leg for `cmd/subval.t` + `op/lexsub.t` (-163 .. -165), then THE BOARD in chunks
  (about three hours), closed sets, the ten samples.  The box is free of the companion's exclusive legs now.

## 10:36: s555w -- the COUNT of #7070, members 1 and 2 committed, member 3's rough numbers

- **#7070: only 13 arrivals of a non-box at `box-set`** over the sweep, everyday and Rosetta (Rosetta 0), ONE silent
  return in the runtime (not three).  Perl STORES for five callers: `$^H = N` / `$^H |= N` (5; Moo's quoted subs),
  `${^WARNING_BITS} = ...` (3), `$^O = X` (1), `(@a = split ...) = LIST` (3; PCL keeps the old @a), and by probe
  `$^X`.  -> boxed specials, the macro stores; a kv-slice assignment dies as in perl; the read-only specials die
  perl's "Modification of a read-only value attempted".  No caller where perl ignores the store.  No QUESTION.
- Member 2 (the writable array index; #7817 #1306) and member 1 (the number in a string; #7816 #7819) committed;
  v2-23100; guard rows `transpile-test-11.t` 24-26 fail on the base.
- Member 3 (class ancestors, one list): works; #4522 #3631 #581 #7822 agree with perl; ROUGH times beside load,
  not to quote: inherited call 930 -> 180 ns, `can` 2600 -> 470, inherited `""` 610 -> 190; own-class call 76 -> 83,
  `@ISA` churn 750 -> 860.  TOLD: queue the quiet timing leg now (FIFO); the own-class call must not pay for the
  list (validity check behind the own-method cache's miss); then the cost-flag lines for File::Spec / filehandles.
- s555s: emission bars clean (4 corpus files, 19 lib files, all from the token answer of #7820); TOLD: drop the
  exclusive timing leg and Rosetta; LIST the seven lib files whose subs are now "does not write" (I read them).

## 10:41: the bench re-run was disturbed again; THE BOX RULE's second half; the desktop indexer

- `s553q-ctlp` (10:33:24-10:38:26) had neighbours: s555w's counting loop (started before the bench took the box)
  and, by its own account, two probes and three rough timing rounds started WITHOUT the holder check.  s553q uses
  no ctlp row; from now on each leg stamps every row with foreign CPU sampled every 5 s and re-runs marked rows.
- **THE RULE, BOTH HALVES (told s555w, s555s; goes into every later brief):** (1) a bare probe is ONE short
  program (seconds), started only after `grep -q ' bench since ' ~/pcl-agent-scratch/s513/HEAVY.holder` in the
  same command; (2) ANYTHING THAT CAN RUN LONGER THAN ABOUT TEN SECONDS IS A LEG THROUGH `heavy.sh` (bounded),
  never a bare background process -- the start check cannot see a bench leg that arrives later.
- **THE DESKTOP FILE INDEXER** (`localsearch-3`) indexes all of the home directory: 2.36 million files indexed,
  and `~/pcl-agent-scratch` alone holds 2.8 million files (43 GB); 591 recorded failures, the first one inside
  the scratch tree.  It was at 120 % of a core beside ctlp.  It honours a `.trackerignore` file (and skips any
  directory holding `.git`, so the checkout and the worktrees are already out).  NOT TOUCHED: the owner's desktop;
  recommended to the owner: an empty `~/pcl-agent-scratch/.trackerignore`, added when no bench leg runs.
- s555s: #7820's exemption tightened (only bare `defined &name` and `\&name`; `defined &$c->()` and
  `defined(&name || 0)` hand on the live `@_`), tip `68c36f0a8`; #7781 filed (rare, on main: `&$c->()` gives the
  live `@_` to the second call); `bars2` (sweep + everyday) running since 10:38.
- s555w: a class's own method is now answered before any `@ISA` is read; the quiet timing leg `s555w-isa` is
  queued as an ordinary exclusive ticket (with canonpath / catfile / `$fh->fileno`).

## 10:44: s555e LAUNCHED (the closed-set read #5804, table half); the brief of s555y is READY

- **s555e** (`s555/s555e-prompt.md`; IDs 7900-7929; no generation; worktree `agent-acbce0edf3abe02a3`): what
  each builtin answers on failure / empty input / with an array argument, read from perl's pp_ functions; two new
  columns of the `builtins` table; a census BY CONVENTION (the fix batches are cut from it); NO CODE.  At its
  report: read the convention table, count #1050's cells for the owner, cut the first fix batch.
- **s555y** (`s555/s555y-prompt.md`; v2-23200; IDs 7870-7899): the COMPILER half of one answerer -- "is this
  occurrence written" with #7303 and #7812, the literal token's value, the indirect-object slot behind a table
  and a gate (#7527; the sweep rates it L, under the unapproved design #7670: only the one function), #7651.
  **LAUNCH IT WHEN s555s IS MERGED** (same files).
- NOT YET BRIEFED: the runtime string-copy batch (#6780 #6591 #6950; after s555w, same file), the
  input-multiplying scaling measurement (needs a quiet box: after the bench batch).

## 11:14: s555s MERGED LOCALLY (`ee02e626f`, v2-23000; my gate 176 queued in front); s555y LAUNCHED; the bench's per-merge leg

- **s555s TRAIN-READY `dfa50ca01`** -> rebased `ee02e626f`, fast-forwarded (two commands).  Six ordinary silent
  wrongs (#7528 #7520 #7620 #7621 #7820 #7811), guards fail on base; also the binder's never-firing `s///ee`
  check.  Sweep 18,846 / 0 new / 0 fixed / drops 5; everyday 116.  It did NOT run the full gate or Rosetta (my
  instruction; my gate does).  Filed #7780 #7781 (rare).  Cause rows: Data-LNPath 01-path / 03-alias left;
  Cn-Util 00-load re-keyed to `NS:ns-begin-installed-parse`.  OWED BY IT: two timing numbers (cost-flag line).
- MY CHECKS: the eight newly "does not write" subs in seven lib files read (only `defined &name` / `\&name`);
  a 14-shape probe perl / main / tree (`scratchpad/p176/a.pl`): main wrong on the two #7820 rows, tree = perl.
- **AT GATE GREEN:** status-bump 176, close the six tasks with rows, guards, push, CI, archive
  `agent-a22c930c227834cfb` (after its timing note).  Then open ordinary silent wrongs = 3 (#7303 in s555y,
  #7562 #7563 the test layer, waiting for the owner's word on shape B).
- **s555y LAUNCHED** (worktree `agent-a58677af50023fe80`; base `ee02e626f`): members 1 and 2 written, nothing
  run (the bench held the box); member 3's 52-program table comes before any code.
- **s553q, the per-merge leg (clean, 10:59-11:14):** the signal poll (#6903, -167) explains the tight loops
  (intloop+= +10 %, collatz +8, feread +10); feread has a second +17 % and feread2 its +10 % from between -157
  and -166; endanch is layout (dead weight alone +31 %); json-rt arrives at -156 and is not the live readers;
  regexg in two steps (-166 +4, -167 +8), not the poll; arrhash and localvar only after -167.  Still to come:
  the micro legs, the member-4 programs, the one-hour soak.
- s555e: member 1 done (204 operators; failure KIND: UNDEF 92, IV 0 24, PL_sv_no 12, IV -1 10, DIE 6); 1,229 new
  cells generated; the first PCL run is queued.  s555w: rebased on `ee02e626f`, four members committed
  (`82332ed0e`), three legs queued (timing, final bars, companion + MRO-Compat + Moo).

## 11:20: s555w member 3 MEASURED (quiet leg 11:14-11:16; ns per operation, perl / base / tree); gate 176 running since 11:16

- inherited call three deep 45 / 698 / 135; `can` 70 / 1964 / 347; inherited `""` 100 / 454 / 137; SUPER:: 98 /
  775 / 200; `isa` 62 / 1727 / 412; AUTOLOAD 123 / 1879 / 1204.  SLOWER: own-class call 45 / 55.4 / 58.9 (+6 %),
  push + call + pop on `@ISA` 1216 / 551 / 651 (+18 %), 1,500 pushes onto one `@ISA` 134 ms / 0.8 / 17.7 ms.
- THE COST FLAG of s555l / s555f rewritten by it: canonpath 82 / 2342 / 1897, catfile 421 / 3424 / 2079,
  `$fh->fileno` 91 / 529 / 155.
- A second version (the own symbol kept and tested inline; only the changed `@ISA` names re-read) is queued as
  `s555w-isa2`; QUESTION if a row is still slower.  No single generation read is possible: `@ISA` is a bare
  vector many paths write.
- s555s's timing (noisy): #7620's loop 34 -> 86 ms best, 1.24x median; #7621 0.9 -> 1.8 ms.  The exact rows are
  in s553q's next exclusive leg (base `929b0a31d`, tree `ee02e626f`).  s555s's agent has FINISHED.
- TO CHECK at the bump: how the "0 of 53 read-only loops lose the form to #7620" was counted (a loop handing its
  variable to a method is an everyday shape); a follow-up task: keep the raw form when the callee is known not
  to write.

## 11:31: gate 176 -- ONE stale row (argv-01.t 10), fixed test-only; s555w's op/method.t loss was ITS OWN; s555e run 1

- **Gate 176 (still running):** `Pl/t/argv-01.t` row 10 failed -- a stale expectation (since #7820 a nested named
  sub no longer vetoes the outer sub's raw parameters; my instruction to skip the batch's full gate let it
  through).  s555s's agent, resumed: test-only commit, rebased `cef5086e1` (row 10 rewritten, rows 11-13 new:
  the outer that reads `@_` again keeps the explicit form; run-time answers = perl).  MERGE IT WHEN THE GATE
  ENDS, then `prove Pl/t/argv-01.t`, then the bump.
- **s555w:** `op/method.t` stopped after 55 rows on its tip `82332ed0e` -- ITS OWN BUG (my reading of the
  baseline: row 57 fails at line 179 and the file goes on): after a stash alias its SUPER:: search gave the
  current class's package to every ancestor; one call recursed to the stack's end.  Fixed in a try tree (68 ok =
  merged main).  TOLD: a guard row for that shape; per unified walk the one input that differs (stash alias,
  `local @ISA`, glob-assigned `@ISA`, `mro::set_mro` after the first call, a class made at run time) with its
  probe row; `mro/*.t` + `op/method.t` row counts base against tree = the blocking bar.
- **s555e run 1:** 4,058 cells (2,829 old, unchanged; +1,229): 767 same, 61 stderr only, 401 differ unkeyed (324
  silent, 77 loud) -- 115 of them one mis-measured tail line (re-running).  REAL so far: `mkdir DIR` without a
  mode makes 0755 whatever the umask (perl 0777 & ~umask) -- silent, ORDINARY; `kill "NOSIG", $$` SENDS SIGTERM
  (perl dies) -- rare, destructive; a failing mkdir / rmdir / rename / chdir / open / opendir / seek answers nil =
  the EMPTY LIST in a list (shifts pairs); undef or "" for perl's 0 (#5810's group); "" for perl's undef (the
  socket family).  #1050's own cells: 20.

## 11:38: MAIN-READY-176 = s555s (`482c86715`, v2-23000) -- RECORDED

- My merge gate: 384 files / 13,511 rows with ONE failure (the stale `argv-01.t` row 10; fixed test-only in
  `482c86715`, the file is 19 rows now -> 13,514), Rosetta 627 NEW 0, everyday 116 / 116 twice.  The gate log
  ends rc=1 for that row alone; `prove Pl/t/argv-01.t` PASS on the merged tree.
- Closed: #7528 #7520 #7620 #7621 #7820 #7811.  **OPEN ORDINARY SILENT WRONGS: 4** = #7303 (s555y), #7562 #7563
  (the test layer; the owner's word on shape B), #7900 (NEW from s555e: `mkdir DIR` without a mode ignores the
  umask); rare 196.
- Cost flag added in REFERENCE (#7620 #7621; the exact rows owed by s553q).
- LESSON: "skip your full gate, mine runs it" is fine ONLY when I then read my gate before anything is built on
  the merge; s555y was launched on `ee02e626f` -- no harm (a test-only fix), but the order was luck.

## 11:45: s555b LAUNCHED -- the first fix batch cut from the read s555e

- **s555b** (`s555/s555b-prompt.md`; v2-23300 only if an expansion changes; IDs 7930-7959; worktree
  `agent-a2b9e378680f1d944`; base MAIN-READY-176): #7900 (`mkdir` and the umask, ORDINARY), #7901 (an unknown
  signal name sends SIGTERM), #7902 (a failing file builtin = the empty list in a list; with #5810's group), then
  #7903 #7905 #7907 #7908 #7910 #7906 #7904 #7911 by cells per fix.  Each at its ONE return site; NOT the
  table-driven wrapper of the unapproved design #7672.  The 20 cells that are only #1050 stay the owner's.
  It reads s555e's table in that batch's worktree (not merged yet); after s555w in the train.
- s555e: 301 differing cells keyed, tasks #7900-#7911 filed; its confirming run (expects 3,595 of 4,058,
  NEW 0) is queued; then READ-DONE.
- RUNNING NOW (six): s555w (runtime, v2-23100), s555y (compiler, v2-23200), s555b (builtins, v2-23300), s555e
  (the read), s555z (the round: the board in chunks), s553q (bench: one combined leg, then the soak).

## 11:49: MY RULING on s555w member 3: KEEP (the second quiet leg, 11:46-11:48; perl / base / now, ns)

- own-class call 44 / 54.5 / 55.2 (noise); inherited three deep 44 / 696 / 150; `can` 69 / 1971 / 373; inherited
  `""` 97 / 454 / 138; push + call + pop on `@ISA` 1212 / 550 / 526.  ONE slower row: one `@ISA` grown to 1,500
  parents, a call after each push: 0.81 -> 10.8 ms the whole program (perl 131 ms) -- no program has the shape.
- COST FLAG to rewrite at its merge (replacing s555l / s555f's numbers): canonpath 84 / 2336 / 1978, catfile
  411 / 3453 / 2274, `$fh->fileno` 88 / 530 / 168.  #4523's ancestors half is done.
- TWO regressions of its own found by perl's tests, both fixed in `81e29a6ca` with guard rows: SUPER:: beside
  a stash alias (op/method.t), an `@ISA` cycle that no longer died (mro/recursion_dfs.t 8 -> 0).  BLOCKING BAR:
  the acceptance leg, merged main beside the tree, equal or better in every file.
- NOTE: it will edit companion baselines row by row; THE ROUND s555z edits the same files on its branch -- at the
  second merge of the two, expect a conflict in `baselines/perl-suite-fails.tsv` and resolve it row by row.

## 12:06: MY RULING on s555y member 3: (a) -- sites 1 and 2 share one function; the other four ask other questions

- Its table: of the six "indirect object" sites only TWO ask perl's `S_intuit_method` question (the general
  METHOD CLASS pre-pass and the `new CLASS` pre-pass); print / say (a handle?), sort (a comparator?), system /
  exec (a program block?), `import PACKAGE` (an importable package?) ask their own.  52 programs perl vs base:
  36 agree, 5 perl refuses, 5 scalar / block invocant (ns-indirect-object-scalar: block form unchecked), 2 the
  `new` rows (#7527, `new low 5`), 4 other real (`print FOO "x"` with `sub FOO` declared = SILENT; `METH Foo
  1, 2`; `meth Foo:: 1` dropped; `meth Foo->name`).
- RULED (a): site 2 asks what site 1 asks.  Conditions: the breaking case first (`new Foo` with a class the
  compiler has not seen stays a method call), the table as the guard row, emission bars with every moved file
  explained, the four differences filed, the table into #7670 and the sweep doc's row 11 corrected.
- Members 1, 2 (first leg): the write-form table 49 cells wrong on base, 13 on tree; literal_value 90 cases: 27
  differ on base, 10 on tree (5 = `require` through `use lib` in BEGIN, old; 2 its own probes; 3 known).
  THE MOVED-VERDICT TABLE is not available yet (its instrument was broken; rerun queued).
- s555b: all members committed (`5a2f4fb84`, seven commits), NOTHING verified by a leg yet; #7930-#7933 filed.
  `kill 0, undef` read undef as pid 0 on the base (the caller's own group).
- CI green on the -176 push.

## 12:22: s553q's bench part is DONE; THE SOAK WAITS FOR MY WORD (after s555w's merge); s555y's 13 cells

- s555s's cost rows, quiet (perl / -175 / -176, median): the foreach + method loop 10.4 / 25.2 / 31.8 ms = 1.26x
  (+65 ns an element); the closure alias 1.4 / 0.5 / 0.6 ms (1.0x - 1.4x; the 1.8x not reproduced).  REFERENCE's
  cost flag rewritten with them.
- regexg's -167 step = s554f's region round every regex scan (about 6 ns a match; wrapper removed: 8.5 % faster);
  arrhash (+39 %) and localvar (+13 %) = code placement, no batch's cost.  Member 4: `$fh->fileno` 135 -> 521 ns,
  `$fh->print` 252 -> 694 ns (2.8x; = s555f's cost, largely taken back by s555w's ancestor list: 530 -> 168);
  catfile 2.3 -> 3.6 us; THE REGEX MEMO FALLS OFF AT 8,192 patterns (0.10 -> 1.02 s): task asked for.
- **THE SOAK (about 70 minutes exclusive) IS HELD:** it runs on the tip that holds s555w, at my word, when the
  queue is empty.  s553q sends its bench part as a first final message now.
- s555y member 1: 12 of the 13 still-wrong cells are LOST STORES (6 in the verdict: fixes written through
  `written_by`; 6 in the lowering after a right verdict: open; 1 a die, also on base).  All 13 stay in the
  guard.  #7303's third way: a glob-replaceable name counts as writing; a computed glob name voids the fact for
  the file -- both built, the count of moved subs over 956 files decides.  Members 3 (ruling a) and 4 (#7651)
  done up to their bars.

## 12:25: s553q BENCH-READY (bench part; soak pending) -- MERGED (docs), the cost flags carry its numbers

- TIP -173 against BASE -155, three exclusive rounds, 79 rows: **24 SLOWER, 5 FASTER, 50 SAME; geomean +2.5 to
  +3.3 %.**  Attributed: the signal poll #6903 (intloop+= +10.5, collatz +7.8, feread +10), s554f's region round
  every regex scan (regexg +8.5, #7483), s553b's live readers (ovlbool).  LAYOUT, no batch's cost: endanch,
  arrhash, localvar, sigarith, subste (#7482).  NOT SEPARATED: feread / feread2 since -158..-166 (#7480),
  json-rt fprint since -156 (#7481), eight rows of 1-9 % (#7484).  The regex memo falls off at 8,192 patterns
  (#7485).  Tasks #7480-#7485.
- REFERENCE "The cost flags": nine lines gained "MEASURED by the tip bench" (the mechanism text kept), one new
  line for the trains as a whole.  `docs/speed-low-hanging-review-s540.md` has its section.
- NOT MEASURED: the soak (held for the tip with s555w); merges -158..-165 and -168..-172 one by one; neighbours
  before 10:59 unrecorded; `perf` blocked.  ITS WORKTREE AND ITS base / tip TREES STAY until the soak.
- AT THE SOAK'S END: `tools/review-calendar.pl --done soak --session s555`, the bench's `--done` line if the
  calendar has one (check the slug).

## 12:28: s555e MERGED (READ-DONE; `tools/closed-set` + docs, no code) -- the builtins table is 4,058 cells

- `tools/closed-set/builtins-returns.tsv` (204 operators, 0 UNREAD, each with perl's source line; 349 probes =
  perl), two new columns in `builtins.pl`: 1,229 new cells, 928 identical, 301 differing ALL KEYED.
  `builtins`: 2,667 of 2,829 -> **3,595 of 4,058**, NEW 0.  The instrument as a SUM: 9,564 of 10,796 (the other
  seven tables not rerun; CLAUDE.md and REFERENCE now say 10796).
- BY CONVENTION (cells): integer 0 answered undef / "" 49 (#5810); one item answered as the empty list 29
  (#7902); undef answered "" 44 (#7903, sockets); `$!` not set for an unusable handle 29 (#7904); a refused
  operand accepted 24; an empty operand 10 (#7908); a list operand 5 (#5812); #1050 ALONE 20 (the owner's);
  outside the subset 66; one builtin's own 13 (#7900 ORDINARY); not PCL's fault 8 (two DECIDED keys of its
  reading: `perl-undef-targmy`, `library-errno`).
- Its batches: (1) harm first = s555b's members 1-2 (running), (2) the failure value as data, 126 cells / 29
  builtins (passes #7672's bar; #7672 the wrapper is the OWNER's), (3) `$!` for an unusable handle, 41 cells.
  s555b already holds (2) and (3) as per-site fixes.
- #632 may be stale (the four `close` probes answer as perl): CHECK and close.  Worktree to archive.

## 12:55: s555b at 3,805 of 4,058; s555y's write-form table at 0 of 390 wrong

- **s555b** (tip after `02f79d8b3`): `builtins` 3,595 -> 3,805, NEW 0; all members committed.  signals-02.t row 6
  (`accept` under an alarm, #7351) failed ONCE in a leg: its reading = late set-up (the row allows one second;
  8.6 s seen at load 14); NOT accepted until the 30 / 30 count (base against tree, with set-up time and load).
  The row is being rewritten so that set-up time cannot fail it (the alarm armed right before the waiting call;
  the other order its own assertion), and run on #7351's parent `017ddea90`.  Filed #7934 (`send` / `syswrite`
  into a full socket: perl's short count).  OWED: the count, bars (127 Pl/t files, ir-conform, everyday), the
  companion leg, then the rebase and the sweep AFTER s555w's merge.
- **s555y** member 1: every lost-store cell fixed (0 of 390; a fourth position added: an element through a
  reference).  Its own regression found by reading the moved verdicts (`++X > 2` went written -> not written),
  fixed.  The 7 lowering cells fixed for any element (`w($h{k} || 0)`, `keys %{ELEM}` creates the hash = #3720).
  #7303's third way FIXED: a literal glob name voids that sub's fact, a COMPUTED one voids every sub's fact in
  the file (14 of 956 files: 9 lib, 4 perl-tests, 1 everyday; 1,329 emission lines).  `X->m` counts as a write
  in the callee's fact.  `decl-facts-01` row 24 expectation edited (`:writes-args` t for a sub with a string eval).
- ASKED OF s555y (cost, one short exclusive leg): `keys %{ $self->{x} }` in a loop; `f($h{k} || 0)` / `f(+$x)`;
  the 9 lib files of the computed-glob half NAMED and one hot sub timed -- narrow only on numbers (a computed
  glob whose target package is provably another package).  STILL OWED: THE MOVED-VERDICT TABLE (I read it line
  by line), all bars.

## 13:01: s555y's MOVED-VERDICT TABLE read (87 written -> not written) -- MY PROBE FOUND A LOST STORE its table lacks

- The 87 by class: A `@_` only counted or tested 32; B `@_` copied into a new list 5; C signature subs (the
  generated arity message tripped the old text match) 5; D `for (@_)` whose body only reads 3; E `$_[N]` as an
  operand of a value-making operator 14; F captures 28 (the base matched NAMES in text: `$_[N]` read as `$_`,
  `$name{..}` as `$name`, `$o::str` as `$o`).  One row unidentified (sub.t 21 `$r`).  The other direction:
  42 argument facts by verdict, 381 by the glob rule (22 files).
- **MY PROBE (`scratchpad/p176/topic2.pl`; perl / main / its tree): a sub that walks `@_` with the GLOBAL
  topic and CALLS CODE in the body** (`for (@_) { $c->() }`, `$c->() for @_`, `map { $c->() } @_`, `grep`, a
  named call, a method call; List::Util's `reduce` shape) -- the callee writes `$_` = the caller's variable.
  perl trims `$x`; MAIN AND THE TREE both leave a plain `my $x` untouched (elements are right).  SILENT, on
  main today.  TOLD s555y: the form into the guard table (four positions), the rule in `written_by` (a global
  topic over V + any call in the body = written; a lexical loop variable keeps its answer), a task in its
  range, which of the 87 move back; and the shim: List::Util's `reduce` / `reductions` loop with a lexical
  variable (XS perl does not alias `$_` there), `first` / `any` stay aliasing -- one table against perl.
- COSTS being timed by it (exclusive leg `s555y-cost`): `keys %{ELEM}` (now through `p-viv-container`: no
  allocation for an existing hash), `f($h{k} || 0)`, Digest::SHA and version under the computed-glob rule
  (9 lib files: POSIX version Package/Stash/PP Digest/SHA B autodie File/Glob IO constant).

## 13:06: s555y fixed the called-code form (#7876); AN ORDINARY WRONG ANSWER in List::Util's `reduce` shim found and fixed

- `nodes_call_code` in TokenUtils: a global-topic loop / map / grep over V whose body calls code (named,
  `&name`, a code reference, a method, string eval, `do FILE`, `require`, `goto`; also a package variable as
  the loop variable, and `while (<$fh>)` in the body) = V written.  My probe: tree = perl on all ten lines,
  base differs in eight.  Guard: 13 `tp_` rows + a read-only row, four positions.  Rare by its scan (839 files).
- **THE SHIM:** `for (5, 6) { reduce { $a + $b * $_ } 1, 2, 3 }` gave 14, 14 for perl's 26, 31 -- the shim's
  `for (@_)` rebound `$_` inside the caller's block.  ORDINARY, silent, on main; fixed by a lexical loop in
  `reduce` / `reductions` (which also keeps their fast fact).  Table against perl: first / any / all / none /
  notall alias `$_` (YES everywhere); reduce's `$b` and pair*'s `$a` / `$b` alias in perl, not in PCL =
  #7877 (rare, filed).
- TOLD: drop "Carp's croak / confess count as pure" -- a function NAME under `Pl/` (rule 9a); list the rows
  that move back; check builtins that call code (sort comparators, nested map / grep, eval BLOCK), one
  tied-handle probe.  sub.t 21 identified (`$$r++` writes the referent): all 28 captures accounted for.
- s555b: bars -- builtins 3,805 / NEW 0; 127 Pl/t files PASS after regenerating the operator inventory
  (`5cea927ae`); ir-conform 337 / 0; everyday 115 (Math-BigInt-BigFloat TIMEOUT: 50 s warm on base AND tree
  at this load, limit 60 s: not its slowdown; a second run owed).  The 30 / 30 count still queued.

## 13:07: s555w -- the first acceptance leg and the bars; MY RULINGS (the die in a raw range loop; rebase now)

- ACCEPTANCE (merged main -> tree, ok / not ok): op/method.t 110/16 = ; op/aassign.t 182/5 = ; mro/basic.t
  36/21 -> 49/16; basic_utf8.t 27/17 -> 40/12; the other mro files run equal; NO file with fewer rows.
  INCOMPLETE: MRO-Compat ran nothing, Moo's rows were cut -> `acc2` queued.
- BARS on `0341e0db7`: sweep 18,844 -> **18,851**, 0 new, 3 fixed, gate clean; everyday 116 = ; ir-conform 337 / 0;
  corpus-diff 1 file (caller.t: `${^WARNING_BITS}` is a variable now).  Three targeted failures of its own,
  repaired in `31145312e`: (a) member 0's die EXPOSED a silent wrong on main: `my $n = 1; for ($n += 6) { }`
  leaves 1 (perl 7) -- fixed in Pl/VarAnnotator.pm, #7855; (b) perf-levers-15.t row 7: a tied PRINT that
  assigns the global `$_` inside a raw `for (1..3)` now DIES (it lost the write in silence); (c) the operator
  inventory regenerated.  Its Pl/ change makes those bars stale: a final leg on the tip.
- RULED: (b) ACCEPTED (loud beats silent) IF the message is tidy and names the cause, the ns entry says "dies"
  with the workaround, and ONE probe shows the ordinary shape -- a named sub called in `for (1..3) { f() }`
  that assigns `$_` -- does not die or lose the write; else STOP.  Rebase onto main now; no full gate, no
  Rosetta (mine; and I READ my gate before anything is built on the merge).
- THE TRAIN ORDER: s555w -> s555b (rebase + sweep) -> s555y (rebases onto s555w's VarAnnotator change) ->
  the soak on the tip.

## 13:19: the probe I asked of s555w found ANOTHER ORDINARY SILENT WRONG ON MAIN (#7856); s555y's follow-ups

- **#7856:** `for (1..3) { &f; }` with `sub f { $_ = 'x' }`: perl `<x><x><x>`, MAIN `<1><2><3>` (the write
  lost), s555w's tree DIED (the #7070 die).  Cause: the raw-topic licence (`_topic_raw_tokens_ok`,
  Pl/Parser2.pm) refuses a Word and an `&` Cast, but PPI reads `&f` as ONE Symbol token.  One-line fix + 15
  call spellings = perl.  RULED: commit it in s555w, start the final leg.  The ns-raw-topic-for-range entry
  claimed `&name` covered since s552b: it was not (its history line gets the correction).  ASKED: a list of
  other token walks under Pl/ that test Word / `&` Cast to mean "a call" -- `nodes_call_code` (s555y) should
  become their one answerer.
- What still dies after #7070 in a raw range loop: only code with no call token that assigns `$_` (an overload
  handler, a tied FETCH / PRINT): main loses those silently; the die names the cause and the workaround.
- s555w also: rebased on `d6a9ad36d`; Moo `t/moo.t` 8/0 on both, main's aborted "Inconsistent hierarchy" form
  gone on the tree; MRO-Compat still without a result (two wrong invocations; `acc3` queued).
- **s555y** `7d383f5a0`: croak / confess / carp / cluck out of TokenUtils (one Rosetta verdict moves, no lib
  sub); #7878 (ORDINARY: the `reduce` wrong answer) with a guard pair; `sort $cmp LIST` added to the rule;
  #7879 (rare: tied / overload / `__WARN__` code assigning `$_`) listed.  raw-slot-arg-01.t 19 rows, 12-19 fail
  on base.  ITS FIRST COST LEG IS VOID (a `my $b` in the driver's sort; its own probes beside it); the void
  run hints at Digest::SHA's object interface -25 % and version's compare -7..8 % under the computed-glob
  rule: numbers and a narrowing proposal to come, it waits for my word.
- OPEN ORDINARY SILENT WRONGS on main now: #7303 #7878 (s555y), #7856 (s555w), #7900 (s555b), #7562 #7563
  (test layer) = 6, four of them fixed in running batches.

## 13:42: s555y's COST table (quiet leg 13:41, `7d383f5a0`); MY RULING: narrow the computed-glob rule by the literal end

- No change: `keys` / `values %{ELEM}`, `f($h{k} || 0)`, `f(+$x)`.  Slower: `scalar(%{ELEM})` +10 % (5 ns), `f(+$h{k})`
  +8 % (4 ns), `$o->m($h{k} || 0)` +4 %, `each %{ELEM}` +1..3 %.  ACCEPTED (one cost-flag line at its merge).
- The computed-glob half of #7303: Digest::SHA noise (the void run's 25 % WITHDRAWN); `version` compare and
  `->normal` +7..9 %.  RULED YES: a computed glob name with a LITERAL END (`*{$class . '::declare'}`,
  `*{"${name}_hex"}`) voids only the subs that end can name; no literal end = every sub of the file as now.
  Conditions: the end from `literal_value` / InterpScan (no private regex), guard rows both directions,
  `version` timed again.
- Emission base -> tree: 78 of 956 files (22 lib, 22 perl-tests, 27 Rosetta, 6 everyday, 1 Pl/t); member 3
  alone 3 files (no lib), member 4 none.  #7876's shape in the CPAN samples: 2 of 406 files, neither writes.
- SEEN IN ITS PERL COLUMN (not this batch's): `version <` 0.042 s perl against 2.4 s PCL (58x), `->normal` 25x,
  Digest::SHA sha1_hex 240x (pure Perl against XS).  CHECK for tasks at the round's end (#4621's list).
- s555b: the old row 6 passed 30 / 30 on base and tree (set-up at most 0.021 s): the one failure is NOT
  explained by late set-up; a fresh-core leg is queued; the new row waits for the run on #7351's parent.

## 14:07: THE TRAIN ORDER CHANGED: s555b merges FIRST (its sweep queued 14:06), then s555w, then s555y; then the soak

- **s555b** rebased `0020915f7`, NO generation bump (405 macro / inline definitions compared with main: none
  differs).  Bars done: builtins 3,595 -> 3,805 of 4,058 NEW 0; ir-conform 337 / 0; everyday 116; 127 Pl/t files;
  companion 18 one-file runs, no row lost, 4 fixed (op/kill0.t 9/0 = OK, op/srand.t row 6).  signals-02.t row 6
  EXPLAINED: the old row fails as the FIRST run on a freshly built core (set-up 10-12 s against alarm(1)), base
  and tree alike; the new row (`5e5bbfdf9`) measures no time, passes on fresh cores, and hangs to its bound on
  #7351's parent.  OWED: the sweep, then TRAIN-READY.  AT ITS MERGE: gate as -177, close the fully fixed tasks
  with rows, TELL s555w AND s555y TO REBASE.
- **s555w**: final leg on its present base; after s555b's merge a rebase + targeted files only.
- **s555y** `9ddd56d8c`: the computed-glob rule narrowed by the literal end (`_literal_end`: `literal_value` or
  InterpScan's last event; case escapes / other operators / `"$p'x"` = any sub); guard rows 18-20 (six
  spellings replace six subs: perl and tree write, base none; siblings keep their fact).  Gate-set scan: one
  mover (op/require_errors.t: a NUL in a decoded `require` name; fixed `442f736f2`).  Its list of other
  "is this a call" walks: `may_dyn_exit` / `is_indirect_call_token` (#7857, s555w's), `_local_rhs_may_read`,
  `_has_effect` (no `&$c` test; eight probes = perl), `anon_reads_frames`, `_is_user_call_list`.  OWED:
  version's timing, the Twilio cause rows, then the rebase onto s555w and `_topic_raw_tokens_ok` asking
  `nodes_call_code`, then all bars.

## 14:21: s555b MERGED locally (`da0d924ab`, no generation bump), my gate 177 running since 14:20; the BOARD's raw numbers

- **s555b**: sweep 18,846 = main, 0 new / 0 fixed / 0 LOST, drops 5.  CLOSE at the bump (0 cells left): #7900 #7901
  #7902 #5810 #7903 #7904 #2941 #7905 #7906 #7907 #7908 #7909 #7910 #7911 #5812; STAY OPEN: #5750 (17 cells),
  #5813 (4).  Filed rare: #7930-#7934.  NOT measured: speed cost.  My probe `scratchpad/p177/a.pl` (16 answers):
  tree = perl but for missing warnings (#221) and ONE OLD host crash: `close(STDIN); seek(STDIN, 0, 0)` ends
  the program with a Lisp backtrace on main and tree (the standard handles are synonym streams) -- the agent is
  RESUMED for a follow-up (a table of every positional / reading builtin on each closed standard handle, ONE
  "usable handle" helper, a guard row); report `FOLLOW-UP-READY`.
- **AFTER THE GATE IS READ GREEN**: bump -177, close with rows, push, CI; TELL s555w AND s555y to rebase.
- **s555z, the BOARD on -173** (raw, seven chunks): 732 PASS / 133 PARTIAL / 35 FAIL / 67 SKIP of 967, 107,838 ok /
  1,080 not ok (last raw 693 / 182 / 30 / 62).  18 files hit the 120 s limit under load (16 IO-Compress, two
  00-report-prereqs.t): re-run alone; "IO-Compress back at 47 PASS" NOT confirmed until then.  One other NEW
  group: Class-Method-Modifiers 140-lvalue.t (#6979's die, 2/7 -> 0/9).  Then closed sets (running 14:19), the
  board re-run, the samples (cpand first).
- s555u's worktree REMOVED (the agent was never stopped; `TaskStop` then archive).  An exclusive ticket of
  s555y (`cost3`, waiting since 13:57) blocked s555b's sweep and the board for 12 min: withdrawn at my word.
  RULE FOR BRIEFS: a confirmation timing is queued exclusive ONLY when nobody waits and no train leg runs.

## 14:39: MAIN-READY-177 = s555b `da0d924ab` (v2-23000 kept): gate 384 / 13,521 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed with rows: #7900 #7901 #7902 #5810 #7903 #7904 #2941 #7905 #7906 #7907 #7908 #7909 #7910 #7911 #5812.
  Triage now: 5 ordinary silent wrongs (#7303 #7878 = s555y, #7856 = s555w, #7562 #7563 = the test layer) + 193 rare.
- s555b's worktree STAYS: its follow-up (closed standard handles, tip `5a374710c`, tasks #7935 #7936) runs leg
  `s555b-full` (timing of nine I/O programs first, then the full gate, sweep, ir-conform, everyday).  It merges
  as a small merge of its own; whichever of it and s555w is second rebases onto the other.
- s555w TOLD to rebase onto main when its final leg ends.  s555y rehearses its sweep / emission bars.

## 14:46: s555y's REHEARSAL is clean on `6f150229c`; #632 closed as already fixed

- s555y: sweep 18,846, 0 new / 0 lost, drops 5; corpus-diff 21 of 111 (+1 shape), emission-ab 22 of 65 lib files,
  RCDIFF 0, every move in a class; everyday 116 warm; ir-conform 337 / 0; host-leak 31; 21 targeted files PASS.
  version.pm differs from the base in ONE line after the narrowing (207 before).  OWED after s555w: rebase,
  `_topic_raw_tokens_ok` -> `nodes_call_code`, v2-23200 + artifacts, the final bars (full gate, drop census,
  companion leg, gate-set scan), the `version` timing last.
- #632 (a false `close` is undef): the reproducer equals perl on main (three defined empty strings): CLOSED.
- The forward-declared stub + AUTOLOAD die of my probe IS #7854 (s555w filed it, rare).

## 14:54: the round's BOARD is FINAL on -173; s555b's follow-up timing

- **BOARD (s555z, on -173, the 18 timed-out files run again alone): 745 PASS / 138 PARTIAL / 17 FAIL / 67 SKIP of 967,
  113,285 ok / 1,120 not ok** (last round 701 / 183 / 20 / 63, 94,361 / 1,182).  IO-Compress back at 47 PASS
  (confirmed).  NEW rows: only the three of Class-Method-Modifiers 140-lvalue.t (#6979).  Closed sets on -173:
  8,651 of 9,567 (last 8,636), 0 NEW / 0 FIXED (BEFORE s555e's 1,229 cells and s555b's 210); one cell re-keyed
  #7106 -> #3635.  NEXT: the samples, cpand first.  The numbers go to CLAUDE.md / STATUS at ROUND-READY.
- s555b follow-up `d1f356594`: nine I/O loops, 5 rounds, main against itself as control: no row over noise
  (binmode +4.0 % on the min = 19 ns a call, A/A +1.1 %; the box would not show a loss under ~5 %).  Its leg
  `s555b-full` (full gate, sweep, ir-conform, everyday) is queued; then a small merge.
- s555w rebased onto main; its post-rebase leg runs.

## 15:03: s555b's FOLLOW-UP merged (`64de92035`, closed standard handles), on its OWN bars, no merge gate of mine

- Bars on its sha (main differed by records only): full gate 384 / 13,522 PASS, sweep 18,846 0 new / 0 lost,
  ir-conform 337 / 0, everyday 116.  My probe `p177/a.pl` on its tree = perl but for warnings (#221; a gmtime
  warning reads "at unknown line 0").  It rides in my gate 178 with s555w.  THE STATUS PARAGRAPH STILL SAYS
  `da0d924ab` / 13,521: corrected at -178.
- s555w TOLD to rebase onto it again.  s555b's worktree archived (the batch is done).

## 15:21: MAIN-READY-178 = s555w `d1668c191` (v2-23100): gate 384 / 13,535, Rosetta 627 NEW 0, everyday 116 twice

- The gate's ONE failing row was `review-calendar-01.t` row 4: the SOAK row went past twice its threshold (9,960
  of 4,000 runtime lines) with this merge.  GRACED for s555 with the reason; THE SOAK RUNS AFTER s555y's MERGE on
  the session's final tip (s553q, exclusive, ~70 min) -- THE GRACE IS A DEBT OF THIS SESSION, not a waiver.
- Closed with rows (none keyed): #7070 #7855 #7856 #7816 #7819 #7817 #1306 #4522 #3631 #581 #7822.  #4523 stays
  (its second half), #7810 the umbrella stays until s555y.  Triage: 4 ordinary (#7303 #7878 = s555y; #7562 #7563
  = the test layer) + 187 rare.  Cost flag: REFERENCE "The cost flags", the s555w line.
- My probe `scratchpad/p177/w2.pl` (perl / main / tree): main wrong on `for (1..3) { &f }`, `for ($n += 6)`,
  an `@ISA` cycle; tree = perl on all lines.
- s555b's follow-up (`64de92035`) is below this merge and was covered by this gate.
- s555y rebased (`0809e68ce`, v2-23200), its final bars run (sweep since 15:15); it also fixed #7857 and made
  the loop licence ask `nodes_call_code`.  AT ITS MERGE: gate 179; close #7303 #7878 #7876 #7651 #7527 #7812
  #3720 #7857 #7810 as its report confirms; ONE cost-flag line; THEN THE SOAK, then `--done soak`.

## 15:23: LAUNCHED s555j (agent `a59ad444447b91394`, Opus): the quadratic string writes #6780 #6591 #6950

- Brief `s555/s555j-prompt.md` (generator `scratchpad/briefs/mk-s555j.pl`), IDs 7960-7989, generation v2-23400,
  base MAIN-READY-178.  Members 1-2 are runtime (substr / read at an offset; `use bytes` substr and `vec`);
  member 3 (#6950, the self-append of a box) is COMPILER and WAITS for my word that s555y is merged.  Bars: the
  exponent k of the scaling-probe rows, a correctness table per shape, a COST table of the common string
  operations with main against itself, the sweep.  This is the batch the owner approved in principle ("one
  runtime string-copy batch"); #2191 is NOT in it (out of scope until the owner says in).
- NEXT FREE: IDs from 7990, generation v2-23500.
- RUNNING NOW: s555y (final bars), s555j, the round s555z (samples; cpand since 14:54); s553q holds the soak.

## 16:10: s555y's final bars are clean (its second gate runs); s555j has members 1 and 2 committed (`5448591c2`)

- **s555y** on `0809e68ce` (base `d1668c191`): sweep 18,851 0 new / 0 lost; gate-set scan 638 files 0 movers;
  drop census 78 = 78; ir-conform 337 / 0; host-leak 31; everyday 116; nine companion files = base.  Gate 1:
  384 / 13,551, ONE failure = `constants-01.t` row 13 (pinned emission of `use constant QQ => qq|ab|`;
  rewritten + a twin row).  RULED: NO exclusive `version` timing now; TRAIN-READY after gate 2; the timing
  runs ONCE on merged main in the quiet window before the SOAK.
- **s555j**: ONE mechanism for #6780 and #6591 -- the :strbuf buffer is a WINDOW over its vector (a cut at either
  end moves the window), a copy-on-write index, a known-byte prefix.  k 0.90-1.01 at 1.6 M characters on the
  seven quadratic rows (base 1.42-2.14).  Found + fixed: `vec($s, f(), 8) = g()` ran f first (silent, old).
  Still quadratic, filed: #7960 (`s/^....//`, match + front cut), #7961 (`.=` on a `my` that vec reads).
  Compaction rule: text under a quarter of its vector -> a vector of twice the text; under 200 characters a
  plain string.  ASKED: a seeded random-edit guard with the window's observers (done: 2,500 steps, 0 differ),
  12 seeds of 6,000 steps, the memory table (100 MB cut to 10 bytes; 1,000 kept buffers), the cost table.
  Seven rows in `perf-levers-08.t` (3 mechanism, 2 answers, 2 timed relative to perl).  Member 3 waits for s555y.

## 16:32: MAIN-READY-179 = s555y `15e635fc4` (v2-23200): gate 384 / 13,552 PASS, Rosetta 627 NEW 0, everyday 116 twice

- THE ONE-ANSWERER TRAIN IS IN (s555w runtime, s555y compiler; the cheap five of #7810 all done).  Closed with
  rows: #7303 #7812 #7818 #3720 #7876 #7878 #7527 #7651 #7857 #7810.  Triage: 2 ordinary silent wrongs (#7562
  #7563, both the test layer = the owner's Test::More decision) + 184 rare.  Stay open, rare: #7870-#7875 #7877
  #7879 #7880.
- My probe `scratchpad/p177/y2.pl` (12 lines): main wrong on reduce-in-a-loop, the computed-glob replacement,
  `keys %{ $h{sub} }` vivifying; tree = perl on all.
- NOW THE QUIET WINDOW: s555y's `version` timing (5 min exclusive, on merged main), then THE SOAK (s553q, ~70
  min exclusive) on this tip; then `tools/review-calendar.pl --done soak --session s555`, REMOVE the grace text,
  the version number into the s555y cost flag, archive s555y's worktree and s553q's trees.
- s555j TOLD: s555y is merged, member 3 may start.

## 16:37: THE OWNER (at the keyboard, 16:35): alone on the machine, fill it.  FIVE MORE AGENTS LAUNCHED; THE SOAK MOVES TO THE SESSION'S END

- Picked by ROWS: over all `baselines/*-causes.tsv` the open causes that break the most sample programs
  (script inline in the transcript; re-derive with a count of leading `#N` keys per distribution):
  #6642 x29, #6630 x22, #2610 x16 (decision), #5564 x16, #7433 x10, #7442 x10, #6308 x9 (decision), #6636 x7,
  #5101 x7, #6260 x6, #7405 x5, #6625 x5.  My probe `scratchpad/p177/live.pl`: #6625 #7442 #5564 #6636 live on main.
- **s555k** `a70b7e46cc76a5b14` -- #6642 a Moo class of 15-20 checked attributes exhausts SBCL's heap at compile;
  IDs 7990-8019, v2-23500.
- **s555m** `a35a79d12dd331ff3` -- #6630 the transpile time of one sub is quadratic; emission must stay IDENTICAL;
  IDs 8020-8049, v2-23600.
- **s555o** `a38f0e693f5c57120` -- `use base` / `use parent` with a computed argument (#7442 #6625) and the
  indirect-object call (#6636 #7870 #7871); IDs 8050-8079, v2-23700.
- **s555p** `a20d1b7dbc52e7669` -- regex translation, branch reset #5564, then the cluster by rows, then perlre's
  examples; IDs 8080-8109, v2-23800.
- **s555a** `ae5dff903a694ded5` -- MEASUREMENT: multiplied input through PWC-IN / PWC-FED (the owner's "larger
  data"); IDs 8110-8139; no code.
- Briefs: `s555/s555{k,m,o,p,a}-prompt.md` (generator `scratchpad/briefs/mk-s555kmop.pl`).  NEXT FREE: IDs from
  8140, generation v2-23900.
- RUNNING: s555j (string buffers; told it may send members 1+2 as a first TRAIN-READY), the five above, the round
  s555z.  s553q HOLDS THE SOAK for the session's END (its row is graced); s555y's `version` timing rides in
  that window (`~/pcl-agent-scratch/s555/version-timing/benchrun4.pl`; s555y's worktree KEPT until then).
- STILL FOR THE OWNER: the Test::More shape B (#7671) -- it holds the LAST TWO ordinary silent wrongs.

## 16:46: s555k found TWO causes of #6642 and took in #6883 (the study's decision 5); MY RULING, TO FLAG TO THE OWNER

- (1) #6883: a valued comma tail was emitted twice per nesting level; its fix `p-comma` (one copy).  With it alone
  N = 30 still dies.  (2) every `eval {}` / `local` put its non-local exits INSIDE the big sub; their bodies are
  now local functions called from one runtime frame function.  With both: N = 20 343 -> 63 MB live, N = 45
  compiles and prints perl's output (base dies of heap from N = 30).
- RULED: #6883 KEPT as its OWN commit under the sign-off rule (simpler, not slower) -- it is decision 5 of
  `docs/one-form-design-s553.md` section 9, which the owner had NOT approved: FLAG IT AT THE MERGE; nothing else
  of the study is built.  The lift (2): its first rough cost (10-20 % on an empty eval / local) is over the
  bar -> measured properly, and applied only PAST A SIZE if it is slower; the study's hazards (section 4, 5.3)
  and my list (return / last / goto / wantarray / @_ / caller inside an eval, a `my` assigned inside = the
  study's decision 2: measured, not decided) run against it first.
- s555j: a leak found by my memory question and fixed (1,000 kept rests held 400 MB, now 5 MB; perl 95 MB);
  100 MB cut to 10 bytes peaks at 861 MB (perl 170 MB; 4 bytes a character); members 1+2 come as their own
  TRAIN-READY.  s555a: step 1 (the scaling rules, chosen blind to PCL) runs.

## 16:55: the five new batches' first notes

- **s555m**: the generator's quadratic of #6630 is ALREADY GONE on main (1,000 / 2,000 / 4,000 statements in one
  sub: 10.1 / 17.9 / 36.8 CPU s, the 50-statement twin 9.8 / 19.2 / 42.1; every pass k about 1.0; read as #6741
  #6742 #6720, not bisected).  Left: the 4,000-statement sub ends in the oversize refusal; Perl::Tidy's real
  modules under a sampler (queued); the 22 sample rows may be stale -> re-keyed by its member 3.
- **s555p** `b18b6dec4` + a second commit: branch reset #5564 (70-line table: base 68 differ, tree 2 = error
  wording), #1848 fixed in the same function, #2385 is the same bug.  OVERRULED once: it had followed perlre's
  text against 5.40.3's behaviour on five lines (back-references after a reset, `\g{-1}`, split's field count)
  and listed that in not-supported.md -- now it matches the binary (rule read from regcomp.c; 413 generated
  shapes, 0 differ; 5.40.1 agrees), the listing is gone, ir-spec "10-reset".  Sample leg runs; member 2 next.
- **s555o** `77d065440` member 1 (a computed `use base` / `use parent` list takes the general `use MODULE LIST`
  road; ~75 lines = perl but two rare, #8051 #8052; #8050 `use overload %map` = a Lisp backtrace) and
  `a61a03bbd` member 2 (the indirect-object decision in `_head_word_calls_sub`; 77 more programs in
  runtime-name-hygiene-01.t row 24, 36 output lines wrong on the base; a `require X` above makes X known to the
  parse; #8053 #8054 rare).  Bars owed: 22 sample files, Pl/t, corpus / emission / gate-set, the sweep.
- **s555a**: 364 of 540 rows scalable (300 programs, 512 pairs); 163 not scalable, 13 already differ; step 2 queued.

## 16:59: THE QUEUE HAS SIX SLOTS; the round's CPAN-D on -173; the remaining samples move to the TIP

- `~/pcl-agent-scratch/s513/heavy.sh`: a SIXTH bounded slot, taken only at MemAvailable >= 8.5 GB
  (`HEAVY_SLOT6_MIN_KB`); an exclusive leg locks all six; installed by rename (running legs keep the old file);
  the five-slot script is `heavy.sh.five-slot-s553`; generator `scratchpad/briefs/heavy-slot6.pl`.  WHY: five
  slots full, two tickets waiting, load 5-8 of 16 cores, 9.9 GB available (eight agents, light legs).  IF A
  LEG IS KILLED FOR MEMORY: `cp heavy.sh.five-slot-s553 heavy.sh.new && mv heavy.sh.new heavy.sh`.
- **s555z CPAN-D on -173: 60 of 94 distributions (last 56), files 266 of 372 (259)**; 1 FIXED row attributed
  (Mojolicious-Plugin-Authorization = s555h); #7268's reproducer equals perl (CLOSE at ROUND-READY); 3 NEW
  (2 TIMEOUTs, one elapsed-seconds test name) re-run alone.  A CPAN sample is ~2 h with its warm-up: six left
  = 12 h of one slot -> TOLD: the remaining samples run on MAIN'S TIP (-179), in TWO lanes with their own
  confined dirs; board / companion / CPAN-D stay as measured on -173.
- s555a: the measurement runs (warm start-up 0.07 s a program; output identical so far).

## 17:25: the five batches, second notes

- **s555k** (on main `95230470d`; #6883 ONE commit at the bottom of its stack): N = 45 in 8.1 s / 207 MB, N = 100
  in 14.4 s, equal to perl; real Moo classes of 20 and 40 attributes = perl.  `eval {}` grows fastest, then
  `local`; `local @_` linear.  The lift applies past 16 eval / local scopes (fact `:outline-exits`; a RUN form
  past 16 is wrapped in `(p-outline-exits FORM)`: anonymous subs and a file's top level too): the anonymous
  twin N = 30 / 45 was REFUSED on the base, runs on the tree (the 64k cap is reached at N = 60); a file of 50
  `eval {}` blocks 1.9 s / 230 MB -> 1.1 / 35.  Cost with EVERY body lifted: eval 0.94-1.00 of base, a bare
  `local` 1.13 (why the threshold).  Comma tails 0.96-1.00 (noise 1.00-1.06).  Hazards: the study's 27 programs
  + mine, every body lifted = the base line for line; base differences not the lift's: #5798, ns-caller-fidelity,
  #7990 (`goto &sub` out of a `local` scope, new, rare).  NOT RUN YET: guard rows, bars, sweep, dist rows.
- **s555m** `c3cd26c60`: the pass left in real files = `_rename_captured_file_lexicals` (85 % of Formatter's
  590 CPU s: every promoted lexical re-walks the tokens after its declaration); one token index per segment +
  refs grouped by name; two guard rows in parser2-02.t.  HtmlWriter byte-identical; Tidy re-run queued.
- **s555o**: 13 of the 22 keyed sample files equal perl; four get a warm re-run.
- **s555p** `eaa68f28e` (v2-23800): members 1-3 + records; #8080 (`\NNN` in an s/// replacement read as group
  N; emission) fixed, #8081 filed; 265 perlre lines, 11 differ (recorded or blessed).  Its first sample leg ran
  nothing (`--jobs 2` on a confined run); bars queued.

## 17:41: s555j members 1+2 on LOCAL main (cherry-picked: its worktree is dirty with member 3), gate 180 runs; #8110 found by s555a

- s555j `04ea0c5af` = main's code (verified byte for byte), v2-23400.  80k: front consume 7.72 -> 0.019 s, 4-arg
  substr 5.18 -> 0.013, lvalue 5.28 -> 0.016, bytes 4.50 -> 0.008; vec sieve 40k 2.71 -> 0.011; k 0.90-1.01.
  12 seeds x 6,000 random edits = perl.  My probe `scratchpad/p177/j3.pl` (15 lines): perl = main = tree.
  Sweep 18,851 0 new; everyday 115 on the final code (Math-BigInt-BigFloat TIMEOUT; passes alone) -> READ MY
  GATE'S EVERYDAY.  COST (loaded box): `substr` on SHORT strings under `use bytes` 1.12x / 1.18x (asked for the
  cause; else a cost-flag line); 100 MB cut to 10 bytes peaks 854 MB (perl 170; the base cannot).  AT THE BUMP:
  close #6780 #6591 (`scratchpad/briefs/close180.pl`; no rows keyed), the cost flag.
- **#8110 (s555a's find, ORDINARY by size): `my $s = ''; $s .= 'ab' for 1 .. $n; return $s` is QUADRATIC**
  (160k: 20.5 s, perl 0.02) -- one escaping use (return, push, a copy, a hash key, an argument) withholds the
  str-buffer verdict (`%STRBUF_USE` in Pl/VarAnnotator.pm).  GIVEN TO s555j as member 3 (with #7961) AHEAD of
  #6950 (now member 4): snapshot at a by-value escape, the alias classes keep excluding; v2-23900 for member 3,
  v2-24000 reserved for #6950 if it merges apart.  NEXT FREE GENERATION: v2-24100.
- s555a: 438 of 512 pairs measured: worse exponent 5, ratio > 20: 3, heap exhausted 3, OUTPUT DIFFERS ONLY AT A
  LARGER SIZE 26 pairs ("most are already listed divergences" -- its reduction is owed in the report).
- s555p's emission leg: corpus-diff IDENTICAL (111), emission-ab IDENTICAL (64 lib files), ir-conform 337 / 0,
  host-leak 31; closed sets ON THE TIP: 9,791 of 10,796, NEW 0 (two `places` cells FIXED: whose, it checks).
- s555z on the tip: PWC-A 458 of 472 (2 NEW TIMEOUTs, challenge 044: ~6,500 string evals each, at the 60 s
  limit; re-run alone), PWC-IN 237, PWC-FED 290 (no movers).  #7267 #7268 said fixed: VERIFY #7267's batch label
  before closing.

## 17:58: MAIN-READY-180 = s555j members 1-2, code `c460048dc` (v2-23400): gate 384 / 13,560 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed (no rows keyed): #6780 #6591.  Cost flag: REFERENCE "The cost flags", the s555j line.  Triage: 2 ordinary
  silent wrongs (#7562 #7563) + 189 rare.
- s555j's worktree STAYS (members 3-4: #8110 #7961 #6950 as ONE merge, v2-23900).  Its design for #8110: the name
  is BOXED when appended in a loop it is declared outside of and its uses withhold the str-buffer verdict (rule
  `_strbuf_wants_box`); 184 lines = perl; 160k appends 0.007-0.021 s.  NOT ACCEPTED YET: a builder of 3-40 short
  pieces is 1.26-1.38x slower -> asked: the split box / buffer, then a buffer installed LAZILY past a size T.
- #8110's task file exists now (s555a wrote it at my word).

## 18:00: pushed MAIN-READY-180 (`41d203ec7`); CI green through the -179 push; a label used twice

- **THE LABEL s555k WAS USED TWICE** this session: the morning batch (MAIN-READY-173, v2-22500: #7421 #7422 #7423)
  and the afternoon batch (#6642, the large generated sub; v2-23500, IDs 7990-8019).  Records name the second one
  "s555k (the afternoon batch)" at its merge; the round's "fixed by s555k (-173)" for #7267 means the MORNING one
  and is RIGHT (my probe `scratchpad/p180/t.pl`: #7267's and #7268's shapes equal perl on main).  Both tasks close
  at ROUND-READY, when the round's baseline edits bring their rows off main (CLOSE-WITH-ROWS).
- Box at 18:00: six slots held, 2 tickets waiting, load 11-13, 10.5 GB available: full by the queue, not by memory.

## 18:30: s555v LAUNCHED (the fixer of s555a's finds); s555a's lists; s555j's short-builder cost found

- **s555v** (agent `a453e18ac7d67a0e3`, brief `s555/s555v-prompt.md`, generator `scratchpad/briefs/mk-s555v.pl`;
  v2-24100, IDs 8140-8169): member 1 #8114 (a `map` in VOID context keeps every value: my probe on main, 5,000
  elements of 10 characters = 750 MB peak), member 2 the same question at the other list-building sites, member 3
  #8113 #8112 + the rows I SEND IT from s555a's Part 4.  NEXT FREE: IDs 8170, generation v2-24200.
- s555a (all 512 pairs measured; larger sizes + repeats + documents left): 5 programs PCL does not finish, 6 worse
  exponents, 4 ratios > 20, 26 outputs that differ ONLY at a larger size: ns-integers-unbounded 13,
  ns-number-flag 5 (3 programs, 3 authors), ns-regex-code-blocks 4, ns-deep-recursion 2, #8111 1, #8112 1.
  Filed #8110-#8114.  TO THE OWNER: the 13 and the 5 are LISTED differences that now have a measured frequency.
- s555j members 3+4 (ONE merge, v2-23900): the short builder's cost was the boxed `.=`'s untyped concatenate +
  full box-set, now one typed function (2-character pieces: 1.26-1.39 -> 0.82-1.03 of main); 20-character
  pieces at the threshold still 1.16-1.56: T = 200 / 300 / 400 re-measured, I RULE on its final table.  The
  short `use bytes` cost of -180 is FIXED in that merge (0.92 / 0.87 / 0.81 of main): REMOVE "the cause is asked"
  from the -180 cost flag then.  Math-BigInt-BigFloat's first run = 80 CPU s on both sides (#5127 noted).
- s555m: members 1-4 on main's tip, emission IDENTICAL (corpus 111, lib 71, + 281 modules and 716 scripts SAME);
  Formatter 590 -> 129 CPU s; modules -18 % CPU.  Its own bug (four files emitted nothing: a flattened package
  block not in the new index) was caught by corpus-diff: PROBE flattened / nested package blocks before merging.

## 18:33: s555aa LAUNCHED (#5101, compile-phase code writes no location)

- **s555aa** (agent `a5b8bb781e43c861e`, brief `s555/s555aa-prompt.md`, generator `scratchpad/briefs/mk-s555aa.pl`;
  v2-24200, IDs 8170-8199).  Why now: s555p's 18 re-run sample files -- 14 (the UTF2 files) reach #5101 behind the
  regex fixes, with the 8 rows on main it is ~22 rows, and two of them are MODULE-MISSING (an import that
  computes a directory from `(caller)[1]`: lib::relative, Dir::Self).  AT ITS MERGE: the CLAUDE.md known-limits
  sentence on `caller` (#5101) changes; the 14 files' list is in s555p's branch until s555p merges.
  NEXT FREE: IDs 8200, generation v2-24300.
- s555p: rebased on -180 (`b9b45e0a8`), v2-23800; samples: 1 file identical (its row left), 17 reach a recorded
  second cause (#5101 x14, #2092 x1, ns-regex-code-blocks x2); no row keyed on #5564 #6978 #7241 any more; bars on
  the rebased tree running (everyday + prove, companion, sweep).
- TEN agents now: s555j s555k(afternoon) s555m s555o s555p s555a s555v s555aa, the round s555z, s553q (holds the soak).

## 18:35: A REGRESSION ON MAIN (#7740, found by the round's CPAN-R on -179) -- s555ab LAUNCHED, FIRST IN THE TRAIN

- `sub name { shift->{name} ||= "x" }` (the lazy accessor), `shift->[0] //= V`, `(pop @s)->{d} ||= V` DIE
  "Modification of a read-only value attempted" on main since MAIN-READY-178; on -176 they returned the value and
  silently stored NOTHING (so: never right; s555w's #7070 made a lost store loud).  Cause as read by the round:
  `p-or-assign` / `p-and-assign` / `p-//=` evaluate a deref place twice (`shift` runs twice); #1351 = the same
  hole for the key.  MY PROBE `scratchpad/p180/ro.pl` (8 lines, perl's answers in `ro.perl`): main dies at line 3.
- **s555ab** (agent `a6e25d28c67c4788c`, brief `s555/s555ab-prompt.md`, generator `scratchpad/briefs/mk-s555ab.pl`;
  v2-24300, IDs 8200-8229): member 1 = the fix, reported ALONE as `MEMBER 1 READY` and merged AHEAD of every
  other batch; member 2 = why no instrument caught it + the neighbours by the same mistake (a place evaluated
  twice).  NEXT FREE: IDs 8230, generation v2-24400.
- The round on -179: CPAN-R 109 of 135 (last 110), files 367 of 426 (368): the one lost file is this regression;
  4 NEW TIMEOUTs + 4 Latin2 files re-run alone; PWC-A's 2 TIMEOUTs equal perl alone (no regression: 460).
- ELEVEN agents: s555j s555k(afternoon) s555m s555o s555p s555a s555v s555aa s555ab, the round s555z, s553q.

## 19:00: interim states (nothing merged since -180)

- **s555k (afternoon)** on -180, v2-23500: 28 of the 29 #6642 files + #6760's String-Sections file equal perl WARM
  (29 rows out by edit); cold + loaded box: first files of a distribution can still TIMEOUT.  Open: File-ChangeNotify
  all.t and #5518's file (heap -> TIMEOUT; re-run at 240 s); Template-Alloy #6372 a different cause.  #7992 = past
  the 64k cap (cap lifted for the measurement only): N = 200 anonymous constructor 386 MB, = perl -> a FOLLOW-UP
  (the refusal may go where the lift applies), not this merge.  Bars queued (two sweeps: as is, every body lifted).
- **s555m** on main's tip: prove 137 files PASS; its 22 #6630 rows did NOT go green -- re-keyed (TIMEOUT kept): a cold
  Formatter load 129 s (was 590) > 60 s; warm: Getopt-Euclid x20 stops at Encode::Guess, zxcvbn at #2610.  #8021:
  Encode::Guess loads with %INC set but then `Encode::is_utf8` always 1 (#1389 = AN OWNER DECISION) makes
  guess_encoding say utf8 for everything: NOT handed out.  #8020 residual (rare).
- **s555o**: bars clean; told: after the rebase onto -180 ONE short leg only (no second sweep), then TRAIN-READY.
- **s555j** members 3+4: RULED T = 200, the 200-220 band (1.5x-1.64x, ~290 ns once) = ONE cost-flag line; the row
  100 x 2 characters = 1.29 at every T is UNEXPLAINED: owed before TRAIN-READY.  s555a's 16 programs: flat.
- **s555v** WIP `e7678baa7`: #8114 20,000 appends 831 MB death -> 0.55 s / 54 MB; also took scalar sort (#5706),
  unary + context, the eval BLOCK's context (#5750 #5798).  TOLD: one commit per fix (a-d), a table each, the
  eval-block one LAST and rebased over s555k's lifted eval bodies.
- **s555z** on -179: CPAN-R 109 of 135 (the one new row = #7740), CPAN-R2 95 of 127 (last 93), 0 NEW; #6983's
  reproducer equals perl: closes with #7267 #7268 at ROUND-READY.  Running CPAN-R3, CPAN-D2; left CPAN-X, CPAN-X2.

## 19:48: s555ab member 1 on LOCAL main (`8e5214bf0`, v2-24300), gate 181 runs; s555o TRAIN-READY, rebasing; THE GENERATION RULE

- **THE GENERATION RULE I GOT WRONG ONCE (COMMON.md line 9): at its FINAL REBASE a batch renumbers ABOVE main's
  current string if main moved past its reserved one.**  Main is v2-24300 (s555ab took the highest reserved number
  and merged first).  Now: s555o = **v2-24310** (I first told it to keep v2-23700: corrected), s555j members 3+4 =
  **v2-24350**, s555ab member 2 = v2-24400.  Every later batch (s555p 23800, s555k 23500, s555v 24100, s555aa
  24200 reserved) renumbers above main's string AT ITS REBASE: I name the number then (next: 24450, 24500, ...).
- s555ab member 1: `%p-elem-place-form` is the ONE place form of `||= &&= //=`, every `OP=`, `++ / --`; table
  2,888 lines; guard `Pl/t/autoviv-02.t` 19-21; sweep 18,851 = main; my probes `scratchpad/p180/ro.pl ro2.pl`
  equal perl except #1542 (member 2); my quick timing `p180/t.pl`: nothing slower, several faster.  Filed by it:
  #8200 #8203 #8206 #8207 #8210 (tied assign value: silent, rare) #8211.  AT THE BUMP: close #7740 #1351
  (`scratchpad/briefs/close181.pl`), cost flag = "none measured slower" + member 2's 5-round table.
- s555o `bdfa058cd` (pre-rebase): #7442 #6625 #6636 #7870 #7871 fixed; 15 rows out, 7 re-keyed; sweep 18,851;
  emission identical in both comparisons.  My probe `scratchpad/p181/o.pl`: six computed parents = perl (main
  fails all); ONE loud leftover = an ALL-CAPITALS method word + a class never named in a literal require / use
  (#8056 filed; a follow-up commit if the condition protects nothing).
- s555j members 3+4: the 100 x 2 row = a constant ~15 ns per boxed append (1.04-1.20 at 60-200 characters);
  the T = 0 `chop` death FIXED (the bound is the runtime global `**p-strbuf-min**`; two guard rows in
  loop-modifier-01.t); rebased on `8e5214bf0`; ALL bars running again (its earlier sweep was stopped).
- s555aa: members 1 + 3 committed (`cb613abec`): probe 15 -> 67 of 74 lines; also #1360 #4942 #2109(e) #7700;
  filed #8170 (a die in END exits 0) #8171 #8172; bars queued.

## 20:00: MAIN-READY-181 = s555ab member 1, code `8e5214bf0` (v2-24300): gate 384 / 13,563 PASS, Rosetta 627 NEW 0, everyday 116 twice; s555a MERGED (docs)

- Closed: #7740 #1351.  Triage: **4 ordinary silent wrongs** (#7562 #7563; NEW #7993 -- a reference assigned to a
  glob that is an ALIAS of another reaches the alias only, filed by the afternoon s555k; NEW #8200 -- `for
  (OBJ->m->{k}) { $_ = ... }` aliases a copy, filed by s555ab) + 201 rare.  BOTH NEED A FIXER: #8200 -> s555ab
  member 2 if it is the same place; #7993 -> the afternoon s555k after its report, or a new batch.
- s555a `25036d7d3` cherry-picked (docs/scaling-review-s552.md section 7 = Part 4, DECIDED, session log); its
  description added to REFERENCE "Semantic Deep-Dives" (CLAUDE.md's line is NOT changed: the file is at its limit).
  Its worktree `agent-ae5dff903a694ded5` STAYS until s555j has read its reduced programs (then archive).
  FOLLOW-UPS FROM IT: #5063 (an interpolated s/// pattern re-translated per call) -> s555p after its report;
  #6742 / #5891 (a long operator run reduced in O(N^2)) -> s555m after its report; #5518 (the fixed 1 GB heap: 3 of
  the 7 unfinished programs) = AN OWNER DECISION, I recommend sizing from the machine; ns-integers-unbounded is in
  all four lists, ns-number-flag met by three authors: both LISTED, now with a measured frequency (the owner's).
  The instrument: once per fresh kind-2 draw (section 7.5) -> a calendar row to PROPOSE at the session end.

## 20:02: MAIN-READY-181 PUSHED (`89efe2d80`); s555ac LAUNCHED (the two new ordinary silent wrongs)

- **s555ac** (agent `ae3a94013d4527551`, brief `s555/s555ac-prompt.md`, generator `scratchpad/briefs/mk-s555ac.pl`;
  IDs 8230-8259; generation v2-24450 until I name the final number at its rebase): member 1 #7993 (a reference
  assigned through a glob ALIAS; Text::Template's `_install_hash`), member 2 #8200 (foreach over an element of a
  call aliases a copy; `Pl::Parser::_foreach_alias_rewrite`'s guard).  NEXT FREE: IDs 8260.
- Running: s555j (3-4) s555k(afternoon) s555m s555o (NEXT, v2-24310) s555p s555v s555aa s555ab (member 2) s555ac,
  the round s555z, s553q.  s555a is DONE and merged (its worktree stays for s555j's reads).

## 20:23: s555ac -- both members fixed in its tree (`8700e3373`); A MECHANISM: SBCL's EVAL skips compiler macros at top level (#8235)

- #7993: names aliased by `*A = *B` share a recorded glob body; 112 probe lines, 3 differ (#8230 `local $A` on
  an alias -- also `local $EVAL_ERROR` under `use English`; #8231 a run-time `sub A` under an alias; stash value
  kinds = listed).  #8200: the predicate `%p-element-read-form-p` (runtime; serves foreach / map / grep).
- **TWO MORE ORDINARY SILENT WRONGS it found and fixed: #8236** (the strict marker: `$r->{k}` through a variable
  reference in a foreach list beside an array, or in map / grep, aliased a copy under `use strict`) **and #8235**
  (FIRST RUN ONLY: at file level `map` / `grep` / `undef @h{...}` / `push @l, \(@h{LIST})` missed the element,
  because SBCL's EVAL applies a top-level function call WITHOUT its compiler macro; right on the second run).
  Guards foreach-aliasing-01.t rows 29-36.  The ordinary count is 6 until its merge (#7562 #7563 #7993 #8200
  #8235 #8236).
- ASKED (its member 3): a CENSUS of every `define-compiler-macro` in cl/, SPEED-ONLY or SEMANTIC; every semantic
  one fixed through the one definer `%p-define-rewritten-call`; a guard row with an allow-list; which programs
  take the EVAL road.  TOLD s555v: its new p-map-void / -count / -tail, p-grep-* must not rely on compiler
  macros; every file-level table line run as text AND as fasl.  Memory: reference_cl_ppi_gotchas.md (new section).
- The confined-cache-dir trap hit THREE batches today (a group-writable directory is refused): next session's
  brief frame says `mkdir -m 700`.

## 20:46: the train's order and numbers; interim states

- **ORDER AND GENERATIONS (each renumbers above main at its final rebase):** s555o v2-24310 (rebased, its follow-up
  for #8056 on top, one short leg + the cost timing queued) -> s555ab member 2 **v2-24330** (`fab46a3f1` on
  `s555ab-m2`; a slice assignment evaluates its container once, `$$r++` on a tied referent, #1542; sweep 18,851;
  its timing table queued; rebases when s555o is on main) -> s555j members 3-4 v2-24350 (all bars re-running) ->
  s555ac members 1-3 **v2-24450 final** (`e244f692c`; #7993 #8200 #8235 #8236) -> s555p **v2-24500** (sweep 18,851,
  everyday 116; re/regexp.t on a scratch t/ without the 18 exponential lines; then rebase, no second sweep; then
  #5063 as its own merge) -> s555ac member 4 (`e3f46180a` on `s555ac-m4`: `local` on a glob alias, the English
  shim with glob aliases; provisional v2-24460: I NAME it) -> s555k (afternoon), s555m, s555v, s555aa as they come.
- s555ac's census: 26 compiler macros in cl/pcl-runtime.lisp, 4 SEMANTIC (p-undef p-grep p-map p-refgen-list),
  all behind `%p-define-rewritten-call`; guard `Pl/t/compiler-macro-class-01.t`.  The fault was wrong on EVERY run
  in a string eval, `do FILE`, `pcl -e`; first run only at file level / a BEGIN body.  "Compile the file-level
  forms" measured and REJECTED (1.2 ms a form).  #8230 re-rated ORDINARY (`local $EVAL_ERROR`): its member 4.
  ORDINARY SILENT WRONGS OPEN: 7 (#7562 #7563 #7993 #8200 #8235 #8236 #8230).
- s555v: FIVE commits (a) void / scalar heads [1,274 lines, 26 fixed] (b) scalar sort (c) unary + (d) the eval
  block's context (e) heads that take a sub's caller context (needs d); its six map / grep heads are macros over
  %-functions now; AT ITS REBASE over s555ac: `%p-map-tail` etc. call #'p-map / #'p-grep -> `%p-map-items` /
  `%p-grep-items`, and its names must pass s555ac's compiler-macro guard.
- s555z on -179 / -181: CPAN-R 110 (the #7740 row out again on -181), CPAN-R2 95 of 127, CPAN-R3 98 of 128 (last
  94; 2 NEW re-run alone); CPAN-D2 and CPAN-X running, CPAN-X2 last.

## 21:16: MAIN-READY-182 = s555o's first four commits, code `585025a30` (v2-24310): gate 384 / 13,564 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed (no rows keyed; the three cause files carry only the comment lines of the edit): #7442 #6625 #6636 #7870
  #7871.  Triage: 8 ordinary silent wrongs (six fixed in waiting trees, see the memory line) + 206 rare.
- **s555o's FIFTH commit (#8056, `6ddd5802d` on its branch): NOT merged** -- a name-resolution change no sweep had
  seen; its sweep + gate-set scan (base `585025a30`) are running; then `FIFTH READY`, a small follow-up merge.
  Its worktree `agent-a38f0e693f5c57120` stays until then.
- **s555ab member 2 is TRAIN-READY: `da40980ac`** (branch `s555ab-m2`, v2-24330; #8212 a slice assignment
  evaluates its container once, `$$r++` old value, #1542): NEXT, gate 183.  Its worktree STAYS after the merge
  (the timing table for the quiet window: `heavy.sh s555ab-bench bench $S/out/bench.log $S/bench.pl`,
  $S = its `scratch/s555ab`; ~4 min; times three trees inside the worktree).
- An exclusive ticket (s555ab's timing) blocked the queue 20:44-21:08; it withdrew it itself.  QUIET-WINDOW LIST
  for the session end: the soak (s553q), s555y's `version` timing (`~/pcl-agent-scratch/s555/version-timing/
  benchrun4.pl`), s555ab's table.
- s555m: all bars green, emission identical, one short leg on the tree over s555o (`ca243ee33`), then TRAIN-READY
  (no generation).  s555j 3-4: bars green on `d1d914d30`, rebased over s555o, a short check queued.
- s555aa: lib::relative + Dir::Self equal perl (2 rows out), 9 of the 14 UTF2 files equal perl on the scratch merge
  with s555p (015 017 018 019 021 022 _utf8htm, 109_jperlre, 196_sadahiro, 318_foldcase); 9 TIMEOUTs to re-run at
  900 s; WHOEVER MERGES SECOND of s555p / s555aa removes those nine rows.

## 21:30: A SECOND REGRESSION ON MAIN (#7741, found by the round's CPAN-D2 on -179) -- s555ad LAUNCHED, FIRST IN THE TRAIN; s555ab member 2 on LOCAL main, gate 183 runs

- **#7741: `$h{a} = wrap($h{a})` with `sub wrap { my $orig = shift; sub { $orig->(@_) } }` recurses to "recursion too
  deep"** since MAIN-READY-176 (s555s): right on -173 / -174 / -175, wrong on -176 .. -181; the statement's emission
  is identical, so the runtime: the parameter shares the ELEMENT'S cell.  Underneath: #2575 (a raw parameter shares
  the caller's box when it holds a reference).  MY PROBE `scratchpad/p180/wrap.pl` (7 lines, perl's answers in
  `wrap.perl`): main dies on its first line.
- **s555ad** (agent `a2a4e2e8f98560806`, brief `s555/s555ad-prompt.md`, generator `scratchpad/briefs/mk-s555ad.pl`;
  v2-24340, IDs 8260-8289): the table (perl / -175 / main / tree), the design question -- (a) every `my`-parameter
  takes the VALUE, or (b) copy only when `:captured` (leaves #2575 wrong) -- the COST table decides; guards; why
  nothing caught it.  NEXT FREE: IDs 8290.
- s555ab member 2 = main's head `c50b43d71` (v2-24330): my probe `scratchpad/p180/m2.pl` (8 lines) equals perl on
  the merged tree; three lines were wrong on member 1 (hash slice, ARRAY slice, `&&=` vivification).  AT THE
  BUMP: close #1542 #8212; cost flag unchanged (the timing table is in the quiet-window list); #8209 (three
  generator lines: a place with a side effect in the closed-set `places` table) = a FOLLOW-UP to hand out.
- The round on -179: CPAN-D2 63 of 93 distributions (last 55), files 275 of 364 (233); CPAN-R3's 2 NEW equal
  perl alone; CPAN-X running, CPAN-X2 last.
- I chained "code same?" and the fast-forward with ';' once (rc=1 then ff ran): the difference was the gate's
  two history rows; code equal.  SEPARATE COMMANDS from now on.

## 21:39: THE OWNER APPROVED SHAPE B of the Test::More design (#7671) -- s555ae LAUNCHED; s555ad's fix is in its tree; s555o's fifth commit READY

- **Shape B approved** (the owner, 21:37: a reasonable interim construction; A's slowness is a problem of its own,
  not this decision's).  Recorded: DECIDED (top s555 section), #7671 (DECIDED block), the memory line.  **s555ae**
  (agent `ad4d9dd47614dc346`, brief `s555/s555ae-prompt.md`, generators `scratchpad/briefs/mk-s555ae.pl` +
  `fix-ae.pl`; v2-24700; IDs 8290-8329): the table, the boundary (real `lib/Test/More.pm` etc. over an unexported
  kernel), `cmp_ok` through the operator (#7562), ONE counter beside Test2 (#7563 -- shape C's one piece, taken
  by me as a bug fix), records.  A HARNESS change: **the companion `--all --quick` is MINE, in the quiet window
  before its merge**; its cost bar: warm start 0.12 s.  NEXT FREE: IDs 8330, generation above 24700.
- **s555ad** (#7741): fix = candidate (a), EVERY parameter is a copy (`%p-param-copy` bound the caller's box when
  it held a reference; #7820 of s555s let a sub whose CLOSURE reads @_ take the raw-parameter path); table 82 of
  82 = perl (main 34 wrong, -175 12 wrong); runtime only.  I GRANTED IT `HEAVY_FRONT=1` for its legs; the COST
  table comes first and can still change the choice; it says whether a generation bump is needed at all.
- **s555o FIFTH READY: `6ddd5802d` + docs `f203413ff`** (sweep 18,851, gate-set scan no difference over 638
  files).  `Pl/PExpr.pm` changes -> it is emission for the programs it newly compiles and carries NO generation
  bump: **MERGE IT TOGETHER WITH THE NEXT BATCH THAT BUMPS** (s555j 24350, or s555ad if it bumps): cherry-pick
  both commits onto main just before that batch's rebase.
- s555v renumbered itself to **v2-24600** (five commits on `c50b43d71`, (d) confirmed at its own commit).
  GENERATIONS TAKEN: 24340 ad, 24350 j, 24450 ac-A, 24460 ac-B (provisional), 24500 p, 24600 v, 24700 ae;
  s555k and s555aa ask at their rebase.
- s555m: all bars green, emission identical, NOT READY only for one queued short leg (`s555m-reb`); it ran a few
  probes of 10 s - 3 min outside the queue (reported by itself).

## 21:40: MAIN-READY-183 = s555ab member 2, `c50b43d71` (v2-24330): gate 384 / 13,567 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #1542 #8212.  Triage: 7 ordinary + 206 rare.  The gate's Rosetta record step saw a dirty tree (my brief
  edits) and wrote no history row: added by hand (`c50b43d71`, 627 / 650).  KEEP THE TREE CLEAN WHILE A GATE
  RUNS -- the rule I already had.
- s555ab's worktree `agent-a6e25d28c67c4788c` STAYS for the quiet-window timing table.
- s555ad: fix committed in its tree (`a6f583b2d`), NO generation (a function body); cost leg queued at the front.
  So s555o's fifth commit rides with s555j (24350).
- #7741 is NOT in the triage count as a silent wrong (it dies loudly); the status paragraph does not name it.

## 21:55: gate 184 RUNNING = s555m (`761acc575`, identical emission) + s555o's fifth commit (#8056) + MY generation bump v2-24335

- s555m rebased (rc 0), code equal to its reported sha, fast-forwarded; then cherry-picked `6ddd5802d` + `f203413ff`
  (PExpr + guard equal to the swept tree); then I bumped to **v2-24335** and regenerated the three artifacts
  (they differ from 24330's in the stamp lines only): both remove a refusal, so a cached module could hold the
  old die.  Head `56047f3ad`.  My probe `scratchpad/p181/o5.pl` (six lines) equals perl.
- AT THE BUMP: close #6630 #6801 #2647 (s555m) and #8056 (s555o); archive BOTH worktrees
  (`agent-a35a79d12dd331ff3`, `agent-a38f0e693f5c57120`); s555m's follow-up (#6742 / #5891, or #8020 PPI find).
- **s555ad RULED: (a) merges as it is with a cost flag** (+20 ns per reference / object parameter: methret
  133 -> 154 (perl 138), accessor 127 -> 146 (164), `$o->m($x)` 116 -> 135 (138), sub with a ref 48 -> 71 (100));
  bars leg on `756a0a3e1` since 21:46; NO generation.  Its member 3 = the cut (no copy where the parameter is
  never read or read once by a constant-key element read before any call), a separate merge with its own sweep.
  My suggested class (not captured / referenced / written) was UNSAFE: `sub after { my $o = shift; ch(); $o->{n} }`.

## 22:18: MAIN-READY-184 = s555m + s555o's fifth commit, head `56047f3ad` (v2-24335): gate 384 / 13,581 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #6630 #6801 #2647 #8056 (no rows keyed).  The status paragraph's label is ONE WORD (`-184 = s555m`):
  `status-bump.pl` reads the old label with `\w+`; a label with spaces makes the NEXT bump die "head".
- **The calendar guard went red at this bump: `round-bench` at 8 of 4 merges.**  GRACED for s555 (the bench is
  exclusive; held with the soak for the quiet window).  QUIET-WINDOW LIST now: the bench (base against tip),
  the soak (s553q), s555y's `version` timing, s555ab's table, the companion `--all --quick` for s555ae.
- **s555ad is TRAIN-READY: `756a0a3e1`** (two commits on -183; sweep 18,851, everyday 116 second run, 98 files /
  4,674 rows; no generation): NEXT, gate 185, by cherry-pick (its worktree measures member 3).
- s555ae member 1: the table `tools/closed-set/tap.pl`, 750 cells, 406 wrong on the base (LOUD 208, SILENT 198);
  member 2 written, its first leg queued; warm start of a ten-row program 0.16 s on a loaded box (bar 0.12).
- s555aa: generation v2-24800.  s555p: rebased on `56047f3ad`, v2-24500, `re/regexp.t` 1,685 -> 1,701 ok.
  s555j: tip `b33d8c5f3` (24350), one everyday run read 113 -- its queued leg runs everyday twice with names.

## 22:19: MAIN-READY-184 pushed; gate 185 RUNNING = s555ad (#7741 #2575), head `ad1f49361`, v2-24335 (no bump); s555k TRAIN-READY, told to rebase with v2-24400

- s555ad cherry-picked (`9467a7b4b` `756a0a3e1`); the runtime differs from its reported commit in the generation
  line only.  MY PROBES on the merged tree: `scratchpad/p180/wrap.pl` (7 lines) and `wrap2.pl` (7 lines: #2575's
  form, `$_[0] = 5` reaching a hash and an array element, a chained method, a memoizer over a table, the agent's
  `after` counter-example) all equal perl.  AT THE BUMP: close #7741 #2575; the cost-flag line (+20 ns per
  reference / object parameter; four rows with perl's figures); its worktree STAYS (member 3 = the cut).
- **s555k (afternoon) TRAIN-READY `725cd9036`** on -181 (v2-23500): #6642 (45-attribute constructor 8.1 s / 207 MB;
  base dies from N = 30) + #6883 (`p-comma`; commit `a1ed6cadc`); 30 cause rows out; sweep 18,851 twice (once with
  every body lifted); cost 0.82-1.00, a bare `local` 1.13 only with the lift forced on.  TOLD: rebase onto
  `ad1f49361`, **v2-24400**, one short leg (incl. hazard programs with a reference parameter in a lifted body).
  AT ITS MERGE: close #6642 #6883; FLAG #6883 to the owner; filed #7990 #7991 #7992 (#7993 is s555ac's).
- s555ae: "two texts" = perl names its own Builder.pm path in two die / warn texts: not a difference.  Asked for
  the start-cost split (0.16 s against the 0.12 bar); a saved-core artifact would come as a QUESTION.
- Worktrees of s555m and s555o archived and removed (45 worktree lines left; 193 GB free).

## 22:42: MAIN-READY-185 = s555ad member 1, `ad1f49361` (v2-24335, no bump): gate 384 / 13,587 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #7741 #2575.  Cost flag written (REFERENCE "The cost flags"; +20 ns per reference / object parameter).
  Triage 7 ordinary + 209 rare.  The gate script commits the batches' task files ITSELF before its record steps.
- **s555ac's spin (found by me at 22:19: its "2 minute" timing leg held slot 2 from 20:43, the tree's SBCL at
  99 % CPU for 95 min)** = a quadratic of ITS member 1 (#7993): `for (...) { local *S = *{"Pk::v"}; *S = \$v }`
  -- each ended scope left one more hidden name in the shared glob body.  Fixed + guarded
  (`local-glob-slot-01.t` 11-13, row 13 timed relative to perl); #8241 rare left.  NO bar had run on the broken
  tree.  Merge A tip `7f485eebf` (24450) on `ad1f49361`, legs chained; merge B `6a30b3161` on top.
  LESSON FOR THE BRIEF FRAME: a timing leg bounds every run (`timeout 120`), and I look at a leg that holds
  a slot more than three times its stated length.
- **s555j members 3-4 TRAIN-READY `b33d8c5f3`** (v2-24350, on `56047f3ad`; everyday 115 on its commit:
  Math-BigInt-BigFloat TIMEOUT, CPU equal on tree and main): NEXT, gate 186.  If my gate reads 115: stop and look.
- s555ae: two wider changes ACCEPTED IN PRINCIPLE as separate commits with proofs: (1) `%p-warm-image` before the
  core is saved (the first regex of every program costs 15 ms of native compiles today); (2) PCL's own lib/
  keeps its fasl under `--no-cache` (PROOF REQUIRED: an unbumped compiler edit rebuilds a kept shim; else REFUSED).
- s555v: rebased on `ad1f49361`, five commits end `1d0e9b219`, 24600; #5750 15 of 17 cells, #5706 5 of 6: BOTH
  STAY OPEN at its merge; five `op/grep.t` rows keyed on #1939 count DESTROY calls -> re-key to the ns entry.
- s555k: rebased, v2-24400, short leg queued.

## 22:46: MAIN-READY-185 pushed; gate 186 RUNNING = s555j members 3-4, head `cc0fdfad2` (v2-24350)

- The rebase conflicted in `docs/session-log.md` only (both added a top entry): resolved by ME keeping both
  (j's on top); the code differs from the reported `b33d8c5f3` by exactly s555ad's change.  Stamps 24350, parens ok.
- MY PROBE `scratchpad/p186/b.pl` (9 lines: builders returned at 0 / 1 / 199 / 200 / 201 / 220 / 5000 characters,
  a builder as a hash key, snapshots pushed mid-build, `our` / element / hash-value self-appends, copy + chop +
  reverse + vec, `s/^...//` + 4-arg-style substr write on a buffer, chop of an empty buffer, a 400,000-append
  builder returned + a pushed one + 100,000 `our` self-appends): equals perl on the merged tree in 0.05 s
  (perl 0.07 s); THE TREE BEFORE (member 1 of s555ab) takes 90.7 s for the same answers.
- AT THE BUMP: close #8110 #7961 #6950; REPLACE the -180 cost-flag sentence of s555j ("the cause is asked of the
  batch's second merge") with: short `use bytes` 1.07x mix / 1.12x length / 0.94x substr; ADD the builder line
  (200-220 characters 1.5-1.64x = about 290 ns once; about 15 ns per boxed append from 60 to 200 characters;
  one-piece builders 165 -> 180 ns; 40 x 20 characters 0.48x); archive its worktree; s555a's worktree may go too.

## 22:54: THE OWNER'S RULE FOR SBCL WORKAROUNDS (to record in DECIDED + memory + one-form-design section 9 AFTER gate 186)

- The owner asked about the plan for SBCL's memory blow-up and whether the upstream fix is near.  FACTS given:
  Launchpad 2190994 (the `compile-file` retention) is fixed on master since 2026-12-07, in no release through
  2.6.11 (2026-11-29); SBCL releases at each month's end, so 2.6.12 is due in days (the news page does not list it
  yet, checked 22:5x); PCL's workaround `%p-drop-dx-constant-keys` stays until the FLOOR has it; s554c's table: a
  newer SBCL alone does not cure the cliffs.
- **THE RULE (paraphrased): a PCL-side answer to an SBCL weakness must EITHER leave the generated code looking
  good (at least similar to what is compiled otherwise) OR be easy to reverse with a transpiler flag when SBCL is
  fixed.**  Applied: `p-comma` (#6883) = the first kind; s555k's lift (`p-outline-exits`) = the second kind, must be
  a NAMED `PCL_OPT` entry (s555k told, one more short leg); `p-chain` (design decision 4: `PCL_OPT=-split-forms`)
  already is; `%p-drop-dx-constant-keys` and the five devices of the design's section 1 (the promotion, the
  split retry, the two refusals, the cheap policy, the inlining cap): CHECK each for a switch -- a follow-up.
- PROPOSE at session end: a calendar `event` row "a new SBCL release: re-run s554c's cells table
  (`~/pcl-agent-scratch/s554/sbclcells/`) with the workaround flags off".
- STILL FOR THE OWNER: #5518 (heap sized from the machine) and the `p-chain` decisions; nothing approved.

## 23:08: MAIN-READY-186 = s555j members 3-4, `cc0fdfad2` (v2-24350): gate 384 / 13,595 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #8110 #7961 #6950.  Cost flags: the builder line added, the -180 `use bytes` sentence replaced by the
  re-measured numbers.  Triage 7 ordinary + 211 rare.
- THE OWNER'S SBCL RULE recorded: DECIDED (top), memory `feedback_sbcl_workarounds_reversible`.  The owner then
  asked whether fixes are coming for the OTHER workarounds: only the retention has one; the growth is treated
  as permanent -> those need no switch.  s555k made its lift the named entry `outline-exits` (`dfe3d5823`),
  rebased on `52cc3d085`, last short leg running.
- s555aa: 20 of 21 sample files equal perl (900 s limit), 14 of 14 UTF2 on the scratch merge; a board leg added
  (12 Moo rows keyed #1360 + nine files keyed ns-caller-fidelity) before the companion.
- The round: CPAN-X 74 of 100 (files 214 of 253) on -179; #7742 filed (loud, rare: `COND ? $h{a} = 1 : $h{b} = 1`
  dies since -178; a silent lost store before) -- for the next batch on assignment places, with #8209.
- NEXT IN THE TRAIN as they report: s555k (24400), s555ac A (24450) + B, s555p (24500), s555v (24600),
  s555ae (24700), s555aa (24800), s555ad member 3.  s555j's and s555a's worktrees: archive now.

## 23:10: CI RED ON THE -184 PUSH, green on -183 and -185: one flaky row, filed #8330

- `Pl/t/signals-01.t` row 17 (a reaping CHLD handler): PCL printed "reaped by handler: no" on the runner.  -184's
  changes do not touch signals; -185 is green on the same row.  My probe at load 16: fork + exit + wait 0.02 s,
  a CHLD interrupts `sleep 5` after 0.026 s -- so a slow child would need a 50-fold slowdown; the other reading
  is a LOST or LATE CHLD (the relay after `system`).  #8330 carries the discriminating measurement (2,000 runs
  under load, with and without the `system` line).  I merged -185 and -186 BEFORE reading -184's run: the rule
  (read CI before the next merge) was not kept; the train moved faster than the runner (about 12 min a run).
- MAIN-READY-186 pushed; its CI run in progress.  NEXT FREE task ID: 8331.
- s555j's worktree agent-a59ad444447b91394: scratch ARCHIVED, the worktree itself is LOCKED by its agent process (remove rc 128): retry at session end.  s555a's: see the line above in the log.

## 23:56: gate 187 RUNNING = s555k (afternoon), `dabf04dc5` fast-forwarded (v2-24400); s555p TRAIN-READY `e652fc7ed` (v2-24500, on -186)

- CI green on the -186 push (read before this merge).
- MY PROBE `scratchpad/p187/k.pl`: a Moo class of 40 attributes with `isa` checks and defaults, a failing check,
  a comma list as a sub's value in list and scalar context, a sub of 20 `eval {}` + a `local`: equals perl on the
  merged tree (cold first run 45 s at load 12, peak 217 MB); THE TREE BEFORE dies after 55 s at 1,069 MB;
  `PCL_OPT=-outline-exits` dies the same way = the switch gives the old code back.
- s555k's report: lift = NAMED ENTRY `outline-exits` (kept under `none` through %NOT_OFF_BY_NONE: without it a
  default-running program can exhaust the heap at compile); A/B on a 20-eval sub 8,355 vs 8,326 bytes; `p-comma`:
  all 14 comma movers SHORTER.  Filed #7994 (silent, rare: `$x . g()` reads $x before g() changes it), #7990-#7992.
- AT THE BUMP: close #6883 ONLY.  **#6642 STAYS OPEN until s555k's Beam-Emitter leg reports** (the round keys
  CPAN-D2 `method-modifiers.t` on it: 1 heap death in 8 on -185; the leg compares peaks on tree / main / lift off).
  CLAUDE.md line 227 + REFERENCE line 230: `outline-exits` joins "line-track and fh-scope-close stay"
  (CLAUDE.md is at its size limit: shorten elsewhere).  FLAG #6883 to the owner as taken (already told twice).
  Cost flag: none measured for ordinary code (0.82-1.00); the lift applies above 16 scopes; forced on, a bare
  `local` 1.13x (about 5 ns).  Tell s555v + s555ac + s555ae + s555aa that main moved (24400).
- s555p: closes #5564 #2385 #1848 #6978 #7241 #8080 at its merge; `re/regexp.t` 1,685 -> 1,701; one unexplained
  ir-conform 336 / 1 on an older base (four reruns + the final tree 337 / 0).  NEXT after 187: rebase it over k
  MYSELF if the conflicts are only the generation line / artifacts / records (regenerate the three artifacts at
  24500), else ask it.  Then its #5063 follow-up.

## 00:02: THE OWNER: NO NEW BATCHES FOR NOW (the quiet-window runs stay)

- No new agent is launched until the owner says otherwise (a word for THIS session).  Running batches go on to
  their merges; the quiet-window runs at the end stay (bench, soak, s555y's `version` timing, s555ab's table,
  the companion `--all --quick` for s555ae).  HELD, not started: s555p's #5063 follow-up (tell it at its merge),
  s555m's follow-up (#6742 / #8020), a batch for #7742 + #8209 (assignment places), #8330's measurement.
- THE OWNER NARROWED THE SBCL RULE: the flag is for UGLY code emitted because of a TEMPORARY SBCL bug.  The
  Moo lift is neither (the emission differs by one fact `:outline-exits t`, 29 bytes; the weakness is permanent):
  I over-applied the rule; the switch stays by the project's own convention (every optimization is a named
  entry).  REWRITE the DECIDED section and `feedback_sbcl_workarounds_reversible` after gate 187: only
  `%p-drop-dx-constant-keys` (Launchpad 2190994, due 2.6.12) is of the rule's kind today.
- s555ae RULED: NO fifth artifact; first Test::More run of an empty cache 8.2 s (main 1.4 s) -> a cost-flag line
  at its merge; the installer warms the cache (its own commit); cold gate fine (65 files -j8 467 s vs 474 s).

## 00:15 (12-26): MAIN-READY-187 = s555k (afternoon), `dabf04dc5` (v2-24400): gate 384 / 13,612 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #6883 (FLAGGED to the owner as taken under the sign-off rule); **#6642 merged and OPEN** on the round's
  Beam-Emitter row (leg `s555k-beam` running).  Cost flag written; `outline-exits` added to the always-on list
  in CLAUDE.md + REFERENCE.  Triage 7 ordinary + 212 rare.
- The SBCL rule REWRITTEN as the owner narrowed it (DECIDED top section, the memory note): ugly code for a
  temporary SBCL bug; one device of that kind today.
- **NO NEW BATCHES (the owner).**  IN FLIGHT: s555ac (A 24450, B), s555p (TRAIN-READY `e652fc7ed`, 24500: NEXT),
  s555v (24600, waits for s555ac A), s555aa (24800), s555ae (24700), s555ad member 3, the round, s553q.
- s555v: (d) needs no edit over s555k (scratch rebase onto `c670272cf`, 285 table rows: 2 differ, both on main).

## 00:17: MAIN-READY-187 pushed; gate 188 RUNNING = s555p, rebased by ME (`14addbbf4`, v2-24500)

- The rebase conflicted only in the generation commit: I took the batch's line (24500), main's artifacts, and
  REGENERATED the three artifacts in its worktree (they differ from main's in the stamp lines only = identical
  emission, confirmed a second way); the code differs from the reported `e652fc7ed` by s555k's change exactly.
- MY PROBES `scratchpad/p188/r.pl` r2.pl r3.pl r4.pl: branch reset (numbering, `%+`, `split`, `(?(1)..)`, /g), `\1`
  / `\101` / `\012` / `\10` in a replacement, group openers inside a bracket class: equal perl on the merged
  tree; the tree before dies on the first branch reset.  TWO differences that are NOT the batch's (same before):
  `$1` in a list is an alias (#5641, known), and **#8331 FILED (silent, rare): `s/(a)(b)/$2\x{31}/` gives ""
  (read as `$21`); a string and a pattern are right.**  NEXT FREE task ID 8332.
- AT THE BUMP: close #5564 #2385 #1848 #6978 #7241 #8080; TELL s555p NOT to start #5063 (no new work: the owner);
  note its one unexplained ir-conform 336 / 1; the 14 UTF2 rows it re-keyed to #5101 leave with s555aa.
- s555aa: its cost leg was VOID (runpcl is `--no-cache`, a broken sort): re-run as two legs through `./pcl`;
  7 sample rows settled (6 left, 1 re-keyed #6502), the 8th is a board row (Moo isa-interfere.t), leg queued.
- The round: CPAN-X2's eleven timed-out files re-run alone.

## 00:53 (12-26): MAIN-READY-188 = s555p (the regex batch), `14addbbf4` (v2-24500): gate 384 / 13,617 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #5564 #2385 #1848 #6978 #7241 #8080.  Triage 7 ordinary + 210 rare.  CI of the -187 push: green.
- **THE OWNER (00:3x): GO AHEAD with sizing the heap from the machine (#5518).**  I read it as covering ONE batch,
  s555af (`s555/s555af-prompt.md`; task IDs 8340-8359; no generation expected, v2-24900 reserved); the hold on
  every other new batch STAYS.  The design and my start-cost table are in #5518's APPROVED block: only the driver
  `pcl` gets the machine's size, capped by a written start-cost bound; its core is built at that size.
- **THE QUEUE JAMMED AGAIN 00:05-00:31** (five slots empty): s555ac queued its sweep with the sweep script as the
  command; heavy.sh greps argument FILES for `run-perl-suite.pl`, the sweep script names it once -> EXCLUSIVE.
  Fixed by the agent (`HEAVY_BOUNDED=1`).  BRIEF FRAME from now on: a sweep leg carries `HEAVY_BOUNDED=1`.
- s555ac: A = `6f031afda` (v2-24550, on `14addbbf4`), its final sweep running; B = `5e47e6a5a` (v2-24560).
- s555aa: the 12 Moo board rows are NOT #1360 / #5101: an anonymous sub gets a frame only when its body needs
  one (re-keyed #233 with the measurement).  **QUESTION FOR THE OWNER, told at 00:47, nothing done: a frame for
  every anonymous sub (+3.5 ns on a 28 ns call, s539d) -- both Moo files pass whole with it.**
- The round: samples and records done, its full gate running.

## 00:59: s555af LAUNCHED (the heap, #5518); its first QUESTION ruled: RULE 5

- MAIN-READY-188 pushed (`8815bc1b3`); s555p's worktree archived; s555v holds (tip `56906fc82`); s555ae 14 of 40
  board files run (10 identical, 3 time-of-day, 1 moved to what it believes is perl's multi-line diag form).
- **s555af's finding: SBCL sets the nursery to 5 % of the dynamic space at start** (coreparse.c gc_allocate_ptes):
  51 MB at 1 GB, 661 MB at this box's 13.2 GB -- a garbage-only program +63 % cpu and +665 MB RSS; my brief's
  hello table could not see it.  RULED: RULE 5 = a driver start that carries a heap size runs with today's
  collector parameters (the global AND the per-generation thresholds, from one named constant), for a machine
  size and for the variable alike; proof = the same PCL_GC_LOG collection sequence at 1 GB and at the machine's
  size; the cap's bound gains a garbage row and a keeping row (5 % cpu, +20 MB).
- Its second finding: the 48 MB / 30 ms start step is the card table's width (every code object patched when
  the heap needs more card bits than the core was saved with), not relocation; rule 3 stands.

## 01:02 (12-26): THE ROUND s555z MERGED (`ca96a93bc`, baselines + docs; its full gate 384 / 13,617 PASS before a records-only rebase)

- Measured on -173 (sweep, companion, board, closed sets, CPAN-D) and -179 (the nine other samples); numbers in
  CLAUDE.md "Test Status" + STATUS.  Board 745 / 138 / 17 / 67, 113,285 ok / 1,120 not ok; companion quick
  151 / 95 / 227, full 152 / 95 / 230; closed sets 8,651 of 9,567.
- `--done` run for round-board, round-companion-quick, round-companion-full (commit 0862bb6c9).  THE FOURTEEN
  s555 GRACES STAY (clearing them turns the guard red: the round measured -173 / -179 and main is at -188):
  **THE NEXT ROUND IS DUE AT THE START OF s556** -- decide those rows before s556's first commit.
- Closed on the round's evidence: #7268 #7267 #6983; #6642 (s555k's eight-run Beam-Emitter leg: peak 604 -> 105 MB).
- OPEN from the round, HELD by the owner's no-new-batches: **#7742** (loud, rare, a regression since -178:
  `COND ? $h{a} = 1 : $h{b} = 1` dies when COND is true), #7743 (`use DateTime` 14 s warm: 57 string-eval'd
  checkers at every load), `re/speed.t` a scaling suspect with no task; 224 companion rows keyed on 15 closed
  tasks (#5163, as before).  Its timeout table: `~/pcl-agent-scratch/s555/round10/timeouts.tsv` (115 files).

## 01:12: gate 189 RUNNING = s555ac merge A (`ddc24c547`, v2-24550: #7993 #8200 #8236 #8235), fast-forwarded on `77c934704`

- Its bars (on `6f031afda`, code identical): sweep TOTAL 18,851, 0 new / 0 fixed, drops 5; targeted 260 files /
  10,545 PASS; emission identical (111 + 64 lib); ir-conform 337 / 0; host-leak 31; everyday 116.
- MY PROBES `scratchpad/p189/a.pl` (13 lines) and b.pl (10 lines): the merged tree equals perl on all 23; the
  tree before (-183) is wrong on 9 (glob alias of a hash / scalar, the loop of aliases; foreach / map / grep
  over an element whose container is a call or under strict).  Five lines of b.pl the base also passes (file
  level `map` / `undef @h{..}` / `\(@h{..})` under runpcl): NOT reached by my probe; the batch's guard rows hold them.
- OWED BEFORE #7993 CLOSES: the agent's one-file run of cpand Software-Policy-CodeOfConduct 01-basic.t (the round
  re-keyed that row to #7993); if it equals perl the row leaves in a follow-up commit, else re-key.
- AFTER 189: give s555v its word (rebase over A, reconcile `%p-map-tail` -> `%p-map-items`, one sweep
  HEAVY_BOUNDED=1); s555ae its word after v?  (ae and v touch different layers: give BOTH their word at once,
  each rebases over what is on main and renumbers above it; the later one rebases once more.)
- s555aa: final rebase done on `77c934704` (v2-24800), companion leg running, then bars, then sweep; no cost
  flag (noise: cold under ~25 %, warm under ~7 %).  CI of the -188 pushes still running at 01:20.

## 01:19: s555af members 1-2 committed (`d68582de2`, `276b81c9a`); THE CAP RULED 16,384 MB; s555v rebased over A

- s555af start table (median of 15, vs 1,024 MB): core saved at 1 GB started at 13 / 16 GB +25 ms / +63 MB; core
  saved at its own size: 8 GB +5.2 ms / +10.6 MB, 16 GB +8.1 ms / +19.2 MB, 32 GB +19 ms / +35 MB.  The bound
  (10 ms, 20 MB) is met ON THE LINE at 16 GB (repeats +19.8, +20.2; +26.7 right after the core was written):
  RULED the cap stays 16,384 -- what goes over is shared file pages of the core, the private cost is a 16 MB
  card table; the doc says so with all readings.  Rule 5 proven: the same PCL_GC_LOG sequences at 1 GB and at
  the machine's size (16 collections gen 0; 7 = "0 0 0 0 0 0 1"); garbage +0.3 % / +15.9 MB, keeping +3.0 % /
  +19.1 MB (cache dropped; without: +21.3 / +23.4 MB).  A heap below 1 GB is not pinned (as the base).
  Instruments' SBCL command lines identical to the base.  NOW: member 3.
- s555v: rebased on `ddc24c547`, tip `1711bbdfb` (v2-24600), reconciliation done, closing checks then the sweep;
  its 289-row table 0 newly wrong, 8 fixed; filed #8143 -- RE-CLASSED rare by me (only map / grep writing $_ over
  a PARENTHESISED element list; `for`, no parens, scalars, a slice are right: scratchpad/p189/c.pl).
- s555ae: 26 of 40 board files; rebases when its bars leg ends (has its word).

## 01:30 (12-26): MAIN-READY-189 = s555ac merge A, `ddc24c547` (v2-24550): gate 385 / 13,637 PASS, Rosetta 627 NEW 0, everyday 116 twice

- Closed #8200 #8236 #8235; **#7993 merged and OPEN on its one row** (CodeOfConduct 01-basic.t: leg `s555ac-coc`,
  600 s limit).  **ORDINARY SILENT WRONGS: 4** (#7993 on its row, #8230 = s555ac member 4 v2-24560, #7562 #7563 =
  s555ae) + 210 rare.  CI green on both -188 pushes and the round's.
- THE OWNER (01:2x) saw a desktop notice of a memory kill: the journal shows two kills at 01:24:42 / 01:25:03, both
  an sbcl inside its OWN 512 MB scope (CONSTRAINT_MEMCG) = s555af member 3's soak pressure rows, intended; nothing
  else was hit (9.6 GB available).  Told; more such notices will come with the 2 GB rows.
- s555ae board leg explained: every differing file is noise or closer to perl (Test-Deep array.t 6 -> 29 of 34,
  hash.t 9 -> 36 of 42, Test-Warn carped.t 0 -> 4 of 6, Test-Warnings 01-basic.t 6 -> 19 of 19).
- WORDS GIVEN: s555v (rebased on A, sweep next), s555ae (after its bars leg).  s555aa on its final bars leg.

## 01:44 (12-26): #7993 CLOSED; its row re-keyed to #7402, which I RE-CLASSED ORDINARY (`836508047` on main)

- The CodeOfConduct file fails alike on base and tree: Text::Template's `*{"$ {dest}::$name"}` -- PCL leaves
  `$ {dest}` (white space between sigil and brace) as text.  My probe p189/d.pl confirms on -189.  The spelling is
  rare, Text::Template is not: every `fill_in(HASH => ...)` placeholder is silently empty.  **ORDINARY: 4 =
  #7402 (HELD, no batch: the owner's hold; first candidate when it lifts), #8230 (s555ac B), #7562 #7563 (s555ae).**
- s555ac merge B: `e32c9e7ec` on `fcde9e464` (v2-24560), sweep running, bars and everyday follow.
- s555v: bars clean on `1711bbdfb` (sweep 18,851, 0 new, on `ddc24c547`), its 14 probe tables running, then TRAIN-READY.

## 01:48: gate 190 RUNNING = s555v (`64eee2dd3` = reported `1711bbdfb` rebased, code same; v2-24600)

- Its bars: sweep 18,851 0 new (on `ddc24c547`), 94 files / 4,545 PASS, ir-conform 337 / 0, everyday 116; 14 tables,
  1,965 lines, 0 newly wrong, 189 fixed.  MY PROBE scratchpad/p190/v.pl (13 lines): the merged tree equals perl
  (92 MB, 1.4 s; warm pcl 0.15 s); the tree before (-183) dies at 940 MB on the void map over 20,000.
- AT THE BUMP: close #8114 #6951 #5798 #8112; #5750 (15 of 17 cells, 2 re-keyed #8142) and #5706 (5 of 6) STAY
  OPEN; re-key the five op/grep.t rows 69 71 73 75 76 from #1939 to the DESTROY ns entry; FILE the two unfiled
  differences (`(c(),1) x 2` in void context gives V not S; `caller` inside an `eval`); no cost flag (void sort
  of 80,000: 1.83 -> 0.73 s; void map over 20,000: heap death -> 0.55 s / 54 MB).
- s555j's worktree is STILL LOCKED (the owner resumed that agent from its transcript; it says it is finished);
  its two tree copies under ~/pcl-agent-scratch removed (plain checkouts, 75 MB each; its scratch is archived).


## 02:02 (12-26): MAIN-READY-190 = s555v (`64eee2dd3`, v2-24600): gate 385 / 13,646 PASS, Rosetta 627 NEW 0, everyday 116 twice -- AND THE SESSION'S END

- Closed #8114 #6951 #5798 #8112; #5750 and #5706 stay open on their last cells; filed #8332 (`(c(),1) x 2` in void
  context) and #8333 (`caller` inside an eval block).  OWED: re-key op/grep.t rows 69 71 73 75 76 from #1939 to the
  DESTROY entry.
- **THE OWNER ENDED THE SESSION at 01:53** (first typed into the finished s555j agent's transcript view; that agent
  relayed it and I did not act on the relay; the word came here a few minutes later).  All batches stopped with a
  STOP file; no quiet-window run was started.  `resume-after-stop.md` is rewritten whole and is the hand-over.
- s555af stopped with all four members committed (`6c24a0b9c`): #5518's own series equals perl on the tree; under
  a 2 GB cap logproc keeps 3.19 M lines (base 1.68 M, perl 7.94 M); #8340 filed (memory per element); two rulings
  wait (the samples' heap pin; a runaway compile under the machine heap).
