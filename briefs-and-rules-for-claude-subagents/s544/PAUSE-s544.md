# s544 -- running notes of the reviewing session (2026-12-01), newest at the bottom

## 09:5x -- 10:5x  The discussion of s543's open decisions, BEFORE any work (the hand-over's first rule)
The write-up, what the USER decided and what was corrected on the way: `docs/session-log.md` "Session 544" and
`docs/DECIDED.md` `## s544`.  In one table:

| point | what | state |
|---|---|---|
| 1 | the copy constructor (#1006) | DECIDED: today's rule kept and LISTED (ns-overload-copy-constructor); ONE face (a plain-scalar object without `=`) kept open and ORDERED FIXED = batch s544a |
| 2 | `local` list-or-port | DECIDED from the examples: LISTED, not ported (`docs/local-known-differences.md`, ns-local-rare-forms); the two real-code bugs found on the way are to be fixed: #5796 #5797 |
| 3 | `use bytes` (#5642) | **OPEN -- NEXT SESSION.**  The USER asked whether the compiler can change `length` / `substr` under the pragma; answered yes (a per-scope pragma table exists; a string with a character above 255 is exact, a Latin-1-only string perl has upgraded waits for the UTF-8 flag; probe `~/pcl-agent-scratch/s544/review/bytes1.pl`).  My proposal, unanswered: `length` + `substr` under `use bytes` IN as one small member, the other operators stay listed.  Reaches JSON::PP incr (6 board rows), Data::Dumper (2), io/utf8.t (2). |
| 4 | rare findings: one task each, or one listed entry per family | **OPEN -- NEXT SESSION.**  The USER did not know the word "neighbours"; explained in plain words (a similar spelling tried next to a fix); the question stands unanswered.  `local` is now the worked example of the second form (one entry + a doc, the tasks kept open as rare). |
| 5 | `extra_paired_delimiters` (#1876) | DECIDED: OUT (ns-extra-paired-delimiters); closed with its rows |
| 6 | the three `decision` tasks holding 955 rows (#3670 #1664 #332) | **OPEN -- NEXT SESSION, asked AFTER 3 and 4** (the USER's order).  My recommendation: OUT as one family (symbol-table surgery). |
| 7 | confirmations (`\K` / `\b{wb}` / `\g{-N}` IN, the corpus 650, the flip.t row) | not answered, not objected to: ask again in one line next session |

## 10:5x  THE USER: start subtasks and run; the rest of the points next session
TWO batches run (the default):

| label | what | worktree | brief / start file | IDs |
|---|---|---|---|---|
| **s544a** | #1006's open face: a plain-scalar object is copied before a mutator (`cl/` only) | its own (`agent-ac57573cd2f97008c`), base `d28be94c` | `s544/s544a-prompt.md`; member 0 has a STOP condition (an inside-out class in the population) | 5830-5839 |
| **s543ag** (resumed by a NEW agent) | the builtin class table, from its stop to MERGE-READY | `agent-aabdd77b73b560c49`, `e71def80` | `s544/resume-1201.md` + its `scratch/s543ag/STOP.md` "OWED, IN ORDER" | 5810-5829 |

THE QUEUE, in order, as a slot frees:
1. Each MERGE-READY: the review probes perl -> main -> tree, the rebase over records, the merge gate through
   `heavy.sh`, the records, CLOSE-WITH-ROWS, push, the CI run read BEFORE the next merge.  Whichever of the two merges
   second gets ONE message "main is now <sha>" and re-takes what the other's change invalidates.  s543ag's task files
   (#5756, #5810-#5814) are uncommitted in main's store and go in with its merge.
2. **s544b** (`s544/s544b-prompt.md`, written when a slot is near): the two ORDINARY bugs of the `local` list --
   #5796 (two `local`s of one hash chained: Mojolicious, cpanminus; `Pl/Parser2.pm`'s `local` lowering) and #5797
   (`*STDOUT = $fh` does not redirect: silent).  Launch AFTER s543ag has merged (it is a parser batch).
3. **THE ROUND** `s543/s543ah-prompt.md` (the board's tree half + the companion): after s543ag has merged; six code
   merges are unrounded (-121 .. -126), eight with s543ag and s544a.
4. Then the plan's step 5: the fresh sample, fetched and run ONCE (the held-out corpus is exhausted: its 24 rows are
   22 on a not-supported id and 2 on tasks).

Review task IDs used today: 5795 5796 5797 (the review's range runs to 5809).

## 11:3x  s544a MERGED = MAIN-READY-127 `e6a88b0a` (v2-17700 unchanged); s543ag reviewed, merges second
* The merge gate: 382 files / 12,735 rows PASS, ROSETTA 626 of 650 (`~/pcl-agent-scratch/s544/review/legs/gate-127.log`); the review probe
  19 rows, main off perl on 14, the tree on 0.  #1006 closed.  Cost flag: a plain-scalar object`s own `++` without `=` +85 %.
* **s543ag** reported MERGE-READY `fb35ca6c` (not rebased, as told); review probe 88 rows, 0 regressed.  It gets ONE message "main is
  now `e6a88b0a`": rebase, keep v2-18000, the three artifacts, re-take the full gate, sweep + ir-conform, everyday, Rosetta; then the
  merge = MAIN-READY-128 and its task files (#1926 #1930 #5751-#5753 #5756 #5810-#5814) go in.
* **s544b grew a third member: #5830** (ORDINARY SILENT, found by s544a, confirmed by the review).  It launches after -128.
* Review task IDs used: 5795-5799.  s544a used 5830-5832.

## 11:5x  TWO batches run again: s543ag (re-taking its bars on `d78fb3e9`) and s544b (launched)
* **s543ag** got "main is now `d78fb3e9`" (CODE -127 + records): the rebase, v2-18000 kept, the three artifacts, then the
  full gate, sweep + ir-conform, Rosetta, everyday + `--record`; its transpile-only bars stand (s544a moved no `Pl/*.pm`).
* **s544b LAUNCHED before -128, not after** (the second slot was free; the brief's "after s543ag has merged" was about
  its `Pl/` member): its own worktree, base `d78fb3e9`, v2-18100, IDs 5840-5859; member 1 (#5797, `cl/`) first; it gets
  "main is now <sha>" when s543ag merges and takes member 2's emission A/B against that main.
* OWED by the reviewing session: the CI run of the -127 push read before the -128 merge; at -128 the review of the
  REBASED tree is the merge gate only (the probe ran on `fb35ca6c`; the rebase brings no `Pl/*.pm` change).
* THE ROUND (`s543/s543ah-prompt.md`) waits for -128 AND a free slot: with s544b running it takes the slot s543ag frees.

## 12:0x  s543ag MERGED = MAIN-READY-128 `e0b259bd` (v2-18000): the builtin class table; THE ROUND takes its slot
* The merge gate: 382 files / 12,743 rows PASS, ROSETTA 626 of 650 (`~/pcl-agent-scratch/s544/review/legs/gate-128.log`).  Closed
  #5751 #5752 #5753 #1930; its task files are committed.  Triage 13 ordinary + 103 rare.  CI of the -127 push: green.
* RUNNING: **s544b** (told "main is now"), and **THE ROUND s543ah** (`s543/s543ah-prompt.md`; launched on this main: eight
  code merges unrounded, -121 .. -128).  The round`s exclusive legs and s544b`s bars share the box through heavy.sh.
* NEXT: s544b`s merge = -129 (the review probes perl -> main -> tree per member); the round`s baselines by edit; then the
  fresh sample, fetched and run ONCE (`docs/rosetta-plan.md` step 5) -- brief it when a slot frees.

## 12:4x  The USER: one of the two tasks has waited 36 minutes -- check and fix
* CHECKED (holders, queue, wrapper processes, every leg log's time): nothing is hung.  THE ROUND's "waiting" is its board
  chunks running (two lanes, six chunks f e d c b a, 27-40 min each: f and e done 12:32 / 12:35 with no NEW row, d and c
  running, expected 13:10 / 13:20).  TWO REAL FAULTS, both s544b's use of the box: (1) it held THREE slots with more
  queued, so the round's chunk d waited 3 min and chunk c 5 min for a slot -- told at 12:33 to keep to two; (2) its leg
  `comp2.sh`, queued 12:27:34, has no process and no log while its STOP.md says "in flight" -- told at 12:43 not to wait
  for it and to re-queue it; and to write its owed records while its bars run instead of blocking on a waiter.
* FOR THE NEXT BRIEF (a rule to add to the start message of every batch that shares the box): at most TWO legs queued or
  running; after queuing a leg, verify within a minute that its queue line has a live waiter or a START line; while legs
  run, do the records -- never block on a foreground wait longer than the shortest leg.

## 13:4x  s544b MERGED = MAIN-READY-129 `fb856a9c` (v2-18100): three ordinary bugs; THE ROUND runs alone (its companion holds the box)
* The merge gate: 382 files / 12,750 rows PASS, ROSETTA 626 of 650 (`~/pcl-agent-scratch/s544/review/legs/gate-129.log`).  Closed #5797
  #5796 #5830 #5831 #1437.  Triage 11 ordinary + 107 rare.  CI of the -128 pushes: green.
* THE ROUND measures `ed478822` (-128) and says so: -129 is NOT in it (three `cl/` + `Pl/` changes: handle aliasing, the chained
  `local`, the element cell) -- the next round covers it; a board file that aliases STDOUT / STDERR (Capture-Tiny: 25 files, base =
  tree by the batch) is the place to look first.
* THE SECOND SLOT IS FREE.  Not filled while the round`s companion legs hold the whole box (exclusive, about an hour).  NEXT, in
  order: the round`s merge (baselines by edit; its numbers into CLAUDE.md / STATUS); then THE FRESH SAMPLE (`docs/rosetta-plan.md`
  step 5: fetched and run ONCE -- to be briefed; it is the measurement the held-out corpus can no longer give); the ordinary list
  (`tools/task-triage.pl --list in-silent-ordinary`, 11) picks the fix batch after it.
* CLAUDE.md is at 39,713 of 40,000 characters after -129: the next Test Status edit must SHORTEN the head sentence
  (`review/apply-status.pl`, its HEAD-TEXT argument).

## 13:5x  s544c LAUNCHED: THE FRESH SAMPLE (`s544/s544c-prompt.md`); TWO batches run: the round and s544c
* **s544c** (Opus, its own worktree, base `d19f8c2b` = CODE -129, v2-18100, IDs 5880-5959): 1,000 Perl Weekly Challenge
  programs by a rule fixed in the brief BEFORE the fetch (order = SHA-256 of `commit:path`; the s493 static filter verbatim;
  the Rosetta admission; three per author), built by ONE recipe shared with the Rosetta corpus, run through PCL ONCE --
  `PWC-A: N of 1000` -- then the census, silent first.  SAMPLE B (the next 1,000 in the same order) is RESERVED UNSEEN for
  the exit.  THE DESIGN CHOICES ARE THE REVIEWING SESSION'S (the USER accepted the source on 2026-11-24, not these): the
  sample size, the author cap, the hash order, the split into A and B -- say so when the number is reported.
* Its legs queue behind the round's exclusive companion legs (about an hour).
* AT ITS REPORT: the number goes to the USER as it is; the causes by programs broken pick the next fix batches; the three
  lines it hands over go into CLAUDE.md (which is at 39,713 characters: shorten the Test Status head first).

## 14:1x  THE SESSION ENDS (the USER): the queue ordered, both batches STOPPED ON ORDER
* The hand-over: `s544/resume-after-stop.md`.  The queue: `docs/plan-post-s433.md` (the s544 blocks), tasks #5801-#5807.
* s543ah stopped at `7489940b` (the board done, the companion quick running: its log`s END line decides); s544c stopped at
  `fab612a7` (tooling partly done, NOTHING fetched, the one run not taken).
