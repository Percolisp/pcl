# s550 ended 2026-12-12 about 23:55 on the owner's word -- how the next session (s551) starts

**FIRST: read pull request #459 of PPI for new comments** (`gh pr view 459 --repo Perl-Critic/PPI --comments`; memory
`project_ppi_pr459_maintainer_review`): the maintainer merges our series in parts and we rebase after each.

**SECOND: three batches were STOPPED ON ORDER at a clean point; each is resumed IN PLACE** (SendMessage to the
agent if the harness still knows it, else a NEW Opus 5.5 agent on the WAITING worktree, told to read its `STOP.md`
first).  The number of jobs at a time is the DEFAULT again (two) unless the owner names another for the session.
The order below is the order of value: s550c makes CI green.

## State
* main = **MAIN-READY-143 `ca8bceb9`** (s550e; generation v2-19600) + records, pushed (head `39311875` + this
  note's commit).  Numbers: CLAUDE.md "Test Status" (gate 382 / 12,895; sweep 18,840; ROSETTA 626 of 650; EVERYDAY
  116 of 122; CPAN-R 99 of 135; board 733 / 150 / 17 / 67 of 967; triage 2 ordinary + 114 rare).
* **CI IS RED ON ONE ROW until s550c merges (#6480)**: `Pl/t/use-base-phase-01.t` row 2, the cold load of
  Pod::Simple::XHTML, needs 964 MB of the 1 GB heap on main (934 before s550b, 484 on s550c's tree: the bisection in
  `~/pcl-agent-scratch/s550/review/ci-heap/bisect.log`).  A red run whose ONLY failure is that row with `Heap
  exhausted` is this; anything else red is new and is read.  The CI runs of the last three pushes (49029812860,
  49029974314, 49030018967) were still in progress at the stop: READ THEM at the start.
* **CLAUDE.md is at 39,966 characters of 40,000: the next status edit shortens something first.**
* `README-proposed.md` is UNTRACKED on the owner's request and listed in `.git/info/exclude`: never `git add` it.
* **Task files in the live store that are NOT committed, on purpose**: `6402.json`, `6403.json`, `6480.json` --
  s550c CLOSED all three ahead of its merge (its tree fixes #6480 and makes the two Digest-SHA-PurePerl files
  identical, so their rows leave the cause table in ITS commit).  They go in BY NAME with s550c's merge.  Until
  then main's working tree shows them modified (a `--record` on main refuses while they are: #6370) and
  `tools/task-triage.pl` on the live store reads 0 ordinary where the committed state reads 2.
* The heavy queue (`~/pcl-agent-scratch/s513/heavy.sh`): slot 4 opens only at 4 GB measured available (the box
  went down at 21:00 under four legs beside a browser; memory `project_heavy_slots_memory_pressure`).  Two legs were
  left to finish on their own after the stop: s550c's `sweep3` and the round's board chunk a -- a log without its
  heavy.sh END line is not a result.  After a reboot remove stale `HEAVY.holder*` files before the first leg.

## 1. s550c -- files that do not transpile (#6372 / #6154 / #6153), HIGH priority; ALSO THE FIX OF #6480
`s550/s550c-prompt.md`; worktree `agent-ab21dd43dbf6788c8`, HEAD **`68ad06e4`**, clean, rebased onto `04e9e8e6`
(main has only records since: the next rebase is trivial); generation **v2-19800** (re-reserved by me at the
rebase: its v2-19400 had fallen below main's); IDs 6400-6419.  All members done.
* HOLDS on the rebased tree: corpus-diff identical over 111 files (the same five silent drops), emission-ab 53
  SAME, ir-conform 337 / 0, ir-host-leak 31, EVERYDAY 116 of 122.
* #6480: member 5 (the cold half of `%p-viv-root` out of line) is the fix; the module is Pod::Simple::BlackBox;
  at 640 MB the tree loads in 37 s with a 472 MB peak, the base exhausts.  The guard is ROW 15 of
  `Pl/t/use-base-phase-01.t` (fails on `04e9e8e6`).  **The file went from 12.2 s to 53 s alone with the row: read
  its gate time (rule 6) -- if it is the gate's slowest file now, the row moves to a file with slack.**
* The leg that ran at the stop FINISHED after it (the agent`s last message, 00:1x): sweep TOTAL passing 18,842
  (main`s 18,840 + two `tr.t` rows), GATE clean; the targeted gate 17 files / 1,205 rows PASS; the strict verdict
  register PASS.  **OWED: only the full gate on `68ad06e4`**, then the session log`s gate line and MERGE-READY.
* AT ITS MERGE (the reviewing session): review probes perl -> main -> tree per member; rebase, fast-forward; the
  three task files above BY NAME; the merge gate (`~/pcl-agent-scratch/s550/review/merge-gate.sh 144` through
  heavy.sh; commit the Rosetta history row, then `tools/everyday-smoke.pl --record` alone); records by a script
  like `review/apply-143.pl`; push; READ CI (it must be GREEN now: that is the proof of #6480); re-run
  `review/ci-heap/bisect.sh` on merged main for the new threshold and note it on #6480; ONE whole CPAN-R run on
  merged main (the sample's number after s550a .. s550e + s550c: BEFORE 99 of 135); archive + remove the worktree;
  "main is now" to s550f and the round.

## 2. s550f -- five ordinary causes of the CPAN sample (#1689 #2013 #6262 #6146 #2266)
`s550/s550f-prompt.md` (its frame is `s550e-prompt.md`); worktree `agent-a09788d414b77010f`, HEAD **`98a2fbfe`**,
everything committed, rebased onto `04ab8e3b`; generation v2-19700; IDs 6460-6479; no leg running.
* Members 1-3 (#1689 `use Module VERSION` checks, #2013, #6262): code done, guard rows that fail on the base, the
  member-3 targeted gate PASS (47 files).  Owed for them: task notes, sample rows, companion one-file runs, records.
* Member 4 (#6146, Socket names / Net::Ping): partly done -- every new Socket name matches perl, Net::Ping loads;
  ONE case wrong: a ping to a closed port without `service_check` answers 0 (perl 1), because a failed `sysread`
  on a refused socket leaves `$!` at 0 instead of ECONNREFUSED.  **NEXT STEP: `sysread`'s error path stores errno
  the way `open` does (`cl/pcl-runtime.lisp`), then probes `scratch/s550f/m4/nb.pl` and `np.pl` perl -> base -> tree.**
* Member 5 (#2266): designed, no code.  End bars: none taken.
* It may see the #6480 row red in a cold-cache gate until it is rebased over s550c: told not to chase it.

## 3. THE ROUND s550r2 on MAIN-READY-143 (`s550/s550r2-start.md`; brief `s547/s547r-prompt.md`)
Worktree `agent-ab32a21ee83c95c7e`, HEAD `a2e702e0` (no tracked change yet); the round's directory
`~/pcl-agent-scratch/s550/round7/` (`round.status` is its running state, `main-tree` the archive it measures);
IDs 6485-6499.  The round stays ON `a2e702e0` even when s550c merges.
* DONE: the companion-runner check (the same SBCL command as the runner of -140); board chunk g (Moo 55 / 12 / 4
  of 71; ONE mover against s550d's run: `overloaded-coderefs.t` 2 ok -> 5 ok, NOT YET ATTRIBUTED).
* Board chunk a FINISHED after the stop (the agent`s last message): it reads exactly as s550d`s run.  No leg of
  the round is running or queued.  NEXT STEP: the companion quick (`round7/near-end.sh comp-quick ...`, in `round.status`).
* NOT STARTED: board chunks f e d c b; the companion `--all --quick`; the full companion with stamps; the
  confined warm-up for v2-19600, PWC-A, PWC-IN; bars, records, the final gate.
* A whole round is about five hours of box time: with two fix batches beside it, it is the job that waits.

## Owed by the reviewing session (none blocks a resume)
* A design note for the "BEGIN-time effect the parse must know" family (#2610 + #4793; Data-Float `t/pow2.t` is
  keyed on #4793) and a ruling on #1924 (`%Config`'s values) BEFORE either goes into a brief.  #4793's cheap lever
  is written on the task: make the mis-parse LOUD through the #2610 detector (a call compiled as bareword +
  arguments that reaches a `()` sub), measured over the gate / sweep / board first.
* `docs/cpan-board-failure-review-s521.md`'s batch status at the round's end (the standing duty).
* The next META REVIEW is due about s552-s553.

## Open for the owner (asked in s550, unanswered; none blocks)
* s550b's cost: a block that contains a regex match pays per entry, +5.5 % on a C-for body, +10.2 % a `map`
  element (kept by the s536 rule, flagged for acceptance).
* The three decisions of `docs/method-review-s550.md` section 8.
* The README proposal (#5807) and #6308 (a real-perl child gets PCL's shim directories through `-I@INC`).
* A suggestion, the owner's desktop: exclude `~/pcl/.claude/worktrees` and `~/pcl-agent-scratch` from the desktop
  file indexer (it held 4 GB at the 21:00 kill).

## Where this session's working files are
`~/pcl-agent-scratch/s550/review/`: `merge-gate.sh`, `gate-only.sh`, `apply-142.pl` / `apply-s550d.pl` /
`apply-143.pl` (the records scripts), the merge-gate logs, `p-e/` (my s550e probes), `ci-heap/` (the heap
measurement: `p2.pl`, `bisect.sh`, `bisect.log`, the extracted trees).  The running notes: `s550/PAUSE-s550.md`.
