# s558 -- running notes (newest section last)

Started 2027-01-02 09:43 (the box one minute after a boot) from `session-start.md` and `s557/resume-after-stop.md`.
Main at the start: records tip `1568f1bd2`, code MAIN-READY-216 `800606fb5`, generation v2-26600.

## START (2027-01-02)

- **The owner at the start:** continue; and, as in the earlier sessions, run as many subtasks as fit in memory and
  processor.  Read as: the two-at-a-time default and the ask-first word are lifted FOR s558 (a resume and a new batch
  are launched without asking; a launch is held only on a measurement of the box).
- **The machine:** 13 GB, 11.2 GB available, load 0.9 at the start; `localsearch-3` 279 MB (the fix of 12-27 holds);
  two stale `HEAVY.holder` files of s557 (dead pids after the boot) removed; the watchdog `s513/memwatch.pl` started
  09:45.
- **CI:** the runs of the -215 / -216 push, of the round's push and of the session-end push are all GREEN
  (53225070911, 53226396516, 53227050724); the install matrix GREEN on its schedule run of 2026-12-28.
- **PPI pull request #459:** OPEN, no new comment since 2026-12-12 (reading unchanged: no PPI commit without the
  owner).
- **My tools:** the six scripts of `s557/review/` copied to `~/pcl-agent-scratch/s558/review/`, the session name and
  the output paths changed inside `merge-gate.sh` and `status-bump.pl`.
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 27 due, 0 soon of 41 -- session s558,
  MAIN-READY-216`.  DUE: the round's rows (round-bench, round-board, round-companion-quick, round-companion-full,
  closed-sets-whole, the thirteen sample rows), soak, speed-real-programs, fresh-draw-cpanx (3 of 2),
  fresh-draw-cpanr, fresh-draw-cpand, scaling-map, closed-sets-quick, mechanism-read, worktree-cleanup.  No BROKEN
  row.  **The guard was RED (16 rows at twice their threshold, their grace named s557).**  Decided: the thirteen
  sample rows and closed-sets-whole take the s558 grace the three round rows already had (the round is s558's
  instruments batch, on merged main, after the resumed batches); round-bench and soak are re-dated to s558 as the
  quiet window's debt (taken after the merges and the round, or brought to the owner as a choice at the session's
  end -- it has slipped three sessions now).  No threshold raised.  The guard passes.  Commit `230830bc0`.
- **Pieces due (step 6):** the round, fresh-draw-cpanx, fresh-draw-cpanr, fresh-draw-cpand = FOUR: by the rule a
  review session -- no NEW fix batch beyond what waited (the six resumes and s557x's follow-up, which the hand-over
  orders, go first: step 4).  After them the due reviews are the batches: the round, then fresh-draw-cpanx.

## 09:50 -- s557x on LOCAL main as MAIN-READY-217 (gate running); six agents launched

- s557x rebased over the records by me (one conflict, `docs/session-log.md`: both sections kept), tip `2e7fb5178`,
  generation v2-26650 kept; the three artifacts regenerated on the rebased tree: UNCHANGED; its guard file and the
  staleness guard pass; fast-forwarded on local main.  The merge gate runs alone on the box as `fable-gate217`
  (log `~/pcl-agent-scratch/s558/review/merge-gate-217.log`): a gate of its own, not the joint one the hand-over
  planned, because the box was empty.  Its sweep together with s557y is s557s's.
- SLIPS of mine in that step: one `cd` into the agent's worktree at a command's top level (the shell stayed there
  for one command), and `git merge --ff-only ... | tail` (a pipe after a merge; the log line confirmed the
  fast-forward).
- The launch messages: `s558/resume-launches.md` (its frame = the frame of `s556/resume-after-kill.md` + changes);
  the new brief `s558/s558a-prompt.md`.  `transcript-tail.pl` in `s558/review/` finds an agent's transcript in any
  session now.

| batch | worktree | ids | generation | what |
|---|---|---|---|---|
| s557s | `agent-a550e06700e89aff6` | 9220-9239 | v2-26700 | rebase over -217, light bars, ONE sweep (the first of s557x + s557y + itself); writes `s558/s557s-REBASED.sha` |
| s557aa | `agent-a7f375c9a077fa67e` | 9320-9339 | v2-26750 | waits for that sha, rebases ONTO s557s, sweep + ir + everyday |
| s557r | `agent-acdffcd8c67c836f5` | 9200-9219 | v2-26800 | rebase over s557x (`rr.pl`), the owed bars, ONE sweep |
| s557u | `agent-aa2c0d4750cb9636b` | 9240-9259 | v2-26850 | its `hexfp.t` regression FIRST, rebase, duty 3, the full bars |
| s557p | `agent-a20faaa556ed25b49` | 9160-9179 | v2-26900 | rebase, the owed bars, a sweep, `import-facts` WHOLE |
| s558a (NEW) | its own | 9340-9359 | v2-26950 | #9290 #9291 (+ #9292 #9293): the line register after s557x |

Merge order: s557s, s557aa, s557r, s557u, s557p, s558a.  MY NEXT FREE ID 9186 (mine: 9186-9199; new batches from 9360).

## 09:53 -- two more launched: the fresh draw of kind 5 and the instruments batch; #2638 ruled

- **s558x** (CPAN-X3, the second fresh draw of kind 5; brief `s558/s558x-prompt.md` = s555x's word for word + nine
  changes; ids 9360-9379; readings fixed before the walk: 79 % or more / 65 % or less / between = about 74 %, three
  times measured; the wall inside both earlier intervals or not).  Launched 09:51 at load 14, 8.7 GB available.
- **s558i** (the instruments of the session; the template filled; ids 9380-9399; SAMPLE none).  Launched 09:53.
- **EIGHT agents in flight** (s557s aa r u p, s558a x i) + my merge gate.  Load 17 on 16 cores at 09:52, 8.7 GB
  available: THE BOX IS FULL BY PROCESSOR; the next launch waits for a measurement that shows room (the round goes
  out when the resumed batches have merged: it measures merged main).
- **#2638 RULED** (mine since s557): the tied twin is a LISTED tie-log difference (perl FETCH STORE FETCH, PCL FETCH
  STORE, values identical; probed on -217).  Row in `docs/tie-aggregates.md` section 4, DECIDED s558, task closed.
  MY NEXT FREE ID 9186 (new batches from 9400).

## 10:14 -- MAIN-READY-217 = s557x `2e7fb5178` (v2-26650): the merge gate PASSED

- `merge-gate-217.log` END rc=0 10:13:48: **394 files / 14,359 rows `Result: PASS`** (615 s beside six legs);
  Rosetta 629 on the first run (NEW 1 under load), **630 of 650** on the second (its history row says `+dirty`: a
  task file I edited during the run, #7300's note -- no code); **everyday 116 of 122** twice, NEW 0.
- #9200 closed.  Status bumped (CLAUDE.md was 3 characters over: "files" dropped after the corpus-diff population;
  the ordinary silent wrongs read 10 by `tools/task-triage.pl`: #9200 left, **#9340 and #9341 are NEW, filed today
  by s558a** beside its two).  NOT swept together with s557y yet: s557s's sweep is the first.
- #7300: the held Exporter alternative (the mechanism-keyed mark on `sub import`) is written into the task.

## 10:48 -- s557aa MERGE-READY `620d2740b` (on s557s's `d321c1445`); my probe ACCEPTS it

- Its report: sweep on the stack (s557y + s557x + s557s + itself) **18,861, 0 new, 0 LOST, drops 5**, GATE clean;
  ir-conform 337 / 0; host-leak 30; everyday 116 on the third run (the second read 115: Archive-Tar-Compress a
  TIMEOUT at load 22, identical alone in 21 s); corpus-diff and lib emission against s557s identical; the #1206
  table 2,490 of 2,515 equal, as before the rebase.  No gate on the rebased tip (mine).
- MY PROBE (`scratchpad/p218/c.pl`, 24 lines: a slice store wanted as a count, as a list, as lvalues, through a
  ref, vivified, in a condition, a ternary of slices, chained, under `foreach`, in a `while`): perl = tree on all
  24; main (-217) prints `ARRAY(0x1)` at line 1 and dies at line 6 (`store into a non-box`).  ACCEPTED.
  Beside it, not this batch's: `(sub { @_[0,1] = ... })->(5,6,7)` -- perl dies "Modification of a read-only value",
  PCL writes (the listed literal-argument difference, `docs/not-supported.md` about line 342).
- s557s's own sweep (its report line): 18,861 clean, 0 new; its place tables run as its last leg.
- Firefox came up about 10:20 (5.3 GB with its content processes): MemAvailable 6 GB, so slots 5-8 stay closed;
  four legs run, four wait.  No launch while that holds.

## 11:35 -- MAIN-READY-218 = s557s `002bc2a79` (v2-26700), -219 = s557aa `d9b5144d2` (v2-26750): ONE gate, PASSED

- CI of the -217 push GREEN (53270928083, 28 min), read before this merge.
- s557s MERGE-READY `d321c1445` (its report 10:58): sweep **18,861**, 0 new, drops 5 -- the first sweep of s557x
  with s557y and with itself; targeted 21 files / 863 rows; `places` 1,303 of 1,405 and `place-cross` 5,180 of
  6,126 whole, NEW 0; corpus-diff the same 11 of 111 as accepted; ir-conform 337 / 0.  `op/array.t` "arylen_p
  magic": NOT this batch's -- #1479, fixed by s555m; the baseline row was stale and s556z removed it.
- The stack (s557s's two commits + s557aa's one) rebased onto main by me: one conflict, `docs/DECIDED.md` (my s558
  section against s557aa's: both kept); `git diff` of the swept tip against the rebased one over Pl cl lib tools
  vendor perl-tests: EMPTY.  Fast-forwarded.
- **`merge-gate-219.log` END rc=0 11:33:55: 395 files / 14,426 rows `Result: PASS`** (1,071 s at load 20); Rosetta
  629 then **630 of 650** (the second run's `+dirty` is the first run's own history row: so it was at -217 too, not
  my task edit); **everyday 116 of 122** twice.
- Records: the cost-flag line of s557s in REFERENCE "The cost flags"; `cpanxb/WWW-PGXN/t/dist.t` OUT of
  `baselines/cpanxb-causes.tsv` by edit; closed #1206 (s557aa), #165 #1008 #1353 #7873 #7875 #8141 #8422 (s557s);
  status bumped (sweep 18,861).
- **ORDINARY SILENT WRONGS: still 10** -- #1206 left, but s558a has filed THREE new ones in the line register
  (#9340 a statement over several lines is at its first line; #9341 a sub with a signature default writes no line;
  #9343 `open(...)\n or die` names the line of the word `die`), + #9342 rare.  Its report says which it fixes.
- IN FLIGHT: s557r u p, s558a x i (six).  Load 17, the queue holds their legs.

## 11:39 -- pushed (`04bb36d68`); worktrees of s557s and s557aa archived and removed; DRAW ROUND 2 launched

- Pushed -218 / -219.  ITS CI RUN IS NOT YET READ (read before the next merge).
- `archive-wt.sh` for s557s and s557aa (27 MB and small, under `~/pcl-agent-scratch/wt-archive/`).  s557s's branch
  needed `-D`: its two commits reached main as rebased copies through s557aa's branch (`git range-diff`: both `=`).
  s557x's worktree is KEPT while s558a and s557r read its scratch.
- The box at 11:36: six legs, NO waiter, load 19, 8.7 GB available (Firefox gone or small).  Two agents had ended,
  so the two other due reviews went out -- **draw round 2 of the details plan** (section 10; the budget is four):
  - **s558r1** (kind 3, CPAN-R5, `cpanre`; brief = s556r1's word for word + changes; ids 9400-9429): walks digit f,
    the last reserved part.  Reading: 77 % or more / 64 % or less / between = about 73 %, four times measured.
    The three draws before: 11 new ordinary silent wrongs in 387 units.
  - **s558r2** (kind 4, CPAN-D4, `cpandd`; brief = s556r2's + changes; ids 9430-9469): the `non-core-dep` positions
    of the CPAN-R4 walk (digit e).  Reading: 75 % or more / 60 % or less / between = about 69 %.  10 in 183 before.
    The walk with stand-ins NOT repeated (answered); the DESTROY count repeated (5 of 93, 0 of 90 so far).
  - BOTH take their run on main as it is when their build is done (so the fix batches that merge meanwhile are
    measured), not on the base of their start -- a change against round 1, said in the briefs.
- After this round the frame's reserved parts are spent: both report a rule for rounds 3 and 4 (the unfetched tails).
- **#2370 (scope-exit DESTROY) is OWED TO THE OWNER** with the count (details plan 1f: "later, with the count from
  draw round 1"): 5 of 183 so far; s558r2 makes it about 275.  Bring it with that number at the session's end.
- IN FLIGHT (eight): s557r u p, s558a x i r1 r2.  MY NEXT FREE ID 9186 (new batches from 9470).

## 11:58 -- s557r REVIEW-READY `af9ae4213`; my probe ACCEPTS it; on local main, the gate runs as -220

- Its report (218,173 tokens): 23 commits on `41c566d87` (holds s557x, s557s, s557aa), v2-26800.  Swept on
  `fc7bc6bfe` (over main with s557x, before s557s / s557aa): **18,859, 0 new, 0 LOST, drops 5**; corpus-diff of the
  rebased tip against main (with s557s + s557aa) IDENTICAL over 111 files, so by the launch message no second sweep
  (expected on the stack: 18,861).  Closed sets `--quick` 8,921 of 10,242 NEW 0 and NO HANG (#9185 did not repeat);
  `term` whole 3,413 of 3,948 NEW 0; Rosetta 630 (second run); ir-conform 337 / 0; host-leak 30; everyday 114 in
  its leg (Archive-Tar-Compress and Math-BigInt-BigFloat TIMEOUT under load, both identical alone).
  Companion one-file: `comp/parser.t` 110 / 74 (4 FIXED: the four here-doc rows of #9200 leave; the `qq/<newline>`
  row re-keyed #9290), `op/goto.t` 7 / 3, `base/lex.t` 67 / 16, `op/lex.t` 15 / 38 (under 40 s: no timeout row).
  NOT SETTLED: the compile cost (+6 % once, loaded box): the quiet window.  NOT re-run after the rebases: the
  gate-set scan and the drop census (last on `c91ceff6e`).
- MY PROBE (`scratchpad/p220/c.pl`, 40 lines: a cast's block of one and of several statements for `@{ }`, `${ }`,
  `%{ }`, `&{ }`; the slot of `print` / `printf` / `say` as a glob, a hash element, a lexical, a ternary, a method
  call; `sort` with a block, a name, a variable; `new Foo(...)`, `new Foo`, `SUPER::m({..})`; `system { } LIST`;
  `map { { } }`, `map { +{ } }`, `map {; }`; `do`, `eval`): perl = tree on all 40; main DROPS two statements
  (`@{ my $t = $r; $t }`, `&{ my $x = $cr; $x }(3)`) and stops at line 5.  ACCEPTED.
  (Two lines of my first draft were not perl: `@{ do {..} }` is `@do{..}`, `map { "\L$_" => 1 } LIST` is a syntax
  error.  `new $cls (4)` is dropped on main and tree alike: listed, ns-indirect-object-scalar.)
- Rebased by me over the notes commits (no conflict; code diff against its tip EMPTY), fast-forwarded,
  `fable-gate220` started 11:58 WHILE the CI run of the -219 push was still in progress (20 min in): that run is
  read BEFORE this merge is pushed.

## 12:01 -- A CPAN MIRROR OUTAGE shaped s558r1's walk: RULED a re-walk; the two other draws told

- s558r1 ended with `QUESTION:` (236,387 tokens, 41 calls): its walk of part f admitted 123 distributions, but
  **276 of 1,500 positions were refused `fetch`** -- `cpan.metacpan.org` answers 503 for tarballs its cache does not
  hold (spread evenly: 43 to 49 per 250 positions); the four earlier walks had 0.  The recipe's outage check asks
  only for the index, which answered.  `www.cpan.org` answers 200 for the same paths.  Nothing was run under PCL.
- **RULED (SendMessage, 12:00): re-walk.**  ONE tool commit first: a 5xx / 429 is retried once against the same
  path on `www.cpan.org`, the source recorded per tarball; 5xx / 429 from both STOPS THE WALK UNDECIDED; `fetch` as
  a verdict only for 404 / 410 from both; a test row with a stub fetcher.  Its sha goes to
  `~/pcl-agent-scratch/s558/fetch-fix.sha`.  Then the same 1,500 positions again; a position judged on anything
  but `fetch` must keep its verdict (reported).
- s558r2 (32 `dep-fetch` verdicts seen in its journal) and s558x (its run started 11:27) were messaged: count the
  outage-caused verdicts; cherry-pick the ONE fix unchanged; s558x lets its run finish but does not read or record
  it if the outage hit its walk, and asks.

## 12:30 -- MAIN-READY-220 = s557r `bc6b0e2ba` (v2-26800): the merge gate PASSED

- CI of the -218 / -219 push GREEN (53279199206, 28 min), read before the push of this merge.
- `merge-gate-220.log` END rc=0 12:29:32: **395 files / 14,524 rows `Result: PASS`** (857 s); Rosetta 629 then
  **630 of 650**; **everyday 116 of 122** twice.
- Closed #1952 (its two mentions in `perl-suite-fails.tsv` are comment lines) #5621 #5622 (#2096 and #938 keep their other halves, notes in them).  The compile-cost line (NOT
  SETTLED, +6 % once under load) is in REFERENCE "The cost flags"; status bumped; the sweep number stays 18,861
  (s557r's own sweep was 18,859 before s557s, and its corpus emission is identical to main's).
- NOT re-run on the merged stack: the gate-set scan and the drop census of s557r (the next sweep enforces the
  census: s557u's or s557p's).
- ORDINARY SILENT WRONGS read **11**: + #9360, filed by s558x's census (a package made without a `package`
  statement).  The draws are doing what they are for.

## 12:33 -- pushed -220 (`ed04435d1`); s557r's worktree archived and removed; s558r1's re-walk ACCEPTED

- Pushed.  ITS CI RUN IS NOT YET READ.  `archive-wt.sh s557r` (630 MB of scratch kept; its two side trees removed
  first: the quiet window's paired compile run recreates base `c51703e03` and tip `bc6b0e2ba` from the shas).
- **s558r1's re-walk** (the fix is `ad3bdb6cf`, its sha in `s558/fetch-fix.sha`; nine stub rows): 1,500 walked,
  **148 distributions / 542 files admitted** (the outage walk: 123 / 473), 0 `fetch`; 274 tarballs from
  `www.cpan.org`; 1,222 verdicts the same, all 276 former `fetch` positions decided, 26 of them admitted.  It
  stopped again because TWO non-fetch positions changed (25, 50): both the author cap applied in order behind a
  position that was `fetch` before.  **ACCEPTED** (12:32): that is what an unbroken walk gives; my order had not
  foreseen a verdict that depends on an earlier position's.  A 404 from one mirror with an error from the other is
  an outage too.  It goes on to its build and its one run, on main as it then is.
- The box at 12:31: six legs, no waiter, load 10.5, **10.2 GB available** -- ROOM.  In flight (seven): s557u p,
  s558a x i r1 r2.

## 12:35 -- s558b launched (#9360); #9363 WAITS ON THE OWNER (the pack park)

- The CPAN-X3 census filed two new ORDINARY silent wrongs: **#9360** (a package made without a `package` statement
  is no key of its parent's stash; found in MouseX-AttributeHelpers, 20 files) and **#9363** (`unpack "Z*Z*"`: a
  `Z*` swallows the rest of the string; found in Palm-TreoPhoneCallDB).
- **s558b** = #9360 alone (runtime; brief `s558/s558b-prompt.md`; ids 9470-9489; v2-27000 reserved, taken only if
  needed).  Launched 12:34 at load 8, 10.2 GB available, no waiter.
- **#9363 is NOT started: pack / unpack is PARKED BY THE OWNER** (DECIDED 2429: the park was lifted once, for the
  ONE U0 rule, on two conditions -- small, no execution speed cost).  This is a second rule of the same size in the
  same file (`_unpack_str`: with `*`, a `Z` steps to its first NUL plus one).  ASK THE OWNER for the same lift.
- IN FLIGHT (eight): s557u p, s558a b x i r1 r2.  MY NEXT FREE ID 9186 (new batches from 9490).

## 13:00 -- s558x MERGED (CPAN-X3, tools and records; no number): 79 of 99 on the code of -217

- CI of the -220 push GREEN (53284919564, 22 min).
- Its report (249,677 tokens, 148 calls) MERGE-READY `e2bdd326b`: five commits, nothing under Pl / cl / lib /
  vendor; its own FULL gate on the rebased tip 395 files / 14,531 rows PASS (`final.log` END rc=0 12:55:16).
  Rebased by me over the notes (no conflict), fast-forwarded; the three tool tests and four guards pass on main
  (7 files, 939 rows).  No merge gate of mine (no code).
- **THE WALL a third time:** 18.8 % admitted of 533 walked (X 21.1 %, X2 23.3 %): inside the first interval, under
  the second -- "outside, lower" by the fixed reading; the three together 20.9 % +- 1.1 = 383 +- 20 of the 1,833.
  The mirror outage did not touch it (its tarballs were kind 4's kept ones; nothing was fetched).
- **THE NUMBER: `CPAN-X3: 79 of 99` (79.8 %; files 142 of 201; M 8 of 8, O 71 of 91)** on the code of -217 --
  by the fixed reading "79 % or more: the fixes since -166 carry", over by less than one distribution.  Own code
  33 of 52 (63.5 %: "between", as 37 of 59 twice before).  Eleven files hit 60 s; alone 7 equal perl: 84 that way.
- Census 52 rows / 15 distributions / 13 causes, no `fixed-key` row.  NEW ORDINARY SILENT: #9360 (s558b has it),
  #9363 (pack: the owner).  Rare: #9361, #9362.  Forecast: 9 unseen causes predicted, 9 met; 0 new ordinary
  silent wrongs predicted, 2 met.  Kinds 3 to 5 together: 24 in 769 = 3.1 per 100.
- Its proposed head: (1) #2610, a prototype installed at run time (2 distributions here, 3 in X2); (2)
  `NS:ns-pack-pointers`: IPC::Run evaluates `length(pack 'P', undef)` while loading (2 distributions) -- eight zero
  bytes for undef need no pointer, but the entry is LISTED and pack is parked: it goes to the owner with #9363;
  (3) behind it `POSIX::close` (ns-posix).
- Placed: CLAUDE.md "Test Status" (kind 5's three numbers in one clause; "distributions" dropped after CPAN-D's
  count to stay under the limit: 39,999) and Quick Reference (`cpanxc`), REFERENCE's command line, details plan
  10 (a row) and 3d (the scoring row), `docs/where-we-are-s553.md` Q2, the calendar (`--done fresh-draw-cpanx`
  with `2e7fb5178`, the code measured; a new row `sample-cpanxc`).  `docs/STATUS.md` has no kind-5 line: none added.
- A SLIP: my first edit script died at its second file after writing the first (CLAUDE.md 13 characters over for a
  minute); the second script finished the rest.

## 13:02 -- pushed (`9beb7c754`); s558x's worktree removed; s558h launched (the harness batch)

- Pushed the CPAN-X3 merge.  ITS CI RUN IS NOT YET READ.  `archive-wt.sh s558x` (1.9 MB).
- The box at 13:00: seven legs, no waiter, load 12, 9.9 GB available.
- **s558h** (brief `s558/s558h-prompt.md`; ids 9490-9509; v2-27050 reserved): #9184 (the s557 ruling: one tidy line
  for an internal error, runners taught in the same commit), #8562 (`display_rx` in the stub), #8561 (uniprops:
  measure, then key).  It MERGES BEFORE THE ROUND: it moves what the companion and the sweep print.
- **THE ROUND now waits for: s557u, s557p, s558h** (and takes s558a, s558b if they are in by then).
- IN FLIGHT (eight): s557u p, s558a b h i r1 r2.  MY NEXT FREE ID 9186 (new batches from 9510).
- FOR THE OWNER (collected, asked once at the next report): (1) the pack park for #9363 (`unpack "Z*Z*"`, ordinary
  silent) and for `pack 'P', undef` (listed ns-pack-pointers; breaks IPC::Run's load, 2 distributions of CPAN-X3);
  (2) #2370 scope-exit DESTROY with its count (5 of 183; s558r2 adds a third draw); still unanswered from s557:
  #233 sub frames, the heap cap, #6710; (3) the quiet window.

## 15:12 -- s557u MERGED = MAIN-READY-221 (`364218058`, v2-26850): the interpolation tail

- CI of the CPAN-X3 push GREEN (53287941620).
- Its report REVIEW-READY `364218058` on main `3180b469d`: full gate 395 / 14,565, sweep 18,861 (0 new, drops 5; held
  s557x s557s s557aa s557r), gate-set scan 638 files none moved, drop census 76 = 76, corpus-diff only `ref.t`,
  ir-conform 337 / 0, closed sets quick NEW 0, everyday 116 twice, #9270's table 594 equal / 0 loud / 18 silent
  (#9242).  Its own regression (`hexfp.t`, `0x1.00p0` read as `0x1.0`) fixed with a guard row.
- **MY PROBE** (`scratchpad/p221/h.pl`, 21 lines of brackets, quotes, comments, slashes and `#` inside `@{[ ]}` /
  `${\ }`, punctuation variables, braced elements, patterns with `$` anchors, hex floats): perl = tree on 20 lines;
  main prints 2 lines, then a statement dropped and a delimiter die.  `m:^$pr:` of a package variable: tree `yyy`,
  main a transpile die (#9123).  The one line that differs, `"$str's"` (perl 5.40: `$str::s`), differs on main too.
  ACCEPTED.  My first drafts of the probe were invalid perl six times (nested double quotes inside a string's
  code: perl ends the string at the inner quote) -- the shapes s557u's own table marks as no cell.
- **FOUND BESIDE IT, filed #9186** (loud, rare, on main too): a file-level `my @a` named `@{a}` after a
  `{ package P; ... }` block is refused (`Parser2 TODO: ... spans a package boundary`); `${x}` and `$#{a}` are fine.
- **MERGE GATE -221: 395 files / 14,572 rows PASS; everyday 116 of 122 twice; ROSETTA 628, then 629** at load 22-25
  (six legs beside it).  The miss in both runs is `0819-Magic-numbers`, a 60 s timeout: alone through the runner it
  is identical on main AND on a worktree of -220 (`~/pcl-agent-scratch/s558/base220`, kept for probes); through
  `pcl` it takes 45 s user on main (perl 17 s).  Read as 630; the recorded history row says 628.
- Closed: #9084 #2741 #5232 #7650 #8400 #9123 #9270 #6662.  **#6639 stays OPEN** (fixed by s557u): its sample row
  `baselines/cpand-causes.tsv:144` (CP932IBM-R2) was not re-run -- CLOSE-WITH-ROWS; the ROUND re-runs it.  Open by
  its note: #9083, #9121, #9124.
- Cost flag: compile only, NOT RECORDED (REFERENCE "The cost flags"); quiet window.
- **ORDINARY SILENT WRONGS: 14 by the tool.**  Out: #9270.  In since noon: #9400 #9401 #9408 (s558r1's draw).
  **#9400 IS #9363** (`unpack "Z*Z*"`): two draws of different kinds met it the same day -- merge the two tasks at
  s558r1's merge; it strengthens the pack question for the owner.
- s558a sent back at 14:12: rebase over s557u, ONE joint sweep (both are parser batches swept apart).
- s558i (instruments) READY `bc20feca8` (session log only): #9380 filed (transpile of a program using 80 small
  modules 1.5 -> 2.8 s since s556j, `Pl::Environment::_sited_record`).  s558r1 READY `71b52d885` (CPAN-R5 116 of
  143, 81.1 %).  Both merge next (records only).

## 15:19 -- s558i and s558r1 MERGED (records and sample tools; no number): CPAN-R5 116 of 143 (81.1 %) on -220

- Pushed -221 (`13e218ccc`); ITS CI RUN IS NOT YET READ.  s557u's worktree removed (13 MB archived).
- **s558i** (one commit, the session log): rebased by me (the log's conflict: both sections kept), merged; calendar
  `--done mechanism-read / closed-sets-quick / scaling-map` (with `2e7fb5178`, the code it measured).  Its finding
  **#9380**: transpiling a program that uses 80 small modules 1.5 -> 2.8 s (exponent 0.93 -> 1.25), cause s556j
  `b2cead3df`, `Pl::Environment::_sited_record` / `_site_chain`.  A candidate for the batch after s557p (same file).
- **s558r1** (six commits; tools + records): rebased by me (the log again), merged.  **`CPAN-R5: 116 of 143`
  (81.1 %; files 430 of 520) on the code of -220** -- by the reading fixed before the run (77 % or more) the fixes
  since -197 CARRY into unread distributions (the three draws before: 74.8, 76.6, 72.0).  No fixed-key row.
  Origins of the 27 failing distributions: open-key 5, listed 14, new 8.  Its history row names `dccd9d208`, a sha
  not on main (= the code of `bc6b0e2ba`).  `tools/draw-forecast.pl` now names census commits on main
  (CPAN-R5 `6c2b0fa99`, CPAN-X3 `5df9535ca`); forecast.tsv regenerated: only its header line moved.
- **NEW ORDINARY SILENT: #9401** (`\&f` taken before `sub f` is another reference than after), **#9408** (two-argument
  `open $g, ">>&STDOUT"` writes a file named `&STDOUT`), and #9400 = **#9363** (`unpack "Z*Z*"`): #9400 CLOSED INTO
  #9363, its row of `cpanre-causes.tsv` re-keyed by edit.  The rule now breaks a distribution in two draws of
  two kinds.  Ordinary and LOUD: #9407 (an integer product past 1.8e308: a Lisp backtrace, perl Inf), #9409.
- **HEAD for the next fix batch (its proposal, accepted as the list to brief from):** #9401, #9408, #9407, #9409;
  the three distributions broken by a prototype the parse cannot read are #7300's (import; after s557p).
- **RULE FOR DRAW ROUNDS 3 AND 4 (its proposal, ACCEPTED -- mine to rule):** no reserved part is left; a tail behind
  a walk bound is as unread as a reserved part (the order is a hash, the bound a position).  Round 3 = half A
  positions 4,001-5,500, round 4 = 5,501-7,000, everything else as in round 2.  Goes to DECIDED with this merge.
- Placed: CLAUDE.md (kind 3's draws in one clause, `cpanre`; 39,996), REFERENCE, the calendar (`--done
  fresh-draw-cpanr` with `bc6b0e2ba`; the row's text; a new row `sample-cpanre`), where-we-are (e).
  `docs/STATUS.md` has no kind-3 sample line: none added.
- IN FLIGHT (five): s557p, s558a (joint sweep), s558b, s558h, s558r2.  MY NEXT FREE ID 9187.

## 15:59 -- s558a MERGED = MAIN-READY-222 (`05138564b`, v2-26950): the line a statement is at

- CI of the -221 push GREEN (53302346343, 20 min; read 15:35; calendar `ci-read`).
- s558a came back 15:2x `TRAIN-READY bfa1074b8` after the rebase over s557u and THE JOINT SWEEP: TOTAL passing
  18,860 (0 new, drops 5; the one row less than 18,861 is `perl-tests/caller.t` row 50, RT #7165, a TODO row perl
  itself fails: `pass-baseline.tsv` 40 -> 39 by hand), full gate 396 / 14,585, its table 3,353 of 3,810 equal
  (base 2,207), no cell worse; corpus-diff 54 of 111 files (line constants and added `p-loc-save`), drops 5;
  ir-conform 337 / 0; everyday 116.  Left with reasons: #9292 (374 cells: a one-statement body; listed in
  ns-caller-fidelity), #9342 #9344 #9345 (rare; #9345 is s557r's).
- **MY PROBE** (`scratchpad/p222/b.pl`, `c.pl`: `caller`'s line in multi-line literals, blocks, signature defaults,
  `die` / `warn` in a statement over lines, the line after a block in the same statement): perl = tree on all 23
  lines; main wrong on 6.  ACCEPTED.  Rebased by me over the records (the log's conflict; code diff against the
  swept tip EMPTY).
- **MERGE GATE -222: 396 files / 14,592 rows PASS; ROSETTA 630 of 650 on the FIRST run; everyday 116 twice.**
- Closed: #9290 #9291 #9293 #9340 #9341 #9343.  **ORDINARY SILENT WRONGS: 9** (#6710 owner; #8652 #8656 wait on
  s557p's table; #8792 #8830 s557p; #9360 s558b; #9363 pack park; #9401 #9408 s558c).
- Cost flag written (REFERENCE): a hot `map` / `grep` with a block on lines of its own, +7 to +20 %.
- **LAUNCHED 15:22 s558c** (brief `s558/s558c-prompt.md`; ids 9510-9529; v2-27100): #9401 #9408 #9407 #9409.
- **LAUNCHED 15:39 s558d** (brief `s558/s558d-prompt.md` = s557s's + nine changes; ids 9530-9549; v2-27150): place
  lowering STEP 3 (`\`, prototype slots, refaliasing; #4742 #6664, #7813 #1683).  The box then: load 11, 7 GB.
- Worktrees of s558i and s558r1 removed.  OLD ONES LEFT (185-201 h: `base`, `tip`, `exp`, `mr175`, `m2`, `wt177`
  and four agent ones): the quiet window's timing runs may need them -- read the resume file before removing.
- IN FLIGHT (six): s557p, s558b c d h r2.  THE ROUND waits for s557p and s558h.  MY NEXT FREE ID 9187; new
  batches from 9550; next generation v2-27200.

## 16:02 -- s558b reported (#9360 and #9271 fixed; v2-27000): ACCEPTED on my probe, SENT BACK for the stack

- Pushed -222 (`fa5a730f3`); ITS CI RUN IS NOT YET READ (a background watch is on it).  Worktrees of s558a and
  s557x removed.
- s558b `TRAIN-READY f668032d5` on `5a28bd715` (holds s557u, NOT s558a): the one place is `%p-make-package` (it
  enters the name in `*pcl-pkg-name-map*`); its table 1,807 -> 4,691 of 5,856 equal, 0 loud; sweep 18,862 (0 new,
  drops 5), gate 395 / 14,576, ir-conform 337 / 0, everyday 116, Rosetta 630, closed sets quick NEW 0; the 20
  MouseX-AttributeHelpers files identical, their rows left `cpanxc-causes.tsv`.  `bless` and a method call: equal
  to base (best of 8, loaded).
- **MY PROBE** (`scratchpad/p223/a.pl`: eight ways a package comes to exist, a class-loader's test, `keys %main::`,
  the kids of a parent, `ref \$::{"Qual::"}`): perl = tree except two lines that differ on main too (`Never::`
  left by a symbolic read = its #9470; `exists $::{"main::"}` 1 in perl, 0 on both -- given to #9470).  Main is
  wrong on five of eight class rows.  ACCEPTED.
- SENT BACK 16:01: rebase over -222 and run the sweep + gate that hold s558a (THE STACK RULE).
- **RULED (its question):** #9470 #9471 #9472 stay tasks (rare); #9471's NEW face (a package made only by
  `sub P::f` answers 1 to a BEGIN block above it; perl 0) gets one sentence in `ns-live-stash-hashes`.
- At its merge: close #9360 and #9271; ordinary silent wrongs then 8.

## 16:26 -- s558r2 MERGED (CPAN-D4, tools and records; no number): 55 of 85 (64.7 %) on the code of -220

- Its report `MERGE-READY dfcf986e9` on `fa5a730f3`; seven commits, nothing under Pl / cl / lib / vendor; its own
  full gate 396 files / 14,599 rows PASS.  Rebased by me over the notes (no conflict), fast-forwarded; guards and
  `tools/t/rosetta-corpus.t` pass on main.  `tools/draw-forecast.pl` names the census commit on main (`3b95a534e`);
  forecast.tsv regenerated (its header line only).
- **`CPAN-D4: 55 of 85` (64.7 %; files 196 of 278; M 18 of 27, O 37 of 58) on the code of -220** -- by the reading
  fixed before the run BETWEEN the bounds (75 % or more / under 60 %): an unread distribution of kind 4 stands at
  about 69 %, three times measured (71.0, 70.0, 64.7).  **LOAD SHAPED IT:** 26 files hit the time limit; alone 12
  give perl's output, 13 time out again; eight distributions fail ONLY by such time-outs -- 63 of 85 (74.1 %) with
  them.  The number stays as printed.  (Eight batches ran beside it; kind 3's run the same hour had no time-out.)
- **NEW ORDINARY SILENT: #9431** (in a sub whose signature has a default, an inner anonymous sub with its own
  `my $x` returns the OUTER `$x`).  Ordinary and loud: #9430 (breaks 2: `$r++ while ($n >>= 1)` dies "read-only
  value"), #9432 (`defined &$globref`), #9433 (a method called in a module's compile phase that the class defines
  further down: 11 files of one distribution).  Rare: #9434, #9435.  Forecast kind 4: 11 in 268 = 4.1 per 100.
- **DESTROY at depth 1: 1 of 85; together 6 of 268** (Mail-DeliveryStatus-BounceParser through MIME::Parser:
  multipart messages come back with no parts, SILENTLY).  For the owner's #2370 question.
- Origins of the 30 failing distributions: open-key 6, listed 9, new 6, harness 9 (the time limit), fixed-key 0.
- The frame: part e ran out (M 27 of 60); digit f has 2,704 positions for round 3, c-d 1,287 for round 4.
- Placed: CLAUDE.md (kind 4's draws in one clause, `cpandd`; "distributions" dropped after CPAN-R's count; 39,999),
  REFERENCE, the calendar (`--done fresh-draw-cpand` with `bc6b0e2ba`; a new row `sample-cpandd`).
- **ORDINARY SILENT WRONGS: 9 by the tool** (#8652 #8656 #8792 #8830 #9360 #9363 #9401 #9408 #9431; #6710 is
  triaged `decision` and not counted).
- **NEXT FIX BATCH (to brief): the head of CPAN-D4 -- #9431 #9430 #9432 #9433.**
- IN FLIGHT (five): s557p, s558b (stack sweep), s558c, s558d, s558h.  CI of -222 NOT YET READ.

## 16:29 -- CI of -222 GREEN (53307282898); s558e LAUNCHED (the head of CPAN-D4); pushed the CPAN-D4 merge

- **s558e** (brief `s558/s558e-prompt.md`; ids 9550-9569; v2-27200): #9431 #9430 #9432 #9433.  Its member 4 may
  meet s558c's #9401 (a stub for a sub not yet defined): the brief tells it to read s558c's STOP.md first.
- s558r2's worktree removed.  The box at 16:27: five legs, load 13, 5.7 GB available.
- IN FLIGHT (six): s557p, s558b (stack sweep), s558c, s558d, s558e, s558h.  New batches from 9570, v2-27250.
