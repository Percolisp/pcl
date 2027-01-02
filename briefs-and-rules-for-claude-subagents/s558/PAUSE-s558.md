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
