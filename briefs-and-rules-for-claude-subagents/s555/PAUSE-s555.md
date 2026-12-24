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
| s553r the round | `agent-ad9edf8c9ea52fc1a` (R = `~/pcl-agent-scratch/s553/round9`) | 7190-7229 | resumed 21:5x |
| s554f #6903 | `agent-abc8f2c6095c2cdcf` | 7355-7369 | resumed 21:5x; cost legs running since 21:35 |
| s555i instruments | new | 7380-7399 | launched |
| s555c CPAN-R3 | new | 7400-7419 | launched |
| s555d CPAN-D2 | new | 7420-7439 | launched |
| s555x CPAN-X2 | new | 7440-7459 | launched |

The reviewing session's own IDs: 7460-7479.  NOT LAUNCHED: **s553q** (tip bench + one-hour soak; IDs 7480-7489):
after the round's samples and, if s554f reaches MERGE-READY in time, on the tip that holds it.  The task sweep's
second half: at ROUND-READY.
