# s547r -- THE ROUND: the START FACTS of 2026-12-06 (the reviewing session, s548).  They OVERRIDE `s547/s547r-prompt.md` wherever the two differ; everything else in that brief holds word for word.

- **main is the sha named in your launch message** = CODE **MAIN-READY-136 `ade6c029`**, generation **v2-18600**, +
  record commits only (checked: `git diff --stat ade6c029 HEAD -- Pl cl lib vendor tools perl-tests baselines` is
  empty).  Rebase onto that sha; **the ONE sha the whole round measures is that sha** (`round5/main-tree`, `MAIN-SHA`).
  Two generations are new to the board since the last round's caches: everything compiles cold on its first run.
- **The eight unrounded merges, for a bisect by one-file runs** (`git worktree add --detach` at the sha, under
  `~/pcl-agent-scratch/s547/round5/wt/`, removed when the mover is attributed): -129 `fb856a9c` (s544b), -130
  `c01771fb` (s545a), -131 `b71c3dcd` (s544c, tooling), -132 `57f9a88d` (s545b), -133 `fe5aa8dc` (s545c), -134
  `14d17cd8` (s545d, tooling), -135 `68b2bad4` (s546a), -136 `ade6c029` (s546b).  The last rounded tree is -128
  `e0b259bd`.
- **The session is s548**: the companion's full run is `PCL_SESSION=s548 tools/run-perl-suite.pl --all --jobs 4
  --bless-stamps`.  The label stays `s547r`, the scratch `$W/scratch/s547r/`, the round's directory
  `~/pcl-agent-scratch/s547/round5/`, the task IDs **6200-6219** (none is used; the highest task today is 6041).
- **The numbers of main now**: gate 382 files / 12,828 rows PASS; sweep TOTAL passing 18,834; EVERYDAY 116 of 122;
  ROSETTA 626 of 650; PWC-A 457 of 472; PWC-IN 236 of 242; triage 10 ordinary + 107 rare.  The round's own comparison
  numbers are the brief's (the round s543ah on -128).
- **The box**: NO other batch runs.  s547a waits in its worktree for a run order that comes after your MERGE-READY and
  queues nothing meanwhile; the reviewing session runs nothing heavy while a leg of yours holds or waits.  You still
  read `HEAVY.holder` and the tail of `HEAVY.queue` before every leg and `free -g` (12 GB) before a board or
  companion chunk.  The running notes: `s548/PAUSE-s548.md`, then `s547/PAUSE-s547.md`, bottom-up.
- **A known clock row**: `Pl/t/posix-01.t` row 15 prints `sleep(0)` and failed ONE CI run (#5963, open).  If the
  final gate fails on that row alone: re-run the file alone, report both, do not edit the row.
- **First-class question, unchanged**: every NEW `no method found` row of the board and the companion decided against
  perl; report the count even if it is zero.
- **Worktrees** (the owner, s547): the reviewing session removes yours at the merge; what must outlive it (the legs'
  logs a record cites, the round's tables) lives under `~/pcl-agent-scratch/s547/round5/`, not only in `$W/scratch/`.
- Records go where the brief says (`docs/session-log.md` `## Session s547r`, `docs/DECIDED.md`, the baselines by
  edit, the `docs/cpan-board-failure-review-s521.md` / STATUS / CLAUDE.md numbers QUOTED in the report for the
  reviewing session to apply); do not edit `CLAUDE.md` or `MEMORY.md`; do not push.
