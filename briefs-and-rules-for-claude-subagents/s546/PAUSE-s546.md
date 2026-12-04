# s546 -- running notes of the reviewing session (2026-12-04, opened 21:5x), newest at the bottom

## 21:5x  Opened from `s545/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep` empty, `HEAVY.holder` empty, the queue's tail is stale text of 2026-12-02 00:4x); main =
  `origin/main` = `a4c8720e` = CODE MAIN-READY-131 `b71c3dcd` (v2-18200) + records (`git diff b71c3dcd..a4c8720e` over
  `Pl cl lib vendor tools baselines` is empty); CI: the last six pushes green, the hand-over's last commit included.
  12 GB box, 8 GB available, 223 GB of disk free.
* The three worktrees are as the hand-over says: s545b `4b3154b4`, s545c `21584d19`, s545d `b272af35`, each clean, each
  with its STOP.md and `claude-opus-5-5` in MODEL.txt.

## 22:0x  The resume brief: `s546/resume-1204.md`
* TWO at a time (the default): s545b and s545c first, s545d in the slot that frees first.
* What the brief changes against the STOP.md files: the `TZ` trick is dead (two days have passed) -> s545b implements
  the #6001 ruling in the corpus runner (`T2_RAND_SEED` for both sides, the 24 expectations re-recorded, BEFORE must
  still read 386); s545c works in TWO parts (the sort re-bench and conform now; rebase, gate, sweep, PWC-A AFTER after
  s545b's merge, so the sample is run once and its BEFORE is s545b's AFTER); the EVERYDAY and ROSETTA runs are the merge
  gate's (decision 5's default); the companion quick is taken once by each fix batch on its final tree, which is the
  merge's code (decision 4's default); s545d's reducer proof is not re-taken, its build runs today WITHOUT the variable
  and it re-records its own `Seeded srand` programs at the run order.
* The uncommitted tasks #6000 #6001 in main's store stay uncommitted until s545b's merge.
