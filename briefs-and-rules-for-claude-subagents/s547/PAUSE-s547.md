# s547 -- running notes of the reviewing session (2026-12-05, opened 20:5x), newest at the bottom

## 20:5x  Opened from `s546/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep` empty); main = `origin/main` = `a7fd59f9` = CODE MAIN-READY-134 `14d17cd8` (v2-18400)
  + records (`git diff 701914a6..a7fd59f9` over `Pl cl lib vendor tools baselines` is empty); CI: the last five pushes
  green, the hand-over's commit included.  12 GB box, 4 GB available at the opening, 221 GB of disk free.
* **The box was shut down after the stop** (up since 16:35).  `HEAVY.holder` still named s546b's two legs of 01:32
  (pids dead): the two slot files removed and the holder emptied by hand.  Neither leg has an END line
  (`abwide.log` holds its START line only; `gateset.log` reached "gateset diff lines: 0" and stops before the drop
  census): both are re-taken.
* The two worktrees are as the hand-over says: s546a `c42cf7bc`, s546b `c2c475e7`, each clean but for `scratch/`,
  each with its STOP.md and `claude-opus-5-5` in MODEL.txt.

## 21:0x  The resume brief: `s547/resume-1205.md`
* TWO at a time (the default): both batches now, s546a merges first, s546b works in two parts around that merge.
* What the brief rules beyond the STOP.md files:
  - s546a's owed fix (#6003 for a v1-owned signature sub) is APPROVED as planned in `_with_bucket` (the nested named
    sub's hoist as one mechanism), with its breaking shape named -- a compile-time form inside the sub that names one
    of the sub's lexicals -- and the decision rule fixed before the measurement (base = perl and tree not: narrow or
    stop; base wrong and tree tidy: one listed entry; tree silently wrong where base was loud: stop).
  - **s546a's generation moves v2-18500 -> v2-18510**: the fix changes emission after module caches were written at
    v2-18500 by the intermediate tree (the confined warm-up, `~/.pcl-cache`); a run reading one would measure the old
    compiler.  The warm-up is re-taken.
  - The intermediate `PWC-A: 452` history row is replaced by edit with the final run's.
  - s546b part 1 (no rebase): the two legs again, the seven one-file companion runs, ir-conform, the record drafts;
    part 2 after "main is now <sha>": rebase, v2-18600, corpus-diff / emission-ab against the new base (the wide A/B
    stands when they read the same one file), sweep, PWC-IN and PWC-A, the companion quick, the full gate, then the
    mirror.  Its Rosetta run is dropped (the merge gate's).
  - The companion runs take `PCL_SESSION=s547`.
