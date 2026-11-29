# s543 RESUME of 2026-11-29, morning (the reviewing session, 09:5x) -- after the stop of 00:1x; TWO batches run (the default)

You are a RESUMED batch.  Your brief is unchanged (`scratch/<label>/prompt.md` in your worktree, or
`briefs-and-rules-for-claude-subagents/s543/<label>-prompt.md`), the rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or PCL run of a
probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**), and your
predecessor's handover is `scratch/<label>/STOP.md` in your worktree + its commits: its "OWED, in order" list IS your work.
Read those, then `s543/resume-s543.md` (the box rules, the END-line rule) and the sections "At MERGE-READY" and "Final
report" of `s543/resume-1128.md` (they hold for you unchanged), then this file.  Where they differ, this file wins.

| label | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | generation | task IDs | state |
|---|---|---|---|---|---|
| s543z | `agent-aaf7e86a5ee64a867` | `c965a2e0`, clean | v2-17500 | 5660-5679 | RUNS; merges FIRST = MAIN-READY-122 |
| s543ac | `agent-a32c0ef97ef649354`; round directory `/home/bernt/pcl-agent-scratch/s543/round3` | `eedae5ba`, clean | none (THE ROUND measures `e7ba7cf6`) | 5680-5699 | RUNS; records + baselines when its full companion is in |
| s543aa | `agent-aa6afae8314abc650` | `ea1f40c6`, clean | v2-17600 | 5700-5719 | **NOT RUNNING**: relaunched when s543z has merged, rebased onto the merged main, so that its end bars are taken ONCE |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl`.  Do NOT create a new worktree.  Do not spawn subagents.
Append a line `resumed 2026-11-29 <time> <your model id>` to `$W/scratch/<label>/MODEL.txt` before anything else (execution
agents are `claude-opus-5-5`; anything else: write it, stop, report only that).

## The box
- Nothing ran over night; no reboot; `HEAVY.holder` is empty and everything in `HEAVY.queue` above the line
  `===== s543 ENDED 2026-11-29 00:1x` (and the marker `s543 RESUMED 2026-11-29 09:5x` under it) is stale text.
- TWO batches run.  `heavy.sh` is the four-slot script, unchanged.  A batch has at most TWO bounded legs queued or
  running; ONE exclusive leg queued on the box at a time -- read `HEAVY.holder` and the tail of `HEAVY.queue` first.
  Before you queue a leg read `free -g`: with less than 3 GB available, wait.  `chmod +x SCRIPT && bash -n SCRIPT` before a
  leg is queued; never `nohup` a leg.
- **Main moved in RECORDS only** since your base `9b762281` (-> the sha of your start message: the hand-over, the PAUSE
  notes, CLAUDE.md's running state, memory, this file).  CODE is MAIN-READY-121 `9f1d8de6`, v2-17400.  FIRST ACTION:
  `git -C "$W" rebase <the sha of your start message>`, alone in its command, no pipe after it; check its exit status;
  `git diff <sha> --stat -- Pl cl lib vendor tools` must show exactly your batch.  It moves no code and voids no log.
- A neighbour your probes find is FILED with `frequency` + `frequency_reason`; it does not extend your batch.
- **No new fix work is begun by anyone** (the USER, 2026-11-28: task #5740's step 1 comes before any NEW fix batch).  What
  is owed below is the END of work already done.

## s543z (FIRST: it is your merge turn)
- STOP.md's "OWED, in order", nothing else: (1) `legs/bench.sh` as ONE exclusive bench leg, log `legs/r7-bench.log`
  (truncate the void one first; <= 10 min; FLAG every row outside the noise band -- `b6-floor.pl` and `b5-data.pl` are the
  ones to read); (2) the bench sentence of the session-log "Bars" (`## Session s543z`), commit; (3)
  `legs/everyday-record.sh` (exclusive), log **`legs/r8-record.log`**, LAST on the clean committed tree, commit
  `baselines/everyday-history.tsv`; (4) `MERGE-READY: <sha>` as line 1 of STOP.md; the final report.
- s543ac's full companion (exclusive, about an hour) is queued by its own script only when no exclusive leg holds or
  waits: queue your two exclusive legs back to back, with no idle gap between the END line of the first and the queueing
  of the second, or the companion takes the box for an hour between them.

## s543ac (THE ROUND on MAIN-READY-120)
- STOP.md's "OWED (in order; the resume recipe)", from step 1.  The full companion stays on -120's code:
  `rm -rf round3/full-tree`, re-extract `git archive 70ff2cc9` into a fresh one (70ff2cc9 is unreachable from your
  rebased branch but still in the object store; verify with `git cat-file -t 70ff2cc9` -- if it is gone, extract `e7ba7cf6`
  and copy your branch's `baselines/` over it, and say so), `chmod +x` / `bash -n round3/comp-full.sh`.
- **s543z's two exclusive legs go first** (it merges first, and they are fifteen minutes together): queue
  `round3/comp-full.sh` through `round3/excl-queue.sh` only when
  `/home/bernt/pcl/.claude/worktrees/agent-aaf7e86a5ee64a867/scratch/s543z/legs/r8-record.log` carries its heavy.sh END
  line -- or 40 minutes after your own start, whichever comes first.  Do your preparation (the rebase, the extraction, the
  STATUS.md companion row's `--quick` half) while you wait.
- While the companion holds the box the reviewing session's merge gate for s543z waits behind it: that is expected.
- s543z merges as MAIN-READY-122 while you run; you get ONE message "main is now <sha>": rebase; where your edit and its
  edit meet on a baseline row, its edit stands for its mover and yours describes -120 -- say so in the row's cause.
- Then the rest of the list: the ROW DIFF against the edited baselines, movers by one-file runs (`HEAVY_BOUNDED=1`), the
  stamps by edit, the STATUS.md companion row, the session-log paragraph, the bars, the FULL gate once, MERGE-READY, the
  final report with `__FULLNUM__` filled.

## s543aa (not running)
- Relaunched by the reviewing session when s543z has merged.  Its WIP 9 (v1's valued tail lowered as INHERIT) is read by
  the reviewing session meanwhile.
