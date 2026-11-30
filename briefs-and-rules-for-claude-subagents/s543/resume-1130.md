# s543 RESUME of 2026-11-30, evening (the reviewing session, 19:3x) -- after the stop of 2026-11-29 12:2x; TWO batches run (the default)

You are a RESUMED batch.  Your brief is unchanged (`scratch/<label>/prompt.md` in your worktree, or
`briefs-and-rules-for-claude-subagents/s543/<label>-prompt.md`), the rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or PCL run of a
probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**), and your
predecessor's handover is `scratch/<label>/STOP.md` in your worktree + its commits: its "OWED, IN ORDER" list IS your work.
Read those, then `s543/resume-s543.md` (the box rules, the END-line rule) and the sections "At MERGE-READY" and "Final
report" of `s543/resume-1128.md` (they hold for you unchanged), then this file.  Where they differ, this file wins.

| label | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | generation | task IDs | state |
|---|---|---|---|---|---|
| s543ad | `agent-a9fd0a152c481f079` | `f0b3e806`, clean | none (measurement only) | 5750-5769 | RUNS; merges FIRST (no code under `Pl/` `cl/` `lib/`) |
| s543aa | `agent-aa6afae8314abc650` | `93db5f03`, clean | v2-17600 | 5700-5719 | RUNS; merges SECOND = MAIN-READY-123 |
| s543ab | `agent-a3d720e80ea64669a` | `8694f1aa` | v2-17700 | 5720-5739 | NOT RUNNING: relaunched when a slot is free; rebases onto s543aa's merge |
| s543ae | `agent-abef10c3552514fd9` | `1390e886`, no commit | v2-17800 if needed | 5770-5789 | NOT RUNNING: relaunched when a slot is free; merges last |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl`.  Do NOT create a new worktree (s543ad's bar "each
generator's run on ten cells from a clean checkout" uses a `git archive HEAD` extraction under its scratch instead).  Do
not spawn subagents.  Append a line `resumed 2026-11-30 <time> <your model id>` to `$W/scratch/<label>/MODEL.txt` before
anything else (execution agents are `claude-opus-5-5`; anything else: write it, stop, report only that).

## The box
- **THE BOX WAS REBOOTED** (up since 2026-11-30 19:17).  Nothing ran in between.  `HEAVY.holder` is empty and everything in
  `HEAVY.queue` above the marker `s543 RESUMED 2026-11-30 19:3x` is stale text.  `~/.pcl-cache` survived (it is under the
  home directory) but the page cache is cold: the first run of anything is slow -- a leg that TIMES a thing (everyday,
  the bench) is preceded by one untimed warm-up run of the same runner in the same leg script, or reads its SECOND run.
- TWO batches run.  `heavy.sh` is the four-slot script, unchanged.  A batch has at most TWO bounded legs queued or
  running; ONE exclusive leg queued on the box at a time -- read `HEAVY.holder` and the tail of `HEAVY.queue` first.
  Before you queue a leg read `free -g` (the box has 12 GB): with less than 3 GB available, wait.
  `chmod +x SCRIPT && bash -n SCRIPT` before a leg is queued; never `nohup` a leg.
- **Main moved in RECORDS only** since your base `25acbf98`, plus ONE line of `tools/install-matrix/deps.sh` (the SBCL
  download retries: the weekly install matrix lost a leg to a cut transfer) -- no file of yours.  CODE is MAIN-READY-122
  `12128893`, v2-17500.  The sha to rebase onto is the one in your start message.  The rebase is alone in its command, no
  pipe after it; check its exit status; `git diff <sha> --stat -- Pl cl lib vendor tools` must show exactly your batch.
- A neighbour your probes find is FILED with `frequency` + `frequency_reason`; it does not extend your batch.
- **No new fix work is begun by anyone.**  What is owed below is the END of work already done.

## s543ad (FIRST to merge; about an hour)
- STOP.md's "OWED, IN ORDER", steps 1-4, nothing else: file #5761-#5766 with probed neutral reproducers and append the
  B and C cells to the known tasks; finish `docs/closed-set-reads-s543.md` (its closing section "What a ported rule would
  cover" is what the reviewing session designs the structural work from: per set, the ONE-RULE candidates with their
  cell counts -- A: the extent rule per class 48 + arity 3, the filehandle slot 40, a word as call-or-string 32; B: the
  no-method rule 227; C: the nine causes -- and for each what code would own the rule today); the session-log and
  DECIDED sections, the REFERENCE.md deep-dive entry, the CLAUDE.md index line left in STOP.md for the reviewing session;
  the three existing guard files run (`prove Pl/t/license-tag-01.t Pl/t/no-hardcoded-paths-01.t Pl/t/core-deps-01.t`); the generators on ten cells from a clean extraction.
- You need NO exclusive leg and at most bounded ones.  s543aa's exclusive legs (everyday, bench, everyday --record) run
  beside you: while `HEAVY.holder` names an exclusive leg run NO perl-vs-PCL probe and no generator (they move its
  timings) -- write the doc and the task files then, and probe between its legs.
- Rebase once onto the sha of your start message (step 4), then `MERGE-READY: <sha>` as line 1 of STOP.md and the final
  report: the six new task ids with their cell counts, the count of appended tasks, the doc's closing table quoted.

## s543aa (SECOND to merge)
- **THE REVIEW POINT IS RULED: member 6 is ACCEPTED** (`s543/resume-after-stop.md` section 2: the 20 / 14 cells are a
  wrong answer that became a less wrong one, filed #5704 rare; WIP 8 and WIP 9 are kept).  Nothing of it is reopened.
- STOP.md's "OWED, IN ORDER" from step 1.  In short: (2) the exclusive legs ONE AT A TIME, `legs/everyday.sh` (read the
  SECOND run; BEFORE = 116 of 122) then `legs/bench.sh` (<= 10 min; FLAG every row outside the noise band), queued back
  to back with no idle gap; (3) the session-log section with the corrected table counts and the triage BEFORE -> AFTER,
  committed by named files; (4) the rebase onto the sha of your start message, ONCE (conflicts in session-log / DECIDED /
  STATUS: keep both sides, newest first; a baseline row the round edited: both stand); (5) `everyday --record` LAST on
  the clean committed rebased tree, commit `baselines/everyday-history.tsv`; (6) `MERGE-READY: <sha>` as line 1 of
  STOP.md and the final report.
- Every bar in STOP.md "BARS TAKEN AND VALID" stands: the reboot voids no log (each has its END line), and the rebase
  moves no code.  Do NOT re-run the gate, the sweep or the A/Bs.  The reviewing session runs the merge gate on merged
  main.
- If s543ad reaches MERGE-READY before your rebase you get ONE message "main is now <sha>": rebase onto THAT instead
  (s543ad adds `tools/closed-set/`, a doc and task files -- no file of yours, no gate row).
