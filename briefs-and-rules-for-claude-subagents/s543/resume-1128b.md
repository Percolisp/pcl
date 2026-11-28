# s543 RESUME of 2026-11-28, evening (the reviewing session, 20:3x) -- after the OOM stop of 18:59; THREE batches run (the USER's word: at most three, not four)

You are a RESUMED batch.  Your brief is unchanged (`scratch/<label>/prompt.md` in your worktree, or
`briefs-and-rules-for-claude-subagents/s543/<label>-prompt.md`), the rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` -- **it has ONE NEW BULLET, "THE PROBE RULE": read it before
anything else** -- and your predecessor's handover is `scratch/<label>/STOP.md` in your worktree + its WIP commits.  Read
those, then `s543/resume-s543.md` (the box rules, the END-line rule) and the sections "At MERGE-READY" and "Final report"
of `s543/resume-1128.md` (they hold for you unchanged), then this file.  Where they differ, this file wins.

| label | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | generation | task IDs | merges |
|---|---|---|---|---|---|
| s543y | `agent-a6d6fffb92ef02d64` | `a7b232dd` (CODE FINAL `b1d70f9f`), clean | v2-17400 | 5640-5659 | FIRST = MAIN-READY-121 |
| s543ac | `agent-a32c0ef97ef649354` | `e04c89a4`, no commit of its own; round directory `/home/bernt/pcl-agent-scratch/s543/round3` | none (THE ROUND measures `e7ba7cf6`) | 5680-5699 | records + baselines, when done |
| s543z | `agent-aaf7e86a5ee64a867` | `0e1c99eb` (WIP member 1 on `e04c89a4`), clean | v2-17500 | 5660-5679 | after s543y |
| s543aa | `agent-aa6afae8314abc650` | `f85acf71`, nothing done | v2-17600 | 5700-5719 | **NOT RUNNING**: relaunched when s543y has merged |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl`.  Do NOT create a new worktree.  Do not spawn subagents.
Append a line `resumed 2026-11-28 <time> <your model id>` to `$W/scratch/<label>/MODEL.txt` before anything else (execution
agents are `claude-opus-5-5`; anything else: write it, stop, report only that).

## What happened at 18:59, and what follows from it

- **One probe killed the box, not the number of batches.**  s543aa's probe `my @a; $a[time] = 1` (member #5463: a builtin
  name as an array subscript) was run under REAL perl by its probe runner as a bare `timeout 30 perl FILE` in the terminal's
  scope: an index of 1.8e9 is a 14 GB array.  The kernel killed that perl at 10.5 GB (18:59:04) and systemd failed the whole
  scope at 19:00:34 -- the reviewing session and all four agents with it.  The s513 probe rule (`probe.sh`: 2 GB / 120 s, its
  own scope) would have cost one probe.  **It is now a bullet of COMMON.md and it is MANDATORY: every perl or PCL run of a
  probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`.**  If your
  predecessor left a runner that spawns `perl` or `./runpcl` bare (`scratch/<label>/pr.pl`, `ros.pl`, `probe.pl`, a
  comparator), put `probe.sh` into its command lines BEFORE you use it.
- **No reboot**: the box is up since 15:20; `/tmp`, the cores under `~/.pcl-cache/core/` and your scratch extractions are as
  you left them.  The legs that held a slot ran in their own scopes and ENDED ON THEIR OWN: s543y's `legH` (19:02) and
  s543ac's `rerun.sh` (19:05).  The legs that were only WAITING died with their waiters and never ran (s543y's
  `everyday.sh`, s543z's `targeted.sh`, s543aa's `rosetta-run.sh`).  `HEAVY.holder*` were cleared at 20:3x; everything in
  `HEAVY.queue` above the marker line `s543 RESUMED 2026-11-28 20:3x` is stale text.
- **THREE batches run: s543y, s543ac, s543z.**  `heavy.sh` is the FOUR-SLOT script.  A batch has at most TWO bounded legs
  queued or running at a time; ONE exclusive leg (`bench` kind, everyday, a timing leg, the companion runner at `--jobs` > 1)
  queued on the box at a time -- read `HEAVY.holder` and the tail of `HEAVY.queue` first.  **Before you queue a leg read
  `free -g`: with less than 3 GB available, wait.**  `chmod +x SCRIPT && bash -n SCRIPT` before a leg is queued; never
  `nohup` a leg.
- **Main moved in RECORDS only** since your base (`f9c1e453` / `e04c89a4` -> the sha of your start message: briefs, the
  PAUSE notes, CLAUDE.md's running state, memory).  CODE is MAIN-READY-120 `e7ba7cf6`, v2-17350.  FIRST ACTION:
  `git -C "$W" rebase <the sha of your start message>`, alone in its command, no pipe after it; check its exit status;
  `git diff <sha> --stat -- Pl cl lib vendor tools` must show exactly your batch.  It moves no code and voids no log.
- A neighbour your probes find is FILED with `frequency` + `frequency_reason`; it does not extend your batch.

## s543y (FIRST: it is your merge turn already)
- The code is final (`b1d70f9f`); **nothing new is begun**.  `scratch/s543y/legH.log` is complete (the final sweep,
  ir-conform, THE FULL GATE on `b1d70f9f`: its last lines read `Files=381, Tests=12640 ... Result: PASS`): check its heavy.sh
  END line, read the sweep's `TOTAL passing` and GATE lines and the diff buckets against the baselines you edited on
  `93217e25`'s sweep (a row that moved since is edited with its cause), and ir-conform's line.
- Then, ONE exclusive leg at a time: `everyday.sh` (a warm run first; read the SECOND run), then `bench.sh` (<= 10 min; FLAG
  every row outside the noise band).  Fill the session-log's `__GATE__ __SWEEP__ __EVERYDAY__ __BENCH__` placeholders,
  commit the records, `tools/everyday-smoke.pl --record` LAST on the clean committed tree, `MERGE-READY: <sha>` as the first
  line of STOP.md, the final report.
- The task store holds your edits (#1494 #2381 #2440 #5470 #5514, new #5640-#5644) uncommitted on main: the reviewing
  session commits them at your merge.

## s543ac (THE ROUND on MAIN-READY-120)
- STOP.md's "STATE 18:5x" and `round3/round.status` are your state.  Since then: **`rerun.sh` ended at 19:05** --
  `round3/board-rerun.{tsv,rows.tsv,log}` hold the 19 files (the 13 load timeouts all finish as blessed; HTTP-Message
  `message-decode-zipbomb.t` FAIL 0 / 0, the #4322 face; the five #4643 faces).  Check each attribution log's END line
  (`attr-b1` returned rc=0 at 18:47; **`attr-t1` was queued at 18:46 and may not have ended: re-queue it if its log has no
  END line**).  Then STOP.md's OWED list from `count-board.pl` on: the counted `--diff`, every NEW row's cause, FIXED rows
  out by edit citing the merge, the dists file's lines.
- **The companion legs are EXCLUSIVE and s543y's two exclusive legs go first** (it merges first): queue `--all --quick
  --jobs 4` when `HEAVY.queue`'s tail shows s543y's `everyday.sh` and `bench.sh` ended, never beside another exclusive
  waiter; then the full companion.  Never both queued.
- s543y merges as MAIN-READY-121 while you run and has edited board and companion rows of its own (Text-CSV 50_utf8 /
  51_utf8, JSON-PP 119, `op/tr.t`, `re/charset.t`, `re/pat_advanced.t`).  You get ONE message "main is now <sha>":
  rebase, and where your edit and its edit meet on a row, its edit stands for its mover and yours describes -120; say so in
  the row's cause.  You measure `e7ba7cf6` throughout.

## s543z (the runtime and shim singles)
- **STOP.md is STALE: it says no member is started, but `0e1c99eb` is member 1 (#5502, `builtin::`) as a WIP commit**, and
  `scratch/s543z/probes/` holds its probes (`m1-table.*`, `m1-imp*.pl`) and the start of member 2's (`posix-*.txt`).  Its
  targeted leg (`legs/targeted.sh`) was queued and never ran.  So: rebase, bring STOP.md up to date from the commit and the
  probe files FIRST, run member 1's inverse (`Pl/t/builtin-01.t` must FAIL on `scratch/s543z/base`) and the targeted leg,
  then the brief's members in its order (#5506 #5516 #5471 #1716 #1475 #5511) -- the whole brief is owed, a WIP commit and a
  current STOP.md after EVERY member.
- After s543y's merge you get ONE message "main is now <sha>": rebase, keep v2-17500, regenerate the three artifacts,
  re-extract your base from that sha (it is the BASE of every bar from then on) and re-take what the brief says.

## s543aa (not running)
- Relaunched by the reviewing session when s543y has merged.  Its worktree keeps the base extraction and the member-1
  probes; `probes/m1/a02-time.pl` (the 18:59 probe) is DELETED and is not rewritten with `time`: member #5463's rows use
  bounded builtins (`length`, `abs`, `shift`, `pop`, `ord`), and `scratch/s543aa/probe.pl` spawns through `probe.sh`.
