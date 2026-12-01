# s545 RESUME of 2026-12-01 18:1x (the reviewing session) -- the TWO batches stopped on order at 14:0x, each taken from its STOP.md to MERGE-READY by a NEW agent

You are a RESUMED batch with a NEW agent: your predecessor (stopped on order 2026-12-01 14:0x, nothing half-edited)
cannot be addressed any more, so everything it knew is on disk.  Your row of the table says which batch you are.  The
rulebook is `briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or
PCL run of a probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**;
HEAVY SLOTS: every leg through `~/pcl-agent-scratch/s513/heavy.sh`).  Read, in this order: your brief, your STOP.md,
`s543/resume-s543.md` (the box rules, the END-line rule), then this file.  Where they differ, this file wins.

| label | what | brief (all under `briefs-and-rules-for-claude-subagents/`) | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | handover | task IDs |
|---|---|---|---|---|---|---|
| **s543ah** | THE ROUND (the CPAN board's tree half + the companion) | `s543/s543ah-prompt.md` overridden by `s544/s543ah-start.md` | `agent-a28425d38a3f40648` | `7489940b` (WIP 1 over `fb856a9c`), clean but for untracked `scratch/` | `$W/scratch/s543ah/STOP.md` | 5860-5879 (none used) |
| **s544c** | THE FRESH SAMPLE (1,000 Perl Weekly Challenge programs, run ONCE) | `s544/s544c-prompt.md` -- **read MAIN's copy**: its clause 5 was corrected after your worktree's base | `agent-a0691e64abf5ef281` | `fab612a7` (one WIP commit over `d19f8c2b`), clean but for untracked `scratch/` | `$W/scratch/s544c/STOP.md` | 5880-5959 (none used) |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl` (`tools/task-triage.pl` with
`PCL_TASK_STORE=~/.claude/tasks/pcl`).  Do NOT create a new worktree.  Do not spawn subagents.  Do not push.  Do not
edit `CLAUDE.md` or `MEMORY.md`.  Append a line `resumed 2026-12-01 <time> <your model id>` to
`$W/scratch/<label>/MODEL.txt` before anything else (execution agents are `claude-opus-5-5`; anything else: write it,
stop, report only that).

## What holds for both
- **Main is `99b260e1`** = CODE **MAIN-READY-129 `fb856a9c`** (generation **v2-18100**) + RECORD commits only: since
  `fb856a9c` no file under `Pl/`, `cl/`, `lib/`, `vendor/`, `tools/` or `baselines/` moved (checked by
  `git diff fb856a9c..99b260e1 --stat` at 18:07).  `git rebase 99b260e1` FIRST (alone in its command, no pipe, read its
  exit status); it brings docs, briefs and the task store only.
- Numbers of main: gate 382 files / 12,750 rows PASS; sweep TOTAL passing 18,829; EVERYDAY 116 of 122; ROSETTA 626 of
  650; triage 11 ordinary + 107 rare.
- **Nothing ran since 14:08**: `HEAVY.holder` is empty, every line at the tail of `HEAVY.queue` is stale text from before
  the stop (also the two `s543ah` lines of 13:41 / 13:42 -- the companion quick ENDED 14:08:09, bars-1 was withdrawn).
- **THE BOX RULE (the project's owner asked why a task had waited 36 minutes; it holds for every batch from now on):**
  at most TWO legs of yours queued or running; after queuing a leg, verify WITHIN A MINUTE that it is alive (a START
  line, or a live waiter process behind its queue line); write your records while legs run, never block on a foreground
  wait longer than the shortest leg; an exclusive leg is queued as soon as your bounded ones are in, never held back for
  the other batch.  `free -g` before a leg (12 GB: under 3 GB available, wait).  A leg that TIMES a thing reads its
  SECOND run.  Never `nohup` a leg.
- TWO batches run, these two.  The reviewing session runs a record guard now and then (seconds).  **The round's
  exclusive legs come first**: s544c queues no leg and runs no probe while an exclusive leg of s543ah holds or waits
  (read `HEAVY.holder` and the queue's tail before every leg); s543ah, for its part, queues its exclusive leg behind a
  RUNNING bounded leg of s544c and does not kill it.  **ONE exception, s544c's member 2 (THE ONE RUN of the sample):
  it must not share the box with the full companion** -- a timeout under load would be counted as a failure of a
  program that is run only once.  s544c takes it when no exclusive leg holds or waits, and s543ah, if its full
  companion is ready while that run is going, waits for its END line.
- An agent cut by the account's usage limit is resumed in place: keep STOP.md current after every step.

## s543ah -- THE ROUND
- Go on with STOP.md "OWED, IN ORDER" steps 1-5 exactly as written.  The companion `--all --quick` of 13:43-14:08
  STANDS as the measurement (`~/pcl-agent-scratch/s543/round4/comp-quick.log`, END rc=1 = rows moved): 134 OK / 31 NOTAP
  / 104 XDIFF / 1 FIXTURE / 258 UNEXPLAINED of 528; ROW DIFF 4 NEW (`uni/eval.t` 3, `op/coreamp.t` 1) / 49 FIXED
  (`op/split_unicode.t` 40) / 639 UNVERIFIED / 1 LOST.  NONE of these movers is analysed: each is re-run ALONE and
  bisected over the merge trees before a baseline row moves; a NEW row is a bug FILED with its cause (or fixed rows'
  causes named by the merge that fixed them), never a count.
- **The round still measures `ed478822` (MAIN-READY-128) and says so everywhere**; -129 (s544b) is NOT in it and the
  next round covers it.  Do not re-run the board.
- **The full companion's stamps: `PCL_SESSION=s545`** (the session that runs it; the start facts' `s544` is overridden).
- The four NEW companion rows are the round's first-class finding now that `no method found` reads 0 on both
  instruments: say for each which merge moved it and whether perl's own run of the row agrees with the expectation.

## s544c -- THE FRESH SAMPLE
- Go on with STOP.md "OWED, IN ORDER" steps 1-5.  **The three rulings on the sample rule in your STOP.md are binding**
  and are the same as the corrected clause 5 / 6 / 7-8 of main's `s544/s544c-prompt.md`.
- **NOTHING IS FETCHED and the rule stays FIXED**: no look at the source repository before the pin of member 1 (not a
  browse, not an `ls-remote` "to see"); the pin is taken ONCE, written into `tools/lib/PCLRosetta.pm`, and never
  moved.  The sample's design choices (1,000 programs, three per author, the SHA-256 order, sample B = the next 1,000
  reserved unseen) are the reviewing session's and are with the project's owner for a last word while you do steps 1
  and 2: **before the fetch of step 3, read `~/pcl-agent-scratch/s545/review/SAMPLE-RULE.txt`** -- if it does not exist,
  the rule is as briefed and you fetch; if it exists, it says what changed (a number, never the method).
- The run is taken on CODE -129 (v2-18100), the tree your rebased worktree holds.  THE NUMBER goes into STOP.md before
  any diff is opened, and is reported as it is.
- The Rosetta proof run of step 2 (`ROSETTA: 626 of 650`, buckets 0) is a bounded leg; if two programs time out under
  the round's load (the two known load timeouts of s544b's records), re-take those two alone and say so.

## At MERGE-READY
`MERGE-READY: <sha>` as the first line of STOP.md.  After the report your worktree stays as it is.

## Final report (SHORT; your last message)
`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason); your model id; each bar with its log and its
`heavy.sh` END line; then
- **s543ah**: the board and companion numbers BEFORE (the round s543ac on -120) -> AFTER; every mover with its merge
  and its baseline edit; the count of NEW `no method found` rows (also if 0); tasks filed / closed; the lines for
  CLAUDE.md "Test Status" and `docs/STATUS.md`.
- **s544c**: `PWC-A: N of 1000` exactly as the tool printed it; the build's counts (candidates, refused by reason,
  authors, the stop position); the census table, silent wrongs first, each cause with the number of programs it
  breaks and ordinary / rare; tasks filed; the three lines for CLAUDE.md.
