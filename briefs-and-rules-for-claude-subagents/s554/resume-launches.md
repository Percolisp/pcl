# s554 -- the launch messages of the batches RESUMED IN PLACE (2026-12-24, the reviewing session)

Each stopped batch of s553 is resumed by a NEW Opus agent in the batch's OWN worktree.  A launch message is the
frame below + the batch's section.  Where a section and an older brief differ, the section wins.

## The frame (holds for every section)

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler).  You RESUME a batch that a
former agent stopped clean; you are not that agent and remember nothing of it.

- **Your worktree `W` is named in your section.  You start in `/home/bernt/pcl` (the MAIN checkout): never edit,
  stage or commit there.**  Every command of yours is `cd "$W" && ...` or uses `git -C "$W"`; every file you write
  is under `$W` or under the scratch directory your section names.
- FIRST ACTION: your exact model id into `$W/scratch/<label>/MODEL.txt` (overwrite; the current Opus,
  `claude-opus-5-6`, is what the pin gives -- stop only if you are not an Opus model).
- THEN READ, in this order: `$W/scratch/<label>/STOP.md` WHOLE (it is the state; trust it over your guesses, and
  verify its TIP with `git -C "$W" log -1` and `git -C "$W" status --short`); the batch's brief
  (`briefs-and-rules-for-claude-subagents/s553/<label>-prompt.md`, for the round `s553/s553r-start.md`); the
  rulebook `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE; the CLAUDE.md sections your work touches
  (and the same sections of `docs/claude-md/REFERENCE.md`).
- THE BOX (12 GB) is ours alone today and is shared by SIX agents: s553r (the round: board lanes, then EXCLUSIVE
  companion and sample legs), s553g, s553i, s553h, s553e, and later an instruments batch.  Every gate, sweep,
  companion, board, everyday, sample, ir-conform or corpus-diff run goes through
  `~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG CMD`, started in the BACKGROUND, ONE leg of yours
  running or queued at a time (the round: as its STOP.md says).  A sweep is `--jobs 4`, a companion run `--jobs 1`
  with `HEAVY_BOUNDED=1` unless your section says otherwise.  The holder file was emptied by hand at 2026-12-24's
  start (four dead lines of the stopped session): a holder line you see now is LIVE.
- The old agent's processes were KILLED at the stop: a log's tail may show failures that are the kill, not the
  tree.  A leg that was cut off is re-run WHOLE; a row is never read from a cut-off log.
- Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; no pipe after
  `git rebase`; never `git stash`; after every edit of a `.lisp` file `sbcl --script tools/check-parens.lisp FILE`.
- You never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.
  Tasks are read and written through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle), new ones in the ID
  range of your brief, each with `triage`, `frequency`, `found_by` and `mechanism` (+ their reasons).
- Keep `$W/scratch/<label>/STOP.md` CURRENT after every step: the session can end at ten minutes' notice, and the
  next agent has only that file.
- Your final message is the report the brief asks for, SHORT, its first line the status word of your section.
  What you could not verify is said as such.  When you wait for a leg, wait for it (the harness tells you when a
  background command ends); do not end your turn with work still owed.

## s553g -- the LAST train member, MAIN-READY-163 (W = `/home/bernt/pcl/.claude/worktrees/agent-a99a442ea451026ec`)

Status word: `MERGE-READY: <sha>` or `NOT READY`.  Main's code is still `8499c9ba1`; main's tip moved by records
only (`git -C "$W" rebase main` now, alone, check `$?`; nothing under `Pl/`, `cl/`, `lib/` changed on main).  Then
the four bars your STOP.md names, on the rebased tip (`scratch/s553g/bars/all.sh 5gate 2sweep 6conf 3samples`):
expected gate PASS, sweep TOTAL 18,843, everyday 116, Rosetta 627.  READ AGAIN the rows the cut-off gate log
showed failing (`print-mod: first run`, "expected: 'built'").  PWC-A (STOP.md item 2 and "Left" 2): do NOT take
the box for it -- the round runs PWC-A on -162 and your six TIMEOUT programs are compared there; instead run the
six programs (00046 00093 01447 04122 00113 02257) ALONE, one at a time, base and tree, in ONE bounded leg, and
report the twelve times and results.  **YOUR SWEEP IS THE TRAIN'S TIP SWEEP: quote its `TOTAL passing` line and
every bucket.**  If a bar is red and the cause is yours: fix, guard row, repeat what the fix can move, and SAY in
the report that the tip changed (s553i is stacked on your tip `f33e1f279`'s rebase).  Announce your tip as soon
as the gate and the sweep are green: write the sha to `~/pcl-agent-scratch/s554/TIP-s553g` (create the
directory); s553i reads it.

## s553e -- the CPAN-D rows of -160 (W = `/home/bernt/pcl/.claude/worktrees/agent-a8ef7572ee8d070b0`)

Status word: `CPAND-ROWS: <sha>`.  Your STOP.md's LEFT list, items 1-6, as written.  RULED for item 2: Fondation
`04-priority.t` -- its row LEAVES (identical in the whole run and twice alone; cite the run); Mooish-Base
`base.t` -- the row STAYS keyed #6710 if pass 2 is identical (a first-run-only difference is what the row says),
and leaves only if #6710's own reproducer no longer differs (one probe; say which).  `01-load.t` and
`000-report-versions-tiny.t`: no cause row; read their own times out of `cpand-all` and put the two numbers in
the report.  The Mooish-Base pass runs on YOUR tree as it is (before the rebase), through heavy.sh.  After the
rebase on main the commit holds ONLY `baselines/cpand-causes.tsv` and `baselines/cpand-history.tsv`.  Short batch:
no gate beyond `PCL_VERDICT_STRICT=1 PCL_TASK_STORE=$HOME/.claude/tasks/pcl prove Pl/t/verdict-register-01.t` and
`prove Pl/t/review-calendar-01.t`.  In the report: the exact line
`tools/review-calendar.pl --done sample-cpand --session s554 --commit 1e5cc943` if the history row is appended.

## s553r -- THE ROUND on -162 (W = `/home/bernt/pcl/.claude/worktrees/agent-ad9edf8c9ea52fc1a`; R = `~/pcl-agent-scratch/s553/round9`)

Status word: `ROUND-READY: <sha>`.  The round STAYS on `a73a4de95` (code MAIN-READY-162); -163 is not in it.
Your STOP.md's REMAINS list, 1-7, in its order (the launch order of s553: board, closed sets, companion quick,
companion full, samples cpanr / cpanrb / cpanx / pwc / pwcin; NOT cpand -- s553e's whole run on -160 is the
newest and its rows land separately).  Changes of this session:
- **The session is s554 now.**  The `--done` lines you quote say `--session s554`; the scripts' `PCL_SESSION`
  stays as it is written (the stamps name the round, not the day).
- **THE ROUND IS THE FIRST PRIORITY OF THE BOX** (the calendar's grace ends with this session).  The other agents
  run bounded legs (gates, one sweep each, samples of their own): your board lanes share slots with them; before
  an EXCLUSIVE leg read `HEAVY.holder` and let ONE queued leg of the others through between two of yours, as
  `near-end.sh` does.
- The four dead holder lines (one was `s553r-board-c`) are removed.
- s553g's report gave CPAN-D's #6850 / #6848 rows: member (c) of the rows owed is NOT yours.
- Commit a WIP checkpoint after every member; the final history is yours to tidy before `ROUND-READY`.

## s553i -- the loud causes, runtime half (W = `/home/bernt/pcl/.claude/worktrees/agent-a03795e95f24c33b9`)

Status word: `TRAIN-READY: <sha>` or `NOT READY`.  **STACKED on s553g:** s553g's tip is `f33e1f279` now and may
move once (it repeats its bars).  Do the STOP.md steps that do not need the final base FIRST (step 2 Mail-Action,
step 3 the closed-set check, `tools/corpus-diff.pl a73a4de95` for condition (b)); when
`~/pcl-agent-scratch/s554/TIP-s553g` exists, `git -C "$W" rebase <that sha>` (alone, `$?`), the three artifacts,
`Pl/t/artifact-staleness-01.t`, the conflict notes of your STOP.md -- and only then the long bars (the companion
`--all --quick` BOUNDED at `--jobs 1`, a.sh, c.sh, the sweep, the gate), each on the rebased tip.  If the file is
not there when the early steps are done, rebase onto `f33e1f279` and start the bars; should the file later name
another sha, rebase once more and repeat the gate and what the diff between the two shas can move (say so).
Your generation stays v2-21800.  Announce your tip in `~/pcl-agent-scratch/s554/TIP-s553i` when gate and sweep
are green: s553h stacks on it.

## s553h -- the loud causes, compiler half (W = `/home/bernt/pcl/.claude/worktrees/agent-a25581b1fbdad4bea`)

Status word: `TRAIN-READY: <sha>` or `NOT READY`.  Members 3, 4, 5, 6 in the order of your STOP.md's NEXT line
(finish 5's probe; guards + the targeted gate for 4 and 5; then 3; then 6), on your present base -- one commit a
member, each guard row failing on the base.  Member 5's comma-inside-the-arm shape (`$c ? not $v, 5 : 6`):
measure it on the BASE alone first; if the base drops it too it is a rare shape -- file it (`frequency` rare),
do not chase it.  Members 1 (#6849) and 2 (#7000) start only when `~/pcl-agent-scratch/s554/TIP-s553g` exists:
then `git -C "$W" rebase <that sha>` and read s553g's evidence in task 6849 first.  **Before your final bars:**
rebase onto the sha in `~/pcl-agent-scratch/s554/TIP-s553i` if it exists (the train is g -> i -> h), else onto
s553g's; generation v2-21700 is yours -- if s553i (v2-21800) is under you, take **v2-21900** instead and say so.
Read the docs your STOP.md lists as STILL TO READ before the member that needs each.  The bars are the brief's
(corpus-diff with every diff explained, emission-ab, ir-host-leak, ir-conform, the sweep at `--jobs 4`, the
companion one-files of the files your members name, everyday twice, Rosetta, the full gate at the end).
