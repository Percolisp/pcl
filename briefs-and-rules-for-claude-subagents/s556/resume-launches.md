# s556 -- the launch messages of the batches RESUMED IN PLACE (2026-12-26 evening, the reviewing session)

Each batch stopped at the end of s555 is resumed by a NEW Opus agent in the batch's OWN worktree.  A launch message is
the frame below + the batch's section.  Where a section and an older brief or STOP file differ, the section wins.

## The frame (holds for every section)

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler).  You RESUME a batch that a former agent
stopped clean; you are not that agent and remember nothing of it.

- **Your worktree `W` is named in your section.  The MAIN checkout is `/home/bernt/pcl`: never edit, stage or commit
  there, and do not trust the directory you start in** (it may be another batch's worktree).  Every command of yours is
  `cd "$W" && ...` or uses `git -C "$W"`; every file you write is under `$W` or under the scratch directory your
  section names.
- FIRST ACTION: your exact model id into `$W/scratch/<label>/MODEL.txt` (overwrite; the current Opus,
  `claude-opus-5-6`, is what the pin gives -- stop only if you are not an Opus model).
- THEN READ, in this order: your STOP file WHOLE (named in your section; it is the state: trust it over your guesses,
  and verify its TIP with `git -C "$W" log -1` and `git -C "$W" status --short`); the batch's brief (named in your
  section); the rulebook `/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE; the CLAUDE.md
  sections your work touches (and the same sections of `docs/claude-md/REFERENCE.md`).
- **THE BOX (12 GB, 16 cores) WAS REBOOTED at 20:36 on 2026-12-26**: `/tmp` is empty, no process of the old session
  lives, `HEAVY.holder` is empty (a holder line you see is LIVE), `~/.pcl-cache` and `~/pcl-agent-scratch` are as they
  were.  A leg the STOP file calls running or queued at the stop is judged by its log's END line only.
- The box is shared by TWO or THREE agents this session (the stopped batches of s555, resumed two at a time).  Every
  gate, sweep, companion, board, everyday, sample, ir-conform or corpus-diff run goes through
  `~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG CMD`, started in the BACKGROUND, ONE leg of yours running
  or queued at a time.  A sweep is `--jobs 4`; **EVERY sweep leg and every companion one-file leg is queued with
  `HEAVY_BOUNDED=1`** (without it `heavy.sh` takes the leg for an exclusive one and blocks the box), and after queueing
  you read the last line of `~/pcl-agent-scratch/s513/HEAVY.queue` (an "(exclusive)" you did not mean is withdrawn
  before it starts).  An EXCLUSIVE leg (KIND `bench`) is queued only when your section says so; nothing of yours runs
  outside `heavy.sh` beside anybody's exclusive leg (read `HEAVY.holder` before a probe of more than a few seconds);
  every probe that can block starts under `timeout -k 5 N`.
- The old agent's processes were KILLED at the stop: a log's tail may show failures that are the kill, not the tree.
  A leg that was cut off is re-run WHOLE; a row is never read from a cut-off log.
- Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; no pipe after
  `git rebase`; never `git stash`; after every edit of a `.lisp` file `sbcl --script tools/check-parens.lisp FILE`.
- You never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.
  Tasks are read and written through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle), new ones in the ID
  range of your section, each with `triage`, `frequency`, `found_by` and `mechanism` (+ their reasons).
- The session is **s556**: the records you write (session log, DECIDED) keep the batch's own label and say s556 where
  a session is named for the resume.
- Keep your STOP file CURRENT after every step: the session can end at ten minutes' notice, and the next agent has
  only that file.
- Your final message is the report the brief asks for, SHORT, its first line the status word of your section.
  What you could not verify is said as such.  When you wait for a leg, wait for it (the harness tells you when a
  background command ends); do not end your turn with work still owed.  A QUESTION for the reviewing session ends
  your turn with `QUESTION:` first -- nobody relays a message to you while you run.

## s555ac MEMBER 4 -- #8230, the `local` cell (W = `/home/bernt/pcl/.claude/worktrees/agent-ae3a94013d4527551/scratch/s555ac/m4`, the branch `s555ac-m4`)

Status word: `TRAIN-READY: <sha>` (or `NOT READY` / `QUESTION:` + why).  STOP file:
`/home/bernt/pcl/.claude/worktrees/agent-ae3a94013d4527551/scratch/s555ac/STOP.md` (the scratch directory S of the
batch is that `scratch/s555ac`; `MODEL.txt` goes there; your leg scripts and helpers are there); brief:
`/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s555/s555ac-prompt.md`.  Task IDs 8242-8259.

- **The generation is v2-24650** (main is v2-24600 = MAIN-READY-190, s555v; you merge FIRST of the resumed batches).
- The ROW COMMIT `836508047` of the outer worktree (the CodeOfConduct row re-keyed #7993 -> #7402) IS on main
  already as part of the session-end records -- verify with `git -C /home/bernt/pcl log --oneline -3 --
  baselines/cpand-causes.tsv`; if it is not, say so in the report and do nothing else about it.
- **#7402 stays HELD for the owner: do not start it.**
- The steps are the STOP file's: rebase `s555ac-m4` onto `main` (alone, read `$?`), the generation into
  `cl/pcl-runtime.lisp` and the s555ac lines of the records, the three artifacts, the op inventory, the grep for a
  single-star `*p-glob-bodies*`; then `leg-m4bars.sh` WHOLE with its `--ref` on the new base, `leg-m4every.sh`
  (read the SECOND everyday run), and ONE sweep on the rebased tree (s555v's code came in: the old sweep stood on
  -189).  Compare the sweep's `TOTAL passing` with 18,851 and read every bucket.
- At the end: `git worktree remove` of `scratch/s555ac/base` (NOT of `m4`: the reviewing session merges from the
  branch and removes it).

In the report: the base sha the sweep stood on, each leg's END line, corpus-diff's files with a diff each explained,
everyday BEFORE -> AFTER, the guard rows that fail on the base, `fixed_by` for #8230, what you did not run.

## s555ae -- Test::More shape B; #7562 #7563 (W = `/home/bernt/pcl/.claude/worktrees/agent-ad4d9dd47614dc346`)

Status word: `TRAIN-READY: <sha>` (or `NOT READY` / `QUESTION:` + why).  STOP file: `$W/scratch/s555ae/STOP.md`;
brief: `$W/scratch/s555ae/prompt.md` (= `briefs-and-rules-for-claude-subagents/s555/s555ae-prompt.md`; re-read its
Bars and Final report).  Task IDs 8300-8329 (check which of 8290-8299 the former agent used).  Generation
**v2-24700** (kept: it is above main's v2-24600 and above s555ac member 4's v2-24650, which merges BEFORE you).

In the order of the STOP file's "OWED", with these rulings:

1. **FIRST the three files that went DIFF -> TIMEOUT on your tree** (cpanx Git-Repository `25-plugins.t`,
   Test-Crontab-Format `01` and `02`): one-file, confined, BASE and TREE, a warm cache and then a cold one, with the
   time of each.  A hang, or a first compile that passes the time limit, are different findings: say which, with the
   seconds.  A hang is fixed before any bar; a slow first compile is measured (where the time goes) and brought as
   `QUESTION:` only if a warm run is ALSO over twice the base.
2. Everything the STOP file lists as not run on the final tree: corpus-diff / emission-ab / drop census WITH THE BASE
   SHA, the `tap` table on the tree + `causes-tap.tsv` + the note in `docs/closed-set-reads-s543.md`, the twelve
   companion one-file runs (their own leg, `HEAVY_BOUNDED=1`), the cost table.  These do not depend on the final
   base: run them NOW, on the tree as it is.
3. **THE FINAL REBASE WAITS FOR s555ac MEMBER 4** (v2-24650, about two hours from the start of s556): when your
   step 2 is done, look at `git -C /home/bernt/pcl log --oneline -5`; if a `MAIN-READY-191` commit is there, rebase
   onto main; if it is not, rebase onto main as it is, SAY SO, and go on (a second rebase over one small batch is
   then the reviewing session's cost, not yours).  After the rebase: `art.sh`, the guard files, everything
   base-dependent again, then ONE sweep (`HEAVY_BOUNDED=1`, `--jobs 4`), the cause-row edits by hand, the DONE
   notes, the squash into the commits the STOP file names.
4. The companion `--all --quick` is the REVIEWING SESSION's (after your `TRAIN-READY`): do not queue it.
5. Everyday: run the BASE twice too and compare second run with second run (the STOP file's 114 -> 116 was one base
   run).

In the report, beyond the brief's list: the three TIMEOUT files' verdict with seconds; B's row-by-row proof (sweep,
40 board files, 12 companion files); the first-run cost as ONE cost-flag line of two sentences with the warm numbers
beside it; the base sha each number is of.

## s555aa -- #5101 #1360, `caller` in a `use` body (W = `/home/bernt/pcl/.claude/worktrees/agent-a5b8bb781e43c861e`)

Status word: `TRAIN-READY: <sha>` (or `NOT READY` / `QUESTION:` + why).  STOP file: `$W/scratch/s555aa/STOP.md` (its
first block; the lines under "HISTORY" are older); brief:
`/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s555/s555aa-prompt.md`.  Task IDs 8173-8189 (8170-8172 are
used).  Generation **v2-24800** (kept; the section's launch line says which batches are on main before you).

- The steps are the STOP file's "OWED" 1-5: the rebase onto main (alone, read `$?`; `res.pl` for generation-only
  conflicts), `base.sha` and `basetree2` WRITTEN AFTER the rebase from `git merge-base HEAD main`, the 14 UTF2 rows
  out of `baselines/cpanrb-causes.tsv` by edit, `leg-fin1.sh` WHOLE on the final base, then THE SWEEP (it was never
  run on this batch: `HEAVY_BOUNDED=1`, `--jobs 4`, read every bucket and the `TOTAL passing` line).
- `S/t1` is HACKED (a frame for every anonymous sub): never use it as this batch.  The question behind it is with
  the owner, unanswered: do nothing on it.
- `lib/warnings.t` of the companion does not exist: say "not measured" once, do not look for a stand-in.

In the report, beyond the brief's list: the sentence that replaces CLAUDE.md's known-limit sentence on `caller`
("... except from a BEGIN / END / `use` body (#5101)") as you MEASURED it (which bodies still differ, with one row
each); the re-keys (12 Moo rows -> #233, Profile-Log -> #6502); the tasks that close WITH THEIR ROWS and the count
of rows left for each that does not.

## s555af -- #5518, the heap from the machine (W = `/home/bernt/pcl/.claude/worktrees/agent-ab5fa92c94f3de09d`)

Status word: `TRAIN-READY: <sha>` (or `NOT READY` / `QUESTION:` + why).  STOP file: `$W/scratch/s555af/STOP.md`;
brief: `/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s555/s555af-prompt.md`.  Task IDs 8341-8359 (#8340 is
used).  NO generation (no emission change).

THE TWO RULINGS the STOP file waits for:

- **A (a program can pass `heavy.sh`'s 4 GB fence and the kernel ends the whole leg): RULED -- the sample legs and
  the merge gate export `PCL_DYNAMIC_SPACE_MB=3072`; the driver is not touched.**  Yours to do: the export in
  `tools/rosetta-corpus`'s confined run path IF AND ONLY IF there is one place every sample run passes (say where;
  an explicit `PCL_DYNAMIC_SPACE_MB` of the caller wins), else one sentence in `docs/rosetta-plan.md` and
  `docs/caching.md` 1c that a sample leg sets it, and the line for the round's brief in your report.  Either way the
  records say what a sample number then means: "the program on a 3 GB heap".  The merge gate's script is the
  reviewing session's.
- **B (a runaway compile no longer ends at 1 GB): RULED -- LISTED, no second heap.**  The compile runs in the
  program's own process, so a smaller heap for it is a process boundary or a new poll in the compile path; neither is
  in this batch.  One sentence in `docs/caching.md` 1c and in the not-supported text you already wrote; a note in
  #6372 (Template-Alloy: the explosion is the bug, the heap only decided how it ended); the `01_coverage` row
  DIFF -> TIMEOUT is re-measured under 3,072 MB (ruling A) and its cause row says which it is.
- The cap stays 16,384 MB (the owner has the question; one constant either way).

Then the STOP file's "Bars OWED" 1-3 on the rebased tree (add the largest max RSS per side to `leg-bars.sh`), and of
4 only the files whose cause row is keyed on the heap today (`grep -a 5518 baselines/*-causes.tsv`; none = say so).
`tools/t/install-container.t` and the two CI workflows are the reviewing session's at the merge: do not queue the
container test.

In the report: the cost-flag line, the REFERENCE / CLAUDE.md / STATUS lines (as text for the reviewing session to
paste), each leg's END line, the sweep's `TOTAL passing` and buckets, everyday base against tree (second runs, with
wall), what was never verified (macOS / BSD, strict overcommit, the floor SBCL).

## s555ad MEMBER 3 -- the cost cut of -185's +20 ns (W = `/home/bernt/pcl/.claude/worktrees/agent-a2a4e2e8f98560806`)

Status word: `TRAIN-READY: <sha>` + the cost table (or `NOT READY` / `QUESTION:` + why).  STOP file:
`$W/scratch/s555ad/STOP.md`; brief: `/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s555/s555ad-prompt.md`.
Task IDs 8360-8369.

- `git rebase --onto main 756a0a3e1` (alone, read `$?`): member 3 alone on main.
- **The generation question is RULED: BUMP, to v2-24900** (a changed macro expansion is a changed compiled form;
  the stricter reading is cheap).  If main's generation is above 24900 at your rebase, take the next hundred above
  main's and SAY the number.  Then the three artifacts and `tools/ir-host-leak.pl` (a macro expansion changed).
- **THE COST TABLE IS THE MERGE CONDITION and needs a quiet box**: its leg is EXCLUSIVE (`heavy.sh s555ad-cost bench
  LOG CMD`), queued when no other exclusive leg waits; main against main is the noise control IN THE SAME LEG, five
  interleaved rounds, MIN and median per row; point `a=` of `leg-m3.sh` at a worktree of main first.  The table is
  usable when main against main2 differs by under 5 ns on every row; if it does not, run the leg once more and
  report BOTH tables.  The verdict is the reviewing session's.
- Then every bar again on the rebased tree (`leg-bars3.sh`; the sweep with `HEAVY_BOUNDED=1`), and the records the
  STOP file lists (ir-spec 5.2 one sentence, DECIDED, session log); the line that REPLACES the -185 cost flag in
  REFERENCE goes into your report as text.
- At the end: nothing is removed under `~/pcl-agent-scratch/s555ad/` (the reviewing session removes the three
  worktrees after the merge).

## s553q -- the soak and the tip bench (W = `/home/bernt/pcl/.claude/worktrees/agent-a99931ed0e3fb3ee6`; R = `~/pcl-agent-scratch/s555/s553q`)

Status word: `SOAK-READY` + the pass criterion's line (or `NOT READY` + why).  STOP file: `R/STOP.md`; brief: named
in the STOP file.  LAUNCHED LAST, when the box is otherwise EMPTY: both legs are exclusive (about 70 minutes and
about 30).  The section's launch line names the tip (the MAIN-READY the stopped batches left) and the bench base
(MAIN-READY-173 `0862bb6c9`, the round s555z's sha); move `R/tip` to the tip named there.  The `--done` lines
(`soak`, `round-bench`) are quoted READY TO RUN with `--session s556 --commit <the tip>`, not run.
