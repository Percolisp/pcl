# s555 -- the launch messages of the batches RESUMED IN PLACE (2026-12-24 evening, the reviewing session)

Each batch stopped at the end of s554 is resumed by a NEW Opus agent in the batch's OWN worktree.  A launch message is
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
- **THE BOX (12 GB, 16 cores) WAS REBOOTED at 21:27 on 2026-12-24**: `/tmp` is empty, no process of the old session
  lives, `HEAVY.holder` is empty (a holder line you see is LIVE), `~/.pcl-cache` and `~/pcl-agent-scratch` are as they
  were.  A leg the STOP file calls "running detached" at the stop is judged by its log's END line only.
- The box is ours alone and is shared by up to SEVEN agents this session: s553r (the round), s554f (#6903), the
  instruments batch s555i, three fresh draws (s555d CPAN-D, s555c CPAN-R, s555x CPAN-X) and, at the end, s553q (the
  tip bench and the soak).  Every gate, sweep, companion, board, everyday, sample, ir-conform or corpus-diff run goes
  through `~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG CMD`, started in the BACKGROUND, ONE leg of yours
  running or queued at a time unless your section says otherwise.  A sweep is `--jobs 4`, a companion run `--jobs 1`
  with `HEAVY_BOUNDED=1`.  **An EXCLUSIVE leg (KIND `bench`) is queued only when no live `HEAVY.wait.*` ticket waits
  and no other exclusive leg waits or runs** (an exclusive waiter stops every bounded leg from starting); nothing of
  yours runs outside `heavy.sh` beside anybody's exclusive leg (read `HEAVY.holder` before a probe of more than a few
  seconds); every probe that can block starts under `timeout -k 5 N`.
- The old agent's processes were KILLED at the stop: a log's tail may show failures that are the kill, not the tree.
  A leg that was cut off is re-run WHOLE; a row is never read from a cut-off log.
- Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; no pipe after
  `git rebase`; never `git stash`; after every edit of a `.lisp` file `sbcl --script tools/check-parens.lisp FILE`.
- You never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.
  Tasks are read and written through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle), new ones in the ID
  range of your section, each with `triage`, `frequency`, `found_by` and `mechanism` (+ their reasons).
- Keep your STOP file CURRENT after every step: the session can end at ten minutes' notice, and the next agent has
  only that file.
- Your final message is the report the brief asks for, SHORT, its first line the status word of your section.
  What you could not verify is said as such.  When you wait for a leg, wait for it (the harness tells you when a
  background command ends); do not end your turn with work still owed.

## s553r -- THE ROUND (W = `/home/bernt/pcl/.claude/worktrees/agent-ad9edf8c9ea52fc1a`; R = `~/pcl-agent-scratch/s553/round9`)

Status word: `ROUND-READY: <sha>` (or `NOT READY` + why).  STOP file: `R/STOP-s553r.md`; brief:
`briefs-and-rules-for-claude-subagents/s553/s553r-start.md`; label for `MODEL.txt` and the session log: `s553r`.
Task IDs 7190-7229.  The session is **s555**: the `--done` lines you quote say `--session s555`.

What is measured stays measured: the board, the closed sets and both companion runs are of `a73a4de95` (code
MAIN-READY-162) and are not run again.  What changes:

1. **THE SAMPLES RUN ON MAIN-READY-166, not on -162 (ruled at the start of s555).**  Why: your branch is rebased on
   main, so its cause tables are -166's -- the rows of the files that -163 .. -166 fixed are out, and a -162 run would
   report every one of them as NEW; and the numbers are for "Test Status", which describes main.  So: first
   `git -C "$W" rebase main` (alone, check `$?`; main moved by records only: `377daa97f` or later), then move
   `R/sample-wt` to that same sha (`git -C R/sample-wt checkout --detach <sha>`; its code must equal `91ea2e504`:
   `git diff --stat 91ea2e504 <sha> -- Pl cl lib vendor tools` is empty), correct the sha / generation (v2-21900) /
   BEFORE lines and the `code-diff-vs-` check in every run script and warm-up script, and **warm the confined caches
   again for v2-21900** (the warm-ups of s554 were for v2-21550; bounded legs, as before).
2. **SIX samples**: cpanr, cpanrb, cpanx, pwc, pwcin and **pwcfed** (due at 4 of 4 merges; write `pwcfed-run.sh` after
   `pwcin-run.sh`; rosetta-plan 8j).  **The three CPAN runs (35-50 minutes each, one file at a time) are BOUNDED legs
   this time** (`heavy.sh s553r-<name> leg LOG SCRIPT`, not `polite.sh ... bench`), and TWO of them may run or wait at
   once: the runner uses one core, and the box has six other batches to serve.  The price is paid by a rule: **a file
   that is TIMEOUT in the run, or NEW against its cause table, is run again ALONE (one-file, confined, the box quiet or
   nearly) before it is described; both results are reported; the recorded number is the run's.**  The three PWC runs
   (about six minutes each; programs near their time limit) stay EXCLUSIVE through `polite.sh` (`ROUND-GO` exists), one
   at a time, after the CPAN runs.
3. **While the warm-ups and runs go: the companion baseline edits your STOP file lists as PARTLY** (they need no slot).
   A mover enters a baseline with its CAUSE (why), not with its merge (when): where the STOP file says "merge not
   measured" and the cause is known (uni/lower, uni/upper under #1036; comp/use row 59; io/pipe), edit with the cause
   and say "merge not isolated".  Attribution leg c2 is OPTIONAL: run it bounded only if a slot is free and nothing of
   yours waits; it is not a condition of `ROUND-READY`.  `op/current_sub.t`'s lost row is registered as you propose
   (the documented refusal; cite the `ns-` id), and one line in the report says it is a row LOST to s552c member 6.
   `re/overload.t`'s 40 failing rows get keys only where the cause was PROBED; the rest are `UNREDUCED` under one
   task of your range.
4. The rows owed with the samples: `cpanx-causes.tsv`'s four rows keyed #6485 (gone in the run = taken out citing
   it; still failing = say what fails, one-file), `cpanr-causes.tsv` List-Gen `t/06-load.t`; and s554i's note: the
   stale #6920 line of `tools/closed-set/causes-list-items.tsv`.
5. Then the bars of your STOP file (`bars.sh`, the full gate, `PCL_VERDICT_STRICT=1 prove
   Pl/t/verdict-register-01.t`, `prove Pl/t/review-calendar-01.t`), the records (session log, DECIDED, rosetta-plan
   numbers, the board review doc), and remove `R/wt/MR-*` and `R/sample-wt` (`git -C /home/bernt/pcl worktree remove`).
   In the records and the report say plainly WHICH SHA EACH NUMBER IS OF (board / closed sets / companion: -162;
   samples: -166).

THE BOX NOW: s554f's four cost legs (exclusive, about six minutes each) are queued first; your warm-ups queue behind
them at once.  Commit a WIP checkpoint after every member; the final history is yours to tidy before `ROUND-READY`.
In the report: the six steering lines with BEFORE -> AFTER, every mover with its cause, the `--done` lines ready to
run (`round-board`, `closed-sets-whole`, `round-companion-quick`, `round-companion-full` with `--commit a73a4de95`;
the six `sample-*` rows date themselves by their history rows -- say so), the tasks to CLOSE with their rows
(#6485 and what else the runs show), each leg's END line.

## s554f -- #6903 signal safe points, stage 2 (W = `/home/bernt/pcl/.claude/worktrees/agent-abc8f2c6095c2cdcf`)

Status word: `MERGE-READY: <sha>`, or `COST:` + the table, or `NOT READY` + why.  STOP file: `$W/scratch/s554f/STOP.md`
(START at its last section "STOPPED CLEAN ... START HERE"; the sections above it are the history and the RULINGS,
which hold); brief: `briefs-and-rules-for-claude-subagents/s554/s554f-prompt.md`; `docs/DECIDED.md` section s554 has
the ruled safe-point set.  Task IDs 7355-7369 (#7355 is reserved for the row-26 finding).  Generation **v2-22000**.
Your branch tip is the WIP commit `ad9448267` (parent `3db75f939` = MAIN-READY-166): NOT reviewed, no bar run.

In the order of the STOP file's "Owed":

1. **THE COST LEGS, NOW: the box is free and they go first.**  Run ALL FOUR (N = 0 2 4 6), `cost4.0` too: the box
   was rebooted, and one table must come from one boot and a quiet box (move the old `cost4.0.log` / `.tsv` aside as
   `preboot-*`, never into the table).  The variant trees are in `~/pcl-agent-scratch/s554/s554f/`; check that their
   cores still exist (`~/.pcl-cache/core`) and that each `cost4-N.sh` builds or finds what it needs BEFORE the leg
   holds the box.  One leg at a time, KIND `bench`; the round's warm-ups wait behind you, so do not sit on the queue.
   Then `bench4.pl table`.
2. **THE VERDICT IS YOURS BY THE WRITTEN BOUNDS** (LS on the eight-layout average: every `tools/bench-exec.pl` row
   <= +2 %, micro rows with a body <= +2 %, the empty loop and the call rows <= +3 %): inside them it is GO and you
   go on without asking; outside them you STOP with `COST:`, the table and which poll costs it.  A row within 0.5
   points of its bound is run once more (one more leg of two layouts) before either verdict.
3. The row-26 leg (bounded), task #7355 with the counts whatever the outcome; a fault only your tree shows is fixed
   before any bar.
4. On GO: the generation, the split into commits (a) (b) (c) (d) as the STOP file says, the three artifacts, then
   EVERY bar of the brief (none was run): ir-conform, ir-host-leak, ir-inventory, corpus-diff, emission-ab, the sweep
   at `--jobs 4`, the companion one-files (base and tree), everyday twice (read the second), Rosetta, the ten-minute
   server soak leg before / after (exclusive), `git -C "$W" rebase main` at the end (main moved by records only so
   far; if a code merge lands before you, I tell you), the full gate on the rebased tip.  The cost-flag line for
   REFERENCE and the `fixed_by` notes for #6903 #7350 #7351 #7352 (#7353 if it fell out) in the report.

In the report: the cost table (base / L / LS per row, the eight-layout average and spread), the verdict and the bound
each row was held to; the row-26 counts; each bar's steering line and END line; the guard rows that fail on the base
(by number); what you did not run or could not verify.
