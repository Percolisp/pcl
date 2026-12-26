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
