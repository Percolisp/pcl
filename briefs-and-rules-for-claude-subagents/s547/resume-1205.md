# s547 RESUME of 2026-12-05 21:0x (the reviewing session) -- the TWO fix batches stopped on order 2026-12-05 01:41, each taken from its STOP.md to MERGE-READY by a NEW agent

You are a RESUMED batch with a NEW agent: your predecessor (stopped on order, nothing half-edited) cannot be addressed
any more, so everything it knew is on disk.  Your row of the table says which batch you are.  The rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or PCL run of a
probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**; HEAVY SLOTS:
every leg through `~/pcl-agent-scratch/s513/heavy.sh`).  Read, in this order: your brief, your STOP.md,
`s543/resume-s543.md` (the box rules, the END-line rule), `s546/resume-after-stop.md` sections 2 and 4, then this file.
Where they differ, this file wins.

| label | what | brief (under `briefs-and-rules-for-claude-subagents/`) | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | handover | generation | task IDs |
|---|---|---|---|---|---|---|---|
| **s546a** | sample A's last four IN causes; ONE fix owed (#6003, the v1 seam) | `s546/s546a-prompt.md` | `agent-af96540b1520ce107` | `c42cf7bc` on `701914a6`, clean | `$W/scratch/s546a/STOP.md` | v2-18500 -> **v2-18510** (below) | 6100-6119 (none used) |
| **s546b** | kind 2's two new ordinary causes (#6040 on the PPI branch, #6041) | `s546/s546b-prompt.md` | `agent-adc6a7f4e646a29f1` | `c2c475e7` on `701914a6`, clean | `$W/scratch/s546b/STOP.md` | v2-18600 | 6120-6139 (none used) |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl` (`tools/task-triage.pl` with
`PCL_TASK_STORE=~/.claude/tasks/pcl`).  Do NOT create a new worktree.  Do not spawn subagents.  Do not push.  Do not
edit `CLAUDE.md` or `MEMORY.md`.  Append a line `resumed 2026-12-05 <time> <your model id>` to
`$W/scratch/<label>/MODEL.txt` before anything else (execution agents are `claude-opus-5-5`; anything else: write it,
stop, report only that).

## What holds for both
- **Main is `a7fd59f9`** (or one record commit later: read `git -C /home/bernt/pcl log -1`) = CODE **MAIN-READY-134
  `14d17cd8`** (generation **v2-18400**) + RECORD commits only: `git diff 701914a6..a7fd59f9` over `Pl cl lib vendor
  tools baselines` is EMPTY (checked 2026-12-05 21:0x).  So a rebase onto main brings docs, briefs and the task store
  only, and every bar your STOP.md lists as TAKEN against `701914a6` stands as taken against main.
- Numbers of main: gate 382 files / 12,807 rows PASS; sweep TOTAL passing 18,834; ir-conform 337 / 0; ir-host-leak 31;
  EVERYDAY 116 of 122; ROSETTA 626 of 650; PWC-A 450 of 472; PWC-IN 230 of 242; triage 12 ordinary + 106 rare.
- **THE BOX WAS SHUT DOWN after the stop** (up again 2026-12-05 16:35).  Nothing runs.  `HEAVY.holder` was stale and
  is EMPTIED by the reviewing session (21:0x); every line at the tail of `HEAVY.queue` is stale text of 01:0x-01:2x.
  **A leg your STOP.md calls "running at the stop" DID NOT END: it is re-taken** (s546b: both).  Anything under `/tmp`
  is gone; `~/.pcl-cache` and your `scratch/` are as they were.
- **THE SESSION is s547**: the companion runs take `PCL_SESSION=s547` (your leg scripts say s546: fix them first).
- LIGHTER PER-BATCH BARS, as in your brief: the EVERYDAY and ROSETTA runs are the merge gate's, not yours.  The
  companion `--all --quick --jobs 4` is taken ONCE, EXCLUSIVE, on your FINAL rebased tree; read its ROW DIFF; a mover
  is re-run ALONE, gets its CAUSE and is spliced row by row; a `--quick` NOT-RUN row is never a mover.
- **THE BOX RULE**: at most TWO legs of yours queued or running; after queuing a leg, verify WITHIN A MINUTE that it is
  alive (a START line, or a live waiter process behind its queue line); write your records while legs run, never block
  on a foreground wait longer than the shortest leg.  `free -g` before a leg (12 GB: under 3 GB available, wait).  A
  leg that TIMES a thing reads its SECOND run.  Never `nohup` a leg.  A leg is judged by its `heavy.sh` END line.
- An exclusive leg (`bench` kind: a PWC / PWC-IN run, the companion quick) waits for the holder and for a 1-minute load
  below 2; it is never queued while the OTHER batch's exclusive leg holds or waits unless yours is the shorter one:
  read `HEAVY.holder` and the queue's tail before every leg.  A one-file companion leg takes `HEAVY_BOUNDED=1`.
- A sample run is a first run only with a FRESH `--outdir` (#6002); `--record` from a clean tree; no `TZ`.  Fetched
  programs: confined, one confined PCL process at a time (#5880), named by sample name only, their text never in the
  repository.  A program that may run away is capped by `ulimit -v` in its own shell.
- **No probing of neighbouring spellings around a fix** (one probe table: the shapes the task names plus the ONE shape
  the fix could break).  A rare finding is ONE listed entry per family, an ordinary one a task in your ID range with a
  reproducer of your own.
- An agent cut by the account's usage limit is resumed in place: keep STOP.md current after EVERY step.

## s546a -- merges FIRST
Go on with STOP.md "Bars OWED, in order", with these rulings and changes:

1. `git rebase main` FIRST (alone in its command, no pipe, read its exit status): records only.
2. **THE OWED FIX (#6003, the v1 seam) is APPROVED as your predecessor planned it** -- in `Pl/Parser.pm`
   `_with_bucket`: asked for `definitions` while `_cur_bucket` already IS `definitions` and
   `environment->in_subroutine > 0`, the code writes to `declarations` at indent 0 and both are restored -- the nested
   NAMED sub's hoist (`_process_sub_statement`, about 7353-7368) as ONE mechanism, at the one place every v1
   compile-time emitter passes (rule 11).  Read `docs/codegen-review-s526.md` on the v1 text seam and
   `docs/declaration-ordering.md` before the edit.  Three things to settle BY MEASUREMENT, not by reading:
   - **The exception the sub hoist has**: a nested named sub stays in place when `lex_home->{_let_bound_vars}` is
     non-empty (it closes over let-bound lexicals).  A `use` closes over nothing, so the hoist takes NO such exception
     -- unless your probe of a `use` inside a v1-owned sub that sits INSIDE a block with a `my` (q3's shape) says
     otherwise.
   - **THE BREAKING SHAPE (the one probe table of this fix; perl -> base -> tree, each through probe.sh)**: a
     compile-time form inside a v1-owned sub that NAMES ONE OF THAT SUB'S LEXICALS -- `BEGIN { ... $lex ... }`,
     `use constant K => $lex`, `use lib $lex` (perl runs each at compile time and sees the lexical undefined) -- plus
     q1-q6.  **The decision rule, fixed now: a shape where base = perl and the tree is NOT perl -> the hoist is
     narrowed so that this form stays where it was (say by what test) or, when no clean test exists, STOP and report
     that one shape; a shape where base already differs from perl and the tree differs TIDILY (a perl-shaped message,
     no Lisp condition) -> ONE listed rare entry, go on; a shape the tree makes SILENTLY wrong where base was loud ->
     STOP and report.**
   - `PCL_OPT=none` must RUN identically: run q1 and q6 under it too (r6's shape takes the v1 route there).
   Guard rows in `Pl/t/decl-ordering-02.t` (an empty signature and a defaulted one under `use v5.36`, the existing
   `S6003T` module), each with its inverse on the base.
3. **THE GENERATION: bump to `v2-18510`** (inside your reserved hundred) in the same commit as the fix, and regenerate
   ALL THREE artifacts.  Reason: the module caches are keyed by the generation, and caches written by your
   intermediate tree at v2-18500 (the confined warm-up's 42 modules, `~/.pcl-cache`) hold the pre-fix emission of
   every module with a `use` inside a v1-owned sub; a run that reads one measures the old compiler.  So the confined
   warm-up is RE-TAKEN for v2-18510 before the sample runs.
4. Every code bar again on the final code, as STOP.md step 2 lists them (corpus-diff with its SILENT-DROP line,
   emission-ab lib, the wide A/B with every differing file classified -- say how many files the hoist moves and read
   the first diff of at least one per class --, the full sweep `--jobs 4`, ir-conform `--jobs 2`, ir-host-leak, the
   drop census, the eight companion one-file runs base vs tree with `HEAVY_BOUNDED=1`).
5. **PWC-A** (exclusive, fresh `--outdir`, `--record`, clean tree): BEFORE = `450 of 472` (main, cited).  **The
   intermediate row `452 of 472 -- 3b30808f` in `baselines/pwc-history.tsv` is REPLACED BY EDIT with the final run's
   row** (one row per batch; say so in the commit message).  `baselines/pwc-causes.tsv` ROW BY ROW; NEW 0 /
   UNEXPLAINED 0.
6. **PWC-IN** (exclusive, fresh `--outdir`, `--record`): BEFORE `230 of 242` (cited); `baselines/pwcin-causes.tsv` row
   by row (the five #6003 rows are expected to leave; the other seven are not yours); `prove
   Pl/t/verdict-register-01.t`.
7. The companion quick (`PCL_SESSION=s547`), the FULL gate (12,815 + the new guard rows expected), the records
   (`docs/session-log.md`: `## Session s546a` directly ABOVE `## Session 546`; the v1-seam line into DECIDED
   `## s546a` and ir-spec's interleave paragraph; `docs/rosetta-plan.md` 7h and the section 8 note), the tasks closed
   with their rows (#6003 #5757 #260 #6000), then `MERGE-READY: <sha>` as STOP.md's first line.

The reviewing session's probes of your four fixes are taken (`~/pcl-agent-scratch/s546/review/pa/a1-a4`); it re-runs
`a1` and adds one of its own after your fix.  Nothing for you to do about them.

## s546b -- merges SECOND, in TWO parts
**Part 1, now (on your tree AS IT IS: do NOT rebase yet, your base extraction and the A/B ref-tree are `701914a6`):**
- Fix the leg scripts' session name; then RE-TAKE the two legs that did not end: `legs/abwide.sh` (the wide emission
  A/B: RCDIFF must be 0; EVERY differing file's first diff is read -- **a `/` that newly opens a match where perl
  divides is this batch's silent wrong**; an identity diff of pack.t's kind is expected only where a captured file
  lexical has a sibling of another sigil: name each file) and `legs/gateset.sh` (the gate-set scan read 0 diff lines
  before the shutdown, but the leg has no END line: the whole leg again -- scan, drop census, ir-host-leak 31).
- STOP.md step 4: the seven companion one-file runs base vs tree (`HEAVY_BOUNDED=1`, `--jobs 1`); they stand.
- ir-conform `--jobs 2` on the tree (0 fail / 0 stale); it is taken again in part 2 only if the rebase moves `cl/`.
- DRAFT the records in `scratch/s546b/` (none exists): DECIDED `## s546b`, the session-log block, the
  `docs/rosetta-plan.md` 8 paragraph with `@@` for the numbers, the DONE notes of #6040 and #6041, the note on #2641.
- NOT now: the sweep, the samples, the companion quick, the full gate, the mirror.
- Then write `WAITING FOR "main is now <sha>"` as the first line of STOP.md with what is done, and report in five
  lines.  You will be continued by a message.

**Part 2, on the message "main is now <sha>" (s546a has merged; main then holds its `Pl/` and `cl/` changes at
v2-18510):** `git rebase <sha>` (alone); keep **v2-18600**; regenerate ALL THREE artifacts on the rebased tree;
corpus-diff + emission-ab lib against the NEW base (your diffs must be the same ONE file + 0 for the same reasons; the
wide A/B of part 1 then stands -- if they are NOT the same, the wide A/B is taken again); the full sweep `--jobs 4`;
ir-conform; the confined warm-up for v2-18600; **PWC-IN** (exclusive, fresh `--outdir`, `--record`, clean tree;
BEFORE = the number s546a recorded in `baselines/pwcin-history.tsv`; `pwcin/00679` and `pwcin/03774` are expected to
leave; the cause table row by row) and **PWC-A** (must HOLD s546a's recorded number: a lexer change and an identity
change are both sample-wide; NEW 0); the Rosetta run of your STOP.md step 5 is DROPPED (the merge gate takes it; your
token A/B over its 650 files read 0 changed); the companion quick (`PCL_SESSION=s547`); the FULL gate; the records
and tasks (CLOSE-WITH-ROWS); **then, and only then, THE PPI BRANCH as your STOP.md says** (fast-forward the bare
mirror's `pcl` to `3cd86dab`, move the clone's `pcl`, re-vendor as `pcl`, `Pl/t/vendor-ppi-01.t` + the canary, commit
UPSTREAM), and `MERGE-READY: <sha>`.  Give the reviewing session the PPI numbers for CLAUDE.md (commits over upstream,
groups, catalogued mis-lexes fixed).

## At MERGE-READY
`MERGE-READY: <sha>` as the first line of STOP.md.  After the report your worktree stays as it is.

## Final report (SHORT; your last message)
`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason, or the WAITING line); your model id; each bar with its
log and its `heavy.sh` END line; then
- **s546a**: the fix in three lines (what `_with_bucket` does now, the exception question's answer, the breaking-shape
  table: perl / base / tree per shape and which rule of the three applied); `PWC-A:` and `PWC-IN:` BEFORE -> AFTER
  exactly as the tool printed them; the cause tables' rows that left / stayed / are new; the wide A/B's classes; the
  companion quick's ROW DIFF and every mover with its cause; cost flags by the s536 rule (each with its number, or
  "none"); tasks filed / closed; the lines for CLAUDE.md "Test Status" and `docs/STATUS.md`.
- **s546b**: part 1 -- the wide A/B's line and every differing file with its class, the gate-set / census / host-leak
  numbers, the seven one-file runs; part 2 -- `PWC-IN:` BEFORE -> AFTER and `PWC-A:` as printed, the rows that left,
  the companion quick's movers, the mirror's new head, the PPI numbers, the lines for CLAUDE.md and STATUS.
