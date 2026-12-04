# s546 RESUME of 2026-12-04 22:0x (the reviewing session) -- the THREE batches stopped on order 2026-12-02 00:5x, each taken from its STOP.md to MERGE-READY by a NEW agent

You are a RESUMED batch with a NEW agent: your predecessor (stopped on order, nothing half-edited) cannot be addressed
any more, so everything it knew is on disk.  Your row of the table says which batch you are.  The rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or PCL run of a
probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**; HEAVY SLOTS:
every leg through `~/pcl-agent-scratch/s513/heavy.sh`).  Read, in this order: your brief, your STOP.md,
`s543/resume-s543.md` (the box rules, the END-line rule), `s545/resume-after-stop.md` sections 2, 4 and 6, then this
file.  Where they differ, this file wins.

| label | what | brief (under `briefs-and-rules-for-claude-subagents/`) | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | handover | task IDs |
|---|---|---|---|---|---|---|
| **s545b** | the fresh sample's two large causes + #5882 (v2-18300) | `s545/s545b-prompt.md` | `agent-a736696885744b012` | `4b3154b4` on `bee1fb0a`, clean | `$W/scratch/s545b/STOP.md` | 6000-6019 (used 6000 6001) |
| **s545c** | the fresh sample's seven small causes (v2-18400) | `s545/s545c-prompt.md` | `agent-a26511304ca9ddf60` | `21584d19` on `bd11b41e`, clean | `$W/scratch/s545c/STOP.md` | 6020-6039 (none used) |
| **s545d** | the next KIND of sample: scripts that refer to input (tooling, the one run, the census) | `s545/s545d-prompt.md` | `agent-a9a338d7992442109` | `b272af35` on `97e182f9`, clean | `$W/scratch/s545d/STOP.md` | 6040-6099 (none used) |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl` (`tools/task-triage.pl` with
`PCL_TASK_STORE=~/.claude/tasks/pcl`).  Do NOT create a new worktree.  Do not spawn subagents.  Do not push.  Do not
edit `CLAUDE.md` or `MEMORY.md`.  Append a line `resumed 2026-12-04 <time> <your model id>` to
`$W/scratch/<label>/MODEL.txt` before anything else (execution agents are `claude-opus-5-5`; anything else: write it,
stop, report only that).

## What holds for all three
- **Main is `a4c8720e`** (or one record commit later: read `git -C /home/bernt/pcl log -1`) = CODE **MAIN-READY-131
  `b71c3dcd`** (generation **v2-18200**) + RECORD commits only: since `b71c3dcd` no file under `Pl/`, `cl/`, `lib/`,
  `vendor/`, `tools/` or `baselines/` moved (checked 2026-12-04 21:5x).  `git rebase main` FIRST (alone in its command,
  no pipe, read its exit status); it brings docs, briefs and the task store only, so every bar your STOP.md lists as
  TAKEN stands.
- Numbers of main: gate 382 files / 12,767 rows PASS; sweep TOTAL passing 18,834; EVERYDAY 116 of 122; ROSETTA 626 of
  650; PWC-A 386 of 472; triage 17 ordinary + 106 rare.
- **Nothing ran since 2026-12-02 01:13**: `HEAVY.holder` is empty; every line at the tail of `HEAVY.queue` is stale
  text from before the stop.  The legs your STOP.md calls "running at the stop" all ENDED and are judged in
  `s545/resume-after-stop.md` section 6 (s545c's gate and sweep STAND; s545b's board leg STANDS; s545d's reducer proof
  is ACCEPTED: it is NOT re-taken).
- **THE DATE.  Today is 2026-12-04: the `TZ=Etc/GMT+12` trick in your STOP.md and in your `legs/pwc-after.sh` is DEAD.**
  The ruling on #6001 (`s545/resume-after-stop.md` section 2, last paragraph) is what holds: the corpus runner sets
  `T2_RAND_SEED` to ONE fixed value for BOTH sides (perl's expectation and PCL's run).  **s545b implements it** (below);
  s545c and s545d get it by their rebase and never work around the date themselves.
- **LIGHTER PER-BATCH BARS (the method review's decision 5, in force by default):** the EVERYDAY run and the ROSETTA run
  are taken by the reviewing session at the merge gate.  A batch no longer owes them; a Rosetta run your STOP.md lists
  as taken stands as extra evidence.  (s545d's Rosetta PROOF of its tool change is a different thing and stays owed.)
- **THE COMPANION `--all --quick --jobs 4` (decision 4, in force by default: at every code merge):** s545b and s545c
  each take it ONCE, EXCLUSIVE, on their FINAL rebased tree, `PCL_SESSION=s546` -- that tree is main's code after the
  fast-forward, so the run stands as the merge's.  Read its ROW DIFF; a mover is re-run ALONE, gets its CAUSE, and is
  spliced into the baseline row by row; a `--quick` NOT-RUN row is never a mover.
- **THE BOX RULE**: at most TWO legs of yours queued or running; after queuing a leg, verify WITHIN A MINUTE that it is
  alive (a START line, or a live waiter process behind its queue line); write your records while legs run, never block
  on a foreground wait longer than the shortest leg.  `free -g` before a leg (12 GB: under 3 GB available, wait).  A leg
  that TIMES a thing reads its SECOND run.  Never `nohup` a leg.  A leg is judged by its `heavy.sh` END line.
- TWO batches run at a time (s545b and s545c first; s545d takes the slot that frees first).  An exclusive leg (`bench`
  kind: a PWC run, the companion quick, a re-bench, s545d's build) waits for the holder and is never queued while
  another batch's exclusive leg holds or waits unless yours is the shorter one; read `HEAVY.holder` and the queue's tail
  before every leg.
- A program that may run away is capped by `ulimit -v` in its own shell, never by a cgroup limit expected to fire.
  Fetched programs: confined, one confined PCL process at a time (#5880), named by sample name only, their text never
  in the repository.
- **No probing of neighbouring spellings around a fix** (one probe: the shape the fix could break).  A rare finding is
  ONE listed entry per family, an ordinary one a task in your ID range with a reproducer of your own.
- An agent cut by the account's usage limit is resumed in place: keep STOP.md current after EVERY step.

## s545b -- merges FIRST
Go on with STOP.md "OWED, IN ORDER" with these changes:
1. Step 1: the rebase brings records only; v2-18300 stays; the artifacts stay (verify with
   `prove Pl/t/artifact-staleness-01.t`).
2. **NEW, before step 3: the #6001 ruling, as a small change of the corpus runner.**  First MEASURE (perl only,
   probe.sh, a Test2::V0 program of your own): what perl prints with `T2_RAND_SEED=<value>` set (the note names its
   source) and that the tree's Test2 run prints the same line.  Then: the runner (`tools/rosetta-corpus` /
   `tools/lib/PCLRosetta.pm`, in the ONE place that builds the child environment -- s545d's worktree MOVED that
   function into `tools/lib/PCLEveryday.pm`, so keep the edit to a few lines it can carry over at its rebase) sets
   `T2_RAND_SEED` to one fixed value for the admission's perl runs, the expectation and the PCL run alike; the 24
   programs' `.expect` files are re-recorded under it (perl only, CONFINED, one at a time), their manifest hashes change
   BY EDIT in `baselines/pwc-corpus.tsv` keyed #6001; `tools/rosetta-corpus --corpus pwc verify` rc 0; a row in
   `tools/t/rosetta-corpus.t` that fails without the variable; the rule written into `docs/rosetta-plan.md` 7a; #6001
   closed with its note.  **CHECK: BEFORE on the base extraction under the new environment must still read
   `PWC-A: 386 of 472`** (the 24 fail there anyway: Test2 did not run).  If it does not, stop and report.  Any OTHER
   program whose expectation holds the date: the drift pass names it and it is judged `drifted`, not `differ` -- say
   how many.
3. Step 3 (PWC-A AFTER, exclusive, `--record` from a clean tree): WITHOUT any `TZ`; fix `legs/pwc-after.sh` first.
   Then `baselines/pwc-causes.tsv` BY HAND as your STOP.md says; buckets NEW 0 / UNEXPLAINED 0.
4. Step 4 (EVERYDAY): DROPPED (the merge gate takes it).
5. Step 5 (the companion quick): as above, `PCL_SESSION=s546`, on the final tree.  Step 6 (the docstring): do it.
6. Step 7 the FULL gate, step 8 the records (the session-log block goes above `## Session s544c` or wherever the
   newest s545 block sits now: newest first), tasks #4282 #5881 #5882 closed with their rows; `prove
   Pl/t/verdict-register-01.t`.  The sweep's `length.t 13 -> 9 planned row(s)` line is s545a's (#5642): leave it, name
   it in the report.

## s545c -- merges SECOND, in TWO parts
**Part 1, now (on your tree as it is, after the record-only rebase):**
- STOP.md step 6b FIRST: the member-7 RE-BENCH (`legs/m7-bench.sh`, bench kind, best of 5, wall + CPU) and the decision
  rule AS WRITTEN BEFORE IT (kept by the letter when the brief's three shapes pass; the generic path reported, FLAGGED
  over 5 %, reverted and LISTED over about 10 %).  A revert is a code change: then steps 1 and 2 (gate, sweep) are owed
  again in part 2 anyway.
- Step 4 (ir-conform + the companion one-file runs of the five `op/` files, base vs snapF).
- The records that do not depend on the PWC number: `decided-m7.txt` into DECIDED, the session-log block, the task
  DONE notes' texts.  Commit.
- NOT now: step 3 (dropped: the merge gate takes EVERYDAY and ROSETTA), steps 5 and 6a (the warm-up and PWC-A AFTER:
  part 2).
- Then write `WAITING FOR "main is now <sha>"` as the first line of STOP.md with what is done, and report in five
  lines.  You will be continued by a message.

**Part 2, on the message "main is now <sha>" (s545b has merged):** `git rebase <sha>` (alone); keep v2-18400;
regenerate ALL THREE artifacts on the rebased tree; then, because main moved in `Pl/` AND `cl/`: corpus-diff +
emission-ab against the NEW base (your diffs must be the same 3 + 5 files for the same reasons), the FULL gate, the
sweep (`--jobs 4`), ir-conform, the confined warm-up for v2-18400, **PWC-A AFTER under the runner's `T2_RAND_SEED`
(no `TZ`; `--record`, clean tree) with BEFORE = the number s545b recorded in `baselines/pwc-history.tsv`**, the cause
table by hand (your STOP.md's eight programs are expected to leave; say what `pwc/01911` reads now), the companion
quick (above), the remaining records, the tasks closed with their rows, `MERGE-READY: <sha>`.

**For the review (not yours to change now):** `Pl/t/rename-binder-01.t` row 16 was rewritten; put into your report, in
four lines: the old text, the new text, perl's output of each, and which row of the same commit GUARDS the divergence
the old text hid (the expectation-rewrite rule).  If no row guards it, add one (a row that pins what `sort { $a <=> $b }`
does beside a lexical `my $b`, as far as perl defines it without the address).

## s545d -- starts when a slot frees; its ONE RUN waits for "main is now <sha>: take the run"
- STOP.md "OWED, IN ORDER" from step 1; **step 2 is CANCELLED** (the proof is accepted; do not `rm` `rproof*`).
- Step 3 the build (EXCLUSIVE) and step 4 the blind parse check now; then `WAITING FOR THE RUN ORDER` and a five-line
  report.  You will be continued by a message after s545b AND s545c have merged.
- **The date hole (#6001) meets your admission too**: after your later rebase the runner carries `T2_RAND_SEED` (it
  arrives with s545b's merge; your `child_env` move must keep it -- resolve that conflict by hand and re-run
  `prove tools/t/rosetta-corpus.t`).  **The build of step 3 is taken on today's tree, WITHOUT that variable: so a
  Test2 program admitted today carries today's date in its expectation.**  Do not solve this by waiting: count them
  (a word test of the admitted `.expect` files for `Seeded srand`), and at the run order re-record exactly those under
  the variable, perl only, confined, manifest hashes by edit keyed #6001 -- the same procedure s545b writes into
  `docs/rosetta-plan.md` 7a.  Any other date in an expectation: the drift pass, judged `drifted`.

## At MERGE-READY
`MERGE-READY: <sha>` as the first line of STOP.md.  After the report your worktree stays as it is.

## Final report (SHORT; your last message)
`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason, or the WAITING line); your model id; each bar with its
log and its `heavy.sh` END line; then
- **s545b**: `PWC-A:` BEFORE -> AFTER exactly as the tool printed them; what `T2_RAND_SEED` prints under perl and
  under PCL; the 24 re-recorded programs (count, and how many are identical AFTER); the cause table's rows that left /
  stayed / are new; the companion quick's ROW DIFF and every mover with its cause; tasks filed / closed; the lines for
  CLAUDE.md "Test Status" and `docs/STATUS.md`.
- **s545c**: the re-bench table and the decision; `PWC-A:` BEFORE -> AFTER; the rows that left the cause table; the
  row-16 note; the companion quick's movers; cost flags by the s536 rule (each with its number); the lines for
  CLAUDE.md and STATUS.
- **s545d**: the build's counts (STOP.md step 3's list), the `Seeded srand` count, the parse check's leg (END line
  only: it stays blind); later `PWC-IN: n of N` exactly as printed, the census table (silent first; each cause with
  the number of programs it breaks, its origin (a)-(e), ordinary / rare), the reducer's slips, the parse check's four
  numbers, tasks filed, the lines for CLAUDE.md.
