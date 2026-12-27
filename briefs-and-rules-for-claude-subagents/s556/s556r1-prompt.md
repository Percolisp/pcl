# s556r1 -- DRAW ROUND 1 OF KIND 3 (`CPAN-R4`): the first of the FOUR budgeted draw-and-fix rounds of the accepted details plan (`docs/details-plan-s556.md` 1c (4), 1f) for CPAN distributions with core-only dependencies.  A build, ONE run and a census: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX (the fix batch is cut from your census by the reviewing session).  Task IDs **8620-8649**.  No generation.

You are an EXECUTION agent (the current Opus as pinned by the launcher, today `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler; the main checkout is `/home/bernt/pcl`, never edited by you).  **FIRST ACTION:** your exact model id into `$W/scratch/s556r1/MODEL.txt`.  `$W` = the NEW isolated worktree the launcher gave you (`git rev-parse --show-toplevel` there; `cd "$W" && ...` or `git -C "$W"` every time).  FIRST `git -C "$W" rebase main` (alone in its command, no pipe; check the exit status); write the sha and the generation into `scratch/s556r1/STOP.md` before you edit anything and keep that file current after EVERY step.  You NEVER set a task `completed`, never push, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Perl for every script (no `unless`).

**THE FRAME OF THIS BATCH IS `briefs-and-rules-for-claude-subagents/s555/s555c-prompt.md`** (the second fresh draw's brief, itself framed on `s553/s553d-prompt.md`: read BOTH WHOLE, and everything they tell you to read first; for THE BOX read `s556/s556b-prompt.md`'s paragraph of that name with your label), with `s555c` read as `s556r1`, `cpanrc` as **`cpanrd`**, `CPAN-R3` as **`CPAN-R4`**, and the clauses below in place of its clauses of the same number.  Then read `docs/rosetta-plan.md` section 9m WHOLE (what the last draw built and how it was written down; your section is the next free letter of section 9) and `docs/details-plan-s556.md` sections 0, 1 and 3 WHOLE: you are the first measurement of the plan's finish line for this kind.

## What changes against s555c's brief

2. **The part walked is first hex digit e.**  **f stays RESERVED**: never fetched, read, run, counted by name or listed.  Everything else of the frame is spent.  SAY IN YOUR REPORT what is left for rounds 3 and 4 of this kind after f (the plan budgets four rounds): how many unread candidates f holds by the walk's own rate, and what a NEW frame would be (a later snapshot of the same index minus every name of this one is the obvious candidate: say its size if one cheap request gives it; do not build it).
3. Refusals as in s555c's clause 3, by the tables AS THEY ARE ON YOUR BASE (now also `cpandb-corpus.tsv`, `cpanxb-corpus.tsv`, `cpanrc-corpus.tsv`).  The kind-4 round (s556r2, `cpandc`) builds closures while you walk: its tables are not yours to read.
4. The descriptor `cpanrd` differs from `cpanrc`'s in its name, its label, its digit.  s556r2 adds a descriptor to the same two tool files right now: small edits, one place each; at a rebase keep EVERY descriptor.
5. The run is taken on YOUR base as rebased at your start: say its MAIN-READY number, sha and generation (it must include s556e = MAIN-READY-196; if s555ae has merged, -197).  Otherwise as s555c's clause 5.

## The reading, FIXED HERE before the run (the reviewing session, 2026-12-27)

Known first runs of this kind on unread distributions: CPAN-R2 70.1 % (89 of 127), CPAN-R3 76.6 % (98 of 128).  One standard deviation at N about 130 is about 4 points.

| CPAN-R4's first run | reading |
|---|---|
| **81 % or more** | above the last fresh draw by a standard deviation: the fixes since carry |
| **68 % or less** | two under it: something regressed or CPAN-R3 was lucky -- the census says which (a `fixed-key` row is named in the report's first lines) |
| between | the level of an unread distribution of this kind is about 75 %, now three times measured |

**AND THE NUMBER THE PLAN IS JUDGED BY (new; `docs/details-plan-s556.md` 3a, 3f, 9a):** the count of **NEW ORDINARY SILENT WRONGS** your census files -- "new" as section 3a defines it (an ordinary silent wrong the census FILED, with a row of its own or found behind one), "ordinary" judged as the plan's rule 1c (3) says (a spelling a program met: this draw IS a program meeting it, so a silent wrong that changes what a distribution's test prints is ordinary unless the spelling is in `docs/not-supported.md` or needs an unusual operand -- say the reason per task in its `frequency_reason`).  The two draws before you found 7 in 255 units (2.7 per 100; interval 1.1 - 5.7).  You ADD YOUR LINE to the table of `tools/draw-forecast.pl` and quote its output for the kind: the rate over the three draws, and how many further units with at most one find would show "below 3 per 100".  You do not argue the number.

## The census: what is added

As s555c's, and:
- **EVERY silent wrong of the draw is filed** (ordinary or rare, your range) with its reproducer, perl's output and PCL's; a LOUD cause that breaks ONE distribution and whose spelling is rare is a ROW of `baselines/cpanrd-causes.tsv` and NOT a task (the plan's rule 1c (3)); a loud cause that breaks two or more is a task.
- **The head for the fix batch, in your report**: the causes ordered by distributions they break, each with ordinary / rare, silent / loud, the task id, and the piece of PCL (`mechanism`); mark which belong to one of the five structural changes of the plan (bareword #7073 -- in flight as s556s1 --, binding #7302, import #7300, place #7072, term reducer #7670): those are NOT fixed one by one, they are evidence for the order.
- The origin table as before (listed / open-key / new), and beside it the same table for CPAN-R3's first census.

## Records, bars, report

As s555c's, with `docs/rosetta-plan.md` the next free letter of section 9 ("Draw round 1 of the budget (CPAN-R4, s556r1)"), `docs/details-plan-s556.md` a NEW section 10 "The rounds" with ONE row for this round (kind, units, identical, new ordinary silent wrongs, the rate so far, what the rule of 9a says) -- if s556r2 has made the section, add your row --, `docs/DECIDED.md` `## s556r1`, `docs/session-log.md`.  The full gate once at the end through `HEAVY_BOUNDED=1 ... heavy.sh s556r1-gate leg` ONLY IF a tool or a baseline that a gate file reads changed (say which).  Final report SHORT: `MERGE-READY: <sha>` first; the model id; the base; `CPAN-R4: n of N` and `files:`; the reading by the table; NEW ORDINARY SILENT WRONGS: the count, the tasks, the forecast tool's line; the head for the fix batch (ten lines at most); what is left of the frame; tasks filed; what you did not run.
