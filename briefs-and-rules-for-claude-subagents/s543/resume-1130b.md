# s543 RESUME of 2026-11-30, second pair (the reviewing session, 20:0x) -- s543ab and s543ae; TWO batches run (the default)

You are a RESUMED batch.  Your brief is unchanged (`scratch/<label>/prompt.md` in your worktree, or
`briefs-and-rules-for-claude-subagents/s543/<label>-prompt.md`), the rulebook is
`briefs-and-rules-for-claude-subagents/s473/COMMON.md` (**its bullet "THE PROBE RULE" first: every perl or PCL run of a
probe file, also from inside your own runner script, goes through `~/pcl-agent-scratch/s513/probe.sh`**), and your
predecessor's handover is `scratch/<label>/STOP.md` in your worktree + its commits.  Read those, then
`s543/resume-s543.md` (the box rules, the END-line rule) and the sections "At MERGE-READY" and "Final report" of
`s543/resume-1128.md` (they hold for you unchanged), then this file.  Where they differ, this file wins.

| label | worktree `W` (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | generation | task IDs | state |
|---|---|---|---|---|---|
| s543ab | `agent-a3d720e80ea64669a` | `8694f1aa`, clean | v2-17700 | 5720-5739 | RUNS; merges FIRST = MAIN-READY-124 |
| s543ae | `agent-abef10c3552514fd9` | `1390e886`, no commit | v2-17800 only if a member changes emission | 5770-5789 | RUNS; merges SECOND = MAIN-READY-125, rebased onto s543ab's merge |

You were started in the main checkout, NOT in your worktree: `cd "$W"` first and use absolute paths.  `/home/bernt/pcl`
(main) is read-only for you; tasks go through `~/.claude/tasks/pcl` (and `tools/task-triage.pl` is run with
`PCL_TASK_STORE=~/.claude/tasks/pcl`: from a worktree it otherwise reads the stale copy).  Do NOT create a new worktree.
Do not spawn subagents.  Append a line `resumed 2026-11-30 <time> <your model id>` to `$W/scratch/<label>/MODEL.txt`
before anything else (execution agents are `claude-opus-5-5`; anything else: write it, stop, report only that).

## The box
- The box was rebooted at 19:17 today; `~/.pcl-cache` survived.  Everything in `HEAVY.queue` above the marker
  `s543 RESUMED 2026-11-30 19:3x` is stale text.  A leg that TIMES a thing (everyday, the bench) is preceded by one
  untimed warm-up run of the same runner in the same leg script, or reads its SECOND run.
- TWO batches run.  `heavy.sh` is the four-slot script, unchanged.  A batch has at most TWO bounded legs queued or
  running; ONE exclusive leg queued on the box at a time -- read `HEAVY.holder` and the tail of `HEAVY.queue` first; while
  the other batch's exclusive leg holds or waits, run no probe and queue nothing (write records then).  Before you queue
  a leg read `free -g` (the box has 12 GB): with less than 3 GB available, wait.  `chmod +x SCRIPT && bash -n SCRIPT`
  before a leg is queued; never `nohup` a leg.
- **MAIN MOVED IN CODE since your base: s543aa is merged = MAIN-READY-123 `01737c52`, generation v2-17600** (the
  expression and lowering singles: `Pl/ExprToCL.pm`, `Pl/PExpr.pm`, `Pl/PExpr/StringInterpolation.pm`, `Pl/Parser.pm`,
  `Pl/Parser2.pm` 14 lines, `cl/pcl-runtime.lisp` 29 lines, the three artifacts; its section is in
  `docs/session-log.md`), and s543ad (`tools/closed-set/`, a doc; no code).  **Numbers of main now, THE BASE OF EVERY BAR:
  gate 382 files / 12,696 rows PASS, sweep TOTAL passing 18,826 GATE clean, EVERYDAY 116 of 122, ROSETTA 622 of 650
  (buckets 0), ir-conform 337 / 0 alone (case 118-io times out under load: #5661, `use POSIX` costs seconds uncached),
  triage 16 ordinary + 90 rare.**  The sha to rebase onto is the one in your start message.
- **FIRST ACTION: the rebase onto that sha**, alone in its command, no pipe after it; check its exit status; keep YOUR
  generation number (it is above main's); on a conflict in the generation line or an artifact keep yours and
  regenerate ALL THREE artifacts on the rebased tree; `git diff <sha> --stat -- Pl cl lib vendor tools` must show exactly
  your batch.  Then re-make your base extraction (`git archive <sha>` into `scratch/<label>/base`) and re-point your leg
  scripts at it.  **Every bar taken before this rebase is HISTORY, not a bar** (the base's code changed): the end bars
  are taken ONCE, on the rebased final tree.
- A neighbour your probes find is FILED with `frequency` + `frequency_reason`; it does not extend your batch.
- **No new fix work is begun by anyone** beyond what your brief's members name.

## s543ab (FIRST to merge)
- **RULINGS for member 3 (#5505), from the hand-over:** (i) `Pl/t/parser2-02.t` row 159 -- the split
  (`_split_my_comma_tail`) must NOT apply to the last significant statement of a unit whose value is used: an eval text,
  a `do FILE`, a required file.  There the loud refusal stays, and the inverse row stays as it is.  A program file's last
  statement has no reader: the split may apply there if you can tell the unit kinds apart at that point; if you cannot,
  skip the last significant statement of EVERY unit and say so.  (ii) row 3 -- an EXPECTATION REWRITE by the rule: the
  new text is perl-probed, the edit STRENGTHENS the row (`$aa` is the only let-bound name and no `$bb` / `$cc` binding
  is emitted), and a guard row lands in the same commit; the behaviour is unchanged.  Do NOT narrow the split to keep
  `:box`.
- Then, in order: the rebase's fallout (members 1-4 re-probed on the rebased tree: each member's guard rows + its probe
  set, perl -> base -> tree), the FULL gate, the sweep (ITS gate) + ir-conform, corpus-diff (READ its SILENT-DROP line) +
  the lib A/B + the wide A/B, the module A/B, the gate-set scan over both populations (members 3 and 4 REMOVE refusals:
  also grep `Pl/t` for each removed refusal's message text), the companion one-file runs of your BEFORE list on base
  and tree, Rosetta (BEFORE = 622 on main; 0015 / 0033 are slow programs -- warm the module cache with one untimed run of
  each after the generation bump before the corpus run, and say so), then the exclusive legs ONE AT A TIME: EVERYDAY (the
  second run; BEFORE 116 of 122), the bench (flag every row outside the noise band), `everyday --record` LAST on the
  clean committed tree.  The task DONE notes from `scratch/s543ab/tasks/*.done` go into the store when the gate is green;
  the tasks are closed by the reviewing session.
- **TWO REVIEW POINTS the reviewing session reads at your merge -- put the material into STOP.md, do not decide them:**
  (a) member 1 (#2644) puts a per-load fresh cell into every module with a captured top-level no-initialiser `my` (42
  sites in 17 of 147 modules at the stop): list the 17 modules with their site counts and show THREE of the sites as
  before / after emitted text, and say what a module load now costs for them (a number, measured, or "not measurable"
  with the reason).  (b) member 2 (#5507) rewrites a state-bearing signature sub into the plain spelling ALSO under
  `PCL_OPT=none`: say exactly which pass does it, whether it is a named entry of `Pl/Passes.pm`, and why it cannot be
  switched off (CLAUDE.md "Pipeline": `PCL_OPT=none` must RUN identically -- a correctness rewrite outside the named
  optimizations is legal only if the unrewritten form is WRONG, not merely slower; show the probe that says which).
- #5330 (which you appended to) does not reproduce any more by s543ad's matrix (`tools/closed-set/results/local-final.tsv`,
  its reproducer agrees with perl): re-probe it on your rebased tree and write the result into the task -- a close
  candidate for your merge.
- `Pl/t/use-base-phase-01.t` row 2 fails under load 17-20 (#4904; alone 3 of 3): if your full gate shows it, re-run that
  file alone and say so; it is not yours.
- Final report: the shape of `s543/resume-1128.md` "Final report", plus the two review points' material in five lines
  each.

## s543ae (SECOND to merge)
- STOP.md is your state: member 1 (#5680) is `scratch/s543ae/wip-m1.patch` -- apply it on the rebased tree (s543aa
  changed 29 lines of `cl/pcl-runtime.lisp`: a reject is resolved by hand, then `sbcl --script tools/check-parens.lisp`),
  its guard row, its targeted gate, the companion file `op/tie_fetch_count.t`; file its four neighbours.  Then members
  2-5 of your brief (#5664, #5646, #5384, #5642) in the brief's order.
- Your BEFORE leg is VOID: re-queue `legs/before.sh` on the NEW base extraction first (add member 3's `re/` list to it as
  STOP.md says).  BEFORE numbers for the instruments you do not re-run are main's, above.
- You merge AFTER s543ab: when it merges you get ONE message "main is now <sha>" -- rebase onto it then (it touches
  `Pl/Parser2.pm` and adds `p-my-cell` to `cl/pcl-runtime.lisp`), and take your END bars (the full gate, the sweep,
  ir-conform, EVERYDAY, the bench, `--record`) only AFTER that rebase.  Until then: the members, their targeted gates,
  their probes, bounded legs.  If you are done with the members before the message arrives, write your records and wait
  by reporting `WAITING FOR MAIN` as your final message (you are resumed with the sha).
- The two cost members (#5664 `POSIX::floor` in a loop +100.7 %, #5646 `/\bWORD\b/` on ASCII text +24.4 %) are judged by
  the bench BEFORE -> AFTER of exactly those rows, quoted with perl's own time from the same run.
- Final report: the shape of `s543/resume-1128.md` "Final report".
