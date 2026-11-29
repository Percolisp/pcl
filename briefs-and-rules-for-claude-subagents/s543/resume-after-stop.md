# s543 -- HAND-OVER at the session's end (2026-11-29 12:2x; the USER ended the session) -- NEXT ACTION for the next reviewing session

Verify first that nothing runs (`pgrep -af 'sbcl|prove|sweep|run-perl-suite'`, `cat ~/pcl-agent-scratch/s513/HEAVY.holder*`; the queue's
last line is the stop).  Main = `origin/main` = CODE **MAIN-READY-122 `12128893`** (s543z, generation v2-17500) + the round s543ac's
baselines + record commits.  CI: green on the s543z merge push (`8ee2e25e`; the 21-minute run was a slow runner, the repeat took 11.5);
**the runs of the last two pushes (`3781959b` the round, `1390e886`) were still in progress at the stop: read them first.**  Numbers =
CLAUDE.md "Test Status".  The morning in order: `s543/PAUSE-s543.md`, the sections from "2026-11-29 09:5x" on.  The previous hand-over:
`git show c0b31d94:briefs-and-rules-for-claude-subagents/s543/resume-after-stop.md`.

## 1. THE DIRECTION (the USER, 2026-11-29, after #5740's step-1 report) -- and what the morning measured about it

The USER's reading, which the numbers support: the token level is stable, the regex residue is a listed set, and **the bugs are edge
cases of expressions and of what the builtins do**; a clean-up of the structure should both shrink the code and stop the stream.
**Agreed plan: finish what is in flight, then go deep on the structure for a session or two.**  What "the structure" is -- READ #3694
BEFORE SAYING WHAT IS LEFT (the reviewing session first told the USER the binder was barely started; wrong, corrected the same morning):

* DONE: both checkers and FOUR binder ports (the requalifier s533b, the capture gate + promoter s533d, the span s535a, the renames
  s539b); the token level on the PPI branch; the statement classifier; `local`'s structured lowering.
* OPEN: **1b the builtin class table** (`docs/parser-review-s525.md` section 4; `handle_subcalls` 1,827 lines, the bar is under 600);
  **the codegen review's C2, the v1 text seam** (`docs/codegen-review-s526.md` section 12: `use` / `no` / `require`, BEGIN, the
  SIGNATURED subs, loop-modifier statements; `Pl/Parser.pm` is 12,165 lines); C3 (facts on binding ids); 1c's residue.
* **MEASURED this morning (PAUSE 11:4x): where the session's fixes landed** -- `cl/pcl-runtime.lisp` +3,787 lines, `Pl/Parser2.pm`
  +1,468, `lib/` +825, `Pl/ExprToCL.pm` +474, `Pl/PExpr.pm` +390, **the v1 path `Pl/Parser.pm` +102**.  The seam is a size win, not a
  bug cure; `local` and the eval scope kept producing neighbours in code that was already restructured.
* **MEASURED by s543ad (the closed-set reads; all counts in `tools/closed-set/results/*-final.tsv` on its branch):**
  - **A, the named operators: 2,991 cells, 2,522 SAME, 243 finding cells on 20 tasks.  ONE extent rule per class would make 51 of the
    243 SAME (21 %).**  The rest: a builtin's RUN-TIME answer 75, the filehandle slot 40, context 33, the call-or-string decision on a
    word 32, override handling 12.  73 names disagree with perl's class (42 named unaries PCL keeps single-operand = #5751; 27 with no
    entry; `chomp` / `chop`; `glob` / `getprotobynumber`).  The prototype rule alone mispredicts toke.c for 22 names.
  - **B, the overload keys: 777 cells, 373 differing, 227 of them ONE rule** -- perl dies "Operation ...: no method found" and PCL
    computes a value (#960 #1915 #3880 each describe it).  Six keys are never dispatched (`&.=` `^.=` `|.=` `qr` `${}` `<>`).
  - **C, `local`: 1,103 cells, 334 differing on NINE causes** -- five of the six open tasks reproduced (#5512 118 cells, #5381 53,
    #5382 32, #5702 28, #5251 28; #5330 does NOT reproduce any more), four further causes (69 cells, the largest: the value and the
    targets of a `local` used as an expression, 50).  The family's residue is finite and listed now.
* **So, the reviewing session's proposal for the deep work (to be put to the USER with these numbers, not started on its own):**
  (1) 1b, but sized honestly: the class table is 21 % of the operand findings -- it is worth doing for the CODE (1,827 lines) and those
  51 cells, and s543ad's static TSV (`builtins-static.tsv`: perl-class / proto-class / pcl-class per name) IS its table; (2) the larger
  operand buckets are ONE-RULE candidates of their own, in the s543n style: the filehandle slot (40 cells), overload's no-method rule
  (227 cells, three tasks), a word as call-or-string (32); (3) "a builtin's run-time answer" (75 cells) is breadth -- the matrix is the
  instrument, run again after each runtime batch; (4) `local`: nine causes, decide port-or-list with the cell counts above (#5740 step 2).

## 2. FOUR STOPPED BATCHES (resume each IN ITS WORKTREE under `.claude/worktrees/`; each STOP.md has the recipe)

| label | worktree | HEAD at the stop | base | state | owed |
|---|---|---|---|---|---|
| **s543aa** (expression and lowering singles, v2-17600) | `agent-aa6afae8314abc650` | `93db5f03`, 11 commits, clean | `25acbf98` (= -122's code) | all members done, WIP 8 KEPT; EVERY code bar taken on the rebased tree, each log with its END line: **full gate 382 files / 12,696 rows PASS** (`legs/gate-final.log`), sweep 18,826 GATE clean, **ROSETTA 614 -> 622 of 650**, wide A/B 174 DIFF / RCDIFF 0 (= the per-member union), gate-set scan 0 lines, companion 0 / 0 / 0, ir-conform 336 / 1 (case 118-io, a 30 s timeout under load 22; alone 3 of 3) | `legs/everyday.sh` (exclusive; the SECOND run), `legs/bench.sh` (exclusive), the session-log section (draft `scratch/s543aa/notes/session2.md`, its table counts corrected per STOP.md), the rebase onto main, `everyday --record` LAST, MERGE-READY.  **THE REVIEW POINT IS ANSWERED, and RULED: member 6 is ACCEPTED.**  The WIP 9 hunk alone moves 8 cells (16 under `PCL_OPT=none`), all TO perl's answer, and zero emission sites in the wide A/B.  The 20 cells (14 under none) where the tree differs from perl and from the base are member 6's: the non-last operands of a comma TAIL whose context perl knows at compile time (a do / eval block in scalar context, a grep / sort block, a do-FILE / eval-string unit) ran in LIST on the base, run in SCALAR on the tree, and in VOID in perl -- visible only through `defined wantarray` in such an operand; filed #5704 (rare).  One wrong answer became a less wrong one: not a regression that holds the merge.  At the merge still run the review probes of the comma and the list assignment (perl -> main -> tree). |
| **s543ab** (scoping singles, v2-17700) | `agent-a3d720e80ea64669a` | `8694f1aa`, 9 commits | `25acbf98` | members 1 2 4 done; **member 3 (#5505) DONE BUT BROKEN: the full gate failed on two rows of `Pl/t/parser2-02.t`** | **RULINGS for the resume:** (i) row 159 -- the split must NOT apply to the last significant statement of a unit whose value is used (an eval text, a `do FILE`, a required file): keep the loud refusal there; the inverse row stays as it is.  (ii) row 3 -- an expectation rewrite by the rule (perl-probed, strengthened: `$aa` is the only let-bound name, plus a guard row); the behaviour is unchanged.  Then the gate, the sweep (ITS gate), the rest of its bars (EVERYDAY and the bench were never queued), the DONE notes (drafted in `scratch/s543ab/tasks/`), the rebase onto s543aa's merge.  Its stop report: **ROSETTA 614 -> 618** (the four programs `same`; 0015 / 0033 time out under load 22 with a cold module cache on base and tree alike), sweep 18,826 GATE clean, wide A/B RCDIFF 0.  **Two more review points at its merge:** member 1 (#2644) puts a per-load fresh cell into every module with a captured top-level no-initialiser `my` (42 sites in 17 of 147 modules: read three); member 2 (#5507) rewrites a state-bearing signature sub into the plain spelling also under `PCL_OPT=none` -- a correctness rewrite outside the named optimizations: check it against the `PCL_OPT=none` contract. |
| **s543ad** (the closed-set reads; measurement only) | `agent-a9fd0a152c481f079` | `f0b3e806`, 2 commits | `25acbf98` | all three matrices run to their END lines and reduced to cause keys; #5750-#5760 filed, nine known tasks appended | file #5761-#5766 (reserved, no task file yet), append B's and C's cells to the known tasks, finish `docs/closed-set-reads-s543.md` with its "What a ported rule would cover" section, the records, the three guard tests, rebase, MERGE-READY.  SHORT: an hour. |
| **s543ae** (runtime batch: #5680 #5664 #5646 #5384 #5642) | `agent-abef10c3552514fd9` | `1390e886`, no commit | `1390e886` | member 1 (#5680) half done as `scratch/s543ae/wip-m1.patch` (one inline `%p-fh-operand`: a tied scalar read once, its value through the one handle resolver; 92-row FETCH table = perl but one kind); four neighbours to file | apply the patch, its guard row and gate, the companion file, members 2-5, the bars.  Its BEFORE leg is VOID (re-queue). |

**Merge order: s543ad whenever it reports (no code under `Pl/` `cl/` `lib/`), s543aa after its review point, then s543ab rebased onto it,
s543ae last.**  Resume by a start message in the shape of `s543/resume-1129.md` (worktree, sha, "read COMMON.md's probe rule, your
STOP.md, your brief"); model `opus` pinned, `MODEL.txt` appended.  **The default is TWO subtasks at a time** (four was the USER's word for
the session of 2026-11-29 only).  At each merge: the list of `PAUSE-s543.md` "2026-11-28 16:5x" (review probes perl -> main -> tree
through `probe.sh` and NOT while an exclusive leg holds the box; fast-forward; `review/merge-gate.sh <N>` through `heavy.sh`; the
records -- `review/apply-status-122.pl`, `records-122.pl`, `close-122.pl` are this morning's shape; CLOSE-WITH-ROWS after grepping the
cause columns of `baselines/*.tsv`; push; the CI run; "main is now <sha>").

## 3. Open with the USER
* The two questions of the step-1 report: step 2 of #5740 for which rows (now with s543ad's cell counts), and whether a rare neighbour
  is still filed one by one or a family gets ONE listed-divergence entry.  s543ad shows the second works: 285 + 373 + 334 differing
  cells came down to about forty cause keys.
* Section 1's proposal for the deep work: not yet said to the USER in this form.
* Cost flags of the morning: #5664 (`POSIX::floor` in a loop +100.7 %; in s543ae), and the older #5646.
* The older list in memory's STATE line (`\K` / `\b{wb}` / `\g{-N}` ruled IN, the corpus is 650, the flip.t trade-off, the 22 programs
  on a not-supported id, #1876, the 39 `decision` tasks).

## 4. Housekeeping
* Main's task store holds uncommitted files of the four stopped batches (#5704-#5706, #5720-#5723, #5750-#5760 and appended older
  tasks): they go in with each batch's merge.  `tools/task-triage.pl` on the live store therefore reads 19 ordinary + 86 rare, more than
  the committed store.
* `Pl/t/use-base-phase-01.t` row 2 fails under load 17-20 (#4904, third sighting; alone 3 of 3): four batches' legs at once reach that
  load -- with two batches it did not show.
* **`use POSIX` through `./runpcl` (the uncached development runner): 2.8 s on -121, 6.7 s on main** (measured at the stop on a quiet box; a trivial program 0.5 s; through `./pcl`, the cached runner, 0.2 s warm on main against 0.1 s).  It is what timed out ir-conform's case 118-io under load, and it taxes every probe and every gate row that loads POSIX uncached.  Cause: s543z's `lib/POSIX.pm` (perl's whole export list) on the superlinear transpile of #5661 -- a candidate for the next runtime batch, with s543ae's #5664.
* The reviewing session ran fifteen review probes beside the round's exclusive companion leg (noticed afterwards; no compared row
  moved).  The box rule stands: read `HEAVY.holder` before a probe.
