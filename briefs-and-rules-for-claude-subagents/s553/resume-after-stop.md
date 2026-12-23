# s553 ENDED 2026-12-23 about 09:10 on the owner's word (ten minutes' notice) -- HOW s554 STARTS

**Start by `briefs-and-rules-for-claude-subagents/session-start.md`** (the calendar, ONE instruments batch, then fixes); then this file; `s553/PAUSE-s553.md` has the running notes of the whole session (its last two sections are the newest).

## Main

**MAIN-READY-162** = code `8499c9ba1`, generation **v2-21550**; tip = the last records commit (pushed).  s553 merged -155 .. -162 (s552e, s553b, s553a, s552i, s552h, s553e, s553f, s553c) and, without a number, s553x (CPAN-X), s553d (CPAN-R2), s553m (task mechanisms), s553k (the review calendar), s553t (the closed-set tables), s553p (the #6760 design study).  Numbers = `CLAUDE.md` "Test Status": gate 383 files / 13,280 rows; Rosetta 627 of 650; everyday 116 of 122; sweep 18,842 (measured by the batches before their rebases: NO sweep has run on the tip); CPAN-D 50 of 94 on main's tables (s553e's whole run on -160 reads **56 of 94, files 257 of 372** -- rows not landed); **6 ordinary silent wrongs** (#860 #6848 #7090 #7091 fixed on s553g's branch, #6485 fixed with four CPAN-X rows open, #6903 needs a design) + 156 rare.  CI green through -161; READ the CI of -162's push first.

## Stopped clean, each resumed IN PLACE by a NEW Opus agent told to read its `scratch/<label>/STOP.md` first (a stopped agent is not reachable by SendMessage from a new session)

| batch | worktree `.claude/worktrees/` | state | what is left |
|---|---|---|---|
| **s553g** (-163, the last train member; v2-21600) | `agent-a99a442ea451026ec` | five members committed and rebased on `8499c9ba1`: #7090 #7091 #7050 #6850 #6848 (b)(c) + #860 (+ #486); its first final bars found a red, it fixed it (`f33e1f279`) and was REPEATING its bars when stopped: tip `f33e1f279` (the earlier bars on `622334e4c` found ONE regression of its own, `zlib-01` and Archive-Tar-Compress, fixed in the tip); the repeat gate was cut off midway; the sweep, ir-conform + closed sets, everyday + Rosetta NEVER started on this tip | repeat the cut-off bars, `MERGE-READY`, then: my probes, `git -C W rebase main`, ff, `HEAVY_FRONT=1 ... merge-gate.sh 163`, `~/pcl-agent-scratch/s553/review/status-bump.pl 163 SHA v2-21600 s553g ROWS`, its cost flag (a first-call cell per element reached through a reference, +0.11 us once per element; reading calls SAME), close #7090 #7091 #7050 #6850 #6848 #860 #486 after the row check.  ITS SWEEP IS THE TRAIN'S TIP SWEEP |
| **s553e** (merged as -160; rows owed) | `agent-a8ef7572ee8d070b0` | the WHOLE CPAN-D run on -160 is done: 56 of 94 / files 257 of 372; tip `553e9bdd1` = a WIP commit on `1e5cc943` (cause-table edits, no history row); only the second alone re-run of `Mooish-Base/t/base.t` was cut off (the first was identical to perl) | ONE commit `CPAND-ROWS` (cause-table edits, the restored Test-CheckDeps row keyed #4886, the history row), ff; then close #6623 #6621 #6624 #6627 #6724; archive the worktree |
| **s553r THE ROUND** (measures `a73a4de95` = -162) | `agent-ad9edf8c9ea52fc1a`; `~/pcl-agent-scratch/s553/round9/` | board chunks f, e, d DONE (END rc=0, not yet compared with s551r); chunk c CUT OFF (re-run whole); b, a, g and everything after the board not started; nothing committed; `HEAVY.holder` may list a dead `s553r-board-c` line | the rest of the board, closed sets `--record`, companion quick + full, CPAN-R, CPAN-R2, CPAN-X, PWC-A, PWC-IN, the rows owed by name (start note `s553/s553r-start.md`).  **THE CALENDAR'S GRACE FOR THE ROUND ENDS AT s554: `Pl/t/review-calendar-01.t` goes RED at s554's start unless the grace is moved by a ruling or the round is finished FIRST** -- resume it before anything else |
| **s553i** (v2-21800; the loud causes, runtime half) | `agent-a03795e95f24c33b9` | all five members committed (#6974=#6996, #6984, #6995, #6860, #6884: the cause is ONE call in `Pl/Parser.pm` `register_unit_overlay`, granted on three conditions; its scan went 1 -> 0) ; tip `dcfd2b5fc`; the companion `--all --quick` was cut off in `mro/`; sweep, full gate, Rosetta, companion one-files, corpus-diff NEVER ran; condition (b) half met (emission-ab 88 files SAME, corpus-diff owed) | its bars (the companion `--all --quick` BOUNDED at `--jobs 1`), `TRAIN-READY`, rebase over -163 |
| **s553h** (v2-21700; the loud causes, compiler half) | `agent-a25581b1fbdad4bea` | WIP commit `6251790e7` on `af2a9d51c`: code for member 4 (its probe matches perl) and member 5 (`$c ? not $v, 5 : 6` still drops; 88 of 117 probe lines unmeasured); member 6 reproduced on the base only, 3 read only, 1 and 2 not started; no guard rows, no bars | members 3 4 5 6 first; members 1 (#6849: TEN CPAN-D Mojolicious rows) and 2 (#7000) only after s553g is on main |

WRITTEN, NOT LAUNCHED: **s553q** (`s553/s553q-prompt.md`): the tip bench (base `51f0cc23` vs tip, three rounds, a base-vs-base noise floor, control cores) + the one-hour soak with the per-request route; it turns every PROVISIONAL / NOT MEASURED cost-flag line of REFERENCE into a measured one.  Launch it when s553g is on main and the round's exclusive legs leave room.

## For the owner -- asked, NOT answered (nothing here is approved)

1. `docs/one-form-design-s553.md` section 9: eight decisions on #6760.  My recommendation: yes to 5 NOW (the one-copy comma lowering, #6883: one small batch, cures the Moo-style constructors); 1-4 after it as the study stages them.  NO code-generator batch starts without the owner's word.
2. `docs/where-we-are-s553.md`: D1-D8.
3. #860 moved from OUT to IN by me (an argument that is an element reached through a reference: DateTime's arithmetic); `docs/supported-subset.md` section 4 changes on s553g's branch.
4. #6998 (`->@* -1`): a PPI lexing fix = one more commit on the PPI branch; the owner's word first.
5. s553c's report to SBCL upstream is written, not sent: `~/pcl-agent-scratch/s553/s553c/sbcl-report.md` (decision 8 of the study).
6. The place-lowering structural design (one function lvalue node -> place; #7072) is to be brought as a design before any batch.
The owner's reports are copied to `/home/bernt/mds/`.

## Owed by me

- The task sweep's second half: 62 duplicate tasks key baseline rows (re-key by script AFTER the round's baseline edits are in; the first half closed 15).
- The 11 `unclear` mechanism tasks; design tasks or rulings for the flagged clusters without one (static-import-facts, lexical-cell-identity, shipped-module-surface); instrument 4 (derived scaling axes).
- #6903 needs a design (deferred signal handlers).
- `heavy.sh`: an exclusive leg can still pass earlier-queued bounded legs.

## Traps of this session (in the memory notes)

`./runpcl` never uses the module cache (I reported a cache bug that was my own cold runs); a cold Mojolicious closure compiles for about four minutes, so a confined one-file run reads TIMEOUT at 60 s until the confined cache is warm; never stage or edit a tracked file while a merge gate's recorded runs are going.
