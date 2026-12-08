# s549 -- running notes of the reviewing session (newest at the bottom; read bottom-up)

## 2026-12-08, the start
* The owner asked to continue.  Read as the start word for the batches stopped on order at the end of s548 (said back
  to the owner in the first reply).  CI of the last push: green (both workflows).  The box had just been rebooted:
  nothing running, the heavy queue empty.
* THE README PROPOSAL (#5807) was brought up in the first reply, as the hand-over orders: the paragraph on the AI
  working files redrafted on the owner's opening, the placement question, the note's eight questions with the
  recommendations.  Nothing on main changes before the owner answers.
* `s549/s548c-amendment-6140.md` written and committed (`4b29da03`): #6140 as a SIXTH member of s548c.  What the
  amendment settles beyond the task's ruling: the switch is an ENVIRONMENT variable `PCL_TAP_DIAG=stdout|stderr`
  (inherited by a test's children; a typo dies), set by the sweep, the companion and the board runners only; ONE
  decision point in `cl/pcl-test.lisp`; the STDERR side follows the personality split `*tap-stream*` already makes;
  the redirect question (`failure_output` / `todo_output` / `output` are stubs that ignore their argument) is
  MEASURED FIRST -- a filehandle argument is made real, a spelling seen in fewer than 2 programs may announce and be
  listed; the batch's board bar is its one-file runs plus a raw-STDOUT identity with the switch on, the whole board
  stays the ROUND's.
* RESUMED, two at a time (the default), each a NEW Opus 5.5 agent on the batch's OLD worktree, rebase target
  `4b29da03`, model id files checked (`claude-opus-5-5` both):
  1. **s548c** -- worktree `agent-a5181e5276ab856ca`; brief `s548/s548c-prompt.md` + the amendment; from its STOP.md.
  2. **s548d** -- worktree `agent-a669148cd7ce00d9e`; brief `s548/s548d-prompt.md`; from its STOP.md.
  Each takes ONE exclusive tuned CPAN-R run at its end; never two at once.
* QUEUED for the next free slot: **s548e** (Moo's own test suite joins the CPAN board): a NEW agent on worktree
  `agent-ad4872249e07a391d` from `s548/s548e-prompt.md`; both first legs are on disk, the census is owed.
* DUE: the meta review (kind 3's run is in); the ROUND after the two merges (four code merges since -136).

## 2026-12-09 00:2x  s548c MERGE-READY `618f586a` -> rebased, fast-forwarded: main = `3b668c60` (MAIN-READY-139 when its gate ends)
* The owner asked at 23:5x whether both subtasks hang: they did not -- both were in their end bars, taking turns on the
  one heavy slot (two batches with several 30-45 minute exclusive runs each on a 12 GB box).  Answered with the state.
* s548c's report: six members; gate 382 / 12,860 on its tree; sweep 18,836 -> 18,836, 0 movers; companion quick 135 OK /
  104 XDIFF / 232 DIFF, one LOST row in `mro/package_aliases_utf8.t` (a registered rows-unstable file; tree 69 / 63, base
  72 / 66, every run at the 90 s timeout: the clock, no baseline edit); board 22 one-file runs, 7 rows re-keyed by
  description; the tuned CPAN-R run **63 -> 91 of 136, files 252 -> 304 of 431** (52 rows left, 4 re-keyed, 1 NEW =
  #6264, a timing-ordered file).
* MY PROBES (perl -> main -> tree, `scratchpad/rv`, five programs, STDOUT / STDERR / exit status apart): the tree's
  STDOUT is perl's in 4 of 5 (the base's in 0 of 5); the fifth differs only by the got / expected indentation of a
  failing `is` INSIDE a TODO block (listed by the batch in `ns-tap-layer-rare`; on STDERR outside TODO, where no
  sample compares).  `failure_output(\*STDOUT)`, an in-memory handle and back to `\*STDERR`: perl's bytes.  With
  `PCL_TAP_DIAG=stdout` the tree differs from the base exactly by members 1-5 (is_deeply's path diagnostic, the fork
  child's ending gone).  The fact line `# PCL-INCOMPLETE ...` is on STDERR by default now (listed).
* #684 (match variables are not restored at scope exit): `frequency: ordinary` set by me -- two sample faces in two
  kinds (pwcin/00679; cpanr String-Prettify through the RCS-keyword `$VERSION` idiom at a module's file scope), both
  silent.  Triage: **6 ordinary** (#6147 #6149 #6152 #6155 in s548d, #6240, #684) + 109 rare.
* s548d was told "main is now 3b668c6" 40 seconds into its exclusive CPAN-R run (stopped by it, as asked).  MY RULING
  on what it re-takes after the rebase: its targeted gates, ir-conform, the sweep (the harness changed under it), the
  ONE tuned CPAN-R run (BEFORE = 91 / 304 of 431, on the merged cause table), the full gate.  NOT re-taken: corpus-diff
  / emission-ab (no `Pl/` change came in), the cost benches, the board one-file runs, and the companion quick (kept as
  measured on its pre-rebase sha) -- THE ROUND on merged main follows its merge and takes the companion and the board.
* The merge gate `s549-mg139` (full gate + Rosetta + everyday) queued 00:25 on `3b668c60`; log
  `~/pcl-agent-scratch/s549/review/legs/merge-gate-139.log`.  The records script: `~/pcl-agent-scratch/s549/review/apply-139.pl`.

## 2026-12-09 00:4x  MAIN-READY-139 = `3b668c60` (s548c); records `5545d693` pushed; s548e started
* The merge gate: `Files=382, Tests=12860`, `Result: PASS`; `ROSETTA: 626 of 650`; `EVERYDAY: 116 of 122` (both runs);
  `=== heavy.sh s549-mg139 leg END rc=0 2026-12-09 00:36:43`.
* Records: CLAUDE.md (Test Status; Quick Reference gained `PCL_TAP_DIAG=stdout`; 39,969 characters -- the NEXT edit
  must shorten first), REFERENCE (the switch, in full), HISTORY, STATUS, session log `## Session 549`; tasks BY NAME.
* The s548c worktree REMOVED, its branch deleted; scratch files under 300 kB archived in
  `~/pcl-agent-scratch/wt-archive/agent-a5181e5276ab856ca/s548c/` (without the two tree extractions).
* **s548e RESUMED** (a NEW Opus 5.5 agent on worktree `agent-ad4872249e07a391d`, rebase target `5545d693`).  Told:
  the first reading (48 / 15 / 8 of 71) is STALE -- s548c changed the TAP layer -- so Moo alone is re-run and the
  census taken on the new table; member 1's cause reading goes on now, but NO blessing, list line, board run or gate
  before my "main is now <sha>" for s548d's merge (its compiler fixes may fix Moo rows); if it gets there first it
  ends its turn `WAITING FOR s548d'S MERGE` and is resumed in place.  MY RULING: member 2 is ONE board run on its
  tree (no code change = the old distributions' rows are the base's), two only if a filler changed code.
* OWED BY ME: CI of the `5545d693` push read before the next merge; at s548d's MERGE-READY: review probes, rebase,
  merge gate, records, "main is now" to s548e; then THE ROUND (board + companion on merged main) and the meta review.

## 2026-12-09 01:0x  CI green; the PPI maintainer answers pull request #459; s548e's interim report
* CI: both pushes of the s548c merge green (`5545d693` and the notes commit).
* **PPI #459**: the maintainer wrote (relayed by the owner): he wants to take much of it, reviews every change
  himself, finds the first commit (91 cases at once) a lot, asks whether he should REQUEST changes that our side
  reworks or PULL IN and adjust with us rebasing, and proposes ONE tracking comment with a checkbox per case of
  `t/ppi_bugs_pcl.t` (requests as bullets under a case, a ping per batch).  MY RECOMMENDATION to the owner (not yet
  decided by the owner; a reply drafted for the owner to post): both, by kind -- he adjusts spelling / layout himself
  and we rebase; a DIFFERENT FIX is requested and reworked here, because a rework can be checked against perl's
  reading, PPI's suite and PCL's corpus; offer to dissolve the first commit or split the PR per group IF he asks;
  the checkbox comment is fine (the case names are our registry's keys).  On our side: #459's head IS the `pcl`
  branch PCL vendors from, so TAG the tip before the first force-push (on the owner's word); the PPI program,
  closed in s543, re-opens as occasional rework batches, one at a time, on his ping.
* **s548e interim** (`WAITING FOR s548d'S MERGE`; nothing blessed, no commit): the cause table of Moo's suite is
  read -- tasks #6300 .. #6309 filed.  To read first at its merge: **#6302** (`\&{$obj}` ignores a `&{}` overload:
  Moo `isa` / `coerce` / `default` given an object; silent, ordinary), **#6305** (`$o->A::B::SUPER::new` dies for a
  class name with `::`; loud, ordinary; a few lines in `p-method-call`, not taken as a filler because s548d holds
  `cl/pcl-runtime.lisp`), #6301 (a `use` inside an anonymous block runs at the section head; silent, ordinary).
  **#6308 is a DECISION for the owner**: `system $^X, (map "-I$_", @INC), ...` starts REAL perl (`$^X` is perl on
  purpose, #1529) with PCL's own `lib/` in its `-I` list, so the child loads PCL's shims and dies in `lib/POSIX.pm`.
  Also: the `ns-no-module-unimport` entry says no board dist uses `no Moo;` -- false once Moo joins: re-read #5602's
  frequency at the merge.
* s548d: rebased on -139; its tuned CPAN-R run `s548d-cpanr2` holds the box since 00:43.

## 2026-12-09 01:1x  THE OWNER ENDS THE SESSION; the PPI fixes are the next session's first priority
* The owner: save the PPI matter, it is prioritized next session; end now.  Saved: memory
  `project_ppi_pr459_maintainer_review`, the drafted reply `s549/ppi-459-reply-draft.md` (not posted).
* s548d and s548e STOPPED ON ORDER at 01:09, each with its STOP.md rewritten on top (s548d: `558ff356`, clean, all
  members done, the tuned CPAN-R run killed at 333 of its files -- its outdir renamed PARTIAL, not a result; s548e:
  `5545d693`, no commit, the queued Moo re-run killed before it started).
* THE HAND-OVER: `s549/resume-after-stop.md` (PPI first, then the README, #6308, the two resumes, the ROUND, the meta review).
