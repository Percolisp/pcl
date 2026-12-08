# s549 ended 2026-12-09 about 01:10 on the owner's word -- how the next session (s550) starts

**FIRST, BEFORE ANY OTHER WORK: THE PPI FIXES UPSTREAM (the owner's priority for this session, said at the close of
s549).**  The maintainer of PPI answered pull request #459 on 2026-12-08: he wants to integrate much of it, reviews
every change himself, finds the first commit (91 cases at once) a lot, asks whether he should REQUEST changes that
our side reworks or PULL IN and adjust with us rebasing, and proposes one tracking comment with a checkbox per case
of `t/ppi_bugs_pcl.t` (requests as bullets under a case, a ping per batch).
* My recommendation, its reasons and what it costs: memory `project_ppi_pr459_maintainer_review`.  The drafted reply:
  `s549/ppi-459-reply-draft.md` (NOT posted; it lacks one sentence only the owner can write: how the work is produced
  and how much of it the owner has read).
* The owner has NOT decided and has NOT replied.  So: (1) the owner settles the reply and posts it (or orders it
  posted with `gh`); (2) on the owner's word, TAG the tip of `pcl` in the fork before the first force-push -- #459's
  head IS the branch PCL vendors from; (3) read the pull request for new comments at the session's start
  (`gh pr view 459 --repo Perl-Critic/PPI --comments`); (4) a rework is a PPI batch, one at a time, by the rules of
  `docs/ppi-fix-at-source-s527.md`; agents never push to GitHub.

**SECOND: THE README PROPOSAL (#5807) still waits for the owner** -- brought up twice in s549 (the paragraph on the AI
working files redrafted on the owner's opening, the placement, the eight questions with recommendations; memory
`project_readme_proposal_5807`).  "Accept with the defaults" is enough, or the points to change.

**THIRD: one decision from the Moo census, not urgent: #6308** -- `system $^X, (map "-I$_", @INC), ...` starts REAL
perl with PCL's own `lib/` in its `-I` list, so the child loads PCL's POSIX shim and dies (one Moo row).  List it as
it is, or keep PCL's shim directories out of the `@INC` a program sees (side effects not weighed yet).

## State
* main = **MAIN-READY-139 `3b668c60`** (s548c: PCL's own Test::More + #6140; generation v2-18900) + records, pushed;
  CI green on the merge push and the notes commit after it.  Numbers: CLAUDE.md "Test Status" (gate 382 / 12,860;
  CPAN-R 91 of 136 distributions, files 304 of 431; triage 6 ordinary + 109 rare).
* **CLAUDE.md is at 39,969 characters of 40,000: the next status edit shortens something first.**
* Nothing is running.  `README-proposed.md` is UNTRACKED on the owner's request: never `git add` it.
* Task files in the live store that are NOT committed yet, on purpose (they go in BY NAME with their batch's merge):
  `6280.json` (s548d), `6300.json` .. `6309.json` (s548e).

## Two batches STOPPED ON ORDER (01:09), each resumed by a NEW Opus 5.5 agent on its worktree from its STOP.md
The owner's word to start subtasks comes first (after the PPI matter).  Two at a time is the default.
1. **s548d** -- five compiler causes (`s548/s548d-prompt.md`; worktree `agent-a669148cd7ce00d9e`, HEAD `558ff356`,
   clean, everything committed; generation v2-19100; IDs 6280-6299).  ALL FIVE MEMBERS DONE (+ a follow-up of
   member 4: a constant name with a package part).  Rebased on `3b668c60`; main has only records since, so its next
   rebase is trivial.  Re-taken after the rebase and finished: the targeted gates (72 files / 3,574 rows PASS), the
   sweep (18,836 -> 18,836, GATE clean), ir-conform 337 / 0, the three artifacts (no diff), the confined CPAN-R
   warm-up.  By my ruling NOT re-taken: corpus-diff / emission-ab, the companion quick (0 NEW / 0 FIXED / 0 LOST on
   its pre-rebase sha), the board files.  **OWED, in order: the ONE tuned CPAN-R run (exclusive; a FRESH `--outdir`
   -- the stopped run's outdir is renamed `...cpanr-run-PARTIAL-stopped` and is NOT a result; BEFORE = 91 / 304 of
   431; then the MERGED cause table row by row: 17 rows keyed on its five tasks), the two cost benches (never taken),
   the full gate, records, tasks with their rows, MERGE-READY.**  About one and a half hours of box time.
2. **s548e** -- Moo's own test suite joins the CPAN board (`s548/s548e-prompt.md` + the differences of my s549 launch
   message, repeated in its STOP.md; worktree `agent-ad4872249e07a391d`, HEAD `5545d693`, NO commit, nothing
   blessed).  The cause table is READ (`scratch/s548e/CAUSES.md`, probes in `p/`, copies under
   `~/pcl-agent-scratch/s548/s548e/`); tasks #6300-#6309 filed.  It WAITS FOR s548d's MERGE (those compiler fixes may
   fix Moo rows): then rebase, re-run Moo alone (the first reading 48 / 15 / 8 of 71 is STALE since s548c), diff the
   row table, re-read only the moved rows, bless by hand, the list line, ONE board run (my ruling: no code change =
   the old distributions' rows are the base's), bars, records.  A draft of `docs/moo-status.md` is in
   `scratch/s548e/moo-status-draft.md`.

## At s548d's merge (the reviewing session)
Review probes of my own (perl -> main -> tree) for the five members; rebase, fast-forward; the merge gate
(`~/pcl-agent-scratch/s549/review/merge-gate.sh <tag>` through heavy.sh: gate + Rosetta + everyday, the SECOND
everyday run is read after the generation bump); records by a script like `~/pcl-agent-scratch/s549/review/apply-139.pl`;
tasks BY NAME; remove the worktree (archive the small scratch files first); push; read CI; "main is now <sha>" to s548e.

## After those
* **THE ROUND is due** (the board's tree half and the companion `--all --quick` on merged main; four code merges
  since -136 once s548d is in).  s548e's one board run on -140 may serve as the board half if it is clean: decide then.
* **THE META REVIEW IS DUE** (memory `feedback_meta_review_every_few_sessions`): kind 3's run is in and its head is
  fixed (63 -> 91); its failures were mostly PCL's own Test::More and non-core dependencies, not the language core.
* The next fix briefs, ordinary first: from the Moo census **#6302** (`\&{$obj}` ignores a `&{}` overload; silent),
  **#6305** (`$o->A::B::SUPER::new`; loud, a few lines in `p-method-call`), **#6301** (a `use` inside an anonymous
  block; silent); **#684** (match variables not restored when a scope is left: ordinary since s549, measure the cost
  of a save / restore at sub and file-scope exit first); **#6240** (in-memory handles ignore the encoding layer);
  from kind 3's census #6154 #6153, #6145 #6148 #6146, #6150, #6156; #6262 #6263 (loud, from s548c's tuned run).
* `ns-no-module-unimport` says no board distribution uses `no Moo;` -- false once Moo joins: re-read #5602's
  frequency at s548e's merge.  #6200 stays an open bug on the owner's word (its cost measured first).

## Also open
* #5962 (`write` with a format is silent), #5960 #5961 (rare, `PCL_OPT=none`), #5963 (a clock row), #1389 (the owner).
* WORKTREES kept on purpose: s548d's and s548e's (stopped), s547w's (the README proposal),
  `agent-a2e094e8f372e5f03` (s523c, unmerged commits).
* The notes of s549: `s549/PAUSE-s549.md`.
