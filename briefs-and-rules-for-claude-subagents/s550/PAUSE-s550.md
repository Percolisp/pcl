# s550 -- the reviewing session's running notes (opened 2026-12-12 from `s549/resume-after-stop.md`)

## 2026-12-12 10:00 .. 12:30  The PPI matter (the owner's first priority)
* The maintainer of PPI had rebased our series himself (`Perl-Critic/PPI` `pcl_rewrite`, `d4630fb3`, whole-tree
  tests) and asked for a comparison with `pcl`.  DONE, nothing lost; the measurements, the push and the new test
  format: `docs/ppi-fix-at-source-s527.md` 12, DECIDED `## s550`, the session log.  The go-ahead was sent by the
  owner; pushed on the owner's word (tag `pcl-before-rewrite` = `3cd86dab`; `d4630fb3` over the fork's `pcl`; the bare
  mirror reset; `vendor/PPI/UPSTREAM` rewritten).  main = `33a4aa82` (records only; code still MAIN-READY-139).
* The comparison's scripts lived in the session's scratch directory (temporary); the method is in memory
  `project_ppi_pr459_maintainer_review` ("How the comparison was made").
* NEXT ON PPI: wait for the maintainer; read #459 at each session start; when he has merged a part, rebase the rest
  on master, re-vendor (`lib/` moves then: the canary both ways, corpus-diff, the sweep).

## 12:40  On the owner's word to continue as normal
* **s548d RESUMED**: a NEW Opus agent on its old worktree `agent-a669148cd7ce00d9e`, from its STOP.md.  Told: one
  trivial rebase onto `33a4aa82` first (records only; verify no code file moved, then nothing already re-taken is
  repeated and the warm confined cache stays valid); then the owed list in order -- the ONE tuned CPAN-R run with a
  fresh outdir, the two cost benches, the full gate, records, tasks with their rows, MERGE-READY.  Task IDs 6281-6299.
* **The meta review's measurements STARTED** (it is due: memory `feedback_meta_review_every_few_sessions`): a second
  Opus agent, READ-ONLY, forbidden to start SBCL (s548d's exclusive runs), output `~/pcl-agent-scratch/s550/meta/REPORT.md`.
  Six questions, each ending in a number: (A) the ledger of batches since the s545 review -- found per fixed, the
  share from neighbour probes, was the sample loop followed; (B) convergence per kind -- the claim the s545 review
  left open, with CPAN-R's remaining rows by class; (C) causes shared between kinds; (D) regressions and what caught
  them; (E) the exit criteria then and now; (F) what no sample touches.  The synthesis is MINE:
  `docs/method-review-s550.md`, the answer in its first paragraph, the owner's decisions listed.
* s548e (Moo on the board) still waits for s548d's merge.  I run nothing heavy while s548d measures; my review
  probes of its five members come at its MERGE-READY.

## Open for the owner (reminded at 12:40)
* The README proposal (#5807): "accept with the defaults" or the points to change.
* #6308: a real-perl child started with `-I@INC` gets PCL's shim directories -- list it, or keep them out of `@INC`.

## 13:50  s548d MERGED = MAIN-READY-140 (code `cb685ced`, generation v2-19100)
* My probes perl -> main -> tree, one file per member: each reaches the bug on main and agrees with perl on the tree
  (the one line left is the LISTED position of `ns-computed-constant-names`: `print NAME + ...`).  Rule 9a scan clean.
* The merge gate on merged main (`~/pcl-agent-scratch/s550/review/merge-gate-140.log`, END rc=0 13:47:03):
  gate 382 / 12,872 `Result: PASS`; `ROSETTA: 626 of 650`; `EVERYDAY: 116 of 122` (both runs).
* The batch`s own bars: CPAN-R 91 -> 94 of 136 (files 304/431 -> 317/430), triage 4 ordinary + 112 rare on main,
  cost flag +2.2 % a call on a two-scalar `my ($a, $b) = @_` (kept).
* Tasks: #6155 #6152 #6149 #6147 #6151 closed with their rows, #6280 filed by the batch; #6300-#6309 (the Moo
  census) committed when filed; #2013 and #4793 gained a second real program (Data::Float) and are ordinary now.
* `--record` REFUSED both history rows: the tree counts as dirty by ANY untracked file outside scratch/ -- the
  owner`s untracked `README-proposed.md` has made every merge-gate run dirty since s549.  That is why the history
  tables stopped (the method review`s gap).  Fix: the file is named in `.git/info/exclude` (local, not
  committed; it stays untracked); the two rows are re-taken on the clean tree.
* The two history rows are IN (rosetta 626 of 650, everyday 116 of 122, v2-19100), taken by hand with a commit
  between them: a recorded run`s own appended row makes the tree dirty for the next recorded run.  Filed #6370
  (tooling: the dirty test should ignore the history tables and untracked files).  UNTIL IT IS FIXED: after the
  merge gate, commit the first row, then `tools/everyday-smoke.pl --record` alone.
* s548e RESUMED 13:40 by a new Opus agent on its old worktree (main = `9b7ba11c` at its rebase).  Its ONE board run
  is kept under `~/pcl-agent-scratch/s548/s548e/board-run/`: if clean it is the board half of THE ROUND.
* NEXT BATCH WRITTEN: `s550/s550a-prompt.md` (#6145 #6148 #6150 #6310 #6311; v2-19200; task ids 6330-6349).

## 14:00  THREE at a time for THIS session (the owner`s word; the default stays two)
* The third task is THE ROUND, s550r (`s550/s550r-start.md`; a new Opus agent, its own worktree; the round`s directory
  `~/pcl-agent-scratch/s550/round6/`; task ids 6350-6369).  It takes the companion quick, the full companion and
  ONE run of each PWC sample first; the board half LAST: s548e`s one board run if it is merge-ready and clean by
  then, else it reports the board half OPEN and I decide.
* Running: s548e (Moo on the board), s550a (the fix batch), s550r (the round).

## 16:00  s548e MERGED (`16fcc02c`; baselines + docs only, no code, no MAIN-READY number)
* Moo-2.005005-0 is on the CPAN board: alone 49 PASS / 14 PARTIAL / 8 FAIL of 71, 712 ok / 34 not ok (perl: 841
  rows); 45 rows blessed by hand.  The board with Moo: 726 / 142 / 32 / 67 of 967, 111,042 ok / 1,142 not ok; the
  30 old dists alone 677 / 128 / 24 / 67 of 896, 110,330 ok / 1,108 not ok (the round s547r read 675 / 130 / 24 / 67,
  109,326 / 1,119).  The run is kept under `~/pcl-agent-scratch/s548/s548e/board-run/` = the round`s board half.
* ONE old row moved: Try-Tiny `finally.t` ran 16 of 30 (26 on -137, 11 on -138).  The board runs the dist`s OWN
  Try::Tiny (`-I` wins), whose `finally` is a guard`s DESTROY; a collection before exit reclaims the guards (the
  second bullet of ns-destroy-gc: listed).  MY CHECKS: the batch`s probe `p/dg3.pl` perl -> main (the first guard`s
  DESTROY never runs on main); an ordinary `try / catch / finally` program through PCL`s shim runs every finally
  in place, as perl -- so this is the board`s face, not what a user of Try::Tiny meets.
* My review: the diff is baselines + docs only; the rebase onto main clean; verdict-register (strict) + the three
  tools/t baseline tests + the size guard PASS on the rebased tree (156 tests); the batch`s full gate 382 / 12,872
  PASS was on its tree before the rebase (main`s side of the rebase is records).
* FOR THE NEXT MOO BRIEF: #6302 (a blessed `&{}` object as isa / coerce: Type::Tiny`s kind), #6305 (`A::B::SUPER::m`),
  #6301 (`use` in an anonymous block) -- all ordinary.  Seen, not reduced: an SBCL style-warning "undefined function
  Class::MOP::pl-get_metaclass_by_name" on STDERR in some Moo files under the board runner only.
* FOR THE OWNER (not blocking): `no Moo;` is on the board now (5 rows, ns-no-module-unimport, #5602); the entry said
  no board dist used it.  It stays listed; whether `no Moo;` / `no Moose;` should be honoured is the owner`s to re-read.
* The worktree `agent-ad4872249e07a391d` is archived and removed.

## 16:20  THE THIRD BATCH WRITTEN AND LAUNCHED: s550b (`s550/s550b-prompt.md`)
* The four ordinary silent wrongs that are open (criterion 1 reads 4): #6302 #6301 #6240 #684, and the loud Moo
  cause #6305.  v2-19300, task ids 6380-6399.  #684 (match variables` scope) is LAST and staged: measure the cost
  first; the per-iteration price on a loop body that matches is REPORTED for the owner, not silently paid.
* Running: s550a, s550r (the round), s550b.

## 16:45  The owner`s question: continue a board file past its die -> #6371
* FAIL on the board = zero ok rows (no transpile, a die before the first row, a timeout, no TAP); a file that dies
  midway is PARTIAL with a `*PLAN*` row.  Candidates today: 32 FAIL files and 31 files with a `*PLAN*` row.
* The mechanism exists (`p-load-with-recovery`, used by the sweep and the companion since s434); the board`s runner
  was never converted.  MEASURED with a throw-away copy on eight Moo files: five show more rows (moo.t 4 -> 8 all
  passing, accessor-handles.t 0 -> 5, buildargs.t 38 -> 41, extends-non-moo.t 3 -> 4, croak-locations.t 3 -> 20 rows
  run, the 17 new ones all failing and unread).  #6371 has the table and the design (always recovery; a file with an
  aborted form never reads PASS; an `AFTER-ABORT #N` marker for consequences).  NOT while s550r reads the board:
  the batch after the round.  The work behind the switch is a census of about one round.

## 18:30  s550a MERGED = MAIN-READY-141 (code `ac6cd842`, generation v2-19200)
* My probes perl -> main -> tree, one file per member (version 8 lines, barewords 13, child reaping 6, stash walks 7):
  main differs in 8 / 13 / 4 / 1, the tree in none.  Rule 9a scan clean.  The bareword fix REUSES `p-bareword-value`
  (a word the compiler cannot place asks the image at run time); what it cannot match is listed
  (`ns-bareword-run-time-sub`).  Cost flag: a no-strict bareword naming a glob-installed sub, read in a loop, 2.9x.
* The rebase: one conflict in `docs/session-log.md` (two new sections at the top: both kept); the code identical to
  the measured tree.  The merge gate on merged main (`merge-gate-141.log`, END rc=0 18:23:51): gate 382 / 12,879
  PASS, ROSETTA 626 of 650, EVERYDAY 116 of 122; both history rows in.
* Its numbers: CPAN-R 94 of 136 -> 99 of 135 (files 331 of 426; one distribution left the count by the harness fix),
  sweep TOTAL 18,837, triage 5 ordinary + 112 rare (the fifth = #6332, filed by its census: `$!` empty after a
  refused `IO::Socket::INET->new`).  Filed: #6330 #6331 #6332 #6333.  `ns-sig` and `ns-live-stash-hashes` rewritten
  to what is left (the two entries the owner re-opened: #6310 and #6311 closed).
* TOLD: s550b and s550r "main is now".  The worktree archived and removed.
* THE NEXT BATCH LAUNCHED: s550c (`s550/s550c-prompt.md`): files that do not transpile (#6372; #6154 three faces,
  #6153, the runners count the faces, the drops read once).  v2-19400, task ids 6400-6419.
* QUEUE AFTER THESE: #6371 (the board loads with recovery; after the round), #6331 #6332 #6330 (ordinary, from
  s550a`s census), the soak run (#2945), the widened script samples, #930 (low).

## 19:15  THE ROUND MERGED (s550r, `8e8e80c1`; baselines + docs): NOTHING MOVED on MAIN-READY-140
* Companion `--all --quick` 135 OK / 104 XDIFF / 232 DIFF of 528 and the full run 136 / 104 / 235: s547r`s numbers
  exactly, 0 NEW / 0 FIXED / 0 LOST; 12 not-run stamps re-blessed.  PWC-A 457 of 472 and PWC-IN 236 of 242:
  unchanged, both history rows in.  The board half = s548e`s run, re-derived exactly (726 / 142 / 32 / 67 of 967);
  0 new `no method found` rows.  #5163: 229 companion rows keyed on 15 closed tasks (as s547r).  No task filed.
* The round is on -140; -141 (s550a) is NOT rounded.  The next round is due after s550b and s550c merge.
* CLAUDE.md "Test Status" and STATUS.md carry the round`s numbers.  The worktree archived and removed.
* THE THIRD SLOT: s550d = #6371 (the board loads with recovery), brief `s550/s550d-prompt.md`.

## At s548d's merge
As `s549/resume-after-stop.md` "At s548d's merge": my probes, rebase, fast-forward, the merge gate
(`~/pcl-agent-scratch/s549/review/merge-gate.sh`), records (CLAUDE.md Test Status is at the size limit: shorten
first), tasks BY NAME (6280 + what it files), remove the worktree, push, read CI, then resume s548e in place of it.
Then THE ROUND is due.

## 13:30  The meta review is written
* The study's report arrived (about 20 minutes; it could not save its REPORT.md -- the report is its final message;
  its scripts and tables are in `~/pcl-agent-scratch/s550/meta/`).  I re-counted the CPAN table's classes and the
  history tables' ends: they agree.  `docs/method-review-s550.md` is the record; my rulings are DECIDED `## s550`.
* THREE DECISIONS FOR THE OWNER (its section 8): the target's wording for CPAN code (ceiling about 85 %), the
  steering number (the everyday battery is spent: steer by the table of kinds), the order size-and-soak vs the
  dependency sample.  My defaults stand until the owner says otherwise.
* WORK THIS CREATES, in order, after s548d's merge and the round: (1) kind 3's head: #6145 #6150 #6148 as one batch;
  (2) a structural batch on size: #6154 #6153 + the heap tasks; (3) ONE soak run (#2945); (4) widen the script samples
  (`$0`, example inputs); (5) the rule for the kind "code with dependencies", written after s548e's Moo result.
  Housekeeping owed by me: `merge-gate.sh` appends the history tables; `found_by` in the rulebook's task section;
  `docs/supported-subset.md` section 5's stale counts; `frequency` on #6262 #6263; a `cpanr-causes.tsv` row for #6264.

## 13:45  The owner on the listed floor
* Asked what "listed" means, then judged two of the fifteen entries handleable: `$SIG{CHLD} = 'IGNORE'` (ns-sig) and
  the stash walks (ns-live-stash-hashes, tagged DEFERRED).  FILED #6310 and #6311 (each with its discriminating
  measurement; #6311 is a suspect task: reduce the two files first).  They join kind 3's head batch: #6145 #6150
  #6148 #6310 #6311.  Told the owner which others might be cheap and are NOT re-opened: the run-time `charnames::`
  functions (1 distribution), a scalar as an indirect object (2; the owner's "maybe later" of s425).

## 20:45  s550b MERGED on main (`baf2efda`, code `0d29f763`, generation v2-19300) -- the merge gate was CUT
* Fast-forwarded and its tasks closed with their rows (#6305 #6302 #6301 #6240 #684); the batch's own full gate on
  its rebased tree: 382 / 12,889 PASS (`~/pcl-agent-scratch/s550/s550b/gate-final.log`).  My merge gate
  (`review/merge-gate-142.log`) started 20:51 and has no END line: the box went down under it.

## 21:00  THE BOX WENT DOWN -- four heavy legs at once; the session resumed 21:10 after a reboot
* 21:00:58 systemd-oomd killed the GNOME session (memory pressure 67 % for 20 s; load 15, 2 G available): my merge
  gate ran as a FOURTH bounded leg beside s550c's CPAN-R leg and s550d's TWO board lanes.  The owner rebooted 21:07.
  The same failure as s536 (memory `project_heavy_slots_memory_pressure`); the four-slot script had been in place
  since s543 on the word that the box was otherwise idle.
* FIXED AT THE QUEUE: `~/pcl-agent-scratch/s513/heavy.sh` has THREE bounded slots again (slot 4 only with
  `HEAVY_SLOT4=1` on one call; an exclusive leg still locks all four; the four-slot script is
  `heavy.sh.four-slot-s543`).  The four stale holder files were removed.  NEW RULE in every launch message: ONE
  leg per agent running or queued; read `free -g` first.  /tmp was emptied by the reboot.
* The owner: keep three jobs at a time.
* Lost: nothing committed.  Cut: my merge gate, s550c's `cpanr.sh` leg, s550d's board chunks a and b.
* 21:15 `67f6f93b`: s550c's task files #6402 #6403 committed (an untracked file makes `--record` refuse).
* 21:16 the merge gate re-queued: `review/merge-gate-142b.log` (label s550-mg142b).  AFTER ITS END rc=0:
  `review/apply-142.pl <sha> 12889 3 112` (dry first; triage reads 3 ordinary now: #6332 + s550c's #6402 #6403 --
  the sub1 "triage" target in the script still expects 5 -> 3), the history row commit, then `everyday --record`
  alone if the gate's second record was refused, records, push, READ CI, archive + remove s550b's worktree
  `agent-a20bd725c27207afe`.  main is 16 commits ahead of origin: NOT pushed until the gate has ended.
* 21:20 s550c RESUMED by a new Opus agent on its old worktree `agent-ab21dd43dbf6788c8` (head `0ba81810` + two
  uncommitted files): commit WIP, rebase onto `67f6f93b` (s550b touched Parser2 / ExprToCL / the runtime: conflicts
  expected), base re-extracted, EVERY bar on the rebased tree; to check by measurement: its compile thresholds
  beside s550b's `p-match-scope`.
* 21:20 s550d RESUMED by a new Opus agent on its old worktree `agent-ac2639f1406959baa` (head `3d1a638b`): chunks
  f e d c done, b a g to run in ONE lane on the current tree; MY RULING: the run stays one code state (-141 +
  member 1), THEN rebase onto `67f6f93b` and re-run one-file exactly the files whose baseline rows s550b edited;
  the census and the baseline edit on the rebased baseline.
* s550c and s550d BOTH changed `tools/run-dist-t.pl` and `tools/cpan-scoreboard.pl` (s550c member 1 `e88bf674`:
  the faces of a zero-row file; s550d member 1: recovery, `*ABORT*`).  Each was told to report its regions; the
  second to merge is rebased by hand over the first.
* THE THIRD SLOT: the next fix batch, s550e -- brief to write: #6332 #6331 #6330 (s550a's census) + #6402 #6403
  (s550c's); generation v2-19600, task ids 6440-6459.

## 21:25  s550b = MAIN-READY-142 (code `0d29f763`, generation v2-19300): the merge gate re-run is clean
* `review/merge-gate-142b.log`, END rc=0 21:22:13: gate 382 / 12,889 `Result: PASS`, ROSETTA 626 of 650, EVERYDAY
  116 of 122 (both runs); both history rows in (the everyday row taken alone after the Rosetta row's commit: #6370).
* Its numbers: sweep TOTAL 18,837 (+0), Moo alone 49 / 14 / 8 -> 55 / 10 / 6 of 71 (748 ok / 40 not ok), triage
  1 ordinary after its five closed; 3 now with s550c's #6402 #6403.  Cost flag kept (the owner is told): a block
  that MATCHES pays per entry -- a C-for body +5.5 %, a map element +10.2 %.
* My review probes of its five members were taken before the merge at 20:45 (the session that went down).
* s550e LAUNCHED 21:24 (`s550/s550e-prompt.md`; base `86dd832f`; v2-19600; ids 6440-6459): #6402 #6403 #6332
  #6331 #6330.  The rows of #6402 / #6403 arrive with s550c's merge: s550e is told to wait for "main is now".
* Running: s550c (resumed), s550d (resumed), s550e.  THE NEXT ROUND is due after s550c and s550d merge
  (-141 and -142 are not rounded).

## 21:40  The kill's cause CORRECTED on the owner's remark (the box has memory enough when nothing else runs)
* The journal's `memory peak` lines of the dead boot: a BROWSER was up 13:07 .. 21:01 (7.7 G peak + 2.6 G swap);
  the desktop's file indexer 4 G (mostly file cache); the eight leg scopes of the last half hour 1.1 .. 3.1 G each;
  the user slice 11.7 G of 13.2 with the 4 G swap full.  My 21:00 note ("four heavy legs", no browser) was written
  without reading them.  Four legs alone fit; four legs beside a browser do not -- s536 again.
* `heavy.sh`: slot 4 is no longer closed; it opens while `MemAvailable` >= 4 GB (`HEAVY_SLOT4_MIN_KB`).  Nothing
  changes for the agents (ONE leg each); my merge gate takes the fourth slot when the memory is there.
* Not touched (the owner's desktop): the file indexer crawls the agent worktrees (4.5 G charged to it 17 minutes
  after the boot).  Suggested to the owner: exclude `~/pcl/.claude/worktrees` and `~/pcl-agent-scratch`.

## 22:55  s550d MERGED (`46089654`; tools + baselines + docs, no change under Pl/ cl/ lib/: the code stays MAIN-READY-142)
* #6371 closed with its rows: `tools/run-dist-t.pl` loads a board file with RECOVERY; a file with an aborted form
  gets ONE `*ABORT*` row and never reads PASS; a row that fails only because of the abort is caused
  `AFTER-ABORT <key>` (the grammar: `docs/failure-cause-classes.md`; CLAUDE.md rule 5 and REFERENCE carry it).  ONE
  reader of the recovery lines, `tools/lib/PCLRecovery.pm`, shared with the companion runner.
* The board (one run on -141 + the 11 files s550b moved re-run on -142): 726 / 142 / 32 / 67 -> 733 PASS / 150
  PARTIAL / 17 FAIL / 67 SKIP of 967, 110,182 ok / 1,166 not ok; 39 files with an aborted form, +94 ok / +51 not ok
  rows visible, 12 FAIL -> PARTIAL, 20 with nothing behind the die.  VISIBILITY, not a change in PCL.  The ok total
  fell by 1,004 on one file's known heap flip (#4643 `105oneshot-deflate`).  34 new not-ok rows all read: 29
  AFTER-ABORT (bzip2 never loaded, B::Deparse never loaded), 5 independent (#1706, new rare #6420 #6421).
* The 26 "new timeouts" of the chunks run before the reboot were the box's load: all 28 files finish alone.
* My review: probes perl -> main -> tree on Moo accessor-handles.t (14 / 0 / 5 + 2 aborts) and moo.t (8 / 4 / 8 +
  1 abort) = the task's table; the companion runner's change read line by line (a faithful move into the shared
  reader); on the rebased tree the strict verdict register, the path / license / size guards and four tools/t
  files PASS (222 rows); the full gate on merged main 382 / 12,890 PASS (`review/merge-gate-s550d.log`, END rc=0
  22:52:05).  No sample run: no code changed.
* THE COMPANION RUNNER CHANGED (its recovery reading moved): the next ROUND's companion run is the first with it;
  the batch's check was 648 cases through both readers, 0 differ.
* TOLD s550c "main is now": it rebases over s550d in `tools/cpan-scoreboard.pl` (`run_one`: its three face fields
  stay at 17-19, NFIELDS 23, s550d's R_* constants to 20-22), `tools/run-dist-t.pl` (a `use` line) and
  `tools/t/cpan-scoreboard.t` (the test count); and under recovery a die at load exits 0, so its DIED face seldom
  fires on the board -- it reports DIED from the RECOVERY line when no row printed.
* Running: s550c (bench, then its last bars), s550e (its full gate).  THE ROUND is due after s550c merges.

## 23:10  THE THIRD SLOT: s550f LAUNCHED (`s550/s550f-prompt.md`; base `94d00ba2`; v2-19700; ids 6460-6479)
* Chosen from the four sample tables' open causes by distributions / programs broken: what breaks two or more and
  is not listed is #6154 (5: s550c has it), #2610 (3 CPAN distributions: a prototype set at run time) and #1924
  (2: `%Config` is a 108-key subset).  #2610 with #4793 is ONE design question (a BEGIN-time effect the parse must
  know) and #1924 is a question of WHICH values (this machine's perl, or PCL's own truth): both need my design
  first -- NOT in a brief yet.  s550f takes the ordinary single-distribution causes that need no design:
  #1689 (`use VERSION` is never checked), #2013 (forward goto), #6262 (open with an empty LIST), #6146 (Socket's
  exports), #2266 (`caller` in a required file).
* #1689's risk is named in the brief: a check that was never made may fail loads that work today; the batch
  MEASURES every `use Module VERSION` against the shims' `$VERSION` before the fix.
* s550e's task edits (#6330 #6331 #6332 #6402 #6403) sit uncommitted in the store until its merge.
* OWED BY ME: the design note for #2610 + #4793, and the ruling on #1924; then THE ROUND after s550c merges.

## 23:10  A RED CI RUN on main (49017433914, a records push on -142's code): ONE row, heap exhausted in the compiler
* `Pl/t/use-base-phase-01.t` row 2 (the cold load of Pod::Simple::XHTML): `Heap exhausted during garbage
  collection`, 95.6 % of the 1 GB heap, in constraint propagation under COMPILE-FILE.  The run before it, same code,
  passed.  I had merged s550d before reading it (my rule: read CI before the next merge) -- s550d has no code.
* MY SUSPECT WAS s550b (the match-scope wrappers raise compile memory).  MEASURED AND KILLED: the row's program,
  cold cache, on -141 and on main: both pass at 1024 MB (peak RSS 924 / 910 MB), both exhaust at 896, 768, 640
  (`review/ci-heap/measure2.log`).  The row has sat at the heap's edge since before s550b.  Nothing reverted.
* FILED #6480 (ordinary, IN): which module and form, then the same table on s550c's tree (its members 4 and 5
  lower exactly this work).  A red CI whose ONLY failure is this row with that text is #6480: re-run the job.
* TO DO at s550c's merge: `review/ci-heap/measure.sh` with s550c's tree as the second side.

## 23:30  THE CI ROW, BISECTED: s550b added 3 %, s550c halves it (#6480 corrected)
* CI failed the same row three runs in a row on -142's code (a fourth passed) after a green day on -141: my
  "measured and killed" of 23:10 was TOO STRONG -- 128 MB steps cannot see a 3 % shift.  The bisection
  (`review/ci-heap/bisect.log`, cold cache, 16 MB steps), the smallest heap at which the row's program loads:
  -141 934 MB; main (-142) 964 MB; s550c's branch head 484 MB.  The row sat at 91 % of the heap before s550b, s550b
  took it to 94 %, s550c's tree brings it to 47 %.  s550b stays; s550c's merge is the fix.
* ASKED OF s550c: which member moved it, and a guard row (the cold load under `PCL_DYNAMIC_SPACE_MB=640`); it
  closes #6480.  UNTIL s550c MERGES a red CI whose ONLY failure is `use-base-phase-01.t` row 2 with `Heap
  exhausted` is #6480.
* LESSON: a threshold question is answered by bisecting the threshold, not by two coarse points around it.

## 23:45  s550e MERGED = MAIN-READY-143 (code `ca8bceb9`, generation v2-19600)
* My probes perl -> main -> tree, one file per member (`review/p-e/`: a valued local on its own glob 8 lines, an
  eval text with no statement 13, `$!` 7, a qualified name's AUTOLOAD 10, VERSION with an object 8): main differs
  in 6 / 10 / 3 / 10 / 5, the tree in none (byte-identical).  Rule 9a: the one name in the runtime diff is the
  class `version` in UNIVERSAL::VERSION's object test -- perl's own core names it there (ISA_VERSION_OBJ): accepted.
* The rebase: two conflicts, both docs (DECIDED and the session log: s550d's and s550e's new sections, both
  kept, the newer on top); the compiler and the runtime identical to the measured tree.
* The merge gate on merged main (`review/merge-gate-143.log`, END rc=0 23:40:23): gate 382 / 12,895 PASS, ROSETTA
  626 of 650, EVERYDAY 116 of 122 (both runs); both history rows in.
* Its numbers: sweep TOTAL 18,837 -> 18,840; companion `op/method.t` +2 rows; CPAN-R two files identical
  (Class-Role, Alvis-Pipeline 0-creation); no cost flag left.  #6330 #6331 #6332 closed with their rows; #6402
  #6403 FIXED, DONE-pending: their rows come with s550c's baseline edit -- s550c is told to run the two
  Digest-SHA-PurePerl files after its rebase and close them.  Listed: `ns-eval-tail-compile-time` (new), three
  entries extended (core NEXT.pm still skips the next class: a stash element is a code ref -- ns-live-stash-hashes).
* GENERATIONS: s550c is told to take **v2-19800** at its rebase (its v2-19400 is below main's 19600 now; MY
  choice for a clean cache key after a code rebase, not a rule -- CLAUDE.md says a batch keeps its number);
  s550f holds 19700.
* TOLD: s550c and s550f "main is now".  Running: s550c (a code rebase, then its bars again), s550f.
  THE ROUND is due after s550c merges.  The third slot is free: the next brief needs my design note first
  (#2610 + #4793; #1924).

## 23:55  THE THIRD SLOT: THE ROUND s550r2 LAUNCHED on MAIN-READY-143 (`s550/s550r2-start.md`; ids 6485-6499)
* Four merges unrounded (-141, -142, s550d's runners, -143): due by the 3-4 rule.  It is not held for s550c:
  s550c needs a code rebase and its bars again, and is rounded next time with s550f.
* The round takes the companion quick + full (the first with s550d's changed runner: its first check), THE WHOLE
  BOARD on one code state with the recovery runner (one lane; `round7/`), and the two script samples.
* Running: s550c (rebase over s550e, v2-19800), s550f, s550r2.
* OWED BY ME while they run: the design note for #2610 + #4793 (a BEGIN-time effect the parse must know) and the
  ruling on #1924 (`%Config`'s values); a whole CPAN-R run after s550c's merge; `ci-heap/bisect.sh` on merged main
  then; CI of the -143 push to read (#6480's row may be red: re-run the job).

## 23:55  THE SESSION ENDED on the owner's word -- the hand-over is `s550/resume-after-stop.md`
* The three jobs were told to checkpoint and stop: s550c at `68ad06e4` (rebased, v2-19800; its sweep leg left to
  finish; the full gate owed), s550f at `98a2fbfe` (members 1-3 done, 4 partly, 5 designed), the round at
  `a2e702e0` (one board chunk done, one left running).
* s550c closed #6402 #6403 #6480 in the live store ahead of its merge: NOT committed on main, they go in with it.
* CI of the -143 push not read yet (in progress at the stop); red on the #6480 row alone is the known row.
