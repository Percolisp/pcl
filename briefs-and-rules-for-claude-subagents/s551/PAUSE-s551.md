# s551 -- the running notes of the reviewing session (2026-12-13; newest at the bottom)

## 02:10  START from `s550/resume-after-stop.md`
* PPI pull request #459: no comment since ours of 2026-12-12 10:26 (the go-ahead on the maintainer's rebase).  Nothing to do.
* CI: the last SIX pushes are green (49029812860 .. 49031954061), the three that were in progress at the stop included.
  The #6480 row passed on them -- main needed 964 MB of the 1 GB heap, so a green run was luck, not a fix.
* The box: up since the 21:00 reboot, no leg running, `HEAVY.holder` empty.  The owner at 02:13: nobody else uses the
  computer tonight -- the heavy queue's rules stay (slot 4 at 4 GB measured available), no browser is beside the legs.
* The three stopped agents are NOT reachable by message from a new session ("no transcript"): each is resumed by a NEW
  Opus 5.5 agent on its WAITING worktree, told to read its `STOP.md` first.  (The hand-over note already said so; the
  memory line "resumed IN PLACE by SendMessage" holds only inside the session that launched the agent.)

## 02:12  s550f RESUMED (a new Opus agent on `agent-a09788d414b77010f`, HEAD `98a2fbfe`)
* Its order: member 4's `sysread` errno, member 5 from the design, the owed items of 1-3, the end bars, records.
* Told at 02:22: main is now `5ec09e89`; it takes generation **v2-19900** at its rebase (19700 is below main's 19800).

## 02:12 - 02:21  s550c REVIEWED AND MERGED = MAIN-READY-144 (code `8b5e3ac7`, generation v2-19800)
* It owed only its full gate, and main had only records since its base: the merge gate on merged main IS that gate
  (the code is byte-identical to the measured `68ad06e4`).  So no agent was relaunched for it; the merge is mine.
* MY PROBES, perl -> main -> tree (`~/pcl-agent-scratch/s551/review/p-c/`, one file per member):
  - c1 (large constant literals: 34 kinds of leaf, a duplicate key, nested `[]` / `{}`, `qw`, `use constant`, a sub
    returning the literal twice with eight kinds of mutation between): main refuses (a 100,329-char form), the tree is
    identical to perl; 7 `p-const-tree` forms in the emission.
  - c2 (two split bare blocks of 450 anonymous subs each: a `my` that shadows AND reads the outer one of its name, a
    named sub and closures over the block's `my`s, an eval text that writes one, the same names again in the second
    block, a file-level `my` of the name after it): main refuses (301,298 chars), the tree identical.
  - c3b (70 eval blocks after one `my` of 8 lexicals, a closure, an eval text): main exhausts the heap, the tree
    identical.  (c3, 4 lexicals: main passes too -- it did not reach the bug; kept as a meaning check.)
  - c5 (26 vivification shapes through a `my` root): tree = main byte for byte.  Four lines differ from perl on BOTH:
    a string / `""` / `0` root under strict lives (#2403, known) and `$_[0]->{a}{b} = 7` does not vivify the caller's
    undef `my` (the `@_` aliasing listed in not-supported.md).  Nothing of s550c's.
  - c4 (one 98 KB sub of unrolled rounds): **the cheap policy's ceiling depends on the body's SHAPE.**  368 rounds =
    a 63,665-char body, under the cap, default policy: heap exhausted (main too); 700 (120k) 570 MB and 1,000 (171k)
    797 MB compile and match perl; 1,400 (240k) exhaust at the cheap policy, far under the documented 600k.  No
    regression (main exhausts from 368 up); LISTED with the numbers in `ns-form-above-64k`, not filed (rare).
  - A FALSE ALARM OF MINE, written down so it is not repeated: the 1,000-round case printed
    `1076846981537778883155373` where perl prints `1.07684698153778e+24` and I took it for a wrong of the cheap policy.
    It is "integers are unbounded" (by design, listed) and a small sub prints the same on main.  The lookup order
    (grep not-supported.md BEFORE reading a difference as a finding) is there for exactly this.
* The merge: rebase onto `ada04194` (records only, no conflict), fast-forward, the three task files #6402 #6403 #6480
  by name (`5ec09e89`), the listing (`a67106f0`).  The merge gate: see the next entry.

## 02:32  THE MERGE GATE of -144 PASSED; records
* `~/pcl-agent-scratch/s551/review/merge-gate-144.log` (END rc=0 02:31:54): gate **382 files / 12,930 rows PASS** (379 s),
  ROSETTA 626 of 650, EVERYDAY 116 of 122 on both runs; both history rows committed (the script commits the Rosetta row
  between the two recorded runs now, so the everyday `--record` no longer refuses on a dirty tree).
* Rule 6: `use-base-phase-01.t` 49.9 s with its row 15, seventh slowest (`first-run-01.t` 263 s): the row stays.
* Triage on the live store: 0 ordinary + 114 rare.  #6154 #6153 closed with their rows; #6372 stays open.
* TWO OWED RULINGS WRITTEN (DECIDED `## s551`, the tasks): `%Config` stays PCL's own table (#1924, by a census: real code
  misses only toolchain keys); #4793's detector silence is the harmless class keyed on the lookup's answer -- the design
  (two members) is on the task and is the next fix brief's first member.
* THE ROUND: not resumed on -143; restarted on -144 as **s551r** (`s551/s551r-start.md`, directory `s551/round8/`, ids
  6485-6499): it takes the whole CPAN-R run too.  The old round's worktree `agent-ab32a21ee83c95c7e` and
  `s550/round7/sample-wt` are removed once s551r has copied what it needs (round7 itself stays: it is the model).
* NEXT for me: push, read CI, `s551/review/ci-heap/bisect.sh` on merged main (the #6480 threshold), launch s551r, archive
  and remove s550c's worktree, the memory STATE line.

## 02:40  pushed (`5b51d05b`); THE ROUND s551r LAUNCHED; the #6480 threshold on merged main; worktrees
* The push's CI run 49046323330 is in progress: read it before the next merge.
* **s551r** runs on `5b51d05b` (a new worktree `agent-a4281a7533be4bd31`): companion quick + full, the whole board, PWC-A,
  PWC-IN and the whole CPAN-R run.  s550f was told main's numbers and that the round's exclusive legs come first in turn.
* #6480 step 3: the cold load of Pod::Simple::XHTML passes from 494 MB on merged main (484 fails); it was 964 on -143.
* Worktrees: s550c's (`agent-ab21dd43dbf6788c8`, 633 MB) and the stopped round's (`agent-ab32a21ee83c95c7e`) archived
  under `~/pcl-agent-scratch/wt-archive/` and removed with their branches.  Kept: s550f's, the round's, `s523c-2`
  (unmerged) and the README proposal's (`agent-acd6b3d9378d84f68`, waiting on the owner).  `s550/round7/sample-wt` goes
  when s551r has its own.

## 02:39  the triage count was one short: #4793 is an ORDINARY silent wrong and was never labelled
* `tools/task-triage.pl` reads the label from the task's text; #4793 (frequency ordinary, prints `7 7` for perl's `7 8`
  with nothing on stderr, met by Data-Float `t/pow2.t`) said "silent wrong" only in lower case inside a sentence, so the
  count read 0 after s550c's merge.  A `LABEL: silent wrong` line added: **1 ordinary (#4793) + 114 rare**; CLAUDE.md and
  the memory line say so.  It is the first member of the next fix brief (its design is on the task).

## 02:43  THE NEXT FIX BRIEF IS WRITTEN (`s551/s551a-prompt.md`), waiting for a slot; ONE DECISION FOR THE OWNER
* After s550c the head of the CPAN sample's in-scope causes is ONE family: a parse fact that only BEGIN-time code
  produces -- 8 files of 4 distributions (#2610 x6, #4793 x2).  By shape (read in the sources, on #2610): S1 a literal
  `eval "use M"` in BEGIN (Astro-Sunrise x2); S2 a module that generates its `()` constants through a helper
  (Data-Float x2); S3 a computed re-export through the module's own import (List-Gen x3); S4 autouse's run-time import.
* s551a = what is right under any decision: the detector records term vs arguments and announces (#4793 member 1), S1
  as a static shape, a literal glob assignment in BEGIN (#4793 member 2), and the reduction of #6156.  v2-20000, ids
  6500-6519.  It launches when s550f or the round frees a slot (two at a time).
* **THE OWNER'S DECISION (open; written on #2610):** S2 and S3 -- 5 of the 8 files -- cannot be read statically.  The
  transpiler runs under a real perl, which can be ASKED what a `use` line imports and with which prototypes (a child
  perl, cached per module).  Measured, confined: `use Data::Float qw(...)` -> `max_finite_exp() pow2($)`;
  `use List::Gen::Lazy '*'` -> `gen(&;$$$) first(&@) ...`.  It means the transpiler loads module code under the host
  perl at transpile time: a new kind of thing for it to do, so not mine to decide.  Nothing waits for the answer.
* A correction on #4793: its member 2 fixes the reduced reproducer, not Data-Float's own shape (a helper).

## 02:50  CI of the -144 push is GREEN (run 49046323330, `5b51d05b`)
* The proof #6480 asked for: the row passes on CI with the heap half free (494 MB needed, measured here).  The install
  matrix did not run (the merge touches none of its paths; its newest run stands).

## 06:57  s550f reported MERGE-READY `56b520f3` (06:47) -- REVIEWED, SENT BACK for member 1 (#1689); the round is on its samples
* My probes (`~/pcl-agent-scratch/s551/review/p-f/`, perl -> main -> tree): members 2-5 check out -- a forward goto
  (its p2 / p3: main refuses the file, tree = perl), `open FH, MODE, @empty` (f3: main 9 lines wrong, tree = perl),
  Socket / sockopt / Net::Ping (f4: main dies at the import, tree = perl, 21 lines), `caller` in a required / do
  file (f5: main 16 lines wrong, tree 1 line: `caller(0)` inside a string eval at file level, the same on main,
  under ns-caller-fidelity).
* MEMBER 1 REGRESSES VALID ORDINARY CODE, so no merge: (1) `use Getopt::Long 2.24 qw(:config ...)` DIES on the tree
  ("Invalid version format"), runs on main and perl -- the check reaches a defect that pre-exists
  (`Getopt::Long->VERSION` dies on main too: a module's own `VERSION` method ending in `shift->SUPER::VERSION(@_)`);
  (2) a shim whose `$VERSION` is absent or below perl 5.40.3's dies on a requirement perl meets (`use Cwd 3.0`,
  `use Carp 1.52`; eleven shims by `p-f/shimver.pl`) -- the batch had LISTED that; (3) `use overload 1.0` dies on
  main and tree.
* **RULING (s551, for DECIDED at the merge): every shipped shim of a module perl 5.40.3 ships carries perl 5.40.3's
  `$VERSION` of that module.**  PCL declares itself 5.40.3; the input is valid Perl (rule 9), so a version line perl
  meets must pass; a shim that lacks one function of that version fails at that function, loudly, as today.  The
  batch's "raise a version only when the shim is checked against that version's interface" is overruled.  Guard: a
  static row with the table checked in (CI's perl is older) and an explicit exceptions list.
* s550f was RESUMED BY MESSAGE (same session: that works) with the three fixes and the bars to re-take (targeted
  gate, emission-ab over lib, companion one-file x3, everyday, the sweep, the full gate last).  Its other bars stand.
* The round: companion and board halves done and committed in its worktree (WIP 1-4); board on -144 = 733 / 150 /
  17 / 67 of 967, no verdict moved, 113,199 ok / 1,181 not ok (the #4643 flap files on their long face); the whole
  CPAN-R run is queued (exclusive), PWC-A and PWC-IN after it.

## 07:51  THE ROUND s551r IS MERGED (`0f93e8de`, baselines and records only; its own full gate 382 / 12,930 PASS)
* Numbers of -144, now in CLAUDE.md / STATUS.md / the board review doc (section 0g, with the batch status):
  **CPAN-R 105 of 135 (77.8 %; files 360 of 426)** -- was 99 / 331: s550c over the whole sample; PWC-A 457 of 472,
  PWC-IN 236 of 242, unchanged, every bucket 0; board 733 / 150 / 17 / 67 of 967 (no verdict moved), 113,199 ok /
  1,181 not ok; companion quick 135 / 104 / 232, full 136 / 104 / 235 on the edited baselines, every mover of
  -141 .. -144 attributed by one-file runs (DECIDED `## s551r`).
* **#381 is a silent wrong since s550a, rare** (`h F` with a declared sub `h` and a class `F` runs `h("F")`; perl
  calls `F->h`): triage 1 ordinary (#4793) + 115 rare.  #1932 closed with this merge (its four rows are out).
* s550f had set its seven tasks `completed` in the LIVE store before its merge: main's verdict register failed on
  6 CPAN-R rows (CLOSE-WITH-ROWS).  Set back to `in_progress` (`review/tasks-status.pl`); they close at its merge.
  For the next brief: "a task is closed by the reviewing session at the merge" needs to be in the frame's words.
* Worktrees: the round's and `s550/round7/sample-wt` removed.  s550f is on its three version-check fixes.

## 07:51  s551a LAUNCHED (Opus, its own worktree; `s551/s551a-prompt.md`; v2-20000, ids 6500-6519)
* Base main `8d189b89` (pushed).  Beside it: s550f, back in its worktree `agent-a09788d414b77010f` on the three
  version-check fixes (expected MERGE-READY again after its sweep and gate; merges as -145, v2-19900).
* The launch message tells it: never set a task `completed` (the reviewing session closes at the merge).
* WHAT A NEW SESSION DOES IF THIS ONE STOPS HERE: read both worktrees' `scratch/<label>/STOP.md`; a batch that
  reports MERGE-READY is reviewed with probes perl -> main -> tree (`~/pcl-agent-scratch/s551/review/p-f/` holds
  s550f's: f1c / f1d are the version lines that must be identical to perl before it merges), then
  `review/merge-gate.sh 145`, the records, the push, the CI read, the worktree removed.

## 08:45  s550f MERGED = MAIN-READY-145 (code `cf7a20f2`, v2-19900); merge gate 382 / 12,952 PASS, ROSETTA 626, EVERYDAY 116
* Its three review fixes came back 08:25 and my version probes are perl's on its tree; records in the session log
  (`## Session s551`) and DECIDED (`## s551`, `## s550f`).  Closed: #1689 #2013 #6262 #6146 #2266 #871 #1654.
  Filed: #6460 (the batch), #6485 (the review; rare).  Triage 1 ordinary (#4793) + 116 rare.
* CPAN-R stays 105 of 135 in the records until a whole run; the batch expects +2 distributions (Net-Detect,
  Object-ArrayType-New).  The next round takes it.
* RUNNING: s551a alone (worktree `agent-ab6c1fbb9dc7f5da6`).  It gets "main is now <sha>" after the push.
* OWED at the session's end: the CI read of this push; s550f's worktree removed (archive its scratch STOP.md).

## 08:45  THE SOAK BRIEF s551b (`s551/s551b-prompt.md`, #2945; ids 6520-6539; a measurement batch, no generation)
* The CPAN sample's remaining causes after s550f (`baselines/cpanr-causes.tsv`, 61 rows): the only in-scope key with
  2+ distributions is #2610 (s551a has it); the rest is listed (NS) or single files.  So the free slot goes to the
  method review's item 4 (my default order, the owner's decision 3 still open): exit criterion 3, the soak test,
  never run.  The size half of that item is done (s550c closed #6154 #6153); #4643 / #4322 (heap) stay open.

## 08:46  s551b LAUNCHED (Opus, its own worktree); two jobs run: s551a (fix) and s551b (the soak test)
* A new session that finds them stopped: each worktree's `scratch/<label>/STOP.md`; launch a NEW Opus agent on it.
* Open for the owner, none blocking: the decision on #2610 (ask the host perl what a `use` line imports); the
  three decisions of `docs/method-review-s550.md` section 8; the README proposal; #6308; s550b's cost flag.

## 08:57  CI of the MAIN-READY-145 push is GREEN (run 49078078003, `e02c741e` = code `cf7a20f2` + records)
* The install matrix did not run (no path of its own touched).  The next merge may go.

## 09:21  s551a PROBED EARLY (its four members have code; its sweep was running): one regression sent to it
* My probes: `~/pcl-agent-scratch/s551/review/p-a/` a1..a6 (perl -> main -> tree).  Right: member 1's announcement
  (one line per site, the term silent), member 2 (a2 / a3: the block call below a BEGIN `eval "use M"`; no pragma
  leaks out of the text; an absent module's import does not displace the file's own sub), member 3's braced names,
  member 4 (a5: main loops, tree = perl).
* THE REGRESSION (a6 lines 9-11): `BEGIN { if (0) { *{"main::V2"} = sub () { 5 } } } sub V2 { ... } (V2 + 1, "x")`
  -- main right, tree wrong; the bare `*V` spelling is wrong on main too.  The cause is the ORDER RULE, not the
  condition: a named `sub NAME` later in the source than the glob assignment always decides the call below it
  (it redefines the sub if the assignment ran).  Asked: one resolver for both facts by source position, guard row.
* Not regressions, announced since member 1: `BEGIN { eval "use constant PI4 => 4" }` and
  `BEGIN { eval "sub HAS () { 1 }" }` (the second is a frequent CPAN idiom) -- done if one call away, else listed
  and filed.  If it lists them: (b) is the next candidate member of the family, read against the sample first.

## 12:05  s551a + s551b MERGED = MAIN-READY-146 (code `0039940c`, v2-20000; soak batch `f8bf286f`); merge gate 382 / 12,971 PASS
* ROSETTA 626, EVERYDAY 116.  Records: session log `## Session s551`, DECIDED `## s551`, CLAUDE.md (39,955
  characters), STATUS.md.  Closed #6156 #4882.  Triage: **0 ordinary silent wrongs** + 119 rare (criterion 1 met).
* s551a's review fix made the prototype table a source-order chain of facts (`Pl::Environment::_sited_record`):
  FLAGGED as added complexity; +2.0 % pl2cl on Test::More, nothing at run time.
* THE SOAK'S FIRST RUN (`docs/soak-test.md`, `baselines/soak-baseline.tsv`): logproc PASS; objchurn PASS WITH
  LISTED LIMITS (DESTROY 0 of 433 M objects; handles closed only when descriptors run out); THE SERVER FAILS:
  #6521 (gensym rebuilds a stash to delete one key; re-measured: 4,000 calls 7.2 s, perl < 0.3 s), #6523 (garbage
  not collected in time: heap exhausted after 1.56 M connections); #6522 rare (sockets pinned by a strong cache);
  #5518 got its numbers (PCL keeps a fifth of what perl keeps under a 2 GB cap, dies untidily).
* NEXT: `s551/s551c-prompt.md` (the server passes the soak: #6521 #6523 #6522 #6520; v2-20100, ids 6540-6559).
* OWED: CI read of this push; both worktrees removed (branch s551b-unsquashed goes with its worktree).

## 12:06  s551c LAUNCHED (Opus; worktree `agent-aa6eca77926c8c9fd`); the two merged worktrees removed
* Kept on purpose: the local branch `s551b-unsquashed` (the soak batch's WIP history; its content equals the
  merged commit) -- delete it at the next clean-up.
* A ROUND is owed after the next code merge (-145 and -146 are unrounded; s551c would be the third).

## 12:21  THREE IN PARALLEL this session (the owner); s551d and s551e LAUNCHED beside s551c
* The owner: the stash rebuild (#6521) is quite high priority -- it is s551c's first member; s551c was told to keep
  it a self-contained commit and to mark `MEMBER 1 COMMITTED: <sha>` at the top of its STOP.md (probe it then).
* s551d (`s551d-prompt.md`, worktree `agent-a2df5dbec69a620c9`, v2-20200, ids 6560-6579): #1929 #2113 #2556 #5799.
* s551e (`s551e-prompt.md`, worktree `agent-a26166806df26d711`, v2-20300, ids 6580-6599): #6306 #6503; both
  reproduce on main (`review/p-e/e1.pl`).  RULED: ns-eval-multi-package is re-opened by its own rule.
* s551c's timed soak runs are EXCLUSIVE legs (`bench`) now that the box is shared.

## 14:44  s551e MERGED = MAIN-READY-147 (code `3593afd1`, v2-20300); merge gate 382 / 12,976 PASS, ROSETTA 626, EVERYDAY 116
* Closed #6306 #6503 #1642 #1691; filed #6580 (rare).  Triage: 1 ordinary (#6560, in s551d as member 4) + 120 rare.
* s551c: member 1 (#6521) probed on `4ca15474`: timing = perl's, 16 stash probes no regression (`review/p-c/`).
  All four members committed; its bars and the exclusive soak runs are in progress.
* s551d: member 1 NOT fixable by a setting (no `--binding-stack-size`; listed ns-deep-recursion; a decision for the
  owner: a call frame without special bindings); member 2 done; member 3 already fixed by s550c (guard row added);
  member 4 = #6560, design ruled, code committed (WIP `02eb297f`), generation changed to v2-20400.
* Both told: main = `6fbaf413`+; rebase before the final bars.
* OWED: worktree of s551e removed; CI read of this push; a ROUND (three code merges since s551r).

## 14:46  s551f LAUNCHED (the fourth kind, CPAN-D; worktree `agent-afb14bb7312b78be7`; ids 6600-6639); s551e's worktree removed
* In flight: s551c (bars + soak), s551d (member 4 = #6560, then final bars; v2-20400), s551f (a measurement batch).
* The memory index is at 24,343 of 24,400 bytes: trim the STATE line before adding to it (the size guard was run
  BEFORE this commit -- do that every time).

## 15:26  SESSION END (the owner).  Three batches stopped on order; the next session starts from `resume-after-stop.md`
* s551d WIP `210fcf56` (v2-20400): #6560 fixed, probed early (`review/p-d/`: 25 shapes perl's); owes sweep,
  instruments, full gate.  s551c WIP `33c9243c`: four members in; owes objchurn, #5518 re-take, everyday, sweep,
  gate, the server's exclusive hour.  s551f WIP `9e506488`: the tool done, the build cut at 274 of 4,000, the one
  run not started; two readings of its rule RULED (in the resume note and DECIDED).
* No leg of any batch is running or queued.  A ROUND is owed (-145 .. -147).
