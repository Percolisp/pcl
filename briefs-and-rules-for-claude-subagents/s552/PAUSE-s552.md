# s552 -- the running notes of the reviewing session (2026-12-18 / 19; newest at the bottom)

## 23:46  START from `s551/resume-after-stop.md`
* CI: green on `ad838cc9` (the head; run 49119043506) and on the two pushes before it; the scheduled install matrix
  of 2026-12-14 green.
* The box: rebooted minutes before the start, nothing running, the heavy queue empty.
* **PPI pull request #459: NO new comment, but upstream MOVED.**  Read with `gh api`:
  - master went from our base `455bfa73` to `f9d62738` (52 commits; releases 1.292, 1.293, 1.294).  Of interest
    to us: `Params::Util` -> `Params::SomeUtil` (a NEW runtime dependency; `YAML::PP` is listed as one too), caret
    variables end after one character (GH#478), `use feature` applies to the rest of its line (GH#460), `~.=` is no
    operator, `PPI::Document->new` error reporting.
  - The maintainer is PORTING our fixes to master himself, one pull request per fix, each crediting the series
    ("ported to master from #459"): #486 (`${$}` and friends), #489 (a regex after a block's `}`), #490 (`<...>`
    after `unlink` and friends), #491 (a `-` after `)` or `]`), #492 (`_` as a hash key / sub name), #480 (multi-valued
    `for`).  ALL OPEN, none merged yet.  He also opened two issues for cases the series does NOT fix: #482 (`v1 =>`
    tokenized as a version) and #487 (a comment between the two parts of `s[...][...]`).
  - #459 itself is now `dirty` (conflicts with master).  A trial rebase of the 163 commits onto `f9d62738` stops at
    the SECOND commit (a test file), so step 4 of his plan (we rebase after each merged part) is real work, not a
    fast-forward -- and it would be repeated after each of his ports.
  - PROBED against PCL: #482 does not show (`my %h = (v1 => 1); print $h{v1}, keys %h` = perl); #487 DOES -- both
    statements are dropped loudly.  Filed #6583.
  - MY READING, for the owner (nothing sent, nothing pushed): the process has changed from "he merges #459 in
    parts" to "he re-lands each fix as his own pull request"; no part of #459 is merged, he has not asked for a
    rebase, and a rebase now would conflict again with each port.  So: NO rebase batch yet; re-read at each session
    start; when his ports are merged, ONE PPI batch rebases what is left onto master, re-vendors and takes the
    canary both ways + corpus-diff + the sweep.  THE RE-VENDOR CHANGES PCL's DEPENDENCY LIST (Params::SomeUtil
    for Params::Util; check YAML::PP is still loaded only on demand, our commit `9455fafb`): CI, the installer and the
    install matrix move with it -- an owner-visible change, to be said before it is done.

## 23:49  s551d AND s551c RESUMED (two new Opus agents, each on its waiting worktree; the default of two)
* s551d (`agent-a2df5dbec69a620c9`, HEAD `210fcf56`, v2-20400): rebase onto `ad838cc9`, the sweep, the instruments,
  the full gate, records.  RULED in the launch message: NO placement padding for the method-call bench row (a dummy
  defun that aligns code today moves with the next edit); it re-measures the row three rounds on the final tree.
  Told that deep recursion is on hold (member 1 is final as measured).
* s551c (`agent-aa6eca77926c8c9fd`, HEAD `33c9243c`): rebase, objchurn, the #5518 re-take, everyday, the sweep, the
  full gate, THE SERVER HOUR last (exclusive), records.
* s551f (the fourth kind) waits for a free slot.

## 23:50 - 23:58  REVIEW PROBES of s551c members 2 and 3 (perl -> main -> tree), `~/pcl-agent-scratch/s552/review/p-c/`
* l1.pl (the `$.` / end-of-file tables across the 256-entry prune: 600 + 700 handles, a third closed, a third
  undef'd, reopen, eof, seek, `$.` assigned): tree = main on every line.  One line differs from perl on BOTH
  (`local $. = 77`): filed #6582 (rare).
* s3.pl under `ulimit -n 64` (8 sections of handles dropped unclosed): main dies in every section; the tree is
  perl's on IO::File, gensym + open, socket + accept, explicit close.  **GAP: `socketpair` (sections 1, 2, 5) still
  dies `Too many open files`** -- `%p-socketpair-impl` is the one descriptor-making builtin without
  `%p-with-fd-retry`.  SENT to the agent at 23:55 as a member of the same family (one wrapper + a row; stop and file
  if it is more).
* sp.pl (150,000 socket round trips): main 1.90-1.95 s, tree 1.82-2.06 s (beside two sweeps: noise) -- no cost seen
  for the weak stream cache.
* FOUND ON MAIN, not the batch's, filed: **#6581** `open($d, '>&', $socket)` dies `Bad file descriptor` (loud; the
  inetd / Open3 shape); **#6582** `local $. = N` restores the value, perl localizes only which handle (rare);
  **#6584** `return $.` under `local $.` answers the OUTER handle's count (silent; rare by the rule: perl's own
  IO::Handle and our shim copy to a `my` first, no held program has the shape -- one real program moves it to
  ordinary).  The ordinary idiom (`local $.; while (<$fh>) { ... $. ... }`) is RIGHT (d2.pl), IO::Handle's
  `input_line_number` too (d4.pl).
* Triage after the filing: 1 ordinary (#6560, in s551d) + 122 rare.

## 00:00  Both batches under way; the next brief written
* s551d: rebased (no conflict; code diff empty, so its corpus-diff stands); **sweep2 END rc=0 23:54:03: TOTAL passing
  18,842 -> 18,842, GATE clean, drops 5**; the method-call bench row, round 1 of 3: main 0.270 / tree 0.301 (median of
  10) -- the same +11 % as in s551 with byte-identical emission.  MY READING: the pad experiments of s551 moved the row
  from 0.250 to 0.294 by unused defuns alone, so the row is layout-sensitive by about +-10 % and main's own number is
  one draw of that; no padding (ruled at the launch), the three rounds go in the cost line.
* s551c: rebased; took my `socketpair` finding as member 5 (`%p-socketpair-attempt` under `%p-with-fd-retry`; it closes
  the emulation's listener always and a half-made pair on failure; guard socket-01.t row 10) and, by its own
  source-mode probe, FOUND AND FIXED a fault of member 4: the defuns `%p-gc-log-file` / `%p-gc-log-start` replaced the
  defstruct accessors of the slots `file` / `start` (the hook's error path then called a 0-argument function); the
  slots are renamed.  Its first sweep (18,842, clean) is void as the final bar -- the runtime changed after it.
* **`s552/s552a-prompt.md` WRITTEN**: `--ask-perl-about-imports` (#2610, the owner's ruling of 2026-12-13) -- the
  question and its answer feeding the SAME prototype table, the flag + `PCL_ASK_PERL_ABOUT_IMPORTS` in the compiler
  fingerprint, the detector naming the flag, and what the flag is worth measured with it ON (the sample's six files,
  one whole CPAN-R run, everyday, one sweep).  The owner's guarantee is a guard row: without the flag a fixture
  module's load-time marker file is NOT written at transpile time.  v2-20500 only if a default changes; ids 6600-6619.
  Launched when a slot frees, AFTER s551f's resume (the order of the hand-over note) unless the owner says otherwise.

## 00:20  THE OWNER: three batches at a time for this session; alone on the computer
* **s551f RESUMED** (a new Opus agent on `agent-afb14bb7312b78be7`, HEAD `9e506488`): rebase onto `3c3c3ea4`, the walk
  to its end, THE ONE RUN on the main of the day (after s551d / s551c if they have merged by then), the census, the
  refusal road map.  The two readings of the hand-over note are in its launch message as RULED.  Its task ids are
  **6620-6639** (6600-6619 are s552a's).
* The next free slot takes `s552a` (`--ask-perl-about-imports`).
* Filed by the review read of s551d's guard: #6585 (three code-slot writers outside `cl/pcl-runtime.lisp` --
  `cl/pcl-test.lisp` x2, `cl/pcl-xs.lisp` -- do not ask the #6560 guard; rare; rides with the next harness change).
  Inside the runtime file the census is clean: ten guarded writers of a program name, six unguarded that are benign
  by reading (a stub onto an unbound name, a hand-off to a fresh hidden name, four load-time installs of the runtime's own).

## 00:24  s551d REPORTED MERGE-READY (`c08e7a9d`) -- MERGED = MAIN-READY-148 (code `95819ac3`, v2-20400)
* Its bars on the rebased tree: sweep TOTAL passing 18,842 (+0), GATE clean, drops 5; ir-conform 337 / 0 / 0 stale;
  ir-host-leak 31; EVERYDAY 116 (both runs); ROSETTA 626; the seven companion files identical base = tree; the full
  gate 382 files / 12,987 rows PASS (`gate2.log` END rc=0 00:17:35).
* MY PROBES: member 4 was probed in s551 (25 shapes, perl's); member 2 now (`~/pcl-agent-scratch/s552/review/p-d/`
  r1.pl r2.pl): main prints 1,014 stderr lines, the tree 2 (SBCL's own C note + the PCL line), exit 1, END runs and
  sees 1; neither `eval` nor `__DIE__` traps it (as designed).  The census of code-slot writers: above (#6585).
* THE METHOD-CALL ROW, three rounds, median of 10: main 0.270 / 0.274 / 0.267, tree 0.301 / 0.295 / 0.296 -- a STABLE
  +8..11 % with byte-identical emission.  Kept as a cost flag (the s536 rule).  WHAT I OWE: the same row on merged main
  after s551c (another runtime edit): if it moves back by itself, the layout reading is confirmed and the flag goes;
  if it stays, it is a task of its own (a profile of `p-method-call` on both images, not padding).
* The merge: rebase onto main (records only, no conflict), fast-forward, #6560 #2556 #5799 closed (no baseline row is
  keyed on them) = `128f1608`; **triage 0 ordinary + 123 rare: EXIT CRITERION 1 IS MET AGAIN.**
* Told s551c (rebase before its hour; where s551d's guard meets its stash delete, with one probe to take) and s551f.
* **s552a LAUNCHED** in the freed slot (a new worktree; base `128f1608`).
* The merge gate of -148 is queued behind s551c's objchurn soak leg (exclusive).

## 00:46  THE MERGE GATE of -148 PASSED; records
* `~/pcl-agent-scratch/s552/review/merge-gate-148.log` (END rc=0 00:46:19): gate **382 files / 12,987 rows PASS**
  (419 s), ROSETTA 626 of 650, EVERYDAY 116 of 122 on both runs, every bucket 0.
* MY SLIP: the tree was dirty while it ran (these notes uncommitted, and an agent's new task file #6540 untracked), so
  neither `--record` wrote its history row.  RULE FOR THE NEXT MERGE: commit the notes and `git status --short` must be
  EMPTY before the merge gate is queued.  The two recorded runs are re-taken on the clean tree (below).
* Records: CLAUDE.md "Test Status" (39,950 characters; the filehandle sentence lost a parenthesis that
  not-supported.md holds, the recursion limit and s551d's cost flag came in), HISTORY.md, STATUS.md (the gate row; a
  NEW row "very deep recursion" in "What deliberately does not work").
* #6540 filed by s551c from the probe I asked for at its rebase: after `delete $Pkg::{f}`, an `eval q{sub f {...}}`
  is reached by calls compiled before the delete (perl: the old body; main = tree; the CONTEXT is right -- the guard
  flipped); rare.

## 00:50  -148 RECORDED AND PUSHED
* The two recorded runs on the clean tree (`review/record-148.log`, END rc=0 00:50:11): ROSETTA 626 of 650, EVERYDAY
  116 of 122; both history rows committed.  `git push`: `ad838cc9..a0e107b8`.  READ ITS CI RUN before the next merge.
* s551d's worktree removed (small state in `~/pcl-agent-scratch/wt-archive/s551d-agent-a2df5dbec69a620c9/`), its branch
  deleted.  Kept: s551c's, s551f's, s552a's (running); `agent-a2e094e8f372e5f03` (s523c, unmerged) and
  `agent-acd6b3d9378d84f68` (the README proposal, waiting on the owner), as in s551.
* The memory state line rewritten for s552 (23,170 bytes); the PPI note updated.

## 00:57  THE ORDER ON THE BOX RULED: s551f's one run BEFORE s551c's hour
* s551c (rebased, `976f3b09`): everything but THE HOUR re-taken -- targeted gate 28 files / 1,042 rows PASS, sweep
  TOTAL passing 18,842 (+0) clean, EVERYDAY 116, the precheck equal on all four, the pressure leg = #5518 unchanged;
  objchurn 10 min passed on the pre-rebase code (729 it/s, a flat 26.4 MB floor).  Member 5 (socketpair) and the
  accessor fix are `f1fa9512`.  The guard probe I asked for: its only code-slot write goes to the private detach name,
  so no guard call is owed; the one difference from perl is main's too (#6540).
* s551f: THE WALK ENDED at its bound -- 4,000 positions, 2,470 candidates, **94 admitted (Moo stratum 34, SHORT; other
  60)**, 382 files, 174 dependencies; 1,833 closures refused `xs-dep` (**Clone alone stands in 967 of them**).  Rebased
  onto -148.  Its warm-up runs (bounded), then a proof leg, then THE ONE RUN (exclusive).
* RULED: shortest first -- s551f's legs, then the hour (the other order would hold a 20-minute run and the census
  behind a 65-minute one; the next fix brief waits on the census).  s551c queues the hour when it sees
  `s551f-onerun` holding the slots; s551f messages me at the run's end.

## 02:16  s551f's ONE RUN ENDED: **CPAN-D 38 of 94 distributions (40.4 %); files 188 of 372**
* On MAIN-READY-148 (`95819ac3`, v2-20400); Moo stratum 10 of 34, other 28 of 60; one distribution drifted
  (Algorithm-CheckDigits, 10 files); the Rosetta proof on the same tree 626 of 650.  The number was written down before
  any differing file was opened.  KIND 3 (no dependencies) stands at 77.8 %: code that LOADS OTHER CPAN CODE is the
  weakest kind measured so far, by a wide margin -- the census (184 files to classify) picks the next fix briefs.
* s551c's HOUR starts behind it (queued 01:29:37); s552a's first heavy leg waits the hour out (told); CI green on the
  -148 push (run 50405063157).

## 03:16 - 03:35  s551c's FIRST HOUR: four points pass, the heap FLOOR half of point 3 FAILS; RULED: fix it, a second hour
* `SOAK: server minutes=60.00 iterations=720003 ... fds_max=7 exit=0 end=deadline iter_per_s=200.0 gc=210 gc_drops=35
  gc_floor_q2_kb=86229 gc_floor_q4_kb=87862 gc_pause_max_ms=24 ...` (`scratch/s551c/logs/soak-server60.log`, END rc=0
  03:16:19, on `976f3b09`).  Points 1, 2, 4 (at the bound: 7 = perl's 4 + 3 with the GC log), 5 and the RSS half of 3
  pass; the floor moved +1,633 kB between quarter 2 and quarter 4 against a 600 kB bound.
* THE CAUSE (the agent, measured): the sub-name memo gains ONE entry per connection -- every IO::Socket accept goes
  through Symbol::gensym's stash delete, which asks the memo for `GENn`.  Member 1 bounded the memo (a clear at
  65,536), so it is a 5.5-minute sawtooth, not a leak: heap after a full collection 29.6 MB at 2,000 connections, 37.7
  at 60,000, 33.2 at 70,000; quarter 3's floor is above quarter 4's.
* RULED (a): the fix goes into this batch (the stash delete and the read-only stash element ops build the name
  without the memo; the hot `&{$name}` path stays memoized), with three conditions -- one named predicate and a
  census of EVERY runtime table that grows with connections before the hour is spent; the cost of stash element ops
  measured (a slower `can` / method resolution is not acceptable for a memory fix on the delete path); the guard row.
  Then the re-takes and THE HOUR once more.  The first hour stays in the record as a FAIL of point 3's floor half.
* s551f: 173 of 184 differing files keyed, 19 tasks filed (6620-6639), a second range given (6640-6659).  THE HEAD:
  **#6634 Hash::Util::FieldHash + B::Hooks::EndOfScope (45 files / 16 distributions)**, then #6635 Socket names for
  Mojolicious (26 / 9).  Asked for: per head cause, how many distributions become IDENTICAL if it alone is fixed.

## 03:40 - 04:10  s551c member 6 (the memo fix), NARROWED by its measured cost; every bounded re-take green
* Condition 2 caught a regression in the first draft: `exists $Pkg::{name}` +62.6 %, a stash element read +27.6 %
  (`can`, `defined &{$s}`, `&{$s}()` in noise).  The fix is now the DELETE alone ("the name is being REMOVED from the
  stash" -- one clause); on that tree every kind is within noise (+-3 %; gensym -7 %), 60,000 connections leave the
  memo at 71 entries and the heap after a full collection at 31.3 MB.
* Condition 1 (the census of every special variable that holds a table, list or vector, at 2,000 / 20,000 / 60,000
  connections): only the detached-glob list (bounded by member 1's sweep) and the destroy registry (a weak vector,
  flat from 20,000) move.  Condition 3: the guard row in stash-hash-01.t (base: memo 3,011, fails).
* On `3b11e0d6`: targeted gate 41 files / 1,694 rows PASS; sweep TOTAL passing 18,842 (+0), clean; EVERYDAY 116 twice;
  the precheck SAME; **the full gate 382 files / 12,996 rows PASS** (`fullgate2.log` END 04:09:06).  Left: the
  bench-exec A/B and THE SECOND HOUR, both exclusive, queued when s551f's stand-in leg and s552a's whole CPAN-R run
  (flag on) are near their end, about 04:30.

## 04:15 - 04:30  The census finds ORDINARY silent wrongs: exit criterion 1 is OPEN again (5); `s552b-prompt.md` written
* s551f's stand-in runs: fixing #6634 ALONE makes 1 of its 16 distributions identical, #6635 alone 0 of 9, #6623 alone
  0 of 5 -- the loads stop at CHAINS.  Behind #6634 (namespace::clean users): #6643 (a `my @a` / `my %h` shadow inside
  a v1-seam block refuses: "Parser2 TODO: my-shadow ... (non-scalar)" -- a one-line program), #6644, #6600, #6622,
  ns-live-stash-hashes, #6645.  Behind #6635 (Mojolicious): #6646 (POSIX `dup2`), #6647 (Unicode::Normalize).
* Triage on the live store: **5 ordinary** silent wrongs + 128 rare: #6620 (`local @_ = ($ref)` flattens: Moo's
  generated checks), #6638 (utf8 turned on by a module's import: Test2::V0), #6641 (the raw-topic licence and a
  method named `next` / `print` / ...), #6644 (`use M VERSION -setup`), and **#6600, RAISED by me from rare** on the
  census's evidence (Sub::Exporter::Progressive's `goto \&Exporter::import` from a closure; filed by s552a as rare).
* **`s552/s552b-prompt.md`**: the four compiler-side ones (#6620 #6641 #6644 #6638), v2-20600, ids 6660-6679.  It
  needs `baselines/cpand-causes.tsv`, so it launches AFTER s551f's merge, in s551f's slot.
* TO WRITE when s551f's full table is in: the brief for the two LOAD CHAINS (#6634 + #6645 + #6600 + #6643 + #6622;
  #6635 + #6646 + #6647) -- ordered by "distributions identical if the whole chain is fixed", which s551f's chain
  runs measure.

## 04:30 - 04:50  s551f MERGED (code unchanged: -148 + the CPAN-D tool and census); s552b LAUNCHED; `s552c-prompt.md` written
* RULED for s551f: no full gate of its own (its diff is tools/, tools/t, docs, baselines; the box is held by the
  soak hour) -- the merge gate on merged main is its gate; light bars only (five tool tests 656 rows, five guards,
  `cpand verify` 382 files of 94, `cpanr verify`): `LIGHT-BARS END rc=0 04:40:57`.  MERGE-READY `85bb5186`.
* MERGED by fast-forward; its 28 tasks #6620 .. #6647 committed by name (`938ff1df`), then #6601 + s552a's note in
  #6501 (`bb622291` = main now).  Worktree `agent-afb14bb7312b78be7` REMOVED; its WHOLE scratch (157 MB: `run1/`,
  `repro/r1..r32`, `standin/`, `standin-runs/`, `census/`, `legs/`, logs) is kept at
  `~/pcl-agent-scratch/wt-archive/s551f-agent-afb14bb7312b78be7/` -- the stand-ins are the acceptance probe of s552c.
* **NOT DONE by s551f, owed**: the two whole-chain stand-in runs (EOS over 12 distributions, ALL over 24): four
  counts in `docs/rosetta-plan.md` 10e / 10f, two in DECIDED `## s551f`, one in the session log say "pending".
  Script `legs/standin2.sh` in the archive (its paths name the removed worktree: `$W` must be re-pointed).  s552c
  takes it as its BEFORE (its launch message must say so).
* MERGE GATE `review-mergegate-148f` queued 04:46 behind the hour (log `s552/review/merge-gate-148f.log`).  The code
  is -148's, so the label stays MAIN-READY-148; the gate proves the tools change (Rosetta + everyday run through
  the changed tool).
* **s552b LAUNCHED** 04:45 (Opus, a new worktree, base `bb622291`): FIVE members -- #6620 #6641 #6644 #6638 and
  **#6643** (added: the non-scalar seam shadow; a one-line program does not compile; a link of both load chains);
  v2-20600, ids 6660-6679.
* **`s552/s552c-prompt.md`** (committed; launches in s551c's slot after its merge): the namespace::clean chain as
  ONE design -- a must-win `B::Hooks::EndOfScope` whose `on_scope_end` queues its block on the loading unit's
  UNITCHECK queue (takes Module::Implementation, the XS / PP implementations, Sub::Exporter::Progressive and the
  field hash off the load path; the difference "end of scope vs end of unit" is listed), `Hash::Util::FieldHash` as
  a shipped module (the id-reuse question first), #6600, #6622, and a measurement of what Package::Stash::PP asks of
  a stash.  v2-20700, ids 6680-6699.  The Mojolicious chain (#6635 #6646 #6647) is the brief after it (s552d).
* s551c: its bench A/B before the second hour shows no stash row moving; `sigarith` +13.9 % and `accum` +23 % (the
  two smallest timings) -- ORDERED: three more rounds of those two after the hour, against -148's code, and a bisect
  if either is slower in all three.  With them the method-call question of s551d: **`meth.pl` is LOST -- MY SLIP
  (the archive of s551d kept legs and logs, not `m4/bench/`)**; the stand-ins are bench-exec's `methret` /
  `methinh` on -147 / -148 / tree.  RULE: an archive keeps the WHOLE scratch unless it is over a few hundred MB.
* Second hour: started 04:38:50 on `3b11e0d6`, ENDs about 05:39.

## 04:50 - 05:00  Review of s552b members 1 + 2 while the hour runs (probes `s552/review/p-b/b1..b3.pl`)
* Member 1 (#6620, `4c7d03c3`): `p-copy-array` / `p-copy-hash` are now a fresh container + the assignment's own fill
  (60 lines of a second walk deleted).  b1.pl, 16 groups: tree = perl; main wrong in 4 places -- and ONE the task did
  not name: `local %h = %$obj` left `%h` BLESSED (the old copy took the `:__class__` key).  Asked: a guard row on it,
  and the callers of the two copies named in the report.
* Member 2 (#6641 + the neighbour #6660 `for (1..N) { while (<$fh>) {} }`, `bf394bd4`): `_topic_arrow_calls`, the
  interpolations' code spans, a readline token.  b2 / b3: tree = perl.  SENT BACK: a scan that dies LICENSES the
  loop (`eval { scan } || []` then `return 1`) -- must refuse; no `unless` in new lines.
* s551c member 6 read (the diff of `3b11e0d6`): the unmemoized name is passed on the delete path alone, three call
  sites, the 65,536 clear stays the backstop.  Nothing to object.

## 05:00 - 05:10  s552b members 3 + 4 reviewed
* Member 3 (#6644, `58652168` + `fdeeeb70`): the version token is decided by what is written AGAINST the number
  (toke.c's rule).  My probe b4 / b6: the `-word` forms are perl's.  FOUND: after a version a single-letter `-X` (a
  file test in perl) is a string on the tree, and `use VM 1.2 -f $0` dies -- PPI lexes `1.2 -w` as a binary minus + a
  word.  Not a regression (main handed the version to import for all of them).  FILED #6661 (rare), listed; asked for
  its section in `docs/ppi-upstream-bugs.md` + the report row (rule 13's log).  #6660 = member 2's readline hang.
* Member 4 (#6638, `9c10f19c`): the import-effects reader gains the `utf8` effect (`utf8->import` in a module's
  import, one no-argument delegate level, a written-out `$_->import for qw(..)`); a source with a high byte and no
  `use utf8` is read again, decoded, when a `use` of the file turns utf8 on.  25 rows: 20 perl's (base: 13 of those
  wrong).  **FOUR rows right on base are wrong on the tree** (a module that turns utf8 on only for an argument;
  `-no_utf8`; `no utf8` afterwards; a block-scoped `use`): conditions are not read, the reading is whole-file --
  listed (`ns-import-effect-conditions`).  ACCEPTED, with a population measurement owed: the files of every
  population whose reading FLIPS, each run against perl base vs tree.
* **FOLLOW-UP TO FILE at s552a's merge**: the `--ask-perl-about-imports` flag can answer "does this `use` turn utf8
  (or a feature) on" EXACTLY -- the hint bits after the real import -- once its answer carries hints.

## 05:39  s551c's SECOND HOUR PASSES ALL FIVE POINTS (on `3b11e0d6`; `soak-server60b.log` END rc=0 05:38:52)
* `SOAK: server minutes=60.00 iterations=720002 rss_start=67828 rss_end=124460 rss_max=131820 fds_max=7 exit=0
  iter_per_s=200.0 gc=211 gc_floor_q2_kb=86453 gc_floor_q4_kb=86044 gc_pause_max_ms=18 hup_ms=0.1 term_ms=0.1`,
  0 bad requests.  Point 3: floor q4 - q2 = **-409 kB** (bound 600; the first hour +1,633), RSS Q4 max 129 MB <=
  1.25 x Q2 max 126 MB.  Older-generation floors 29.9 / 29.4 / 32.8 MB: three collections in an hour show no trend
  either way -- recorded as that, not as a finding.
* **EXIT CRITERION 3 is met by the PROPOSED criterion** (docs/soak-test.md; the owner's word on the criterion itself
  is still open -- to bring up at session end).  The first hour stays recorded as a FAIL.
* Owed by s551c before MERGE-READY: three bench rounds (m147 / m148 / tree: `sigarith`, `accum`, `methret`,
  `methinh`), the records, the rebase, one everyday run.
* s552b member 5 (#6643, `80651abd`) probed, b7.pl 14 groups: tree = perl everywhere, main refuses.  All five members
  committed.  Ruled: the brace-deref refusal stays (filed as a candidate), the three listed rare silent wrongs get
  TASKS too.  Owed: member 4's population measurement, the bars.

## 05:48  MERGE GATE of the s551f merge: green (`s552/review/merge-gate-148f.log`, END rc=0 05:48:14, on `390ae645`)
* Gate **382 files / 12,994 rows `Result: PASS`** (+7 rows: the register's CPAN-D keys); ROSETTA 626 of 650;
  EVERYDAY 116 of 122 twice.  No history rows (the tree was dirty with s551c's notes in #6521 / #6523; the code is
  -148's, whose rows exist).  CLAUDE.md + STATUS.md: 12,994.  Pushed.

## 06:33  CI green on the push (`77e7a0ca`); s551c's bench rounds: the two suspects were noise, the method question stays open
* `gh run list`: CI `77e7a0ca` success (the s551f merge + records).
* s551c, two rounds, median of 10, tree against -148's code: `sigarith` -3.2 / +6.2 %, `accum` +1.0 / +2.0 % (per-sample
  spread ±15 %), `methret` +1.2 / +1.4 %, `methinh` +0.5 / -0.1 %.  RULED: no third round, no bisect (my "slower in
  all three rounds" trigger was too literal for a sub-noise difference).
* The method-call cost of s551d does NOT reproduce on bench-exec's own rows: -148 against -147 is -5.8 / -4.9 %
  (`methret`) and -3.9 / -2.6 % (`methinh`) -- FASTER.  The +8..11 % was measured on a program that is lost.  At
  s551c's merge the CLAUDE.md cost flag is reworded: "s551d: one method-call program +10 %, not on bench-exec's
  method rows (#6560)".
* s551c's slip: an exclusive waiter queued one minute after s552a's long bounded leg blocked every bounded start
  from 06:13 to 06:32; it killed the waiter itself.

## 06:40  s551c MERGE-READY and MERGED by fast-forward = **MAIN-READY-149** (code `3ff5d35e`; generation v2-20400 unchanged)
* Its report: six members (#6521 stash delete + the memo, #6523 the `$.` / EOF tables, #6522 the weak socket cache
  + socketpair's retry, #6520 `PCL_GC_LOG`); full gate 382 / 12,996 on its pre-rebase tree, sweep 18,842 (+0) clean,
  EVERYDAY 116 (also on the rebased tree), ir-conform 337 / 0 / 0 stale, ir-host-leak 31, ir-inventory 788;
  hello 0.19 s / 52.9 MB unchanged.  Rebased by me onto main (records only since its own rebase), no conflict.
* CLOSED with the merge: #6520 #6521 #6522 #6523 (no baseline row is keyed on them; the register guard passes).
  #6540 stays open (rare, filed by the batch).
* Merge gate `review-mergegate-149` queued (expected 382 files / 13,003 rows).

## 06:49  MERGE GATE of -149: green (`s552/review/merge-gate-149.log`, END rc=0 06:48:47, on `c23e4115`)
* Gate **382 files / 13,003 rows `Result: PASS`**; ROSETTA 626 of 650 (history row committed by the script);
  EVERYDAY 116 of 122 twice (row recorded).
* RECORDS: CLAUDE.md "Test Status" replaced in place (MAIN-READY-149 `3ff5d35e`; the SOAK sentence: criterion 3 met by
  the PROPOSED criterion; IN FLIGHT s552a, s552b, s552c; s551d's cost flag reworded; a `PCL_GC_LOG` line in Quick
  Reference), the -148 paragraph at the top of HISTORY part 1; STATUS.md: 13,003 and a NEW row for the long-running
  server.  **CLAUDE.md is at 39,930 characters: the next merge needs a real trim** (candidate: the cost-flag list).
* **s552c LAUNCHED** 06:42 (Opus, a new worktree, base `c23e4115`; v2-20700; ids 6680-6699); it inherits the census's
  unrun whole-chain stand-in run EOS as its BEFORE.
* s552b: rebased onto -149; member 4's three flipped files = one fixed, two identical on both sides (the timeouts were
  box load); its subset 12 -> 19 of 23 files.  A micro bench of member 2's cost (the loops that lose the licence) is
  ordered.

## 07:00  s552c: members 1, 2, 4 committed; RULING IN ADVANCE on member 5 (Package::Stash)
* Its BEFORE: the census's whole-chain stand-in run EOS = **0 of 12 distributions, files 1 of 46** (the stand-ins
  never clean, and more stands behind); run ALL exited rc=2 inside the leg -- stays "pending" for s552d.
* Member 1 (`e54ea241`): `builtin::queue_end_of_compile` (a per-unit end-of-compile queue, chained to the outer unit:
  a module's import queues for the importing file), the must-win `lib/B/Hooks/EndOfScope.pm`, a facts overlay for
  `on_scope_end (&)` because the prototype walk skips every `B::` module.  ASKED: narrow the skip by mechanism (a
  shipped shim is never skipped) and drop the overlay, or say what the skip protects.  Member 4 (#6622) in the same
  commit.  Member 2 (`5777efbc`): FieldHash as a hidden tie; the tied-hash paths now pass the key AS GIVEN (perl
  does: a reference key reaches FETCH / STORE unstringified).
* Member 5: Package::Stash::PP's `add_symbol` aliases a stash from a hashref (`local *__ANON__:: = $namespace`) --
  live-stash territory.  **RULED IN ADVANCE**: no live stash hashes; if the measurement confirms it, a must-win
  `lib/Package/Stash/PP.pm` in plain Perl over symbolic references (the place perl fills with Package::Stash::XS),
  with four conditions: the API-call table from the sample's closures first; a tidy die for what it cannot do; the
  distribution's own tests as the acceptance table; the behaviour table (a package variable of the same name must
  survive the clean).
* archived: s551c's scratch without its four tree extractions (`wt-archive/s551c-agent-aa6eca77926c8c9fd/`, 3.3 MB,
  the bench programs included); worktree and branch removed.

## 07:30 - 08:00  s552b's bounded bars clean; s552c: the Package::Stash shim, the `B::` skip, a NEW ordinary silent wrong (#6680)
* s552b on the rebased tree (`4aa2d5af`): corpus-diff IDENTICAL (111), emission-ab 54 SAME, gate-SET diff empty,
  sweep 18,842 (+0) clean, 14 companion files unchanged, drop census = blessed.  Its two "UNSTABLE" rows are the old
  ones of every sweep (method.t 96 since s532c, magic.t 110 the `$0` row).  Owed: leg C (the micro rows + the whole
  CPAN-D run), everyday / Rosetta, records, the full gate.
* s552c member 5: namespace::clean is the ONLY caller of Package::Stash in the sample; the real PP module dies in
  `add_symbol` on every import (the stash alias).  Its shim plan ACCEPTED (my ruling in advance).  The behaviour
  table WARM: perl's on every row but the `no namespace::clean` window (#5602, listed).  **COLD** (a module's first
  build) post-clean imports are removed too (#2702: a module's own `use` lines run twice on that run) -- ASKED: the
  whole table cold, STOP if anything else is removed, a task for it.
* The `B::` skip: narrowed by mechanism (`pcl_ships_module`: a module PCL ships is never skipped) and the overlay
  dropped -- but it then walks Carp, warnings, mro, IO::Handle for nearly every file: I gave it name-resolution
  bars (corpus-diff explained, gate-SET scan, transpile time cold / warm, the sweep) and a fall-back (must-win shims
  only).
* **#6680 (NEW, ordinary, SILENT, base too)**: a parenthesised list holding an array as a ternary arm or the right
  side of `&&` `||` `//` is ONE ELEMENT PER ARRAY in every one-level consumer -- `join " ", $c ? (@a, @b) : ()` prints
  `ARRAY(0x..) ARRAY(0x..)`.  Found through namespace::clean's `-except`.  RULED: lands in s552c as member 5b (its
  own commit, corpus-diff, the run-time-context probes, a cost row).  Triage: 6 ordinary until it merges.

## 08:05  s552c: the namespace::clean behaviour table COLD and WARM
* 11 programs, perl / PCL cold / PCL warm (a private cache per row): = perl everywhere except R05 (`no
  namespace::clean`, #5602, both) and R10 COLD: a function imported AFTER the clean and called as a METHOD is gone
  on a module's first run only (#2702's double `use`) -- filed **#6690** (silent, first-run-only, rare).  A later
  sub, Moo's accessors, `use overload` after the clean, `use constant` after it: perl's, cold and warm.
* Tasks filed by s552c: #6680 (ordinary; member 5b), #6681-#6684 (the Package::Stash shim's limits), #6685-#6688
  (the listed differences: scope end at the unit, a field hash never frees, tied-key strings, an eval tail), #6689
  (rare silent: `($c ? @a : @b) = LIST` is a scalar store; base too), #6690.
* The 13 detector lines on a warm Moo run are #6631 (`mro::get_linear_isa` lacks `($;$)`), base too.

## 08:35  s552a MERGE-READY, reviewed, MERGED by fast-forward = **MAIN-READY-150** (code `f709a4da`; no generation bump)
* `pcl --ask-perl-about-imports` (#2610; `PCL_ASK_PERL_ABOUT_IMPORTS=1|LIST`): the ONE predicate
  `Pl::Parser::use_unresolved_reason` picks the `use` lines the static reading could not resolve; a child perl
  answers; the answer is in force just BELOW the line; cached under `<cache>/ask/` against the md5 of every file the
  line loaded; the setting joins the compiler fingerprint only when set.
* MY PROBE of the owner's guarantee (`s552/review/p-a/a1.pl`, a module that writes a marker file when loaded):
  `pl2cl` with the flag off writes NO marker and its emission is main's byte for byte (paths aside); with
  `PCL_ASK_PERL_ABOUT_IMPORTS=1` the marker is written by perl and `print defgh` / `abc + 1` print 5 / 4 as perl
  (off: `defgh` / 3 + the detector's line, which now names the flag).
* Its bars: corpus-diff IDENTICAL (111), emission-ab 54 SAME, sweep 18,842 (+0) clean, EVERYDAY 116, ROSETTA 626,
  full gate 382 / 13,028 on its tree; cost flag off within noise (Test::More 1.202 -> 1.185 s).  With the flag ON:
  CPAN-R 108 of 135 (files 366 of 426) -- `pow2.t` fixed; 410 lines asked in 8.1 s.
* **A FINDING ABOUT MAIN, not the batch's**: List-Gen `t/06-load.t` crashes on main (the s550f cause: `use List::Gen
  0.1` runs the module's own VERSION, a listed `goto &{*glob}`) and has NO row in `baselines/cpanr-causes.tsv`: the
  recorded CPAN-R file count is one too high.  OWED at the round: the row, by edit.
* #2610 STAYS OPEN (its rows in the CPAN-R cause table stay: the default build is unchanged).  #6600 #6601 filed.
  Listed by it: `ns-use-list-barewords` (`use POSIX floor, ceil;` without strict dies on main too).
* **CLAUDE.md TRIMMED** for the flag's line: the cost-flag list (16 flags + the two taken back + line tracking) moved
  to REFERENCE "Standing rules from the review rounds" -> "The cost flags", complete again (the three flags I had
  shortened out today are back in it); CLAUDE.md is at 39,375 characters.
* FOLLOW-UP TO FILE (mine): the flag can carry the HINTS after the real import (utf8, features) -- the exact answer
  for s552b's `ns-import-effect-conditions`.

## 08:54  MERGE GATE of -150: green (`s552/review/merge-gate-150.log`, END rc=0 08:53:58, on `d2b5f0da`)
* Gate **382 files / 13,028 rows `Result: PASS`**; ROSETTA 626 of 650; EVERYDAY 116 of 122 twice.  No history rows
  (the tree was dirty with s552d's new #6700 at the record step) -- re-taken once on a clean tree, see below.
* RECORDS: CLAUDE.md Test Status = MAIN-READY-150 `f709a4da`, 13,028, triage 6 ordinary (#6680 joined) + 131 rare,
  IN FLIGHT s552b / s552c / s552d; the -149 paragraph to HISTORY; STATUS.md: 13,028 and a sharp-edge paragraph on
  the flag ("PCL reads your program without running any of it").  #6586 filed (the flag could carry perl's hints).
* **s552d LAUNCHED** 08:43 (Opus; base `d2b5f0da`; v2-20800; ids 6700-6719).  ITS FIRST FINDING VOIDS A NUMBER: the
  confinement shows only the checkout, the corpus and the closures' `-I` directories, so stand-ins under
  `~/pcl-agent-scratch/wt-archive/` are INVISIBLE inside it and an `-I` to them is silently dropped.  s552c's "EOS =
  0 of 12" measured the bare chain -- VOID (MY slip: my launch message pointed it at the archive).  s552d re-takes
  EOS and ALL with the stand-ins in its own worktree and files the tool's silent drop.  RULE for a launch message:
  stand-ins and fixtures for a CONFINED run are COPIED into the agent's worktree scratch.
* s552d member 1: SO_REUSEPORT / IPV6_V6ONLY / SO_PROTOCOL are not among SBCL's grovelled constants and differ by
  OS -- a per-OS table ACCEPTED, with "a constant that exists must WORK through setsockopt / getsockopt".  **OPEN,
  being measured: `lib/Socket.pm`'s existing constants are Linux's numbers** -- an internal vocabulary the runtime
  translates (then macOS works), or passed straight to the OS (then every setsockopt is wrong on macOS today: the
  owner's portability rule makes that the next batch's first member).
* s552b: **CPAN-D 38 -> 41 of 94** (files 188 -> 193) on its one run; member 2's cost: an allowlisted-name method
  call in a range loop +14.2 % an iteration, an interpolated call +8.7 %, a readline +8.8 % (the wide readline
  refusal STAYS: a readline can call a tied handle's code); member 1 -19.5 % a call.

## 09:00  -150's history rows LOST twice (agents' task files dirty the tree); the Socket finding is the bad case
* The re-take (`record-150.log`): clean at its start, dirty four minutes later (#6701 #6702 filed by s552d): ROSETTA
  626, EVERYDAY 116, no rows.  NOT appended by hand.  FILED **#6587**: the record step should not count task-store
  files as dirt.  MAIN-READY-150 has no history row; its numbers are in this file and in CLAUDE.md.
* **s552d: the answer is (b)** -- `%p-setsockopt-impl` / `%p-getsockopt-impl` hand the level and the option straight
  to the OS and `lib/Socket.pm` types LINUX numbers: every `setsockopt` of a PCL program is wrong on macOS today
  (**#6701**, ordinary on macOS).  `socket()`'s domain is translated, the sockaddr is re-packed in one layout: both
  self-consistent.  **RULED: member 1b of s552d** -- one name -> number primitive over `sb-bsd-sockets-internal`,
  every runtime reader of a socket number on the same source; proof on Linux = no constant moves + OS-independent
  round-trip rows + ten soak minutes; cap about 150 lines.  #6701 STAYS OPEN ("fixed by construction, unproven on
  macOS").  **FOR THE OWNER: CI has NO macOS leg** (`ci.yml`, `container.yml`, `install-matrix.yml` all run on
  ubuntu-latest) -- the portability rule names one; to bring up at the session's end.
* #6702 (rare, fixed in s552d): `socket(AF_INET6, ...)` made an IPv4 socket and answered true -- now it fails as
  perl's would on a box without the family; real IPv6 stays open in the task.
* s552b: App-supertouch's timeouts are the cold cache (the BASE timed out twice at the run's 60 s clock, the tree
  passed warm); CPAN-D stands at 41 of 94.  Asked: the name of the module whose first compile takes about 60 s.

## 09:20 - 09:50  The whole-chain stand-in counts are REAL now; s552d's member 1b in; #6680 narrowed to arms that can hold a list
* **EOS = 3 of 12 distributions (files 28 of 46); ALL = 6 of 24 (files 38 of 83)** -- s552d, confined, on the base
  extraction `d2b5f0da`, the stand-ins proven SEEN (`%INC` rows).  EOS is s552c's BEFORE.  s552d writes both into
  the "pending" places.  #6700's fix (the confined runner refuses an `-I` directory it does not show) is in s552d.
* s552d member 1b: one table (about 35 lines) + about 25 changed in the readers; all 35 numbers the OS sees are
  unchanged on Linux and equal perl's; three more base silent wrongs fixed with it (#6702: `shutdown(7)`, a bind
  with an AF_INET6 sockaddr on an inet socket, a short sockaddr); #6703 (the shim exported IPPROTO_* / TCP_NODELAY
  by default).  #6701 stays open: unproven on macOS.
* **A DIFFERENT KIND of failure, asked to be measured, not fixed**: Mojo-OBS-Client ends in SBCL's "Thread local
  storage exhausted", a fatal halt of the image -- possibly a size limit of the default build (how many distinct
  symbols get dynamically bound; the slope per package variable / `local`).
* s552b: Test2::V0 on an EMPTY confined cache takes 124 s to load here (127 modules transpiled then compiled once):
  a sample run's 60 s clock kills each file mid-compile until something warms the cache -- #6666 (tooling).  Its
  re-take on -150: corpus-diff IDENTICAL, lib 54 SAME, inventory unchanged.
* s552c rebased onto -150 clean; the narrowing's bars re-taken (corpus-diff adds nothing, gate-SET 0 lines, the three
  shims never asked by the flag).  **#6680**: every site it changed in the corpus / lib / artifacts was an arm with
  NO array (nested scalar ternaries, two strings) -- SENT BACK; now only arms that can hold a list pay the flatten
  (`e3052ced`: the stronger existing proof + a ternary of two such arms, inside the helper; `gen_comma_form`'s own
  predicate untouched: #1141).  `cl/pcl-pack.lisp` is back to its pre-#6680 bytes.

## 10:40  s552b MERGE-READY -> MERGED = MAIN-READY-151 (code `6fb408ae`, v2-20600); #6704 measured; #6695 into s552c
* **s552b**: its full gate 382 files / 13,041 rows PASS (END rc=0 10:38:02, on -150); rebased onto main (records
  only moved) and fast-forwarded.  Five members (#6620 #6641+#6660 #6644 #6638 #6643), all reviewed with my probes.
  **CPAN-D 38 -> 41 of 94 (files 188 -> 193)**, sweep 18,842 (+0), EVERYDAY 116, ROSETTA 626.  CLOSED with the
  merge: #6620 #6638 #6641 #6644 #6660 #6643 (no baseline row keyed on them).  Its cost line is in REFERENCE "The
  cost flags".  Filed by it: #6661 - #6666 (#6666 = a CPAN-D run on a cold confined cache times out: Test2::V0's
  127-module closure takes about two minutes once).
* TRIAGE after the closes: **3 ordinary** (#6600 #6680 #6695: all in s552c) + 131 rare.  The instrument reads the
  words SILENT WRONG: #6680 and #6695 said "SILENT:" and were not counted -- subjects corrected by me.
* **#6704 (s552d measured; I confirmed on main)**: a size limit of the default build -- 3,400 lines of
  `our $xN = N;` run, 3,600 HALT the image ("Thread local storage exhausted", 34 lines of C backtrace, no output,
  no END).  One of SBCL's 4,096 thread-local slots per assigned package variable.  Moo two attributes: 966 slots;
  a partial Mojo::UserAgent: 2,197.  **BRIEF WRITTEN: `s552/s552e-prompt.md`** (the cell macros take no slot;
  `--tls-limit` at the start; a tidy line; v2-20900; ids 6720-6739) -- TO LAUNCH in the slot s552b frees.  Three
  CPAN-D rows are keyed on it already (s552c's cause-table edit).
* **#6695 (s552c found; ordinary silent, on main too)**: a bareword naming a sub that an import installs at BEGIN
  is the STRING in every list position when strict is off -- my probe: wrong in nine positions, right as a lone
  scalar; right under `use strict`; **wrong under `use Moo` alone** (the unit does not know Moo turned strict on).
  RULED: member 6 of s552c, the sweep stopped, the fix at the one place the list positions pass, a break table.
* s552c's acceptance over EOS's 12: **6 of 12 distributions, files 32 of 46** (stand-ins: 3 of 12, 28 of 46); no
  file lost against the stand-ins.  s552d: Unicode::Normalize in (my probe: 51 lines = perl).
* NOT a regression, checked on -149 / -150 / the three trees: a bare `use Moo` prints 8 detector lines on stderr
  (`Moo::_linear_isa` parsed with mro's prototype): it is #6631's.
* MY SLIP: one probe `cd`-ed into s552b's worktree at the top level of a command (the harness moved my working
  directory there); back at once.  Subshells only.
* The merge gate script now commits the task store before each recorded run (#6587's workaround) and commits the
  everyday history row.

## 10:54  MERGE GATE of -151: green (`s552/review/merge-gate-151.log`, END rc=0 10:53:55)
* Gate **382 files / 13,041 rows `Result: PASS`**; ROSETTA 626 of 650 (no row: a task file arrived DURING the
  three-minute run -- the script's commit before the run is not enough, #6587 stays); EVERYDAY 116 of 122 twice,
  its row committed.  RECORDS: CLAUDE.md Test Status = MAIN-READY-151 `6fb408ae`, v2-20600, 13,041, CPAN-D 41 of
  94, 3 ordinary (#6600 #6680 #6695), the #6704 limit named among the default build's limits; the -150 paragraph
  to HISTORY; STATUS.md 13,041.
* **s552e LAUNCHED** 10:45 (Opus; base `928daf3d`; v2-20900; ids 6720-6739).  Its census: only `(boundp 'S)` over a
  constant symbol takes a slot, at LOAD of the code (19 macro sites; Pl/ emits none); a slot-free test exists on
  2.5.2 and 2.6.0 (the global value against the unbound marker, two instructions).  A real `./pcl` run takes MORE
  slots than the task's table (Moo: 959 on run 1, 1,186 compiled).  DESIGN ACCEPTED: one helper for all 19 sites;
  specials keep `boundp`; the really-bound names closed BY NAME if one predicate exists, else the case listed.
* **s552c member 6 (#6695) ACCEPTED** as the general lowering: one condition in `PExpr::_mark_unplaceable_bareword`
  (a strict-off value-position bareword takes the image mark, as the lone scalar did); strict units
  byte-identical; corpus-diff 4 of 111 files (strings that stay strings); my b1 / b3 and s552d's timer face = perl.
  NOT taken, filed: the import-effects reader does not know `strict->import` (Moo, Mojo::Base); `-Num` under strict.
* **s552d's walk** (Mojolicious 9.54, confined): Mojo::Base / DOM / URL / Template / Util load and match perl; then
  **#6706** (a value-position `local` whose right side reads its target: Mojo::JSON), **#6485** (`CLASS->can`
  auto-requires the class's file: the EV reactor), **#334** (`CLASS->can('SUPER::can')`: no Mojolicious program
  loads), the timer face of #6695.  RULED ordinary BY REACH, all three; none fixed in s552d: THE NEXT BRIEF's
  members (to write from its tasks when the walk ends).

## 11:40  THE SCALING REVIEW (the owner, HIGH PRIORITY): three reviews filed, the first launched
* The owner asked what blows up a large file -- measured by me on main: NOT PPI (3,000 statements: 0.15-0.23 s,
  22-27 MB, linear); the transpile is quadratic for ANY statement (`print "x$_\n";` x 3,000 = 12.3 s / 740 MB).  A
  50 ms stack sampler: 63 % inside `_lower_block` -> `_lower_block_1` -> `_blk_expr` -> `_blk_tail`, which recurses
  once per statement and copies the rest of the list at every level; a second quadratic for interpolating strings
  (`_postderef_qq_active_for`: 37 % inclusive).  #6720 (filed by s552e with this measurement), now HIGH.
* The owner's word: a full review of the parser, then the code generator, then the runtime, for memory and speed;
  how they run is mine.  FILED **#6588 #6589 #6590** (high).  BRIEF: `s552/s552-scaling-review-prompt.md` -- one
  instrument (`tools/scaling-probe.pl`: axes x N / 2N / 4N x phases PPI / transpile / SBCL compile / run beside
  perl; the exponent for time and for peak memory; a sampler names the function), a targeted read, the population
  of real code to rank; ONE document `docs/scaling-review-s552.md`; NO fix in a review.
* HOW THEY RUN (my decision): one Opus agent per review, in order; a review is read-and-measure work under a memory
  cap, so it runs BESIDE the three batch slots.  **s552p (the parser) LAUNCHED 11:40** (base `c97b0000`; ids
  6740-6759): it builds the instrument and sends the whole source-shape map first.  s552q (6760-6779) and s552s
  (6780-6799) start when the instrument is committed.  FIX BATCHES take ordinary slots: #6720's is the first, when
  s552c has merged; it goes AHEAD of the Mojolicious follow-up (#6706 #6485 #334).
* TRIAGE: 4 ordinary now (#6600 #6680 #6695 in s552c; #6485 raised by s552d on my ruling: `CLASS->can` answers
  true for a class perl never loaded).
* The sampler is kept at `~/pcl-agent-scratch/s552/review/Sampler.pm`.

## 12:45  The scaling review's first findings; TWO FIX BRIEFS written (s552f, s552g); #6593 reduced by me
* s552p's instrument reproduces my calibration.  **Finding 1 (parser)**: a module `use`d N times re-merges its
  prototype facts (`Pl::Environment::_sited_record` + one Data::Dumper per call: 12 N^2 calls) -- 300 `use constant`
  lines 16.8 s, 600 lines 73.6 s; `lib/Errno.pm` (135 lines; every `%!` program) 4.4 s once per cache.
* **#6593 (FILED by me, high; the owner asked "SBCL can't run a loop with 1K statements?")**: it is SBCL's own
  compiler, on ONE shape -- a RAW lexical that starts at a LITERAL and is changed by literals many times.  PCL:
  `my $s = 0;` + 200 x `$s += N;` 12.4 s, 400 x `$s++` 17.1 s, 400 in a loop > 120 s; start not a literal 1.8 s;
  addend a variable 2.8 s; PCL_OPT=none 1.2 s.  Hand-written Lisp (2.6.0, N = 200): 28-43 s; a parameter as start
  0.07 s; `(declare (type fixnum s))` 0.6 s; a lower policy or `(type t)`: no help.  The phase is NOT profiled yet.
  s552p told: `$s += literal` as an axis's filler body measures this bug in every C cell -- change the body.
* Leads for the code generator (s552p's map, not yet examined): the emitted TEXT nests one level per `my` / `local`
  (500 file-level `my`s = 1.3 MB of Lisp; 1,000 hit the 3 GB cap in `Pl::CLForm::to_string`); real maxima: 74 `my`s
  in one block, subs of 356 and 479 statements.
* **BRIEFS**: `s552/s552f-prompt.md` (#6720 + `_postderef_qq_active_for` + the `use`-facts merge: three refactors of
  a walk, EMISSION BYTE-IDENTICAL, no generation bump, no sweep; ids 6800-6819) -- TO LAUNCH when s552c has merged;
  `s552/s552g-prompt.md` (#6593: the phase, then the mitigation that is free at run time, preferably in the macro;
  v2-21000; ids 6820-6839) -- TO LAUNCH in the next free batch slot.  Both go AHEAD of the Mojolicious follow-up.
* s552c: final2 accepted (acceptance 8 of 17, files 37 of 70); new causes behind the #6695 rows: #6699 (a circular
  `use` importing a variable, first-run only: rare, #6690's family), #6591 (speed: pure-Perl LZW of 6.7 MB),
  #6592 (`use Test::More qw(no_plan)` drops the prototypes).  FACT for the samples: the corpus tool copies each
  file's distribution to its own path, so every CPAN-D / CPAN-R file runs the distribution's modules FIRST-RUN.

## 13:05  THE OWNER: keep THREE running -- no new launch as old ones finish until the count is at three
* FIVE are running (s552c, s552d, s552e; the reviews s552p, s552q -- s552q launched 12:55 from s552p's instrument
  commit `f875fa90`, ids 6760-6779).  My "a review runs beside the three slots" was wrong: the number counts every
  agent.  NO LAUNCH until two have finished; then one in, one out.
* THE QUEUE, in order, each when the count is below three: **s552f** (needs s552c merged; + s552p's cubic
  `_promote_captured` finding if its fix is verdict-identical: then the sweep is owed), **s552g** (#6593),
  **s552s** (the runtime review, #6590), the Mojolicious follow-up (#6706 #6485 #334), #6581 / #6372.
* s552p, second finding: `file-lexicals-subs` -- N file-level `my`s each read by a later named sub: T = 12.6 s at
  200, 93 s at 400 (k 2.9); 96 % in `Parser2::_rename_captured_file_lexicals` -> `_promote_captured` (decls x subs
  x statements x a parent walk).  CORRECTION of an earlier lead: "one sub of 500 statements does not compile" was
  #6593 through the generator's literal counter; with an opaque counter 400 statements compile in 0.5 s; the
  loop-body cell (400 statements: 3 s / 390 MB in SBCL) is real beyond it.

## 13:50  THE OWNER: the code generator is discussed TOGETHER; the fork is approved; s552d's walk is at its end
* **THE OWNER'S WORD (paraphrased): everything about the code generator is discussed with them, together.**  So: NO
  code-generator fix batch is launched on my own -- `s552g` (#6593) STAYS UNLAUNCHED; the one-form / chunking /
  promotion design, the flat emission of nested `my`s and the literal-counter mitigation go to the owner as ONE
  discussion when s552q's part is in.  s552f (three walks, emission byte-identical) I told the owner I would still
  run unless they say otherwise.
* **The fork of the exit build: APPROVED by the owner** (asked what needs forking: the script's fasl is compiled in
  the exiting process; a FATAL SBCL error there -- heap exhausted in a GC-inhibited section, TLS exhausted -- ends
  the process with status 1 after the program ran correctly; nothing can catch it; only another process can).
  s552e member 4: the parent waits and exits with the program's status; the cause goes into the `.failed` marker
  (the module-build convention), NOT to stderr -- s510f's rule (both fds to /dev/null, a pipe reader sees EOF when
  the program ends) STAYS; my "one tidy line" withdrawn.  #6721 (SBCL's fun-name hashset at 256 same-named
  functions in one file) is fixed upstream in 2.6.4: nothing to report.
* **s552q, finding 1**: the statements after a file-level `my` are ONE top-level form and SBCL's compile of one
  function is super-linear (constraint propagation 45-81 %; lifetime analysis for loops / labels): 300 regex
  statements 4.1 s / 581 MB as one form vs 0.9 s / 96 MB as N forms; 600 for-modifiers 32 s / 969 MB vs 1.1 s;
  arith.t 1.8 s / 123 MB vs 0.4 s / 9 MB; paid twice on a first run.  Real sizes: p95 179 in test scripts, max 548.
  `_oversized_top_decls` promotes only by characters (20,000) or eval blocks (40).  ASKED: option (C) chunking
  inside the scope measured beside (A) promote-by-statement-count and (B) the cheap policy, for file level, sub
  bodies and loop bodies.  FOR THE DISCUSSION.
* **s552d's walk is DONE** (WIP `b00e6f0b`): all 11 programs, Mojo::Base through Test::Mojo, give perl's stdout and
  status ON STAND-INS; `docs/rosetta-plan.md` 10g holds the 17 steps.  THE ORDER THE LAYERS FALL: FieldHash (s552c),
  #6706, #6485, #334, #6704 (s552e), #6709 (next::method + the anonymous sub as a frame: the same predicate as
  s552c's #6600 fix), #6695 (s552c), #6707, #6708, #1718 (`${^POSTMATCH}` empty: Mojolicious misroutes silently),
  #6710 (@ISA edited twice on the first run: #6690's family).  **#6708: a Test::More function called through a
  code ref with an array -- a FAILING TEST PASSES** (23 harness defuns with fixed lambda lists; builtin:: / utf8:: /
  CORE:: natives share the bug).  Silent, ordinary by reach: #6708 #1718 #6710.  Fixed in s552d beyond its brief:
  IO::Handle::blocking (#2011), IO::Poll.  It goes to its bars now.

## 15:05  THE USAGE LIMIT stopped agents at about 14:25 (reset 15:00); THREE resumed / running, TWO PARKED
* Stopped by the limit: s552d, s552q, s552p (each notified "failed: 5-hour limit"; work saved, worktrees clean).
  s552c (its exclusive whole CPAN-D run holds the box since 14:19) and s552e (member 4) were not stopped.
* **RUNNING (three, the owner's number): s552c, s552e, s552p** (resumed by SendMessage: only its end-to-end leg is
  owed, then MERGE-READY).  **PARKED until a place frees, in this order: s552q** (resume by SendMessage to
  `a1ea5fda38ea41eb4` when s552p has merged: it owes the bench of `*reoptimize-limit*`, the giant-form cells at
  REOPT = 1, the 2.5.2 cells, the rest of its part), **then s552d** (`aff875c580884d943`, when s552c has merged: it
  owes the #6485 task text, its bars leg, the exclusive leg, records, the full gate, MERGE-READY).  Then the queue
  of 13:05 (s552f, the runtime review, the follow-up).
* FOR THE DISCUSSION WITH THE OWNER (the code generator; nothing launched):
  - the giant form after a file-level `my` (#6760): no SBCL switch helps (constraint propagation off = an internal
    SBCL bug on PCL code; the iteration limits do nothing); LIFTED chunks of 25 (C') measured on a real emission:
    regex 300 3.3 s / 363 MB -> 1.0 s / 53 MB, a 2,000-statement sub 5.1 s -> 0.6 s; over the corpus all 2,007
    statements of the 25 affected scripts lift, none stays in the parent, no boxing; MODULES never build the form
    (0 of 2,845 files); a closed `{ my ...; }` block must be liftable whole (local.t, loopctl.t);
  - #6593: it IS SBCL's re-optimisation loop -- `sb-c::*reoptimize-limit*` 1: 200 literal statements 8.1 s -> 0.64
    s, the counting loop unchanged; `*max-optimize-iterations*` 1 is faster to compile but +35 % on a counting
    loop; undocumented internals (one SBCL test binds the second to 1); settable once when the runtime loads;
  - the user-visible face, measured by s552q on main: 600 x `$s += $_ for @a;` after two file-level `my`s = 316 s
    of silence, the right answer, EXIT STATUS 1, 1,064 MB, no cache written, every run;
  - s552p's map cells a - i (the emitter's quadratic text for anything that nests; the cliffs under the 20,000
    and 64,000 character caps; heap exhaustion at 200 labelled loops / 600 regex statements; nested `for` k = 4;
    the 64,000-character refusals; compile-file's memory per form).

## 15:20  s552p (the parser scaling review) MERGED: main code/tools = d08d53a5; s552q RESUMED in its place
* Rebased onto main and fast-forwarded: `docs/scaling-review-s552.md` (Part 1), `tools/scaling-probe.pl`,
  `tools/t/scaling-probe.t`.  NO code under Pl/ cl/ lib/ -> NO MAIN-READY number, no Rosetta / everyday row; the plain
  full gate on merged main is `~/pcl-agent-scratch/s552/review/gate-s552p.log`.  #6588 closed.  Index lines: CLAUDE.md
  Speed, REFERENCE, DECIDED "s552p".
* RUNNING (three): s552c (its whole CPAN-D run ENDED rc=0 15:10; its full gate runs), s552e (member 4), s552q
  (resumed 15:15, told to rebase onto main and write Part 2).  PARKED: s552d, until s552c has merged.
* Worktree of s552p: NOT archived yet -- s552q reads the map's files in `scratch/s552p/map1{,b}/`; archive it when
  s552q is MERGE-READY.

## 16:45  s552q (the code-generator scaling review) MERGED: main = fab2cc1f; s552d RESUMED in its place
* Fast-forwarded (docs Part 2 + the tool's `--split` / `--emit`; NO code -> no MAIN-READY number).  The full gate on
  merged main is queued behind s552e's exclusive bench (`~/pcl-agent-scratch/s552/review/gate-s552q.log`); PUSH after
  it.  #6589 closed.  REFERENCE + DECIDED "s552q" written.
* **THE CODE GENERATOR WAS PUT TO THE OWNER (16:30), awaiting their word** -- three questions: (1) lifted chunks C'
  (#6760; the rule is now MIXED: `keep` cured the corpus and not the accumulator script -- fm600 with a raw counter
  lifted nothing) as a design brief, or leave the giant form; (2) #6762's six lines over SBCL internals and the
  `*reoptimize-limit*` setf, version-guarded with canary rows; (3) the upstream SBCL report (outward-facing).  My own
  view given: C' as its own batch that ONLY adds chunking (retire the old triggers in follow-ups, each measured);
  the free `*reoptimize-limit*` 1 and stop there for #6593; #6762 first (it is the one that hits real CPAN modules);
  #213 and #6761 are ordinary byte-identical fixes with no design choice.
* RUNNING (three): s552c (final full gate waits behind the bench), s552e (the exclusive bench until about 18:05,
  then the full gate), s552d (resumed 16:45: records and bounded bars now; its exclusive leg and full gate only
  after "main is now <sha>" for s552c's merge).
* MY SLIP 16:33: a memory-index commit pushed 22 bytes over the size limit (`prove ... | tail` hid the guard's exit
  status); corrected and pushed a minute later; the CI run of the first of the two pushes may be red on that guard.
  RULE FOR ME: a guard's exit status is read from `$?` into a file, never through a pipe.
* Worktrees of s552p and s552q: archive both with `archive-wt.sh` once the gate above has passed.

## 17:25  s552c MERGED = MAIN-READY-152 (code 946f1179, v2-20700); s552f LAUNCHED; the gates passed
* s552c: rebased (one conflict: DECIDED's top sections, both kept), fast-forwarded; #6501 #6600 #6622 #6634 #6645
  #6680 #6695 closed.  MERGE GATE `merge-gate-152.log` END rc=0 17:18:12: **382 files / 13,078 rows PASS**, ROSETTA
  626 (row recorded), EVERYDAY 116 twice (row recorded) -- both history rows written this time (#6587's pre-run
  commit worked).  This gate also covers s552q's merge (documents and the tool).  CPAN-D 41 -> 49 of 94 (files 193 ->
  227 of 372).  Triage: 4 ordinary (#1718 #6485 #6592 #6708) + 131 rare.  Cost flags in REFERENCE (two lines).
  #6595 = a rare silent wrong the batch INTRODUCES (a computed-name glob install at run time + the same name as a
  bareword string; 0 of 14,435 files); one design with #6594 (a per-unit snapshot at the end of the compile phase).
* Worktrees of s552p and s552q archived and removed (264 MB + 116 MB in wt-archive).  s552c's: archive next.
* **s552f LAUNCHED 17:00** (agent `a1be901cba1d19248`; ids 6800-6819; no generation): #6741, #6740, the postderef_qq
  walk, #6742 step one.  **#6720 HELD** out of it (statement lowering = the code generator; the owner's word) -- it
  joins on the owner's word.
* s552d (resumed, rebased onto -152; three conflicts, unions kept): #6485's experiment moved nothing; its board run
  found A REGRESSION ON MAIN: IO-Compress 192 rows / 44 files abort on "Compress::Raw::Zlib version 2.214
  required--this is only version 2.212" (s550f's 6e23295a, merged after round s551r) -- a task is being filed in
  its range; FOR THE ROUND.  Ruling owed back from it: the stale-cache test decides its generation bump.
* s552e: bench done 17:04; feread3 +7.5..9.9 % and listcopy +5.6..8.3 % in all three rounds, five rows faster;
  its hypothesis is code placement; I asked for a THIRD core (the base + dead weight of the same size at the same
  places) to decide.  Then rebase onto -152 and the full gate.

## 20:20  s552f MERGED = MAIN-READY-153 (code 0a1a6973; emission identical, v2-20700 stays); s552s LAUNCHED
* s552f: #6741 (the capture walk: one index per segment), #6740 (a fact's shape key once), the postderef_qq reader
  (`_includes_before`), #6742 step one (`%opmemo`).  Identity over 789 files (every answer + emission md5), sweep
  18,842, its gate 382 / 13,086 on the second run.  #6741 #6740 closed; residuals #6800 (the use-facts chain is
  re-sorted at every registration: k still 2), #6801 (Perl::Tidy::Formatter completes in 448 s, not the 60 s the
  review predicted: the capture pass is still 85 %).  **#6720 HELD** (the owner's word is needed); its BEFORE cell:
  10,000 statements = the 3 GB cap.
* MERGE GATE `merge-gate-153.log` END rc=0 20:15:43: **382 files / 13,086 rows PASS**, ROSETTA 626, EVERYDAY 116
  twice; both history rows written.
* **A FLAKY GATE ROW, #6802**: `die-exit-status-01.t` row 34 (a control stack that runs out) printed SBCL's raw
  "Control stack exhausted while pseudo-atomic" once in s552c's gate and once in s552f's (8 of 15 fresh runs in
  s552f's worktree with its default cache; 0 of 49 elsewhere; emission identical).  Passed in merge gates -152 and
  -153.  s552e (which touches the exit path) is asked for 15 runs each side.
* **s552s LAUNCHED 19:15** (agent `a14550cbc06272b56`; the runtime scaling review #6590 = Part 3; ids 6780-6799;
  no fix; #6591 is its named first finding).
* RUNNING (three): s552d (exclusive leg: the whole CPAN-D run + soak; then rebase, full gate), s552e (three-core
  control for feread3 / listcopy; then one rebase over -152 and -153, full gate), s552s.
* NEXT BRIEF TO WRITE (when s552d has merged): the Mojolicious follow-up -- #6706 (a value-position `local`), #6485
  (18 CPAN-D files), #334 (4 files); with no stand-in 5 of 11 Mojolicious programs = perl.

## 20:45  s552d MERGED = MAIN-READY-154 (code 250e4569; v2-20700 stays); s552h LAUNCHED
* s552d: Socket names + ONE runtime table for the constants (#6701 stays open: macOS unproven), dup2,
  Unicode::Normalize, IO::Handle::blocking (#2011), IO::Poll.  NO generation bump -- SETTLED BY TEST: a module
  fasl's name carries `*pcl-runtime-identity*` (a content hash of the runtime source), so a changed `defun` needs no
  bump (DECIDED "s552d").  #6635 #6646 #6647 #6700 #6702 #6703 #2011 closed.
* MERGE GATE `merge-gate-154.log` END rc=0 20:36:07: **382 files / 13,167 rows PASS**, **ROSETTA 627** (was 626),
  EVERYDAY 116 twice; both rows recorded.  CPAN-D 49 of 94, files 227 -> 230 of 372 (its whole run had no
  `--record`: no history row; Mooish-Base base.t fails on a FIRST run only, #6710 -- warm it is 50 / 232).
  `tools/t/rosetta-corpus.t`'s count moves 522 / 523 between runs on one tree (main's code, s545d's loop at 904).
* **s552h LAUNCHED 20:30** (agent `a8c0568345e51bdf7`; brief `s552/s552h-prompt.md`; v2-21100 reserved; ids
  6840-6859): #6485 (the WIDE measurement first), #334, #6709, #6708.  **NEXT BRIEF: s552i, the parser half**
  (#6706 a value-position `local`, #6707 a class name whose last part is a constant of its module, #6592
  `qw(no_plan)` as an import list, #1718 `/p`); v2-21200, ids 6860-6879.  h + i hold ALL FOUR ordinary silent wrongs.
* THE OWNER ASKED about a shell "hanging" for 7 h under s552c: an orphaned polling loop of the agent (`until grep
  'leg END'` on a BENCH leg's log, whose END line says `bench END`; then the worktree was removed).  Killed.  RULE
  FOR ME: before `archive-wt.sh`, list the harness's child shells whose cwd is in the worktree (`readlink
  /proc/PID/cwd`), not only a grep of command lines.  RULE FOR BRIEFS: wait for a leg with heavy.sh's own exit,
  never by grepping its log for a line.
* s552e (paused by the account limit 17:25 - 20:23): bench done; member 4's cost = +38 MB peak on a 400-sub first
  run, +39 MB on a cold Moo (the worker's dirty pages), wall unchanged; rebased onto -152 clean; its four CPAN-D rows
  TIMEOUT at 60 s (hypothesis: a cold cache under v2-20900; a 600 s re-run decides; a HANG would be the fork's).

## 22:30  THE OWNER ORDERED THE HIGH-LEVEL REVIEW: #6880 (the meta review due s553, widened)
* Five questions, paraphrased: can this be made to work; will CPAN compatibility reach "expect it to work"; will it
  ever be faster than perl; is another target (JavaScript) the better road; can we at least have a working Perl ->
  intermediate-code compiler.  The task holds what to bring per question (the history series, the bug flow from the
  task store, #5740's ratio taken again, the CPAN-D cause tail, the ceilings, the speed docs, the closed tasks by
  layer, the IR's host-shape counts), the output (ONE doc, `docs/where-we-are-s553.md`) and how it runs (one
  read-only Opus agent collects, the reviewing session judges).  It takes one of the three places.
* TRIAGE IS NOW 5 ORDINARY: #6842 (`no MODULE` compiles to a comment; s552h's census) joined; it is member 5 of
  the s552i brief, with the instrument gap (a statement emitted as nothing is invisible to the drop census).
* s552h: all four members coded and accepted with owed items (member 3: the die names the caller's line, the C3
  linearization cache, the spellings `%FRAME_METHOD` cannot see; member 4: the Lisp-defined verdict proved by
  population, the bench A/B).  s552e: ruling (a) on the control -- accept and flag; the fix shape is #6725 (6,055
  arm-carrying sites, 182 bytes at an array assignment), a generated-code-shape question for the owner.
* s552s interim: #6780 - #6788 filed (the `\G` lexer #6787, partial string writes #6780, `keys` in scalar position
  #6785 first); #6782 is the code generator's.  The map's I/O, retention and require legs are still to come.

## 22:45  CORRECTION (the owner): #6880 is NOT the meta review
* The periodic meta review asks whether we WORK the right way; it stays due in s553, its own piece.  #6880 asks
  whether the PROJECT is reachable (the five questions).  I had filed it as the meta review "widened": wrong.  The
  task, the memory line and this note are corrected; two reviews, neither replaces the other.

## 23:15  THE SESSION ENDS on the owner's word; next time THE SOAK FIRST
* All three agents were told to stop at a clean point, to leave no background shell, and to write `STOP.md` for a
  NEW agent.  s552e: stopped, HEAD ad54ba7c, everything but its soak.  s552s: stopped, HEAD c2ad6f22, THE MAP IS
  WHOLE (legs A, A2, B, C, D, D2, E2), section 6 committed; a rebase and the gate are owed.  s552h: see
  `resume-after-stop.md`.
* THE HAND-OVER IS `s552/resume-after-stop.md`.  The session's entry is in `docs/session-log.md` (`## Session s552
  (the reviewing session`), its rulings in `docs/DECIDED.md` `## s552 (2026-12-19, the reviewing session)`.
