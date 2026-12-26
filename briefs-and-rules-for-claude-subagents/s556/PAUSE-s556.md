# s556 -- running notes (newest section last)

Started 2026-12-26 20:37 (the box freshly rebooted: up 0 min) from `session-start.md` and
`s555/resume-after-stop.md`.  Main at the start: records tip `dbca48cd9`, code MAIN-READY-190 `64eee2dd3`, generation
v2-24600.

## START (2026-12-26 evening)

- **The owner at the start:** continue.  Read with the standing word of 2026-12-25 (no new batches; ask before
  launching anything that is not a resume): the six stopped batches are resumed, two at a time (the default); the
  round, the instruments batch and the method review are ASKED, not launched.
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 24 due, 1 soon of 37 -- session s556,
  MAIN-READY-190` at the first run.  DUE: round-board, round-companion-quick, round-companion-full, sample-cpand,
  closed-sets-whole (17 of 4 merges), mechanism-cluster (4 flagged clusters without a design task:
  location-caller-warnings, referent-kind, size-limits, phase-model), round-bench (14 of 4), soak (12,127 of 4,000
  lines), sample-pwc / -pwcin / -pwcfed / -cpanr / -cpanrb / -cpanrc / -cpandb / -cpanx / -cpanxb (11 of 4),
  method-review (3 of 3 sessions), scaling-map (2 of 2), closed-sets-quick, mechanism-read, ppi-upstream, ci-read,
  worktree-cleanup.  SOON: speed-real-programs (33,601 of 35,000 lines).  No BROKEN row.
- **`Pl/t/review-calendar-01.t` was RED the moment this file existed** (sixteen rows at twice their threshold: the
  graces of s555 ended with s555).  Decided: the fourteen rows of the round (three `round-`, ten `sample-`,
  `closed-sets-whole`) get a grace for s556 -- five stopped batches wait to be merged first thing, so a round on -190
  would be past its threshold again the same evening; the round of s556 runs ONCE on the tip those merges leave.
  `round-bench` and `soak` get a grace for s556 as the debt of the quiet window: s553q's resume, after the merges.
  The guard is green.  No threshold was raised.
- **CI:** green on the tip `dbca48cd9` (run 51868053352, 26 min) and on the five pushes before it; the install
  matrix green on its last schedule run (2026-12-21).  `--done ci-read --session s556` run.
- **PPI pull request #459:** OPEN, no new comment since 2026-12-12.  Upstream: #489 #491 merged 2026-12-24 (known);
  #480 and #483 still OPEN; a new pull request #496 of the maintainer's own (normalizer state after a callback
  exception: not one of our ports).  My reading is unchanged: no rebase batch until his ports are in.
  `--done ppi-upstream --session s556` run.
- **Worktree cleanup of s555:** `agent-a453e18ac7d67a0e3` (s555v, merged as -190) was already gone (its archive
  exists); `agent-a59ad444447b91394` (s555j, merged as -186) unlocked, archived, removed, branch deleted.  KEPT WITH
  A REASON: the six stopped batches' worktrees, s555ab and s555y (each owes one timing run on a quiet box), the
  three under `~/pcl-agent-scratch/s555ad/` (until member 3 is merged), s553q's `base` / `tip`.
- **Generations reserved** (main is v2-24600): s555ac member 4 = v2-24650; s555ae = v2-24700; s555aa = v2-24800;
  s555af none (no emission change); s555ad member 3 = v2-24900 if it changes emission.
- **LAUNCHED 20:39, two resumes** (`resume-launches.md`, the frame + a section each; committed as `a50c1538d`):
  s555ac member 4 (v2-24650, merges first) and s555ae (v2-24700; its final rebase waits for -191).  NEXT in the
  order of the generations: s555aa (v2-24800), s555af (none), s555ad member 3 (v2-24900), then s553q on an empty box.
- **Rulings written for the resumes** (in the sections): s555af A = the sample legs and the merge gate export
  `PCL_DYNAMIC_SPACE_MB=3072`, never the driver; s555af B = a runaway compile is LISTED, no second heap (the compile
  is in the program's process; #6372 is the bug); s555ad member 3 = a generation bump for the changed
  `p-raw-params` expansion (v2-24900), its cost table from an exclusive leg with main against main as the noise
  control, usable under 5 ns of noise.

## 20:42 .. 20:46 -- the owner gives the whole machine; nine agents

- **The owner (about 20:42): the machine is ours alone; start as many tasks as fill its memory and processors.**
  Read as: the two-at-a-time default does not hold this session, and the no-new-batches word of 2026-12-25 is lifted
  for s556.  The three questions that are the owner's own (#233's frame for every anonymous sub, the heap cap, the
  older list) stay open; #7402 was held only by that word and is now a member of s556a.
- **LAUNCHED, all three remaining resumes that need no empty box** (each on main as it is; each says the base its
  sweep stood on): s555aa (v2-24800), s555af (no generation; rulings A and B in its section), s555ad member 3
  (v2-24900; its cost leg is the evening's one exclusive leg, queued before its other bars).
- **LAUNCHED s556i, the instruments batch** (`s556i-prompt.md`; ids 8370-8389; sample field `none`: the round is a
  batch of this session).  One addition: for each of the four flagged clusters without a design task
  (location-caller-warnings, referent-kind, size-limits, phase-model) the counts, the three newest tasks and the ONE
  piece of PCL they go through -- the design tasks are mine to file from that.
- **LAUNCHED s556w, the collecting half of the fourth method review** (`s556w-prompt.md`; ids 8390-8399; records
  only, no slot): eleven tables continuing `docs/method-review-s553.md`; the answer and "what changes" are mine.
- **LAUNCHED two fix batches from the held list**, briefs made from s555ac's frame: **s556a** (#7402 ordinary +
  #8331, the interpolation scanner; v2-25000; ids 8400-8419) and **s556b** (#7742 the loud regression of -178 +
  #8143 map / grep over a parenthesised list + #8209 the `places` table; v2-25100; ids 8420-8449).
- NOT launched, with the reason: **the round** (after the five resumed merges, on that tip; graced), **s553q** (the
  soak and the bench need the box EMPTY: last), #7743 (`use DateTime` 14 s warm: the cure is the string-eval cost
  question #2191, the owner's), #8330 (one flaky CI row, rare).
- Task ID ranges given out: s555ac 8242-8259, s555aa 8173-8189, s555ae 8300-8329, s555af 8341-8359, s555ad
  8360-8369, s556i 8370-8389, s556w 8390-8399, s556a 8400-8419, s556b 8420-8449.  NEXT FREE: 8450.

## 20:55 .. 21:10 -- the fourth method review

- **s556w reported at 20:55** (`MERGE-READY 00ecd72ee`, twelve minutes, 222,906 tokens, 67 tool calls): sections 2-12
  of `docs/method-review-s556.md` and five tables in `baselines/method-review-s556/`.  Cherry-picked onto main as
  `55dd0aeea` + `62d8bb0d1`.  Spot checks: the found / fixed counts re-made from its TSV (201 / 165 + 142 + 17 + 5),
  the triage line.  ONE CORRECTION OF MINE before the text went in: I had written "84 of 201 fixed tasks are rare"
  from a subtraction; counted from the tasks it is 64 rare (40 silent), 117 ordinary, 20 without a frequency.
- **The answer and "What changes" are written** (mine): the work is right and cheaper; no number says when to stop
  (no CPAN fresh draw came back clean; EVERYDAY and Rosetta unmoved for 88 and 35 merges); the round is the only net
  under CPAN code and reports fifteen merges late; five promises without a task were lost; slips follow the number of
  agents; a third of the fixed tasks were rare.
- **Done today from its table:** tasks #8450 .. #8459 filed; `baselines/batch-cost.tsv` started (s556w's row); THE
  ONE LIST rebuilt in `docs/plan-post-s433.md` section 4 (lines 16-23 new, line 2 out, numbers stable); DECIDED
  `## s556`; the session log's head; CLAUDE.md's index line (the file is 16 characters under its limit)
  and the REFERENCE entry.  `--done method-review --session s556 --commit cf1112a50` run.
- **A slip of mine, 20:50:** a command began with `cd` into s556w's worktree and the shell stayed there; seen from
  the harness's note at the next command, no harm (nothing was written).  It is change 5 of the review (#8453) and
  line 22 of the list.
- NEXT FREE task id: 8460.

## 21:03 -- an exclusive ticket withdrawn; the exclusive work of the session goes into ONE window

- **A slip of mine, 20:43 .. 21:03 (twenty minutes of a nearly idle box):** I had told s555ad member 3 to queue its
  exclusive cost leg FIRST.  It waited behind two long legs; from 20:58 only s555aa-fin1 ran (load 2.3, 11 GB free)
  and SIX bounded legs of five agents stood behind the waiter.  Withdrawn at 21:03 (a message to the agent, then TERM
  to the waiting `heavy.sh`: its trap removes the marker); the six legs started within five seconds.
- **RULED for s556: no exclusive leg is queued beside the train.**  The exclusive work -- s555ad's cost table (7
  min), s553q's soak (70) and bench (30), s555ab's and s555y's timing runs -- is taken in ONE quiet window, when
  the fix batches have reported.  s555ad member 3 reports `BARS-READY` with everything but the table.  This is the
  live case for #8454 (measure the queue, then decide a window) and it is in that task.

## 21:33 -- s555ad member 3: BARS-READY

- `c29b1cfad` (three commits: member 3, v2-24900 + the artifacts, records) on `44a04c0f0`: prove 112 files / 5,147
  rows PASS; ir-conform 337 / 0 / 0; ir-host-leak 31; everyday 116 twice; sweep TOTAL passing 18,851, 0 new, GATE
  clean (magic.t and method.t unstable, the same two as in every sweep of the train).  Guard row 31 of
  `raw-slot-arg-01.t` fails on the base.  OWED: the cost table (`leg-cost4.sh`, about 7 minutes exclusive) in the
  quiet window; the merge is on that table.  Agent so far: 145,970 tokens, 33 tool calls, 3,015 s (the cost row is
  written at its final report).

## 21:42 .. 21:55 -- s555ac member 4 TRAIN-READY; gate 191 running; s555aa TRAIN-READY

- **s555ac member 4** `7e3118204` on `a50c1538d` (v2-24650; 133,108 tokens, 25 tool calls, 3,683 s): targeted gate
  298 files / 11,895 rows PASS, ir-conform 337 / 0 / 0, ir-host-leak 31, everyday 116 -> 116, sweep 18,851 0 new
  GATE clean; corpus-diff 30 of 111 files (the `p-local-aliases` wrapper round a `local` of a punctuation scalar,
  nothing else), emission-ab 4 of 64 (three gain the `:needs` line `dynamic_scope.local`).  Five guard rows fail
  on the base (`english-01.t` 13-15, `local-glob-slot-01.t` 11-12).
- MY PROBE `scratchpad/p191/a.pl` (21 lines: `use English` aliases under `local`, both directions, a hand-made
  alias, a die through two scopes): the tree equals perl on all 21; the base is wrong on four groups (the outer
  `$@` overwritten, the error under a caller's `local $@`, the hand-made alias both ways, the loop).
- COST NOT SETTLED: `p191/t.pl` (2,000,000 x `local $@`, `local $/`, `local $_` as the control, `local $@` +
  `eval {}`), three alternating rounds at load 10: the CONTROL row moved between 93 and 152 ns, so nothing is
  readable.  OWED in the quiet window: the same file, base against tree, before the words "no cost" are written.
- Rebased onto main (records only) as `dfb63fda3`, fast-forwarded; gate `fable-gate191` at the queue's front.
- **s555aa** `47c518a2a` (v2-24800; 175,456 tokens, 45 tool calls, 3,927 s), bars on `44a04c0f0`: 14 of 14 UTF2
  files equal perl, prove 136 files / 6,196 rows PASS, corpus-diff 104 of 111 = location forms only, ir-conform
  337 / 0 / 0, everyday 116 twice, SWEEP 18,856 (+5: caller.t 1 62 63 64, eval.t 133), 0 new, 0 LOST.  It merges
  NEXT (-192), before s555ae, which then renumbers above v2-24800.  Told at 21:55 to rebase over -191 (six
  conflicting files: the artifacts, the inventory, the generation line) and run one bounded leg; no second sweep.
- AT THE -192 BUMP: the CLAUDE.md known-limit sentence on `caller` changes (its text is in s555aa's report);
  close #5101 #1360 #7700 #4942 with their rows; #2109 and #5102 stay open; 12 Moo rows are keyed #233 now.

## 21:55 -- s555af TRAIN-READY (`857a16ab6`, 8 commits on `44a04c0f0`, no generation; 197,989 tokens, 56 calls, 4,376 s)

- Ruling A done in `tools/rosetta-corpus` (the one place every sample step passes: `PCL_DYNAMIC_SPACE_MB=3072`
  unless the caller names a heap; 2 guard rows fail on the base); ruling B listed (caching.md 1c, not-supported,
  a note in #6372; Template-Alloy `01_coverage` is DIFF line 8 EXHAUSTED at 3,072 MB in 42-53 s, and read TIMEOUT
  at the sample's 60 s on a loaded box: the row says so).
- Bars: prove 56 files / 2,967 PASS; ir-conform 337 / 0 / 0; ir-host-leak 31; sweep 18,851, 0 new, GATE clean.
  Everyday at load 15-18: base 115, tree 115 (one time-limit NEW each; Math-BigInt-BigFloat on the tree passes
  alone on the second run on both sides): the merge gate's run decides.
- No conflict with -191 (`git merge-tree`).  MERGES AS -193, after s555aa.  At its merge: `install-container.t`
  (bounded), both CI workflows read, the merge gate exports `PCL_DYNAMIC_SPACE_MB=3072` (mine), #5518 closes (no
  row keyed on it), the cost-flag line and the REFERENCE / CLAUDE.md / STATUS lines from its report.
- FOR THE ROUND'S BRIEF: `tools/rosetta-corpus` legs need no export; `everyday-smoke.pl` and `soak.pl` run
  directly use the machine's size.

## 22:14 -- MAIN-READY-191 = s555ac member 4, `dfb63fda3` (v2-24650): gate 385 / 13,651 PASS, Rosetta 627 NEW 0, everyday 116 twice

- The merge gate (`s556/review/merge-gate-191.log`, 21:46 .. 22:13 at load 13-17, END rc=0): GATE rc=0, 385 files /
  13,651 rows; Rosetta 627 of 650, all buckets 0; everyday 116 of 122 on both runs, all buckets 0.
- Closed #8230 (no baseline row keyed on it).  **ORDINARY SILENT WRONGS: 3** (#7402 = s556a; #7562 #7563 = s555ae)
  + 215 rare (`tools/task-triage.pl`).
- CLAUDE.md "Test Status" bumped (the in-flight text shortened: the first wording put the file 57 characters over
  its limit; the helper's guard run caught it before the commit).  Helpers of this session: `~/pcl-agent-scratch/
  s556/review/{merge-gate.sh,status-bump.pl,archive-wt.sh,close-task.pl}` (the last is new: it refuses a task that
  a baseline row is still keyed on).
- OWED for -191: the quiet-window timing of `p191/t.pl` (a `local` of a punctuation scalar, base against tree).

## 22:20 -- pushed -191; s555ac's worktrees removed; s555af: the machine policy ships for LINUX ONLY

- Pushed `9b29e2668`; its CI run is read before -192.  `agent-ae3a94013d4527551` and its inner `m4` archived and
  removed, both branches deleted.
- **RULED, s555af:** its diff read (`tools/lib/PCLSbcl.pm`: one resolver `resolve_heap`, the policy `machine_heap`
  a pure function with a row per arm, `nursery_form`, two cores per runtime at most).  The macOS / BSD arm reads
  `sysctl` and was run on no such machine; CI has no leg there (#2196, line 8 of the list).  By the portability
  rule the policy ships for Linux only: `machine_facts` does not spawn `sysctl` yet, so elsewhere the answer is "no
  flag", as before; the arm is switched on by #2196's macOS leg.  And the floor: `nursery_form` names three SBCL
  symbols never run on 2.5.2 -- the agent runs `install-container.t` plain and with `SBCL_VERSION=2.5.2` as
  bounded legs (my earlier word that the container test is mine is withdrawn: it knows what the test starts).
  I rebased its branch onto -191 (`685795ab6`, no conflict) before the message.

## 22:23 .. 22:30 -- CI RED once on a records-only push (#8460, s556c launched); s555aa ready and probed; -192 waits for -191's CI

- **CI run 51993993233 (the push of the method review, `e587208dc`, records only) FAILED one row**:
  `Pl/t/local-glob-slot-01.t` row 13, "#7993 timed: loops of aliased scopes within 8x perl + 0.5 s = 0.57 s (took
  0.605 s, perl 0.009 s)".  The row came with -189.  Its bound is an absolute half second in disguise (perl takes
  9 ms), on a runner three times slower.  FILED #8460 with the fix designed (the row guards "a body does not grow
  with the rounds": N and 4N in one program, t(4N) <= 6 x t(N)); **s556c launched** (a test-file batch, ids
  8461-8464): the new row must FAIL on `d342162df^`.  The slow operation itself (60 microseconds a round of
  `local *S = *glob; *S = REF` on CI) gets a speed task from that batch.
- **s555aa TRAIN-READY again at 22:23, `aeeaf20bf` on `dfb63fda3`** (181,899 tokens, 51 calls, 6,033 s): prove 138
  files / 6,239 rows PASS; the classifier 7 identical / 104 location forms only / 0 other; ir-conform 337 / 0 / 0.
- MY PROBE `scratchpad/p192/a.pl` + `lib/P192.pm` (11 groups: `caller` in an `import` called by `use`, in BEGIN
  and END, a sub called from BEGIN, `croak` at file level and in BEGIN, a string eval's file name, the run-time
  control): the base is wrong on six groups (`- line 0`, no frames, `at - line 1` for the eval); the tree equals
  perl on all but the text of `croak`'s long trace (no `()` after a sub's name, no `eval {...}` frames: listed
  under ns-caller-fidelity, and exact text is not a goal).
- **-192 is NOT started: the CI run of -191's push is still going (the rule; a watcher is on it).**

## 22:35 -- s556c merged (no number): #8460 closed, the timed row is a scaling row

- `5eb5482b3` cherry-picked onto main (105,055 tokens, 21 calls, 338 s).  The row: five loops at N = 500 and 4N in
  one program, the best of five runs each, `t(4N) <= 6 x t(N) + 0.02 s`.  Tree ratios 3.6 - 4.9; the tree before
  #7993's second part (`d342162df^`, an archive extraction: the harness refused the agent `git -C` on main) gives
  17.9 and 25.0 and the row is `not ok` there.  The file ran PASS twice on main for me, three times for the agent;
  its run time 4.2 - 4.7 s -> 5.0 - 5.4 s.  NOT verified: the row on CI's slower runner (the next pushes show it).
- Filed by the batch: **#8461, ORDINARY (speed)**: one round of `local *S = *glob; *S = REF` costs PCL 4 to 15
  microseconds, perl 0.15 to 0.4 (about 30x; Text::Template does it per variable per `fill_in`); a loaded box, not
  profiled.  A candidate for the next fix batch after s556a lands (#7402 is the same module's other face).

## 22:32 .. 22:36 -- CI of -191 GREEN; s556b TRAIN-READY; gate 192 running = s555aa (`e1a8b7c6e`, v2-24800)

- CI run 52002633714 (the push of -191): success.  The records and s556c's row pushed (`6f6a724a8`); then main
  fast-forwarded to s555aa's tip rebased by me (`e1a8b7c6e`, 15 commits) and the gate `fable-gate192` queued at
  the front.
- **s556b TRAIN-READY `60ee98fa8`** (v2-25100; 165,667 tokens, 179 calls, 6,372 s), bars on -191: sweep 18,851,
  0 new, GATE clean; prove 132 files / 6,809 rows; ir-conform 337 / 0 / 0; everyday 116 -> 116 (warm); `Pl/`
  unchanged (the fix is one runtime rewrite over `%p-elem-place-form`).
  - #7742 fixed (+ #8234): the regression came with `1b723595b` (-178); before it the second store was lost
    silently.  73 probe forms, 36 differed on the base, 3 still do (#3370; `${\ 1}` not read-only, UNFILED: mine to
    file; #8421).  Guard `elem-assign-lvalue-01.t` row 9.
  - #8143 fixed (+ the ternary half of #8141); `foreach` had the same hole.  74 forms, 51 differed, 7 still do,
    all keyed (#8422 #8423 #8141 #7873).  Guards `foreach-aliasing-01.t` rows 37 38.  `ns-ternary-elem-alias`
    retired.  A behaviour change: `map` over a string-valued `$str->{k}` dies under strict refs, as perl.
  - #8209 done: `places` 1,299 of 1,405 cells, NEW 0; 12 cells of one cause keyed on #8204 (`${ f() }` answers the
    value, not the box; rare).  `CLOSED-SETS: 9750 of 10973` is a SUM of last runs, not one run: the status line
    keeps 10,796 until the round measures.
  - CLOSE at its merge: #7742 (its IIIF row left: the file equals perl) #8143 #8234 #8209, and #8201 after MY
    probe (the agent says s555ac fixed it by reading).  Filed: #8420 .. #8423, all rare.
  - Told at 22:34 to rebase onto `e1a8b7c6e` (the artifacts, the generation line, the records' tops) and run one
    bounded leg; no second sweep.
- THE MERGE ORDER NOW: -192 s555aa (gate running), then s555af (container legs), s556b (v2-25100), then whoever
  comes -- s556a (v2-25000) and s555ad member 3 (v2-24900) renumber above main's at their merge, as s555ae
  (v2-24700) does.

## 22:36 -- s555af TRAIN-READY again, `4be894bb5` (two commits on my rebase `685795ab6`; 231,038 tokens, 19 + 56 calls)

- Linux only (`5c4426bb0`): `machine_facts` spawns no `sysctl`; two rows in `tools/t/sbcl-prefix.t` (darwin,
  freebsd) with a fake `sysctl` first in PATH, so a call would fail the row; the docs, the help text and DECIDED
  say Linux; #2196 has the note.
- The nursery form on the floor: three new rows in `tools/t/install-container.t` (the installed `pcl` starts with
  the machine's heap and the form; the form gives the collector the 1,024 MB settings; without it they differ).
  SBCL 2.5.2 and 2.6.0 alike at 13,224 MB: nursery 53,687,091 bytes with the form, 693,318,451 without.
- Legs: container ubuntu:24.04 / SBCL 2.6.0 20 of 20 (END rc=0 22:21:34); ubuntu:22.04 / SBCL 2.5.2 20 of 20
  (22:25:30); prove 56 files / 2,970 tests PASS (22:35:03).
- MERGES AS -193 when gate 192 is green: its gate runs while the CI of -192's push runs; -193 is pushed only after
  that CI run is read.  The merge gate exports `PCL_DYNAMIC_SPACE_MB=3072` from -193 on (ruling A, my part).
  The REFERENCE and STATUS lines say "on Linux".

## 22:46 .. 22:52 -- s556b probed by me and TRAIN-READY on s555aa's tip (`ee7c02cc7`, v2-25100)

- MY PROBES (scratchpad `p194/a.pl`, `b.pl`; perl -> main at s555aa's tip -> the tree): `b.pl` (the two tasks' own
  shapes: `$k ? $h{a} = 1 : $h{b} = 2` both ways and on an array, map / grep over parenthesised lists of
  elements, a slice, foreach) -- main DIES at line 2 ("Modification of a read-only value"), the tree equals perl
  on 9 of 10 lines; `a.pl` (13 lines: #8201's shapes, `($h{a} = V) =~ s///`, `($l[1] = 9)++`, a ternary inside a
  map / for list, an index evaluated once) -- main wrong on one (`map { $_ = "m" } (0 ? $h{a} : $h{b})` does not
  create b), the tree equals perl on all 13.  #8201 prints perl's answers on main: CLOSE with s556b's merge.
- The tenth line of `b.pl` is NOT the batch's: a CHAINED element read through a string (`$o->{s}->{k}` with
  `$o->{s}` a string) lives under `use strict` where perl dies, on main and on an s555 base alike, as a plain
  `my $v = ...` too.  ns-strict-refs says every element read dies: true only for a variable base.  Noted in #2403
  (the vivifying-chain family; lives where perl dies).
- s556b after its rebase onto `e1a8b7c6e`: prove 134 files / 6,851 rows PASS; ir-conform 337 / 0 / 0; its probe
  tables unmoved (3 of 73, 7 of 74).  Its leg's rc=1 is its own byte compare tripping on a path in a notice.
  (175,811 tokens, 190 calls, 7,213 s.)

## 22:46 -- GATE 192 rc=1: ONE row, `Pl/t/parser-leak-01.t` row 1 (a self-referential closure in the compiler)

- 385 files / 13,658 rows, one failure: s555aa's `_use_import_line` (`Pl/Parser.pm` 9338) recurses through
  `my $walk; $walk = sub { ... $walk->(...) }` -- a reference cycle, the closure and its pad leak per call (the
  s406c guard).  The batch's targeted list did not hold `parser-leak-01.t`.  THE FIX (mine, two lines, no emission
  change: `use v5.20` has `current_sub`): `my $walk = sub { ... __SUB__->(...) }`, as `Pl/Parser2.pm` 15941 does.
  Applied AFTER the gate script ends (its Rosetta and everyday runs read main's tree; they stand: the emission is
  the same), then the full gate once more on the fixed tree.  Nothing is pushed in between.
- LESSON for the frame of a brief: a batch that touches `Pl/*.pm` runs `Pl/t/parser-leak-01.t` (13 s) in its
  targeted list.

## 22:48 .. 22:50 -- two more batches launched while the gate runs: s556d (the fresh draw PWC-A2) and s556t (tooling)

- **s556d** (`s556/s556d-prompt.md`, ids 8465-8484; agent `a8c971dc4dd54a8f4`): #8458 part a.  Plain scripts of
  half A behind the author cap: `seen` refused first, a FRESH cap of two per author, the first 300 admitted;
  descriptor `pwcb`, label `PWC-A2`; ONE run as a BOUNDED leg (no exclusive leg beside the train), time-outs under
  load re-run alone, both numbers reported.  THRESHOLDS WRITTEN BEFORE THE RUN: 93 % or more = the fixes carry;
  86 % or less = each draw pays again; between = by the census' origins.  Written before it too: its programs are
  unread, its AUTHORS are not -- an unread-author draw of this kind exists only in the reserved half B.
- **s556t** (`s556/s556t-prompt.md`, ids 8485-8499; agent `a5097330d4d1865bc`): #8454 (the queue's waiting,
  measured from HEAVY.queue and the legs' logs; one recommendation on exclusive legs) and #8450 (the sample
  canary: the rule written first, the check from history against #7742 #7740 #7741, and only then the tool).
  It edits nothing outside its worktree: the gate's leg comes as a snippet file for me to paste.
- NOT launched, with the reason: #8456 (the address mask) and #8457 (the scaling map) touch `tools/rosetta-corpus`
  / `PCLRosetta.pm` and `tools/scaling-probe.pl`, which s556d, s555af and s556i hold tonight.

## 22:54 .. 22:56 -- gate 192's other halves clean; the closure fix committed (`Pl/Parser.pm`, emission unchanged); gate 192b running

- Gate 192 END rc=1 22:54:01 (the one gate row).  Its Rosetta run: 627 of 650, all buckets 0; everyday 116 of 122
  on both runs, all buckets 0 (both on v2-24800; the history rows are committed).
- THE FIX, mine: `_use_import_line`'s walker is `my $walk = sub { ... __SUB__->(...) }`.  `./pl2cl` of a nested
  multi-line `use` list is byte-identical before and after; `prove Pl/t/parser-leak-01.t Pl/t/die-location-01.t`
  PASS (19 tests).  The full gate again as `fable-gate192b` (`review/gate-only.sh`: the gate alone -- the Rosetta
  and everyday runs stand, the emission is the same).
- FILED #8500 (rare, mine): `caller` in an `import` names the map block's line, not the last term's, when a
  multi-line `use` list holds `map({ ... } ...)` followed by an element with an anonymous sub (perl 6, PCL 3;
  each half alone is right).  A residue of s555aa, not a regression (the base said `- line 0`).  NEXT FREE id: 8501.

## 23:08 .. 23:14 -- MAIN-READY-192 = s555aa + my closure fix, `2b22ce4a6` (v2-24800): gate 385 / 13,658 PASS, Rosetta 627, everyday 116 twice

- Gate 192b END rc=0 23:08:02 (`review/merge-gate-192b.log`): 385 files / 13,658 rows, `Result: PASS`.  Rosetta
  and everyday from gate 192 (same emission): 627 of 650 and 116 of 122 twice, every bucket 0.
- CLOSED #5101 #1360 #7700 #4942 (`close-task.pl` got its `--rows-ok ID`: what still names #5101 / #1360 in the
  baselines is comment lines and two rows keyed on OTHER tasks that say "was #5101" / "NOT #1360" -- read row by
  row).  #2109 and #5102 stay open.  Triage: 3 ordinary + 214 rare.
- Records: the status paragraph (the known limit of `caller` now reads "except a die in an `elsif` condition
  (#5102)"; CLAUDE.md 39,9xx characters, guards PASS), STATUS's sweep number 18,856, the cost-flag line in
  REFERENCE (0.42 % emitted bytes; run time not separated from the noise: a quiet-box figure owed), the cost row.
- OWED in the quiet window now: `p191/t.pl` (local of punctuation), s555aa's cost, s556b's `map` over a list,
  s555ad's cost table, s553q, s555ab's and s555y's timings.

## 23:10 .. 23:25 -- gate 193 running (s555af, `db67dcb9f`); s556b rebased by me and pre-checked; s556d MERGE-READY: PWC-A2 = 120 of 124 (96.8 %)

- -192 pushed 23:09 (`aaa3ecd37`); the CI of the push before it (s556c's scaling row) is GREEN: the row holds on
  the slow runner.  s555af rebased by me over -192 (10 commits, `db67dcb9f`), my probe of that tree:
  `pcl --cache-info` says "Heap for this run: 13224 MB (from the machine: the machine's memory)"; a program runs;
  `PCL_DYNAMIC_SPACE_MB=abc` dies in one line.  Fast-forwarded; `fable-gate193` since 23:10:24 (the helper now
  exports `PCL_DYNAMIC_SPACE_MB=3072` before the everyday runs).
- s556b rebased by me over main at that point (`ce6d94e33`, no conflict); `review/pre194.sh` on it END rc=0
  23:12:18: 10 files / 228 tests PASS (the artifacts, the inventory test, defun-unique, parser-leak, its guards),
  `tools/ir-inventory.pl` leaves the tree clean.
- **s556d MERGE-READY `cdad9b2bb`** (4 commits on `5932559d4`; 252,992 tokens, 48 calls, 2,144 s; no task filed).
  **`PWC-A2: 120 of 124 identical to perl (96.8 %) -- 31da9df24 gen v2-24800`** (the code of -192; one bounded
  leg at load 15; the one TIMEOUT, 00942, times out alone too).  BY THE THRESHOLDS WRITTEN BEFORE THE RUN: 93 % or
  more = THE FIXES CARRY to unread scripts of these authors.  N is 124 and not 300: half A RAN OUT (71 authors
  stand behind the cap; one standard deviation is 2.0 points) -- half A has no further kind-1 draw by this rule.
  - The four: listed 3 (ns-integers-unbounded 2: 06682 silent, 00942 the time-out, an exact product of
    1 .. 999999; ns-use-english 1: 00443), open-key 1 (#1685, the old package separator `$main'x`, rare).
    New 0, fixed-key 0.  Beside PWC-FED's census: open 5, listed 7, new 1.
  - Build: walked 9,668; seen 840; author cap 5,719; static filter 2,609; refused at admission 376 (perl fails
    320); admitted 124 of 67 authors.  Drift 0.  A recipe key `seen_first` (refuses `seen` before the cap).
  - ITS SLIP, reported by itself: an edited copy of 00942 run once under real perl memory-fenced but outside
    bubblewrap; deleted.  The three admission time-outs are of the 8 s limit on a loaded box, not retried.
  - MINE at its merge: the Test Status phrase `**PWC-A2 120 of 124 (96.8 %)** (kind 1's FRESH DRAW; 7j)` (size!),
    Quick Reference `pwc, pwcb`, a `sample-pwcb` calendar row, `--done fresh-draw-scripts --session s556`.
    It merges with s556b under gate 194 (tools and records only).

## 23:30 .. 23:33 -- MAIN-READY-193 = s555af, `db67dcb9f` (no generation: v2-24800): gate 385 / 13,686 PASS, Rosetta 627, everyday 116 twice; s556a TRAIN-READY

- Gate 193 END rc=0 23:30:31 (`review/merge-gate-193.log`): 385 files / 13,686 rows PASS; Rosetta 627 of 650,
  buckets 0; everyday 116 of 122 twice (now under the fixed 3,072 MB), buckets 0.
- CLOSED #5518 (`fixed_by` set by me; the one mention left in `cpand-causes.tsv` is a comment of an old census).
  Records: the cost-flag line and the Quick Reference block in REFERENCE, CLAUDE.md's caching line ("1c: `pcl`'s
  heap"), a `memory` row in STATUS's table.  MY PROBE while writing that row: under an explicit 600 MB a program
  that needs more ends with SBCL's own `Heap exhausted during garbage collection` report and a Lisp backtrace,
  rc 1 -- not tidy, and not new (the same report as at 1 GB before); the row says so.  UNFILED: mine to file if
  no task holds it (#2108's family).
- **s556a TRAIN-READY `f59930f7d`** (v2-25000, four commits on `8c3579029`; 115,878 tokens, 109 calls, 9,955 s):
  #7402 FIXED (`Pl/InterpScan.pm` reads the gap behind `$`; perl interpolates the bare forms `"$ x"` too, and in
  a pattern `$ ` is always the anchor: two assumptions of the task were wrong) and #8331 FIXED (the runtime's
  second reader of `$N` in a replacement: when the two readings differ the replacement is compiled as a
  double-quoted string).  Text::Template's three `fill_in(HASH => ...)` forms equal perl.  Probes: m1a 54 -> 116
  of 133, m1b 0 -> 50 of 50, edge 16 -> 39 of 39, m2a 51 -> 78 of 79.  Bars on its base (before -192): corpus-diff
  IDENTICAL over 111 files, emission-ab 65 SAME, ir-conform 337 / 0 / 0, sweep 18,851 0 new GATE clean, gate-set
  scan identical over 638 files, prove 118 files / 5,919 rows, everyday 116 on the second run.  Rows: cpand
  CodeOfConduct 01-basic left; cpanrc Function-Override core.t re-keyed NS:ns-builtin-override.  Filed #8400
  #8401 (rare).  NOT run on top of -192: it rebases (the generation line and the artifacts) -- told below.

## 23:33 .. 23:52 -- MAIN-READY-194 = s556b + s556d, `7f619c9fb` (v2-25100): gate 385 / 13,696 PASS, Rosetta 627, everyday 116 twice; s556a ready as v2-25150

- -193 pushed 23:33 (`d55e442b5` + a notes commit); the CI of -192's push was green before it.
- s556b rebased by me onto -193 (`7f2b4e423`), s556d onto that: DECIDED.md and the session log conflicted (both
  add a section at the top) -- resolved by keeping both (`scratchpad/keepboth.pl`), tip `7f619c9fb`.  Checked on
  that tree before the fast-forward: `prove tools/t/rosetta-corpus.t` + three guards 782 tests PASS,
  `--corpus pwcb verify` matches 124.
- Gate 194 END rc=0 23:51:35 (`review/merge-gate-194.log`): 385 files / 13,696 rows PASS; Rosetta 627 of 650
  and everyday 116 of 122 twice, every bucket 0, on v2-25100.
- CLOSED #7742 #8143 #8234 #8209 #8201 (#7742's and #8209's remaining mentions are comment lines).  Triage:
  3 ordinary + 210 rare.  Records: the status paragraph with `PWC-A2 120 of 124 (96.8 %)`, Quick Reference
  `pwc / pwcb`, a `sample-pwcb` calendar row, `--done fresh-draw-scripts` (commit `44e3437f5`: the run commit as
  it is on main); CLAUDE.md 39,972 characters after two trims (the SOAK doc pointer, the PPI doc pointer: both
  are in the Deep-Dives index).
- FILED by me: #8501 (heap exhaustion prints SBCL's 43-line report), #8502 and #8503 (hygiene of the cause census
  and of `perl-suite-fails.tsv`, from the owner's question on perl's own suite: answered from the round's run of
  2026-12-25 and `tools/cause-census.pl --markdown` on today's baselines -- 10,224 failing rows, 70 %
  not-supported, 2,956 bug, 52 unexplained; nothing was run).  NEXT FREE id: 8504.
- THE SIX FILES THAT DO NOT TRANSPILE, read for the owner (pl2cl only): base/lex.t (#314 #382), comp/our.t
  (#1583 #328), op/lvref.t (#4823 #325), op/taint.t (a 98,338-character form over the 64,000 limit), run/runenv.t
  (#1582), run/switchd-78586.t (a `-d:Mod` line, refused on purpose).
- **s556a TRAIN-READY `dd5122d2d` on `7f619c9fb`, v2-25150** (leg END rc=0 23:50:35): prove 125 files / 6,114
  rows PASS; corpus-diff identical over 111 files against the new base, silent drops 5; ir-conform 337 / 0 / 0;
  no probe row moved.  It merges as -195.

## 23:52 .. 23:54 -- -194 recorded (`4b876416d`, NOT pushed: -193's CI still runs); the install matrix dispatched by hand; gate 195 running = s556a

- The install matrix does NOT run on a push that changes `tools/install-pcl` (its push trigger names only its own
  harness files), and s555af changed that file: dispatched by hand at 23:52 (`gh workflow run install-matrix.yml
  --ref main`, run 52014058977) on the pushed tip of -193.  The agent's two container legs (24.04 / SBCL 2.6.0
  and 22.04 / SBCL 2.5.2) were green.  "CI green" for -193 = BOTH runs read.
- s556a rebased by me onto -194's records (`2931ae94f`, no conflict) and fast-forwarded; `fable-gate195` queued.
  -194 is pushed BY ITS OWN SHA (`git push origin 4b876416d:main`) when -193's CI is read, and -195 after -194's.
- MY PROBE of s556a (`scratchpad/p195/a.pl`, 14 lines: the bare forms `"$ x"`, `"$ {x}"`, `"$ x[0]"`, `"$ $r"`,
  Text::Template's `${"$ {dest}::$name"}`, `$ ` as the anchor in a pattern, a heredoc, `qq`, backticks, a
  replacement with `US\$10`, `$2\x{31}$1`, `\$1 $2`): perl -> main at -194 -> the tree.  Main is wrong on NINE
  lines -- among them `s/X/US\$10/` gives "cost: US" and `s/(a)(b)/\$1 $2/` gives "a b": ordinary code, silent --
  the tree equals perl on all 14.

## 23:55 .. 23:59 -- THE DETAILS PLAN (the owner): #8504 + eight studies filed, three launched; -193's CI green on BOTH workflows; -194 pushed

- **THE OWNER, 23:5x (paraphrased):** parsing and the compiler are more or less finished, what is left is the
  details; everything thought of has been tried and a fix still seems to find another bug: file a task or a set
  of tasks to make a plan for solving this.
- **FILED #8504 (the plan; `docs/details-plan-s556.md` is its deliverable, written by me from the studies and
  brought to the owner before any of its batches runs) and #8505 .. #8512:** 1 where the bugs come from (root
  cause x how found), 2 how many are left (discovery curves, unseen-cause estimates per kind), 3 is the parser
  finished (PCL's grouping against perl's own Deparse / Concise, no run), 4 the semantic surface as a matrix
  (perl's op table x operand pool x context, generated), 5 feature interactions (the two fuzzers' yield; a
  cross-product grammar for one cluster), 6 perl's own suite as a ranked worklist (after #8502 #8503), 7 one
  answerer per question (the structural rank; did the last structural batch lower its cluster's rate?), 8 what
  "done" means and what each channel costs (prepares the owner's decision).
- THE PLAN'S FRAME, said to the owner too: "details" is four things with four cures -- a missing case of a closed
  set (tables / generation), one question with two answerers (structure), an interaction of two working features
  (generated cross products), a chosen limit (listed).  The count "found per fixed" is 0.82 but its ORDINARY part
  is 0.22 and falling; what grows is the rare list, filed by our own measuring.  Scripts converge; code with
  dependencies does not visibly.
- LAUNCHED 23:58 (frame `s556/s556p-prompt.md`): **s556p1** = #8505 (`ad08e4d573ab768a1`, ids 8513-8519),
  **s556p2** = #8506 (`aacceda8b5fe29597`, 8520-8526), **s556p3** = #8507 (`a32ff42a677158334`, 8527-8533).
  Studies 4, 5, 7 follow when 1's shares say which comes first; 6 after the hygiene tasks; 8 after 1 and 2.
- CI: the run of -193's push GREEN (52011712...), the install matrix dispatched by hand GREEN (52014058977,
  3m10s).  **-194 pushed by its own sha `4b876416d` at 23:58.**  NEXT FREE id (mine): 8534.

## 00:04 .. 00:06 -- PLAN STUDY 1 IN (s556p1, #8505): closed-set 45 %, interaction 20 %, second answerer 14 % (29 % of the ordinary silent); studies 4 and 5 launched

- `446e6f681` cherry-picked (299,385 tokens, 37 calls, 404 s); worktree removed.  554 tasks found since s545 (262
  fixed, 292 open); 465 are wrong behaviours (the rest speed / size 67, harness 22).  Of the 465: closed-set 208
  (45 %), interaction 92 (20 %), second-answerer 64 (14 %), representation 36, lexing 35, other 30.  Of the 83
  ORDINARY SILENT ones: closed-set 32, second-answerer 24 (29 %), interaction 15, other 6, lexing 4,
  representation 2.  The double pass: 56 of 60 equal, kappa 0.92 -- NOT blind (one agent, one session): an upper
  bound.
- By channel: ordinary bugs are 57 % of what PROGRAMS find, 18 % of what neighbour probes find, 11 % of what the
  tables find; neighbour probes filed 45 % of the rare list.  The existing tables found 29 of the 208 closed-set
  bugs and 1 of the 92 interactions.  A second-answerer fix closes 0.20 other tasks, a closed-set fix 0.12 (lower
  bounds).  Second-answerer is 21 % of the FIXED and 7 % of the open: an undercount of the open (they are found
  when looked for).
- WHAT IT POINTS TO: no class is over half, so the plan has THREE roads and not one; per ORDINARY silent wrong the
  structural road (one answerer) is worth twice its share of the count.  NOT measurable yet: whether a class runs
  dry (needs the denominators of studies 4, 5, 7).
- LAUNCHED 00:05: **s556p4** = #8508 (`a9b597778da0d859c`, ids 8540-8546), **s556p5** = #8509
  (`ad2b609e9c696f7a0`, 8547-8553).  Study 7 (#8511) waits for s556i's report (the clusters' design tasks).
  My ids: 8534-8539.

## 00:07 -- PLAN STUDY 2 IN (s556p2, #8506): scripts can use "a draw finds none"; CPAN kinds 3 and 4 cannot at today's rate

- `4b85fd36d` cherry-picked (335,690 tokens, 43 calls, 482 s); worktree removed; a tool `tools/draw-forecast.pl`
  (a new draw is one line of its table).
- New ORDINARY SILENT wrongs per 100 units, newest draws (95 % intervals), and the chance one more draw is clean:
  kind 1 plain scripts 0 in 124 (0 - 3.0), 74 %; kind 2 input scripts 1 in 125 (0.02 - 4.5), 41 %; kind 3 CPAN
  core-only 7 in 255 = 2.7 (1.1 - 5.7), 5 %; kind 4 pure closure 4 in 93 = 4.3 (1.2 - 11.0), 4 %; kind 5 XS
  closure 0 in 100, not forecastable (41 of the 100 are admitted by files that load none of their own code).
- The once-met causes predict the next draw's TOTAL well (93 predicted, 100 shown over four CPAN pairs) and fail
  for ordinary silent wrongs alone (R2 -> R3: 0 predicted, 5 shown).  Causes of our own in all, at least: CPAN-R3
  151 (63 - 435) with 25 seen; CPAN-D2 77 (38 - 210) with 21 seen.  Of the once-met causes of kinds 4 and 5, 49 %
  sit in the distribution's own code, 37 % in a dependency.
- A RATE form is measurable: "below 3 per 100" takes 100 units with none or 158 with one; kinds 3 to 5 together
  are already below 4.4.  NOT measurable: whether the CPAN rate FALLS (two or three draws; telling 2.5 from half
  of it takes about 1,900 units a side), and how many ordinary silent wrongs are left (no draw met one twice).
- Study 8 (#8512: what "done" means, what each channel costs) is NOT launched as an agent: its inputs are in (studies 1, 2) and the cost table is one evening old -- it is written by me as section 9 when I put the plan together.

## 00:10 .. 00:12 -- MAIN-READY-195 = s556a, `2931ae94f` (v2-25150): gate 385 / 13,706 PASS, Rosetta 627, everyday 116 twice; TWO ordinary silent wrongs open

- Gate 195 END rc=0 00:10:16 (`review/merge-gate-195.log`): 385 files / 13,706 rows PASS; Rosetta 627 of 650 and
  everyday 116 of 122 twice, every bucket 0, on v2-25150.
- CLOSED #7402 #8331 (#7402's remaining mentions: two comment lines and one row keyed NS:ns-builtin-override that
  says "was #7402").  Triage: **2 ordinary** (#7562 #7563, both s555ae's) **+ 209 rare**.
- Records: the status paragraph, the cost-flag line for s556a and s556b in REFERENCE, the cost row.  The push
  waits for the CI run of -194's push.
- THE TRAIN OF THE EVENING SO FAR: -191 s555ac m4, -192 s555aa, -193 s555af, -194 s556b + s556d, -195 s556a; s556c
  and the plan studies 1 and 2 by cherry-pick.  LEFT: s555ae (running its own gate), s555ad member 3 (its cost
  table in the quiet window), s556i, s556t, s556p3 / p4 / p5; then the round, then the quiet window (s553q and
  the owed timings).
