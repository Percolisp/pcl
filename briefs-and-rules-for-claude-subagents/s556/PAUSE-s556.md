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

## 00:12 -- -194's CI GREEN (run 52014615954, 14m22s); -195 pushed (`17d8badde`); five worktrees archived and removed

- Archived to `~/pcl-agent-scratch/wt-archive/` and removed with their branches: s555aa, s555af, s556b, s556d,
  s556a (19 worktrees left, 183 GB free).  -195's CI run is read before -196.
- Alive at 00:11 with a leg each: s555ae (`f1`: emission A/B, since 23:03), s556i (`cells`), s556t (`three`),
  s556p4 (`ops`), s556p5 (`x`); s556p3 between legs; s555ad waits for the quiet window.

## 00:14 .. 00:29 -- the details plan made FINDABLE (the owner); s556i IN: no new ordinary silent wrong; three cluster design tasks filed

- **THE OWNER, 00:13 (paraphrased): make certain this examination of how PCL becomes viable is found when the
  question is asked again in a month.**  DONE (`findable.pl`, one commit): section 0 of
  `docs/details-plan-s556.md` (where it stands, the short answer, updated in place), a CLAUDE.md index line
  (39,987 characters after three trims), a REFERENCE entry, DECIDED keywords, the calendar row `details-plan`
  (every third session), the memory note `project_details_plan_s556` with its index line (MEMORY.md 22,589 bytes).
- **s556i MERGE-READY `137fe7be8`** (284,001 tokens, 138 calls, 13,448 s; measured on -190), cherry-picked (the
  session log conflicted at its top: both kept).  Calendar 22 due of 37, none BROKEN.  Everyday 116 (second run).
  Closed sets `--quick` 3,265 of 3,592, NEW 0 (12 cells became identical against the round's run on -173; 400
  cells are new columns).  The scaling map, all 240 axes against s554i's: WORSE one -- #8370 (rare, loud: deeply
  nested `foreach` compiles twice as slowly since s554f / #6903: 80 nested 1.9 -> 3.8 s; real nesting at most
  11); BETTER ten `data-str-*` axes k 2 -> 1 (s555j) and `data-obj-isa-depth` (s555w); a new cap `for-modifiers`
  at 600 (#6760).  `--done` run for scaling-map, closed-sets-quick, mechanism-read (commit `44a04c0f0`).
- Its read of four flagged clusters (in its report; the gist is in the design tasks): location-caller-warnings =
  THREE pieces (the frame stack, the raise path, the missing warnings state); referent-kind = ONE (the box does
  not record what a reference refers to: #249); size-limits = not one (largest: the one big top-level form,
  #6760 #7992); phase-model = two (block bodies through the old text path; queues and abnormal ends).
- The calendar's `mechanism-cluster` named THREE clusters without a design task at 00:20 (the store moved):
  FILED #8534 (location-caller-warnings), #8535 (local-forms), #8536 (interpolation-scan: every reader of
  interpolated text that is not the scanner, in `Pl/` and in `cl/`) -- each blocks #8511.  The row reads ok.
  NEXT FREE id (mine): 8537.
- LAUNCHED 00:30: **s556p7** = #8511 (`a0b49b44d0b646746`, ids 8554-8560): the structural rank; its FIRST table is whether the structural batches already done lowered their clusters` rate.

## 00:31 .. 00:34 -- s556t IN (`a0e7ccb3b`, tools + docs, no gate): the queue's waiting measured; the sample canary measured NO and not built

- Rebased by me (`git -C`), fast-forwarded; `tools/t/queue-waiting.t` + five guards PASS; #8454 #8450 closed;
  260,548 tokens, 99 calls, 6,205 s.
- **#8454, `tools/queue-waiting.pl`** (`docs/method-review-s556.md` 11.1), s553 .. s556 at 23:00: 636 bounded
  legs waited 74:48 and ran 183:33 (h:mm); 35 exclusive legs waited 8:15 and ran 6:00.  Of the bounded waiting
  35 % stood behind an exclusive leg (8:02 while one WAITED, 18:03 while one ran), 65 % was full slots.
  RULING KEPT (it was this session's practice already): exclusive legs in ONE window a session; and a brief says
  `HEAVY_BOUNDED=1` for every companion one-file leg (`s555j-bars1` cost the others 190 leg-minutes).
- **#8450, the sample canary: NO.**  A ten-minute draw (first file of each passing distribution of CPAN-R / -D /
  -X, 109 files) would have caught NONE of the three regressions the method review named (#7740 #7742: each in
  one file of 655, the distribution's SECOND file; #7741: only in a held-out draw); the uncut two-files draw (36
  min warm) catches two of three.  A new generation empties the module cache: 186 files then take ~50 min.
  So the merge gate gets no canary; the samples' re-runs stay with the round.  Closed as measured.
- LAUNCHED 00:35: **s556u** = #8502 #8503 (`a20c33733a87f78e9`, ids 8561-8567; brief `s556/s556u-prompt.md`): the companion records` hygiene, which plan study 6 (#8510) waits for.

## 00:36 .. 00:38 -- PLAN STUDY 4 IN (s556p4, #8508): the operator matrix by generation -- 20 operators, 10,711 cells, 88.6 % identical; ONE new ordinary silent wrong (#8540: file names are characters, not bytes); FOUR ordinary open

- `a2d1a67d5` cherry-picked (310,591 tokens, 67 calls, 1,847 s).  perl 5.40.3 has 422 ops, 34 internal, 291
  operators with operands; 66 of the 291 have NO cell in any closed-set table, 34 more only with an overloaded
  operand.  238 can be run: 30 operand values x 8 contexts = 48.8 million cells in full, about 116,000 as a
  pairwise cover.  TWENTY operators run: 9,488 of 10,711 identical; of the 1,223 differing 298 ruled, 733 from 11
  known open tasks, 176 from 5 NEW causes, 16 not ours.  13 CPU-minutes, 7.4 minutes of wall time.
- YIELD: 5 new causes (1 ordinary, 4 rare) = 23 per CPU-hour (4.6 ordinary), about 7 per agent-hour (1.4
  ordinary); a fresh CPAN draw (R3) gave 7 per agent-hour with 3.0 ordinary.  SO: generation replaces HAND tables
  and neighbour probes for the rare; it does not replace the draw.  The whole table: ~2.3 CPU-hours + ~4
  agent-hours of cause reading, about 60 new causes (19 - 140), about 12 ordinary (0 - 67; rests on ONE find).
- **#8540 (ordinary, silent; my probe added to it):** PCL is consistent with itself, but the name ON DISK of
  `caf\xc3\xa9.txt` is doubly encoded -- wrong at the boundary with every other program.  It is the old question
  #2685 (strings from the system are bytes?), which was filed as a measurement-then-ruling and called low.
- FILED by me from the study's table: #8537 (rare silent: `sort(KON, $y)` -- perl sorts the string "KON"; probed:
  perl `KON aa`, PCL `aa`), #8538 (three rare loud ones in one task).  #2015 (`bless {}, CLASS` with a user
  constant gives class "CLASS"; re-probed) had no frequency: set RARE with the reason.
- TRIAGE NOW: **4 ordinary** -- #7562 #7563 (s555ae, in its gate), #8527 (`return X or Y`, found by study 3's
  parse comparer in its own smoke program, study still running), #8540 -- **+ 210 rare**.  My ids: next 8539.

## 00:39 .. 00:40 -- -195's CI GREEN (run 52016333254); pushed `8a055be6b`; s556e LAUNCHED (the two new ordinary silent wrongs)

- Pushed: the -195 follow-ups (the findable plan, s556i, s556t, studies 1, 2, 4, the briefs).  Its CI is read
  before the next merge push.
- **s556e** (`ad61abb5c68e36b5c`, ids 8568-8579, v2-25300; brief `s556/s556e-prompt.md`): member 1 #8527
  (`return X or Y`: ask the existing list-operator ceiling; count the sites in `lib/` and the corpus), member 2
  #8540 + #2685.  **RULING (mine; it settles #2685's question): perl's rule is the rule -- a string from the
  system is BYTES, a string handed to the system is its bytes (UTF-8 for a character above 255); where perl's
  answer depends on the UTF-8 FLAG of a string of characters below 256, PCL cannot tell: that residue is LISTED.**
  The table of every source and sink comes first; one pair of helpers at the boundary; the loader's paths and
  cache keys, `use utf8` + `binmode` output and the `-C` switches are the cases that must not move.
- GENERATIONS RESERVED: s555ae v2-25200 (renumbered at its rebase), s555ad member 3 v2-25250, s556e v2-25300.
- IN FLIGHT at 00:40: s555ae (its gate), s555ad m3 (waits for the quiet window), s556p3 / p5 / p7 (studies),
  s556u (hygiene), s556e (fix).

## 00:41 -- PLAN STUDY 3 IN (s556p3, #8507): the parse compared with perl's own -- 13,683 statements of 190 files, NONE of PCL's differs in grouping

- `93f874b24` cherry-picked (315,997 tokens, 78 calls, 2,538 s).  METHOD (s545 had judged whole trees not
  comparable): PCL's tree is written back into the source as parentheses and BOTH texts go through
  `perl -MO=Deparse,-p`, so perl's own rewriting cancels out.  200 files by a rule written first; 10 cannot be
  compiled by perl standing alone; 190 files, 13,683 statements, 6,595 of 9,470 operators compared through PCL's
  trees (2,665 more are statement-level `=`): 1 differs and it is Deparse's rewriting; 0 are PCL's = below 0.22
  per 1,000 at 95 %.  The comparer's own errors: 17 false reports on first contact, all read and corrected.
- Planted errors: all 41 files whose grouping changed were reported.  Known open nesting wrongs: it saw #6309
  and half of #8202 and MISSED #404, #5700 (= #7781), #1692 (postfix chains and code inside interpolated strings
  are not seen).  NOT measured: bareword, block-or-hash, call context (designs and site counts only); test files.
- WHICH WAY IT POINTS: "parsing is done" has a number for GROUPING and four minutes buy it for 200 files (a place
  in the round is feasible); the one real bug (#8527) came from the study's hand-written smoke line, not from the
  files -- held code yields little, generated statements could be fed to the same comparer.
- The comparer is in the archive (`wt-archive/s556p3-.../`: `PclTree.pm`, `one.pl`, `run.sh`, `draw.pl`).

## 00:42 -- PLAN STUDY 7 IN (s556p7, #8511): a structural change closes a QUESTION, not a cluster, and pays only when every asker is moved

- `cb8cd5373` cherry-picked (346,721 tokens, 54 calls, 742 s; DECIDED and the session log conflicted: both kept).
- DID THE EARLIER STRUCTURAL BATCHES PAY (wrong behaviours filed 2026-11-15 .. 12-27, before / after the merge):
  overload dispatch (s543af): 10 of 194 -> 2 of 490, ordinary silent 6 -> 0: LOWERED (part may be less probing
  there).  The builtin class table (s543ag), cluster operand-grammar: 11 of 198 -> 23 of 486, ordinary silent
  3 -> 5: NOT lowered -- its own question (where a keyword's operand ends) fell 4 -> 2, and for `return` (#8527)
  the reader never asks the table.  The s555 batches (raw slot, ancestors, `p-comma`, the glob body): too early
  (17 tasks since).  The capture resolver (s372): not measurable (no mechanism field then).
- THE RANK: 377 tasks of 24 clusters read, 203 marked "made impossible by one of 21 changes"; five changes hold
  97 of them and 25 of the period's 83 ordinary silent wrongs: (1) place #7072 (18 open + 25 closed; 15
  functions / 171 uses; perl has no table), (2) bareword #7073 (7 + 11; 11 / 54; partly), (3) the binding record
  #7302 (6 + 7; 9 / 43), (4) the term reducer #7670 (5 + 7; 12 / 26; YES: `perly.y`), (5) the import record
  #7300 (3 + 8; 9 / 35).  Beside any batch: the `shim-exports` guard #7071 (1 + 7, moves no product code).  NOT
  now: handle and glob objects (20 open tasks for 399 uses).  Other orders: per use the term reducer is first;
  by tasks that PROGRAMS found bareword is first (32 of the place cluster's 47 came from neighbour probes).
- Limits: the marking check 35 of 40 (kappa 0.83, one reader: an upper bound); open tasks older than December
  not judged.  Corrections to my brief: `p-chain` was never built (only `p-comma`, #6883); five suffix families
  are left, not seven.  The counting scripts are in the archive (`load.pl`, `done.pl`, `rank.pl`, `final.pl`).

## 00:45 -- THE OWNER MAKES THE REVIEW'S TARGET EXPLICIT: a verdict -- is PCL possible at all -- and, if so, the way there

- Paraphrased: after everything is evaluated the owner wants an evaluation of whether PCL is even possible, and
  if it is, how we get there.  WRITTEN INTO: section 0 of `docs/details-plan-s556.md` (section 1 now opens with
  THE VERDICT per kind of program, on its numbers, with what would overturn it, against a named finish line; a
  "no" for a kind is a legitimate result), task #8504, the memory note `project_details_plan_s556`.
- What I told the owner at that hour as the INTERIM reading (studies 1, 2, 3, 4, 7 in; 5, 6, 8 not): see the
  reply; it is not the verdict.

## 00:49 -- RULING AMENDED for s556e member 2 (#8540): the SINK reads the content -- valid UTF-8 octets go out as they are, other text is UTF-8-encoded

- s556e's interim question, with two measured lines: under the ruling as written (a string of characters below
  256 goes out as those octets) `use utf8; open ">", "café"` goes from RIGHT on the base (5 bytes) to WRONG
  (4 bytes, Latin-1), and `decode_utf8($ARGV[0])` then `-e` is not found.  Every DECODED name is in that residue,
  not only the upgraded `"\xe9"`.
- AMENDED (sent 00:49): sources unchanged (bytes).  Sinks, in the one helper: ASCII as is; a character above 255
  -> UTF-8; else, if the characters read as octets are VALID UTF-8 the string is bytes and goes out as is, else
  it is text and is encoded.  WHY: PCL strings carry no UTF-8 flag, so the sink can only read the content; this
  keeps the base's right answers, fixes the double encoding, and is the reading `docs/not-supported.md` already
  uses for undecoded source text (ONE predicate: rule 11).
- THE COST, LISTED with an `ns-` id: (a) a deliberate non-UTF-8 byte name (`"caf\xe9"`: perl one byte, PCL two)
  and the ROUND TRIP of a legacy Latin-1 name through `readdir` -> `open` (to be measured: not found, or a second
  file); (b) decoded text that is valid UTF-8 as octets (`use utf8; "Ã©"`).  Both judged rarer in 2026 than a
  `use utf8` literal name or a decoded argument.

## 01:10 -- s556u IN (`76d5b1d47`, tools + baselines + one gate row): the companion's records corrected -- 324,376 of the 422,648 rows PCL never prints are OUR RUNNER, not a bug and not a missing feature

- Fast-forwarded (it sat on main's tip); six test files 239 tests PASS on main incl. the verdict register in
  strict mode; #8502 #8503 closed; 249,275 tokens, 126 calls, 2,103 s.
- **#8502: BOTH records of `re/uniprops01-10` were wrong.**  The shortfall rows' key (#1036) is the case-folding
  task; the file-level reason (a `\p{}` gap) is stale since #2060; the REAL cause: the runner's shadow tree has
  no `lib/unicore/TestProp.pl`, so the files never run = `HARNESS #8561`.  The shortfall of perl's `t/` (422,648
  rows), before -> after: not-supported 58,954 -> 34,696; bug 363,138 -> 59,672; harness 225 -> 327,949.  Three
  more corrected: `uni/fold.t` stops at `charnames::viacode` (ruled not supported), `uni/variables.t` -> #1750,
  `re/reg_fold.t` = one huge string eval that exhausts the heap (#6760).  `docs/STATUS.md` has the new table.
- **#8503:** 233 rows of 19 files keyed on 18 closed tasks run and read: 1 left, 232 re-keyed.  THE GATE ROW IS ON
  (`verdict-register-01.t`): from now on closing a task that still keys companion rows FAILS THE GATE -- my
  `close-task.pl` already refuses.  13 such rows remain in `fail-baseline.tsv`, 1 in `row-shortfall.tsv`
  (report only; #8567).  The 500-row cap is `run_one`'s (now one constant, `$PCLCauses::COMPANION_ROW_CAP`); the
  census names the ten capped files.  Ten files move XDIFF -> DIFF: the round's companion counts will shift.
- FILED by it: #8561 (harness: TestProp.pl), #8562 (harness: the stub `test.pl` lacks `display_rx`, hiding 3,348
  rows of `re/reg_mesg.t`), #8563 #8564 #8565 #8566 (rare; triage spelling normalised by me), #8567 (hygiene).
  TRIAGE: 4 ordinary + 213 rare.  HELD: a harness batch for #8561 #8562 -- AFTER s555ae (the same files).
- LAUNCHED 01:11: **s556p6** = #8510 (`ab1a90f744eb4db18`, ids 8580-8586): perl`s own suite as a ranked worklist, on the corrected records.  My ids: next 8539, then 8587.

## 01:32 .. 01:33 -- PLAN STUDY 6 IN (s556p6, #8510): perl's own suite is evidence against "impossible", none for "done", and a poor finder of ordinary bugs

- Pushed `b15d9d008` at 01:12 (the CI run of the 00:39 push was green).  `2199d87fb` cherry-picked (325,804
  tokens, 72 calls, 1,273 s).
- 87 IN tasks own 12,093 rows of the suite: 4,703 failing + 7,390 hidden (what the hidden ones will be is
  unknown).  TWO hold 92 %: #6760 (6,891 hidden; the one big top-level form; ordinary) and #1693 (4,192 failing;
  UTF-16 source; rare); then #1648 183, #1582 106, #1694 93; median 4 rows a task.  Of the 87: 1 ordinary by its
  field, 4 more met by a held program, 3 rare but met, 79 rare and met by none.  NONE of the four ordinary silent
  wrongs open owns a row.  Recorded stops are often old: 1,126 of 1,618 hidden rows checked stand behind another
  stop than their task says (largest #1720, 974 rows, a ruled code block).
- Harness: 327,949 hidden rows; #8562 (one helper) exposes 3,348; #8561 also needs its generated file split
  (s556u's sample: 2,388 of 5,484 rows pass -- not to be scaled up).  In NO count: `op/pack.t` (14,722 rows) and
  `op/list.t`, quarantined since s320.  The 52 unexplained rows all read: rare causes or instrument noise.
- **#8580** (filed `ordinary`; RE-LABELLED RARE by me): `local(*name) = @_` with ONE name does not alias the
  caller's glob (perlsub's own old example).  My grep: NO site in perl 5.40.3's whole library, `lib/`,
  `perl-tests/` or the held CPAN code; today's forms (`local *n = shift`, two names) are right.  TRIAGE: 4
  ordinary + 214 rare.
- OWED by a records batch (not launched): re-key the hidden rows of #1720 #1682 #1721 #1922, `base/lex.t`,
  `op/lvref.t`; causes for the 52 unexplained rows.  My ids: next 8539, then 8587.

## 01:38 -- PLAN STUDY 5 IN (s556p5, #8509): interactions can be generated, and what generation finds is rare -- ALL SEVEN MEASURING STUDIES ARE IN

- `538209c68` cherry-picked (319,025 tokens, 106 calls, 5,559 s).  `tools/closed-set/place-cross.pl` (kept as a
  tool: the coverage number; not in `run-all`).
- The two old fuzzers: `difftest-ops.pl` 1,060 cases, 1 differs (a listed limit); `difftest-eval.pl` 276 seeds =
  110,400 cases, 0 differ -- it knows 163 program shapes, all seen within 20 seeds.  THEY CAN STOP.
- The cross product, place forms x positions (138 x 54): 6,126 cells perl accepts, 4,966 equal = 81.1 %; 1,160
  differ in 37 causes: 23 open tasks, 2 listed limits, 12 NEW, ALL RARE (no site in the samples or perl's
  libraries; not filed, they are in `place-cross.tsv`); 0.14 CPU-hours.  LOOKING BACK at s556b: the grammar makes
  63 of its 147 hand probes (+35 on a sibling), and on the tree before s556b 450 cells differ that are right
  today, #7742 and #8143 among them -- it would have shown both.
- YIELD: 84 new causes per CPU-hour, ~30 per agent-hour, NONE ordinary; the four CPAN fresh draws: 53 new causes,
  28 ordinary, in 3.0 hours of legs.  If a second cluster is tried: `lexical-cell-identity` (most ordinary
  silent interactions in study 1's data).
- THE PATTERN OVER THE SEVEN: every generated or enumerated finder gives mostly rare differences; programs give
  the ordinary ones.  Draws FIND, generation shows a class finished and keeps it so.  NEXT: I write section 9
  (study 8) and section 1 (THE VERDICT per kind, then the plan) and bring it to the owner.

## 01:42 -- THE VERDICT IS WRITTEN (section 1 of `docs/details-plan-s556.md`) with section 9 (study 8); a PROPOSAL: six decisions are the owner's

- **THE VERDICT:** PCL is POSSIBLE as a Perl for programs that need core Perl and pure-Perl modules (scripts:
  reached to within the list of limits; pure-Perl CPAN code: possible to a stated RATE, never "everything"); it
  is NOT possible on this road as "a Perl that runs CPAN" (two thirds of CPAN reaches XS; 18 % of random
  distributions work today, about 25 % with every open task fixed).  A table per kind with what it rests on and
  what would overturn it (1a); why fixing felt endless (1b: two flows counted as one); the way (1c): DRAWS find,
  GENERATION shows a class finished, STRUCTURE prevents, the rare list is a LIST, the CPAN finish line is a rate
  under a BUDGET of four rounds per kind; the order as eight steps; the cost (two to four sessions to the END of
  the rule, most likely on a stated rate and not on zero: said in advance); what would change it (1d).
- **THE OWNER'S SIX DECISIONS (1e):** (1) is the product "core Perl and pure-Perl modules, to a stated rate";
  (2) the finish line per kind, the budget for kinds 3 and 4 in place of criterion 2 there; (3) rare differences
  LISTED, their count off the status line; (4) the order of the structural changes, one at a time with the
  asker-list bar; (5) scope-exit DESTROY decided after draw round 1 of kind 4 walked with stand-ins; (6) kind 5:
  report and leave, or a separate evaluation of the XS road.  NO BATCH OF THE PLAN IS LAUNCHED BEFORE THE ANSWERS.
- Section 9: the stop rule per class as a number with today's value (11 rows); cost per ordinary cause by channel.
  #8512 closed (written by me); #8504 stays open until the owner has ruled.  DECIDED has the verdict's keywords;
  the memory note opens with the verdict.
- 01:43: the CI run of the 01:12 push green; pushed the studies 5 and 6 and THE VERDICT.

## 01:50 -- s556e reports TRAIN-READY `28797e032` (v2-25300) with ONE decision: the `%ENV` follow-up -- TAKEN; resumed for the rebase and a sweep on the final tip

- 169,661 tokens, 105 calls, 4,249 s (first stretch).  **Member 1, #8527:** fixed; 75 probe lines equal perl; NO
  site moves in `lib`, the sweep's files, everyday, Rosetta or the script samples; SIX sites in the CPAN samples
  (CPAN-R2 Reconcile-Accounts-Vin; `inc/Test/Builder.pm`'s line in CPAN-D Module-Install-MicroTemplate, CPAN-D2
  Text-MicroTemplate-Extended, CPAN-X CGI-Application-PSGI; two in CPAN-X App-get_flash_videos), each changing
  behaviour for some operand values -- NOT re-run: for the round.
- **Member 2, #8540 + #2685:** fixed as ruled (amended).  Before: no helper at all (SBCL decoded every source; six
  `run-program` calls encoded by themselves); now one image-wide setting for the sources, ONE sink helper
  `%p-sys-bytes`, ONE child starter `%p-spawn`, the existing predicate `%p-bytes-look-utf8-p`.  The round trip of
  a legacy Latin-1 name, MEASURED: `readdir` returns it exactly; `-e`, `open <`, `rename` say "No such file"
  (loud); **`open >>` silently creates a second file** (listed: `ns-system-string-flag`).  No cost: `readdir`
  10,000 names 3.9-4.7 -> 3.5-4.4 ms; `open`+`close` 10,000 109-124 -> 104-120 ms.  Also working now: a checkout,
  cache, script or module in a non-ASCII directory; `-C0`; `-CA` as a real decode.
- Bars: sweep TOTAL 18,857 (main 18,856), 0 new, GATE clean (END rc=0 01:37:33); corpus-diff identical over 111;
  emission-ab 64 SAME; ir-conform 337 / 0 / 0; everyday 116 -> 116.
- **THE DECISION:** under my amended ruling `%ENV` followed the file-name rule, and `use utf8; $ENV{X} = "café";
  $ENV{X} eq "café"` went from true (perl, base) to FALSE.  perl DOWNGRADES an environment value when it can:
  `%ENV` is its own sink rule (below 256 one octet each; UTF-8 only with a character above 255).  The follow-up
  `2e53e2ff9` does that: TAKEN.  Sent 01:49: rebase on main, #8569 fixed by the batch, THE SWEEP once more on the
  final tip, ir-conform + host-leak again, the two stmt-classify rows against the base, the two unmeasured lines
  of the not-supported entry measured.

## 01:55 .. 01:57 -- THE OWNER ACCEPTS THE VERDICT AND THE WAY; the plan is the queue

- Paraphrased: the points and the way are accepted; the order of the structural changes does not matter, they
  all need doing (4); scope-exit DESTROY to be brought up later (5); XS on the stack for when pure Perl works (6).
  A question back: is it then not realistic to make PCL more like perl and remove the rare differences?
- RECORDED: `docs/details-plan-s556.md` 1f (the answers) and 1g (my answer to the question: by the CAUSE through a
  generated table and by structure yes -- 1,223 differing cells of twenty operators are 21 causes; one filed task
  at a time no; the chosen representations no); DECIDED; #8504; the memory note; line 23 of THE ONE LIST answered
  and removed.
- FILED #8539 (the operator matrix whole, step 5 of 1c) and LAUNCHED as s556m.  Draw round 1 of kinds 3 and 4
  (step 3) waits for s556e and s555ae to merge: a draw on today's main would meet #8527's six sites again.  The
  bareword batch (#7073, step 4) needs its brief with the asker-list bar: next.
- s556m = #8539 launched 01:57 (`ae012caa7cd919e6b`, ids 8587-8599).

## 01:58 .. 01:59 -- s556e TRAIN-READY on its final tip; my probe; fast-forwarded as `08bd63aca` (v2-25300); gate 196 running

- Second stretch: 183,320 tokens, 114 calls, 4,740 s in all.  Sweep on the final tip TOTAL 18,859 (+2 = `magic.t`
  188, 189, "ENV store downgrades utf8"), 0 new, drops 5 (+0), GATE clean (END rc=0 01:58:28); ir-conform 337 / 0
  / 0, host-leak 31; #8569 fixed by the batch (guard `wild-filename-01.t` row 23 fails on the base AND on the
  first tip); `stmt-classify-01.t` row 64 is the guard, row 65 an inverse check.  The legacy Latin-1 name after
  `readdir`, measured: `open ">"` silently creates a second file where perl truncates; `mkdir` returns 1 and makes
  a second directory where perl fails "File exists" -- both in the `ns-system-string-flag` entry.
- MY PROBE (`scratchpad/p196/a.pl` 10 lines of `return ... or/and/xor`, `b.pl` 11 lines of names, %ENV, glob,
  unlink, system; `c.pl` the argument through `pcl`): MAIN differs from perl on 16 + 12 diff lines (and drops
  `return or 5`); THE TREE EQUALS PERL on every line (`runpcl` passes no arguments: the two argument lines were
  taken through `pcl`: 5 bytes, 4 after decode, as perl; main 4).
- Rebased by me (no conflict), fast-forwarded; gate 196 queued 01:59 (`fable-gate196`, id `bl66r5nes`).
  AT ITS MERGE: close #8527 #8540 #2685 #8569; ordinary count 4 -> 2 (s555ae's two); cost row 183,320 / 114 /
  4,740.

## 02:16 -- MAIN-READY-196 = s556e, `08bd63aca` (v2-25300): gate 385 / 13,720 PASS, Rosetta 627, everyday 116 twice; TWO ordinary silent wrongs open

- Gate 196 END rc=0 02:15:52 (`review/merge-gate-196.log`): 385 files / 13,720 rows PASS; Rosetta 627 of 650,
  everyday 116 of 122 twice, every bucket 0, on v2-25300.  Sweep (the batch's, on its final tip) 18,859.
- CLOSED #8527 #8540 #2685 #8569.  Triage: **2 ordinary** (#7562 #7563, s555ae's) + 214 rare.  THE STATUS LINE NO
  LONGER CARRIES THE RARE COUNT (the accepted plan, 1c (3)): CLAUDE.md says "the rare ones are a LIST".
- No cost flag (the batch's timings: nothing slower).  The known limit `ns-system-string-flag` is rare and stays
  in `docs/not-supported.md` only.
- THE BRIEF OF THE FIRST STRUCTURAL BATCH is in: `s556/s556s1-prompt.md` (#7073, one answerer for "what is this
  word"; THE BAR is the list of askers before and after + a guard; v2-25400; ids 8600-8619) -- launched after
  this commit, on a base with -196 in.
- IN FLIGHT: s555ae (its board leg, then the container test), s555ad m3 (the quiet window), s556m (the operator
  matrix whole), s556s1.  WAITING: draw round 1 of kinds 3 and 4 (after s555ae); the round; the quiet window.

## 02:17 -- -196 pushed (`d713f3330`; the CI run of the verdict push was green); s556s1 LAUNCHED

- **s556s1** = #7073 (`a6480f901e09f4fbf`, ids 8600-8619, v2-25400): the bareword change, the plan's first
  structural batch.  s556e's worktree archived and removed.  -196's CI run is read before -197.
- NEXT FREE id (mine): 8620.

## 02:19 -- the briefs of DRAW ROUND 1 are in (`s556/s556r1-prompt.md`, `s556r2-prompt.md`); held until s555ae has merged

- s556r1 = CPAN-R4 (kind 3; digit e, f stays reserved; ids 8620-8649); s556r2 = CPAN-D3 (kind 4; candidates =
  the `non-core-dep` positions of CPAN-R3's walk in c, d; ids 8650-8689).  Both framed on the s555 fresh-draw
  briefs.  NEW against them: the number the plan is judged by (new ordinary silent wrongs, a line in
  `tools/draw-forecast.pl`); rule 1c (3) for what becomes a task; the head for the fix batch marked by structural
  change; a section 10 "The rounds" in the plan doc.  Kind 4 only: THE WALK WITH STAND-INS (twenty distributions,
  depth five: what stands behind a first cause) and THE DESTROY COUNT (for the owner's decision #2370: n of N at
  depth 1, m more behind, each decided by reading the test, and whether a compile-time proof would do).
- WHY HELD: s555ae changes Test::More itself (#7562 #7563); a draw of CPAN test files on -196 would meet both
  again in many files.  Thresholds fixed before the run: kind 3 >= 81 % / <= 68 %; kind 4 >= 73 % / <= 58 %.
- THE FRAME RUNS OUT: after e (round 1) kind 3 has f for round 2; rounds 3 and 4 need a new frame -- asked of
  s556r1 as a line of its report.  NEXT FREE id (mine): 8690.

## 03:05 .. 03:06 -- s555ae TRAIN-READY (`d501ee084` -> rebased `4364edb96`, v2-25400): Test::More as Perl files over a Lisp kernel; my probe; gate 197 running

- The CI run of the -196 push: green (52030350766, 19m57s).
- s555ae (the resume agent: 266,720 tokens, 332 calls, 23,110 s): #7562 #7563 fixed -- THE LAST TWO OPEN ORDINARY
  SILENT WRONGS -- with #7560 #7561 #7602 #6632 #7408 #7415 #7671 #6260 (no cause row left on any); not closable:
  #6843 (its `utf8::` / `builtin::` half), #4886; filed #8290 #8300 #8301.  The table `tap`: 725 of 752 cells
  (344 of 750 before), the 27 left keyed.  Its bars on base -196: gate 385 / 13,740 PASS; sweep TOTAL 18,859, 0
  new, GATE clean; corpus-diff identical (111), emission-ab 2 DIFF (`Test/Builder.pm`, `Test/More.pm`, rewritten
  here); ir-conform 337 / 0 / 0; everyday 116 (second run); `install-container.t` PASS; twelve companion files
  the same counts as the base; forty board files: 29 the same, 11 differ, each read (clocks, temp paths,
  improvements, a diagnostic's changed form).
- THREE cpanx files DIFF -> TIMEOUT are first compiles past the 60 s limit (no hang; warm 9.5 - 14.7 s; more rows
  pass).  COST FLAG (its line): a user's FIRST Test::More program per compiler version compiles the layer once,
  9.4 s against 1.5 s (the installer warms it); the first program with Test::Tester compiles the Test2 stack,
  188 s against 29 s on a loaded box; warm, ten rows 0.083 s against 0.081 s, 10,000 `cmp_ok` 0.162 against 0.107
  (perl 0.434).
- THE GENERATION: it took v2-25400, which I had reserved for s556s1 -> s556s1 told (03:05) to take v2-25500.
  s555ad member 3 (v2-25250 reserved) is renumbered above main at its merge.
- MY PROBE (`scratchpad/p197/a.t` nine rows of `cmp_ok` with overloaded operators + a subtest; `b.t` a module
  writing through `Test::Builder->new` beside Test::More, `current_test`, `done_testing(7)`): MAIN wrong on both
  (a: `not ok 2` and more; b: a second counter, `PCL-INCOMPLETE last=6 planned=7`); THE TREE EQUALS PERL except
  where a `diag` line lands when STDOUT and STDERR go to one file (the same on main: stream order, known).
- Rebased by me (no conflict), fast-forwarded; gate 197 queued 03:06 (`fable-gate197`, id `bdffnax7i`).
  AT ITS MERGE: close the ten; ordinary count -> 0 (criterion 1 MET for the first time, if nothing new lands);
  CLAUDE.md + REFERENCE: NINE closed-set tables and 11,548 cells; the cost-flag line; the round follows (its
  companion `--all --quick` is this harness batch's owed bar); then draw round 1.

## 03:23 .. 03:24 -- MAIN-READY-197 = s555ae, `4364edb96` (v2-25400): gate 385 / 13,740 PASS, Rosetta 627, everyday 116 twice; **ZERO ordinary silent wrongs open: exit criterion 1 reads 0 for the first time**

- Gate 197 END rc=0 03:22:45 (`review/merge-gate-197.log`): 385 files / 13,740 rows PASS; Rosetta 627 of 650,
  everyday 116 of 122 twice, every bucket 0, on v2-25400.
- CLOSED nine: #7560 #7561 #7562 #7563 #7602 #6632 #7408 #7415 #6260 (their remaining mentions are comments or
  rows re-keyed to another key that say "was #N").  **#7671 STAYS OPEN on ONE row**: `uni/stash.t` row 37 of the
  companion's baseline was keyed `HARNESS #7671` by s556u tonight, and closing a task with a companion row on it
  now fails the gate.  My one-file run to read it did not start (three times "Failed to start transient scope
  unit ... already loaded": heavy.sh's memory fence, while the matrix batch starts scopes at a high rate; the
  same `systemd-run` line by hand works) -- LEFT TO THE ROUND, which runs the companion and reads that row.
- TRIAGE: **0 ordinary** + 209 rare.  (s556s1 had filed #8600 .. #8604 with triage `IN`, which stops
  `tools/task-triage.pl`: normalised to `in` by me; told.)
- Records: the status paragraph; NINE closed-set tables and 11,548 cells in CLAUDE.md and REFERENCE; the cost-flag
  line of s555ae; the cost row.  The round's start file `s556/s556z-start.md`.
- LAUNCHED after the push: **s556z** (the round on -197, with the parse comparer), **s556r1** (CPAN-R4),
  **s556r2** (CPAN-D3, the walk and the DESTROY count).

## 03:25 .. 03:27 -- -197 pushed (`33a26b53f`); THE ROUND and DRAW ROUND 1 launched

- **s556z** the round on -197 (`a8a6b89ef99b398f2`, ids 8690-8739, `~/pcl-agent-scratch/s556/round11/`); owed by
  name in its launch: `uni/stash.t` row 37 (then #7671 closes).  **s556r1** CPAN-R4 (`a75fdb558d485923d`, ids
  8620-8649).  **s556r2** CPAN-D3 with the walk and the DESTROY count (`affccd92cbef89419`, ids 8650-8689).
- s556s1 told: -197 has landed (its final base), triage values are lowercase, the rule for a rare neighbour.
- s555ae's worktree archived and removed.  -197's CI run is read before the next merge push.
- IN FLIGHT (six): s556m (matrix, on its full run), s556s1 (bareword), s556z (round), s556r1, s556r2, s555ad m3
  (waits for the quiet window).  NEXT FREE id (mine): 8740.

## 03:52 -- the matrix found ONE new ordinary silent wrong (#8587): the count is 1 again after 30 minutes at 0; s556f launched

- CI of the -197 push: green (52037750750).  The round's exclusive window opened 03:44 (`s556z-comp-quick`).
- s556m (interim, its last leg -- the 55 file and handle operators on the rebased tree -- waits behind the
  window): #8587 filed, `open(my $fh, '<', $file)` with an UNDEFINED $file opens perl's anonymous temporary
  file; perl fails with ENOENT (the temporary is for the IMMORTAL undef only: the literal, an element that does
  not exist).  MY PROBE (`scratchpad/p8587/a.pl`): perl fails on `<` and `>`, main opens both.  Ordinary: the
  error path of everyday code; its `or die` is skipped.
- **s556f** launched for it (`af9de2c8dc3dd7512`, brief `s556/s556f-prompt.md`, ids 8740-8749, v2-25600): the
  compiler marks the literal-undef operand, the runtime opens the temporary only on the mark; the rest of the
  immortal set is rare and becomes rows.  NEXT FREE id (mine): 8750.
- WHAT THIS SAYS ABOUT THE PLAN: the first finder to report after "0" was GENERATION (the matrix), on an error
  path no program sample had reached -- the plan's 1c split (draws find ordinary bugs in what programs do,
  generation finishes a closed set) held on its first night.

## 05:36 -- s556f TRAIN-READY `77a341c03` (v2-25600): #8587 fixed; my probe; gate 198 running

- The round's exclusive window: OPEN 03:44:42, comp-quick ended 04:07, comp-full 04:36, the two exclusive PWC
  runs 04:44, CLOSED 04:44:05 -- one hour, six batches' legs waited behind it and all started within seconds.
- s556f (Opus 5.6; 215,134 tokens, 40 calls, 6,228 s): ONE commit on main's tip.  IT DID NOT TAKE THE BRIEF'S
  SHAPE, WITH A MEASURED REASON: perl's immortal set is NOT rare -- an element that does not exist (`$opt{file}`,
  `$ARGV[0]`, `$_[0]`) and `shift` / `pop` of an empty array also open the temporary, and the samples' sources
  hold 102 `$_[N]`, 22 `$ARGV[N]`, 26 other-element and 4 `shift` sites as an open's name; marking only the
  literal would have broken cases main had right.  So: no undef bit in the value model, nothing under `Pl/`; the
  macro `p-open` reads the operand's FORM (`%p-open-name-form`, through `?:` `||` `//`), an undefined element
  name gets one existence check; the six file modes moved out of `%p-open-impl` into `%p-open-named-file`.
  Its table: 136 lines, 57 differed on the base, 10 on the tree, none a silent success (six fail where perl opens:
  `scalar(undef)`, `do { undef }`, `$_[0]` / `shift` in a sub passed a literal undef, a slice of a missing key,
  `<:nosuch` with the literal; three dup modes EBADF where perl dies; one text) -- nine listed as
  `ns-open-own-undef`.  Bars: gate 385 / 13,742 PASS; sweep TOTAL 18,859, 0 new, GATE clean; corpus-diff
  identical (111); emission-ab 72 same; ir-conform 337 / 0 / 0; host leak 31; everyday 116 -> 116; five `io/`
  companion files 0 / 0 / 0.  NOT done: the matrix's `open.undef` cells (re-read after s556m merges); the
  `uninitialized` warning; a timing.
- MY PROBE (`scratchpad/p198/a.pl`, 21 lines: the variable in four modes, element missing / element undef for
  hash and array, `$ARGV[0]`, `$_[0]` with and without an argument, `$o{path}` and `shift` in a sub, the
  ternary with the literal and with a variable, `||`, the literal's round trip, `+>>` append, a real file,
  nothing left behind): MAIN differs from perl on 10 lines (every held-undef case opens), THE TREE EQUALS PERL
  on all 21.
- Fast-forwarded; gate 198 queued (`fable-gate198`, id `bdug1sygb`).  s556s1 told: main goes to v2-25600, it
  takes **v2-25650** on its final rebase, and its everyday 116 -> 115 (`Math-BigInt-BigFloat` at the 60 s limit)
  is decided by cold compile time base against tree under the same load.

## 05:56 -- MAIN-READY-198 = s556f, `77a341c03` (v2-25600): gate 385 / 13,742 PASS, Rosetta 627, everyday 116 twice; 0 ordinary silent wrongs open again

- Gate 198 END rc=0 05:56:05 (`review/merge-gate-198.log`; 811 s wall beside five other batches' legs): every
  bucket 0.  #8587 closed.  TRIAGE: 0 ordinary + 209 rare.  No cost flag (one existence check on an undefined
  element name; not timed).  The cost row.
- s556s1 (interim, before its rebase): its table `barewords` 3,038 of 3,241 equal to perl (base 2,656), no cell
  from equal to differing; `Pl/t` 386 files / 13,776 rows PASS; e1 bars clean (gate-set scan 638 files no
  difference, drops 78 = 78, ir-conform 337 / 0 / 0).  OWED before its merge: cold compile base against tree
  (the everyday 116 -> 115 at the 60 s limit), the rebase on -198 with v2-25650, the sweep on that tip.
- s556z (interim): companion quick + full done inside the window; board chunk f clean; attribution c3 running.
- s556r1 / s556r2: the one recorded run each in progress (r1 since 05:22; its Rosetta proof 625 as printed, two
  timeouts under load, 627 alone).

## 06:31 -- s556s1 TRAIN-READY `552ec1913` (v2-25650, 17 commits on -198): ONE answerer for "what is this bare word"; my probe; gate 199 running

- -198 pushed (`172df0ef2`); its CI run: green.  s556f's worktree archived.
- s556s1 (Opus 5.6; 359,280 tokens, 312 calls, 15,136 s): 38 compile-time askers + 2 run-time ones -> ONE
  (`Pl::Bareword::kind(NAME, SLOT, SITE)`, 21 slots as data) + ONE (`(p-bareword-value "NAME")`; the filetest
  slot reads the same form; the capital-letters test is gone).  Guard `Pl/t/bareword-one-answerer-01.t` (fails
  on the base with 22 lines).  The table `barewords`: 2,656 -> 3,038 of 3,241 equal to perl, NO cell from equal
  to differing; 203 left (86 loud, 117 silent) keyed #6698 52, #8601 37, #8602 36, #8600 27, #1682 22, #5701 17,
  #8603 12.  Bars on the final code: `Pl/t` 386 files / 13,778 rows PASS; sweep TOTAL **18,861**, 0 new, 2
  fixed (`local.t` 306, `yadayada.t` 33 leave the baseline by edit), GATE clean; ir-conform 337 / 0 / 0; host
  leak 30.  Before the rebase: gate-set scan 638 files no difference, drop census 78 = 78, everyday 116 -> 116.
  THE EVERYDAY 115: a COLD run of `modules/Math-BigInt-BigFloat` takes 61 - 80 s on the base and 62 - 79 s on the
  tree (four runs each, taking turns) against the 60 s limit -- the cold cache, not the change.  Compile time
  base -> tree: `Math/BigInt/Calc.pm` 6.09 -> 5.53 s, `POSIX.pm` 4.10 -> 4.19 s (best of 7): inside the 5 % bar.
  Emission A/B: 63 of 190 files differ, each read (right: a sub in a handle slot #1291, `defined FILE` #398,
  `sort revers LIST` #8537, `readline(undef)`; neutral: class words through `p-class-invocant`, fewer rows in
  the run-time detector's table).  NOT repeated after the rebase (the rebase brought only s556f's runtime change).
- IT FLAGGED: three #5701 cells went LOUD -> SILENT (`print(W)`, W not a handle the compiler saw).
- MY PROBE (`scratchpad/p199/`): `a.pl` 23 lines of ordinary bareword use (hash keys, constants, calls, class
  words three ways, `sort SUBNAME`, the fat comma, handles by word / block / name, filetests on a handle,
  `can` / `isa`, no-strict words, qualified calls, indirect object, a loop label): STDOUT equal to perl on main
  and on the tree.  `c.pl` / `d.pl` (print with a sole bare word): **MAIN DIES WITH A LISP BACKTRACE on
  `print(OUT)` of a handle opened three lines above ("The variable OUT is unbound")** -- the tree prints $_ to
  it as perl does (c.pl: 37 differing lines on main, 4 on the tree: one stream-order line pair and the cell
  below).  THE ONE LEFT: `print(NOSUCH)` / `printf(NOSUCH)` -- a word that is neither a handle nor a sub the
  compiler saw -- prints the word's own NAME on the tree (perl: $_ to the unopened handle, i.e. nothing; main:
  dies "Undefined subroutine").  Rare (the parenthesised sole-word print of a handle opened out of the compiler's
  sight), keyed #5701.  RULED: merge; the cure is small and known -- in print's sole-word slot the run-time
  answer is "a sub at run time -> its value, ELSE THE HANDLE" (never the name) -- written into #5701, to ride
  with the next batch that touches the form.
- Fast-forwarded (DECIDED keeps s556f's section: the diff adds 7 lines, removes none); gate 199 queued
  (`fable-gate199`, id `brp8ia8vk`).  AT ITS MERGE: TEN closed-set tables, `N of 14789`, in CLAUDE.md.

## 06:49 -- MAIN-READY-199 = s556s1, `552ec1913` (v2-25650): gate 386 / 13,778 PASS, Rosetta 627, everyday 116 twice; AND THE DRAWS HAVE FILED: 11 ordinary silent wrongs open

- Gate 199 END rc=0 06:47:48 (`review/merge-gate-199.log`): 386 files / 13,778 rows PASS, every bucket 0, on
  v2-25650.  Sweep 18,861 (the batch's, on the final code).
- CLOSED 20: #7073 #398 #530 #640 #641 #1291 #2015 #2782 #5124 #7012 #7624 #8537 #8604 (fixed here; #7073 #398
  #1291 with `--rows-ok`: a comment line, and two matches that are TEST NUMBERS of the companion's baseline) and
  #461 #782 #852 #4261 #5424 (equal to perl on the base already, by its probes).  **FIXED BUT OPEN UNTIL THEIR
  ROWS ARE READ ON A TREE >= -199** (CLOSE-WITH-ROWS; the round measures -197): #1436 (`op/postfixderef.t` rows
  126-128 and a `cpanr` row), #5400 #5814 #495 (`causes-builtins.tsv`; #495 also `cpand`), #7264 (`cpanx`),
  #7443 (`cpanxb`), #6628 #6629 (`cpand`).  -> ONE "rows" leg after the round: the one-file / one-distribution
  runs, the rows leave by edit, the tasks close.
- #5701 carries the loud -> silent cells and the cure (print's sole-word slot: a sub at run time, else the handle).
- CLAUDE.md: TEN closed-set tables, `N of 14789`.  The cost row.
- **THE TRIAGE COUNT READS 11 ORDINARY SILENT WRONGS** -- none a regression: DRAW ROUND 1 filed them while its
  censuses run (the reports are not in): kind 3 #8620 (a backslashed delimiter in `q{}`), #8621 (`$INC{"M.pm"}`
  while M loads), #8622 (a `my` captured in a `use` line's arguments), #8623 (prototypes in an eval in another
  package); kind 4 #8650 (= #8621, found by BOTH draws), #8651 (a `my` in a condition reading the outer
  variable of the same name), #8652 (a prototype applied across packages of one file), #8653 (`caller` after
  set_subname), #8654 (a required file without `package`), #8655 (a `my` in a `local`'s initialiser), #8656
  (prototypes of a user module named `IO::...`); and ordinary LOUD #8657 .. #8660.  The fix batches are cut
  when the two censuses report.

## 07:16 -- s556r1 MERGED (`b626459a8`, records + corpus tools; no gate of mine: its own full gate 386 / 13,785 PASS on that tip): CPAN-R4 95 of 132 (72.0 %), FOUR new ordinary silent wrongs

- -199 pushed (`37b094dd8`), s556s1's worktree archived.
- **DRAW ROUND 1, KIND 3** (s556r1, Opus 5.6; 288,384 tokens, 131 calls, 13,651 s): 1,500 candidates walked under
  digit e, 134 admitted, 132 measured (2 drifted): **95 of 132 identical (72.0 %), files 368 of 440**, on the code
  of -197.  The level of an unread distribution of this kind, three times measured: 74.8, 76.6, 72.0.
  **NEW ORDINARY SILENT WRONGS: 4 = 3.0 per 100** (#8620 q{} and its own delimiter; #8621 `$INC{"M.pm"}` while
  M runs; #8622 a file `my` captured in a `use` line's arguments; #8623 prototypes in `eval 'package T; ...'`).
  Forecast, kind 3: 11 in 387 = 2.84 per 100 (1.42 - 5.09); the three draws read 1.6, 3.9, 3.0 -- NO FALL
  VISIBLE; "below 3" needs 100 more units with none or 158 with one.  Of the 37 failing: 24 listed, 9 new, 4
  open-key.  The 15 time-outs run alone: 1 passes (cold first loads, #7433).
- THREE distributions each: #8628 (a sub's stash element is a code ref, not its glob: core NEXT stops; listed as
  ns-live-stash-hashes) -> RE-LABELLED ORDINARY by me (the sample rule: a cause that breaks 2+ programs is
  fixed); imported prototypes the parse cannot read (import #7300); warnings PCL does not raise.
- Records: CLAUDE.md (CPAN-R4, `cpanrd`; trimmed for the limit: 39,949), the calendar (row `sample-cpanrd`;
  `fresh-draw-cpanr` done, digit f alone reserved), the cost row.  STATUS.md carries no per-sample numbers.
  OWED: `ns-live-stash-hashes` still says "met in no sample" -> corrected by the batch that fixes #8628.
- s556r2 told to rebase on this (the same tool files) before its MERGE-READY.

## 07:20 -- the fix batches of DRAW ROUND 1 cut and launched (five agents); CI of -199 green

- CI: the -199 push green; the records push `s556r1 merged` + briefs after it.  s556r1's worktree archived.
- THE CUT (one frame `s556/fix-frame-r1.md`: table first, the right layer, the existing mechanism, STOP a
  member whose honest fix is structural, CLOSE-WITH-ROWS, the bars on the final tip):
  | batch | agent | ids | generation | members |
  |---|---|---|---|---|
  | s556g | `a516bdd682eb20727` | 8750-8769 | v2-25700 | module loading: #8621 = #8650 (`$INC` while a file loads), #8654 (a required file without `package`), #8659 (a `use` inside a `use` line), #8629 if the same path |
  | s556h | `a82268badff028c23` | 8770-8789 | v2-25750 | which variable a `my` is: #8651 #8655 #8622 #8660; hard limit: no new walk / family / repair, else STOP for #7302 |
  | s556j | `a6a42952079cc717d` | 8790-8809 | v2-25800 | prototypes and words: #8652 #8623 #8656 #8657 #8658, #5701's three cells, a reading for #7300 |
  | s556k | `a1ffc2506f4c0be66` | 8810-8829 | v2-25850 | #8620 (`q{}` delimiter), #8653 (caller after set_subname), #8628 (a sub's stash element: design first), #8630 (untidy C3 death) |
  | s556t2 | `aa73112625c686595` | 8830-8849 | - | THE IMPORT-FACTS TABLE, step zero of #7300 (fact x how installed x where x found x cold / warm; the door map) |
- WHY POINT FIXES AND NOT THE STRUCTURAL BATCHES FIRST: the four lexical cases sit in FOUR different suffix
  families of #7302 (its plan: one family a batch), and the import cases need #7300's table, which did not
  exist -- so the ordinary bugs are fixed now through the existing records, each member with a STOP clause, the
  table is built beside them, and the structural batches (#7302 family 1, #7300 door 1) are cut when these
  merge and say which members had to stop.
- NEXT FREE id (mine): 8850.  IN FLIGHT (nine): s556g s556h s556j s556k s556t2, s556z (round), s556r2 (rebasing
  for its MERGE-READY), s556m (closing leg), s555ad m3 (quiet window).

## 07:23 -- s556r2 MERGED (`bba4765de`: rebased by me, the census sha in `tools/draw-forecast.pl` corrected to `b22b66125`): CPAN-D3 63 of 90 (70.0 %), SIX new ordinary silent wrongs, DESTROY 0 of 90

- **DRAW ROUND 1, KIND 4** (s556r2, Opus 5.6; 290,309 tokens, 220 calls, 14,095 s): 4,000 positions of CPAN-R3's
  walk, 2,434 candidates, 1,787 refused as xs-dep, 91 admitted (M 31 of the 60 wanted: M will not fill), 90
  measured: **63 of 90 identical (70.0 %), files 212 of 276** on the code of -197.  Twice measured for this kind:
  67.7, 70.0.  **NEW ORDINARY SILENT WRONGS: 6 = 6.7 per 100 (2.5 - 14.5)** (#8651 .. #8656; #8650 = #8621);
  kind 4 pooled: 10 in 183 = 5.5 (2.6 - 10.1): the plan's finish-line rate (< 3) NOT met, no fall visible.
  Of the 27 failing: 10 listed, 11 new, 4 open-key, 1 fixed-key (#8658: right on -199 by its reproducers), 1
  harness (#8664: the 256 MB limit at admission).
- **THE WALK** (`baselines/cpandc-walk.tsv`; 20 distributions): 14 reach perl's output, 12 of them after ONE
  cause; 6 stop where no small stand-in exists; 25 layers at depth 1, 5 at depth 2, none deeper; behind a first
  cause 4 distinct causes in 5 meetings, ONE new (#8655).  => the first cause is nearly always the only one: the
  census by first cause is a fair measure of what is left in a distribution.
- **THE DESTROY COUNT (the owner's decision 5): 0 of 90**, 0 in any walked layer; CPAN-D2 had 5: together 5 of
  183 (2.7 %).  13 of the 27 failing are unread behind their first cause.
- Where the failing statement stands (30 meetings): the distribution's own code 17, its dependency closure 12,
  core 1.  The road map of what kind 4 cannot reach: Moose 238, LWP::UserAgent 158, DateTime 137, DBI 97,
  DBD::SQLite 67 (candidates refused for them).
- LABELLED ordinary by me (met by real code): #490 (glob and quotes), #1457 (`pos` in `s///eg`), #5643
  (charnames at run time: two distributions).  TRIAGE now: 12 ordinary silent + 215 rare.
- Records: CLAUDE.md (CPAN-D3, `cpandc`; 39,99x after trims), the calendar row `sample-cpandc`, the cost row.
- **s556l** cut for #490 #1457 #5643 (brief `s556/s556l-prompt.md`, ids 8850-8869, v2-25900); #8666 (`use M
  -word`) goes to s556j, #3201 (`use lib $FindBin::Bin` at transpile time) to s556g, #2634 (`%{Foo::}`) to
  s556k -- by message.  NEXT FREE id (mine): 8870.

## 07:31 -- THE SESSION WAS KILLED: systemd-oomd took GNOME Shell (memory pressure); resumed 07:42 in a NEW conversation

- **What the journal says:** 07:31:18 `systemd-oomd`: "Killed .../org.gnome.Shell@ubuntu.service due to memory
  pressure for user@1000.service being 75.16% > 50.00% for > 20s with reclaim activity" -> the owner logged out, the
  terminal's scope stopped 07:31:31, the reviewing session and NINE agents with it.  No reboot (up since 12-26
  20:36).  The third time (s536, s550).  Peaks of the boot: `user@1000.service` 11.6 G + 3.9 G swap (of 4), the
  terminal's scope 8.3 G, `localsearch-3.service` (GNOME's file indexer) 8.9 G.
- **What it does NOT say: who held the memory.**  Read: at 07:27 the round logged 9 G available (load 11); only THREE
  bounded legs held slots at the kill (s556j-tabbase2, s556t2-full = cold-cache cells, board lane g), slots 4-6
  closed; 1,535 probe scopes had started in the six minutes before (five fix batches launched together at 07:20,
  each on its tables); three merge gates of the last hour ended AT the 4 G fence with 0.4 - 0.6 G of swap.  Not
  measured, so not named: (a) the sum of fenced legs and probes with a heap sized from the machine since -193
  (`-h16384` cores); (b) unfenced `prove` runs of the agents; (c) the indexer crawling `~/pcl-agent-scratch`
  (`index-recursive-directories ['$HOME']`; 7 G of page cache and slab five minutes after this login).
- **DONE about it (mine):** (1) `~/pcl-agent-scratch/s513/memwatch.pl` RUNS (background id `bhz4jmxpr`): every 3 s it
  reads MemAvailable, swap and the user service's pressure; a line every 30 s with the six largest processes in
  `s513/MEMWATCH.log` -- the record that was missing -- and it KILLS THE LARGEST SBCL when the pressure's full avg10
  is >= 25 twice running or MemAvailable < 700 MB (oomd acts at 50 for 20 s).  (2) `~/pcl-agent-scratch/.trackerignore`
  (the indexer skips a directory that holds one).  (3) The dead queue state cleared (`HEAVY.holder*`, tickets).
  (4) The resume frame's memory rules: ONE leg and ONE probe at a time per agent, a targeted `prove` of more than two
  files is a leg, a watchdog kill is re-queued once and REPORTED as a finding.
- **FOR THE OWNER (not done, theirs):** a user drop-in `ManagedOOMPreference=avoid` for
  `org.gnome.Shell@ubuntu.service`, so that oomd picks a leg and never the desktop; the indexer limited to the
  directories that are documents.
- **The state the agents left** (each kept a STOP file; the transcripts of the dead agents are readable:
  `~/pcl-agent-scratch/s556/review/transcript-tail.pl AGENT-ID [N|first]`): s556g one WIP commit; s556h a first draft
  uncommitted in `Pl/Parser2.pm`; s556j eight files uncommitted; s556k member 1 committed, member 2's commit running
  at the kill; s556l seven minutes old, nothing landed; s556t2 a WIP commit, its full run cut off; s556z board lanes
  f e d c b a done, g cut off, chain3 dead; **s556m's transcript ends 05:14 -- it was hung for two hours and I had not
  looked** (the hourly liveness check of the memory note was not made: #8453's family); s555ad m3 and s553q wait for
  the quiet window as before.
- **RESUMED IN PLACE, eight new Opus agents** (`s556/resume-after-kill.md`: the frame + a section each), in two waves
  a few minutes apart so that eight cold starts do not coincide: s556z s556k s556g s556m, then s556h s556j s556l
  s556t2.  Generations and id ranges unchanged.  NEXT FREE id (mine): 8870.
- The owner at 07:42: continue; the machine is ours alone, use all of it.  Read with the kill: all of it means up to
  the watchdog's line, not past it.

## 07:53 .. 07:59 -- THE HOLDER IS MEASURED: GNOME's file indexer `localsearch-3` (11.7 GB + 2.8 GB swap); stopped; eight batches resumed

- **The watchdog's first six minutes named it** (`s513/MEMWATCH.log`): 07:49 the indexer at 10.5 GB + 2.2 GB swap,
  07:50 MemAvailable 200 MB and swap 0, 07:53:50 the KERNEL's OOM killer took it (anon-rss 11,977,816 kB), systemd
  restarted it (`Restart=on-failure`), 89 seconds later 3.0 GB and rising 1.5 GB every 20 s.  No PCL leg ran in that
  time.  `localsearch status`: 3,116,176 files indexed, 596 recorded failures ("Crash/hang handling file" under
  `~/pcl-agent-scratch/s552/...`): it walks the scratch trees.  So the three candidates of the section above are
  struck for 07:53, and for 07:31 the indexer is the measured kind of holder (its service's peak then: 8.9 G), the
  legs are not.  s556z's agent saw the same in the log and reported it unasked.
- **DONE 07:55 (mine, reversible):** `systemctl --user stop localsearch-3.service` -- MemAvailable 11.2 GB at once;
  it starts again at the owner's next login.  `memwatch.pl` now also STOPS the service if it returns above 3 GB
  (stopped, not killed: a killed one is restarted at once); restarted as background id `bzm5c9zij`.
  The memory note and its index line say: check the indexer and start the watchdog at EVERY session start.
- **FOR THE OWNER (theirs; asked in the reply of 07:59):** the permanent setting -- the indexer limited to the
  directories that are documents (`gsettings set org.freedesktop.Tracker3.Miner.Files index-recursive-directories`),
  or a `MemoryMax` drop-in on `localsearch-3.service`; and `ManagedOOMPreference=avoid` for GNOME Shell.
  WHAT I DID NOT MEASURE: whether `.trackerignore` in `~/pcl-agent-scratch` alone keeps it small (the restarted
  process grew with the file already there, but it may have been finishing a queue made before).
- **RESUMED, eight Opus agents** (frame `s556/resume-after-kill.md`): 07:51 s556z (the round; lane g re-running),
  s556k, s556g, s556m; 07:58 s556h, s556j, s556l, s556t2 -- the four of the first wave were told the indexer fact by
  message, the four of the second in their launch.
- **CI of the last push (`a227c58bc`, records only): RED on ONE row** -- `Pl/t/local-glob-slot-01.t` row 15, the
  #7993 SCALING row s556c wrote for #8460: t(4N) 0.2563 s against 6 x t(N) + 0.02 = 0.2504 (ratio 6.67 on a linear
  program whose rounds cost more as N grows, #8461).  Not a regression of the tree.  **#8870 filed, s556c2
  launched** (test-only: N against 8N, bound 24, the base at `d342162df^` must fail the new row).  The pushes of
  07:5x and after are read with that row in mind until it merges.
- NEXT FREE id (mine): 8871.  IN FLIGHT (nine): s556g s556h s556j s556k s556l s556t2 s556m s556z s556c2; waiting
  for the quiet window: s555ad m3, s553q, the timing runs of s555ab and s555y.

## 08:00 .. 08:04 -- A SECOND HOLDER, AND THIS ONE IS OURS: one `pl2cl --xserver` per cell of the import-facts run (139 processes, 5.8 GB, +0.7 a second)

- Read at the first "waiting on its leg" notice (the queue and the watchdog's last line, as the rule says): MemAvailable
  5.3 GB falling, swap free 1.2 GB, 200 perl processes, sum of RSS 9.5 GB, the largest single process 208 MB -- so the
  watchdog's "six largest" line showed nothing.  Grouped by command: **139 `pl2cl --xserver --xsock
  /tmp/pcl-closed-set-xs-11237-.../s0-HASH.sock --xowner 11237`** of s556t2-full, 45 - 55 MB each, parent = the user
  systemd, the oldest 196 s, the newest 0 s: the closed-set tooling keeps one transpile server per cache directory,
  owned by the WHOLE RUN, and this table gives every cell a cache directory of its own.
- **It ran 07:28:20 .. 07:31 in the dead agent's leg too** (about 130 servers = 5.8 GB at that rate), beside the
  indexer's 8.9 G: the kill of 07:31 has TWO measured kinds of holder, one the desktop's and one ours.
- DONE: TERM to every such server older than 25 s (151; MemAvailable 4.5 -> 9.0 GB).  That pattern matched s556m's
  servers too (about 24, bounded): s556m told to judge leg r3's cells of 08:01 - 08:03 and re-run what a dead server
  can have moved.  s556t2 told: the run is VOID, stop the leg, fix the tool (a cell's server ends with the cell; a
  test row that N cells leave a bounded number of servers), a 60-cell trial with the count before the full run, and
  ONE probe whether ordinary `pcl` runs with N cache directories leave servers behind (then it is a product task).
- `memwatch.pl` (restarted, id `b8rujog3l`): under pressure it now FIRST sends TERM to the `pl2cl --xserver`
  processes when there are 30 or more, and writes that the table runs of that minute are void.
- WHAT THE WATCHDOG'S LINE MISSED: many small processes.  Owed (small, mine): a line with the SUM by command.

## 08:04 -- s556c2 MERGED (`ff2815ada`, test + DECIDED only; no gate of mine: the file itself 32 rows PASS on main): the #7993 scaling row is N against 8N, bound 24

- s556c2 (Opus 5.6; 91,154 tokens, 11 calls, 314 s): N = 250 against 8N, `t(8N) <= 24 x t(N) + 0.02 s`.  Read with the
  row's program on a loaded box: the tree, ten runs, 7.96 to 9.43; the base `d342162df^` 59.5 / 60.0 / 62.7 (it FAILS
  the row; the values row passes there).  N = 250 because the growing body needs 42 s at 500 and 9 s at 250.  The
  file's time unchanged (4.1 - 4.7 s -> 4.2 - 4.5 s).  NOT run on a CI machine: the push's run is the reading.
- My read: the diff whole (comment, N, the factor, the names); `prove Pl/t/local-glob-slot-01.t
  Pl/t/license-tag-01.t` on main through `probe.sh`: PASS.  #8870 closed.  Cherry-picked (main had one notes commit
  more); its worktree is removed below.

## 08:09 -- THE ROUND'S BOARD FOUND AN ORDINARY LOUD REGRESSION ON MAIN (#8690, since -178); my probe; s556n launched

- s556z (interim, by message): Algorithm-Diff `t/oo.t` 969 ok -> 0.  `sub f { my ($opt) = @_; for ($opt->{k}) {...} }`
  called without the argument dies "Can't use an undefined value as a HASH reference"; `map` / `grep` over the
  element and `my $o = shift` the same.  Right on -173 .. -177, dies from -178 (s555w, #7070: the lost store was
  made to die) to the tip.  Twenty-one merges late: the case for the review's change "a net under CPAN code that
  reports sooner than the round".
- MY PROBE (`scratchpad/p8690/a.pl`, six subs): main dies on all six; perl VIVIFIES the parameter (`ref $o` is HASH
  after the loop, `$_++ for $o->{n}` leaves 1, two aliased items written leave both keys) -- so the task's cheaper
  idea (a fresh container that is dropped) is wrong, and before -178 the three writing shapes were SILENT wrongs.
- **s556n** launched (`a0a1a2be1b1d26d28`, brief `s556/s556n-prompt.md`, ids 8871-8889, v2-25950): the verdict
  asks the lowering's own predicate (one resolver), a 40-line table with the read-only cases that must stay raw, the
  count of subs moved from raw to boxed (STOP if hundreds), oo.t back at 969.
- NEXT FREE id (mine): 8890.  IN FLIGHT (nine): s556g h j k l t2 m z n.

## 08:12 -- the same leak in the operator matrix's leg: 86 servers, 4.7 GB (I had called it bounded at 24)

- Read at s556k's waiting notice: 112 perl processes, 5.3 GB; 86 of them `pl2cl --xserver` of s556m-r3 (owner the
  leg's runner, the oldest 662 s; 24 at 08:01): one per operator, none ends before the run.  MemAvailable 5.4 GB.
- s556t2 has cured its own table (`ClosedSet.pm` `$NO_SERVER`, commit `02edeca00` in its tree; a 60-cell trial with
  0 servers; its full run restarted 08:05).  s556m told: end the finished operators' servers now if a dead idle
  server is harmless, and fix the tool (a server ends with its operator; a test row; the peak count in the report),
  shaped so that its hunk and s556t2's merge without a conflict.
- So "the closed-set tooling keeps a transpile server per cache key for the whole run" is ONE defect with two
  tables on it; the standing tables of `run-all` (the round runs them now) have a small fixed number of keys.

## 08:14 -- the server leak has TWO halves, both cured in the batches' trees; plain `pcl` does not leak

- s556t2 (by message): (1) its own -- a cell with a cache directory of its own now runs without a server (trial of 60
  cells: 0; the full run restarted from nothing at 08:06, the 08:01 table discarded); (2) SHARED -- every
  `run_batched` call of `ClosedSet.pm` started its servers with the WHOLE PROGRAM as owner, so a script that calls
  it many times kept the servers of every finished call: on its branch each call ends its own.  Plain `pcl` run 4
  times with 4 cache directories leaves no server (one starts only under `PCL_XSERVER`): NO product task.
- s556m (interim): 88 idle servers of finished operators ended, the 8 in use kept, the leg goes on; its fix is in
  `op-matrix.pl` alone (each group in a process of its own) + a test row.  MemAvailable 9.7 GB at 08:13.
- AT THE MERGES: s556t2's `ClosedSet.pm` hunk is the cure for every caller; s556m's own-process groups stay (no
  conflict by file).  Whichever merges second is re-run on the merged tree for its server count.

## 08:20 .. 08:53 -- CI green twice; the indexer CAME BACK and the watchdog stopped it; nine batches in their bars

- CI: the pushes `fa..` (the holder measured) and `ff2815ada` (s556c2) both GREEN -- the scaling row N against 8N
  passed on a CI machine.  `--done ci-read` is owed at the next records commit with a merge.
- **08:50:41 `STOP localsearch-3.service: pid 757573 holds 3074 MB`** (`MEMWATCH.log`): something started the indexer
  again after my stop of 07:55 and it reached 3 GB within about a minute -- WITH `~/pcl-agent-scratch/.trackerignore`
  in place, so that file alone does not hold it down (measured now).  The watchdog's rule did what it was written
  for; MemAvailable did not fall under 8 GB.  For the owner's decision: the indexer needs a real limit.
- s556m (interim): its check leg -- no cell of the seven operators in flight at my TERM of 08:01 moved; peak 8
  servers with the fix; everything committed, the inverse of the server row and the bars running.
- s556z (interim): companion on the edited baselines quick 182 OK / 57 XDIFF / 234 DIFF, full 183 / 57 / 238; board
  records drafted; `cpand` running, the parse comparer and six samples behind it.
- s556k: five members committed, CLOSE-WITH-ROWS leg (two timeouts = programs that now run past their old failure:
  to be keyed).  s556l: commits and records written, the bars owed.  s556g h j n t2: in tables / bars.
- Six slots full, three legs waiting, load 12 of 16, 8.7 GB available: the processors are the limit, not memory.

## 09:05 -- s556m MERGED (`12fc49d65`, tools + baselines + docs; no gate: nothing under `Pl/`, `cl/`, `lib/`): THE OPERATOR MATRIX WHOLE -- 238 operators, 99,563 cells, 92.5 % identical or ruled, none without a key

- s556m (Opus 5.6, resumed after the kill; 267,238 tokens, 53 calls, 3,713 s for the resume): identical 85,663 of
  the 98,987 cells perl accepts (86.5 %), identical or ruled 91,595 (92.5 %), on an open task or a `ROW:` 7,392, 138
  operators with nothing left.  77 causes; 45 new beside the study's five: **1 ordinary (#8587, fixed as -198), 44
  rare** -- a rare cause is a `ROW:slug` line with its reproducer in `op-matrix-keys.tsv`, never a task (plan 1c (3);
  `ClosedSet::key_problems` checks a ROW key has its line).  THE FORECAST of study 4 HELD for all causes (50 against
  about 60, 19 - 140) and read far below its middle for ordinary ones (2 against about 12, 0 - 67).  Top of the
  list by cells: ns-strict-refs 4,715, #8538 1,733, #2463 899, #5813 882, a ROW (open with a mode perl does not
  know) 690, ns-integers-unbounded 689.
- Re-run on -199: 78 operators (file / handle, bare word or number as a handle): 22 cells became right, none wrong.
  My TERM of 08:01: a dead server cannot make a wrong cell in a batch (the client falls back to an ordinary
  transpile; a batch that loses cells is asked again); the seven operators in flight re-run all the same, 0 moved.
  Its cure of its own leak: each group of operators is a process (the servers end with it); the test row fails with
  the groups in one process (8 alive against a limit of 4).
- MY READ: the `ClosedSet.pm` and `run-all` hunks whole (`rm_tree`, the ROW key, a table joins by its causes file);
  the leg `fable-pre-m` on its rebased tip: `tools/t/op-matrix.t` 27, `closed-set.t` 80, license, hardcoded paths,
  verdict register 116, executable: 267 rows PASS, 263 s.  #8539 closed.
- **ONE NOTE OF ITS REPORT WAS A LIVE ORDINARY SILENT WRONG: #5760** (`utime` of a missing file is true: the touch
  idiom `utime(undef, undef, $f) or open ...` never makes the file; filed rare in s543).  My probe
  (`scratchpad/pm/a.pl`, eight lines, six differ on main).  RE-LABELLED ordinary by the precedent of #8587;
  **s556o launched** (`ab52c25c384f8d815`, brief `s556/s556o-prompt.md`, ids 8890-8899, v2-26000; the siblings
  `chmod` `chown` `unlink` `kill` in its table).  TRIAGE: 15 ordinary silent.
- OWED: the steering total of TWELVE tables (the agent's sum is 23,349; the whole run on merged main is leg
  `fable-closed-m`), then CLAUDE.md / REFERENCE; s556t2 rebases its `ClosedSet.pm` hunk over this merge.
- NEXT FREE id (mine): 8900.  IN FLIGHT (nine): s556g h j k l t2 z n o.

## 09:18 .. 09:22 -- the liveness check caught s556g HUNG (a Bash call that never came back, 21 minutes); stopped and resumed

- The check (transcript age per agent, at every notice since the kill): s556g 1,115 s with NO leg running or queued
  -- its `s556g-rows` had ended rc=0 at 09:00:08.  Its last step, 08:59:40: a probe of IPC-Run3-Shell's
  `t/00_smoke.t` through `probe.sh ... | tail -20`; at 09:20 no process of it lived and no result had reached the
  agent.  The same shape as s555's four lost hours and s556m's two of this morning.  A message alone waits for "its
  next tool round", which never comes: `TaskStop`, then the message (it resumed at once).  Told: the call is NOT RUN,
  a test that starts a shell child writes to files and not into a pipe, rebase before the final bars.
- THREE hung calls in two sessions, each a probe whose child outlives the pipe or the timeout.  Owed (a task, mine):
  `probe.sh` gives the command its own stdout / stderr FILE and prints its tail itself, so that no agent pipe hangs
  on an orphan -- filed as #8900.
- The others at 09:18: s556z waits on `cpand` (since 08:55), s556o / s556l / s556k each wait for a slot, the rest
  moved within a minute.  CI of the s556m push: in progress.

## 09:36 -- the twelve closed-set tables run WHOLE on merged main: `N of 23526`, NEW 0 everywhere; CLAUDE.md and REFERENCE say twelve

- Leg `fable-closed-m` (1,400 s at `--jobs 4`, rc=0; tree `f6eb6d5e`, code `ff2815ad`, v2-25650): NEW 0 in all
  twelve.  Identical of the cells perl accepts, from the `-final.tsv` files: barewords 2,848 of 3,241, builtins
  3,732 of 4,058, decl-sites 734 of 765, hash-readers 804 of 900, list-items 620 of 621, local 743 of 1,087,
  op-alias 937 of 1,640, op-matrix 5,854 of 6,920, overload 1,334 of 1,561, places 1,297 of 1,405, proto-args 517
  of 576, tap 725 of 752 = 20,145 of 23,526 identical (the steering N also counts the ruled cells: my log kept
  only the last 30 lines of the run and lost that line -- the round's own whole run is the recorded one).
- THE DENOMINATOR: 23,526, not the agent's sum 23,349 -- `places` has 1,405 cells since s556b (-194), 177 more than
  the 14,789 of CLAUDE.md counted.  Corrected in both files with the parts named.
- `places`: FIXED 4 (`#7095 name=^(substr|vec)$: 11 -> 7`): the cause row leaves or narrows BY EDIT -- goes to the
  rows leg after the round, with the other fixed-but-open tasks of -199.
- 13 transpile servers alive just after the run (the standing tables' fixed keys); 1 a minute later.

## 10:01 -- THE OWNER: no more subtasks are started in this session

- Read as: no new agent is launched from now until the session ends.  The NINE that run go on to their reports and
  are merged as they come (s556g h j k l t2 z n o); a hung one is still stopped and resumed (that is the same batch).
- NOT launched this session, each left for the next with its state: the ROWS leg after the round (the tasks fixed
  by -199 that stay open until their rows are read: #1436 #5400 #5814 #495 #7264 #7443 #6628 #6629; the `places`
  row of #7095), the structural batches (#7302 family 1, #7300 door 1 -- cut when the fix batches say which members
  stopped), #8900 (`probe.sh` owns its output), and the QUIET WINDOW's agents (s555ad member 3's cost table, s553q's
  soak and bench, the timing runs of s555ab and s555y).

## 11:11 -- s556l MERGED = MAIN-READY-200 `798a61139` (v2-25650, no bump: nothing under `Pl/`); #490 #1457 #5643 closed

- Report at 10:20 (TRAIN-READY `94651d3da`, nine commits).  MY PROBE (`scratchpad/p200/a.pl`, 19 lines: glob's
  quotes / backslash / braces / no match, `pos()` inside a replacement and after it, the three charnames functions,
  `utf8::encode` in list context): perl -> main differs on 2 3 4 7 11 12 and DIES at 15 (`charnames::viacode is not
  supported`) -> the tree IDENTICAL.  Diff read: `%p-glob--split-words` is csh_glob's splitter (an unclosed quote
  ends the splitting with the whole text, as perl's); `%p-subst-apply` takes the box whose `pos` a run replacement
  reads (NIL for `/r`); `pl-encode` answers the empty list.
- MERGE GATE (leg `fable-gate200`, 10:39 .. 11:08, rc=0): **387 files / 13,833 rows `Result: PASS`**; **ROSETTA 630
  of 650** (627: the three rows s556l took out are identical); **EVERYDAY 116 of 122** twice.  The sweep is the
  batch's own, before its rebase: TOTAL 18,863 (main 18,861 + `pos.t` 4 and 20), 0 new, drops = census.
- `uni/fold.t` runs to its end: 928 / 232 -> 15,198 / 3,264 (registered at 400 s; shortfall 18,072 -> 770, UNREDUCED
  #1036).  The 3,032 newly failing rows are #1036's (case folding), visible now -- "a fix that makes values real".
  The round (s556z) was told to keep s556l's lines for these files when it rebases its -197 records.
- Closed with `close-task.pl --rows-ok`: the tool refused because the HISTORY COMMENT lines of four baselines name
  the ids; no data row is keyed on them (read).  One row of `cpandc` keyed #8666 still says "#5643 stands behind":
  true no longer -- its text is corrected when CXC-Types-Astro-Coords is next run (the batch did not run it).
- Filed by the batch: #8850 (`pos *glob`, rare).  Cost flags added to REFERENCE (one `pos` write per match of a run
  replacement; the first charnames look-up reads `unicore/Name.pl`).
- TRIAGE after the closes: 1,156 open, ORDINARY silent wrongs 17 (15 this morning: the fix batches filed what they
  found; read which at the hand-over).
- IN FLIGHT (eight): s556g h j k t2 z n o.  NEXT MERGE = -201.  Worktree of s556l archived and removed.

## 11:21 -- s556n (#8690) reported; ROUTE ACCEPTED, sent back for ONE revision (the fast path costs 8-13 % on `for @{$self->{list}}`)

- Report 11:27: TRAIN-READY `21d44e106`, v2-25950, one commit, `Pl/**` untouched.  It did NOT add the brief's veto:
  six single-level accessors (`p-gethash-deref-box`, `p-aref-deref-box`, the two `-argbox`, `p-ensure-hashref`,
  `p-ensure-arrayref`) get a compiler macro that vivifies a raw `$` variable through its place -- #1241's rule for a
  chain root, one level down.  RULED: accepted (push / splice / shift died the same way: the loop forms were never the
  boundary; raw -> boxed 0 subs).
- MY PROBE (`s556/review/p201/a.pl`, 16 subs, each with undef and with a container): main differs on 12 lines (9
  deaths), the tree on 3 -- `exists`, `delete` and a plain read leave the parameter undef where perl leaves {}
  (as on main; rare).  The commit title claims exists / delete: text to be corrected, the residue FILED by the batch.
- MY TIMING (`p201/b.pl`, 1,500,000 calls, CPU s, three rounds main / tree): `sum` 0.92 / 1.04, 0.88 / 0.98, 0.84 /
  0.91; `bump` 0.86 / 0.91, 0.79 / 0.87, 0.78 / 0.81; push and exists in the noise.  The expansion tests `p-box-p`,
  calls a function and stores the value back for EVERY raw slot that holds a reference.  Revision asked: one test
  (nil or undef), the call and the store only on that arm; then the timing, the 320-access compile case (+57 % as
  reported) and the targeted bars again.
- CI of the -200 push: in progress at 11:30.

## 11:48 -- s556h MERGED = MAIN-READY-201 `d8fe81f4f` (v2-25750): which variable a `my` is; #8651 #8655 #8622 #8660 closed

- Report 11:15 (TRAIN-READY `fa326cdb9`, one commit, `Pl/Parser2.pm` about 160 lines, no new scope walk / suffix
  family / repair pass: the re-read rename of #4642 asked of compound heads through the Binder; `_with_embedded_mys`
  shared by a plain statement and a `local`; a `use` / `no` line counted as a BEGIN block; a segment container's
  cell published to the evals that see it).
- MY PROBE (`scratchpad/p202/a.pl`, 18 shapes): main REFUSES the file (`file lexical 'seen' captured by sub bump`);
  with the two refused lines out, main is silently wrong on EIGHT lines (a head `my` re-reading its outer namesake in
  while / elsif / C-style for / foreach list / a parenthesised match; one cell for every execution under `local`,
  a foreach list, an `our` initialiser, a closure maker).  The tree: identical to perl (my line 6 was a `my` in a
  statement modifier, undefined in perl: not counted).
- MERGE GATE (leg `fable-gate201`, 11:26 .. 11:47): 387 files / 13,841 rows, **386 files pass and ONE fails:
  `review-calendar-01.t` -- `sample-pwcb` at 8 of 4 merges with no grace** (the fresh draw of this session; the round
  in flight has it queued).  A records guard, no code: the row got its s556 grace (commit `f0b1643d0`) and the two
  guards pass.  The full gate was NOT run a second time for it.  ROSETTA 630 of 650; EVERYDAY 116 of 122 twice.
- Sweep: the batch's own, before its rebase over s556l (18,861 against 18,861, clean); main's number with both is
  18,863 BY ADDITION -- the first sweep on a tree that holds s556l AND s556h is the next parser batch's (g / j / k
  were told to sweep their rebased tips for exactly that reason).
- Filed by the batch at my asking (its six leftovers were unfiled): #8770, #8771, #8772, a note on #7429.  #8772 I
  probed (`scratchpad/p203`): `while (my $j = 2 - $n) { $j++ }` and `while (my $left = $n - 1) { $left *= 2 }`
  DIE (`Modification of a read-only value`) on main before and after; seven neighbours (shift, a concatenation, a
  comparison around the `my`, index, until, an `if` head, a list) are right.  LOUD and tidy; labelled rare -- a
  CANDIDATE for "ordinary" at the hand-over (a countdown loop is not exotic).
- s556o (#5760 utime) reported 11:38, TRAIN-READY `5eb1c2650` on s556h's tip.  MY PROBE (`scratchpad/p204/a.pl`, 18
  lines): main differs on 8 and dies under autodie; the tree identical but the listed ns-autodie file scope.  Two
  lines right on main are wrong on its tree (`do { undef }`, `scalar(undef)` as a time: epoch, not now), listed by
  it as `ns-utime-own-undef` -- accepted as rare.  NEXT: -202 = s556o.
- CLOCK: the times I wrote in the two sections before this one were about fifteen minutes ahead (written from
  memory); this section's are read from `date` and the logs.

## 12:14 -- s556o MERGED = MAIN-READY-202 `85d8e83c2` (v2-26000): `utime` answers the files it changed (#5760 closed)

- MERGE GATE (leg `fable-gate202`, 11:50 .. 12:13, rc=0): **387 files / 13,844 rows `Result: PASS`**; ROSETTA 630 of
  650; EVERYDAY 116 of 122 twice.  Probe and the two accepted rare regressions: the section before this one.
- The batch's sweep (18,863, GATE clean) ran on a tip that holds s556l, BEFORE s556h: main's 18,863 is still not
  measured on one tree with all three.
- `p-utime` is a MACRO now: which undef is perl's own is read from the operand's FORM (`%p-utime-time-form`, after
  `%p-open-name-form`'s precedent for `open`); `\&CORE::utime` goes through `%p-utime-call`.  New entry
  `ns-utime-own-undef` (seven spellings of "perl's own undef" that arrive as a value: epoch where perl says now).
- OWED TO THE ROWS LEG (next session; from s556o's `builtins` run): FIXED #5814 2 -> 1, #5400 2 -> 1; from my
  whole run: `places` #7095 11 -> 7.
- A SLIP OF MINE at the launch of this gate: the command line held `heavy.sh LABEL leg <the gate script> 202` once
  before the right one -- the SCRIPT in the log's position.  It was still waiting for a slot when I saw it; stopped
  (TaskStop), the script intact (2,894 bytes, a copy kept as `merge-gate.sh.keep`).  `heavy.sh` would have opened
  the script for writing.  Worth one line in #8900: `heavy.sh` refuses a LOG that exists and is executable.
- TRIAGE: 13 ORDINARY silent wrongs open (17 before -201 and -202; CLAUDE.md said 11, of the session's start).
- IN FLIGHT (six): s556g j k t2 z n.  NEXT MERGE = -203.  The push of -202 waits for CI of -201.

## 13:10 -- s556g MERGED = MAIN-READY-203 `356406593` (v2-25700): module loading and the compile phase; six tasks closed

- Report 12:33 (TRAIN-READY `356406593`, one squashed commit on a main that holds l, h, o).  Members #8621 (= #8650)
  #8654 #8659 #8629 #3201.  New `Pl/IncDirs.pm` reads a `use lib` / `BEGIN { unshift @INC }` list made of text,
  `__FILE__`, `$0`, and variables / calls that carry a FACT (`:pcl_script_dir`, `:pcl_compile_time`) in the module's
  overlay (`lib/PCL/Facts/{FindBin,Cwd,File/Basename,File/Spec,File/Spec/Functions}.pm`): rule 9a read -- no module
  is named under `Pl/` or `cl/`.
- MY PROBE (`scratchpad/p205/t1`: a program in `bin/`, modules under `lib/`, `t/lib/`, `inc/`; nine lines: circular
  `use`, `%INC` mid-load, a `(&@)` import found through `use lib dirname(__FILE__) . ...`, a package-less
  `require` from package Other, an `eval` / `do` emptied by its `use` lines, `require`'s value): main DROPS a
  statement (the block prototype is never found) and says `%INC` lacks the loading module; the tree identical to
  perl cold AND warm (perl's "used only once" warning aside).
- MERGE GATE (leg `fable-gate203`, 12:41 .. 13:09, rc=0): **388 files / 13,857 rows `Result: PASS`** -- the FIRST
  whole green gate of this batch (its own failed one row, `gate-cost-01.t`, before a late fix).  ROSETTA 629 on the
  first, cold run (recorded) and 630 on the second (its record refused: the first run's row made the tree dirty --
  the script's old behaviour; the history holds 629 for this sha, the warm number is 630).  EVERYDAY 116 twice.
- Sweep: the batch's own on a tip holding s556h (18,863, clean).  s556k's sweep on a tip holding g, h, l, o: 18,862
  with one row out by edit (below): the FIRST sweep of the combined tree, clean.
- Unread by design (six `use lib` shapes: a user sub, a BEGIN variable, `%ENV`, a conditional, a module asking for
  the script directory, `d_binshadow`): 12 of the 18 differing runs of its table; `ns-use-list-before-load` new.
- CLAUDE.md / REFERENCE corrected (found by s556k): `emission-ab.pl --ref <base> lib/**/*.pm` -- `--list` takes a
  FILE of names, so the old line read the first module as the list.
- TRIAGE: 10 ORDINARY silent wrongs open.  CI of -202: green (read 12:50).
- NEXT: -204 = s556k (reported 12:55, TRAIN-READY `f8c7afba0`; MY PROBE `scratchpad/p206`, 18 lines: main wrong on
  3 (`q{a\}b}` keeps the backslash) and dies at a stash element; the tree differs on two stash internals of perl
  -- a glob made by the mention of `Foo::i()`, the method cache's entry after `delete` -- under
  ns-live-stash-hashes).  Then -205 = s556n once the cold-compile leg `fable-cc` has answered.

## 13:30 -- s556k MERGED = MAIN-READY-204 `105b9b3ca` (v2-25850); THE OWNER ENDS THE SESSION; four batches stopped

- s556k: MERGE GATE (leg `fable-gate204`, 13:10 .. 13:27, rc=0): **388 files / 13,865 rows `Result: PASS`**; ROSETTA
  630 of 650 (recorded); EVERYDAY 116 of 122 twice.  Its sweep ran on the tip that holds l + h + o + g: 18,862, GATE
  clean (`sub.t` row 61 out by edit: perl's own TODO failure, passed before on a wrong answer).  Six tasks closed
  (#8620 #8653 #8628 #7821 #2634 #8630); it filed #8810 #8811 #8812.  Cost flag added (a stash element's read).
- THE OWNER, about 13:20: end the session.  Told the four agents in flight to stop with a STOP file: s556j (NOT READY,
  `3e96391ca`), s556t2 (NOT READY, `ba2f7c221`), s556n (TRAIN-READY `aee0c8ead`, accepted, to merge as -205), s556z
  (the round; it let its second sample end).  The gate of -204 was already running and was let end, so that main is
  not left with an ungated merge.
- THE COLD-COMPILE LEG for s556n (`review/cc/run.log`): round 1 is clean (six programs, no consistent direction:
  +9 % .. -27 %); ROUND 2 IS VOID -- I moved main (the base tree) to s556k and the agent rebased the other tree
  while it ran (Getopt-Long's output even differs).  A comparison leg takes its trees by SHA in worktrees of its
  own, never the live checkouts: the lesson.
- CI of -203: GREEN (read 13:30, at the push of -204).  The CI run of the -204 push is the next session`s to read.
- TRIAGE at the end: 6 ORDINARY silent wrongs open.  Hand-over: `resume-after-stop.md` (this directory).

## 14:00 -- AFTER THE END, on the owner's word: the scratch directory is excluded from the file indexer; #233 is owed in s557's first message

- The owner (about 13:45): exclude the directory; tell them about the sub frames next session.
- `gsettings` key `org.freedesktop.Tracker3.Miner.Files ignored-directories` now ends in `'pcl-agent-scratch'`.  An
  ABSOLUTE path there is refused by this version (the journal says so): removed again.
- The exclusion ALONE did not hold: started twice with it, the indexer passed 3 GB in 37 s and in 90 s (the watchdog
  stopped it both times) -- its database was 12 GB, 3,116,176 files, nearly all ours.  `localsearch reset -s` erased
  the database (a cache: it rebuilds).  Fresh crawl: 155 -> 342 MB in the first two and a half minutes, 305 MB and
  42,586 files at three and a half, database 89 MB.
- The empty `~/pcl-agent-scratch/.trackerignore` of the morning stays (harmless; it was not sufficient either).
