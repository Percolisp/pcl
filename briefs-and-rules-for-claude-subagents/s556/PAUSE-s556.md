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
