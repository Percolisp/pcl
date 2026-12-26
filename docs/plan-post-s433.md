# Plan after s433 (Fable, s433, 2026-08-22) — THE LIVE QUEUE after the s431/s432 review

*Supersedes `docs/plan-post-s430.md` §1 as the Opus queue (its §2 Fable
queue, §3 recipes and §4 USER decisions still stand — copy recipes from
there, do not re-derive).  Written at the end of s433, the session that
ruled the s431 flip re-census and the s432 #456 half (a)
(`docs/fable-answers-s433.md`).  Read CLAUDE.md's lookup order first
(DECIDED.md → not-supported.md → runbook → probe), then this.*

## 0. Where the project is (measured s433)

* main `a5e1609`, generation **v2-177**; cold gate **160 files / 5705 rows**
  (only the 13 pclxs xs rows fail — `~/pclxs` is at abi 8, the pin says 6;
  user-deferred, ignore); full sweep **TOTAL 18366, GATE clean, drops 5 =
  census**; drop census **27 files / 82 drops**, all 82 classified and PRICED
  (`docs/drop-census-s431-flip-gate.md`): exempt 39 / registered 7 /
  deliberate 1 / indirect object 4 / gap 31, every gap owned.
* **The flip has a SHAPE now (RULED s433, fable-answers-s433 §A.1): a
  perl-shaped, trappable RUN-TIME die at the drop site, one shape for every
  drop in every mode, no classifier.**  Its unit is the statement, not the
  file — so the 5300/3022/441-row prices of the transpile shape do not
  apply, the module-mode increment is dissolved (a module with a drop still
  loads), and the flip no longer waits for the 31 gaps.  It waits only for
  the two instruments (#467, #462) that let its price be measured.
* **#456 half (b) is RULED as perl's PHASE model across sections** (§A.4 of
  the answers doc; #469 is the general shape): compile-phase forms of every
  section before run-phase forms of any section.  The "hoist one
  definition" sketch is unsafe (symbol-macro cells).
* Release: the push week is **2026-08-24 (USER executes: force-push main,
  keep `snapshot-2026-05`)** → first CI run (`.github/workflows/ci.yml`, the
  #282 container half) → the **v0.1 tag, DECOUPLED from the flip** (DECIDED
  s425: tag after the first green CI run).  The flip is v0.2's headline.
  Nothing in Q1–Q3 is a precondition of the push or the tag.

## 1. Opus queue, in order

**s545 (2026-12-02), THE QUEUE RE-ORDERED BY THE METHOD REVIEW (the USER`s ruling: `docs/DECIDED.md` `## s545`; the reasons: `docs/method-review-s545.md`) -- this block is the live order; the blocks below are history where they differ.**  THE MAIN LOOP is a sample of a KIND of real program: the rule of the draw fixed first, ONE confined run, the census (silent first), fix what breaks two or more programs, list the rare, a fresh draw as the check.

1. **Weekly Challenge half A, its causes** -- in flight: **s545b** (#4282 a first run prints its plan twice, #5881 `use Test2::V0`, #5882) and **s545c** (#5884 #5888 #5886 #5887 #5889 #5890, #5885 port-or-list).  Bar: `PWC-A` 386 of 472 BEFORE -> AFTER.
2. **The next kind: scripts that refer to INPUT** (s545d, to brief): half A`s candidates the word filter refused for `@ARGV` / STDIN / `<>` (about 2,000), run with no arguments and an empty STDIN, admitted by the same determinism rule; a corpus descriptor beside `pwc`, one run, the census.  Then a harness that FEEDS input (fixed arguments, a STDIN file, a scratch directory) is its second step.
3. **A random sample of pure-Perl CPAN distributions` own tests** (the board is hand-picked and has stopped finding things): the draw rule, the dependency set for perl`s side, `skipped because perl itself fails`, confined; read PerlOnJava`s tester first (the review`s section 6).
4. Module SYNOPSIS programs of the most-depended-on modules; one-liners and the command-line switches.
5. **Run programs the way a user does**: a FIRST-RUN variant of every corpus instrument (cold script cache, through `pcl`); #4904 and #5880 (the cache`s temp file) ride with it.
6. **Regressions before main**: companion `--all --quick` at every CODE merge (the USER to confirm: decision 4); a round is owed for -129 .. -131 and whatever s545b / s545c merge.
7. ON DEMAND ONLY, where a sample shows the family: the reads against perl`s source #5801 #5802 (it also reads the 88 rows still keyed #1664) #5803 #5804.  #5807 (the README proposal) takes any free slot and carries the contract sentence.
8. The next look from above: about s547-s548 -- its first question is whether kinds 2 and 3 converged like the first two.

**s545 (2026-12-01 evening), ADDED to the s544 queue below by the USER`s answers (`docs/DECIDED.md` `## s545`):** (a) **`use bytes`: `length` + `substr` IN** (#5642, ordinary) -- a member of the next fix batch; (b) **declared references by an early rewrite** (#332: `my \X` desugared to `\my X` at the declaration + the list arm of `\my(...) = LIST`; 193 rows of `op/decl-refs.t`) -- a small member for the next parser slot; (c) OWED by the reviewing session after the round merges: #3670 and #1664 listed not supported, their 772 rows re-keyed, both closed; (d) from now on a rare finding is one listed entry per family, a task only for ordinary code or a regression.  Both stopped batches were resumed 18:1x (`briefs-and-rules-for-claude-subagents/s545/resume-1201c.md`).

**s544 (2026-12-01): THE QUEUE AS THE USER LEFT IT AT THE SESSION'S END -- newest block; everything below it is history.**  In order, two batches at a time (the default):

1. **Resume what was stopped on order** (`briefs-and-rules-for-claude-subagents/s544/resume-after-stop.md`): THE ROUND s543ah (its board half is done: no NEW row; the companion and the baselines are owed) and **s544c, THE FRESH SAMPLE** (1,000 Perl Weekly Challenge programs, run ONCE: `PWC-A: N of 1000`; `docs/rosetta-plan.md` step 5).
2. **The fix batch the fresh sample's cause table picks** (causes by programs broken, largest first), beside the ordinary list (`tools/task-triage.pl --list in-silent-ordinary`).
3. **The reads against perl's own source, queued by the USER (2026-12-01)** -- each a closed-set matrix first (`tools/closed-set/`, `docs/closed-set-reads-s543.md`), then ONE rule where perl has one:
   - **#5801** an aggregate ELEMENT as a value or a cell (the area of the ordinary silent wrong #5830) -- FIRST;
   - **#5802** globs and filehandles: what an assignment to `*NAME` carries, what a value in a handle position means (the area of the ordinary silent wrong #5797; 38 open cells) -- SECOND;
   - **#5803** the context of a block and of an operand (`wantarray` in an eval block, `||` on its left operand; 33 open cells; rule 8's VOID_CTX item comes first);
   - **#5804** what each builtin answers on failure, on empty input and in each context (82 open cells; a table read from perl's pp_ functions);
   - **#5805** a GATE, not a read: after the fresh sample, the string eval's compile scope and signals get a read only if real programs meet them, else they are listed as `local` was.
   Already at zero, so NOT queued: a word as a call or a string (the class table and s543aa closed its cells).  Not candidates: `DESTROY` timing and the close of a dropped filehandle (they rest on reference counts).
4. **#5807 the README rewrite** -- an Opus subtask, any free slot (no heavy leg but its final gate): plain language, brought up to date, delivered as a PROPOSAL the USER reads before it replaces `README.md`.

**s437 (Fable review of s434–s436, `docs/fable-answers-s437.md`): Q1, Q2 and Q3 are DONE and APPROVED.  The next Opus session OPENS with the census instruments — #473 (cpan `.t` population, program mode), #472 (`PCL_DROP_LOG` side channel + the sweep's `child-drops` line, measure first) and s434 ask 1 (the five never-refreshed rows → NOT-RUN rows or joined scan, by measurement) — then Q4 below.  Q7 is re-ordered: the PROMOTED #463 item 2 (`++${"23::foo"}`, 18 op/universal.t rows behind one drop) first, then #464 → #466 → #465; new fillers #475, #476, #477 and the prove-core MemoryMax scope (s436 ask 1, IN) join the Q7 list.**

**s438 (Opus) DID the census instruments: #473 (a sixth census population — `cpan-tests/modules/**/t/**/*.t`, 42 files / 83 drops, blessed), #472 (`PCL_DROP_LOG` — the seventh population measured for the first time: 241 drops in 98 files, TEN sites) and s434 ask 1 (the companion `--all` scan is 528 files, not 523; both SNAPSHOT holes now read zero).  No product change; six findings filed (#478–#483).  Record: DECIDED §s438, `docs/opus5-review-requests-s438.md`.  THE NEXT SESSION IS Q4 = #453 + #365 (P3 of plan-post-s430: the two named-unary operand sites become one; the `()`-prototype bareword).**

**s438b + s438c (Opus) DID Q4: #453 (the two named-unary operand sites become ONE — `is_named_unary` answers for a declared sub whose prototype is perl's named-unary class) and #365 (an imported `()`-prototype sub is a TERM — the prototype crosses the `use` on its own shape, not on the literal-`qw()` export scan).  Both emission-IDENTICAL over the four populations (951 files A/B, 0 DIFF, twice), so the guards ARE the bar: `Pl/t/user-unary-01.t` + `Pl/t/imported-term-01.t`, inverse-guarded.  Gate 165/5760; sweep TOTAL 18312 (+0) GATE clean; companion 528 files, ZERO real movers.  #484 filed (the #351 repair cannot see an IMPORTED term — the pre-merge runs after the repairs).  Record: DECIDED §s438b+c.  **NEXT IS Q5 (P4: #454, #435, #455)**, then Q6, then the Q7 fillers.**

**s438d + s438e + s438f (Opus) DID Q5 (P4): #454 (a signature PARAMETER shadows a same-named file lexical — the detector AND the rewriter both ask one helper), #455 (the signatures feature is in force on the pragma's OWN line; the repair is the BOUNDARY, not the text — corpus-diff proved a textual rule wrong against signatures.t), #435 (ONE `Pl::Parser::fragment_doc`, nine fragment re-parse sites routed through it).  All three emission-IDENTICAL over the four populations (951-file A/B each), so the guards are the bar; #454 also ran the gate-SET scan over both populations, IDENTICAL.  Gate 166/5771; sweep TOTAL 18312 (+0) GATE clean.  #485 + #486 filed (both pre-existing).  Record: DECIDED §s438d+e+f.  **NEXT IS Q6 (P5: #451 / #452 / #449 / #450)**, then the Q7 fillers.**

**s438g + s438h + s438i (Opus) DID three of Q6 (P5): #452 (a package-qualified bareword filehandle is a NAME — one predicate, two sites, both a load-time crash), #451 (a punctuation ARRAY element interpolates; the set is NOT the token repair's — `^` differs), #450 (a metacharacter-free glob pattern is ITSELF, and a pattern is perl's whitespace-separated LIST).  **#449 stays with #418 by its own ruling** — the CL-unsafe punctuation arrays need a pipe-quoted emission that does not exist yet, and keep dropping loudly.  Gate 166/5779; sweep TOTAL 18312 (+0) GATE clean.  Filed #487–#490.  Record: DECIDED §s438g+h+i.  **NEXT IS Q7 — the module fillers, #463 item 2 FIRST (18 op/universal.t rows behind one drop), then #464 → #466 → #465, #468, #470, and the new fillers #475–#490.**

**s439 (Fable) REVIEWED s438 → s438i: ALL APPROVED as shipped** (cold gate 166/5779, sweep TOTAL 18312 (+0) GATE clean, companion 528 files; `docs/fable-answers-s439.md`, DECIDED §s439).  One review fix (#455's `_signatures_enabled_at` now recognises `qw(signatures)` / `:5.36` / `no feature`).  Filed #491 (qualified handle NAME canonicalisation — the three spellings #452 left), #492 (s/// replacement side vs non-ASCII identifiers), #493 (pointer record), #494 (v0.1 doc refresh AT TAG TIME), #495 (ask 7 — bareword operand of a prototyped sub, #266's family), #496 (ask 10 — the SHAPES corpus).  **The twelve asks ruled** (answers §2): child-drop sites → own file gated on the SITE SET, blessed after #479's harness half; the companion runner gets `PCL_DROP_LOG` in that same session; #478 MEASURED, default = the `Test::`/`Test2::` name list goes (a BUDGET if the cost is real); #479 harness FIRST and ALONE; #365 over-import accepted as is; #484 = shape (a); #486 cheap filler; #485 PROMOTE; #489 accepted for v0.1 (not-supported entry); runbook §4b.  **NEXT IS Q7 as ordered below, then the s439 fillers in the order they pay: #479 + ask 2 (one session, one `--all --quick`) → #478 measured → #491 → #485 → #492 → #484(a) → #495 → #496; #494 at tag time.  THE RELEASE (answers §4): USER push → first CI run → #282 green → #494 → tag v0.1.0; #281 items 4/5 are post-v0.1 (recommendation).**

**s440 (Fable, 2026-08-23) — CI GREEN (#282 + #283 DONE; the tag waits only on #494) and Q7 under way with parallel Opus agents (the s421 pattern, round 3+4).**  Fable: #496 (the SHAPES corpus; its first run found #497 / #498 / #499, all three fixed the same session), #497 (a signature PARAMETER is a declaration to every rewriter), #498 (punctuation arrays runtime-owned, main:: everywhere), #499 (list-context glob stateful — every second call empty).  Agents: **A** = #463 items 2 + 1 (s441a+b) MERGED (#505–#507 filed), **B** = #466 + #464 (s441b) MERGED (#508–#513 filed), **C** = #465 + #468 (s441c) MERGED (#500–#504 filed); **D** = #500 + #501 + #503 (s442d, v2-200) — in flight.  **D MERGED too; final tree gen v2-201: gate 171/5846, sweep 18313 (+0) clean, companion blessed; #494 DONE; v0.1.0 TAGGED `29c2cf3`.**  Round 4 in flight: E #470 (v2-205), F #491+#495 (v2-210), G #485+#484+#492 (v2-215), H #516+#515+#511 (v2-220); then #502, I #508–#513, J #505–#507+#514+#517, K #463 items 3–5 + #479 compiler half + #478; #504; #486–#489.  Standing from s440: agents run NO sweeps — Fable runs ONE sweep + the companion legs over the merged batch, renumbers the generation ONCE on the final tree (above every agent string) and regenerates the artifacts; the review-doc families are gone (a review session writes into DECIDED + the session log + this plan).  **Next rounds, in the order they pay: E = #502 (English shim) + #484(a); F = #491 + #495 (the #266/#452 family); G = #485 (PROMOTE) + #492; H = #470 (sweep IS the gate + gate-SET, Fable-run on merge); then #479 harness half (Fable, alone: sweep + `--all --quick`) → #479 compiler half + #478 measured (Opus); #463 items 1 and 3–5 (glob-value family: measure the glob representation first).**

**s444 (Fable, 2026-08-24) — ROUND 4 DONE: all four agents restarted in their kept worktrees, finished, REVIEWED and ff-MERGED (E #470; G #485 + #484(a) + #492; H #516 + #515 + #511; F #491 + #495 shapes (a)+(c), (b) waits for #266 by measurement).**  Final tree `c42cc8a`, gen **v2-221** (F's post-rebase renumber adopted — above every agent string; artifacts regenerated on exactly this tree).  Legs all clean: cold gate 171/5924 (13 xs rows), sweep TOTAL 18313 (+0) GATE clean drops 5 = census child 9/6, gate-SET 638x2 ZERO diff, companion 528 files (subval + leaky-magic edited by cause, both s443f; pvbm/variables/utf8cache the known noise).  #518 fixed (`c76875a`, cached-core prefix + exact row; CI half rides the push).  Closed #470 #484 #485 #491 #492 #511 #515 #516; FILED **#519–#532**.  **Queue now: #502, I = #508 + #509 + #510 + #512 + #513, J = #505–#507 + #514 + #517, K = #463 items 3–5 + #479 compiler half + #478; #504; the #519–#532 fillers slot by what they block (#525 is one line + sweep; #527 is measured and shaped; #520 runtime half first).**  Record: session-log §444, DECIDED §s444.

**s444 evening (USER rulings before the break): Target A opened a crack —
#73 was PROFILED (sb-sprof: ~45% of a hot method loop was re-FINALIZING the
CLOS class per call under a lock; only ~10–15% the package lookup) and the
USER ruled CACHE-FREE FIRST.  The finalize-once guard SHIPPED (`81c17ea`,
both sites, 2.2× on the loop, ovlsub 7.27×→5.28×, sweep +0, companion
mro/class/method legs identical).  #73's REMAINDER JOINS THE NEXT AGENT
ROUND (USER): stash-in-box at bless → own-package fast path → pre-built
pl-NAME from codegen; a per-CLASS stash table (perl's own shape) only if
inherited dispatch still lags — NEVER a per-call-site cell.  The measured
breakdown and plan are in task #73.  #533 filed (p-super-call has no
UNIVERSAL fallback).  **The push HAPPENED the same evening (USER):
`e9cc3a7..0cede82`, 12 commits — CI runs on `0cede82` and its verdict is
TOMORROW's first check (`gh` is now installed on this machine; the old
"no gh here" note is obsolete).  A green run is the first of #518's
"twice in a row".**

**s445 (Fable, 2026-08-25) — CI on `0cede82` GREEN (first of #518's two);
the README-referenced docs refreshed to measured state and pushed
(`ad6553d`); ROUND 5 LAUNCHED off `ad6553d`** — five Opus agents in
worktrees: **I** = #508 + #509 + #510 + #512 + #513 (gen v2-230, new-task
IDs 540–549), **J** = #505 + #506 + #507 + #514 + #517 (v2-235, 550–559),
**K** = #463 items 3–5 + #479 compiler half + #478 (v2-240, 560–569),
**L** = #502 English shim + #504 (+#525 if room) (v2-245, 570–579),
**M** = #73 remainder cache-free + #533 (v2-250, 580–589; USER s444 routed
#73 to this round).  Standing rules as rounds 3–4: agents run no sweeps and
write no review-request docs; the merge review owes ONE full sweep +
companion legs (op/+io/ for I; mro/+class/+method for M; the sweep is
NON-OPTIONAL for L's lib/ change; gate-SET where a refusal/drop stops
firing — K), generation renumbered ONCE above v2-250 + artifacts
regenerated on the merged tree.

**s445 later (Fable, 2026-08-25) — ROUND 5 COMPLETE: all five agents
reviewed with independent probes and ff-MERGED; final tree `f95fa97`, gen
v2-290; every batch leg run and clean** (full sweep ×2 GATE clean TOTAL
18319 +4, both baselines edited row by row; gate-SET vs `ad6553d` = exactly
2 drop→OK lines; companion op/io/re/mro/class with NINE movers each
re-measured alone and spliced with causes; cold gate on main; narrative in
session-log §445).  Shipped: #73-remainder cache-free (2.62×/4.74× of
perl) + #533 (M); #502 English + #504 runpcl streams + #525 (L); #506 +
#507 + #514 + #517 + #505-part (J); #508 + #509 + #510 + #512 + #513 (I);
#463 items 3–5 + #479 both halves + #478 with the census 73/167 → 34/89
(K).  Closed also #572 (dup of #512).  **Queue now — the filler pool by
what it blocks: #543 (~6 lines, wants the next sweep), #535 (the
STDOUT-restore half #513 exposed — io/open.t's 9 rows sit behind it),
#534 (import/unimport empty-list family), #560 (the #478 cost mitigation:
disk-cached prototype facts — new cache family, Fable-sized), #561
(punct-magic glob alias empty slot — op/gv.t's 4 rows), #551 (numeric
symbolic-ref, needs a design ruling), #541 (false-conditioned local
write-through, needs a design ruling), then the older #519–#532 / #504
leftovers (#527 measured and shaped; #520 runtime half first) and
#540/#542/#550/#562–#565/#570–#576/#580–#581.  #582 post-v0.1.  The
remaining plan-post-s433 queue (Q7 fillers #457/#464–#466/#468/#470 — some
now overtaken by this round; re-check each against the task store before
scheduling) stands after those.
runs; every probe-found silent-wrong is FILED with its reproducer; a
review-request doc per session (`docs/opus5-review-requests-sNNN.md`) — write
one even if it says "no asks"; grep `Pl/t` for the message text of ANY
behaviour a fix removes (the s416 stale-guard rule); a filler is "same
mechanism + gate-SET measured + new axes filed" (s366); **a companion row
count is not comparable to a sweep row count for a change that makes
something die, until Q1 lands** (s433).

**s448 (Fable, 2026-08-27/28) — ROUND 6 COMPLETE: three Opus agents (N =
#543 + #535 + #529 io/dup + std descriptors; O = #565 + #562 + #571 + #573
caret magics; P = #570 + #527 + #534 compiler silent-wrongs) reviewed with
independent probes and ff-merged; final tree `866830c`, gen v2-321; every
batch leg clean** (sweep TOTAL 18321 (+2), gate-SET 638×2 ZERO, companion
nine movers all attributed row-level, cold gate 179/6054 xs-only; records in
DECIDED §s448 + session-log §448).  Filed this round: #590–#594 (N),
#600–#602 (O), #610–#612 (P), #620–#621 (Fable review).  `docs/
js-target-sketch.md` saved (fun/parked, #622).

**s449 (Fable, 2026-08-29) — queue item 1 DONE, item 2 DONE.**  The
five rulings are recorded (DECIDED §s449; #561's design doc =
`docs/computed-magic-design-s449.md`; the others in their task JSONs):
#561+#602 designed (round 8, one cl/-only session), #551 PARKED to the
boxed-aggregates design, #541 approved as sketched (round 8), #542 approved
as its OWN session (round 8+), #560 approved (Opus builds), #592's fcntl
shape settled (joined round 7).  **Round 7 COMPLETE the same session**
(Q = #591+#621+#590+#592; R = #593+#594+#532, #530 measured-and-backed-out
into #641; S = #563+#564+#550+#449, #620 diagnosed): all three ff-merged,
one review fix (cascade fixpoint), gen v2-355, sweep ×2 clean TOTAL 18325
(+4), gate-SET 638×2 identical, companion movers all attributed — records
in DECIDED §s449 + session-log §449.  **#663 filed**: uni/parser.t's stale
snapshot row hid a round-5 regression (s446k, the glob-element read
`${*$a{SCALAR}}` dies) — rounds touching glob/name machinery include uni/
in the companion legs from now on.  Pushed to GitHub after the batch
(USER); v0.1.0 stands, CI green expected on the push.
**ROUND 8 (USER: TWO agents, optimizations in): T = #561 + #602
(the computed-magic design implemented, cl/-only; the %! payoff —
reg_namedcapture.t sits on it); U = #560 build + #477 (the two
optimization items: per-module prototype-fact disk cache — corpus-diff
IDENTICAL is its first bar leg — and the quadratic-pos runtime fix).
Merge review owes: ONE sweep, op/+re/+uni/ legs (T touches errno/glob —
include uni/ per the #663 lesson), corpus-diff-IDENTITY specifically
asserted for U's cache, the 289-file timing A/B for #560.
**ROUND 8 DONE (s450, same day): T+U merged, legs clean, records in DECIDED
§s450 + session-log §450.  Filed at review: #684 (block-scoped match-var
restore), #685 (qualified-foreign symref inherits exported magic — the
leaky-magic family, fix shape ruled, HEADS the next filler slot).**
**ROUND 9 (V) DONE (s450b): #541 + #520/#522/#521 merged, legs clean,
records in DECIDED §s450b** (companion +8 spliced; #694 filed for the one
bisected-but-unisolated exec.t row).  **NEXT: the regression/residue
bundle #685 + #663 + #694** (three review-found rows, all with the
diagnosis or measurements already in the task — one agent); #542 SOLO (its
own sweep-wide price, ruled); then P's residue #610/#611/#612 and item 4
below.  USER rulings now standing: #74's pack half waits on pclxs; ONE
perf-shaped agent per round max (interleave, never displace); prose/doc
tasks may run on Sonnet via the Agent model override.

**ROUND 10 DONE (s451, 2026-08-29): ALL FOUR MERGED — X #542, W
#685+#663+#694, Y #610+#620+#611+#612, Z #702+#703+#700+#701+#711+#710
(final tree `c880cd9`, gen v2-395; sweep TOTAL 18327 (+2) GATE clean; the
2 "LOST" rows = the pre-existing #723 TAP-glue family, pass-baseline edited
with cause; records DECIDED §s451 + session-log §451).**  op/leaky-magic.t
closes at 71/0; op/exec.t back to 24/1; uni/parser.t 28/30 no abort; the
stdio buffering policy is perl's.  **NEXT (the queue as it now stands):**
1. **The filler/regression pool, by what they block**: #684 (block-scoped
   match-var restore, the round-8 review find), #736 (%ENV marker
   flatten/referent arms — cl/-only, closes the last big %ENV gap), #723
   (TAP-glue harness fix — stops the ±1 pass-baseline churn), #721 (list
   assignment as a LIST-context value), #720 (lvalue slice through
   autovivified element), #731/#732/#734 (Z's exec/override residue; #732
   is gate-SET-scan-sized, NOT a filler), #730 (sysopen), #733 (ruled,
   filler once the export-scan predicate exists), #735, #737 (census
   message refresh, rides any census session).
2. **Item 4 of the s448 queue**: the census push toward zero (34 files /
   90 drops, all owned; child-drop sites #483, #480–#482); re-check the old
   Q7 leftovers (#457, #464–#466, #468, #470) against the task store —
   several overtaken; #582 only if inherited dispatch still lags.
3. **Parked on standing rulings** (unchanged): boxed aggregates (Fable
   design first), #221, E5.3 `local`, indirect object, #622 JS target.
4. **USER decision still open: the v0.2 headline** — items 1–2 keep
   producing "census to zero + errno/%ENV completeness + the buffering
   policy"; recommendation unchanged.

**THE PLAN FROM ROUND 12 ON (s452, USER-RATIFIED 2026-08-30: "performance
work in parallel") — TWO TRACKS PER ROUND, INTERLEAVED.**  The former
one-perf-agent-per-round CAP becomes a standing SLOT: every round now runs
ONE perf agent beside one-to-two correctness agents, until both v0.2 halves
are presentable.  Fable launches, reviews, merges, runs the batch legs and
pushes per round, as rounds 5–11.

*Perf track (Target A — beat perl; worklist `docs/faster-codegen-suggestions.md`):*
1. **Round 12 perf agent**: re-measure the #73 bench numbers on the current
   tree FIRST (the buffering/dispatch/proto work since s445 moved the
   ground), then **#680** (the residual Target-A gap the #477 fix exposed —
   profile before touching) and the **#582 discriminating measurement**
   (per-class stash cache ONLY if inherited dispatch still lags — the task's
   own condition).
2. Then the tier list in order (T1 #77 return-family transfer next), one
   agent per round.  #74's pack half stays BLOCKED on pclxs (USER).
   **s453 addendum (USER-asked box-elision review,
   `faster-codegen-suggestions.md` §13): four verdict-COVERAGE gaps filed as
   #758 (block `eval {}` boxes the whole region) → #759 (operator-derived
   write families; closes the intloop= row) → #760 (anon-sub capture veto
   too wide) → #761 (raw topic `$_` loop; the only new emission) — cheap,
   ordered, and they slot into this tier walk ahead of most of tier 2; the
   §13 side-finding says re-run the acc variants and strike N2 if
   `box-set`-in-place already covers it.
3. Discipline: every perf change carries before/after wall numbers on the
   same bench + the PCL_OPT registry rules (an emission-changing transform
   is a NAMED Kind-A/B gate in Pl/Passes.pm, never an unconditional edit);
   corpus/PCL_OPT=none equivalence per the s411 rules.

*Correctness track (the v0.2 census half):*
1. **Round 12 — DONE (s454 agents user-stopped mid-round; merged + legs
   clean s455, DECIDED §s455)**: census 34/90 → **27/77** (glob-alias
   prototypes, the block-form listop ceiling, per-package stash
   prototypes — which also fixed the qualified-invocant silent-wrong
   class), **#755** + readdir output half (#800 = the glob twin),
   **#732**, and the perf slot shipped **#680** (m//g 30×→~2.4×; #582
   measured, blocker stands).  Main gen v2-420.
2. **Round 13 — DONE (launched AND merged s455, same day; DECIDED §s455b)**:
   perf **#758–#761 ALL SHIPPED — every counting-loop bench row now BEATS
   perl** (intloop+= 0.27x, intloop= 0.29x; N2 struck, #811/#812 filed
   measured-first); correctness **#790** + **#480–#482** + #821 + §19b +
   the readline predicate pair — census 27/77 → **21/65, both cpan
   populations at ZERO**; Q7 leftovers all six verified closed.  Filler
   agent AH (#800 + #740 + #737) launched same session, merged separately.
3. **Round 14**: perf = **#815 + #811** (the two boxed-op cheapenings,
   both measured: overload negative path ~20% of a plain-data loop +
   box-set store dispatch 1.54×) then the tier list (#77 return-family;
   #812 measured-first; #813; #814 = fix the regexg bench row);
   correctness = **#817 + #818** (values/slice foreach aliasing — live
   silent-wrongs the aggregate design probes found) + census 21/65
   remainder (op/lexsub 1, the perl-t families by harvest, uni/variables
   charclass, Mojo board 2 behind #564/#652's design slot) + #820
   (non-ASCII bareword FH classifier, gate-SET-sized) + #822 behind #757.
3b. **THE BOXED-AGGREGATES TRACK (USER-started s455d)**: the plan IS
   `docs/boxed-aggregates-design-s455.md` (task #816) — phases 0–2 = one
   Opus session with ZERO-CHANGE bars, phase 3 = the gated flip with the
   full boat, phase 4 = fast paths.  Two open rulings before phase 0
   closes: the sort-comparator write policy and the runtime-gate shape
   (doc §7).  Expected: arrhash ≤1.0×, arrfill ~1×, push toward 7×.
4. Fillers (#722, #750–#754, AB/AA residue) ride as same-mechanism budget
   fillers, never displacing the census.

*The v0.2 gate (both tracks met):* census = 0 (or every survivor
USER-blessed in not-supported.md), the filler pool down to
gate-SET-sized items, AND a measured perl-relative perf story
(the #73-family bench re-run + whatever the perf slot lands).  USER picks
the headline then — correctness-led or speed-led.

**THE QUEUE FOR THE COMING SESSIONS (written s448):**

1. **Fable design session(s)** — the five rulings damming the pool:
   **#561** (where COMPUTED magics `$!`/`%!` live in the box model so glob
   aliases reach them; decides `%!` the errno hash — reg_namedcapture.t sits
   on it; O's #602 slot-clearing folds into the same design), **#551**
   (numeric symbolic-ref vs hard ref), **#541** (false-conditioned `local`
   write-through), **#542** (stdio buffering policy — isatty-dependent,
   global, own sweep price), **#560** (disk-cached prototype facts — design
   here, Opus builds).
2. **Opus round 7** (3 agents + merge review): *io residue* #591 + #621 +
   #590 (+#592 if the fcntl shape is settled); *scoping* **#593** (`my`
   before an in-block `package NAME;` loses the lexical — the io/open.t
   nondeterminism root cause; sweep IS the gate) + #594 + #530/#532 (the
   bareword-handle-in-expression family); *parser fillers* #563 + #564 +
   #550.
3. **Opus round 8**: the s/// replacement family #520 + #521 + #522 (one
   bundle); P's residue #610 + #620 + #611/#612; implementations of the
   step-1 rulings — #561/%! and #542 (each its own session-sized change,
   #542 with the full-sweep price).
4. **Then**: #560 BUILT (the compile-speed lever — the pre-scan is 4.3×
   intrinsic); Target-A residue #477 (quadratic pos) + #582 (per-class
   stash cache, only if inherited dispatch still lags); the census push
   toward zero (34 files / 88 drops, all owned; child-drop sites #483,
   #480–#482); re-check the old Q7 leftovers (#457, #464–#466, #468, #470)
   against the task store — several overtaken by rounds 5–6.
5. **Parked on standing rulings**: boxed aggregates (Fable design first),
   #221 warnings model, E5.3 `local`, indirect object (USER: maybe later),
   #622 JS target (fun).
6. **USER decision open: the v0.2 headline** — the flip shipped BEFORE the
   v0.1 tag, so v0.2's story is unclaimed; recommendation: "census to zero
   + compile speed (#560) + %!/errno completeness" = what items 1–4
   produce.

**Session Q1 — the two instruments: #467 + #462 (+ the missing-row report).  No product change.**  **DONE s434** (`docs/opus5-review-requests-s434.md`, DECIDED §s434): both runners load with recovery and the snapshot is re-blessed (+2325 C_ok, 0 rows lost); the census has five populations and the blessed file gained the 12 module rows (39 files / 102 drops); the snapshot hole is printed from BOTH sides.  **Q2 is unblocked.**

1. **#467**: `tools/run-perl-suite.pl` loads the emitted CL with
   `pcl::p-load-with-recovery` like the sweep does (one-line change at the
   sbcl command, ~line 601; the runner already loads `cl/pcl-test.lisp`,
   where the function lives).  Then RE-BLESS `baselines/perl-suite-run.tsv` in
   ONE measured pass (`--all`, not `--quick`, once — the files that died
   mid-way are exactly the ones that change) and land the re-bless in the
   SAME commit, every moved file explained in the header block (expected:
   files that died mid-way report MORE rows; a file that reports FEWER rows
   is a finding, not a re-bless).  Write the rule into
   `docs/test-infrastructure.md`: both runners load with recovery; a
   form-abort is counted and printed; users (runpcl) are plain load.
   `PCL_SHOW_SBCL=1` before/after diff of the spawned command (the runner
   row of the WHAT-TO-RUN table).
2. **The missing-row report** (s431 Ask 4): the runner prints, at the end of
   every run, the suite files that have NO snapshot row (count + names) as a
   named discrepancy.  The five s431 rows were found by counting; the next
   ones must not need counting.
3. **#462**: `tools/drop-census.pl` gains the `cpan-tests/modules`
   population (each `.pm` transpiled with `--module`, so the emission is the
   one the runtime caches) and the 14-dist board's `lib/` behind a flag
   (`~/.cpan/build` is outside the repo); prints the module population
   separately; the blessed census gains those rows with their causes (the
   s431 doc §5 table is the measurement: 3 board modules / 5 drops, 9
   cpan-tests modules / 15).  `tools/corpus-diff.pl`'s SILENT-DROP counter
   stays perl-tests-only (per-change instrument); the census is the
   baseline.
   Bar for Q1: gate; the runner's own before/after on a handful of files
   incl. one that dies mid-way (op/method.t, op/sort.t are the s432 cases);
   the census tool's row total equals the blessed TOTAL line.

**Session Q2 — THE FLIP, in the ruled shape (fable-answers-s433 §A.1).**

4. In `Pl/Parser.pm`'s two `PARSE ERROR` emitters
   (`_parse_expression_internal`, `_parse_expression_form`) the comment stays
   byte-identical and the `nil` becomes
   `(pcl:p-die "PCL: statement not supported at FILE line N: <text> -- <reason>\n")`.
   ONE helper builds the message for both the stderr announcement and the
   emitted die (factor it out of `_announce_dropped_statement`; rule 11);
   the source text goes through the CLForm string escaper.  The
   announcement, `#363`'s eval-string die, `--module`'s silence and the
   Track A `_ruled_refusal_for_drop` transpile refusals all stay as they
   are.  `not-supported.md` §Lvalue subroutines: the s400 §6.3 sentence
   becomes "dies when the statement runs (trappable)".  `docs/ir-spec.md`
   load-model: what the drop form means at run time.  Generation bump + the
   three artifacts.  Guard: a `Pl/t` row of the `$@` form on a shape that
   stays a drop (`eval { f() = 7 }; like $@, qr/statement not supported
   at/`), plus the inverse that a file with no drop is byte-identical.
   BAR (all legs, in this order): `corpus-diff` — diffs in exactly the four
   perl-tests census files, one line each, SILENT-DROP count unchanged;
   four-population A/B — diffs = exactly the 27 census files + the 12 module
   files, every one the same one-line shape; full sweep TOTAL/LOST per file
   — a lost row is accepted only as a row AFTER the dying statement in its
   top-level form or a row that ran ON the dropped statement's `nil` (the
   accidental-pass kind), edited into `pass-baseline` with that cause,
   anything else is a finding; companion `--all --quick` on the Q1 runner
   with the A/B attribution recipe (plan-post-s430 §3); the board re-run for
   the three dists with drops (Text::Balanced's rows will move where line
   118/397 is reached — that is #457's price; explain per row); gate; DECIDED
   line.  Then update `baselines/parse-error-drop-census-s399.tsv`'s header note:
   the census now counts LOUD-AT-RUN drops.

**Session Q3 — #456 half (b) = #469, the PHASE model across sections (fable-answers-s433 §B.4).**

5. Measure first: what the five section lists hold (`Pl/Parser2.pm`
   ~1770–1830 assembly + the "Cross-section forward sub calls" block
   ~1845); how many files are multi-section; whether any `sched` form is
   ENTITLED to an earlier section's run-time state (perl: no — probe
   `our $x = 5; { package Q; sub q1 {1} } BEGIN { print "B=[$main::x]" }`,
   perl `B=[]`, PCL `B=[5]`); compile time (MOVE, never copy — nothing is
   compiled twice).  Then emit every section's compile-phase forms (decls,
   captured, defs, sched — source order kept) before any section's
   run-phase forms, each group under its own `(in-package …)` switches; the
   on-demand stub block becomes unnecessary for the cases it served (keep
   it only if a def still needs an earlier-section reader — measure).
   NEVER the def alone: a body above its section's decls compiles a
   `p-defcell` symbol-macro as a free variable (probed s433).
   Bar: the #456 reproducer + the BEGIN probe + the inverses
   (single-section BEGIN, same-section call, sub-first, no-package-switch)
   vs perl; four-population A/B with every diff explained (expected class:
   ordering only); full sweep TOTAL/LOST; companion on the Q1 runner; gate;
   generation bump + artifacts; ir-spec load-model line; sort.t's bug-36430
   row returns to `pass-baseline` by EDIT; the two `decl-ordering-02.t`
   guard rows become one `both_agree`; #456 + #469 close together.  If the
   two-phase A/B shows a diff class the session cannot explain, STOP and
   bring the classes as an ask — the fallback is the on-demand hoist of the
   needed section's decls+defs.

**Session Q4 — P3 of plan-post-s430: #453 + #365** (the two named-unary
operand sites become ONE; an imported `()`-prototype sub is a bareword
string in operator positions).  Text and bar unchanged from plan-post-s430
§1 items 4–5 (the s429 16×10 matrix; four-population A/B; gate-SET scan
both populations).

**Session Q5 — P4: #454 (signature param vs a later file-level `my` →
false capture REFUSAL; scoping ⇒ the sweep IS the gate), #435 (the `"$Ｘ[$ｉ]"`
fragment re-parse skips the #410 repair), #455 (low value, if room).**

**Session Q6 — P5: #451 / #452 / #449 / #450** (punctuation-array
interpolation twin; `<main::FH2>` bare symbol; the CL-unsafe punctuation
arrays — decide loudly; `glob("/nope")` returns the pattern — `cl/` ⇒ sweep).

**Session Q7 — the module fillers, by rows behind them: #457 → #464 → #466
→ #465**, then **#468** (the never-declared plain call routes through
`%p-call-of-undefined-sub`: measure where the program's dynamic extent is
established before choosing handler-vs-stub-emission), then **#470** (the
identity-promoted file lexical aliases its package variable; scoping ⇒ the
sweep IS the gate + gate-SET scan), then the former flip-gap list as
ordinary fillers (#458, #460, #461, #463, #415 rows) — after Q2 they are
loud at run time, not blockers.

**The release gate runs independently of Q1–Q3** — push (USER, 2026-08-24)
→ first CI run (#282's container half; fix what the runner finds —
`tools/t/install-pcl.t` is the local rehearsal) → the v0.1 tag.  #359 stays
behind the release; #221 (warnings model) first post-release; #409 (server
RSS) and #326 (the hang set) are infrastructure items for a session with
nothing rows-shaped.

## 2. Fable queue

**s544 (2026-12-01), on top of the list below:**

- **WITH THE USER FIRST, next session** (the s544 discussion's open points, in the USER's order): (3) `use bytes` -- the proposal is `length` / `substr` under the pragma IN as one small member; (4) rare findings as one listed entry per family instead of a task each (in plain words); then (6) the three `decision` tasks holding 955 rows (#3670 #1664 #332); the one-line confirmations.  `briefs-and-rules-for-claude-subagents/s544/PAUSE-s544.md` has the table.
- **#5806 THE PROCESS REVIEW (the USER, 2026-12-01)**: how we work, from a higher level -- a measured write-up with at most ten proposals, nothing changed before the USER has read it.
- The briefs for #5801 and #5802 (the two reads that go first), and the review + merge of everything in the Opus queue's block above.

1. Rule the asks as they come (Q1–Q7 each end with a review-request doc);
   the Q2 flip and the Q3 phase model each get a review session with the
   full bar independently re-run (they are the two emission-wide changes).
2. **#281** (v0.1 IR pass, in_progress) — finish with the tag.
3. Post-v0.1: boxed aggregates (design — do not start before), #221, E5.3
   `local`, the #399 scalar-invocant spelling if the USER re-raises it.

## 3. Recipes — see `docs/plan-post-s430.md` §3 (unchanged).

## 4. USER decisions open

**THE ONE LIST (kept from s553 on: `docs/method-review-s553.md` section 6).**  One line each: the question, the
reviewing session's default (what happens if nothing is said), what waits on it.  Newest first.  A line leaves when it
is answered; the ruling goes to `docs/DECIDED.md`.  Nothing here blocks the batches in flight.  **A line's NUMBER is
stable and never reused (documents cite "line 14"); new lines go on top with the next number.  REBUILT 2026-12-26
(s556, `docs/method-review-s556.md` section 9 and change 4): lines 16-23 came from the hand-over note of s555, which
carried its own list; from s556 on a hand-over note quotes the first five lines here and has no list of its own.**

| # | the question | default | what waits |
|---|---|---|---|
| 23 | **Exit criterion 2 per KIND, with a rate for code with dependencies** (`docs/method-review-s556.md` answer 2): a script draw showed ONE new cause, the four CPAN draws 53, and no CPAN draw came back clean; "a held-out sample finds no new silent wrong" is in reach for kinds 1-2 and not in sight for kinds 3-5 | the criterion stays as written and stays NOT MET; the work goes on by the loop | the exit of the subset freeze; D2 of line 1 |
| 22 | **A hook that refuses a top-level `cd` into an agent's worktree** (#8453; the slip happened three times in s554 / s555 and again in s556's first half hour; a hook changes the session's settings) | not installed; the rule stays a memory line | nothing |
| 21 | **A call frame for every anonymous sub** (s555aa's finding under #233): `croak` from Moo's `has` names a caller one level too far out -- 12 Moo board rows; the price is about +3.5 ns on a 28 ns call (s539d's table) | no frame (the cost is on every anonymous call) | 12 board rows keyed #233; asked 2026-12-26 00:47 |
| 20 | **The cap of the machine-sized heap (#5518, s555af)**: 16 GB is ON the line of the written start-cost bound (+8 to +10 ms, about +20 MB); 8 GB is one constant if margin is wanted | 16 GB, as ruled for the batch | nothing; s555af merges with 16 |
| 19 | **What a string eval costs (#2191, OUT)**: an already-cached eval string re-run costs 0.57 ms (perl: 3 microseconds); three measurements in s555; its ordinary face is #7743 -- `use DateTime` takes 14 s of every program, warm, because its parameter checkers are generated and string-evaled at load | #2191 stays OUT; #7743 waits for it | #7743 (ordinary, loud); Date-Holidays-KR and every DateTime user in the samples |
| 18 | **The design tasks of the flagged clusters** (#7072 place-lowering, #7300 static-import-facts, #7302 lexical-cell-identity, #7461 the process half of signals, #7670 operand-grammar, #7672 builtin-answers; and the four clusters flagged without one: location-caller-warnings, referent-kind, size-limits, phase-model): which become structural batches, in what order (the s552 ruling: the code generator is decided with the owner) | none is launched; the order agreed 2026-11-30 (overload dispatch, the builtin class table, `local`) is done or listed | each cluster's next hole is fixed singly meanwhile (place-lowering: 25 found for 17 fixed in the period) |
| 17 | **The re-labels the not-supported audit proposed** (s555t, `docs/not-supported-audit-s555.md`): entries whose example no longer differs from perl, and entries whose label is wider than what was measured | as proposed in the audit, entry by entry, at the next records batch | nothing |
| 16 | **CI on the NEWEST SBCL release (#7306)**: the install matrix pins 2.5.2 and 2.6.0; 2.6.11 unexported a name the runtime reads and nothing saw it for a release | add a `latest` leg with the next change to the matrix | with line 8: the matrix's missing legs |
| 1 | **Where we are, D1 .. D8** (`docs/where-we-are-s553.md` "The decisions for the owner"): the promise's wording (scripts and pure-Perl distributions with a pure or shimmed closure; XS stated as out); what "expect" means (85 % on the first run of an unread draw); the XS wall (measure the twins route next); the steering number (first runs of fresh draws, EVERYDAY a guard); the speed claim and the method cache (#4523 .. #4525); the intermediate code (the text seam after exit criterion 1); a second target (not now); stopping (continue) | the first choice of each line there | the README's and `docs/supported-subset.md`'s wording; the next kind after CPAN-D; one batch (D3), one batch (D5)  **Evidence added s556 for D4 (the steering number): EVERYDAY has not moved for 88 merges and Rosetta for 35, while every worked CPAN sample rose (`docs/method-review-s556.md` section 8).** |
| 3 | **The one giant top-level form (#6760)**: lifted chunks of 25 statements (`docs/scaling-review-s552.md` 5.3, choice C') | wait; the other `p-chain` decisions of `docs/one-form-design-s553.md` section 9 wait with it (its decision 5 = #6883 was taken under the sign-off rule and flagged) | 300 statements at 583 MB; Perl::Tidy-sized files |
| 4 | **#6725**: the storage-making arm laid out inline since #6704 (code size against a branch) | leave as merged | nothing |
| 5 | **Exit criterion 3's wording** (`docs/soak-test.md`: the five points on the server's second hour).  MEASURED 2026-12-22 (s553a, ten-minute legs, the server with a per-request route as real servers have): main FAILS point 3 (the live heap grows 23 MB a minute: #6786), the fix batch passes all five -- so criterion 3 was NOT met on main until s553a merged (MAIN-READY-157, 2026-12-23); since then main passes the five points with that route on a ten-minute leg; the full hour with the route is owed in the round`s window | accept the five points WITH the new request shape | criterion 3 |
| 6 | **A cache build that fails is silent (#6722)**: say once why a run is slow, and where? | say it once on STDERR | a small batch |
| 7 | **The exit build need not be waited for (#6723)**: return the prompt when the program ends | keep waiting (the second run's meaning is unchanged) | nothing |
| 8 | **CI has no macOS leg (#2196)**, which the portability rule asks for before a platform-touching change ships | add it with the next such change | #6701's macOS half is unproven |
| 9 | **PPI upstream**: the maintainer ports our fixes one pull request at a time; a re-vendor after his ports changes the dependency list | no rebase batch until his ports are in; the owner is told before the dependency list changes | #459; #6744 (a dead line in PPI's Lexer that makes if / elsif chains lex in quadratic time: a PPI commit, so it waits for the owner's word) |
| 10 | **The README proposal (#5807)**: `README-proposed.md` (untracked) waits to be read | nothing replaces the README unread | the README; D1's wording belongs in it |
| 11 | **`$^X` is real perl and PCL's `lib/` is on `@INC` (#6308)**: which gives way | in the task | a child perl that loads PCL's shims dies |
| 12 | **s550b's cost flag**, and the cost-flag list as a whole (`docs/claude-md/REFERENCE.md` "The cost flags") | kept, by the s536 rule | the real-program benchmark (#4621) |
| 13 | **`:lvalue` subs (#930)** and **integral floats as integers (#6200)**: IN or OUT | OUT until asked | 13 YAML-PP board rows (#6200) |
| 14 | **The proposed-OUT families and the model questions** (37 tasks: glob surgery and identity, arylen magic, the dualvar false, `:crlf`, scope-exit `DESTROY`, `caller` residue ...): `tools/task-triage.pl --list decision` | OUT and listed, as proposed in each | nothing in flight; the family holds #233's other elements, #1050 (the dualvar false) and #1389 (`utf8::is_utf8`), the three of the compatibility plan's point 4 |
| 15 | **From the first method review** (`docs/method-review-s545.md` 9, items 4 .. 7): the companion quick at every code merge, the lighter per-batch bars, the tools, sample B | running on the defaults since s545 | nothing |

The second method review's three decisions (`docs/method-review-s550.md` 8) are folded into line 1 (its D1, D2 and D4).

Line 2 (the code generator's small scaling fixes as one batch) was ANSWERED on 2026-12-23 -- released, merged as
MAIN-READY-162 (`docs/DECIDED.md` "## s553c") -- and left the list on 2026-12-26.

NOT decisions, and so not lines (they were on the hand-over's list of s555 while new batches were held): tasks that wait
for a BATCH -- #6998 #7370 #7355 #2610 #7460 #6710 #5778 #7701 #7992 #5063 #6742 #8020 #8330.  They are in the queue of
the session notes (`briefs-and-rules-for-claude-subagents/s556/PAUSE-s556.md`); #7742 #8331 #8143 #8209 and #7402 run
in s556a / s556b.

### 4-old. The state of this section at s433 .. s440 (history)

None new.  Standing: the push week (2026-08-24, USER executes); the tag
after the first green CI run (DECIDED s425); indirect object MAYBE LATER
(USER s425).

### 4a. The push — ONE checkout, and the exact commands (s439c, 2026-08-23)

**`~/pcl` is the repository of record and the only checkout that needs to
exist.**  `~/testgit/pcl` was a second clone of the OLD public history
(tip `54b2aa4` = today's `origin/main`) with nine uncommitted files — all
nine byte-identical to `~/pcl` at `74cf2b1` (2026-07-04 21:50), so it holds
nothing `~/pcl` does not.  Its one useful property — the SSH remote
(`git@github.com:Percolisp/pcl.git`, the key that authenticates as
Percolisp/pcl) — was moved onto `~/pcl` in s439c (`git remote set-url`;
`git fetch` verified).  `~/testgit/pcl` can be removed.

The two histories share `059c0cb` and DIVERGE there: `origin/main` has 69
summary commits on top of it, local `main` 1270 detailed ones.  `~/pcl`'s
branch `snapshot-2026-05` IS `54b2aa4`, the old public tip, so pushing it
keeps the old history reachable on GitHub after the force-push.  Repo size:
pack 13.8 MiB, 1237 files, three fixture tarballs (cpan-tests/modules, 0.5 MB).

```bash
cd ~/pcl
git fetch origin                                        # origin/main must still be 54b2aa4
git push origin snapshot-2026-05                        # old public history stays reachable as a branch
git push --force-with-lease=main:origin/main origin main   # the rewrite becomes main; refuses if origin moved
git push origin R1                                      # the R1 tag (optional)
```

**PUSHED 2026-08-23 (s439c, on the USER's instruction, a day ahead of the
planned week)**: `snapshot-2026-05` created on GitHub at `54b2aa4`; `main`
force-updated `54b2aa4` → `917e1a9` (with `--force-with-lease`, origin
verified unchanged first); tag `R1` pushed.  Pre-push scan: no secrets in
the tracked tree, no blob over 2 MB in the whole history.  The first CI run
started on the push: https://github.com/Percolisp/pcl/actions/runs/32648385694
(#283 / #282's container half).  **CI RESULT: RED (run 32648385694, conclusion failure).**  Steps 1-5 GREEN
(apt PPI/Moo, sbcl.org 2.6.0 binary, Quicklisp+cl-ppcre); step 6
"Fresh-machine install (tools/install-pcl)" FAILED in ~3 s with exit code 2 —
BEFORE the core build (too fast for it), and the three later steps skipped.
The log is not readable without repo-admin auth (`403 Must have admin
rights`), so the exact error is not yet in hand.  NOT reproduced locally: the
installer PASSES with system perl + apt PPI 1.277 + a fresh Quicklisp in a
sanitized HOME (measured s439c), so the blocker is CI-image-specific.  Prime
suspect = the sbcl.org TARBALL binary + its `SBCL_HOME=$HOME/sbcl/lib/sbcl`
(a fresh Quicklisp `.sbclrc` may not make cl-ppcre visible to the runtime's
`asdf:load-system` under that binary, which the core build needs) — the exact
reproduction (install the sbcl.org 2.6.0 binary, not the debian one) was the
next step, interrupted for a break.  #494 stays behind a green run.

**s440 (2026-08-23): CAUSE FOUND AND FIXED — not SBCL.**  The installed `pl2cl`
died at compile: `Can't locate Data/Dump.pm` — three `Pl/*.pm` files imported
the non-core module for debug dumps, which every dev perl here has and a stock
runner lacks (reproduced on a bare perl 5.38.2 + `cpanm PPI Moo`; the
sbcl.org + Quicklisp setup PASSES).  Removed (core `Data::Dumper` helpers);
PPI ≥ 1.291 enforced by the installer and installed by CI with `cpanm`
(apt's is 1.277); CPAN test fixtures (Data::Dump, Try::Tiny) skip-guarded and
installed by CI; guard `Pl/t/core-deps-01.t`; `tools/ci-step` turns a failing
step's tail into a public annotation.  Stock-machine gate 166/5780 green
(bar the local xs rows); DECIDED §s440, session-log s440.  **THE SECOND CI RUN IS GREEN**: run 32650698636 on `7e6d1eb` (2026-08-23) — every
step, including the full gate (`tools/prove-core`) on the stock runner.  That is
**#282 (the fresh-machine property) DONE and #283 (CI) DONE**; the v0.1 tag now
waits only on #494 (the doc refresh on the tagged tree).  Watch a run without
`gh`: `curl -s https://api.github.com/repos/Percolisp/pcl/actions/runs?per_page=3`.

Then: fix what CI finds, #494's doc refresh on the tagged tree, tag
`v0.1.0` (`git tag -a v0.1.0 -m ... && git push origin v0.1.0`).
