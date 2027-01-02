# s557 -- RESUME AFTER THE SESSION'S END (the reviewing session; written 2027-01-02 about 03:05, when the owner ended s557)

Read `session-start.md` (one directory up) first, then this file.  `PAUSE-s557.md` is the running notes (every merge,
every ruling, every slip, with clock times).  This file is the short form and is NEWER than every section of it.

## Where main is

- **MAIN-READY-216 = s557y, code `800606fb5` (generation v2-26600), records on top (`37bcd7dcd` and the session-end
  commit); pushed.**  CI green through the s557w push (read 01:16); **the CI runs of the -215 / -216 push, of the
  round's push and of the session-end push are NOT YET READ**: read them first (`gh run list --limit 4`; BOTH
  workflows), then `tools/review-calendar.pl --done ci-read --session s558`.
- Gate 394 files / 14,356 rows `Result: PASS`; Rosetta 630 of 650; everyday 116 of 122; sweep 18,859 (s557y's, on a
  tree holding s557e + s557v + s557y).  **9 ordinary silent wrongs open** (`tools/task-triage.pl`): #8792 #8830
  (s557p), #8652 #8656 (fixed by s556j; 64 / 188 cells of `tools/closed-set/causes-import-facts.tsv` are keyed on them:
  s557p's step 0 re-runs that table, then they close), #9200 #9290 #9291 (s557x and its follow-up), #1206 (s557aa),
  #9270 (s557u).  #6710 is a tenth that waits on the owner.
- Merged in s557, MAIN-READY-205 .. -216: s556n (-205), s557a (-206), s556j + its fix (-207), s557d (-208), s557h
  (-209), s557k (-210), s557n (-211), s557q (-212), s557m (-213), s557e (-214), s557v (-215), s557y (-216); without a
  number: the designs s557b (raw slots), s557c (place lowering), s557f (the term reducer), s557g (a literal's readers),
  s557i (the instruments on -205), s557t and s556t2 (tools), s557w (the rows leg: 15 + 3 tasks closed),
  **s556z THE ROUND** (on MAIN-READY-197; its numbers are in CLAUDE.md "Test Status" and `docs/STATUS.md`).
- Open tasks 1,136 (1,156 at midnight).  MY NEXT FREE TASK ID: 9186.

## The owner's words in s557 (paraphrased)

- 2027-01-01, at the start: run as many subtasks as fit in memory and processor, as the previous sessions did.  That
  lifted the two-at-a-time default and the ask-first word of 2026-12-27 FOR s557 ONLY.  **s558 resumes the batches
  below and asks before launching more.**
- The generated-code decisions (`p-chain` #6760 with `docs/one-form-design-s553.md` 9 decisions 1-4, 6, 7; #7992;
  #6593's other half; #213's text half; #6725) are POSTPONED: they need a long talk.  Start nothing on them and do not
  re-ask each session; bring them up when the owner opens the subject.
- About 21:00: is the box really being filled?  It was not (load 10 of 16 cores, 9.6 GB of 13 free).  Since then: a
  launch is held only on a measurement (memory `feedback_measure_box_before_holding`), and `heavy.sh` has EIGHT slots
  (7 and 8 open at 9.5 / 10.5 GB of MemAvailable; the six-slot copy is `s513/heavy.sh.six-slot-s557`).
- 2027-01-02 about 02:55: finish the merge in hand (the round's records), then end the session.
- UNANSWERED, each asked once: the SUB FRAMES #233 (recommendation: a named switch); the heap cap, 16 or 8 GB; #6710
  as its own batch (the cure costs up to +37 % on the first run of one module; DECIDED s555 says the owner sees the
  cost before it starts).

## TWO BATCHES ARE READY AND UNMERGED: merge these first

Both are reviewed and accepted (my probes: `PAUSE-s557.md` 02:46).  Both change what the compiler emits and were swept
apart, so THE STACK RULE applies: one sweep over the pair before the second merges.

| batch | worktree (under `/home/bernt/pcl/.claude/worktrees/`) | tip | on | generation |
|---|---|---|---|---|
| **s557x** (#9200: the line register inside a literal's block) | `agent-ad9ef85a84d03bb23` | `b92d7ae23` | `ab66fa76f` (holds s557e, s557v; NOT s557y) | v2-26650 |
| **s557s** (place-lowering step 2: a list of places) | `agent-a550e06700e89aff6` | `27c6c07ff` | `a73872182` (holds s557e, s557v; NOT s557y, NOT s557x) | v2-26500 |

The order: (1) commit the task store on main; (2) `git -C <s557x worktree> -c rerere.enabled=false rebase main`, its own
command (conflicts expected only in the generation line, the three artifacts and `docs/session-log.md`: its number
wins, regenerate the three artifacts); ff-merge it on LOCAL main; (3) a NEW Opus agent resumes s557s in place from
`scratch/s557s/STOP.md` (or its report in `PAUSE-s557.md`): rebase over that main, its number wins, light bars (its
two place tables `--quick`, `Pl/t/place-list-01.t` and its targeted set with `Pl/t/form-rewrite-01.t` and
`Pl/t/caller-fidelity-01.t`, corpus-diff and emission-ab against main's SHA, ir-conform) and ONE full sweep
`--jobs 4` under `HEAVY_BOUNDED=1` (expected 18,861: main's 18,859 plus `or.t` 9 and 10); (4) ff-merge, ONE merge
gate as MAIN-READY-218 (`HEAVY_FRONT=1 HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh fable-gate218 leg
~/pcl-agent-scratch/s558/review/merge-gate-218.log ~/pcl-agent-scratch/s558/review/merge-gate.sh 218` after copying
`s557/review/` to `s558/review/` and changing the session name inside `status-bump.pl` and `merge-gate.sh`).
- At the merge: close #9200 (s557x); #165 #1008 #1353 #7873 #7875 #8141 #8422 (s557s); the cost-flag line for s557s
  goes into `docs/claude-md/REFERENCE.md` "The cost flags" (`map` over `$x || $y` 1.21 of main's time, `\($h{a}, $x)`
  1.19; element lists under `foreach` / `map` / `sort` 0.72 to 0.92; measured on a loaded box, exact timings owed to
  the quiet window).  s557s's companion note: `op/array.t` "arylen_p magic ..." reads fixed and was NOT traced.
- **s557x's FOLLOW-UP, to cut right after its merge** (same agent worktree knowledge: `scratch/s557x/STOP.md`): #9290
  (a lone expression in a literal that spans lines reports the statement's line: 49 of its 720 cells; one `(p-line N)`
  where the line differs, not inside `s///e` code), #9291 (plain code: the line is not put back after a block of
  several lines; 10 cells; measure the cost on a hot `map`, keep clear of the shapes `Pl/ClassicSort.pm` matches),
  #9292 (one-statement blocks, `if` bodies; 21 cells; rare).  My probe `scratchpad/p217` is gone with the session: its
  four differing lines were all #9290.

## Four batches stopped at the end: each is resumed IN PLACE by a NEW Opus agent from its STOP file

Every worktree below is KEPT.  A resume launch says: "You resume batch LABEL of the PCL project in the existing
worktree PATH (do not create a new one; `cd` there in every command).  Read `scratch/LABEL/STOP.md` there first, then
`briefs-and-rules-for-claude-subagents/s556/resume-after-kill.md` (the memory rules: ONE leg and ONE probe at a time,
no pipe behind a probe) and the batch's own prompt `s557/LABEL-prompt.md`."  `model: "opus"`, no `isolation`.

| batch | worktree | tip | on | generation | state and what is left |
|---|---|---|---|---|---|
| **s557aa** (#1206: a slice assignment wanted as one value) | `agent-a7f375c9a077fa67e` | `65e714dc7` | `7b5094afe` (holds v, w, y) | v2-26750 | BUILT, guarded (`Pl/t/aassign-01.t` 57, 58); 2,515 cells: 1,113 -> 2,490 equal; full gate 394 / 14,358 PASS on the tip; sweep 18,859 on a tip before s557y.  LEFT: rebase over s557x + s557s, ONE sweep, ir-conform, everyday; then my review probe and the merge.  At the merge the row `cpanxb/WWW-PGXN/t/dist.t` leaves `baselines/cpanxb-causes.tsv` by edit. |
| **s557u** (the interpolation tail, + #9270) | `agent-aa2c0d4750cb9636b` | `6e9e7e8a2` | `ab66fa76f` | v2-26550 | NOT READY.  Built and guarded: #9084 #2741 #5232 #7650 #8400 #6639 #9123 #9270, the #6662 refusal removed (duties 1, 2 done).  **OPEN REGRESSION OF ITS OWN, FIRST: `perl-tests/hexfp.t` lowers `0x1.p0` as a concatenation in 4 rows** (short texts pass; repro in its STOP.md).  #9270's 612 cells: main 310 equal / 297 silent, tree 594 / 18 (all #9242).  NEVER RAN: gate-set scan over both populations and the drop census (duty 3), the sweep, the full gate.  AGAIN: closed sets `--quick`, `interp-punct`, everyday (113 / 114 under load, new failures not named).  Filed #9240 #9241 #9242; DONE notes not written. |
| **s557p** (imports: #8830 #8792, + #781 #2779 #2053 #4324 #3820) | `agent-a20faaa556ed25b49` | `39d92574f` | `a73872182` (holds e, w, v; NOT y) | **its tree reads v2-26650 = s557x's number: it takes v2-26800 at its rebase** (reserved in its prompt: v2-26400) | ALL STEPS BUILT, guarded, committed (#3820 came in because without it HTTP-CookieJar fell from 9 ok to 0).  `import-facts` 1,935 -> 2,076 of 2,583, NEW 0, no cell from announced to silent (run before #3820 and the last commits; its 193 override cells re-run since).  On the tip: corpus-diff identical (111), lib 77 SAME, full gate 394 / 14,369 PASS (`logs/gate.log` 01:59; the run in `logs/F.log` at 01:28 FAILED first -- ask what it fixed between), sweep 18,859 clean, ir-conform 337 / 0, everyday 116.  OWED: closed sets `--quick` (its leg HUNG in the `term` table and was killed by me: #9185), Rosetta on the tip (629 on an older tip, `0193` a TIMEOUT), then after the rebase the artifacts, corpus-diff, the gate (main has s557y), the bars in the session log; then the `import-facts` table WHOLE so that #8652 #8656 can close; then my review probe.  AT ITS MERGE, rows by edit: `cpand-causes.tsv` 149, 150, 153 and `cpanrb-causes.tsv` 118 leave (find them by content: the numbers are of `ab66fa76f`); `cpanrc-causes.tsv` 207 (Test-Fork) is re-keyed to #9161.  Filed #9160 (rare, silent), #9161 (a hang: a `$SIG{CHLD}` handler that calls `wait` while PCL compiles). |
| **s557r** (the term reducer, steps 4 and 5) | `agent-acdffcd8c67c836f5` | `a2538effc` (code `f22d430cd`) | `800606fb5` (-216: holds e, w, v, y) | v2-26625 (main had passed its reserved v2-26450) | BUILT, guarded, recorded, both steps.  On the final code: gate 394 / 14,454 PASS, ir-conform 337 / 0, host-leak 30, everyday 116; the `term` table 3,164 -> 3,413 equal of 3,948, NEW 0.  Earlier shas: sweep 18,859 0 new on `60d9e8bf7` (before s557y), Rosetta 630 on `c91ceff6e`; `base/lex.t` was refused whole and compiles now (67 of 120 rows; six census drops keyed #9203).  OWED: Rosetta and closed sets `--quick` on the tip, a one-file run of `op/lex.t`, the compile cost (+6 % on a loaded box, equal on five large files timed in turn).  **AFTER s557x MERGES: rebase, a generation above s557x's, ONE sweep that holds both.**  It CONFLICTS with s557x in `Pl/ExprToCL.pm` and `Pl/PExpr/StringInterpolation.pm`: `scratch/s557x/rr.pl` in s557x's worktree resolves it; on the pair four `comp/parser.t` rows are fixed and the row about `qq/<newline>${...}/` is re-keyed to #9290.  Filed #9200 .. #9203; `fixed_by` on #1952 #2096 #5621 #5622.  Then my review probe. |

Merge order that follows from the files: s557x, s557s, then s557aa (runtime + one emitter line), s557r (over s557x),
s557u, s557p.  Each later one rebases and its sweep covers the ones before it.

## Rulings of s557 that are not yet work

- **#9184** (the internal half of #1427): an uncaught PCL-internal error prints ONE line `PCL internal error: TEXT at
  FILE line N.`, the backtrace only under `PCL_BACKTRACE=1`, exit status 1 kept, both runners taught in the same
  commit.  It is a RUNNER change and goes with the harness batch #8561 #8562 (companion `--all --quick` per batch).
- **#2638** (one FETCH fewer on a tied hash): MINE TO RULE -- a listed tie-log difference (then it closes with a line
  in `docs/not-supported.md`) or a bug.  Not ruled.
- The `substr.t` shortfall reads 45 against 46 in `baselines/row-shortfall.tsv` in five batches' sweeps: not traced,
  not edited.  One line of a rows leg.
- Held with reasons: term-reducer step 6 after s557r; place steps 3-6 after s557s (#9183, #9180, #9220 .. #9222 belong
  there); #4793 and #8790 after s557p (same files); #3414; the Exporter overlay-attribute alternative in #7300 (not
  written down yet); speed tasks need the quiet box.

## The calendar at the end (`tools/review-calendar.pl --due`)

DUE: `round-bench`, `round-board`, `round-companion-quick`, `round-companion-full` (graced for s558: the round s556z
ended 19 merges behind main; THE NEXT ROUND IS s558's INSTRUMENTS BATCH), the eleven samples and `closed-sets-whole`
(taken on -197), `sample-cpanrd`, `sample-cpandc`, `fresh-draw-cpanx`, `soak`, `speed-real-programs`.  The round's
proposal: a calendar row for the parse comparer (`tools/parse-compare/`, 13,926 statements, 0 mis-groupings), once per
round -- not added yet.

## THE QUIET WINDOW (exclusive, empty box), still owed

s555ad member 3's cost table; s553q's soak + bench; the timing runs of s555ab and s555y; s557b's raw / boxed timing
(`~/pcl-agent-scratch/s557/raw-slot/leg3.sh`; its worktree `agent-a24ba94089348a89d` is KEPT for it); the exact
timings of s557d, s557e and s557s.  The worktrees under `~/pcl-agent-scratch/s555/s553q`, `~/pcl-agent-scratch/s555ad`
and `agent-a6e25d28c67c4788c` (s555ab), `agent-a2a4e2e8f98560806`, `agent-a58677af50023fe80`,
`agent-a99931ed0e3fb3ee6` are kept for it.

## THE MACHINE

- No kill by memory in s557 (the watchdog `s513/memwatch.pl` ran the whole session: 0 kills; it dies with the
  session -- START it again first thing).  Load reached 30 on 16 cores with eight legs; Rosetta and everyday read one
  to three low on their FIRST run under that load every time and 630 / 116 on the second.
- `HEAVY.queue` is a history log; the live waiters are the `HEAVY.wait.*` tickets.  At the end: no leg of the
  session's is left running (check `cat ~/pcl-agent-scratch/s513/HEAVY.holder.*` and remove stale tickets).
