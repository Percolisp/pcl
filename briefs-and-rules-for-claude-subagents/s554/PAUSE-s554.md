# s554 -- running notes (newest section last)

Started 2026-12-24 from `session-start.md` and `s553/resume-after-stop.md`.  Main at the start: records tip
`cc63bb24f`, code MAIN-READY-162 `8499c9ba1`, generation v2-21550.

## START (2026-12-24)

- **The owner at the start:** continue; the machine is ours, as many tasks as needed (for this session).
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 22 due, 1 soon of 33 -- session s554, MAIN-READY-162`.
  DUE: round-board, round-companion-quick, round-companion-full, sample-pwc, sample-pwcin, sample-cpanr (all `grace
  s554`: the round s553r, resumed first), mechanism-cluster (3 flagged clusters without a design task:
  static-import-facts, shipped-module-surface, lexical-cell-identity), sample-cpanrb, sample-cpanx,
  fresh-draw-scripts (10 of 6 sessions), fresh-draw-input (9 of 6), parser-review (26,690 of 24,000 lines),
  task-sweep (11 of 10), sample-cpand, fresh-draw-cpand (2 of 2), scaling-map, closed-sets-quick,
  closed-sets-whole, mechanism-read, ppi-upstream, ci-read, worktree-cleanup.  SOON: soak.  No BROKEN row.
  `Pl/t/review-calendar-01.t` passes at the start.
- **CI:** green on the tip `cc63bb24f` and on -162's push; the scheduled install matrix of 2026-12-21 green.
  `--done ci-read --session s554` run.
- **PPI pull request #459:** no new comment since 2026-12-12.  Upstream: the maintainer MERGED four more of his own
  ports on 2026-12-22 / 23 -- #494 (`v1 =>`), #492 (`_` as a hash key / before `=>` / as a sub name), #488 (a comment
  between a quote operator and its delimiter), #490 (`<...>` after `unlink` and friends); OPEN: #489 (a regex after a
  block's `}`), #486 (`${$}`), #480, #483.  My reading is unchanged: no rebase batch until his ports are in.
  `--done ppi-upstream --session s554` run.
- **The heavy queue:** `HEAVY.holder` held four lines of the stopped session (s553e-alone, s553g-5gate, s553i-compq,
  s553r-board-c); all four pids dead; removed by hand.
- **STEP 6: THIS IS A REVIEW SESSION** (pieces due: the round; fresh-draw-scripts; fresh-draw-input;
  fresh-draw-cpand; parser-review; task-sweep = six).  No NEW fix batch is launched.  What waits is finished first
  (step 4); then the due reviews in the order of their overshoot: fresh-draw-scripts, fresh-draw-input,
  parser-review, task-sweep (its second half needs the round's baseline edits in), fresh-draw-cpand.

## The stopped batches RESUMED IN PLACE (five new Opus agents; launch messages = `s554/resume-launches.md`)

- **s553r THE ROUND** (stays on `a73a4de95` = -162): board chunks c b a g, closed sets `--record`, companion quick +
  full, the samples cpanr / cpanrb / cpanx / pwc / pwcin, the rows owed; `--done` lines with `--session s554`.
- **s553g** (-163, v2-21600): rebase on main's records tip, the four bars, the six PWC programs alone base / tree,
  `MERGE-READY`; it writes `~/pcl-agent-scratch/s554/TIP-s553g`.
- **s553e**: the `CPAND-ROWS` commit.  RULED: Fondation `04-priority.t`'s row leaves; Mooish-Base `base.t` stays
  keyed #6710 if pass 2 is identical; the two TIME-only files get no cause row.
- **s553i** (v2-21800): STACKED on s553g's tip; the early steps first, then the bars on the rebased tip; writes
  `TIP-s553i`.
- **s553h** (v2-21700, or v2-21900 when s553i is under it): members 3 4 5 6 now; 1 and 2 when s553g's tip is
  announced; final bars stacked on s553i.
- NOT YET LAUNCHED: the instruments batch **s554i** (after -163 is on main: it measures the train's tip, the round
  measures -162; IDs 7280-7299; `{{SAMPLE}}` = none -- the round has the worked samples, the fresh draw gets its
  own brief); **s553q** (the tip bench + the one-hour soak: when -163 is on main and the round's exclusive legs
  leave room).

## The owner's question: is SBCL's blow-up known upstream, and do we send it?

- Answered: the FAMILY (compile time / memory superlinear in one function) is known and taken report by report
  (Launchpad 313226 Won't Fix, 2032030, 1886818; the study's section 3.1 list); the SPECIFIC leak s553c found (an
  LVAR keyed in the fasl output's EQ table) has no report I could find in one search.  RECOMMENDED: send that one,
  after a re-run of the repro on the newest SBCL and one more tracker search; it goes out under the owner's name.
  NOT ANSWERED YET by the owner.

## The calendar's `mechanism-cluster` row served; the fresh draws of the script kinds briefed

- **Three design tasks filed** (IDs 7300-7319 are the reviewing session's this session): **#7300**
  `static-import-facts` (one import record per `use` line, an explicit "not known"; first step = a closed-set
  table `import-facts`; asking perl stays opt-in, the owner's s552a ruling), **#7301** `shipped-module-surface`
  (NOT a design: the guard #7071 + two data moves; holds the two questions left; #7071 needs no word of the
  owner), **#7302** `lexical-cell-identity` (the storage decision in the Binder's record, no renames; to the
  owner before any batch, after place-lowering #7072; the fresh-cell half may go alone).  The calendar row
  reads `0 of 1 ... (6 flagged, each has one)`: 19 due.
- **`s554/s554d-prompt.md`** = #6881 as the two overdue fresh draws (IDs 7320-7339): `PWC-Z` (half A's scripts
  whose only filter word is `$0`, both sides started as `prog.pl` from its own directory; the start is PROVED on
  a program of our own before the build, a difference stops the batch with a QUESTION) and `PWC-FED` (kind 2
  fed).  **RULED: the input is the first of FIVE fixed vectors under which perl admits the program and its
  output differs from the no-input run** -- nobody picks an input per program; "the challenge's own example"
  (s550's wording) is not automatable without reading each program.  Thresholds fixed in the brief: 93 % or more
  = the fixes carry, 86 % or less = each draw pays again.  Half B stays reserved for the exit.
