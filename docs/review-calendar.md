# The review calendar -- which standing review or measurement is due

**What it answers:** *what does this project owe itself today?*  Many duties here end in no merge: the round, a fresh
draw of a sample, a review of a layer, the method review.  They were remembered by the reviewing session, and several
slipped (`docs/method-review-s553.md` section 4).  Now each is a row of `baselines/review-calendar.tsv` with a trigger the
repository can answer, and `tools/review-calendar.pl` computes what is due.

```bash
tools/review-calendar.pl            # the table, DUE first, and the line REVIEW-CALENDAR: N due, M soon of K
tools/review-calendar.pl --due      # the DUE slugs only
tools/review-calendar.pl --check    # exit 1 when a row is at TWICE its threshold, or broken
tools/review-calendar.pl --done method-review --session s556 --commit SHA
```

It is run at the start of every session (`briefs-and-rules-for-claude-subagents/session-start.md`); the guard
`Pl/t/review-calendar-01.t` runs `--check` in every gate: strict on main and in CI, advisory in a git worktree.

## Why a trigger never reads the clock

A gate that fails because a day passed is wrong: nothing changed.  One that fails because three sessions were logged or
24,000 lines of the parser changed says something about the work.  So the same commit always gives the same answer.

| trigger | what is counted |
|---|---|
| `sessions` | the current session less the session of `last` |
| `merges` | the MAIN-READY number of HEAD less that of the commit of `last` |
| `lines PATH...` | lines added + removed under the paths, from the commit of `last` to HEAD |
| `history FILE` | the MAIN-READY number of HEAD less that of the newest row of a `*-history.tsv` |
| `cluster` | flagged clusters of `tools/task-triage.pl --mechanisms` that no open task of mechanism `design` names; never fails the guard (the tool takes 13 s and `--check` leaves it out) |
| `event TEXT` | nothing: a reminder under the table, never DUE |

- **The current session** is the highest `sNNN` among the headings of `docs/session-log.md`, those of `docs/DECIDED.md`
  and the running notes `sNNN/PAUSE-sNNN.md`.  The first two agree today (s553) but get a session's heading only with its
  first merge, so at a session's START they still name the last one; the notes file is there from its first minute.
  Three digits: `s1202` in a heading is a batch named after a task.
- **A merge** is a MAIN-READY number, read from the commit subjects: every number from 100 to 155 is in one (`DECIDED.md`
  lacks 25 of them, the session log six, HISTORY two), and the highest number so read equals the one `CLAUDE.md` states at
  157 of the last 160 commits that touched it.  A merge without a number (tools, docs) is not counted.  A run recorded inside
  a batch before its merge reads one merge older than it is.
- **The merge gate's own rows** are run on the batch's code tip, whose history knows only the merge before, and recorded by
  the commit `MAIN-READY-N: ...`.  Such a row is merge N's, unless a commit between the two names a number in between: one
  gate may carry several merges (MAIN-READY-207 .. -210, #9182), but a run on an older merge recorded later stays as old
  as its commit.
- **DUE** at the threshold, **SOON** at 75 % of it, and the guard fails at **twice** it.

## A row

The columns are explained at the head of the table.  To add one: a slug, one line of what is read or run, the trigger, a
threshold with its origin (below), and `where` = the document that holds the result and the brief or tool that runs it.
Every path in `where` must exist (the guard); `?PATH` marks a file that a batch in flight builds: the row is `n/a` until
it is there.  A row whose `last` nobody knows says `unknown` and is printed as never dated, not as fine.

**When a review lands**, `--done` writes the session and the commit it MEASURED (not the one that recorded it) and ends
the row's grace.  A `history` row is dated by the run's own `--record`.

**When the guard fails**: do the review, or give the row a grace, `sNNN REASON`: the reviewing session's decision, and it
ends with that session.  The threshold is not raised: how long the project may go without the review has not changed.

## The thresholds

| row | threshold | from |
|---|---|---|
| `round-*`, `sample-*` | 4 merges | the round's rule, "after every 3-4 merges" (DECIDED s519, s523); that the worked samples go with it is the practice of s550 and s551r |
| `merge-*` | 1 merge | the merge gate records both (s550) |
| `fresh-draw-cpanr` `-cpand` `-cpanx` | 2 sessions | DECIDED s553: one fresh draw per worked kind per two sessions |
| `fresh-draw-scripts` `-input` | 6 sessions | the reviewing session, s553 (2026-12-23), settling the batch's question: the two script kinds stand at 96-97 % with a thin tail (`docs/method-review-s550.md`: where a kind stops), and five kinds at two sessions each would ask for two or three draws a session while the instruments batch takes ONE sample; a wider recipe (#6881) comes before their next draw |
| `method-review` | 3 sessions | the owner, s545: every two or three |
| `closed-sets-*`, `mechanism-read` | 1 session, 4 merges | the owner's ruling and the briefs of s553 |
| `ppi-upstream`, `ci-read`, `worktree-cleanup` | 1 session | the memory notes the rows name |
| `parser-review` | 24,000 lines | **a guess**: what the same files changed between the last two looks (s386 to s525: 24,075) |
| `codegen-review` | 10,000 lines | **a guess**: s386 to s526, 10,669 |
| `runtime-review` | 33,000 lines | **a guess**: there was one review only; from the duplication census (s411) to it, 33,194 |
| `speed-real-programs` | 35,000 lines | **a guess**: between the speed reviews of s509 and s540, 35,626 |
| `soak` | 4,000 lines of the runtime and `lib/` | **a guess** |
| `scaling-map` | 2 sessions | **a guess**: the instruments batch runs it every session; one may be missed |
| `task-sweep`, `not-supported-audit` | 10 sessions | **a guess**: no record states a cadence |

The parser row is `Pl/*.pm` less the seven files of the code-generation row; `Pl/Parser2.pm`, which lowers statements too, is there.

## Worked example: the tree of 2026-12-23 (s553, MAIN-READY-157)
```
DUE    fresh-draw-scripts     9 of 2 sessions; last s544 6d6ff8a4; docs/rosetta-plan.md section 7; briefs-and-rules-for-claude-subagents/s553/s553d-prompt.md (the model)  [grace s554 never drawn again since; #6881 (widen the recipe) belongs before the next draw; the reviewing session decides]
DUE    fresh-draw-input       8 of 2 sessions; last s545 80038ff9; docs/rosetta-plan.md section 8; briefs-and-rules-for-claude-subagents/s553/s553d-prompt.md (the model)  [grace s554 never drawn again since; #6881 (widen the recipe) belongs before the next draw; the reviewing session decides]
DUE    round-board            13 of 4 merges; last s551 5b51d05b; docs/cpan-board-failure-review-s521.md; briefs-and-rules-for-claude-subagents/s547/s547r-prompt.md  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    round-companion-quick  13 of 4 merges; last s551 5b51d05b; baselines/perl-suite-run.tsv; tools/run-perl-suite.pl --all --quick --jobs 4; briefs-and-rules-for-claude-subagents/s547/s547r-prompt.md  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    round-companion-full   13 of 4 merges; last s551 5b51d05b; baselines/perl-suite-notrun-stamps.tsv; tools/run-perl-suite.pl --all --jobs 4 --bless-stamps; briefs-and-rules-for-claude-subagents/s547/s547r-prompt.md  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    sample-pwc             13 of 4 merges; last run 5b51d05b; docs/rosetta-plan.md section 7; tools/rosetta-corpus --corpus pwc run --record  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    sample-pwcin           13 of 4 merges; last run 5b51d05b; docs/rosetta-plan.md section 8; tools/rosetta-corpus --corpus pwcin run --record  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    sample-cpanr           13 of 4 merges; last run 5b51d05b; docs/rosetta-plan.md section 9; tools/rosetta-corpus --corpus cpanr run --record  [grace s554 unrounded since MAIN-READY-144; the round s553r is planned after the merge train; the reviewing session decides]
DUE    sample-cpand           6 of 4 merges; last run 996eb7a8; docs/rosetta-plan.md section 10; tools/rosetta-corpus --corpus cpand run --record
DUE    parser-review          25,858 of 24,000 lines; last s525 c3706d71; docs/parser-review-s525.md
DUE    task-sweep             10 of 10 sessions; last s543 b4d401bd; docs/DECIDED.md s543c; briefs-and-rules-for-claude-subagents/s543/s543c-prompt.md
ok     soak                   2,628 of 4,000 lines; last s552 3ff5d35e; docs/soak-test.md; baselines/soak-baseline.tsv; tools/soak.pl
ok     speed-real-programs    21,243 of 35,000 lines; last s541 c1fe4930; docs/cpan-runtime-comparison-s541.md; tools/board-timing.pl --run
ok     runtime-review         16,589 of 33,000 lines; last s525 6eb33b12; docs/runtime-review-s525.md
ok     sample-cpanrb          2 of 4 merges; last run 6fd36bf6; docs/rosetta-plan.md section 9l; tools/rosetta-corpus --corpus cpanrb run --record
ok     sample-cpanx           2 of 4 merges; last run 54fda568; docs/rosetta-plan.md section 11; tools/rosetta-corpus --corpus cpanx run --record
ok     fresh-draw-cpand       1 of 2 sessions; last s552 4dba1024; docs/rosetta-plan.md section 10; briefs-and-rules-for-claude-subagents/s551/s551f-prompt.md
ok     scaling-map            1 of 2 sessions; last s552 a6a4fe53; docs/scaling-review-s552.md; tools/scaling-probe.pl
ok     codegen-review         2,311 of 10,000 lines; last s526 a8f0166d; docs/codegen-review-s526.md
ok     merge-rosetta          0 of 1 merges; last run 0ccf7822; docs/rosetta-plan.md; tools/rosetta-corpus run --record
ok     merge-everyday         0 of 1 merges; last run 2ee6f58f; docs/everyday-battery.md; tools/everyday-smoke.pl --record
ok     fresh-draw-cpanr       0 of 2 sessions; last s553 f3ae4efb; docs/rosetta-plan.md section 9l; briefs-and-rules-for-claude-subagents/s553/s553d-prompt.md
ok     fresh-draw-cpanx       0 of 2 sessions; last s553 ea508f84; docs/rosetta-plan.md section 11; briefs-and-rules-for-claude-subagents/s553/s553x-prompt.md
ok     method-review          0 of 3 sessions; last s553 c37680f7; docs/method-review-s553.md
ok     ppi-upstream           0 of 1 sessions; last s553; dot-claude-in-home-dir/memory/project_ppi_pr459_maintainer_review.md
ok     ci-read                0 of 1 sessions; last s553 6dcd07c7; dot-claude-in-home-dir/memory/feedback_read_ci_before_next_merge.md
ok     worktree-cleanup       0 of 1 sessions; last s553; dot-claude-in-home-dir/memory/feedback_remove_old_worktrees.md
n/a    round-bench            never dated: `last` is unknown; last unknown; tools/bench-exec.pl; docs/DECIDED.md
n/a    closed-sets-quick      instrument not present (tools/closed-set/run-all); last s544 79a8decf; docs/closed-set-reads-s543.md; ?tools/closed-set/run-all --quick  [grace s554 the driver lands with s553t: mark this row done at its merge]
n/a    closed-sets-whole      instrument not present (tools/closed-set/run-all); last -; docs/closed-set-reads-s543.md; ?tools/closed-set/run-all --record
n/a    mechanism-read         instrument not present (docs/task-mechanisms.md); last unknown; ?docs/task-mechanisms.md; tools/task-triage.pl --mechanisms
n/a    mechanism-cluster      instrument not present (docs/task-mechanisms.md); last -; ?docs/task-mechanisms.md; tools/task-triage.pl --mechanisms
n/a    not-supported-audit    never dated: `last` is unknown; last unknown; docs/not-supported.md; tools/ns-ids.pl --list
REVIEW-CALENDAR: 11 due, 0 soon of 33 -- session s553, MAIN-READY-157

NOT COMPUTED -- do it when it happens:
  after a merge is pushed: read the push's CI run before the next merge; CLAUDE.md's numbers and docs/STATUS.md together; remove the batch's worktree -- docs/STATUS.md
  before a tag: the container test, the install matrix, the README's speed table and docs/STATUS.md re-measured -- tools/t/install-container.t; .github/workflows/install-matrix.yml
  after a change to the installer, a foreign library, a system call or vendor/: the install matrix and a macOS leg (#2196: there is none yet); the SBCL floor test when the floor is touched -- tools/t/install-container.t; tools/t/sbcl-floor.t
  when vendor/PPI is refreshed: the canary with the installed PPI; tell the owner first when the dependency list changes -- Pl/t/ppi-bugs-registry-01.t; tools/vendor-ppi
  after a change to the test harness or a runner: the companion --all --quick in that batch -- docs/claude-md/REFERENCE.md
  when the subset freeze ends: widen the CPAN board (paused s543); the perf batch every second or third session (s515; speed is outside the freeze) -- docs/supported-subset.md
```
