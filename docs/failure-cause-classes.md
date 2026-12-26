# Failure-cause classes — "how many of the failures are from what we don't support?"

**Ruled s486a (Fable), measured 2026-09-16.  The rule lives in
`tools/lib/PCLCauses.pm` (`cause_class`) and verbatim in `docs/DECIDED.md`
§s486a; this file explains it and records the first measurement.**

PCL blesses every known-failing row with a CAUSE (task #993 I3) — a task
number, a `docs/not-supported.md` anchor, a parking note.  Until s486a those
causes had never been **summed by class**, so the project could say *how many*
rows fail but not *why* in the one shape a reader actually asks for: is this a
queue of bugs, or is it the deliberate edge of the language PCL implements?

    tools/cause-census.pl             # the table
    tools/cause-census.pl --markdown  # the table for docs/STATUS.md
    tools/cause-census.pl --hygiene   # every `other` row: population, key, cause

## THE RULE

A blessed row (failing, diverging, or never produced) falls into EXACTLY ONE
class, decided from its CAUSE text by ONE function, `PCLCauses::cause_class`:

1. **`not-supported`** — the cause names a `docs/not-supported.md` section: an
   `NS:` anchor ANYWHERE in the text, or the literal `not-supported.md` citation
   (the spelling `baselines/perl-suite-expected.tsv` uses).  A row that ALSO
   names a task is still not-supported: with every filed bug fixed PCL would
   still fail it; the task owns the residue, not the row.
2. **`parked`** — `PARKED:` — a USER scheduling decision (pack/unpack today).
   Reported beside not-supported, never folded into it.
3. **`bug`** — a task number (`#NNNN`) and nothing of the above: the queue.
4. **`unexplained`** — no cause, or `UNEXPLAINED…` (= `has_cause` false).
5. **`perl-skip`** — `PERL-SKIP` (the board): perl skips the file too, so it is
   not a PCL failure; shown, and EXCLUDED from the share's denominator.
6. **`other`** — has a cause matching none of the above (today: `DECIDED "PCL
   has no PVBM"` ×7, `PCL does not model use strict refs` ×2, the s473t1
   shortfall notes).  A HYGIENE list the tool prints; it is expected to trend to
   zero, because a DECIDED divergence must carry the `NS:` section it rests on.

**The ORDER of the tests IS the rule.**  not-supported wins over a task number
for the reason in class 1; `unexplained` is decided first, so a row with no
cause can never be mistaken for `other`.  `has_cause` stays the single
definition of "attributed", so the `unexplained` count in the census is the
same number the three runners have printed since #993.

## The grammar (s531b; Fable ruling s531 #1)

**A cause is its LEADING MARKER and that marker's KEY; everything after the key
is the NOTE.**  `PCLCauses::parse_cause` reads it — `($class, $key, $note,
$legacy)` — and `cause_class` is its wrapper, so the class rule above and the
grammar are one function.

| the cell starts with | class | key | split (the board's line) |
|---|---|---|---|
| `#N ...` | `bug` | task N | ours |
| `UNREDUCED #N ...` | `unreduced` | task N, the OPEN task holding the hunt | ours |
| `NS:<id> ...` | `not-supported` | a `docs/not-supported.md` id (`ns-...`, read by `tools/ns-ids.pl`) | ruled |
| `PARKED:<id> ...` | `parked` | a not-supported id or a DECIDED label (`s485`): a USER scheduling decision | ruled |
| `PERL-SKIP ...` | `perl-skip` | — | perl's |
| `PERL-FAILS ...` | `perl-fails` | — (perl fails or TODO-fails the row too) | perl's |
| `HARNESS #N ...` | `harness` | task N (the board tooling: `run-dist-t.pl`, the scoreboard, the oracle; `cl/pcl-test.lisp` is PCL's product, so its bugs are `#N`) | harness |
| `UNEXPLAINED ...` | `unexplained` | — (the legal first-bless marker, #993) | — |
| `AFTER-ABORT <keyed marker> ...` | the inner marker's | the inner marker's: the key of the file's ABORT (s550d, #6371) | the inner marker's |

* **`AFTER-ABORT` (s550d, #6371)** marks a row behind an aborted top-level form
  (the board's recovery load) that fails ONLY because of what that form did
  not do -- a variable never set, a class never built, an object never made.
  It wraps one of the KEYED markers (`#N`, `NS:<id>`, `PARKED:<id>`,
  `UNREDUCED #N`, `HARNESS #N`), normally the cause the file's `*ABORT*` row
  carries: `AFTER-ABORT #6305 (the class was never built)`,
  `AFTER-ABORT NS:ns-b -- ...`.  `parse_cause` answers the INNER marker's
  class and key (and a fifth answer, 1), so every count by class places a
  consequence with the abort that caused it: fix the abort and the row is
  re-read, never filed as a bug of its own.  The gate checks the inner key
  like any key, and that the row's file HAS an `*ABORT*` row.  A keyless,
  legacy or nested inner marker is not in the grammar.  A row behind an abort
  that fails for a reason of its OWN keeps its own cause, without the marker.

* **The note is never classified.**  `UNREDUCED #4087 (looks like NS:caller)`
  is `unreduced`; `NS:ns-xs -- #233 ...` is `not-supported`.  That is what makes
  the KEY checkable: one marker, one key, one gate row
  (`Pl/t/verdict-register-01.t`).
* **A ruling and a task in one cell** keep s486a's order — the ruling is the
  class, the task is in the note: `NS:<id> -- #930 ...`.
* **A cell written before the grammar is LEGACY**: a task-first cell naming a
  ruling (`#930 (NS:Lvalue subroutines ...)`), `NS:` followed by a section
  TITLE, a marker-less cell (`partly #752`, `perl itself TODO-fails this
  row`), `PARKED: free text`, the `not-supported.md §...` spelling.  It is read
  by s486a's rule exactly as before — no population's census moved when the
  grammar arrived (measured over all five baselines: 0 class differences) —
  and `parse_cause` returns it with no key and `$legacy` set.  The validator
  calls a legacy cell red in a GATE population and counts it in a REPORT one.
* **The UNREDUCED dumping-ground guard**: its key must be an OPEN task that
  names the t-file; the CAUSES line prints the UNREDUCED count whenever there
  is one; `tools/cause-census.pl --hygiene` lists every UNREDUCED row with its
  task's age.
* `class_census` always reports s486a's six classes and adds `unreduced` /
  `perl-fails` / `harness` where they occur; `census_line` and the
  `--markdown` table print them only then, so a population that cannot spell
  them (the companion measures perl's verdict as a column of its own) keeps
  its line.  The share's denominator leaves out `perl-skip`, `perl-fails` and
  `harness`: those rows are not PCL's to answer.

## The KEY is checked: `Pl/t/verdict-register-01.t` and CLOSE-WITH-ROWS

A gate row (pure perl, ~1 s) checks every cause's **key**, never every
`#NNNN` in the note (432 board cells mention a closed task somewhere, mostly
as history; 21 had a bad key when it arrived):

* every cause is in the grammar (a legacy cell is red);
* every `NS:` / `PARKED:` id exists in `docs/not-supported.md` and is not
  RETIRED, and `tools/ns-ids.pl --check` is clean;
* every `#N` / `UNREDUCED #N` / `HARNESS #N` key is a file in the TREE's task
  store (`dot-claude-in-home-dir/tasks/pcl`) with an `id`, whose status is not
  `completed` / `done` (the store spells six statuses; a missing or id-less
  file is red);
* an `UNREDUCED` key's task names the t-file;
* an `AFTER-ABORT` row's inner key is checked like any key, and its file has
  an `*ABORT*` row on the board (s550d).

It is the GATE for the CPAN board (`baselines/cpan-board14-fails.tsv`) and,
since s556u (#8503), for the TASK KEYS of the companion's
`perl-suite-fails.tsv`: 231 of its rows had come to rest on closed, missing or
id-less tasks.  The companion's grammar and ids, and all of
`fail-baseline.tsv` and `row-shortfall.tsv`, are a REPORT — counts printed with
`note`, never a failing row — until #1836's batch moves them (ruling 8); the
closed keys left in those two are #8567's.  The task checks are authoritative in a
clone (CI, the merge) and ADVISORY (TODO rows) in a git worktree, whose store
is a checkout as old as its branch; `PCL_VERDICT_STRICT=1` makes them the gate
anywhere and `PCL_TASK_STORE=DIR` reads another store (the live one is
`~/.claude/tasks/pcl`).

**CLOSE-WITH-ROWS (Fable ruling s531 #3)** is what makes a closed-task gate row
safe: **a task is closed only in a commit that also leaves or re-causes every
row keyed on it**, on the strength of a one-file run.  The agent does it inside
its batch; the reviewing session's close-at-merge then finds no rows.  The
merge-order trap, named: batch Y adds rows keyed on T while batch X closes T —
Y's final rebase turns the row red and Y re-causes at the rebase (seconds, no
SBCL).  A task closed as a duplicate or superseded is the same event: its rows
move to the successor.

**Two records of one file must agree (s556u, #8502).**  A companion file with
NO PCL row carries its cause twice: its file-level row
(`perl-suite-expected.tsv` or a `*summary*` row) and its shortfall row, and the
census adds up the second one only.  `tools/cause-census.pl --hygiene` lists
the files where the two name different classes (DISAGREE).  The census also
names the files at the 500-row cap (CAPPED: `$PCLCauses::COMPANION_ROW_CAP`,
applied in `tools/run-perl-suite.pl`), whose rows are understated.

## The CPAN board: SKIP, the perl oracle, the split (s531b; rulings 4 and 6)

`tools/cpan-scoreboard.pl` runs every t-file under real perl too —
`tools/run-dist-t.pl --oracle-only`, from the dist root, with the same `@INC`
rule and the run's `PERL5LIB` — as its OWN timed call before the PCL run, so a
slow perl never eats the PCL run's timeout.  The answer is CACHED under
`~/.pcl-cache/oracle/` (`$PCL_ORACLE_CACHE`), keyed by the oracle perl's
version, the t-file's real path + size + mtime and the `@INC` / `PERL5LIB`;
the key cannot see a module installed on the box (which changes perl's skips),
so the round run passes `--refresh-oracle`.  `--no-oracle` turns it off.

* **File verdicts**: PASS / PARTIAL / FAIL / **SKIP**.  SKIP = PCL printed
  `1..0 # SKIP` AND perl skips the file too (#4160).  PCL skipping a file perl
  RUNS stays FAIL.  A SKIP file still writes its `*FILE*` row (the blessed
  `PERL-SKIP` row is its record), so `--diff` reports it neither FIXED nor
  LOST; the per-file table says SKIP; the run's bad count is FAIL alone.
* **The split** (`--causes <blessed rows>`; `tools/cpan-board.sh` passes the
  tree's own): per dist and in total, the run's failing assertion rows by the
  group of their blessed cause — **ours** (`#N`, `UNREDUCED`) / **ruled**
  (`NS:`, `PARKED:`) / **perl's** (`PERL-SKIP`, `PERL-FAILS`) / **harness** /
  **unblessed** (no blessed row) — and "+ M assertions never reached behind K
  whole-file rows (J of them ours)": a `*PLAN*` row's `ran M of N` hides
  N − M, a `*FILE*` row hides perl's own row count, a SKIP file hides none.
* **MISMATCH** lines: a blessed `PERL-SKIP` on a file perl runs, a blessed
  `PERL-FAILS` on a row perl passes — a report of the board run, never a gate,
  because perl's answer depends on the box.  A blessed row of another class
  whose description perl also fails prints as a `PERL-FAILS CANDIDATE`.
* **The aborted form (s550d, #6371).**  `tools/run-dist-t.pl` loads with
  RECOVERY (`docs/test-infrastructure.md`), so a die aborts its top-level form
  and the rows behind it run.  A file whose load aborted one or more forms
  gets ONE synthetic row,
  `dist  t-file  0  *ABORT*  aborted-forms:N: <first condition>  no aborted form`
  (the condition cleaned by `tools/lib/PCLRecovery.pm`, the companion's
  reading, so the text is stable between runs), and can never read PASS --
  nor SKIP: the die, not the skip, is its story.  **How `*ABORT*` and
  `*PLAN*` sit together: they are two independent keys.**  A file that aborts
  once and then runs every planned row (exiting with the TAP verdict) has
  `*ABORT*` alone; one that aborts and runs short has both (`*PLAN*` still
  says `ran M of N, rc R`); one that aborts and prints no row has `*ABORT*`
  beside its `*FILE*` row.  Each text is stable on its own, and `--diff`
  prints a `MISMATCH *ABORT*` line when the count or the first condition
  moves, as it does for a moved `*PLAN*`.  The cause of an `*ABORT*` row is
  the cause of its first abort -- usually the key the old `*PLAN*` / `*FILE*`
  row carried; the rows newly visible behind it are caused one by one, a
  consequence with `AFTER-ABORT <that key>`.  The reader GIVING UP (`; PCL
  recovery: unreadable form, stopping`) is written on the `*PLAN*` /
  `*FILE*` row's text (`..., unreadable-form: <why>`), and a file whose plan
  was met before it still gets that `*PLAN*` row -- never silence.  The split
  line adds `; K file(s) with an aborted form (J of them ours)`.
* `tools/cause-census.pl --by-id` is the ruled cost per not-supported id across
  the populations (the s521 review's "NOT IN THE PLAN" table, as a query).

## Where the classes are printed

`causes_line`'s third answer **is** `census_line`, so every runner that blesses
failing rows prints the split without holding a second reading of the column
(CLAUDE.md rule 11):

- `tools/sweep-diff.pl` — the perl-tests sweep
- `tools/run-perl-suite.pl` — the companion (perl's own `t/`), in the ROW DIFF
- `tools/cpan-scoreboard.pl --diff` — the CPAN board

so the question is answerable from any run, not only from `cause-census.pl`.

## The skip registry enters the DENOMINATOR

`cl/skip-registry.lisp` relabels a matched failing row as `ok # skip`
(`docs/test-skip-registry.md`).  Those rows are **not-supported FAILURES that
the sweep's headline fail count does not contain** — roughly 180 per run.  The
census's sweep denominator is therefore fails + registry-relabelled rows, read
from `.faillog/_status.tsv`'s registry column **when that column exists**, and
printed as

    registry: NOT COUNTED (no registry column in .../_status.tsv)

otherwise.  Never inferred, never zero by default: guessing zero understates
the not-supported share, which is precisely the number this file exists to
report.

## Weighting: KEY vs ROW

`baselines/fail-baseline.tsv` is a set of **keys** — (file, description) — and
one key can stand for several failing rows of a run (the sweep's Sep-6 log has
635 rows behind 488 blessed lines).  So:

- a run log under `.faillog/*.fails.tsv` present ⇒ **ROW-weighted**, joined on
  that key, and the tool prints the log's DATE, because that is the date of the
  measurement;
- no log ⇒ **KEY-weighted**, and the tool SAYS SO.

Both are legitimate; neither may be silently substituted for the other.  A run
row with no blessed row is **log/baseline drift** and is reported on its own
line, never folded into a class.

The other five populations are row baselines already, except the shortfall,
which is weighted by its **count column** (its unit is a row that was never
produced, not a file).

## The first measurement — 2026-09-16, main `4429126a`

`perl tools/cause-census.pl` (sweep row-weighted against the `.faillog` of
2026-09-06; 7 run rows have no baseline row):

| population | rows | not-supported | parked | bug | other | unexplained | perl-skip | not-supported + parked |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| perl-tests sweep | 635 | 268 | 69 | 291 | 7 | 0 | 0 | 53.1% |
| companion (perl's own t/) | 11,984 | 4,661 | 88 | 4,873 | 0 | 2,362 | 0 | 39.6% |
| CPAN board (14 dists) | 389 | 88 | 0 | 294 | 0 | 0 | 7 | 23.0% |
| companion XDIFF rows | 2,517 | 2,516 | 0 | 0 | 0 | 1 | 0 | 100.0% |
| shortfall: perl-tests | 12,213 | 267 | 0 | 104 | 0 | 11,842 | 0 | 2.2% |
| shortfall: perl's t/ | 444,439 | 55,393 | 417 | 388,107 | 0 | 522 | 0 | 12.6% |
| **all populations** | **472,177** | **63,193** | **574** | **393,669** | **7** | **14,727** | **7** | **13.5%** |

Registry: NOT COUNTED — the Sep-6 `_status.tsv` predates the column (s486b is
adding it).

**Read the per-population rows, not the total.**  The grand total is dominated
by one population — the `t/` shortfall's 444,439 rows, mostly a handful of
enormous generated files whose rows PCL never produced — so the 13.5 % at the
bottom says more about `t/op/` file sizes than about PCL.  The honest headline
is the sweep's **53 %** (the population PCL is actually measured against every
change) and the companion's **40 %**.

## Against Fable's hand measurement (s486, same day)

Fable measured this by hand with `grep` before the tool existed.  Every
population TOTAL reproduces exactly; three splits differ, and all three are the
hand measurement, not the tool:

- **sweep, +1 not-supported (268 vs 267).**  One row cites
  `not-supported.md 'use strict refs is not enforced'` without an `NS:`
  anchor.  The hand grep looked for `NS:`; the rule takes the spelling too.
  (The `NS:`-first / task-then-`NS:` decomposition, 148 + 119, matches
  exactly.)
- **sweep, `bug` 291 vs 232 / `other` 7 vs 67.**  59 rows read
  `partly #752 (…)`; the hand pass treated the hedge as uncitable, the rule
  reads the task number.  291 − 59 = 232 and 7 + 59 + 1 = 67 reconcile it
  exactly.
- **companion + `t/` shortfall, a `PARKED:` row read as `bug`/`other`.**  Same
  family: a cause carrying both a parking note and a task.  Totals identical
  (companion 11,984; `t/` shortfall 444,439 over 138 files either way).

Two counts in the brief's table are file counts the tool measures differently
and reports directly: the XDIFF population is **112** registered files with
**113** distinct files in the row baseline (the row file has a file the reason
file does not — task #1783), and the shortfall's file counts split by class
rather than by hand-grouped buckets.

## Hygiene: the `other` class must trend to zero

`--hygiene` lists them.  Today: 7 rows, two cause texts, both
`DECIDED … "PCL has no PVBM"` (`perl-tests/ref.t` and `postfixderef.t`).  A
DECIDED divergence is a not-supported decision; it should cite the
`docs/not-supported.md` section it rests on, and then it classifies itself.

## See also

- `docs/DECIDED.md` §s486a — the rule, verbatim, as the one-grep index entry
- `docs/test-debugging-runbook.md` §4 — the FIX-vs-REGISTER decision tree that
  produces these causes in the first place
- `docs/test-skip-registry.md` — the registry whose relabels join the
  denominator
- `docs/STATUS.md` — the user-facing copy of the table
