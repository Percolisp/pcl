# s553d -- THE FRESH DRAW OF KIND 3 (`CPAN-R2`): the first run, by the same rule, of CPAN distributions nobody has read.  It is the ONE measurement `docs/where-we-are-s553.md` (e) names as telling "converges" from "plateaus" from "diverges" (#6880), and the check the method has owed since s545 (`docs/method-review-s550.md` section 5).  TOOLING, a build, ONE run and a census: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX.  Task IDs **6970-6989**.  No generation.

You are an EXECUTION agent (the current Opus as pinned by the launcher is accepted, today `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  **FIRST ACTION:** write your exact model id into `$W/scratch/s553d/MODEL.txt`.  `$W` = `git rev-parse --show-toplevel` (a NEW isolated worktree; your cwd resets between bash calls: `env -C "$W"` / absolute paths).  FIRST `git -C "$W" rebase main` (alone in its command, no pipe; check the exit status); write the sha and the generation into `scratch/s553d/STOP.md` before you edit anything and keep that file current after EVERY step (an agent cut off is resumed from it by another agent).  You NEVER set a task `completed`, never push, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Perl for every script (no `unless`).

**READ FIRST, in this order:** `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE (THE PROBE RULE; HEAVY SLOTS); `s553/PAUSE-s553.md` bottom-up (the box, the queue); `s547/s547a-prompt.md` WHOLE with its AMENDMENT 1 and `s548/s547a-run-order.md` WHOLE (the rule of kind 3 and how its one run was taken: THEY ARE YOUR RULE, word for word, except where this file changes a clause); `docs/rosetta-plan.md` section 9 WHOLE and section 10a's ruling on the reserved half; `docs/where-we-are-s553.md` (c) and (e); `docs/method-review-s550.md` section 5.

## What changes against kind 3's rule (everything else holds as written there, with AMENDMENT 1, the drift pass and the accepted readings)

1. **The frame is THE SAME FILE**: the index kind 3 fetched on 2026-12-05 and kept (`<cpanr dir>/frame/02packages.details.txt.gz`; its sha256 is in `baselines/cpanr-corpus.tsv`'s header).  Check the sha256 first.  If the file is gone or its hash differs: STOP and report -- a newer index is another frame, and the comparison with half A needs this one.  No new fetch of the index.
2. **The order is THE SAME** (ascending sha256 of `cpanr-s547:<name>`).  **The part walked is B1 = first hex digit 8, 9, a, b.**  **B2 = c, d, e, f stays RESERVED**: never fetched, read, run, counted by name or listed (it is the next fresh draw).  Half A is not walked again.
3. **Refused by name before any fetch, counted by reason**: `board`, `perl-core` (as kind 3), and **`seen-as-dep`**: a distribution that a CPAN-D closure loaded as a dependency (section 10a: Moo is one; the closures' own files name them -- `CLOSURES.tsv` / the manifest's `# dep:` lines of `baselines/cpand-corpus.tsv`).  Its code has run under PCL and fixes were read from it, so it is not an unread unit.
4. **The walk's bounds are kind 3's**: the first 150 admitted, or everything admitted among the first 1,500 candidates of B1 walked; at most two per author directory.  Clauses 5 (the kind), 6 (admission; the taint switch of AMENDMENT 1; three perl runs agree), 7 (the number), 8 (confinement) as written.  A new corpus descriptor `cpanrb` (label `CPAN-R2`) over the ONE recipe -- its own home directory through a `PCLPaths` function, its own confined cache root, `baselines/cpanrb-corpus.tsv`, `cpanrb-causes.tsv`, `cpanrb-history.tsv`.  The descriptor differs from `cpanr`'s in its name, its label, its digits and the third refusal; if it needs more than that, the recipe is being copied: stop and say what.  The frame file is READ from kind 3's directory (or hard-copied with the hash checked), never fetched.
5. **WHEN the one run is taken: as soon as the build, `verify` and the warm-up are done.**  On YOUR worktree's base (the code of MAIN-READY-155 `51f0cc23`, generation v2-20900, as rebased at your start); you do NOT rebase onto a later main before the run, and you say in every quotation which code the number is of.  The drift pass just before it, as the run order rules it.  **ONE run**, confined, a fresh `--outdir`, `--record` from a clean tree, an EXCLUSIVE leg (`heavy.sh s553d-run bench LOG CMD`; kind 3's took 40 minutes) -- queue it ONCE, when everything before it is done, and nothing else exclusive.  A run that is cut is reported, never repeated on your own.
6. **`CPAN-R2: n of N distributions identical to perl` and its `files:` line go into STOP.md BEFORE any differing file is opened**, with the reading by the thresholds below.

## The reading, FIXED HERE before the run (the reviewing session)

Half A of the same order, by the same rule: first run **46.3 %** (63 of 136, on MAIN-READY-136), last run **77.8 %** (105 of 135, on -144; 16 of its 30 failing distributions fail only for a listed reason).  With N about 135 one standard deviation of a share near these is about 4 points.

| CPAN-R2's first run | reading |
|---|---|
| **70 % or more** | the fixes CARRY to units they were not made from: for this kind the work converges, and half A's score is a fair description of an unread distribution |
| **55 % or less** | each draw brings its own causes: half A's 77.8 % describes half A only |
| between | decided by the census below: mostly listed and already-open keys = a plateau at the listed share; mostly new keys = the tail is long and each draw pays again |

You do not move these thresholds and you do not argue the number: you report it and the table below.

## The census (after the run; the reducer first, as kind 3's member 4)

Every differing distribution is read (nothing left unread), ONE row each in `baselines/cpanrb-causes.tsv` in the grammar of `docs/failure-cause-classes.md` (the leading marker with its key; `Pl/t/verdict-register-01.t` reads the file if the descriptor registers it as the others are registered).  Per failing distribution, its FIRST cause with:
- **class**: silent / loud / tidy / "the TAP verdicts are perl's, a comment or diagnostic line differs";
- **ORIGIN**, the column the review needs -- exactly one of: `open-key` (a task that was OPEN before your run: name it; say if a batch in flight holds it -- s552h #6485 #334 #6709 #6708, s552i #6706 #6707 #6592 #1718 #6842, s553a #6787 #6786 #6791, s553b #6780 #6783 #6788 #6789 #6784 #6781); `fixed-key` (a task CLOSED before your run whose symptom this is again: the fix did not carry -- these come to the reviewing session by name at once, as a `QUESTION:` is not needed, in the report's first lines); `listed` (a `docs/not-supported.md` entry: its `ns-` id); `new` (nothing in the store or the list had it: file it -- ORDINARY gets a task with a reproducer of your own, `triage` and `frequency`; a rare one gets a task with `frequency: rare`; no new `docs/not-supported.md` entry in this batch, the reviewing session lists at the merge); `harness` (ours: the runner, the confinement, the admission).
- THE SUMMARY TABLE: failing distributions by origin (count and share), and beside it the same split of half A's FIRST census (`git show cac032ad:baselines/cpanr-causes.tsv`, 40 keys) as far as its rows allow.
- The build's table of counts as section 9b has it, and the twenty modules that refuse the most distributions.

NO FIX of anything the census finds, however small: a cause is a row and, if new, a task.  A neighbour found by a probe is not chased (THE PROBE RULE).

## Records

`docs/rosetta-plan.md`: a new sub-section **9g "The fresh draw (CPAN-R2, s553d)"** (or the next free letter of section 9) -- the rule as applied, the build's counts, the number with the code it is of, the reading by the thresholds above, the origin table; `docs/DECIDED.md` `## s553d`; `docs/session-log.md` `## Session s553d`; the lines for CLAUDE.md "Test Status" / Quick Reference, `docs/STATUS.md` and for `docs/where-we-are-s553.md` (e) IN YOUR REPORT (you edit none of those three).  Every new code file through `tools/tag-license`.

## Bars

`prove tools/t/rosetta-corpus.t tools/t/everyday-smoke.t` after every tooling commit; `Pl/t/verdict-register-01.t`, `Pl/t/no-hardcoded-paths-01.t`, `Pl/t/license-tag-01.t` and the baseline bar files after every baseline commit; `tools/rosetta-corpus --corpus cpanr verify` still rc 0 (kind 3's corpus untouched); **the FULL gate once at the end** (`PCLXS_DIR=~/pclxs tools/prove-core -j8 Pl/t/` through `heavy.sh s553d-gate leg`).  No sweep, no companion, no board.

## The box, the neighbours

The box is the project's alone.  Beside you: s552h (at its bars, merging soon as MAIN-READY-156), s552i, s553a (it owns two exclusive ten-minute soak legs), s553b, later s553c.  Bounded legs through `~/pcl-agent-scratch/s513/heavy.sh LABEL leg LOG CMD`; the build's fetch is one request at a time and light; the admission (perl only, confined) is ONE bounded leg, or slices of one.  Confined PCL processes: one at a time, your own cache root (#5880).  Your exclusive leg is the run and nothing else; from the moment it is queued no bounded leg of anybody starts, so queue it only when you are ready to take it.  A fetched file's text never enters the repository or your report: a distribution is named by its name.

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason); model id; any `fixed-key` rows by name; **`CPAN-R2: n of N` and its files line exactly as the tool printed them, the code they are of, and the reading by the table above**; the origin table beside half A's first census; the build's counts; tasks filed (numbers, frequency); every bar with its log's END line; what you did not run or could not verify, plainly.
