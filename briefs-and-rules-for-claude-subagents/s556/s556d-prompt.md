# s556d -- THE FRESH DRAW OF KIND 1 THAT CAN BE READ (`PWC-A2`): plain scripts of the Weekly Challenge's half A that stand BEHIND the cap of five per author (#8458 part a; `docs/method-review-s556.md` section 12 and "What changes" line 8).  TOOLING, a build, ONE run and a census: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX.  Task IDs **8465-8484**.  No generation.

You are an EXECUTION agent (the current Opus, `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  **FIRST ACTION:** your exact model id into `$W/scratch/s556d/MODEL.txt`.  `$W` = `git rev-parse --show-toplevel` (a NEW isolated worktree, never `/home/bernt/pcl`; your cwd resets between bash calls: every command is `cd "$W" && ...`).  FIRST `git -C "$W" rebase main` (alone in its command, no pipe; read `$?`); write the sha and the generation into `scratch/s556d/STOP.md` before you edit anything and keep that file current after EVERY step (an agent cut off is resumed from it by another agent).  You NEVER set a task `completed`, never push, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Perl for every script (no `unless`); perl text never goes into a Bash command (Write tool under `$W/scratch/s556d/`).  Tasks through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle; `triage`, `frequency`, `found_by`, `mechanism` with reasons).

**READ FIRST, in this order:** `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE (THE PROBE RULE; HEAVY SLOTS); `s556/PAUSE-s556.md` bottom-up (the box, the queue, the 21:03 ruling on exclusive legs); `s554/s554d-prompt.md` WHOLE (the last fresh draws of the Weekly Challenge: THE MODEL of this brief -- its build, its drift pass, its run order, its census and its records hold here word for word except where this file changes a clause); `docs/rosetta-plan.md` section 7a WHOLE (THE RULE of the first sample), 7b, 7c, 7i and 8j; `docs/method-review-s556.md` sections 5 and 12; task #8458.

## The rule (7a word for word, except these clauses)

1. **The pin, the half, the order, the static filter, the admission (three perl runs agree), the drift pass and the confinement are the first sample's** (`tools/rosetta-corpus --corpus pwc`): the same clone at the same pin `a0c5b733` (check it; a moved pin = STOP and report), HALF A only (first hex digit 0-7; half B is never read, run, counted by name or listed: it is RESERVED for the exit check), ascending order key.
2. **The kind is the first sample's**: a text the static filter does not refuse (4,778 of half A).
3. **`seen` is refused first, counted**: a candidate that any earlier manifest names (`baselines/pwc-corpus.tsv`, `pwcin-`, `pwcz-`, `pwcfed-corpus.tsv`).  Its text was read and fixes were made from it.
4. **A FRESH cap of TWO admitted per author** (the cap counts this draw only: the authors are the first sample's, their programs are not).  **The first 300 admitted in the order, or all if the half runs out.**
5. A new corpus descriptor **`pwcb`, label `PWC-A2`**, over the ONE recipe (`tools/lib/PCLRosetta.pm`: as `pwcz` / `pwcfed` were added) -- its own directory through a `PCLPaths` function, its own confined cache root, `baselines/pwcb-corpus.tsv`, `pwcb-causes.tsv`, `pwcb-history.tsv`, registered for `Pl/t/verdict-register-01.t` as the others are.  The descriptor differs from `pwc`'s in its name, its label, the `seen` refusal and the cap; if it needs more than that the recipe is being copied: stop and say what.
6. **WHEN the one run is taken: as soon as the build, `verify` and the warm-up are done**, on YOUR worktree's base as rebased at your start (say in every quotation which code the number is of; no rebase before the run).  **ONE run**, confined, a fresh `--outdir`, `--record` from a clean tree, as a **BOUNDED leg** (`HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s556d-run leg LOG CMD`; the s556 ruling: NO exclusive leg beside the train -- the round measured PWC-A the same way).  The box is loaded: a program that ends TIMEOUT in the run is run ALONE once more afterwards (one bounded leg, the tool's one-program form) and the report gives BOTH numbers, the run's as printed and "with the programs that time out only under load"; the recorded history row is the run's.
7. **`PWC-A2: n of N identical to perl` goes into STOP.md BEFORE any differing program is opened**, with the reading by the thresholds below.

## The reading, FIXED HERE before the run (the reviewing session)

The first sample, same half, same rule: first run **81.8 %** (386 of 472, on MAIN-READY-129), last run **97.0 %** (458 of 472, on -179; the two it lost since are time-outs at the limit).  With N near 300 one standard deviation of a share near 95 % is about 1.3 points.  WHAT THIS DRAW CAN AND CANNOT SAY, written before it: its programs are unread, its AUTHORS are not (each has five programs in PWC-A, and a fix made from five scripts of one hand may carry to that hand's next two more easily than to a stranger's).  It answers "do the fixes carry to unread scripts of read authors"; an unread-author draw of this kind exists only in half B.

| PWC-A2's first run | reading |
|---|---|
| **93 % or more** | the fixes CARRY to scripts they were not made from: for plain scripts the work converges and PWC-A's score describes an unread script of these authors |
| **86 % or less** | each draw brings its own causes, even from the same hands: 97.0 % describes PWC-A only |
| between | decided by the census: mostly listed and already-open keys = a plateau at the listed share; mostly new keys = each draw pays again |

You do not move these thresholds and you do not argue the number: you report it and the table below.

## The census (after the run; the reducer first: `tools/rosetta-corpus --corpus pwcb reduce`)

Every differing program is read (nothing left unread), ONE row each in `baselines/pwcb-causes.tsv` in the grammar of `docs/failure-cause-classes.md`.  Per failing program its FIRST cause with the **class** (silent / loud / tidy / time-out) and the **ORIGIN**, exactly one of: `open-key` (a task OPEN before your run: name it, and say if a batch in flight holds it -- s556a #7402 #8331; s556b #7742 #8143; s555ae #7562 #7563; s555ad #7743); `fixed-key` (a task CLOSED before your run whose symptom this is again: these come FIRST in your report, by name); `listed` (a `docs/not-supported.md` entry: its `ns-` id); `new` (nothing had it: file it with a reproducer of your own, `triage`, `frequency` -- ordinary or rare by the evidence -- `found_by`, `mechanism`); `harness` (ours).  THE SUMMARY TABLE: failing programs by origin (count and share) beside the same split of PWC-FED's census (8j).  The build's table of counts as 7b / 7i have it (walked, static, seen, cap, perl fails, nondeterministic, admitted; how many authors).

NO FIX of anything the census finds: a cause is a row and, if new, a task.  A neighbour found by a probe is not chased (THE PROBE RULE).

## Records

`docs/rosetta-plan.md`: a new sub-section **7j "The fresh draw that can be read (PWC-A2, s556d)"** -- the rule as applied, the build's counts, the number with the code it is of, both readings of clause 6, the reading by the thresholds, the origin table; a note in #8458 (part a done; part b, the one-liners census, stays open); `docs/DECIDED.md` `## s556d` at the top; `docs/session-log.md` `## Session s556d`; the lines for CLAUDE.md "Test Status" / Quick Reference, `docs/STATUS.md` IN YOUR REPORT (you edit neither).  Every new code file through `tools/tag-license`.

## Bars

`prove tools/t/rosetta-corpus.t tools/t/everyday-smoke.t` after every tooling commit; `Pl/t/verdict-register-01.t Pl/t/no-hardcoded-paths-01.t Pl/t/license-tag-01.t` and the baseline bar files after every baseline commit; `tools/rosetta-corpus --corpus pwc verify` still rc 0 (the first sample untouched).  NO full gate (the reviewing session's merge gate runs it), no sweep, no companion, no board.

## The box

12 GB, 16 cores, the project's alone tonight; beside you up to eight agents and the reviewing session's merge gates.  Everything of yours longer than about ten seconds is a bounded leg through the queue, ONE at a time; read the last line of `~/pcl-agent-scratch/s513/HEAVY.queue` after queueing (never "(exclusive)").  Confined PCL processes: one at a time, your own cache root (#5880).  A fetched file's text never enters the repository or your report: a program is named by its number.  When you wait for a leg, wait for it; do not end your turn with work owed.

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason); model id; any `fixed-key` rows by name; **`PWC-A2: n of N` exactly as the tool printed it, the code it is of, the second number of clause 6, and the reading by the table**; the origin table; the build's counts; tasks filed (numbers, frequency); every bar with its log's END line; what you did not run or could not verify, plainly.
