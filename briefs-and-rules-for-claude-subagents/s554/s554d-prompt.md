# s554d -- THE FRESH DRAWS OF THE TWO SCRIPT KINDS, by the widened recipe (#6881): (1) `PWC-Z`, the scripts that name `$0`, both sides started under ONE script name; (2) `PWC-FED`, the input scripts FED an input chosen by a rule.  They are the calendar rows `fresh-draw-scripts` (10 of 6 sessions) and `fresh-draw-input` (9 of 6), and the check the method owes for kinds 1 and 2: do the fixes made from PWC-A / PWC-IN carry to programs nobody ran?  TOOLING, two builds, ONE run each and a census each: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX.  Task IDs **7320-7339**.  No generation.

You are an EXECUTION agent (the current Opus as pinned by the launcher, today `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  **FIRST ACTION:** your exact model id into `$W/scratch/s554d/MODEL.txt`.  `$W` = `git rev-parse --show-toplevel` (a NEW isolated worktree; your cwd resets between bash calls: `env -C "$W"` / absolute paths).  FIRST `git -C "$W" rebase main` (alone, no pipe; check `$?`); the sha and the generation into `scratch/s554d/STOP.md` before you edit anything; that file is kept current after EVERY step.  You NEVER set a task `completed`, never push, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.  Perl for every script (no `unless`).

**READ FIRST, in this order:** `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE (THE PROBE RULE; HEAVY SLOTS; the task fields); `s554/PAUSE-s554.md` (the box, who runs); task #6881; `docs/rosetta-plan.md` sections 7a-7c and 8a-8d WHOLE (the two rules you widen: THEY ARE YOUR RULE, word for word, except where this file changes a clause) and 9l (how a fresh draw was read: `s553/s553d-prompt.md` is the model of this brief); `docs/method-review-s550.md` section 7 item 3; `tools/lib/PCLRosetta.pm` around the corpus descriptors (`pwc`, `pwcin`: ONE recipe, a descriptor per sample).

## What is the same for both draws

1. **Source, pin, candidate rule, order key: section 7a's, unchanged** (the clone s544c fetched; NO new fetch -- if the clone is gone or its head is not the pin `a0c5b733...`, STOP and report).  **HALF A only** (first hex digit of the order key 0-7).  **Half B stays RESERVED for the exit**: never read, built, run, counted by name or listed.
2. Each draw is a NEW corpus descriptor over the ONE recipe, with its own manifest, cause table and history (`baselines/<name>-corpus.tsv`, `-causes.tsv`, `-history.tsv`), its own confined cache root, a fresh author cap of FIVE, the first 500 admitted of the half in the order or all it admits.  A descriptor differs from its parent's in its name, its label, its kind test and the one widened clause; if it needs more than that the recipe is being copied: stop and say what.  The old samples (`pwc`, `pwcin`) are not touched: `tools/rosetta-corpus --corpus pwc verify` and `--corpus pwcin verify` still rc 0 at the end.
3. **No program of an old sample enters a new one**: a candidate that `baselines/pwc-corpus.tsv` or `pwcin-corpus.tsv` names is skipped (`seen`, counted).  By the kind tests below none should be; the count proves it.
4. Admission: section 7a clause 5 as it stands today (three perl runs agreeing in STDOUT and exit status, the 64 MB cap, `ulimit -f`, `perl-fails` refused, the drift pass before the run), every execution confined (`PCLConfine`), one confined PCL process at a time.  The warm-up as 8a clause 7: a record, never a lever.
5. **THE ONE RUN of a draw**: as soon as its build, `verify`, the warm-up and the drift pass are done, on YOUR worktree's base as rebased at your start (say in every quotation which code the number is of; no rebase before a run).  Confined, a fresh `--outdir`, `--record` from a clean tree, an EXCLUSIVE leg (`heavy.sh s554d-run-<name> bench LOG CMD`; PWC-A's took five minutes) queued ONCE.  A run that is cut is reported, never repeated on your own.  A program that reads TIMEOUT is run again ALONE on the warm cache and BOTH results are reported; the number is the one run's.
6. **The number goes into STOP.md BEFORE any differing program is opened**, with its reading by the thresholds below.  You do not move the thresholds and you do not argue the number.
7. Nothing of a program enters the repository or your report: names, digests, counts; a task's reproducer is rewritten to the mechanism.

## Draw 1: `pwcz`, label `PWC-Z` -- the scripts that name `$0`

- **The kind**: a candidate belongs when the static word filter refuses it AND the ONLY word of the list its text matches is `$0` (`PCLRosetta::static_words`, as `input_kind_refusal` does it for the input words).  A candidate that matches another word too is refused and counted by that word.
- **The widened clause**: every execution of the program -- the three admission runs, the drift pass, perl's side and PCL's side of the run -- starts it under ONE script name: the file is named `prog.pl` in a directory of its own, the cwd is that directory, the command names it `prog.pl` (no path).  The admission's "copy at another path from another cwd" keeps its meaning: another directory, the same name, started the same way.  A program whose output still differs between the two places is refused as `path-dependent`, as today.
- **BEFORE THE BUILD, the start is proved on a program of our own** (`print "$0\n"; print __FILE__, "\n";` and the same through `use FindBin` only if the filter's list lets FindBin through): perl and PCL (`./runpcl`-style, as the corpus runner starts it, confined) must print the same.  **If they differ, that is a finding, not a harness detail: write it down, file it (ORDINARY if a plain `$0` differs), and STOP with `QUESTION:` in STOP.md and your report -- the reviewing session decides whether the run is taken.**

**The reading, FIXED HERE before the build.**  PWC-A, the same order, the same half, programs without the word: first run **81.8 %** (386 of 472, on MAIN-READY-129), last run **96.8 %** (457 of 472).  With N near 200 one standard deviation of a share near 95 % is about 1.5 points, near 85 % about 2.5.

| PWC-Z's first run | reading |
|---|---|
| **93 % or more** | the fixes CARRY to scripts they were not made from; PWC-A's score is a fair description of an unread script |
| **86 % or less** | each draw brings its own causes: 96.8 % describes PWC-A only |
| between | decided by the census: mostly listed and already-open keys = a plateau at the listed share; mostly new keys = the tail is long |

A cause that is `$0` itself (what the variable holds, how a usage line spells it) is counted in the number as any other and named in the origin table as ONE line of its own.

## Draw 2: `pwcfed`, label `PWC-FED` -- the input scripts, FED

Kind 2's sample ran every script with no arguments and an empty STDIN; 655 of its 989 candidates failed under perl itself, 159 of them asking for input.  The ruling of s550 was to feed them "the inputs their challenges give".  **RULED now (the reviewing session, s554), so that no one chooses an input per program:** the input is taken from a FIXED LIST OF VECTORS by a rule; whether it is the challenge's own example is not the point -- the contract is that PCL does what perl does with the same input.

- **The kind**: section 8a clause 2 unchanged (refused by the filter, every matched word an input word).
- **The vectors**, tried in this order for every candidate, each as (arguments; STDIN), STDIN given as a FILE redirected, never a terminal:
  - V1: arguments `3 1 4 1 5 9 2 6`; STDIN the same eight numbers on one line.
  - V2: arguments `5`; STDIN the line `5`.
  - V3: arguments `perl weekly challenge`; STDIN the one line `perl weekly challenge`.
  - V4: no arguments; STDIN three lines: `3 1 4 1 5 9 2 6`, `perl weekly challenge`, `5`.
  - V5: the ONE argument `10 20 30`; STDIN empty.
- **The widened clause**: a candidate's input is the FIRST vector under which perl ADMITS it (clause 5: exit 0, some output, three runs agreeing) AND its output differs from its own output with no input (empty arguments, STDIN `/dev/null`; a perl failure with no input counts as "differs") -- so the input was read.  A candidate no vector admits is refused, counted by the reason of V1 (`perl-fails`, `no output`, ...) and, if every vector admitted it with the no-input output, as `input-unread`.  The vector's number is a column of the manifest; both sides of the run get exactly that vector.
- A candidate already in `pwcin-corpus.tsv` is NOT skipped here by clause 3 above if its vector changes its output: it is then a different run of a program whose no-input run was worked.  Count these apart (`also-in-pwcin`) and give the number BOTH ways in the report: all N, and N without them; **the reading uses N without them**.

**The reading, FIXED HERE.**  PWC-IN: first run **95.0 %** (230 of 242, on MAIN-READY-133), last **97.5 %** (236 of 242).

| PWC-FED's first run (without `also-in-pwcin`) | reading |
|---|---|
| **93 % or more** | the fixes carry; a script that takes input behaves as one that takes none |
| **86 % or less** | reading input is its own source of causes |
| between | by the census, as above |

## The order of the work

Draw 1 whole (tooling, the `$0` proof, build, warm-up, run, the number, census, records committed) BEFORE draw 2 starts: one sample question at a time (#6881).  If the box's exclusive queue holds you for more than an hour, draw 2's TOOLING and BUILD (perl only) may proceed; its run still comes after draw 1's census.

## The census (after each run; the reducer first)

Every differing program is read (nothing left unread), ONE row each in the draw's cause table in the grammar of `docs/failure-cause-classes.md` (the leading marker with its key; register the file where the other samples' tables are registered so `Pl/t/verdict-register-01.t` reads it).  Per failing program its FIRST cause with **class** (silent / loud / tidy / a comment or diagnostic line only) and **ORIGIN**, exactly one of: `open-key` (a task OPEN before your run: name it; say if a batch in flight holds it -- s553g #7090 #7091 #7050 #6850 #6848 #860; s553i #6974 #6996 #6984 #6995 #6860 #6884; s553h #6849 #7000 #6972 #6977 #6997 #6999 #7001); `fixed-key` (a task CLOSED before your run whose symptom this is again -- these come to the reviewing session BY NAME in the report's first lines); `listed` (a `docs/not-supported.md` entry: its `ns-` id); `new` (file it: `triage`, `frequency` + reason, `found_by: census`, `mechanism` + reason, a reproducer of your own); `harness` (ours).  THE SUMMARY TABLE per draw: failing programs by origin (count and share), beside the same split of the parent sample's FIRST census as far as its rows allow.  The build's table of counts as 8c has it.

NO FIX of anything, however small.  A neighbour found by a probe is not chased (THE PROBE RULE).

## Records

`docs/rosetta-plan.md`: new sub-sections **7i "The fresh draw of kind 1 (PWC-Z, s554d)"** and **8j "The fresh draw of kind 2 (PWC-FED, s554d)"** (or the next free letters) -- the rule as applied, the build's counts, the number with the code it is of, the reading by the thresholds, the origin table; `docs/DECIDED.md` `## s554d` (the vectors' ruling; what each number settled); `docs/session-log.md` `## Session s554d`; #6881 gets its DONE note.  IN YOUR REPORT, not edited by you: the lines for CLAUDE.md "Test Status" / Quick Reference and `docs/STATUS.md`; the rows proposed for `baselines/review-calendar.tsv` (a `sample-pwcz` and a `sample-pwcfed` row shaped like `sample-pwc`); the exact lines `tools/review-calendar.pl --done fresh-draw-scripts --session s554 --commit <sha measured>` and the same for `fresh-draw-input`.  Every new code file through `tools/tag-license`.

## Bars

`prove tools/t/rosetta-corpus.t tools/t/everyday-smoke.t` after every tooling commit; `Pl/t/verdict-register-01.t`, `Pl/t/review-calendar-01.t`, `Pl/t/no-hardcoded-paths-01.t`, `Pl/t/license-tag-01.t` and the baseline bar files after every baseline commit; the old samples' `verify`; **the FULL gate once at the end** (`PCLXS_DIR=~/pclxs tools/prove-core -j8 Pl/t/` through `heavy.sh s554d-gate leg`).  No sweep, no companion, no board.

## The box, the neighbours

The box is the project's alone today.  Beside you: s553r THE ROUND (it has the box's first priority; it runs EXCLUSIVE companion and sample legs -- among them ONE run each of `pwc` and `pwcin` on the code of MAIN-READY-162, which are not yours and do not replace yours), s553g / s553i / s553h (bounded legs: gates, sweeps), an instruments batch later.  Bounded legs through `~/pcl-agent-scratch/s513/heavy.sh LABEL leg LOG CMD`, in the background, ONE of yours running or queued at a time; the admission (perl only, confined) is one bounded leg or slices of one.  Your exclusive legs are the two runs and nothing else; before queueing one read `HEAVY.holder` -- from the moment it is queued no bounded leg of anybody starts.  Your confined cache root is your own (`PCL_CONFINED_DIR`, #5880).

## Final report (SHORT)

`MERGE-READY: <sha>` first (or `NOT MERGE-READY` + the reason, or `QUESTION:`); model id; any `fixed-key` rows by name; any NEW ORDINARY SILENT wrong by task number; **per draw: the line exactly as the tool printed it, the code it is of, the reading by its table**; the origin tables beside the parents' first censuses; the builds' counts; tasks filed (numbers, frequency, mechanism); every bar with its log's END line; what you did not run or could not verify, plainly.
