# s545 -- HAND-OVER at the session's end (2026-12-02 01:0x; the USER: "end of session, continue tomorrow") -- NEXT ACTION for the next reviewing session

**THE FIRST THING THE NEXT SESSION DOES: resume the three batches stopped on order (section 2), in the merge order b -> c, then give d its run order.**  The USER's standing word of the night: the machine is the project's alone, do whatever is best to get the work done.  Open points for the USER are short (section 1) and none of them blocks the work.

Verify first that nothing runs (`pgrep -af 'sbcl|prove|sweep|run-perl-suite|rosetta-corpus'`, `cat ~/pcl-agent-scratch/s513/HEAVY.holder*`) and read CI (`gh run list`).  Main = `origin/main` = CODE **MAIN-READY-131 `b71c3dcd`** (generation **v2-18200**) + record commits.  Numbers = CLAUDE.md "Test Status": gate 382 files / 12,767 rows PASS, sweep 18,834, EVERYDAY 116 of 122, ROSETTA 626 of 650, **PWC-A 386 of 472**, triage 17 ordinary + 106 rare.  The session in order: `s545/PAUSE-s545.md` and `docs/session-log.md` "Session 545".

## 0. What changed about HOW WE WORK (read before briefing anything)
`docs/method-review-s545.md` (the USER ordered it: fixing one by one "will never work") and the USER's rulings on it (`docs/DECIDED.md` `## s545`):
- **THE MAIN LOOP IS A SAMPLE OF A KIND OF REAL PROGRAM**: the rule of the draw fixed first, ONE confined run, a census of every failure (silent first; the reducer shrinks them first), fix the causes that break two or more programs, list the rare, a fresh draw as the check.  The live order of kinds: the s545 block at the top of `docs/plan-post-s433.md` section 1.
- **No probing of neighbouring spellings around a fix** (one probe: the shape the fix could break).  The reads against perl's source (#5801-#5804) only where a sample shows the family.
- **THE CONTRACT**: a difference from perl that `docs/not-supported.md` does not list is a bug (written into that file, `supported-subset.md` 2, `STATUS.md`).
- **STANDING**: every two or three sessions a look from the META level, measured, for the USER (next due about s547-s548; its first question: did kinds 2 and 3 converge like the first two?).
- **A QUESTION IS NOT AN ORDER**: answer, recommend, wait -- and report only a state just read.

## 1. WITH THE USER (none blocks; say them in one message at the opening)
| what | where it stands |
|---|---|
| the review's decisions 4-7 | put to the USER 00:3x with DEFAULTS, not answered -- the defaults are in force until the USER says otherwise: (4) the companion `--all --quick` at EVERY code merge, (5) lighter per-batch bars (the everyday and Rosetta runs at the merge gate only), (6) tools: the reducer now (in s545d), the parse check once as a measurement (in s545d), the unverified notice deferred, (7) Weekly Challenge half B stays unread for the exit |
| the sandbox | KEPT by the reviewing session in the USER's absence (20:16), told, not objected to; one commit (`394007b0` before the rebase) -- no longer droppable without rebuilding the sample |
| the s544 one-line confirmations | still unanswered: `\K` / `\b{wb}` / `\g{-N}` IN; the Rosetta corpus is 650; the flip.t row (one sweep row given up on purpose: it passed only on an unconditional warning) |
| declared references (#332) | done in s545a on the USER's question "can a rewrite solve it"; the frozen subset document still lists them among constructs proposed OUT (section 7's line): tell the USER, do not edit the frozen target unasked |

## 2. THREE BATCHES STOPPED ON ORDER (resume each IN ITS WORKTREE with a FRESH Opus agent on its STOP.md -- the shape is `s545/resume-1201c.md`; an agent cut by the usage limit is different: that one is resumed in place by SendMessage)

| label | worktree (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | state |
|---|---|---|---|
| **s545b** (the sample's two large causes + #5882; v2-18300; IDs 6000-6019, used 6000 6001) | `agent-a736696885744b012` | `4b3154b4` on `bee1fb0a`, clean | **ALL THREE MEMBERS FIXED.**  #4282: not BEGIN blocks -- every `use`'s IMPORT ran a second time at the exit-time build; that build now evaluates nothing at compile time; `done_testing` prints a plan only when none was printed.  #5881: branch (i), **perl's own Test2 stack runs, no shim**, by three generic fixes (`$self->{+CONST}` under strict read the key as a string; a module's INIT / CHECK / END block ran in package `main`; on a cold cache the deferred module build re-ran imports and undid a BEGIN-time wrap) + a string eval inside an END block.  #5882: `is_deeply` flattens its arguments.  Bars taken: PWC-A BEFORE 386 of 472, ROSETTA 626, sweep 18,834 GATE clean, ir-conform 337 / 0, corpus-diff 3 files, emission-ab 59 SAME.  **OWED: the board one-file leg re-taken (it had no END line at the stop: 54 of 82 SAME), PWC-A AFTER, EVERYDAY, the companion `--all --quick` (harness: `cl/pcl-test.lisp`), the full gate, the records (drafted in scratch), the three tasks closed with their rows.**  Filed #6000 (`can_ok` / `isa_ok` under Test2::V0), #6001 (the clock, below) -- both uncommitted in main's store: they go in with its merge. |
| **s545c** (the sample's seven small causes; v2-18400; IDs 6020-6039, none used) | `agent-a26511304ca9ddf60` | `21584d19` on `bd11b41e`, clean | **ALL SEVEN MEMBERS CODE-DONE, each with its guard row.**  #5884 (`()` in an inherited-context position emitted one hole: ONE helper), #5888 (`$h{@_}`), #5886 (`%V` by the definition), #5887 (`use builtin qw/.../` through the one word-list reader), #5889 (a no-op `lib/diagnostics.pm`: perl's own needs a 152 KB eval that exhausts the heap; listed), #5890 (a `local` in a C-style for's init: the hoist), **#5885 PORTED** (perl's merge sort, about 170 lines of Lisp; the brief's three timed shapes pass; generic-path variants +6.8 % / +9.3 % on the FIRST version, then optimised).  **OWED: the re-bench of the optimised port (the rule written before it: flag over 5 %, revert and LIST over about 10 %), the final bars (a full gate and a sweep were RUNNING at the stop, started 00:46 / 00:50: judge each by its END line), the wide A/B for member 1, PWC-A BEFORE -> AFTER, the records (drafts in scratch), the tasks' DONE notes.**  It merges SECOND: after s545b's merge it gets "main is now <sha>", rebases, keeps v2-18400, regenerates the artifacts, re-takes what a `cl/` + `Pl/` change of main invalidates. |
| **s545d** (the next KIND: scripts that refer to input; tooling + census; IDs 6040-6099, none used) | `agent-a9a338d7992442109` | `b272af35` on `97e182f9`, clean | Member 0 DONE (the corpus `pwcin`, tool tests green, Rosetta proof 626 of 650).  Member 2: the REDUCER is in `tools/rosetta-corpus reduce` + `tools/lib/PCLReduce.pm`, its tests pass (287 rows); **its proof leg was at 50 of 103 at the stop (the first 28 reductions byte-identical to the prototype's): judge it by its END line, else re-take it.**  Member 1 (the build) NOT started; member 3 (the blind parse check) prepared, not run.  **NOTHING of the new sample has been read or executed.**  **ITS ONE RUN WAITS for the reviewing session's message "main is now <sha>: take the run" AFTER s545b AND s545c have merged** (so the first sample's causes do not fill the second's list). |

**THE RULING ON #6001 (the reviewing session, for s545b's AFTER run and for every later run of the sample):** 24 sample programs print Test2's `# Seeded srand with seed 'YYYYMMDD' from local date` to STDOUT, so their expected output is valid only on the day it was recorded (2026-12-01) -- the admission's three runs cannot see a dependence on the DAY.  The fix is the runner's ENVIRONMENT, not the corpus's membership: the corpus runner sets `T2_RAND_SEED` to a fixed value for BOTH sides (perl's expectation and PCL's run), and the 24 programs' expected outputs are re-recorded under it (perl only, confined; the manifest's hashes for those 24 change by edit, keyed #6001, the rule written into `docs/rosetta-plan.md` 7a).  Check first what perl prints under the variable (the note's text names its source) and that PCL's Test2 run prints the same.  THE HISTORIC NUMBER `PWC-A: 386 of 472` (2026-12-01, MAIN-READY-129) STANDS AS MEASURED; BEFORE on today's base must still read 386 under the new environment (all 24 fail there anyway: Test2 did not run) -- if it does not, stop and report.  The same hole exists for any program that prints the date: add to the admission ONE more perl run under a faked clock only if a cheap way exists on the box (none is installed: do not add a dependency); otherwise the drift pass at each run names such programs and they are judged `drifted`, not `differ`.  s545d's admission meets the same hole: tell its resumed agent.

At each merge: the review (probes perl -> main -> tree: the shape each fix could break; NO neighbour hunt), the rebase over records, `~/pcl-agent-scratch/s545/review/merge-gate.sh N` through `heavy.sh` (full gate + Rosetta; a failure of `Pl/t/use-base-phase-01.t` with empty output is #4904's flake: alone 3 of 3, then the gate again), **the companion `--all --quick` on merged main (`review/comp-quick-130.sh` is the shape; decision 4's default)**, the status script (`review/apply-131.pl` is the shape: CLAUDE.md is at 39,944 of 40,000 characters after the closing state sentence -- the next status edit must SHORTEN the paragraph first: the state sentence and the head are the places), STATUS, the session log, the PAUSE notes, memory, the marker `~/pcl-agent-scratch/s513/MAIN-READY-N`, CLOSE-WITH-ROWS, push, the CI run read before the next merge.

## 3. THE QUEUE after the three batches (`docs/plan-post-s433.md`, the s545 block)
1. s545d's run and census (kind 2) -> its fix batch.
2. Kind 3: a random sample of pure-Perl CPAN distributions' own tests (read PerlOnJava's tester first: the review's section 6).
3. A FIRST-RUN variant of every corpus instrument (cold script cache, through `pcl`); #4904 (four sightings; wants the pcl run's exit status in the row's diagnostics) and #5880 (the cache names its temp file by pid) ride with it.
4. A round for -129 .. and everything merged since (the board; the full companion with stamps).
5. #5807 the README proposal (it carries the contract sentence).
6. Found by the study agents, NOT filed, NOT checked on main: a sub whose last statement is a `my sub` declaration returns a value (perl: the empty list; silent); `my $x,;` with a captured `$x` refused; a `local` in a returned ternary arm refused; `IO::Handle->ioctl` recurses and overflows the stack instead of the tidy not-supported die (`method/wp4/probes/ioctl.pl`).  Probe each once on main; ordinary -> a task, rare -> a listed entry.

## 4. Rules for every brief from now on (the night's additions)
* THE BOX RULE (at most TWO legs per batch; a queued leg verified alive within a minute; records while legs run).
* **The binding constraint is the account's usage limit, not the box**: five agents at once ran into it at 21:5x; four ran through the rest of the night.  An agent cut by it is resumed IN PLACE (SendMessage) after the reset.
* A program that may run away (a reduction candidate, a fetched program) is capped by `ulimit -v` in its own shell, **never by a cgroup limit expected to fire** -- the USER sees every kernel kill.
* Fetched programs: confined, one confined PCL process at a time (#5880), named by sample name only, their text never in the repository.
* A study agent cannot create a `REPORT.md` (the harness refuses it): ask for `REPORT.txt`.

## 5. Housekeeping
* Review task IDs used: 5808 (the method review; it stays `pending` until the USER has read the document: close it then).  5809 free; 5960-5979 reserved for the review and unused.
* `~/pcl-agent-scratch/s545/review/`: the probes of every merge (`p/`, `pa/`, `pc/`), the merge gates' logs (`legs/`), the status scripts, `SAMPLE-RULE.txt` (the rulings on the first sample, in order), `rekey.pl`.
* `~/pcl-agent-scratch/s545/method/wpN/`: the method review's work packages (2.4 GB under `wp3/`: its extracted trees are kept so s545d can re-run the reducer's proof on them).
* 105 agent worktrees; nothing was removed.
* #5806 (the process review) is absorbed by `docs/method-review-s545.md` section 2: close it with #5808.

## 6. ADDED 01:1x: s545c's own stop report (arrived after the hand-over was written)
* Its two legs that were running at the stop ENDED and STAND: the FULL gate 382 files / 12,777 rows `Result: PASS`
  (`scratch/s545c/legs/gate.log`, END rc=0 00:56:35) and the sweep TOTAL passing 18,834, GATE clean (`sweep.log`, END rc=0
  00:58:41) -- both on `21584d19`, before any rebase.  Also taken: corpus-diff 3 of 111, the wide A/B 68 of 2,047 DIFF /
  RCDIFF 0, gate-set scan base = tree, drop census 75 = 75, ir-host-leak 31.
* **TO REVIEW AT ITS MERGE (the expectation-rewrite rule): it REWROTE `Pl/t/rename-binder-01.t` row 16** -- the row sorted
  numbers against a reference's ADDRESS (small in PCL, huge in perl) and passed only through the old sort's behaviour; it
  now uses `$b->[0]` (perl: `1 2 4 5`).  Check: the new text perl-probed, the diff exactly the divergence, the row
  STRENGTHENED, a guard row in the same commit.
* Its sort port: the brief's three timed shapes run the builtin-comparator path the port does not touch (0.0 %, -6.5 %,
  +0.1 %: the middle one is noise on unchanged code); on the generic path the FIRST version read +6.8 % / -3.5 % / +9.3 %;
  the re-bench of the optimised version is owed and decides keep / flag / revert-and-list.
* Its PWC-A BEFORE is cited from s545b's run on identical code (386 of 472).  **Both batches' AFTER runs were planned with
  `TZ=Etc/GMT+12` to hold the date at 2026-12-01 -- that trick expires at 12:00 UTC on 2026-12-02: use the `T2_RAND_SEED`
  ruling of section 2 instead, for both.**
* **s545d's reducer proof ENDED after the stop and is ACCEPTED** (`scratch/s545d/rproof.log`, END rc=0 2026-12-02 01:02:37; a
  leg is judged by its END line): all 99 reductions byte-identical to the prototype's (so its 6 slips carry over), 97
  converged / 2 at the budget / 4 resource programs skipped, the line median 16 -> 6, 150 runaway candidates in 16 programs,
  0 kernel kills.  Member 2 is DONE: its resumed agent does not re-take the proof and starts at member 1, the build.
* **s545b's board one-file leg ENDED after the stop and STANDS** (`scratch/s545b/legs/f3-board.log`, END rc=0 2026-12-02
  01:13:00): 82 files, the same counts on base and tree.  Its remaining owed list is therefore: PWC-A AFTER (under the
  `T2_RAND_SEED` ruling, NOT the timezone trick its STOP.md still names), EVERYDAY, the companion `--all --quick`, the full
  gate, the records, the three tasks closed with their rows.  NOTHING RUNS on the box from 01:13 on.
