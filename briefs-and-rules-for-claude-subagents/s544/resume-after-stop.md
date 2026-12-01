# s544 -- HAND-OVER at the session's end (2026-12-01 ~14:1x; the USER ended the session after ordering the queue) -- NEXT ACTION for the next reviewing session

**THE FIRST THING THE NEXT SESSION DOES: put the open points of section 1 to the USER, in the USER's order, in plain
words.**  Resuming the two batches stopped on order (section 2) is item 1 of the USER's queue and does not wait for the
answers -- unless the USER says otherwise when the session opens.

Verify first that nothing runs (`pgrep -af 'sbcl|prove|sweep|run-perl-suite'`, `cat ~/pcl-agent-scratch/s513/HEAVY.holder*`).
Main = `origin/main` = CODE **MAIN-READY-129 `fb856a9c`** (s544b; generation **v2-18100**) + record commits.  Numbers =
CLAUDE.md "Test Status": gate 382 files / 12,750 rows PASS, sweep 18,829, EVERYDAY 116 of 122, ROSETTA 626 of 650,
triage **11 ordinary + 107 rare** (914 open: the seven queue tasks #5801-#5807 are `tooling`, not bugs).  **CI: read the runs of the last
pushes first** (`gh run list`); every push of the session that had finished was green.  The session in order:
`s544/PAUSE-s544.md` and `docs/session-log.md` "Session 544".

## 1. WITH THE USER (the s544 discussion's open points; the USER: "the rest next session")

| point | what | where it stands |
|---|---|---|
| 3 | `use bytes` (#5642) | The USER asked whether the compiler can change `length` / `substr` under the pragma.  Answered yes (a per-scope pragma table exists; a string with a character above 255 is exact, a Latin-1-only string perl has upgraded waits for the UTF-8 flag; probe `~/pcl-agent-scratch/s544/review/bytes1.pl`).  PROPOSAL, unanswered: `length` + `substr` under `use bytes` IN as one small member; the other operators stay listed.  Reaches JSON::PP incr (6 board rows), Data::Dumper (2), io/utf8.t (2). |
| 4 | rare findings: a task each, or one listed entry per family | The USER did not know the word "neighbours" -- say it plainly: a similar spelling tried next to a fix, almost always one nobody writes.  `local` is now the worked example of the second form (`docs/local-known-differences.md` + ns-local-rare-forms, the tasks kept open as rare). |
| 6 | the three `decision` tasks holding 955 rows (#3670 #1664 #332) | Asked AFTER 3 and 4 (the USER's order).  Recommendation: OUT as one family (symbol-table surgery); #5802's matrix is the evidence for #1664. |
| -- | one-line confirmations | `\K` / `\b{wb}` / `\g{-N}` IN; the corpus is 650; the flip.t row. |
| -- | THE FRESH SAMPLE's design (told to the USER 13:5x, no objection, no confirmation) | The USER accepted the SOURCE (2026-11-24).  The reviewing session set: 1,000 programs; order by SHA-256 of `commit:path`; three per author; the s493 static filter; **the Rosetta admission unchanged, so a program whose perl run exits non-zero is REFUSED** (the agent's question before the fetch); sample B (the next 1,000) reserved unseen for the exit.  NOTHING IS FETCHED YET: a change is still free. |
| -- | flagged, for the record | s544b: one chained `local` form that was right is now refused loudly (#5842, rare); costs: a plain-scalar object's own `++` without `=` +85 % (s544a), an array of scalar references +5.7 % (s544b); an inside-out object held once loses its data at an overloaded mutator unless its class has `=` (listed). |

DECIDED in s544 (do not re-ask): the copy constructor LISTED (ns-overload-copy-constructor), its plain-scalar face FIXED
(s544a); `local` LISTED, NOT PORTED; `extra_paired_delimiters` OUT.

## 2. TWO BATCHES STOPPED ON ORDER (resume each IN ITS WORKTREE; a new session cannot address the old agents: start a fresh Opus agent on the STOP.md, in the shape of `s544/resume-1201.md`)

| label | worktree (under `/home/bernt/pcl/.claude/worktrees/`) | HEAD at the stop | state |
|---|---|---|---|
| **s543ah, THE ROUND** (measures `ed478822` = MAIN-READY-128, v2-18000; IDs 5860-5879, none used) | `agent-a28425d38a3f40648` | `7489940b` (WIP 1, rebased onto `fb856a9c`) | **THE BOARD IS DONE**: 673 PASS / 132 PARTIAL / 24 FAIL / 67 SKIP of 896, 109,297 ok / 1,148 not ok (the last round: 672 / 133 / 24 / 67); 0 NEW / 2 FIXED / 3 UNVERIFIED against its own rows; **0 rows with `no method found`**; six load timeouts ran as recorded alone and took the last round's times (now in `cpan-board-timeouts.tsv`).  **THE COMPANION `--all --quick` ENDED AFTER THE STOP (14:08, `END rc=1`: it stands as a measurement; `~/pcl-agent-scratch/s543/round4/comp-quick.log`):** 134 OK / 31 NOTAP / 104 XDIFF / 1 FIXTURE / 258 UNEXPLAINED of 528 (the last round: 132 / 31 / 102 / 1 / 262); ROW DIFF 4 NEW (`uni/eval.t` 3, `op/coreamp.t` 1) / 49 FIXED (`op/split_unicode.t` 40 of them) / 1 LOST; no file prints `no method found`.  NONE OF THESE MOVERS IS ANALYSED: each is re-run alone and bisected before a baseline row moves.  Nothing of the round runs or is queued.  OWED, in its STOP.md: bars-1, the companion's ROW DIFF with each mover re-run alone and bisected over -121 .. -127, the full companion with stamps (`PCL_SESSION=s544`), the baselines row by row, the records, the full gate, MERGE-READY.  **-129 (s544b) is NOT in this round**: the next one covers it. |
| **s544c, THE FRESH SAMPLE** (`s544/s544c-prompt.md`; IDs 5880-5959) | `agent-a0691e64abf5ef281` | `fab612a7` (one WIP commit over `d19f8c2b`) | Member 0 PARTLY done (ONE recipe, two corpora: `--corpus rosetta|pwc`, the prefix-chunk walk, `PCLPaths::pwc_dir`, the guard's second table, header-only `pwc-causes` / `pwc-history`; Rosetta `verify` passes and its manifest output is byte-identical to main's tool).  NOT CHECKED YET: the pwc section of `tools/t/rosetta-corpus.t` has only been through `perl -c`; the pwc row of `Pl/t/verdict-register-01.t` is red until member 1 writes `baselines/pwc-corpus.tsv`; the Rosetta proof run (626 of 650) is not taken.  Its STOP.md: "OWED, IN ORDER".  Not even `ls-remote` was run: **NOTHING FETCHED, THE ONE RUN NOT TAKEN** (`~/.pcl-cache/pwc` does not exist).  The three rulings on the sample rule are in its STOP.md and in the corrected brief.  The run is taken on the tree its start names (CODE -129) unless main moved before its member 2. |

At each merge: the review, the rebase over records, `~/pcl-agent-scratch/s544/review/merge-gate.sh N` through `heavy.sh`,
`review/apply-status.pl` (its header says the arguments; **CLAUDE.md is at 39,713 of 40,000 characters: give it a
SHORTER head sentence**), the session log, STATUS, the PAUSE notes, memory, the marker `~/pcl-agent-scratch/s513/MAIN-READY-N`,
CLOSE-WITH-ROWS, push, the CI run read before the next merge.  The round's numbers go into CLAUDE.md "Test Status" and
`docs/STATUS.md` at ITS merge, not before.

## 3. THE QUEUE (the USER, 2026-12-01) -- `docs/plan-post-s433.md`, the s544 block at the top of sections 1 and 2
1. The two stopped batches (section 2).
2. The fix batch the fresh sample's cause table picks, beside the ordinary list.
3. The reads against perl's source: **#5801** elements as a value or a cell (FIRST), **#5802** globs and filehandles
   (SECOND), **#5803** block and operand context, **#5804** what each builtin answers; **#5805** is a gate (the string
   eval's scope and signals: a read only if the fresh sample shows the family).  NOT queued: a word as a call or a string
   (already at zero -- the reviewing session listed it as unread to the USER by mistake; say so).
4. **#5807** the README rewrite: an Opus subtask, a PROPOSAL the USER reads before it replaces `README.md`.
5. The reviewing session's own: **#5806 the process review** (how we work; a measured write-up for the USER), the briefs
   for #5801 / #5802.

## 4. THE BOX RULE for every brief from now on (the USER asked why a task had waited 36 minutes)
At most TWO legs queued or running per batch; after queuing a leg, verify within a minute that it is alive; write
records while legs run, never block on a wait longer than the shortest leg; an exclusive leg is queued as soon as the
bounded ones are in, never held back for another batch.  A repeated "waiting on its own background work" notice is a
prompt to read `HEAVY.holder`, the queue's tail and the leg logs' times -- and to say in one line what was found.

## 5. Housekeeping
* The triage counter reads a task's SUBJECT: a queue task must not say "silent wrong" in its subject (#5801 #5802 did for a
  moment and the count read 13; reworded, `tooling`).
* `review/apply-status.pl` rewrites CLAUDE.md's "NOTHING RUNS: ... STOPPED ON ORDER)." sentence into a pointer at
  `s544/PAUSE-s544.md`: at the next session's first merge give it that session's notes file first.
* Review task IDs used: 5795-5807 (5808, 5809 free).  s544a used 5830-5832, s544b 5840-5844, the round none, s544c none
  so far.
* `~/pcl-agent-scratch/s544/review/`: the probes of every merge (`probes-a`, `probes-ag`, `probes-b`), the merge gates'
  logs, `apply-status.pl` (repaired at -129: it had written a literal `$1` into CLAUDE.md's cost sentence at -127),
  `file-queue-tasks.pl`.
* 102 agent worktrees, 47 GB under `.claude/worktrees`: nothing was removed; #5806 asks what is safe to prune.
* The agents of s544a (`agent-ac57573cd2f97008c`), s543ag (`agent-aabdd77b73b560c49`) and s544b
  (`agent-a8b1f7b22084ee9d0`) are merged; their worktrees hold their scratch (probe tables, leg logs).
