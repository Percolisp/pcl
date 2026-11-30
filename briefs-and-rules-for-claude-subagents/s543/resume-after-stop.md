# s543 -- HAND-OVER at the session's end (2026-12-01 01:2x; the USER ended the session) -- NEXT ACTION for the next reviewing session

**THE FIRST THING THE NEXT SESSION DOES (the USER, 2026-12-01): WRITE UP the open decisions -- the copy constructor and the
others of section 1 -- and DISCUSS them with the USER.  NO WORK STARTS BEFORE THAT DISCUSSION: no agent is resumed, no
batch is launched, no leg is queued.**  Reading the state (this file, `git status`, CI, the stopped batch's STOP.md) is
not work; resuming s543ag or launching the round is.

Verify first that nothing runs (`pgrep -af 'sbcl|prove|sweep|run-perl-suite'`, `cat ~/pcl-agent-scratch/s513/HEAVY.holder*`).
Main = `origin/main` = CODE **MAIN-READY-126 `a5525714`** (s543af, generation v2-17700) + record commits.  Numbers =
CLAUDE.md "Test Status": gate 382 files / 12,734 rows PASS, sweep 18,829, EVERYDAY 116 of 122, **ROSETTA 626 of 650
(96.3 %)**, triage 12 ordinary + 102 rare.  **CI: the runs of the last pushes (the MAIN-READY-126 merge `5a872906`, the
round's brief, this hand-over) were IN PROGRESS at the stop: read them first** (`gh run list`); every earlier push of the
session was green, the install matrix too (its red weekly run of 2026-11-30 was a cut SBCL download: `deps.sh` got
retries).  The session in order: `s543/PAUSE-s543.md` from "2026-11-30 19:3x" on, and `docs/session-log.md` s543
"Continued 2026-11-30".  The previous hand-over: `git show af1f5c5f:briefs-and-rules-for-claude-subagents/s543/resume-after-stop.md`.

## 1. THE WRITE-UP OWED TO THE USER -- what to put in it (the material is measured; write it as ONE document, then talk)

Three decisions were put to the USER on 2026-11-30 / 12-01 in the session's reports and are UNANSWERED (the USER: write
about them at the start of the next session, we discuss before work starts):

* **(a) THE COPY CONSTRUCTOR, #1006** (the task holds the measurement; `docs/closed-set-reads-s543.md` "After s543af").
  perl copies an object through the `=` key before a MUTATOR (`+=`, `++`, ...) runs on it ONLY when the object has two
  holders (`my $c = $o; $c += 1`), and dies `Operation "="` when the class has no `=` and no way to copy.  "Two holders"
  is a reference count; PCL has none (the same root as `DESTROY` at program exit).  Measured by s543af: 92 of the widened
  overload matrix's cells; "always shared" (perl's answer for those cells) would kill four WORKING programs (a `Pl/t`
  row, perl's own `lib/overload.t` Oscalar, **Rosetta 1253-Set**, raw-verdict) because their objects are unshared in
  perl; a sticky "was ever copied" bit marks nearly every object (a constructor's return copies the reference).  The
  three options with costs: A real reference counts for classes that overload a mutator (sessions; every reference
  store audited, a miss is silent), B always-shared (rejected by the measurement), C today's rule (copy through `=`
  whenever the class has one, never die for a missing `=`) LISTED as a known divergence in `docs/not-supported.md`.
  The reviewing session's recommendation: C -- and the entry is written only on the USER's word (rule 4).
* **(b) `local`: LIST OR PORT** (re-measured on -125: `~/pcl-agent-scratch/s543/review/setC/local-final.tsv`; PAUSE
  "2026-11-30 23:0x").  277 differing cells of 1,103: **164 a `local` used as a VALUE** (87 loud refusals, **77 silent**;
  one rule in perl -- the term's value is its target, the restore belongs to the enclosing block), **88 three target
  SPELLINGS no position accepts** (all loud or announced: `${h{k}}`, a nested paren group, a symbolic array / hash in
  the list), **25 three run-time details** (silent).  Every task is `rare`; on the held-out sample `local` broke one
  program of 103, since fixed.  Recommendation: LIST; make the 77 silent value cells the loud refusal (one member of a
  later batch); a port (a save-stack form: `local` as an expression registering its restore with the block) only if the
  fresh sample shows the family again.
* **(c) #5642, `use bytes` in JSON::PP's INCREMENTAL parser** (re-filed as a `decision` task).  `incr_parse` on
  character text holding a character above 255 cuts its buffer with `use bytes; substr($text, $byte_offset)`; `use
  bytes` is OUT (ns-use-bytes); six board rows.  Options: a byte view under the pragma (a feature), a JSON::PP-only shim
  / facts overlay for that one substr (the right layer for one module), or leave it listed.  Recommendation: the shim.
* **"And so on" -- the older list the USER has not ruled on** (memory STATE line, `project_state_and_standing_rulings`):
  `\K` / `\b{wb}` / `\g{-N}` ruled IN by the reviewing session, unconfirmed; the corpus is 650; the flip.t trade-off; the
  22 programs on a not-supported id as evidence for the subset's boundary questions; #1876 IN or OUT; the `decision`
  tasks (40 now; three hold 955 failing rows: #3670 #1664 #332); the two questions of #5740's step-1 report (whether a
  rare neighbour is still filed one by one or a FAMILY gets one listed-divergence entry -- the closed-set matrices show
  the second works).  Put them in the same document, shortest first, each with a recommendation.
* **What the structural work has shown so far, for the same talk** (the USER's question of 2026-11-28 was whether the
  stream of small bugs can be bent): s543af -- ONE function and ONE table instead of six sites; the overload matrix
  SAME 696 -> 1,183 of 1,433 cells; its exposure measurement found 13 would-die sites in 910 programs and two real PCL
  gaps BEFORE the behaviour changed; found-per-fixed for the batch: 7 closed, 5 filed (#5790-#5793 by it, #5794 by the
  review), all rare.  The code did NOT shrink (631 -> 759 lines, 100 of them the table).  s543ag's dual-run (below)
  is the second data point.  Say both honestly.

## 2. ONE STOPPED BATCH: s543ag, THE BUILTIN CLASS TABLE (resume it IN ITS WORKTREE with SendMessage, after the discussion)

| label | worktree | HEAD at the stop | base | state |
|---|---|---|---|---|
| **s543ag** (item 1b; v2-18000; IDs 5810-5829) | `.claude/worktrees/agent-aabdd77b73b560c49` | `e71def80`, clean | REBASED onto `5a872906` (= -126 + records; conflict only in `docs/DECIDED.md`, both kept), the three artifacts regenerated | members 0-3 DONE (the class table = perl's `toke.c` column with its guard row, `word_class`, `_operand_extent`, the dual-run over 2,703 files with every disagreement decided against perl, THE FLIP, the six names with no entry, the arity cells), member 4 partly (the matrix: set A SAME 2,548 -> 2,605 on its pre-rebase code; docs done; the session-log section owed); the `b-join-s12b` generator fix is IN (2 of the 21 HARNESS cells became real cells). **ON THE REBASED TREE ONE BAR IS VALID: the full gate, 382 files / 12,741 rows PASS** (`legs/gate-full-2.log`, END rc=0 01:18:41; it finished just after the stop).  Its sweep (`legs/sweep.log`, started 01:11:39) was still RUNNING: read its last line -- `END rc=` = the bar stands, none = VOID, re-queue. |

Its `scratch/s543ag/STOP.md` has "OWED, IN ORDER" (first: the sweep's log, then `legs/cdiff.sh` -- the corpus-diff that
shows the pre-rebase emission A/Bs still stand --, the set-A matrix run on the rebased tree, ir-conform, the companion
and board one-file runs, Rosetta, the exclusive legs, `everyday --record`, MERGE-READY).  Resume it with ONE SendMessage
to the agent of that worktree (its transcript continues; the shape of the resume messages of this session:
MODEL.txt line, every leg log read for its END line, carry on).  **If the agent cannot be addressed any more** (a new
session has no handle on it): launch a fresh Opus agent in the main checkout with a start message in the shape of
`s543/resume-1130b.md` naming that worktree, its STOP.md and `s543/s543ag-prompt.md`.  At its merge: the review probes
perl -> main -> tree of the names whose class changed (the 42 named unaries, chomp / chop, glob, the six new names; the
shapes the brief's "Bars" lists), the rebase over records, `review/merge-gate.sh 127` through `heavy.sh`, the records
(`review/apply-status-126.pl`, `records-126.pl`, `close-126.pl` are the shape), CLOSE-WITH-ROWS, push, the CI run.
Its task files (#5810-#5814 new, #5756 appended) are uncommitted in main's store and go in with its merge.

## 3. READY, NOT LAUNCHED
* **`s543/s543ah-prompt.md` -- THE ROUND** (the board's tree half + the companion `--all --quick` + the full companion)
  on merged main: SIX code merges are unrounded now (-121 .. -126), seven with s543ag.  Launch it AFTER s543ag has
  merged (its start message names the sha, the MAIN-READY number and the generation; a NEW worktree, `isolation:
  worktree`, model `opus`), unless the USER orders otherwise.  Its first-class question: every NEW `no method found` row
  of the board and the companion decided against perl (s543af's exposure measurement did not reach dists whose LIBRARY
  modules overload).
* The next structural item after the class table is whatever the discussion of section 1 (b) decides; nothing else is
  briefed.  `docs/closed-set-reads-s543.md`'s closing table still lists the filehandle slot (40 cells) and a word as
  call-or-string as one-rule candidates.

## 4. What this session did (2026-11-30 19:2x .. 2026-12-01 01:2x)
The four batches stopped on 2026-11-29 are ALL merged (s543ad the closed-set reads; s543aa = -123, s543ab = -124, s543ae
= -125: ROSETTA 614 -> 626), the USER agreed to the order of the structural work, and its first batch is merged (s543af
= -126, overload dispatch as one function).  Each merge: review probes perl -> main -> tree kept under
`~/pcl-agent-scratch/s543/review/probes-1130*/` and `probes-1201/`, the merge gate's log `review/gate-12N.log`.  Tasks
closed 33, filed about 45 (most by the two closed-set batches: one per cause).  Flags kept: a captured no-initialiser
`my` reset per call +11.4 % (s543ab); the pole functions of libm keep the trap mask.

## 5. Housekeeping
* The two-agent default held; both structural agents were cut once by the account's usage limit (23:2x) and resumed in
  place with SendMessage -- that works, a relaunch is not needed.
* Two kernel OOM kills in the journal (23:10:50, 00:22:23) were ONE self-recursive matrix cell under real perl inside
  probe.sh's 2 GB fence (`b-join-s12b`); fixed in s543ag's generator (unmerged).  No leg was lost.
* `Pl/Passes.pm`'s description of `sig-classic` owes one sentence (#5722's note); s543ag's brief carries it.
* CLAUDE.md is at 39,6xx of 40,000 characters: the next Test Status edit must stay length-neutral
  (`review/apply-status-126.pl` is the shape; its END anchor is the line ending `keep the trap mask).`).
* `tools/closed-set/causes-local.tsv` still keys the valued-ternary cells on the closed #5512 (they are #5763's):
  re-key at the next regeneration of that table.
