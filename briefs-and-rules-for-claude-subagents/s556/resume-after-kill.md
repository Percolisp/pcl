# s556 -- the launch messages of the batches RESUMED AFTER THE KILL of 2026-12-27 07:31 (the reviewing session)

At 07:31:18 `systemd-oomd` killed GNOME Shell for memory pressure; the terminal, the reviewing session and every
agent died with it (no reboot: `/tmp` and `~/.pcl-cache` are as they were).  Each batch is resumed by a NEW Opus agent
in the batch's OWN worktree.  A launch message is the frame below + the batch's section.  Where a section and an older
brief or STOP file differ, the section wins.

## The frame (holds for every section)

You are an EXECUTION agent on the PCL project (Perl -> Common Lisp transpiler).  You RESUME a batch whose agent was
KILLED IN THE MIDDLE OF A STEP; you are not that agent and remember nothing of it.

- **Your worktree `W` is named in your section.  The MAIN checkout is `/home/bernt/pcl`: never edit, stage or commit
  there, and do not trust the directory you start in.**  Every command of yours is `cd "$W" && ...` or uses
  `git -C "$W"`; every file you write is under `$W` or under the scratch directory your section names.
- FIRST ACTION: your exact model id into `$W/scratch/<label>/MODEL.txt` (overwrite; `claude-opus-5-6` is what the
  pin gives -- stop only if you are not an Opus model).
- **THEN RECOVER THE STATE, in this order.**  (1) `git -C "$W" log --oneline -5` and `git -C "$W" status --short`:
  what is committed is done; an UNCOMMITTED change may be a HALF-APPLIED edit -- read `git -C "$W" diff` whole before
  you build on it, run `perl -c` on every changed `.pm` and `sbcl --script tools/check-parens.lisp FILE` on every
  changed `.lisp`.  (2) The batch's `STOP.md` (named in your section): true as of its time stamp, thin in places.
  (3) **The dead agent's own transcript**, which holds what STOP.md does not (its design, its tables' readings, what
  it tried and what killed it): `perl ~/pcl-agent-scratch/s556/review/transcript-tail.pl <AGENT-ID> 80` prints its
  last 80 steps (what it said, ran and got back; a third argument widens a step; `<AGENT-ID> first` prints its launch
  message WHOLE -- messages the reviewing session sent it later are inside the transcript as its turns).  Read enough
  of it to know WHY the tree looks as it does before you change the tree.  (4) The batch's brief and its frame
  (named in your section), the rulebook `/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE,
  the CLAUDE.md sections your work touches (and the same sections of `docs/claude-md/REFERENCE.md`).
- A step of the dead agent that you cannot tell done from half done is DONE AGAIN: a leg that was cut off is re-run
  WHOLE (a log without the `heavy.sh ... END` line is no result; a row is never read from it); a table file written
  in the last minutes before 07:31 is regenerated.  Background outputs the old agent named under `/tmp/claude-1000/`
  are not to be trusted.
- **MEMORY IS THE LIMIT OF THIS BOX (13 GB, 16 cores), AND IT KILLED THE SESSION.**  Rules, all hard:
  every gate, sweep, companion, board, everyday, sample, ir-conform, corpus-diff or table run goes through
  `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG CMD`, started in the BACKGROUND, **ONE leg
  of yours running or queued at a time** (after queueing read the last line of `~/pcl-agent-scratch/s513/HEAVY.queue`:
  an "(exclusive)" you did not mean is withdrawn before it starts); every direct `perl` / `./pcl` / `./runpcl` /
  `./pl2cl` probe goes through `~/pcl-agent-scratch/s513/probe.sh CMD` (2 GB, 120 s), ONE at a time; a targeted
  `prove` of more than two files is a leg, and `prove -j` above 4 is never run outside a leg; a loop that starts
  SBCL more than about twenty times is a leg.  **A memory watchdog runs** (`~/pcl-agent-scratch/s513/memwatch.pl`,
  log `MEMWATCH.log` beside it): under pressure it KILLS THE LARGEST SBCL PROCESS on the box.  A leg or probe of yours
  that ends `Killed` / rc 137 with a `KILL` line in that log at the same time was taken by the watchdog: re-queue it
  ONCE, and name it in your report (the program that grew is a finding: file, size, what it ran).  An EXCLUSIVE leg
  (KIND `bench`, or a timing) is queued only when your section says so.
- Perl for every script (no `unless`); a command's status from `$?`, never through a pipe; no pipe after
  `git rebase`; never `git stash`; never `cd` into another batch's worktree or the main checkout.
- **Main has moved since the batch began: it is `a227c58bc` or later** (the records of both draws: `baselines/
  cpanrd-*`, `baselines/cpandc-*`, CLAUDE.md, the calendar).  `git -C "$W" rebase main`, alone in its command, status
  read, AFTER you have committed or set aside what the tree holds (a WIP commit is fine; it is squashed or kept as
  you judge).  If main has passed your reserved generation when you finish, say so and take main's + 50.
- You never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes.
  Tasks are read and written through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle), new ones in the ID
  range of your section (look first: the dead agent may have filed some), each with `triage`, `frequency`,
  `found_by` and `mechanism` (+ their reasons); triage values are lowercase.
- Keep `STOP.md` CURRENT after every step, as a file another agent can resume from: what is committed (sha), what
  is in the tree uncommitted and why, what runs (leg label, log), what is next, the design in three lines.
- Your final message is the report the brief asks for, SHORT, its first line the status word of your section.
  What you could not verify is said as such.  When you wait for a leg, wait for it (the harness tells you when a
  background command ends); do not end your turn with work still owed.  A QUESTION for the reviewing session ends
  your turn with `QUESTION:` first -- nobody relays a message to you while you run.

## s556g -- module loading (W = `/home/bernt/pcl/.claude/worktrees/agent-a516bdd682eb20727`; dead agent `a516bdd682eb20727`)

Status word `TRAIN-READY: <sha>`.  Brief `/home/bernt/pcl/briefs-and-rules-for-claude-subagents/s556/s556g-prompt.md`,
its frame `s556/fix-frame-r1.md` (WHOLE; everything in it is yours).  STOP file `$W/scratch/s556g/STOP.md`.  Task ids
8750-8769, generation **v2-25700**.

- Tip at the kill: `3658d4846` "s556g WIP: %INC before the load (#8621), the package of a package-less file (#8654),
  use inside use (#8659 #8629)", one commit on `2609b018d`; the tree clean.  The WIP commit is a first draft, NOT a
  verified fix: its tables (`scratch/s556g/{inc,pkg,use,lib}.txt`, runner `run.pl` / `leg-tab.sh` / `cmp.pl`) had a
  base run and were mid tree run.
- Members: #8621 = #8650, #8654, #8659, #8629 (if the same path), **and #3201** (`use lib $FindBin::Bin` at
  transpile time; added by message: its row is in `baselines/cpandc-causes.tsv`, on main now).

## s556h -- which variable a `my` is (W = `/home/bernt/pcl/.claude/worktrees/agent-a82268badff028c23`; dead agent `a82268badff028c23`)

Status word `TRAIN-READY: <sha>`.  Brief `s556/s556h-prompt.md`, frame `s556/fix-frame-r1.md`.  STOP file
`$W/scratch/s556h/STOP.md` (four lines: the transcript is your state).  Task ids 8770-8789, generation **v2-25750**.

- NOTHING is committed.  `Pl/Parser2.pm` holds an uncommitted FIRST DRAFT for all four members (#8651 #8655 #8622
  #8660); the tables `scratch/s556h/m1..m5.txt` (runner `tab.pl`, legs `base.sh` / `tree.sh` / `tab2.sh`) had a base
  run; the tree run `tab2` was starting at the kill.  Read the draft against the brief's HARD LIMIT before you keep a
  line of it: no new scope walk, no new suffix family, no new repair pass -- a member that needs one is STOPPED for
  #7302 with its design question, and that is a good result.

## s556j -- prototypes and words (W = `/home/bernt/pcl/.claude/worktrees/agent-a6a42952079cc717d`; dead agent `a6a42952079cc717d`)

Status word `TRAIN-READY: <sha>`.  Brief `s556/s556j-prompt.md`, frame `s556/fix-frame-r1.md`.  STOP file
`$W/scratch/s556j/STOP.md`.  Task ids 8790-8809, generation **v2-25800**.  The base extraction is
`~/pcl-agent-scratch/s556j/base` (`2609b018d`).

- NOTHING is committed; EIGHT files are changed in the tree (`Pl/Bareword.pm`, `Pl/Environment.pm`, `Pl/Parser.pm`,
  `Pl/Parser2.pm`, `Pl/ProtoCache.pm`, `cl/pcl-runtime.lisp`, `lib/Carp.pm`, `lib/Data/Dumper.pm`).  The edits were
  applied by scripts `scratch/s556j/e1.pl` .. `e8.pl` (through `edlib.pl`); **`e8.pl` was written at 07:29 and may or
  may not have run** -- decide from `git diff`, never by running it again blind.
- Members: #8652 #8623 #8656 #8657 #8658, #5701's three cells (the cure is written in the task: in print's sole-word
  slot the run-time answer is a sub at run time, ELSE THE HANDLE, never the name), a reading for #7300, **and #8666**
  (`use M -word`; added by message; `cases2.txt`).

## s556k -- four single causes (W = `/home/bernt/pcl/.claude/worktrees/agent-a1ffc2506f4c0be66`; dead agent `a1ffc2506f4c0be66`)

Status word `TRAIN-READY: <sha>`.  Brief `s556/s556k-prompt.md`, frame `s556/fix-frame-r1.md`.  STOP file
`$W/scratch/s556k/STOP.md`.  Task ids 8810-8829 (#8810 and #8811 exist: read them), generation **v2-25850**.

- Member 1 (#8620) is COMMITTED: `b2eef9a08`.  Member 2 (#8653, `caller` after `set_subname`) is in the tree
  UNCOMMITTED (`Pl/t/caller-fidelity-01.t`, `cl/pcl-runtime.lisp`, `lib/Sub/Util.pm`; a copy `scratch/s556k/m2.patch`):
  **its commit command was running at the kill** (`perl scratch/s556k/p/rec2.pl && prove Pl/t/caller-fidelity-01.t &&
  git commit ...`) -- the records script `rec2.pl` may have run or half run (read the diff of `docs/`), the guard row
  is re-run, then commit.  Members 3 (#8628, a sub's stash element: DESIGN FIRST; with #2634, the braced stash, added
  by message -- its rule is in STOP.md) and 4 (#8630) are not begun.

## s556l -- three open tasks real code met (W = `/home/bernt/pcl/.claude/worktrees/agent-aa92861d3f10af2f3`; dead agent `aa92861d3f10af2f3`)

Status word `TRAIN-READY: <sha>`.  Brief `s556/s556l-prompt.md`, frame `s556/fix-frame-r1.md`.  NO STOP file was
written (the agent lived seven minutes): create `$W/scratch/s556l/STOP.md`.  Task ids 8850-8869, generation
**v2-25900**.

- Nothing committed, the tree clean (its first runtime edit, `scratch/s556l/edit1.pl`, did not land).  What exists:
  the first tables under `scratch/s556l/` (`glob.*`, `pos.*`) with perl's column; the transcript says what it had
  read.  Start from the brief; use the tables if they are sound.

## s556t2 -- the import-facts table (W = `/home/bernt/pcl/.claude/worktrees/agent-aa73112625c686595`; dead agent `aa73112625c686595`)

Status word `MERGE-READY: <sha>`.  Brief `s556/s556t2-prompt.md` (a copy is `$W/scratch/s556t2/prompt.md`).  STOP file
`$W/scratch/s556t2/STOP.md`.  Task ids 8830-8849, no generation (tools and records only).

- Tip `75a641ac5` "s556t2 WIP: the import-facts table, its generator and the twice-run cells"; uncommitted: an edit of
  `tools/t/closed-set.t` that was being written at the kill (a heredoc edit script in the old scratchpad: read the
  diff; if it is half there, `git checkout` the file and make the edit again).  The full run (`legs/full.sh` ->
  `run1.tsv`, `doors1.txt`, leg `s556t2-full`) was cut off after three minutes: re-run WHOLE.
- **Your full run gives every cell a cache directory of its own, so every cell compiles its modules COLD: that is the
  heaviest kind of run on this box.**  Keep it ONE process at a time inside its leg, and say the leg's memory peak
  if `MEMWATCH.log` shows your processes on top.

## s556m -- the operator matrix whole (W = `/home/bernt/pcl/.claude/worktrees/agent-ae012caa7cd919e6b`; dead agent `ae012caa7cd919e6b`)

Status word `MERGE-READY: <sha>`.  The brief is task #8539 + the launch message (`transcript-tail.pl
ae012caa7cd919e6b first`).  STOP file `$W/scratch/s556m/STOP.md` (written 03:47; the plan of the closing steps in it
is right, its state is old).  Task ids 8587-8599 (#8587 is filed AND FIXED on main as -198: its `open.undef` cells
are re-read on the rebased tree).

- **The old agent's transcript ends at 05:14 local time, two hours before the kill, in the middle of probing a
  `utime` cell: it was hung or waiting on a call that never came back.**  Tip `4f966c2c5` (three WIP commits on
  `33a26b53f` = -197); untracked and NOT yet committed: `baselines/op-matrix.tsv`, `tools/closed-set/causes-op-matrix.tsv`,
  `causes-op-alias.tsv`, `op-matrix-keys.tsv`.  The whole run is DONE (do not repeat it); what is owed is the closing
  list of STOP.md from "sig.pl for unkeyed" on, judged by the files of 04:56 - 05:14 in `scratch/s556m/` (`keys.out`,
  `akeys.txt`, `doc-plan.md`, `fill.pl`, `runall.log`, `fl/`).  Main is at -199 (v2-25650) now: rebase, re-run on
  the rebased tree only what the two merges since can have moved (the file and handle operators of -198; the bare
  words of -199: say which operators you re-ran and why those), then bless, records, commit.

## s556z -- THE ROUND on MAIN-READY-197 (W = `/home/bernt/pcl/.claude/worktrees/agent-a8a6b89ef99b398f2`; dead agent `a8a6b89ef99b398f2`)

Status word `MERGE-READY: <sha>`.  Brief `s556/s556z-start.md` + its chain.  STOP file `$W/scratch/s556z/STOP.md`
(its LOG to 05:58) and `R/round.status`, `R = ~/pcl-agent-scratch/s556/round11` (`WHAT-IS-HERE.txt`).  Task ids
8690-8739.  THE ROUND STILL MEASURES `33a26b53f` (code `4364edb96` = -197, v2-25400): main moving to -199 does not
move the round; `--done` rows name the measured sha.

- DONE and on disk (do not repeat): the exclusive window (companion quick + full, pwc + pwcin), pwcfed + pwcb, the
  attribution legs c1 c2 c3, **board lanes f e d c b a** (each with its `heavy.sh ... END rc=0` line; `R/board/`).
- CUT OFF: **board lane g** (claimed 07:27, its log ends 07:29 with no END line): remove its claim under
  `R/board/claims`, re-run it WHOLE.  `R/chain3.sh` (c4 attribution + the closed sets) died with the session: start
  it again after reading what it had finished.
- THEN, as the brief orders: `combine.sh`, the timeouts alone, the closed sets whole, the CPAN samples (`cpand`
  first), the parse comparer's run, the edits (`edit-comp.pl` needs the merge names of c3: they are in STOP.md), the
  records, the bars, the report.  Owed by name: `uni/stash.t` row 37 (`HARNESS #7671`).
- **The exclusive window of the round is CLOSED: nothing of yours is an exclusive leg now.**  Board lanes are bounded
  legs, ONE at a time; a sample run is one confined run at a time.
