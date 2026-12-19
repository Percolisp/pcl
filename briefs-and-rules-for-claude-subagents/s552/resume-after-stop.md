# s552 ended 2026-12-19 about 23:15 on the owner's word -- how the next session (s553) starts

**FIRST: THE SOAK (the owner's word at the end of s552: next time the soak runs first, before anything else has the
box).**  It is the one thing s552e lacks for MERGE-READY.  Launch a NEW Opus 5.5 agent on s552e's waiting worktree
(below), told to read its `STOP.md` first; nothing else heavy starts until that exclusive leg has ended.

**SECOND: read pull request #459 of PPI for new comments** (`gh pr view 459 --repo Perl-Critic/PPI --comments`;
memory `project_ppi_pr459_maintainer_review`), and the CI run of this note's push.

**THIRD: the three stopped batches are resumed IN PLACE**, each by a NEW Opus 5.5 agent on its WAITING worktree,
told to read its `STOP.md` first (an agent of an earlier session is not reachable by SendMessage).  The number of
agents at a time is the DEFAULT again (two) unless the owner names another (three held for s552 only, and the
number counts review agents).  Say in every launch message: an agent NEVER sets a task `completed`; wait for a
heavy leg by heavy.sh's own exit, never by grepping its log; leave no background shell behind.

## State
* main = **MAIN-READY-154 code `250e4569`** (s552d; generation **v2-20700**) + records, pushed (this note's commit
  is the head).  Merged in s552: -148 s551d, -149 s551c, -150 s552a, -151 s552b, -152 s552c, -153 s552f, -154
  s552d; without a number: s551f (the CPAN-D census), s552p + s552q (the scaling reviews' Parts 1 and 2).
  Numbers: CLAUDE.md "Test Status" (gate 382 / 13,167; sweep 18,842; ROSETTA 627 of 650; EVERYDAY 116 of 122;
  CPAN-D 49 of 94, files 230 of 372; triage **5 ordinary (#1718 #6485 #6592 #6708 #6842) + rare**).
* CI: green on every push of s552 except `dfb2e657` (the memory index 22 bytes over its limit for one commit).
* **EXIT CRITERIA**: 1 is OPEN at 5 ordinary silent wrongs -- s552h holds #6485 and #6708, s552i (written, not
  launched) holds #1718, #6592 and #6842.  3 (the soak) was MET by the proposed criterion in s551c, AND THE RUNTIME
  REVIEW FOUND TWO LEAKS THE SOAK CANNOT SEE (#6786 HIGH: a scalar `//g` on a fresh lexical per iteration dies of
  heap exhaustion at 160,000 iterations; #6791: the scanner cache has no bound).  PROPOSED TO THE OWNER, NOT
  ANSWERED: criterion 3 stays open until both are fixed and the soak's server carries the request shape that shows
  them (`docs/scaling-review-s552.md` 6.8 in s552s's worktree).
* **CLAUDE.md is at about 39,560 characters of 40,000 and the memory index at about 24,380 of 24,400 bytes: shorten
  before adding; run `prove Pl/t/claude-md-size-01.t` BEFORE a records commit and read its status from `$?`, never
  through a pipe.**
* `README-proposed.md` is UNTRACKED on the owner's request and listed in `.git/info/exclude`: never `git add` it.
* The task store is committed as of this note.  No task of a stopped batch is `completed`: they close at the merge.
* Worktrees kept: the three below; `agent-a2e094e8f372e5f03` (s523c, unmerged) and `agent-acd6b3d9378d84f68` (the
  README proposal, waiting on the owner).  Archive a merged one with `~/pcl-agent-scratch/s552/review/archive-wt.sh`
  AFTER `git worktree unlock` and AFTER listing the harness's child shells by working directory.

## The three stopped batches, in the order to resume them

1. **s552e** (#6704: a program that assigns about 3,500 distinct package variables halts the image; + the forked
   exit build, approved by the owner) -- worktree `.claude/worktrees/agent-a9fea2894e0e5c509`, HEAD `ad54ba7c`,
   rebased on main `51f31309` (-154), generation **v2-20900**, brief `s552/s552e-prompt.md`, stop note
   `scratch/s552e/STOP.md` in the worktree (a copy: `~/pcl-agent-scratch/s552/s552e/`).  DONE: all four members;
   the final gate 382 / 13,180 PASS (`legs/final.log`); the SBCL 2.5.2 floor 10 of 10; sweep 18,842; corpus-diff
   identical; ir-conform 337 / 0; the bench with a THREE-CORE CONTROL; the CPAN-D rows re-keyed (#6724 x2, #5518,
   #6485); records committed.  LEFT: **the soak** (objchurn 10 minutes, exclusive; the exact command is in STOP.md),
   its line in DECIDED, the #6704 paragraph, MERGE-READY.  Main has moved by RECORDS ONLY since `51f31309`: a
   rebase is a formality (DECIDED and the session log conflict at their tops: keep both).  RULED: the two slow
   bench rows are accepted and flagged (the cost-flag lines are in STOP.md; they go in REFERENCE "The cost flags"
   at the merge); the fix shape is #6725, which the owner decides with the reviewing session.  At the merge it is
   **MAIN-READY-155**; CLOSE-WITH-ROWS for #6704.
2. **s552h** (the Mojolicious follow-up's RUNTIME half: #6485 #334 #6709 #6708) -- worktree
   `.claude/worktrees/agent-a8c0568345e51bdf7`, HEAD `ab575b0e` (WIP) on main `4e64edf6`, generation **v2-21100**,
   ids 6840-6859 (6840-6845 used), brief `s552/s552h-prompt.md`, stop note `scratch/s552h/STOP.md`.  DONE and
   accepted: all four members (the auto-require REMOVED ENTIRELY, ruled; `p-can` shares the method call's reader;
   `next::method` / `next::can` / `maybe::next::method` in `lib/mro.pm`, the linearization cached per class: 6.6
   -> 5.4 us a call against perl's 0.51, the lever is #6844; a Lisp-defined function through a code ref gets
   perl's spread argument list -- its verdict PROVED BY POPULATION: 14 distinct functions over the gate, the
   everyday battery and the walk, every one the runtime's).  THE WALK, taken twice: programs 01-10 = perl; 11
   (Test::Mojo) differs by 6 rows "Connect timeout" (suspect: the Poll reactor's `steady_time`, not this batch's).
   **A RULING IS OWED** (rule 12: a miss must die or work, never pick the wrong method): (a) a code ref to
   `next::method` made OUTSIDE the renamed body picks the wrong method; the fix is written and NOT applied
   (`scratch/s552h/pending/p3.pl`: a frame for any anonymous sub that calls through a code ref, +2.2 % of the
   anonymous subs of the CPAN-D closure) -- apply it, or make that spelling die; (b) a named helper doing `goto
   &next::method` is filed rare (#6845).  perl names ITS OWN mro.pm line in the "No next::method" die, so naming
   lib/mro.pm is right (my item was wrong).  NOT TAKEN: the bench A/B (anoncall above 3 % = a cost flag), the
   CPAN-D rows, the whole CPAN-D run, every bar of the brief.  Member 4's temporary instrument is a patch in
   scratch, in no commit.  It rebases AFTER s552e has merged.
3. **s552s** (the runtime scaling review, #6590; docs + tool, no fix, no number) -- worktree
   `.claude/worktrees/agent-a14550cbc06272b56`, HEAD `c2ad6f22` on main `a6a4fe53` (NOT rebased), ids 6780-6799
   (6780-6791 used), brief `s552/s552-scaling-review-prompt.md` "AT LAUNCH OF s552s", stop note
   `scratch/s552s/STOP.md`.  THE MAP IS WHOLE: legs A (strings), A2 (the append spellings), B (regex), C (arrays /
   hashes / objects / calls / numbers), D (I/O, buffers, GC), D2 (retention), E2 (`use` / `require` at run time:
   linear on a warm cache); section 6 of `docs/scaling-review-s552.md` is committed (F1-F13 with their tasks, the
   fix order, the FINE list, the fix choices with measured costs, the soak note = 6.8); `tools/t/scaling-probe.t`
   279 rows PASS.  LEFT: one rebase and the full gate (`scratch/s552s/legs/gate.sh`; commands in STOP.md).  At its
   merge the reviewing session adds the Part 3 sentence to REFERENCE's description of the doc (a draft is in
   STOP.md).

## Written, not launched
* **s552i** (`s552/s552i-prompt.md`; v2-21200; ids 6860-6879): the COMPILER half of the Mojolicious follow-up --
  #6706 (a value-position `local` reading its target), #6707 (a class name whose last part is a constant), #6592
  (`qw(no_plan)`), #1718 (`/p`), and member 5 = #6842 (`no MODULE` compiles to a comment) with the instrument gap
  (a statement emitted as nothing is invisible to the drop census).  It takes the first free place.
* **s552g** (`s552/s552g-prompt.md`, #6593): HELD -- the code generator is decided with the owner.

## To write next
* **THE RUNTIME SCALING FIX BATCH** (the map is whole: the brief can be written from section 6 in s552s's
  worktree before its merge).  The review's order: #6787 (`\G` at pos), #6786 (HIGH; the weak tables), #6780
  (partial string writes; the cheapest third is a read at offset == length as an append), #6785 (`keys` in
  scalar position), then #6791 (the scanner cache's cap: clear-when-full or LRU, costs
  measured), #6781, #6789 (the readers take the box: the measurements favour it over a displaced view), #6783,
  #6784, #6788, #6790.  #6782 is the code generator's.  These are runtime fixes with unchanged emission: mine to
  launch.
* **#6880** (HIGH, the owner): the review of whether the project is reachable -- five questions; one read-only
  Opus agent collects, the reviewing session judges; output `docs/where-we-are-s553.md`.  ASKED, NOT ANSWERED:
  whether it goes before s552i (my proposal: s552i first, #6880 in the place after).
* **THE META REVIEW** (how we work) is due in s553 and is a SEPARATE piece from #6880 (the owner's correction).
* **THE ROUND** is owed: -145 .. -154 are unrounded.  For it: IO-Compress regressed on the board (#6711: 192 rows,
  44 files abort on a version check, from s550f); the missing List-Gen `t/06-load.t` CPAN-R cause row.
* After the chain: #6710 (the first-run family: a `use` line's import runs twice on the run that builds the
  module), #6581 / #6372.

## Open with the owner (none blocks a resume)
1. THE CODE GENERATOR, to decide together (`docs/scaling-review-s552.md` 5.3): (a) lifted chunks for the one giant
   form (#6760) as a design brief, or leave it; (b) the two changes over SBCL internals -- #6762's ~6 lines and
   `sb-c::*reoptimize-limit*` 1 for #6593 -- version-guarded with canary rows; (c) an upstream SBCL report
   (outward-facing: the owner's word); (d) whether #6720 (the block lowering as a loop; identical output; 10,000
   statements reach 3 GB today) may go ahead; (e) #6725 (the storage-making arm out of line: 6,055 sites, 182 ->
   40 bytes at an array assignment); (f) #6782 (`$s = "${s}ab"` lowered as an append).
2. Exit criterion 3's wording, and whether it stays open on #6786 / #6791 (above).
3. #6880 before or after s552i.
4. From earlier sessions, still open: CI has no macOS leg (#6701's Darwin half, s552e member 4's Darwin half); the
   PPI recommendation; the README proposal; #6308; the cost flags; #6722 (should a run say why it is slow when its
   cache build keeps failing), #6723, #6587, #6595; the three decisions of `docs/method-review-s550.md` section 8.

## Rules this session added for the reviewing session
* A guard's exit status is read from `$?` into a file, never through a pipe.
* Before a worktree is archived: `git worktree unlock`, and list the harness's child shells whose working
  directory is in it (`readlink /proc/PID/cwd`), not only a grep of command lines.
* A bench row that moves a few percent is decided by a control core (the base padded with dead code of the same
  size at the same places) before it is called layout.
* A summary is never read through `tail`: read the Result line and the list of failed files.
