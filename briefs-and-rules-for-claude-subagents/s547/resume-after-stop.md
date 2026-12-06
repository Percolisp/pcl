# s547 ended 2026-12-06 00:5x on the owner's word -- how the next session (s548) starts

**s548 (2026-12-06), the owner: the README discussion is MOVED ONE SESSION ON.  It was brought up (a new wording + the
eight questions); the owner gave one direction: the paragraph OPENS with the point, like "All files to continue
development of this with AI are included - ..." (memory `project_readme_proposal_5807` has the draft on that opening).
So the reminder below is owed again at the start of the session after s548, with that draft.**

**FIRST THING, BEFORE ANY WORK: REMIND THE OWNER OF THE README PROPOSAL (#5807).**  The owner read it at the end of
s547 and found it odd in one place: the clumsy text about all the files for making PCL with AI being on GitHub
-- which the owner dislikes -- was only taken away, not replaced by something better.  (What the proposal did, as I
read it: the paragraph "A fork gets the AI working context ..." left the top of the page and sits, hardly changed,
under "How it works", line 446; the Background sentence "All the development files used by the AI ..." is kept word
for word, line 499.)  So the next step is a REWRITE OF THAT STATEMENT -- what a fork gets and why it matters, said
well, in a place the owner agrees to -- offered to the owner as text, and the eight questions of the note with it.
Nothing replaces `README.md` on main without the owner's word.
* The proposal, its note and the old README: `~/pcl-agent-scratch/s547/readme-proposal/` (`README-proposed.md`,
  `NOTE-FOR-OWNER.md`, `README-old.md`); the branch `worktree-agent-acd6b3d9378d84f68` (`08051779`), its worktree kept.
* At acceptance: PWC-IN 235 -> 236 in its text; `docs/STATUS.md` line 106 and a row for the three samples.

## State
* main = MAIN-READY-136 `ade6c029` (v2-18600) + records, pushed.  Numbers: CLAUDE.md "Test Status".
* **CI**: the run of the -136 push failed on ONE clock-dependent row (`Pl/t/posix-01.t` row 15, `sleep(0)`: #5963,
  not the merge's); re-run, and a newer run on the cleanup commit -- READ BOTH (`gh run list --limit 3`) before the
  next merge.  If the row fails again it is #5963: fix the row first (a small test edit by the expectation-rewrite
  rule).
* Nothing is running.  The heavy slot is free.

## Held, each on the owner's word (the owner stopped new subtasks in s547; ask at the start)
1. **THE ROUND** -- `s547/s547r-prompt.md`, written, not launched.  Start facts to give it: main's code sha
   `ade6c029`, MAIN-READY-136, v2-18600.
2. **Kind 3's ONE run**, after the round: s547a waits in worktree `agent-a18dd59322ce9e320` (`92484bf0`,
   `WAITING FOR THE RUN ORDER`; 137 distributions / 433 files).  The order: "main is now <sha>: take the run"; the
   recipe's drift pass first (two admitted files print the clock: judged `drifted`, by the rule, before any PCL run).
   The agent is resumed by SendMessage if it is still addressable; else a new agent from `s547a-prompt.md` + its
   AMENDMENT 1 and the worktree's `scratch/s547a/STOP.md`.
3. After the run: its census, then the META REVIEW (due ~s548).

## Also open
* #684 (match variables restored at a block's end) has a sample face now and no `frequency`: settle it when the next
  fix batch is picked.  #5962 (`write` with a format is silent).  #5960 #5961 (rare, `PCL_OPT=none`).
* CLAUDE.md is at 39,982 of 40,000 characters: the next status edit shortens something first.
* WORKTREES: a worktree is removed when its batch is merged (the owner, s547; memory `feedback_remove_old_worktrees`).
  Left on purpose: s547a's, s547w's, and `agent-a2e094e8f372e5f03` (s523c, unmerged commits).  Four old branches
  without a worktree carry unmerged commits (s502e, s506f, s519a, s519b), and `~/pcl-agent-scratch` is 17 GB: the
  owner was told and has not said to remove either.
