---
name: feedback-remove-old-worktrees
description: Remove an agent worktree as soon as its batch is merged and no longer needed; never let them pile up under .claude/worktrees
metadata:
  node_type: memory
  type: feedback
  originSessionId: b3765b1b-3437-45ec-b0b5-8dca8c1af136
  modified: 2026-12-05T22:38:39.858Z
---

Remove old agent worktrees that are not needed any more -- as part of each merge, not at some later cleanup.

**Why:** on 2026-12-06 (s547) the USER found `pcl/` at 52 GB: 100 agent worktrees under `.claude/worktrees/`, 97 of them long merged, 46.6 GB of it their `scratch/` directories (tree extractions, corpus runs, logs).  The USER had to ask for the cleanup, and was not pleased; the instruction for the future was given in the same breath.  An earlier cleanup on the USER's word was s513 (61 worktrees).

**How to apply:** when a batch is MERGED and its merge gate has passed, the same step that writes the marker also removes its worktree (`git worktree remove --force`, then `git branch -d` of its branch -- the safe delete, which refuses an unmerged branch) after copying the small state a later reader may want (STOP.md, MODEL.txt, drafts, `legs/*.log`) to `~/pcl-agent-scratch/wt-archive/<worktree>/`.  A PPI clone inside a scratch directory is checked first: every branch head must be in the bare mirror.  Kept: a worktree whose agent is still running or waiting for an order, and one whose branch has commits that are not on main (name it in the running notes with the reason).  At session end `ls .claude/worktrees` should list only those.  Do it without a long inspection first -- my interpretation of the USER's interruption of a census command: act, do not survey.

**What the archive must hold (s552, 2026-12-19, my slip):** archiving s551d I kept its leg scripts and logs but not `scratch/s551d/m4/bench/` -- the bench PROGRAM a later re-measurement needed was gone.  Copy the WHOLE `scratch/<label>/` minus only tree extractions and other large regenerable directories (check with `du -sh scratch/<label>/*` first; s551f's whole scratch was 157 MB and went in whole).  Programs, fixtures and stand-ins a log refers to are never the part to leave out.

**s552 addition:** the archive leaves a directory out only when it IS a tree extraction (it holds `pl2cl`) or a
cache -- never by size.  A size test (10 MB) lost s552b's whole CPAN-D run outputs (63 MB); only its log survived.
The script: `~/pcl-agent-scratch/s552/review/archive-wt.sh LABEL agent-DIR` (copy it into the next session's
review directory).
