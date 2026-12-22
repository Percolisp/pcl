# How a session of the reviewing session starts

In this order; each step ends before the next one's choice is made.  Why: `docs/method-review-s553.md` sections 4
and 9 -- what ends in no merge was remembered by hand, and slipped; the owner's ruling of 2026-12-23 is that
periodic reviews run INSIDE a session, at its start.

1. **Read the resume note** (`sNNN/resume-after-stop.md` of the last session) and open this session's running notes
   `sNNN/PAUSE-sNNN.md`.  The notes file is what makes the calendar count the new session: create it BEFORE step 2.
2. **`tools/review-calendar.pl`** (two seconds; about fifteen once the mechanism clusters are in it).  Copy its
   DUE lines and its `REVIEW-CALENDAR: N due, M soon of K` line into the notes.
   A `BROKEN` row is mended now.  A row whose `grace` ends this session is decided now: do it, or re-date it with the
   reason.  A threshold is not raised.
3. **Read what other people wrote**: the CI and install-matrix runs of the last push, and the upstream PPI pull
   request (memory `project_ppi_pr459_maintainer_review`).  Then
   `tools/review-calendar.pl --done ci-read --session sNNN` and `--done ppi-upstream --session sNNN`.
4. **Finish what waits**: the batches the resume note names as stopped or merge-ready go first (put things live before
   new work).
5. **Launch ONE instruments batch**: copy `instruments-batch-template.md` to `sNNN/sNNNi-prompt.md`, fill its three
   fields, launch it like any batch.  It has a place; it is not squeezed in beside the full number.
6. **Is this a review session?**  Count the DUE rows of step 2 as PIECES OF WORK: every `round-`, `sample-` and
   `closed-sets-whole` row together is ONE piece (the round); each `fresh-draw-` row and each `review` row is one; the
   duties, `closed-sets-quick` and `scaling-map` are none (steps 3 and 5 do them).  **At FOUR pieces or more it is a
   review session: no fix batch is launched, and the due reviews are its batches** -- the round first, then the row
   furthest over its threshold.  (Four is a proposal from the table of s553, where the count was five: the round, two
   fresh draws, the parser review, the task sweep.  Two agents at a time finish about four such pieces in a session.)
   Below four, a due piece still takes its place before a fix batch does.
7. **Then choose the fix batches**, from the instruments batch's report (what MOVED, the empty rows of the closed-set
   tables) and from the mechanism clusters (`tools/task-triage.pl --mechanisms`): a cluster flagged
   `STRUCTURAL-CANDIDATE` gets ONE design task, not another fix batch for its next hole.

**When a review lands** (its merge, or its report when nothing merges): `tools/review-calendar.pl --done SLUG --session
sNNN --commit SHA`, SHA = the commit it MEASURED, in the records commit.  A row with trigger `history` dates itself.
**At the session's end**: only running, waiting and unmerged worktrees are left (`--done worktree-cleanup`), and the
hand-over note quotes the calendar's DUE lines.
