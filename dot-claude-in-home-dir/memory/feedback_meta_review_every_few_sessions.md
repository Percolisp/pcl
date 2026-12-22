---
name: feedback-meta-review-every-few-sessions
description: "Standing order (USER s545) - every two or three sessions step back and ask \"are we doing the right thing?\" at the level of the METHOD, in a subtask or by the reviewing session itself"
metadata:
  node_type: memory
  type: feedback
  originSessionId: e4d661f5-3642-4eab-b04a-31c6a09c42b5
  modified: 2026-12-01T18:50:46.003Z
---

Every two or three sessions the reviewing session looks at the work from above: not "which bug next" but "is this way of working going to get there, and is there a better one?" -- either as a subtask (an Opus study with a written design) or by the reviewing session itself.  The result is a short write-up for the USER with measurements, a recommendation, and the decisions that are the USER's.

**Why:** in s545 (2026-12-01) the USER judged that fixing incompatibilities one by one "will never work" and asked for a step-back study; the outline (#5808, seven measured work packages -> `docs/method-review-s545.md`) was liked ("try to look at things from above like that ... every two or three sessions in the future"), and the USER left its scope and staffing to the reviewing session's judgement.  The record agreed with the USER: 0.8 bugs found per bug fixed, the unseen failures are breadth (34 of 51 causes broke one program each), and nothing measured how long the tail is.

**How to apply:**
- Track the cadence: the first one is #5808 (s545).  THE SECOND IS DONE: s550, 2026-12-12, `docs/method-review-s550.md` (a read-only Opus study of the records in about 20 minutes + my synthesis; that form worked).  THE THIRD IS DONE: s553, 2026-12-22, `docs/method-review-s553.md` (written by me on the tables of the #6880 collecting agent: that form worked too).  THE FOURTH IS DUE at about s556; it should read whether the round and the fresh draws kept their place as batches, what CPAN-R2 gave against its thresholds, whether the walk step was used for dependency code, and the cost per fixed task from the tokens recorded at each merge.  The next is due at about s547-s548; write "META REVIEW DUE sNNN" into the STATE line of MEMORY.md when one finishes, and raise it at that session's opening.
- It is a study, not a fix batch: each question ends in a MEASUREMENT (what a method found per cost; how much is left; what a prototype recovers of a known answer), never an opinion alone.
- Check `docs/DECIDED.md` for rulings a "new idea" would re-open (e.g. the op-tree front end was ruled off 2026-10-24) and say so instead of re-proposing.
- Deliver ONE document, plain words, the answer in its first paragraph.
- Related: [[feedback_fable_never_executes_delegate_to_opus]] (the measurements are Opus work, the synthesis is mine), [[project_bug_mountain_review_5740]] (the earlier step of the same question).
- My interpretation, not the USER's words: "either in a subtask or by yourself" means the form is free; the standing part is the cadence and the altitude.

**Not to be confused (the owner, s552, 2026-12-19):** the meta review is about HOW we work -- is the method right.
A review of whether the PROJECT is reachable (task #6880: can it work, CPAN "expect it to work", faster than perl,
another target, the intermediate code as the product) is a DIFFERENT piece; it does not replace the meta review
and the meta review is not "widened" into it.

**Extended by the owner on 2026-12-23 (s553): periodic reviews and analysis of the parts run INSIDE a session.**  The owner asked for more periodic review and analysis (to catch things like quadratic costs, and to fix the reason behind hundreds of small bugs instead of the hundreds), automatic where possible.  My offer of a night timer / a scheduled workflow / a scheduled cloud agent was turned down as odd: the natural place is a part of a session, or a whole session.  **How to apply:** at session start, before choosing fix batches, read what the review calendar says is due and launch ONE instruments batch (kept probe tables, the scaling map, the due sample); choose fix batches from its report and from the mechanism clusters; when much is due, make the session a review session.  Never propose a runner outside a session again.  The four instruments to build and their order: `docs/method-review-s553.md` section 9 (my design; the owner corrected only where it runs).
