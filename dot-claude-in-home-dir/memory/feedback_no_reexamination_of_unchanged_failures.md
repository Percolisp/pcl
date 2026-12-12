---
name: feedback-no-reexamination-of-unchanged-failures
description: After a test run, examine only what MOVED; failures that fail the same way as when last examined are not read again
metadata:
  type: feedback
---

After a test run (board, companion, sweep, a sample), do NOT do a big examination of failures that fail in the same way as the last time they were examined. Read only the rows that are new, fixed, or changed their face; the unchanged ones keep the cause they already have.

**Why:** the owner's instruction, s550 (2026-12-12), given while a recovery-load switch for the board (#6371) and a transpile-failure task were being planned -- both could have turned into a full re-reading of every failing file after each run. My interpretation: the cost is agent time and tokens spent re-deriving causes that the baseline's cause column already holds.

**How to apply:** a brief that includes a run says "the diff against the baseline is what you read; a row whose face is unchanged is not re-run alone and not re-attributed". A new instrument or a runner change (which makes many rows new at once) gets ONE census, then the rule applies again. Related: [[feedback_cause_not_count]] (a NEW failure still gets its cause), [[project_sample_by_kind_main_loop_s545]].
