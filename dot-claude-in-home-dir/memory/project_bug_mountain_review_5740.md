---
name: project_bug_mountain_review_5740
description: "USER 2026-11-28 -- fix batches find as many bugs as they fix; #5740 (compare patch families with perl's own implementation) is the next session's FIRST work, and the project's continuation depends on a structural answer"
metadata:
  node_type: memory
  type: project
  originSessionId: da877b68-8f1d-4a30-8e34-d9bf29cd7703
  modified: 2026-11-28T22:03:41.277Z
---

At the end of s543 (2026-11-28) the USER observed that the fix batches find at least as many bugs as they fix (s543y: five fixed, eight filed; ordinary 27 -> 22, rare 62 -> 69) and stated the stake plainly: unless a way is found to get out from under the near-endless stream of bugs and small incompatibilities, the project will have to be given up soon.  Task **#5740** was filed on the USER's word: compare PCL's patch FAMILIES with perl's own implementation, mechanism by mechanism (hints at eval, the lexer's expect state, per-value flags, context, the match scope, the save stack).

**Why:** the USER's hypothesis, which the reviewing session shares: much of perl's behaviour in an area follows from ONE simple implementation choice; PCL approximates it with per-shape patches, so each fix exposes the next shape.  Where PCL ported perl's rule (the identifier predicate, `intuit_more`, pack) the neighbours stopped.

**How to apply:** the next session STARTS with #5740's step 1 -- the cheap count (found per fixed over the last ten batches, each fix and neighbour classified by perl mechanism) -- BEFORE launching any NEW fix batch (finishing the three batches stopped on 2026-11-29 runs beside it: `briefs-and-rules-for-claude-subagents/s543/resume-after-stop.md`), and reports the numbers to the USER honestly, including "the hypothesis is dead" if no mechanism collects more than a handful.  Do not answer this concern with another round of single fixes or with a rising Rosetta number alone: the question is whether the found-per-fixed ratio can be bent, and the answer must be a measurement.  It is review and design work for the reviewing session, not an execution agent ([[feedback_fable_never_executes_delegate_to_opus]] still holds for any PORT that follows).  Related: [[project_subset_freeze_s543]], [[feedback_structural_first_not_at_any_cost]].
