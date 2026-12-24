---
name: feedback_two_agents_at_a_time
description: USER (2026-09-05, s470) — after the round-28 batch, run at most TWO Opus subjobs concurrently (was three); successors still launch immediately when one finishes, but only while fewer than two are running
metadata:
  type: feedback
---

USER, 2026-09-05 (s470), after a day of three-to-four concurrent agents: "After these,
please try to limit to two at a time. :-)"

**Why:** four concurrent Opus agents plus Fable's own sweeps hit the session rate limit
repeatedly (three cuts in one day, every agent resumed via SendMessage each time), and the
shared box made every bench number a load reading.

**How to apply:** the standing "launch the successor immediately when a subjob finishes"
rule stays, but the cap is TWO running execution agents (one perf agent at a time within
that).  When the four in flight at the time of the ruling (BP, BQ, BS, BR) finish, let the
count fall to one before launching the next brief from the pipeline.  Review/merge/sweep
work by Fable does not count against the two.  Supersedes the "max 3 execution agents"
figure in [[project_s421_opus_agents_inflight]] and the s452 interleaved-plan line.

**Update (USER 2026-09-26, s498):** after Fable asked "two at a time?" the USER first said "run 2
parallel jobs", then "Ah, run three subjobs at a time."  The cap is whatever the USER states at
the start of a session; the default when nothing is said stays TWO.  s498 ran three: s494p
(resumed), s497b, s498c.

**Update (USER 2026-11-27, s543):** the default is TWO.  When the USER names another number ("run three
subtasks at a time"), it holds FOR THAT SESSION only -- write "for this session" after it in every record,
and fall back to two in the next session without asking.  (Fable had first read a second message of that day
as making three the standing default; the USER corrected it.)

**s552 (2026-12-19), a correction by the owner:** the number counts EVERY agent -- a review or measuring agent
too, not only batches.  I had launched two review agents "beside" three batch slots (five running); the owner's
word: do not start a new one when an old one finishes until the count is back at the session's number (three in
s552), then keep it there.  **How to apply:** before any Agent launch, count ALL running agents; "it is only
read-and-measure work" is not a reason to exceed the number (my interpretation of the why: the usage limit and
the box are shared by all of them).

**s555 (2026-12-25), the other direction:** the owner gave the box for the session ("as many subtasks as fit",
as in s554) and three hours later asked whether I really ran as many as possible: the load was 3.6 of 16 cores
with 11 GB available and three agents running.  I had capped the session myself with "a review session launches
no fix batch" and by waiting for merges before briefing the next work.  **How to apply (my reading):** when the
session's number is "as many as fit", the cap is the BOX, not the session's type: after each merge or report read
`uptime` and `free -m`, and while cores and memory are free, brief and launch the next work at once (fix batches
for causes the samples just found, the calendar's due reviews); a rule of my own about what a review session
does is not a reason to leave the box idle.  The limit that remains is what I can review and merge soundly.
