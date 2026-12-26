---
name: project-details-plan-s556
description: "When the owner asks again \"is PCL viable / does fixing converge / why a bug for every one we fix\" -- the measured answer is kept in docs/details-plan-s556.md (task #8504, eight studies); read its section 0 FIRST"
metadata:
  node_type: memory
  type: project
  originSessionId: c050c56f-18c6-41d1-bfda-975ddaac2ec2
  modified: 2026-12-26T22:14:40.011Z
---

**The owner asked on 2026-12-26 (s556), and said they would ask again in a month:** the parser and the compiler are more or less done, what is left is details; everything thought of has been tried and a fix still seems to find another bug -- how is this solved, is PCL viable?

**The target, in the owner's clarification of 2026-12-27 (paraphrased):** once everything is evaluated, an evaluation of whether PCL is possible at all, and if so the way there.  So the answer always OPENS with a verdict per kind of program (yes / no / yes up to a stated line, on which numbers, what would overturn it) and only then gives methods; a "no" for a kind is said as plainly as a "yes".

**Where the answer is kept:** `docs/details-plan-s556.md` (section 0 = where it stands and the short answer; section 1 = THE PLAN, written by the reviewing session from the studies; sections 2-9 = the studies).  Task **#8504**, studies **#8505 .. #8512**.  Calendar row `details-plan` (every third session).  `docs/DECIDED.md` has the keywords (viable, converge, bug mountain, found per fixed).  Earlier forms of the same question: [[project_bug_mountain_review_5740]], `docs/where-we-are-s553.md` (#6880), the method reviews ([[feedback_meta_review_every_few_sessions]]).

**Why:** the question recurs and was each time answered from memory or re-derived.  The owner asked that it be findable.

**How to apply:** when the question comes up in any wording, do NOT answer from memory and do NOT propose a new bug-finding method first.  (1) Read section 0 of the doc; (2) retake its numbers (`tools/draw-forecast.pl`; found per fixed by `frequency`; `tools/task-triage.pl`; the newest fresh draw per kind) and say which MOVED since the date in section 0; (3) answer with the split, not one number: ordinary bugs against the rare list, scripts against code with dependencies; (4) update section 0 in place.  #8504 lists what has already been tried.

**THE VERDICT (section 1, written 2026-12-27 and ACCEPTED by the owner the same night: 1f -- the way stands, the five structural changes are all to be done in any order, scope-exit DESTROY comes back to the owner with a count, XS waits until pure Perl works; the plan`s 1c (5) IS THE QUEUE; rare differences are removed by the CAUSE through generated tables or by structure, 1g):** PCL is POSSIBLE as a Perl for programs that need core Perl and pure-Perl modules -- reached for scripts to within the list of limits, a bounded amount of work for pure-Perl CPAN code to a stated RATE, never "everything".  It is NOT possible on this road as "a Perl that runs CPAN": two thirds of CPAN reaches compiled (XS) code.  The way there: draws of real programs FIND the ordinary bugs (kinds 3 and 4 now), generation SHOWS a class finished (operator matrix, place cross product, parse comparer), structure PREVENTS (one answerer per question; the bar is the list of askers); the rare list is a list, not a queue; the CPAN finish line is a rate (below 3 new ordinary silent wrongs per 100 unread distributions) under a BUDGET of four draw-and-fix rounds per kind, after which the rate is published whatever it is.  Expected cost to the end of that rule: two to four sessions.

**The evidence in short** (all eight studies in):
- "A bug per fix" is true as a count (0.82 found per fixed) and false for ORDINARY bugs (0.22, falling).  The RARE list grows (133 -> 210 open); our own probes and tables file most of it.
- Plain scripts converge (fresh draw PWC-A2: 120 of 124, no new cause).  Code with dependencies does not visibly: 2.7 to 4.3 new ordinary silent wrongs per 100 unread CPAN distributions; a RATE is the measurable finish line there, not "none".
- Three classes, three cures (of 465 wrong behaviours since s545): a missing case of a closed set 45 % (enumerate by generation from perl's own tables), an interaction of two working features 20 % (generated cross products), one question with two answerers 14 % but 29 % of the ordinary silent ones (one answerer).  Today's hand tables found 29 of 208 and 1 of 92.
- The parser: operator grouping agrees with perl on all 13,683 statements compared (study 3).  Every generated finder (operator matrix, place cross product, perl's own suite) finds RARE causes almost only; programs find the ordinary ones (study 1: 57 %).  A structural change pays when EVERY asker is moved (overload: 6 ordinary silent wrongs -> 0; the builtin class table: not lowered).
- Not known, and not knowable cheaply: whether the CPAN rate FALLS (about 1,900 units a side to tell 2.5 from half of it) -- hence the budget rule.
