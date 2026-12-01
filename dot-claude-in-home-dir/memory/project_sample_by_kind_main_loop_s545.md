---
name: project-sample-by-kind-main-loop-s545
description: "USER ruling 2026-12-02 - the main loop is a SAMPLE of a KIND of real program (draw, one confined run, census, fix the head, list the rare); source reads only on demand; the contract \"a difference not listed is a bug\""
metadata:
  node_type: memory
  type: project
  originSessionId: e4d661f5-3642-4eab-b04a-31c6a09c42b5
  modified: 2026-12-01T22:01:09.173Z
---

Since 2026-12-02 (the USER's ruling on `docs/method-review-s545.md` section 9, decisions 1-3) the project's main loop is: **pick a KIND of real program nobody tuned PCL for -> fix the rule of the draw BEFORE looking -> ONE confined run -> a census of every failure (silent wrongs first) -> fix the causes that break two or more programs -> list the rare ones -> check on a fresh draw.**  The live order of kinds is the s545 block at the top of `docs/plan-post-s433.md` section 1.

**Why:** the method review measured that bugs come by KIND of program, not by language feature -- Rosetta and the Weekly Challenge sample share NO in-scope cause; the fresh sample's 86 failures were 20 causes and two held 60; the held-out census found 30 unfiled causes in about two agent-hours while probing next to fixes produced 273 of 643 tasks, mostly rare, and had found 8 of the 45 causes held-out programs hit; the cause breaking 27 fresh programs had sat a month at low priority because no runner starts a script the way a user does.

**How to apply:**
- A brief for a FIX batch names causes a sample found, ranked by programs broken; the sample's run BEFORE -> AFTER is its bar.  After its first fix batch a sample is a TUNED corpus (a regression guard), no longer held out.
- NO probing of neighbouring spellings around a fix; exactly one probe for the shape the fix could break.  A rare difference met by accident = one listed `ns-` entry per family ([[project_subset_freeze_s543]], DECIDED `## s545`).
- The reads against perl's source (#5801-#5804) are taken ONLY where a sample shows the family.
- Which kinds and their order are MINE (the USER left it): Weekly Challenge half A's causes -> scripts that refer to input (half A's candidates refused for `@ARGV` / STDIN) -> a random sample of pure-Perl CPAN dists' tests -> module synopses -> one-liners.  Weekly Challenge half B stays UNREAD for the exit.
- Fetched programs run ONLY confined (`tools/pcl-confined`); a perl process that may run away is capped by `ulimit -v`, never by a cgroup limit expected to fire (the USER sees every kernel kill).
- Run programs the way a user does: first run, cold cache, through `pcl`.
- THE CONTRACT (the USER: "obvious"): a difference from perl that `docs/not-supported.md` does not list is a bug; every published number names corpus, date, pass count, total.
- A stopping rule per kind: done when a fresh draw of 1,000 shows at most 12 failures with an unseen cause (98 %).
- The next look from above ([[feedback-meta-review-every-few-sessions]], due ~s547-s548) asks first: did kinds 2 and 3 converge like the first two?  That claim rests on two kinds only.
