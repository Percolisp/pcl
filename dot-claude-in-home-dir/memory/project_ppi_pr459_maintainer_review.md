---
name: project-ppi-pr459-maintainer-review
description: "PPI upstream pull request #459: the maintainer answered (2026-12-08) and wants to review and integrate; THE USER'S PRIORITY for the session after s549; my recommendation and the drafted reply"
metadata:
  type: project
---

**THE FIRST PRIORITY OF THE SESSION AFTER s549 (the USER, 2026-12-09, at the close of s549: the PPI fixes are prioritized next session).**

The maintainer of PPI answered on pull request #459 (`Perl-Critic/PPI`, head = `Percolisp/PPI` branch `pcl`, 163 commits, 67 groups, tests first). The technical content, paraphrased:

- He wants to integrate much of it and reviews every change himself (with an AI assistant for summaries and checks).
- The first commit (adds `t/ppi_bugs_pcl.t` with 91 cases at once) is a lot to read; the whole is a lot.
- He will have opinions that lead to rebasing and refactoring, and asks which we prefer: (a) he REQUESTS changes and our side reworks the branch, or (b) he PULLS things in, adjusts them, keeps the attribution, and we rebase.
- Tracking, his proposal: ONE comment on the pull request with a checkbox per case of `t/ppi_bugs_pcl.t`; a ticked case is read and accepted; change requests are bullets under the case; he pings separately when a batch of requests has piled up (edits do not notify). He asks whether that works or whether we prefer line review comments.

**My recommendation, given to the USER in s549 (the USER has NOT decided yet and has NOT posted a reply):**

- Both, by kind: spelling / naming / test layout he adjusts himself and we rebase; a DIFFERENT FIX is requested and reworked here, because a rework can be checked against perl's own reading of the case, PPI's suite and PCL's gate + sweep (perl's own tests and 30 CPAN distributions through PPI). Offer to run his master through that net after he adjusts things.
- The size: offer to dissolve the first commit (each case arrives with its fix) or split the pull request per group -- ONLY if he asks; it is a history rework.
- The checkbox comment works: the case names are the keys of `Pl/PPIBugs.pm` / `docs/ppi-upstream-bugs.md`. We answer each ping with one comment, case -> new commit. Line comments are fine for line-specific points.
- A draft reply in the USER's voice is in the s549 conversation and in `briefs-and-rules-for-claude-subagents/s549/ppi-459-reply-draft.md`; it leaves out how the work is produced and how much the USER has read -- a sentence for the USER to add in their own words.

**Why:** upstreaming is the only way the vendored fork ever ends; the maintainer is waiting on an answer.

**How to apply:** OPEN THE NEXT SESSION WITH THIS, before the stopped batches: (1) the USER decides the reply (post it themselves, or tell me to post with `gh`); (2) on the USER's word, TAG the current tip of `pcl` in the fork before the first force-push (the pull request's head is the same branch PCL vendors from; the vendored copy in the tree is unaffected until a refresh); (3) the PPI program, closed in s543 ([[project-ppi-batches-until-done-s543]]), re-opens as rework batches, one at a time, when he pings -- read the tracking comment at each session start (`gh api`), since edits do not notify; (4) agents never push to GitHub: the reviewing session pushes the fork and edits the pull request. Read `docs/ppi-fix-at-source-s527.md` before any rework brief.
