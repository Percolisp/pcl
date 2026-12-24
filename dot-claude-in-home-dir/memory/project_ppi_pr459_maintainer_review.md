---
name: project-ppi-pr459-maintainer-review
description: "PPI upstream pull request #459: the maintainer rebased our series himself (pcl_rewrite, whole-tree tests); our comparison is done and clean (2026-12-12); pushed into the pull request on the owner`s word; now the maintainer merges in parts and we rebase after each"
metadata:
  type: project
---

**READ 2026-12-24 (s554 start): no new comment on #459; the maintainer MERGED four more ports 2026-12-22 / 23 -- #494 #492 #488 #490 (with #491 #495 #484 #476 earlier); OPEN: #489 #486 #480 #483; reading unchanged (no rebase batch until his ports are in).  EARLIER, 2026-12-18 (s552 start): no new comment, but upstream master moved from our base `455bfa73` to `f9d62738` (52 commits; releases 1.292 - 1.294: `Params::Util` -> `Params::SomeUtil`, caret variables GH#478, `use feature` on its own line GH#460) and the maintainer is PORTING our fixes himself, one pull request per fix, each crediting the series: #486 #489 #490 #491 #492 (+ #480), all OPEN; two issues for cases the series does not fix: #482 (not in PCL), #487 (in PCL: task #6583).  #459 is `dirty`; a trial rebase of the 163 commits stops at the second commit.  MY READING, given to the owner: no rebase batch until his ports are merged (each port would conflict again); then ONE PPI batch rebases what is left, re-vendors (the dependency list changes: tell the owner BEFORE) and takes the canary both ways + corpus-diff + the sweep.**

**STATE 2026-12-12: the maintainer chose his own route.** He rebased our series himself as `Perl-Critic/PPI` branch `pcl_rewrite` (`d4630fb3`, on the same base `455bfa73`): the code as it was, every test rewritten as a whole-tree test (`test_document` / `test_statement`, `t/lib/PPI/Test/Tree.pm`, format in the branch CLAUDE.md), TODOs ending in the commit that fixes the row. His plan: (1) we compare it to `pcl`, (2) we give a go-ahead and push it into the pull request, (3) he reads and merges to master in parts, (4) we rebase on master after each part.

**Step 1 is DONE (this session), verdict: nothing lost, go ahead.** Measured: `lib/` tree identical at the tips (`aa8c7cf0`, = `vendor/PPI/lib`); 161 of 163 commits pair by subject with an identical non-test patch and the same order (our two test-only "no longer TODO" commits are folded in; his two new ones add the helper and the CLAUDE.md note); every snippet of the seven changed test files is still tested; `prove -l -r t` passes on each of his 163 commits with no TODO row passing; per snippet and per commit pair no rewritten row is weaker than ours, three are stricter; the series rebases on master 1.292 without a conflict and passes there. One note sent along, not blocking: an attribute on `class` / `field` / `method` is `Operator :` + `Word`, on `sub` / `my` a `Token::Attribute`, and a whole-tree row now pins it.

**STEP 2 IS DONE (2026-12-12, on the owner`s word): the go-ahead is sent by the owner; tag `pcl-before-rewrite` = `3cd86dab` in the fork and the bare mirror; `d4630fb3` pushed over `Percolisp/PPI` `pcl` (the head of #459); the bare mirror reset; `vendor/PPI/UPSTREAM` rewritten (stamp only); records in `docs/ppi-fix-at-source-s527.md` section 12 + DECIDED `## s550`. NOW WAITING ON THE MAINTAINER: he reads and merges to master in parts; READ THE PULL REQUEST AT EACH SESSION START (`gh api repos/Perl-Critic/PPI/issues/459/comments`) and tell the owner when a part is merged -- then our side rebases the rest on master (step 4) and re-vendors (`lib/` moves then: the canary both ways, corpus-diff, the sweep). A new PPI fix follows HIS test format (a whole-tree row, TODO removed in the fixing commit).** The expression-tree question (his guess is right: `Pl::PExpr` builds precedence trees over a statement`s flat children) becomes an upstream issue AFTER the series is in.

**How the comparison was made (repeat it at step 4):** pair commits by subject; `git patch-id` of the diff outside `t/`; record every text handed to `PPI::Tokenizer->new` while each test file runs (a `-M` wrapper) and attribute each TAP row to its snippet, on every commit of both branches; ignore the `no errors` / `PPI::Document` rows of `safe_new`, which fail on purpose inside a TODO. `Test::InDistDir` is not installed here: a no-op stand-in on `-I`.

--- the history up to 2026-12-09 follows ---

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
