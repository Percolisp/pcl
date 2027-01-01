# s557 -- running notes (newest section last)

Started 2027-01-01 11:42 (the box freshly logged in) from `session-start.md` and `s556/resume-after-stop.md`.  Main
at the start: records tip `f00ad25b2`, code MAIN-READY-204 `105b9b3ca`, generation v2-25850.

## START (2027-01-01)

- **The owner at the start:** continue; then (11:5x): as the earlier sessions did, run as many subtasks as fit in
  memory and processor.  Read as: the two-at-a-time default is lifted FOR s557, and the ask-first word of
  2026-12-27 ended with it (a resume and a new batch are both launched without asking; the quiet window still needs
  an empty box, so it waits for a gap).
- **The machine:** 12 GB, 10 GB available at the start; `localsearch-3` 280 MB a minute after the login (the fix of
  12-27 holds); the watchdog `s513/memwatch.pl` started 11:44 as a background task.
- **CI:** the run of -204's push GREEN (52101905920, 23 min), the two records pushes after it GREEN, the install
  matrix GREEN on its schedule run of 2026-12-28.  `--done ci-read --session s557` run.
- **PPI pull request #459:** OPEN, no new comment since 2026-12-12.  Upstream since the last read: #486 MERGED
  (12-24), #497 merged (the maintainer's own, GH#477); #483 and #496 still OPEN; two new open ones, #501 (signatures
  after `use Mojo::Base ..., -signatures`) and #502 (issue #327, a Unicode bareword) -- not ports of ours.  Of his
  ports of our fixes only #483 (and #480, not re-read) is open: the rebase batch comes closer; reading unchanged
  (no rebase batch until his ports are in; no PPI commit without the owner).  `--done ppi-upstream --session s557`.
- **The calendar** (`tools/review-calendar.pl`): `REVIEW-CALENDAR: 29 due, 0 soon of 41 -- session s557,
  MAIN-READY-204`.  DUE: the round's rows (round-board, round-companion-quick, round-companion-full,
  closed-sets-whole, sample-pwc / -pwcb / -pwcin / -pwcfed / -cpanr / -cpanrb / -cpanrc / -cpanrd / -cpand / -cpandb
  / -cpandc / -cpanx / -cpanxb), round-bench, soak, speed-real-programs, merge-rosetta, fresh-draw-cpand,
  fresh-draw-cpanx, closed-sets-quick, mechanism-read, mechanism-cluster (raw-slot-verdict), ppi-upstream, ci-read,
  worktree-cleanup.  No BROKEN row.
- **The guard was RED at the first minute, as the hand-over said** (18 rows at twice their threshold).  Decided: the
  fifteen rows of the round get a grace for s557 (s556z is resumed in place first thing and lands in s557);
  `round-bench` and `soak` get a grace for s557 as the debt of the quiet window; `worktree-cleanup` is marked done
  (the 30 worktrees left are exactly the hand-over's KEPT list: four batches, four of the quiet window with their
  side trees, the round's sample tree and fourteen bisect trees).  No threshold was raised.  The guard passes.
- **Pieces due (step 6):** the round (one), fresh-draw-cpand, fresh-draw-cpanx = three: not a review session; each
  takes its place before a fix batch.
- **My tools:** the scripts of `s556/review/` copied to `~/pcl-agent-scratch/s557/review/` (the scripts only: the
  directory holds 790 MB of closed-set output, some of it unreadable by design -- a `cp -a` of the whole is a slip).

## 11:55 -- the three resumes launched (Opus 5.6, in place, each from its STOP file)

| batch | worktree | ids | generation | what |
|---|---|---|---|---|
| s556j | `agent-a6a42952079cc717d` | 8790-8809 | v2-26000 (reserved) | prototypes and words; rebase over s556k and -205, the full bars |
| s556t2 | `agent-aa73112625c686595` | its own, then 8910-8919 | none | the `import-facts` table; rebase, one leg, prove-core |
| s556z | `agent-a8a6b89ef99b398f2` | its own, then 8920-8959 | none | THE ROUND on -197: the samples left, the ten-table record, the records |

s556n (ACCEPTED) is merged by me as -205: rebase over the records, the merge gate.  NEXT FREE id (mine): 8960.
