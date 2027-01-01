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

## 11:46 -- the three resumes launched (Opus 5.6, in place, each from its STOP file)

| batch | worktree | ids | generation | what |
|---|---|---|---|---|
| s556j | `agent-a6a42952079cc717d` | 8790-8809 | v2-26000 (reserved) | prototypes and words; rebase over s556k and -205, the full bars |
| s556t2 | `agent-aa73112625c686595` | its own, then 8910-8919 | none | the `import-facts` table; rebase, one leg, prove-core |
| s556z | `agent-a8a6b89ef99b398f2` | its own, then 8920-8959 | none | THE ROUND on -197: the samples left, the ten-table record, the records |

s556n (ACCEPTED) is merged by me as -205: rebase over the records, the merge gate.  NEXT FREE id (mine): 8960.

(The heading above first said 11:55: written without running `date`; the legs' own START lines say 11:46.)

## 12:03 -- s556n MERGED = MAIN-READY-205 `ca7e3c6dd` (v2-25950); three new batches

- s556n rebased over the records by me (one commit, no conflict), fast-forwarded, the merge gate on merged main:
  **388 files / 13,867 rows `Result: PASS`** (611 s beside three other legs), Rosetta 630 of 650 on the first run,
  everyday 116 of 122 twice (log `~/pcl-agent-scratch/s557/review/merge-gate-205.log`, END rc=0 12:03:43).
  NOT SWEPT on its final form (its sweep, 18,861 clean, was of the first form of `%p-viv-slot`): s556j's final sweep
  runs on a tree that holds -205 and is the first sweep of it -- said in s556j's resume message.
- #8690 closed (no baseline row is keyed on it on main; the board rows of `Algorithm-Diff t/oo.t` are the round's).
  The cost flag line is in REFERENCE "The cost flags".  #8871 #8872 #8873 stay open.
- CLAUDE.md was 20 characters over its limit after the bump: the IN FLIGHT text shortened; the guard passes.
- `fresh-draw-cpand` marked done for s556 with `4364edb96` (the code CPAN-D3 was measured on, -197; its run names
  the pre-rebase sha `db3a4ad57`): s556r2 merged 07:23 on 12-27, the session was killed eight minutes later and the
  mark was lost.  Pieces due now: the round, fresh-draw-cpanx.
- **#8772 RULED ORDINARY** (it was filed rare): `while (my $left = $total - $done) { $left = $max if $left > $max }`
  is a chunk loop of everyday code.  Loud, so criterion 1's count does not move.  s557b records it.
- The head of draw round 1's two cause tables was read: what breaks two or more units is fixed (s556g, s556k) or in
  s556j, except #7433 (one distribution's first-run compile time, 15 files) and rows keyed on completed tasks
  (#3393 #3397: the rows leg).  No further fix batch comes from there.
- **LAUNCHED (Opus 5.6, fresh worktrees; the briefs are in this directory):**

| batch | agent | ids | generation | what |
|---|---|---|---|---|
| s557a | `a829a4b7b2c8736d0` | 8960-8979 | v2-26050 | #8810: the backslash before a same-character delimiter (ordinary, silent) |
| s557b | `a24ba94089348a89d` | 8980-8989 | none | DESIGN STUDY of the cluster `raw-slot-verdict` (the calendar's `mechanism-cluster` row): #8871 #8872 #8873 #8772 |
| s557c | `a52bf9ca956f0b005` | 8990-8999 | none | DESIGN NOTE for #7072, place-lowering as one function (the fourth structural change of the details plan) |

  The resumed ones: s556j `a44b04bbe6f96db15`, s556t2 `a24c29fe94540fbd8`, s556z `ac4fae5e2d4c14251`.
  s557b was told the boundary with s557c by message (a raw slot is one KIND of place; s557b owns the store-back rule).
- HELD, each with its reason: the instruments batch (launched next, on -205); the rows leg, the harness batch
  (#8561 #8562) and the fresh draw of kind 5 (they edit the baselines the round is editing, or compete with its
  samples for the processors: after the round); the structural batches #7302 family 1 and #7300 door 1 (after s556j
  and s556t2); the quiet window (needs an empty box).
- **TOLD TO THE OWNER in the first message (the duty of 12-27):** the sub frames (#233) -- what a frame is, the
  Moo `has` / `extends` croak location and the 12 board rows it decides, +3.5 ns on a 28 ns anonymous call (+12 %
  micro, the anoncall row +4 %), my recommendation (do it, as a named switch; measure the refinement "a body with no
  call pushes no frame"), and the unanswered heap cap.  NO ANSWER YET to either.
- NEXT FREE id (mine): 9000.
