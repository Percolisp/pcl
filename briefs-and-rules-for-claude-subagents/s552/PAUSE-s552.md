# s552 -- the running notes of the reviewing session (2026-12-18 / 19; newest at the bottom)

## 23:46  START from `s551/resume-after-stop.md`
* CI: green on `ad838cc9` (the head; run 49119043506) and on the two pushes before it; the scheduled install matrix
  of 2026-12-14 green.
* The box: rebooted minutes before the start, nothing running, the heavy queue empty.
* **PPI pull request #459: NO new comment, but upstream MOVED.**  Read with `gh api`:
  - master went from our base `455bfa73` to `f9d62738` (52 commits; releases 1.292, 1.293, 1.294).  Of interest
    to us: `Params::Util` -> `Params::SomeUtil` (a NEW runtime dependency; `YAML::PP` is listed as one too), caret
    variables end after one character (GH#478), `use feature` applies to the rest of its line (GH#460), `~.=` is no
    operator, `PPI::Document->new` error reporting.
  - The maintainer is PORTING our fixes to master himself, one pull request per fix, each crediting the series
    ("ported to master from #459"): #486 (`${$}` and friends), #489 (a regex after a block's `}`), #490 (`<...>`
    after `unlink` and friends), #491 (a `-` after `)` or `]`), #492 (`_` as a hash key / sub name), #480 (multi-valued
    `for`).  ALL OPEN, none merged yet.  He also opened two issues for cases the series does NOT fix: #482 (`v1 =>`
    tokenized as a version) and #487 (a comment between the two parts of `s[...][...]`).
  - #459 itself is now `dirty` (conflicts with master).  A trial rebase of the 163 commits onto `f9d62738` stops at
    the SECOND commit (a test file), so step 4 of his plan (we rebase after each merged part) is real work, not a
    fast-forward -- and it would be repeated after each of his ports.
  - PROBED against PCL: #482 does not show (`my %h = (v1 => 1); print $h{v1}, keys %h` = perl); #487 DOES -- both
    statements are dropped loudly.  Filed #6583.
  - MY READING, for the owner (nothing sent, nothing pushed): the process has changed from "he merges #459 in
    parts" to "he re-lands each fix as his own pull request"; no part of #459 is merged, he has not asked for a
    rebase, and a rebase now would conflict again with each port.  So: NO rebase batch yet; re-read at each session
    start; when his ports are merged, ONE PPI batch rebases what is left onto master, re-vendors and takes the
    canary both ways + corpus-diff + the sweep.  THE RE-VENDOR CHANGES PCL's DEPENDENCY LIST (Params::SomeUtil
    for Params::Util; check YAML::PP is still loaded only on demand, our commit `9455fafb`): CI, the installer and the
    install matrix move with it -- an owner-visible change, to be said before it is done.

## 23:49  s551d AND s551c RESUMED (two new Opus agents, each on its waiting worktree; the default of two)
* s551d (`agent-a2df5dbec69a620c9`, HEAD `210fcf56`, v2-20400): rebase onto `ad838cc9`, the sweep, the instruments,
  the full gate, records.  RULED in the launch message: NO placement padding for the method-call bench row (a dummy
  defun that aligns code today moves with the next edit); it re-measures the row three rounds on the final tree.
  Told that deep recursion is on hold (member 1 is final as measured).
* s551c (`agent-aa6eca77926c8c9fd`, HEAD `33c9243c`): rebase, objchurn, the #5518 re-take, everyday, the sweep, the
  full gate, THE SERVER HOUR last (exclusive), records.
* s551f (the fourth kind) waits for a free slot.

## 23:55 - 00:25  REVIEW PROBES of s551c members 2 and 3 (perl -> main -> tree), `~/pcl-agent-scratch/s552/review/p-c/`
* l1.pl (the `$.` / end-of-file tables across the 256-entry prune: 600 + 700 handles, a third closed, a third
  undef'd, reopen, eof, seek, `$.` assigned): tree = main on every line.  One line differs from perl on BOTH
  (`local $. = 77`): filed #6582 (rare).
* s3.pl under `ulimit -n 64` (8 sections of handles dropped unclosed): main dies in every section; the tree is
  perl's on IO::File, gensym + open, socket + accept, explicit close.  **GAP: `socketpair` (sections 1, 2, 5) still
  dies `Too many open files`** -- `%p-socketpair-impl` is the one descriptor-making builtin without
  `%p-with-fd-retry`.  SENT to the agent at 00:12 as a member of the same family (one wrapper + a row; stop and file
  if it is more).
* sp.pl (150,000 socket round trips): main 1.90-1.95 s, tree 1.82-2.06 s (beside two sweeps: noise) -- no cost seen
  for the weak stream cache.
* FOUND ON MAIN, not the batch's, filed: **#6581** `open($d, '>&', $socket)` dies `Bad file descriptor` (loud; the
  inetd / Open3 shape); **#6582** `local $. = N` restores the value, perl localizes only which handle (rare);
  **#6584** `return $.` under `local $.` answers the OUTER handle's count (silent; rare by the rule: perl's own
  IO::Handle and our shim copy to a `my` first, no held program has the shape -- one real program moves it to
  ordinary).  The ordinary idiom (`local $.; while (<$fh>) { ... $. ... }`) is RIGHT (d2.pl), IO::Handle's
  `input_line_number` too (d4.pl).
* Triage after the filing: 1 ordinary (#6560, in s551d) + 122 rare.
