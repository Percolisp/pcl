# s553 -- the running notes of the reviewing session (2026-12-22; newest at the bottom)

## 18:25  START from `s552/resume-after-stop.md`
* The owner at the start: continue; FOUR tasks at a time (for this session; the number counts review agents); the
  box is ours alone (rebooted minutes before; nothing running, the heavy queue empty).
* CI: green on `05bf8cd3` (the head) and the pushes before it; the scheduled install matrix of 2026-12-21 green.
* **PPI pull request #459: no new comment since 2026-12-12.**  Upstream: the maintainer's ports #491 (a `-` after
  `)` or `]`) and #495 (a `-` after a module version) are MERGED (2026-12-19), #484 (caret variables) and #476
  merged 2026-12-15; open: #486 #488 #489 #490 #492 #494 (+ #480 #483).  #488 is his fix for the comment between
  a quote operator and its delimiter (our #6583's family), #494 for `v1 =>` (his issue #482).  My reading is
  unchanged: no rebase batch until his ports are in; told to the owner at the session's first report.

## 18:30  THE SOAK FIRST (the owner's word at the end of s552)
* s552e resumed by a NEW Opus agent on `agent-a9fea2894e0e5c509`, alone on the box: the soak (objchurn 10 minutes,
  exclusive) started 18:31:18; then the rebase onto `05bf8cd3` (records only), the targeted guards, the three record
  steps, MERGE-READY.  Nothing else is launched until the leg has ended.

## 18:30 - 18:45  Written while the soak held the box (reading and writing only)
* **`s553/s553a-prompt.md`** -- the runtime scaling fix batch, part 1: #6787 (a failing `\G` scans to the end),
  #6786 (the pos / `each` tables weak), #6791 (the scanner cache's bound) and the soak's server learning the request
  shape of the review's 6.8.  RULED in the brief: #6791 = `clrhash` at a cap C taken from the population (a
  two-generation table only if a C + 1 round-robin shows a recompile storm); a pos slot on the box is NOT built
  (a number above 3 % on the `//g` or `each` loop comes back to me).  Runtime only: no generation.  Ids 6900-6919.
* **`s553/s553b-prompt.md`** -- part 2, strings: #6780 (c) (a read at the buffer's end is an append), #6783
  (`rindex`), #6789 shape (ii) (RULED on the review's measurements: the readers take the box through the existing
  compiler-macro mechanism; no displaced view), #6788 (`readdir`), #6784 (`sprintf`), #6781 (A) the lazy snapshot
  (kept only if the bench's call rows hold within 1 %, else reverted), #6780 (a) as a design note only.  Ids
  6920-6939.  OUT, for the owner's code-generator decision: #6785 (`keys` counted: an emission change) and #6782.
* **`s553/s553w-prompt.md`** -- #6880's collecting half: one read-only agent, `tools/where-we-are.pl` + the
  evidence sections of `docs/where-we-are-s553.md`; the answers page, the options and the recommendation are mine.
  Ids 6940-6949.
* **RULED for s552h** (the ruling owed, rule 12): (a) the prepared fix IS APPLIED (`pending/p3.pl` + `r25.pl`: an
  anonymous sub that calls through a code reference is a frame; +2.2 % of the closure's anonymous subs, +3.5 ns a
  call each -- correctness over a fix's cost, the cost flagged); (b) #6845 stays filed rare and is listed in
  ns-mro (`pending/ns2.pl`).
* THE ORDER OF THE FOUR PLACES: s552e (finishing) + s552s (rebase + gate) + s552h + s552i now; s553a and s553w take
  the places s552e and s552s free; s553b the next.  The round (-145 .. -155) and the meta review are mine, after.

## 19:05  THE SOAK HAS RUN; three more agents launched (four at a time)
* s552e's first soak leg (18:31) ran on a COLD cache (the box had just rebooted); the agent repeated it warm:
  **18:42 - 18:52, objchurn 10 minutes: 456,383 iterations, 760.6 it/s, RSS 53.1 / 94.2 / 81.5 MB, fds 33 / 1,024,
  exit 0** (s551c's row: 437,130, 729 it/s) -- the judgement and the cold comparison (a third exclusive leg,
  19:00) are in its report.
* LAUNCHED at 19:04, each told the box is held by `s552e-cold` until about 19:10:
  - **s552s** resumed in place (rebase onto `39159312`, the full gate, a smoke cell of the probe for s553a / s553b);
  - **s552h** resumed in place with the ruling (p3 + r25 applied, ns2 listed, the ir-spec drafts); it rebases when
    I send "main is now" after -155, then every bar on the final tree;
  - **s552i** in a new worktree (the compiler half: #6706 #6707 #6592 #1718 #6842), BEFORE numbers in its launch
    message; #6592 half (b) waits for s552h's merge.
