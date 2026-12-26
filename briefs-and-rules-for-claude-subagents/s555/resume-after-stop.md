# s555 -- RESUME AFTER THE SESSION'S END (the reviewing session; written 2026-12-26 about 02:15, when the owner ended s555)

Read `session-start.md` (one directory up) first, then this file.  `PAUSE-s555.md` is the night's running notes (every
merge, every ruling, every slip); this file is the short form and is NEWER than every section of the notes.

## Where main is

- **MAIN-READY-190 = s555v, code `64eee2dd3` (generation v2-24600), records on top; pushed.  CI green through the -189 pushes; the CI run of the -190 push and of the session-end commit is NOT YET READ (read it before the first merge of s556).**
- Gate 385 files / 13,646 rows `Result: PASS`; Rosetta 627 of 650; everyday 116 of 122; sweep of the train's last
  batches 18,851 (each on its own base, 0 new).  **4 ordinary silent wrongs open**: #7402 (HELD, see below), #8230
  (s555ac member 4), #7562 #7563 (s555ae).
- Merged in s555, MAIN-READY-167 .. -190: s554f, s555g, s555h, s555l, s555j (twice), s555f, s555k (twice), s555s, s555w,
  s555y, s555u, s555ab (twice), s555o, s555m, s555ad (member 1), s555p, s555ac (merge A), s555v; without a number: the
  fresh draws s555c / s555d / s555x, the audits s555n / s555t, the instruments s555i / s555a, and TWO ROUNDS (s553r on
  -162 / -166, s555z on -173 / -179: its numbers are the ones in CLAUDE.md "Test Status").

## The owner's standing words at the end of s555 (2026-12-25 / 26; paraphrased)

- **No new batches** (said 12-25 about 23:55).  ONE exception was approved: the heap from the machine (#5518 = s555af).
  s556 asks before launching anything that is not a RESUME of the batches below.
- The quiet-window runs were to stay; then the session was ended before the window.  They are OWED (below), not
  cancelled.
- The SBCL rule as narrowed (DECIDED top; memory `feedback_sbcl_workarounds_reversible`): a transpiler flag only for
  UGLY code emitted because of a TEMPORARY SBCL bug.
- Test::More = shape B of #7671 (approved).

## Batches stopped mid-way: each is resumed IN PLACE by a NEW Opus agent from its STOP file

Every worktree below is KEPT.  A resume launch says: "You resume batch LABEL of the PCL project in the existing
worktree PATH (do not create a new one; `cd` there in every command).  Read `scratch/LABEL/STOP.md` there first, then
the brief `briefs-and-rules-for-claude-subagents/s555/LABEL-prompt.md`, then do the steps the STOP file lists, starting
with the rebase onto `main`."  Order of merging = the order below (generations must rise; a batch renumbers above
main's at its final rebase and regenerates the three artifacts).

| batch | worktree (under `.claude/worktrees/`) | tip, generation | what is done | what is owed |
|---|---|---|---|---|
| **s555ac member 4** (#8230, the `local` cell) | `agent-ae3a94013d4527551`, the branch `s555ac-m4` in its `scratch/s555ac/m4` | `e32c9e7ec` on `fcde9e464`, v2-24560 -> renumber above 24600 | sweep 18,851 0 new (on -189), cost, five guard files | rebase over s555v, targeted bars (cut at 79 of 298 files, no failure), everyday, a sweep on the rebased tree |
| **s555ae** (Test::More shape B; #7562 #7563) | `agent-ad4d9dd47614dc346` | `91235857d` on `911d54f12`, v2-24700 | 40 board files (no regression; Test-Deep / Test-Warn / Test-Warnings gains), everyday 116, cause rows read (6 files equal perl), a sweep of members 2-3 only | **FIRST: three cpanx files went DIFF -> TIMEOUT on its tree (Git-Repository 25-plugins.t, Test-Crontab-Format 01 02), unexamined**; corpus-diff / emission-ab with the BASE sha, the `tap` table on the tree, ir-conform, 12 one-file companion runs, cause-row edits, the final rebase, ONE sweep; then the reviewing session runs the companion `--all --quick` (harness change) |
| **s555aa** (#5101 #1360: `caller` in a `use` body) | `agent-a5b8bb781e43c861e` | `abff13800` on `17aa93078`, v2-24800 | 14 UTF2 files equal perl, 136 `Pl/t` files PASS, companion `op/caller.t` 38/74 -> 51/61, corpus-diff = location forms only (older base) | rebase, remove the 14 UTF2 rows, corpus-diff / classifier / ir-conform / everyday on the final base, THE SWEEP (never run on this batch); at the merge the CLAUDE.md known-limit sentence on `caller` changes |
| **s555af** (#5518: the heap from the machine) | `agent-ab5fa92c94f3de09d` | `6c24a0b9c` on `fcde9e464`, no generation | all four members committed (five rules; cap 16,384 MB; rule 5 = the collector pinned; one tidy out-of-memory line) | rebase, `leg-bars.sh`, the sweep (`cl/` changed), the sample files that ended on the heap in the last round; THEN TWO RULINGS (below); at the merge: the container test + both CI workflows (portability rule), REFERENCE / STATUS lines from its report |
| **s555ad member 3** (the cost cut of -185's +20 ns) | `agent-a2a4e2e8f98560806` | `dc67dfa3e` on `756a0a3e1` (`git rebase --onto main 756a0a3e1`) | bars clean on its own base | rebase, all bars again, a QUIET cost table (tonight's noise: 37 ns between two runs of main), records; then the -185 cost-flag line is replaced by its table |
| **s553q** (the tip bench + the one-hour soak) | `agent-a99931ed0e3fb3ee6`; its STOP file also at `~/pcl-agent-scratch/s555/s553q/STOP.md` (keep that directory and its `base` / `tip` worktrees) | -- | the bench of -155 vs -173 (merged) | THE SOAK (about 70 min exclusive) and the bench of -173 vs the tip, on a quiet box; then `tools/review-calendar.pl --done soak ...` (the line is in its STOP file) |

Finished, worktree kept only for a timing run on a quiet box: **s555ab** (`agent-a6e25d28c67c4788c`: `heavy.sh
s555ab-bench bench $S/out/bench.log $S/bench.pl`, `$S` = its `scratch/s555ab`, about 4 min; its three inner worktrees
go with it) and **s555y** (`agent-a58677af50023fe80`: the `version` timing, `~/pcl-agent-scratch/s555/version-timing/benchrun4.pl`).
Finished and to be REMOVED: **s555v** (`agent-a453e18ac7d67a0e3`, merged as -190: `bash
~/pcl-agent-scratch/s555/review/archive-wt.sh s555v agent-a453e18ac7d67a0e3`), **s555j** (`agent-a59ad444447b91394`:
merged as -186; `git worktree remove` was refused twice because the agent's process held it -- retry), the three
worktrees under `~/pcl-agent-scratch/s555ad/` once member 3 is merged.

## Owed by the reviewing session (the quiet window that did not happen)

1. **The round is DUE AGAIN at the start of s556**: s555z measured -173 / -179 and main is at -190.  Seventeen calendar
   rows carry an `s555` grace that ENDS with s555: the calendar guard is RED at s556's first minute -- decide those
   rows before the first commit (run the round as the first instrument batch, or grace them with the reason).
2. The round bench and the soak (s553q above); `round-bench` and `soak` are graced as debts.
3. The companion `--all --quick` for s555ae's harness change (at its merge).
4. Two timing tables for cost flags written without numbers: s555y's `version`, s555ab's compound assigns.
5. CI: read the runs of the last pushes before the first merge (`cd /tmp && gh run list -R <the repo> -L 3`).

## Rulings waiting (the reviewing session's, at the batch's resume)

- **s555af, 1**: a sample program can now pass `heavy.sh`'s 4 GB fence and the kernel then ends the whole LEG (Rosetta
  0478 did).  Its proposal: the sample legs export `PCL_DYNAMIC_SPACE_MB=3072`.  My leaning: yes, in the sample
  RUNNERS' leg scripts and the merge gate, never in the driver; the samples then measure "a user on a 3 GB heap".
- **s555af, 2**: a runaway COMPILE no longer ends at 1 GB under `pcl` (Template-Alloy #6372 exhausts 3 GB too).  Decide
  whether the compile of a module runs under its own smaller heap, or the cost is listed.
- **s555ad member 3**: merge only on a quiet cost table.

## For the owner, nothing approved

- **#7402 ordinary and HELD**: `"$ {name}"` (white space between sigil and brace) is left as text; it silently empties
  every Text::Template `fill_in(HASH => ...)`.  Proposed: one more member for s555ac's agent.  Asked at 01:45, unanswered.
- **A call frame for every anonymous sub** (s555aa's finding: 12 Moo board rows, `croak` from `has` names a caller one
  level too far out; +3.5 ns on a 28 ns call, s539d).  Asked at 00:47, unanswered.
- **The cap of the machine heap**: 16 GB is ON the line of the written bound; 8 GB is one constant if margin is wanted.
- Held by the no-new-batches word: #7742 (loud regression since -178: `COND ? $h{a} = 1 : $h{b} = 1`), #7743
  (`use DateTime` 14 s warm), #8331 (`s/(a)(b)/$2\x{31}/`), #8143 (map / grep over a parenthesised element list), #8330
  (the flaky CHLD row on CI), s555p's #5063, s555m's follow-up (#6742 / #8020), #8209.
- The older list, unchanged: the `p-chain` decisions (`docs/one-form-design-s553.md` 9; decision 5 = #6883 was TAKEN
  under the sign-off rule and flagged), #2191 (string-eval cost: three measurements this session), D1-D8 of
  `docs/where-we-are-s553.md`, #860, #6998, #7072 #7300 #7302 #7461 #7670, #7306, #7370, the README proposal #5807,
  #7355, #2610, #7460, #6710, #930, #6744, s555t's re-labels, #5778, #7701, #6308, #1389, #7992, #1050, #7672.

## Slips of this session worth not repeating

- A sweep leg queued WITHOUT `HEAVY_BOUNDED=1` is taken for an exclusive leg (the sweep script names the companion
  runner) and blocks the whole box: twice.  Every brief frame now says so.
- A push chained after a failed command with `;` went out without its records commit: each of rebase / merge / commit
  / push is its own command with its status read.
- Two merges were made before the CI run of the earlier push was read (-185, -186 on a red -184: the flaky #8330).
- The reviewing session's first start-cost table for the heap could not see the collector (a one-line program never
  fills the nursery): a cost bound needs a program that does the thing, not only a start.
- The owner's messages went to a finished subagent's transcript view for ten minutes (the s555j agent relayed them):
  a relay is never an instruction; the agent was told to point the owner back to the main session.
- Calendar proposals not yet rows: the larger-input instrument (s555a), the second-implementation sweep
  (`docs/duplicate-implementations-s555.md`), an `event` row "new SBCL release: re-run s554c's cells table".
