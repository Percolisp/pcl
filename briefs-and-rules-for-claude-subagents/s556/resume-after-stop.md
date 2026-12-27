# s556 -- RESUME AFTER THE SESSION'S END (the reviewing session; written 2026-12-27 about 13:35, when the owner ended s556)

Read `session-start.md` (one directory up) first, then this file.  `PAUSE-s556.md` is the running notes (every merge,
every ruling, every slip); `resume-after-kill.md` is the frame of the morning's resume after the session was killed
by memory.  This file is the short form and is NEWER than every section of both.

## Where main is

- **MAIN-READY-204 = s556k, code `105b9b3ca` (generation v2-25850), records on top; pushed.**  CI green through the
  -203 push (read 13:30); **the CI run of the -204 push (which is also the session-end commit) is NOT YET READ**: read
  it first.
- Gate 388 files / 13,865 rows `Result: PASS`; Rosetta 630 of 650; everyday 116 of 122; sweep 18,862 (s556k's, the
  one sweep of a tree holding l + h + o + g + k; `sub.t` row 61 out by edit).  **6 ordinary silent wrongs open**
  (`tools/task-triage.pl`; 17 at 11:00, before -201 .. -204).
- Merged in s556, MAIN-READY-191 .. -204: s555ac member 4, s555aa, s555af, s556b + s556d, s556a, s556e, s555ae, s556f,
  s556s1, s556l, s556h, s556o, s556g, s556k; without a number: s556c, s556c2, s556i (instruments), s556t, s556u, the
  seven plan studies s556p1 .. p7 (`docs/details-plan-s556.md`), the draw rounds s556r1 (CPAN-R4) and s556r2 (CPAN-D3),
  s556m (the operator matrix: twelve closed-set tables, `N of 23526`), the fourth method review.

## The owner's words in s556 (paraphrased)

- The whole machine was given to the session (the two-at-a-time default was lifted FOR s556 ONLY).
- 2026-12-27 about 09:50: **no more subtasks are started in this session**.  That ended with the session; s557 asks
  before launching anything that is not a RESUME of the four batches below, as s556 did at its start.
- About 13:20: end the session.
- About 13:45, after the summary: EXCLUDE the scratch directory from the file indexer (done, below), and **TELL THE
  OWNER ABOUT THE SUB FRAMES (#233) AT THE START OF s557** -- a duty of the first message: what a frame for every
  anonymous sub is, what it fixes (`caller`, `croak` and a die inside an anonymous sub name the right sub and place),
  what it costs (the table in `docs/caller-implementation.md` and `docs/point4-decisions-s539.md`), and the
  recommendation; then the decision is theirs.
- UNANSWERED: the heap cap, 16 or 8 GB.

## THE MACHINE: read before the first leg

- The session was KILLED at 07:31 (systemd-oomd took GNOME Shell: logout, nine agents lost).  MEASURED holders: GNOME's
  file indexer `localsearch-3` (11.7 GB thirteen minutes after the new login; it indexes `~/pcl-agent-scratch`) and
  our own leak of one `pl2cl --xserver` per cell in the closed-set tools (fixed: s556m / s556t2's `ClosedSet.pm`).
- FIXED AT THE SOURCE at 14:00 on the owner`s word: the NAME `pcl-agent-scratch` is in the indexer`s
  `ignored-directories` (gsettings, `org.freedesktop.Tracker3.Miner.Files`; an absolute path is refused), and its 12 GB
  database of 3.1 million stale entries was erased (`localsearch reset -s`): 305 MB and 42,586 files three minutes
  into the fresh crawl.
- AT SESSION START: read `systemctl --user status localsearch-3.service` once (its `Memory:` line; before the fix it
  came back six times on 12-27 and the watchdog stopped it at 3 GB each time), then START the watchdog
  `perl ~/pcl-agent-scratch/s513/memwatch.pl` as a background task (log `s513/MEMWATCH.log`).  It dies with the
  session.  Memory note: `project_heavy_slots_memory_pressure`.
- A probe piped into `tail` can hang its agent for hours (three times in two sessions): #8900.  At every notice, check
  each agent's transcript age against its leg state; a silent one with no leg is stopped (`TaskStop`) and messaged.

## Batches stopped at the end: each is resumed IN PLACE by a NEW Opus agent from its STOP file

Every worktree below is KEPT.  A resume launch says: "You resume batch LABEL of the PCL project in the existing
worktree PATH (do not create a new one; `cd` there in every command).  Read `scratch/LABEL/STOP.md` there first, then
`briefs-and-rules-for-claude-subagents/s556/resume-after-kill.md` (the memory rules: ONE leg and ONE probe at a time,
no pipe behind a probe) and the batch's own prompt in `s556/`."  All paths under `/home/bernt/pcl/.claude/worktrees/`.

| batch | worktree | tip | state | what is left |
|---|---|---|---|---|
| **s556n** (#8690, a raw parameter vivifies) | `agent-a0a1a2be1b1d26d28` | `aee0c8ead` on `105b9b3ca` (= main's code), v2-25950 | **ACCEPTED, TRAIN-READY**: targeted gate 19 files / 954 rows, ir-conform 337 / 0, `oo.t` 969 ok on this tip | NO AGENT NEEDED: rebase on main (records only), my merge gate as **-205**, close #8690, the cost flag line (a sub with 320 such accesses compiles 17 -> 37 s; six real module programs cold, CPU s base / tree: JSON-PP 41.7 / 45.5, Getopt-Long 24.6 / 24.3, File-Temp 55.5 / 55.4, Data-Dumper 17.1 / 17.2, BigFloat 147 / 107, Archive-Tar 86 / 79 -- round 1 of `s556/review/cc/run.log`; its round 2 is VOID, both trees moved under it).  Its full gate and sweep ran on the FIRST form of the fix only: the merge gate is the first full one.  #8871 #8872 #8873 stay open |
| **s556j** (prototypes and words: #8652 #8623 #8656 #8657 #8666 #5701, #8658) | `agent-a6a42952079cc717d` | `3e96391ca` on `356406593` (holds l, h, o, g; NOT k), v2-25800 | NOT READY.  Sweep 18,863 clean and targeted 535 rows on `17b9c7bc1`; the FULL GATE never ran | rebase over s556k (same files: `ExprToCL`, `PExpr`, `Parser`, `Parser2`; s556k's ONE single-quote reader wins), artifacts + op inventory, corpus-diff, the full sweep (expect 18,862), the targeted list, five `cpandc` rows to edit out and eight to re-run with a longer limit, everyday, the full gate.  FOR REVIEW: `Exporter` is named in `%IMPORT_READ_BY_COMPILER` (rule 9a: rule on it), two `Pl/t` rows changed what they expect.  New tasks #8790 #8791 |
| **s556t2** (the `import-facts` closed-set table, #7300's doors) | `agent-aa73112625c686595` | `ba2f7c221` on `356406593`, no generation | NOT READY.  Table 2,583 cells; with s556g 1,753 identical, 830 differ, all keyed; thirteen tables whole on -199: 22,280 of 26,109, NEW 0 | rebase on main, one leg (table, doors, `tools/t`), `tools/prove-core` (never run to its end); the docs still carry -199's numbers.  AT ITS MERGE: `run-all` goes to thirteen tables, `N of 23526` -> `N of 26109` (CLAUDE.md line 220 + two places in REFERENCE); after s556j merges the table runs again (#8656, 188 cells).  Filed #8830 (ORDINARY: a used module's `*CORE::GLOBAL::time = ...` does not reach the file that uses it) |
| **s556z** (THE ROUND, on -197) | `agent-a8a6b89ef99b398f2`; round directory `~/pcl-agent-scratch/s556/round11` | `5d34fca07`, rebased on the records of -200; it measures `33a26b53f` (code `4364edb96` = -197, v2-25400); STOP file `round11/STOP.md` (the same text in `scratch/s556z/STOP.md`) | DONE: board 745 PASS / 137 PARTIAL / 18 FAIL / 67 SKIP of 967 (112,321 ok / 1,120 not ok; its 969 lost rows are #8690, fixed by s556n); companion quick 182 OK / 57 XDIFF / 234 DIFF, full 183 / 57 / 238 (edited baselines, movers attributed); closed sets 10,703 of 11,725 in nine tables, NEW 0; the parse comparer (13,926 statements, 0 of PCL`s differ; now `tools/parse-compare`); samples PWC-A 460 of 472, PWC-IN 237 of 242, PWC-FED 290 of 298, PWC-A2 120 of 124, CPAN-D 67 of 94 (was 60), CPAN-D2 66 of 93 (was 63).  NOT STARTED: cpanr, cpanrb, cpanrc, cpanx, cpanxb | the remaining samples (about two hours each on a loaded box: run them on a QUIET box or two at a time), each sample's NEW / MOVED / TIMEOUT files alone, the closed sets recorded as TEN tables on -197, the records; at its rebase it KEEPS s556l's lines for `uni/fold.t`, the three subst files, `pos.t`.  SEVEN merges landed since -197: the round's numbers are -197's, say so in the status paragraph |

## Owed, not launched (the owner's no-more-subtasks word; each needs the owner's yes or the next session's start)

- **THE QUIET WINDOW** (exclusive; nothing else on the box): s555ad member 3's cost table (BARS-READY since 12-26 21:33;
  `agent-a2a4e2e8f98560806`, `~/pcl-agent-scratch/s555ad/`), s553q's one-hour soak and the bench of the round base
  against the tip (`agent-a99931ed0e3fb3ee6`), the timing runs of s555ab (`agent-a6e25d28c67c4788c`) and s555y
  (`agent-a58677af50023fe80`).  The calendar rows `round-bench`, `soak`, `speed-real-programs` are DUE on this.
- **THE ROWS LEG** (one bounded leg on a tree >= -204, then close): #1436 #5400 #5814 #495 #7264 #7443 #6628 #6629 --
  fixed, open until their rows are read; from the closed-set runs: `places` #7095 11 -> 7, `builtins` #5814 2 -> 1 and
  #5400 2 -> 1 (cause rows leave or narrow BY EDIT); one `cpandc` row keyed #8666 still says "#5643 stands behind".
- **THE STRUCTURAL BATCHES** of the details plan (#7302 family 1, #7300 door 1): cut when s556j and s556t2 have
  merged (s556t2's #7300 paragraph says which doors first).
- **#8900**: `probe.sh` owns its output file; `heavy.sh` refuses a LOG that is an existing executable (my slip at
  -202's gate nearly overwrote the merge-gate script).
- **#8772** (filed rare by s556h): `while (my $j = 2 - $n) { $j++ }` dies -- a countdown loop is not exotic: decide
  whether it is ORDINARY before the next fix batch is cut.
- The 6 open ordinary silent wrongs: read the list (`tools/task-triage.pl`) and cut the next fix batch from it; #8830
  and #8871 are among the new ones.
- `ns-live-stash-hashes` was to be corrected by the batch that fixed #8628: s556k did it (read its entry once).
- Rosetta's history holds 629 for `356406593` (-203): the cold first run; the warm number is 630.

## The calendar at the end (`tools/review-calendar.pl`; the guard passes: every DUE row below carries its s556 grace or is under twice its threshold)

DUE with the round in flight (s556z): round-board, round-companion-quick, round-companion-full, closed-sets-whole,
sample-cpand (run: 67 of 94, not yet recorded as done), sample-pwc, -pwcb, -pwcin, -pwcfed, -cpanr, -cpanrb, -cpanrc,
-cpanrd, -cpandb, -cpandc, -cpanx, -cpanxb.  DUE on the quiet window: round-bench, soak, speed-real-programs.  DUE
otherwise: merge-rosetta (1 of 1: -204's row is recorded; mark it), mechanism-cluster (raw-slot-verdict has no design
task), worktree-cleanup (below).  **THE s556 GRACES END WITH s556: the guard is RED at s557's first minute** unless
the round has landed -- decide those rows (finish the round first, or grace them for s557 with the reason) before the
first commit.

## Worktrees

KEPT (running or unmerged): the four in the table; the four of the quiet window; `~/pcl-agent-scratch/s555ad/{base,
exp,mr175}`, `s555/s553q/{base,tip}`; the round's `round11/sample-wt` and `round11/wt/MR-*` (fourteen bisect trees:
REMOVE them when the round has reported -- they are only needed while it attributes movers).  Removed at their merges
in s556: every other batch's (state in `~/pcl-agent-scratch/wt-archive/`).

## My tools (`~/pcl-agent-scratch/s556/review/`)

`merge-gate.sh N` (run as `HEAVY_FRONT=1 HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh fable-gateN leg
<log> <script> N` -- LOG BEFORE SCRIPT; a copy is kept as `merge-gate.sh.keep`), `status-bump.pl` (writes the date
2026-12-26: correct it by hand, or fix the script), `close-task.pl MERGE LABEL [--rows-ok ID] ID...` (it refuses on
HISTORY COMMENT lines too: read the rows, then `--rows-ok`), `archive-wt.sh LABEL agent-DIR`, `transcript-tail.pl`,
`cc/run.sh` (the cold-compile comparison), `p201/` (the vivify probe and timing).  Copy the directory to `s557/review/`.
