# s555 -- RESUME AFTER A STOP (the reviewing session; written 2026-12-25 06:46, kept current until the session ends)

Read `session-start.md` (one directory up) first, then this file, then the LAST sections of `PAUSE-s555.md` (the
running notes: every merge of the night, every ruling, every slip).  This file is the short form: what is merged, what
runs, what to do with each piece.  If this file and the notes differ, the newer text wins (the notes are appended to).

## Where main is

- **MAIN-READY-175**, code `929b0a31d` (generation v2-22900; s555m merged 09:29; the night`s train -167 .. -175 is in), records on top; pushed; CI of -172 green, the CI run of
  the -173 push NOT YET READ (read it before the next merge: `cd /tmp && gh run list -R <the repo> --limit 3`).
- Gate 384 files / 13,466 rows.  **Sweep of main: 18,845** (the round's step 0, clean; CLAUDE.md and STATUS still say
  18,847 -- the next status bump writes 18,845; the cause is in the notes).  Everyday 116 of 122, Rosetta 627 of 650.
- Merged this session: -167 s554f, -168 s555g, -169 s555h, -170 s555l, -171 s555j, -172 s555f, -173 s555k; and without
  a number: s555i, s555x, s555c, s555d, s555n, s553r (the round on -162 / -166), s555p, s555t.
- **9 ordinary silent wrongs open**: #7520 #7528 #7620 #7621 (unassigned -- THE NEXT FIX BATCH), #7570 (s555m),
  #7641 (s555r), #7640 (fixed by -173, its guard row owed by s555m), #7562 #7563 (the test layer; design #7671).

## What was running at 06:46 (four agents; each keeps `scratch/<label>/STOP.md` in its worktree)

| batch | worktree under `.claude/worktrees/` | what | state | at its report |
|---|---|---|---|---|
| s555z | `agent-a47a474b86e8cedde` | THE ROUND on `0862bb6c9` (`s555z-start.md`; IDs 7740-7779; `~/pcl-agent-scratch/s555/round10/`) | sweep done; companion quick queued; then companion full, board, closed sets, ten samples | merge its baselines; numbers to CLAUDE.md / STATUS; its `--done` lines; clear the s555 graces in `baselines/review-calendar.tsv` |
| s553q | `agent-a99931ed0e3fb3ee6` | the tip bench (BASE `51f0cc23` vs `0862bb6c9`) and the ONE-HOUR soak (`s553/s553q-prompt.md` + its launch message in the notes; IDs 7480-7489; `~/pcl-agent-scratch/s555/s553q/`) | trees built; the noise round runs | paste its measured cost-flag lines into REFERENCE "The cost flags"; `--done soak` with its commit; file what it calls SLOWER in three rounds |
| s555s | `agent-a22c930c227834cfb` | #7528 #7520 #7620 #7621 (the four unassigned ordinary silent wrongs); v2-23000; IDs 7780-7799; brief `s555s-prompt.md` | launched 08:07; s555m merges before it | as s555r: read the diff, the COST table of members 2 and 3, merge gate, bump, close with rows |
| s555u | `agent-a0a5493dcc24db5e7` | the ONE measurement of design #7671 (perl`s own Test::More under PCL); no code; IDs 7800-7809; brief `s555u-prompt.md` | launched 08:40 | merge its doc section; bring the verdict (A or B) to the owner |
| s555w | `agent-ab41c00e09d3bebfc` | ONE ANSWERER IN THE RUNTIME: #7070 (box-set), the number in a string, the writable array index, the ancestors of a class (#7810); v2-23100; IDs 7850-7869; brief `s555w-prompt.md` | launched 09:31; s555s merges before it | read member 0`s COUNT table and member 3`s speed table; merge gate; bump; close with rows |
| s555e | `agent-acbce0edf3abe02a3` | THE CLOSED-SET READ #5804, table half (what each builtin answers on failure / empty input / an array argument); no code; IDs 7900-7929; brief `s555e-prompt.md` | launched 10:50 | read its convention table; merge the table and the two columns (docs + tools/closed-set); cut the fix batches |
| s555y | NOT LAUNCHED | ONE ANSWERER IN THE COMPILER (#7303 #7812 #7527 #7651); v2-23200; IDs 7870-7899; brief `s555y-prompt.md` | waits for the merge of s555s | launch it then |

**If the session ended and they stopped:** each is resumed IN PLACE by a NEW Opus agent (`model: "opus"`), launch
message = the frame of `resume-launches.md` + "your STOP file is `<worktree>/scratch/<label>/STOP.md`, your brief is
`s555/<label>-prompt.md` (s555z: `s555z-start.md`; s553q: `s553/s553q-prompt.md`), and the corrections of your
first launch are in `PAUSE-s555.md`".  The round and the bench keep THEIR sha (`0862bb6c9`).

## Rules learnt tonight (also in memory)

- **A silent agent is checked on disk** (transcript time, last record) at every report and hourly; a hung one is
  stopped and then messaged -- it resumes from its transcript.  Memory: `feedback_check_silent_agent_liveness`.
- A status bump is run only AFTER the gate's `Files= / Tests=` line is read; a clock time is written from `date`.
- The merge gate (`~/pcl-agent-scratch/s555/review/merge-gate.sh N`, front priority, never under nohup) runs the
  full gate, Rosetta and everyday; a batch's final rebase needs targeted files only.
- THE CALENDAR at the next merge: the `sample-*` rows reach twice their threshold at -174.  The round is running
  them; give them a dated s555 grace naming the round, or the guard goes red.

## Session-end duties still open

1. The reviewing session's own `## Session s555` section in `docs/session-log.md` (the agents' sections are there).
2. `tools/review-calendar.pl --done worktree-cleanup --session s555` after the last merged worktree is archived.
3. The memory STATE line (`MEMORY.md`, updated 06:35) and this file, once more at the end.
4. For the owner, nothing approved -- the list is the last "For the owner" block of the notes plus: #6710 (a
   module's `use` lines run twice on a first run; the fix costs 25-40 % first-run CPU), #4523 (cache inherited
   methods: it now costs File::Spec and filehandle method calls), the 25 LISTED re-label proposals of s555t, #7461
   and #7670 #7671 #7672 (designs), #930 (assign-through design note).
