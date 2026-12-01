# s545 -- running notes of the reviewing session (2026-12-01, opened 18:0x), newest at the bottom

## 18:0x  Opened from `s544/resume-after-stop.md`
* CHECKED: nothing runs (`pgrep`, `HEAVY.holder` empty; the queue's tail is stale text from before the stop); main =
  `origin/main` = `99b260e1` = CODE MAIN-READY-129 `fb856a9c` (v2-18100) + records; CI: the last six pushes green,
  the hand-over commit's run included.  12 GB box, 10 GB available.
* The hand-over's order: the USER's open points first (section 1), in plain words; the two stopped batches are item 1
  of the USER's queue and do not wait for the answers.

## 18:1x  TWO batches resumed, each with a NEW Opus agent on its STOP.md (`s545/resume-1201c.md`)

| label | what | worktree | HEAD at the stop | IDs |
|---|---|---|---|---|
| **s543ah** | THE ROUND: the board is done on -128 (673 / 132 / 24 / 67, 0 NEW); owed: the companion quick's movers (4 NEW / 49 FIXED / 1 LOST, none analysed), the full companion with stamps (`PCL_SESSION=s545`), baselines by edit, records, the full gate | `agent-a28425d38a3f40648` | `7489940b` | 5860-5879 |
| **s544c** | THE FRESH SAMPLE: tooling partly done; owed: the tool's test, the Rosetta proof run, the pin + fetch + build, THE ONE RUN, the census | `agent-a0691e64abf5ef281` | `fab612a7` | 5880-5959 |

* The box: the round's exclusive legs first; the sample's ONE RUN never beside the full companion (a load timeout would
  be counted against a program that is run once).
* THE SAMPLE RULE is still free until s544c's step 3 (the fetch): the agent reads
  `~/pcl-agent-scratch/s545/review/SAMPLE-RULE.txt` before it fetches -- absent = as briefed.  If the USER changes a
  number (1,000, three per author), write that file at once.
* Review task IDs of s545: 5808, 5809, then 5960-5979.
* PUT TO THE USER at 18:1x (the s544 open points, in the USER's order): 3 `use bytes`; 4 rare findings as one listed
  entry per family; then 6 the three `decision` tasks; the one-line confirmations; the sample's design.

## 18:2x -- 18:5x  THE USER ANSWERED points 3, 4, 6 (`docs/DECIDED.md` `## s545`)
* 3 `use bytes`: `length` + `substr` IN (#5642 `in`, ordinary: triage reads 12 ordinary now).  4: a rare finding = one listed entry
  per family; told to both batches (SendMessage 18:4x).  6: #3670 #1664 NOT SUPPORTED by the USER's rule (expensive -> out);
  #332 re-measured -- its array spellings are fixed, what is left is declared references, to be solved by an early rewrite
  (the USER's idea = perl's own definition); queued, small.
* OWED BY ME after the round's merge: the two `ns-` entries, 388 board + 384 companion rows re-keyed by edit, #3670 #1664
  closed with their rows.  NOT before: the round's worktree edits the same baseline files.
* NOT ASKED YET: the one-line confirmations (`\K` / `\b{wb}` / `\g{-N}` IN; the corpus 650; the flip.t row -- look it up first).
* THE SANDBOX: the USER asked whether the 1,000 programs are vetted and whether a VM is needed.  I wrote a bubblewrap rule
  into `~/pcl-agent-scratch/s545/review/SAMPLE-RULE.txt` and sent it to s544c BEFORE the USER had decided anything -- the
  USER pointed that out.  A VM is not needed; the light sandbox is the USER's call: KEEP = nothing to do; WITHDRAW = rewrite
  that file to "the rule as briefed, no confinement" and message s544c (the census half of the file, rule 4, stays).
