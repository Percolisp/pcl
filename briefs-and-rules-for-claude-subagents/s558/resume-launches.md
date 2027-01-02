# s558 -- the launch messages of the batches RESUMED at the start of s558 (the reviewing session, 2027-01-02)

s557 was ENDED by the owner at 03:15 on 2027-01-02 and the box was REBOOTED afterwards: `/tmp` is EMPTY (every
background output the old agent named under `/tmp/claude-1000/` is gone; the core cache under `~/.pcl-cache` stays).
Each batch is resumed by a NEW Opus agent in the batch's OWN worktree.  A launch message is the frame below + the
batch's section.  Where a section and an older brief or STOP file differ, the section wins.

## The frame

**THE FRAME OF `briefs-and-rules-for-claude-subagents/s556/resume-after-kill.md` ("The frame (holds for every
section)") HOLDS WHOLE -- read it first -- with these changes:**

- The old agent was not killed in the middle of a step: it STOPPED ON THE REVIEWING SESSION'S WORD and wrote its
  `STOP.md` as its last act.  The STOP file is therefore sound; its "first command of a resumed agent" is right
  unless your section says otherwise.  The old agent's transcript is read with
  `perl ~/pcl-agent-scratch/s558/review/transcript-tail.pl <AGENT-ID> 80` (the agent id is the hex tail of your
  worktree's directory name).
- **Main is `2e7fb5178` or later: it holds s557y (MAIN-READY-216, v2-26600) and, NEW, s557x (#9200, v2-26650; it
  changes `Pl/ExprToCL.pm`, `Pl/PExpr/StringInterpolation.pm`, `Pl/InterpScan.pm`, `Pl/Environment.pm`,
  `Pl/CLForm.pm`, `Pl/Parser.pm`, `Pl/PExpr/TokenUtils.pm`, `cl/pcl-runtime.lisp`).**  Main moves again while you
  work (each batch below merges in turn; the reviewing session's merge gate adds history-row commits).  Rebase when
  your section says, `git -C "$W" -c rerere.enabled=false rebase main` ALONE in its command, its status read.
- **The GENERATION of your section is yours; if main has reached or passed it when you finish, take main's + 50 and
  say so.**  After the last rebase regenerate ALL THREE artifacts on the final tree.
- **THE BOX IS SHARED BY SEVEN BATCHES (13 GB, 16 cores).**  The frame's memory rules are hard: every heavy run
  through `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG CMD` in the background, ONE leg
  of yours running or queued at a time, probes through `~/pcl-agent-scratch/s513/probe.sh`, sweeps `--jobs 4`,
  companion `--jobs 1`.  Rosetta and everyday read one to three LOW on their first run under load: a low first run
  is run a second time before it is read, and a failure is NAMED, never counted.
- **THE STACK RULE.**  Each batch's FULL SWEEP runs on a tree that holds every batch merged before it (the merge
  order is s557x [merged], s557s, s557aa, s557r, s557u, s557p).  Your section says which tip you sweep on.  A sweep
  is read by its `TOTAL passing` line AND its diff buckets (NEW / FIXED / UNSTABLE / LOST / DROPS).
- What you NEVER do is unchanged: push, set a task `completed`, edit `CLAUDE.md` / `docs/claude-md/*` / the memory
  notes, touch the main checkout, `git stash`, weaken a test.  Tasks through `~/.claude/tasks/pcl`, new ones in the
  id range of your section.
- Your final message: the status word of your section first, then SHORT: the tip sha, what it is rebased on, the
  generation, each bar with the sha it ran on and its number, what is owed, what you could not verify.  Keep
  `STOP.md` current after every step.  A question for the reviewing session ends your turn with `QUESTION:` first.

## s557s -- place lowering step 2 (W = `/home/bernt/pcl/.claude/worktrees/agent-a550e06700e89aff6`)

Status word `MERGE-READY: <sha>`.  Brief `s557/s557s-prompt.md`.  STOP file `$W/scratch/s557s/STOP.md` (short: the
batch was READY and is ACCEPTED by the reviewing session's probes; only the rebase and the joint bars are left).
Task ids 9220-9239.  Generation **v2-26700** (its v2-26500 is passed).

- Tip `27c6c07ff` on `a73872182` (holds s557e, s557v; NOT s557y, NOT s557x).  Rebase over main NOW.  Conflicts are
  expected in the generation line, the three artifacts and `docs/session-log.md` (keep both sections, yours on top);
  a conflict in a `Pl/*.pm` file against s557x is resolved by reading BOTH sides' intent, then the guard files of
  both batches (`Pl/t/place-list-01.t`, `Pl/t/caller-fidelity-01.t`) must pass.
- Then, each ONE leg: (1) the light bars -- the two place tables `--quick`, `Pl/t/place-list-01.t` and the
  batch's targeted set with `Pl/t/form-rewrite-01.t` and `Pl/t/caller-fidelity-01.t`, `tools/corpus-diff.pl` and
  `tools/emission-ab.pl --ref <main's sha> lib/**/*.pm` (every moved file explained), `tools/ir-conform --jobs 2`;
  (2) ONE full sweep `--jobs 4` (expected TOTAL passing 18,861: main's 18,859 plus `or.t` 9 and 10; THIS IS THE
  FIRST SWEEP OF s557x TOGETHER WITH s557y AND WITH YOU -- a NEW row is attributed by a one-file run on main
  `2e7fb5178`'s tree against yours before it is called yours or s557x's).  NO full gate: the reviewing session's
  merge gate is the gate.
- Report also: the exact text of the cost-flag line (the timings of the STOP report stand: loaded box), and the
  companion note `op/array.t` "arylen_p magic ..." -- a one-file run `tools/run-perl-suite.pl --jobs 1` on base and
  tree, and one sentence on WHY it moved (it was never traced).
- **As soon as your rebased tip exists (before your sweep), write its sha to
  `~/pcl-agent-scratch/s558/s557s-REBASED.sha`**: s557aa rebases on it.

## s557aa -- #1206, a slice assignment wanted as one value (W = `/home/bernt/pcl/.claude/worktrees/agent-a7f375c9a077fa67e`)

Status word `MERGE-READY: <sha>`.  Brief `s557/s557aa-prompt.md`.  STOP file `$W/scratch/s557aa/STOP.md`.  Task ids
9320-9339.  Generation **v2-26750** (kept).

- Tip `65e714dc7`, one commit on `7b5094afe`.  BUILT, guarded, full gate PASS on the tip.  Owed: the sweep on a tree
  that holds s557y, s557x and s557s; ir-conform and everyday on that tree.
- **You merge AFTER s557s.  Wait for the file `~/pcl-agent-scratch/s558/s557s-REBASED.sha` (look every few minutes;
  meanwhile read, and run the one-file checks your STOP file lists), then rebase ONTO THAT SHA** (`git -C "$W" -c
  rerere.enabled=false rebase <sha>`; it is main + s557s).  If after 40 minutes the file is not there, rebase over
  main and say so.  Then `scratch/s557aa/regen.sh`, commit, and the bars of your STOP file as ONE leg (sweep, ir,
  everyday; the gate LAST and only if the box has room -- the merge gate follows anyway).  Expected sweep: 18,861
  if s557s is under you, else 18,859.
- If s557s's tip changes after you rebased (it says so in the same file: a second line), rebase again before the
  report; a sweep is not repeated for a records-only change below you.

## s557r -- the term reducer, steps 4 and 5 (W = `/home/bernt/pcl/.claude/worktrees/agent-acdffcd8c67c836f5`)

Status word `REVIEW-READY: <sha>`.  Brief `s557/s557r-prompt.md`.  STOP file `$W/scratch/s557r/STOP.md`.  Task ids
9200-9219 (#9200 .. #9203 exist).  Generation **v2-26800**.

- Tip `a2538effc` on `800606fb5`.  s557x IS ON MAIN NOW (`2e7fb5178`): rebase; the two conflicts
  (`Pl/ExprToCL.pm`, `Pl/PExpr/StringInterpolation.pm`) are resolved by
  `/home/bernt/pcl/.claude/worktrees/agent-ad9ef85a84d03bb23/scratch/s557x/rr.pl` (READ IT FIRST; s557x's
  `regen.sh` beside it).  On the pair four `comp/parser.t` rows are fixed (they leave
  `baselines/perl-suite-fails.tsv` by edit) and the row about `qq/<newline>${...}/` is re-keyed to #9290.
- Then, one leg at a time: the targeted set (`Pl/t/term-one-reader-01.t`, `Pl/t/caller-fidelity-01.t`, the files
  your brief names), corpus-diff + emission-ab against main's sha, ir-conform; the `term` table and closed sets
  `--quick` (NOTE #9185: a `--quick` leg HUNG in the `term` table in s557p's run -- give the leg a `timeout`, and if
  yours hangs, name the cell); the one-file run of `op/lex.t` (register its timeout in
  `baselines/perl-suite-timeouts.tsv` if it needs more than 90 s); Rosetta; **ONE full sweep on the rebased tip**
  (expected 18,859; it holds s557x and you, the two parser batches).  The compile cost, paired, is taken ONLY if the
  box is quiet enough that two runs of the base agree within 2 %; else say NOT SETTLED (it goes to the quiet window).
- You merge after s557s and s557aa (neither touches your files: `Pl/Parser2.pm` place code, `cl/` slice arms); a
  rebase over them at the end needs no second sweep if corpus-diff against your swept tip is identical.

## s557u -- the interpolation tail, + #9270 (W = `/home/bernt/pcl/.claude/worktrees/agent-aa2c0d4750cb9636b`)

Status word `REVIEW-READY: <sha>`.  Brief `s557/s557u-prompt.md`.  STOP file `$W/scratch/s557u/STOP.md`.  Task ids
9240-9259 (#9240 .. #9242 exist).  Generation **v2-26850** (its v2-26550 is passed).

- Tip `6e9e7e8a2` on `ab66fa76f`.  NOT READY.  **FIRST: your own open regression -- `perl-tests/hexfp.t` lowers
  `0x1.p0` as a concatenation in four rows** (the repro is in STOP.md; the cause is not known: find WHICH reader
  takes the token in the long file and not in the short text -- a second copy of the number reader is the first
  suspect; a guard row with the failing text).  Fix it BEFORE the rebase, then rebase over main (s557x changed
  `Pl/InterpScan.pm` and `Pl/PExpr/StringInterpolation.pm`, your files: read its diff `git -C "$W" show 2e7fb5178
  --stat` and the design lines in its STOP file
  `/home/bernt/pcl/.claude/worktrees/agent-ad9ef85a84d03bb23/scratch/s557x/STOP.md`).
- Then the owed list of STOP.md, one leg at a time: duty 3 (gate-set scan over BOTH populations and the drop
  census; every file that moves named, with a one-file run against perl), closed sets `--quick` (with a `timeout`:
  #9185), `interp-punct` whole with its COUNT read, everyday with each new failure NAMED, the full sweep, the full
  gate, `notes.pl` once.  #9270's table again on the final tip (main 310 equal / 297 silent; your tree 594 / 18).
- You merge after s557r: when its rebased tip is named in `~/pcl-agent-scratch/s558/s557r-REBASED.sha`, your LAST
  rebase goes onto main as it then is; if s557r is not on main when you are ready, report on main as it is and say
  which batches your sweep held.

## s557p -- the import record (W = `/home/bernt/pcl/.claude/worktrees/agent-a20faaa556ed25b49`)

Status word `REVIEW-READY: <sha>`.  Brief `s557/s557p-prompt.md`.  STOP file `$W/scratch/s557p/STOP.md`.  Task ids
9160-9179 (#9160, #9161 exist).  Generation **v2-26900** (its tree reads v2-26650, which is s557x's number now).

- Tip `39d92574f` on `a73872182`.  ALL STEPS BUILT, guarded, committed.  One question first, answered in your
  report from the old agent's transcript: the gate run in `logs/F.log` at 01:28 FAILED and the run of 01:59 passed
  -- what was fixed between them?
- Order: rebase over main now (`scratch/s557p/reb.sh` answers generation / artifact / record conflicts), the
  generation, the artifacts; then one leg at a time: corpus-diff + emission-ab against main's sha, the targeted
  guard files, ir-conform; closed sets `--quick` (with a `timeout` -- YOUR last `--quick` leg hung in the `term`
  table and was killed, #9185: if it hangs again name the cell and add it to #9185); Rosetta (`0193` alone if it
  times out); the full gate; ONE full sweep (main has had a parser batch since yours: s557x); **then the
  `import-facts` table WHOLE on the final tip** (cold caches: the heaviest run on this box -- one process at a time
  inside its leg), with the cells keyed on #8652 and #8656 re-read so that both can close, and the cell counts
  before / after in the report.
- Rows for the merge (the reviewing session edits them; give their CONTENT, not numbers): the three rows of
  `baselines/cpand-causes.tsv` and the one of `baselines/cpanrb-causes.tsv` that your fixes end, the
  `cpanrc-causes.tsv` Test-Fork row re-keyed to #9161.
- You merge LAST.  A batch that merges while you run means one more rebase at the end; a second sweep only if
  corpus-diff against your swept tip moves.
