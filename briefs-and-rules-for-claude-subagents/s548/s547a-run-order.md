# s547a -- KIND 3 (CPAN-R): THE RUN ORDER of 2026-12-06 (the reviewing session, s548): "main is now the sha of your launch message: take the run."  This file OVERRIDES `s547/s547a-prompt.md` (with its AMENDMENT 1) wherever the two differ; everything else in that brief holds word for word.  You are a NEW agent taking STAGE 2 from the stopped agent's `scratch/s547a/STOP.md`.

- **Where you work**: the EXISTING worktree `/home/bernt/pcl/.claude/worktrees/agent-a18dd59322ce9e320` (branch
  `worktree-agent-a18dd59322ce9e320`, HEAD `92484bf0` = four WIP commits over main `dfb65c8a`; `W` = that path).  No
  new worktree.  Stage 1 is DONE and is not redone: the frame, the walk, the manifest (`baselines/cpanr-corpus.tsv`:
  137 distributions, 433 files), the tooling, the tool tests.  Read `scratch/s547a/STOP.md` WHOLE first; write your
  model id into `scratch/s547a/MODEL-stage2.txt`.
- **main** = CODE **MAIN-READY-136 `ade6c029`**, generation **v2-18600**, + the round's baseline edits + record
  commits.  Since your base (`dfb65c8a` = code MAIN-READY-134, v2-18400) two fix batches merged: -135 `68b2bad4`
  (s546a) and -136 `ade6c029` (s546b), both of which touch `Pl/`, `cl/`, `lib/`, `tools/` and baselines.  `git rebase
  <the sha>` alone in its command; a conflict in a file both sides edited (`tools/lib/PCLRosetta.pm`,
  `tools/rosetta-corpus`, `tools/everyday-smoke.pl`, `tools/t/rosetta-corpus.t`, a history or causes baseline) is
  resolved keeping BOTH sides' rows and behaviour, and named in your report.  After the rebase: the tool tests and the
  baseline bars BEFORE anything else runs.
- **THE ORDER OF STAGE 2**: (1) rebase, the tool tests, the bars; (2) re-warm for v2-18600 (`legs/warmup.sh`; its
  load failures are a record, not a finding to chase); (3) the Rosetta proof LAST before the run, on the tree the run
  is taken on -- expect `ROSETTA: 626 of 650`, buckets 0; `pwc verify` and `pwcin verify` match; (4) THE DRIFT PASS
  (ruled below); (5) **THE ONE RUN** -- exclusive, confined, a fresh `--outdir`, `--record` from a clean tree --
  and `CPAN-R: n of N` with its `files:` line into STOP.md BEFORE any differing file is opened; (6) the reducer, then
  the census (silent wrongs first; class and ORIGIN per cause, counted by distributions broken); (7) records;
  (8) the FULL gate once at the end; MERGE-READY.
- **RULED, the two clock files** (`Sub-NamedParams t/params.t`, `Tie-Locked t/test.t`; the stopped agent's question):
  **the recipe's drift pass is part of this sample as of the two before it.**  Just before the one run, perl runs
  every admitted file once more, confined, through the runner's existing drift pass (`--verify-with-perl`); a file
  whose perl output or exit status moved against its recorded expectation is judged `drifted`, never `differ`.  This
  is decided on PERL's outputs alone, before any PCL run on the sample.  How a drifted file counts in the `dist`
  layout: it LEAVES F, and its distribution is judged on its other admitted files; a distribution whose every
  admitted file drifted LEAVES N.  The headline then reads over what is left, and the line under it names the
  drifted files and distributions by count.  If the tool's `dist` layout does not do exactly this today, make it do
  so (tooling, with tool-test rows) BEFORE the run, and say so in the report.  A file that passes the drift pass and
  then differs under PCL only in a clock line is a `differ` of the class "a comment or diagnostic line on STDOUT
  differs", named as nondeterministic in the census -- it is not re-judged after the run.
- **The run is ONE run.**  No PCL execution of any admitted file before it except the warm-up the brief defines (its
  results are not read as verdicts).  If the run itself is cut (a crash of the box, a leg killed): report, do not
  re-run on your own -- the reviewing session rules.
- **Task IDs 6140-6199** (none used).  A cause already in the task store keeps its task; ORDINARY causes get a task
  with a reproducer of your own and `frequency`; a rare one gets ONE listed entry per family.
- **The numbers of main now**: gate 382 files / 12,828 rows PASS; sweep TOTAL passing 18,834; EVERYDAY 116 of 122;
  ROSETTA 626 of 650; PWC-A 457 of 472; PWC-IN 236 of 242; triage 10 ordinary + 107 rare.  The round (s547r, merged
  today) measured the board and the companion on this code: no NEW row.
- **The box**: NO other batch runs; the reviewing session runs nothing heavy while a leg of yours holds or waits.
  Everything heavy through `~/pcl-agent-scratch/s513/heavy.sh`; `HEAVY.holder` and `free -g` before each leg.
- **A known clock row**: `Pl/t/posix-01.t` row 15 (#5963).  If the final gate fails on that row alone: re-run the file
  alone, report both, do not edit the row.
- **Worktrees** (the owner, s547): yours is removed at the merge; only files under 1 MB in `scratch/` (three levels)
  are archived.  The run's `--outdir`, the reducer's output and any table a record cites live under
  `~/pcl-agent-scratch/s548/cpanr/` (create it), not only in `$W/scratch/`.
- **Records**: `docs/session-log.md` `## Session s547a`; `docs/DECIDED.md` `## s547a`; `docs/rosetta-plan.md` gets
  the third kind's section (the rule, the build's counts, the amendment, the one run, the census) in the shape of its
  sections 7 and 8; `baselines/cpanr-history.tsv` by `--record`, `baselines/cpanr-causes.tsv` row by row.  NOT
  `CLAUDE.md`, `MEMORY.md`, `docs/STATUS.md` or `README.md`: quote the sentences for them in your report.  Do not push.
- **The report** is the brief's "Final report", with: the rebase's conflicts; the drift pass's count and names; the
  `CPAN-R:` line and its `files:` line exactly as printed, and the sha they were taken on; the cause table; **how
  many failing distributions fail for a cause an earlier sample, Rosetta or the board had already shown, and how many
  for a new one**; what the next fix brief should take (the causes that break 2+ distributions, ordinary first).
