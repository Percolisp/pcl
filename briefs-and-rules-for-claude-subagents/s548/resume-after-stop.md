# s548 ended 2026-12-07 on the owner's word -- how the next session (s549) starts

**FIRST THING, BEFORE ANY WORK: REMIND THE OWNER OF THE README PROPOSAL (#5807).**  It was brought up at the start of
s548 and moved by the owner to this session, with one direction: the paragraph about the AI working files OPENS with
the point itself, like "All files to continue development of this with AI are included - ...".  Memory
`project_readme_proposal_5807` holds the draft on that opening (not yet seen by the owner in that form), the placement
question and the note's eight questions.  Nothing replaces `README.md` on main without the owner's word.
* The proposal, its note and the old README: `~/pcl-agent-scratch/s547/readme-proposal/`; the branch
  `worktree-agent-acd6b3d9378d84f68` (`08051779`), its worktree kept until this is settled.
* At acceptance: PWC-IN 235 -> 236 in its text; `docs/STATUS.md` line 106 and a row for the samples (three kinds now:
  PWC-A, PWC-IN, CPAN-R -- the CPAN-R row was deliberately NOT added in s548, it goes with this discussion).

**SECOND: #6140 IS RULED (the owner, at the end of s548): DO IT, by my recommendation, in this session** -- an AMENDMENT (a sixth member) to s548c when it resumes; the task holds the ruling, the bars and the one thing to probe first.  PCL's Test::More writes `diag` and every
failure diagnostic to STDOUT; perl's writes them to STDERR.  22 of kind 3's 73 differing distributions differ by
nothing else (with it and the harness cause #6150 away, `CPAN-R` would read 87 of 136).  PCL does it on purpose: the
board runner takes a failing row's got / expected from the diagnostic lines on STDOUT (#3241, #3530).  THE SHAPE RULED: perl`s behaviour is the DEFAULT (diagnostics to a dup of descriptor 2; `note` and TODO diagnostics stay on
STDOUT); the three instruments (board, sweep, companion) set a switch that keeps them on STDOUT for their own runs, so
no baseline moves.  NOT the other shape (runners reading STDERR).

## State
* main = **MAIN-READY-138 `6b6e04e4`** (generation v2-18900) + records, pushed.  Numbers: CLAUDE.md "Test Status".
  Merged in s548: THE ROUND s547r (records), s548b = -137 (values), s547a (kind 3's ONE run + census; tools and
  records), s548a = -138 (names and packages).
* **Kind 3: `CPAN-R: 63 of 136` distributions identical to perl (46.3 %), files 252 of 430**, its one run, on -136.
  The census: `baselines/cpanr-causes.tsv`, `docs/rosetta-plan.md` section 9, tasks #6140 .. #6158.  The sample is a
  TUNED corpus from the first fix batch on.
* Triage: 8 ordinary silent wrongs (#6141 #6143 #6147 #6149 #6152 #6155 #6157 -- all seven in the two stopped
  batches -- and #6240, in-memory filehandles ignore the encoding layer: not briefed yet) + 109 rare.
* **CI**: read the run of the last push first (`gh run list --limit 3`).  A red run in s548 was my own commit: it
  swept in the live task store with a task a running batch had already closed.  **A records commit adds task files
  BY NAME.**
* Nothing is running.  **s548e** (Moo`s own test suite joins the CPAN board, the owner 2026-12-07; brief
  `s548/s548e-prompt.md`; worktree `agent-ad4872249e07a391d`, NO commit, on `cf6b4141`) was STOPPED HARD by me on the
  owner`s word, before its census: its STOP.md still says "IN PROGRESS, legs running", but both first legs ENDED
  (`scratch/s548e/m1/a.log` = the dist`s own lib, `b.log` = `--no-dist-lib`, each END rc=0, with its `.tsv` and
  `.rows.tsv`; perl`s own `prove -l`: 71 files, 841 tests, all pass, no skips).  Resume = a NEW agent on that worktree
  from the brief; the census, the list line and every record are still to do.
  FIRST READING (not a census, no cause read yet): 48 PASS / 15 PARTIAL / 8 FAIL of 71 files, 708 ok / 34 not ok
  against perl`s 841 -- the same both ways (the dist`s lib and the installed copy agree).
* `README-proposed.md` sits beside `README.md`, UNTRACKED, on the owner`s request: never `git add` it.

## Two batches STOPPED ON ORDER, each resumed from its STOP.md (the owner's word to start subtasks comes first)
Resume = SendMessage to the agent if it is still addressable, else a NEW Opus 5.5 agent on the SAME worktree with the
brief + the worktree's `scratch/<label>/STOP.md`.  Each resume starts with `git rebase <main's head>` alone in its
command (both sit on `04fea0c4`; main has s548a's merge and records since).

1. **s548c** -- PCL's own Test::More (`s548/s548c-prompt.md`; worktree `agent-a5181e5276ab856ca`, HEAD `3dbc0aa0`;
   IDs 6260-6279; generation v2-19000 reserved, not used so far).  Members 1-3 (#6141 + #206, #6143, #6157) done with
   their targeted gate; member 4 (#6142 `new_ok`) done except its targeted gate; member 5 (#6144, the forked child) in
   progress: 36 of 37 fork probes right, a child that calls `exit` inside a subtest still writes the subtest's ending.
   OWED: the description-key re-keying (its counts are in STOP.md; 7 board rows), every end bar (the sweep is its
   gate; the companion quick; the board files; ONE exclusive tuned CPAN-R run), records.
2. **s548d** -- five compiler causes (`s548/s548d-prompt.md`; worktree `agent-a669148cd7ce00d9e`, HEAD `bd651edd`;
   IDs 6280-6299; generation v2-19100).  Members 1-3 (#6155, #6152, #6149) done as WIP with guard rows and targeted
   gates; member 4 (#6147, a computed `use constant`) in progress: the probe table 22 of 22 on the tree (4 on the
   base), its three new `Pl/t/imported-term-01.t` rows not run yet, and a listed entry owed for a name built from data
   used as a bareword in five spellings; member 5 (#6151) not started -- it reads s548a's `Pl/Parser2.pm` diff first.
   OWED: every end bar, the two cost benches, ONE exclusive tuned CPAN-R run, records.
* Never two exclusive CPAN-R runs at once.  The four #6158 rows (measured as #2500, fixed by s548b) leave with the
  first tuned run that shows them identical.

## After those
* The next briefs from the census: the size causes #6154 (the 64k cap's revisit condition is met: 3 distributions)
  and #6153; the library ones #6145 (`version`: `qv`, `declare`) #6148 #6146; #6150 (tooling, cheap); #6156
  (unreduced); #6240.
* **THE META REVIEW IS DUE** (memory `feedback_meta_review_every_few_sessions`): kind 3's run is in.  What it has to
  weigh, from 9f: the third kind's failures are mostly NOT the language's core -- PCL's own Test::More is the largest
  surface, and 874 of 1,500 walked distributions were refused for a non-core dependency (Moo 102, Moose 96,
  Test::Exception 89, LWP::UserAgent 80 ... -- the list is in the session log).
* #6200 (the 13 YAML-PP rows; kept an OPEN bug by the owner): perl's `+` `-` `*` turn an integral float operand into
  an integer; the fix in the arithmetic needs its cost measured first.

## Also open
* #684 has no `frequency`; #5962 (`write` with a format is silent); #5960 #5961 (rare, `PCL_OPT=none`); #5963 (a
  clock row in `Pl/t/posix-01.t`); #1389 waits for the owner.
* CLAUDE.md is near its 40,000-character limit: the next status edit shortens something first.
* WORKTREES kept on purpose: s548c's and s548d's (stopped batches), s547w's (the README proposal),
  `agent-a2e094e8f372e5f03` (s523c, unmerged commits).  The census's reproducers the tasks cite as "the s547a
  worktree": `~/pcl-agent-scratch/wt-archive/agent-a18dd59322ce9e320/s547a/census/repro/`.
* Three subjobs at a time was the owner's word FOR s548 only; the default is two.
