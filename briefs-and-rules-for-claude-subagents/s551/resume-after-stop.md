# s551 ended 2026-12-13 about 15:25 on the owner's word -- how the next session (s552) starts

**FIRST: read pull request #459 of PPI for new comments** (`gh pr view 459 --repo Perl-Critic/PPI --comments`; memory
`project_ppi_pr459_maintainer_review`): the maintainer merges our series in parts and we rebase after each.

**SECOND: three batches were STOPPED ON ORDER at a clean point; each is resumed IN PLACE** by a NEW Opus 5.5 agent on
its WAITING worktree, told to read its `STOP.md` first (an agent of an earlier session is not reachable by
SendMessage).  The number of jobs at a time is the DEFAULT again (two) unless the owner names another for the
session (three held for s551 only).  The order below is the order of value.

## State
* main = **MAIN-READY-147 `3593afd1`** (s551e; generation v2-20300) + records, pushed (this note's commit is the
  head).  Merged in s551: -144 s550c, -145 s550f, -146 s551a + the soak tool (s551b), -147 s551e, and the round s551r
  (on -144).  Numbers: CLAUDE.md "Test Status" (gate 382 / 12,976; sweep 18,842; ROSETTA 626 of 650; EVERYDAY 116
  of 122; CPAN-R 105 of 135 on -144; board 733 / 150 / 17 / 67 of 967; triage **1 ordinary (#6560) + 120 rare**).
* CI: green on `76426490` and every push before it except `41be0c3f` (the memory index was 217 bytes over its
  limit for that one commit; fixed in `8f6ed4c4`).  READ the run of this note's push at the start.
* **EXIT CRITERIA**: 1 was MET at -146 (0 ordinary) and is OPEN AGAIN on #6560 until s551d merges; 3 (the soak) is
  NOT met until s551c's hour-long server run passes; 4 (heap / stack tasks): #2556 is done in s551d, deep recursion
  is LISTED (below), #5518 and #6523 are open (#6523 is in s551c).
* **CLAUDE.md is at 39,971 characters of 40,000 and the memory index at about 24,350 of 24,400 bytes: shorten
  before adding, and run `prove Pl/t/claude-md-size-01.t` BEFORE a records commit** (s551 pushed one red commit).
* `README-proposed.md` is UNTRACKED on the owner's request and listed in `.git/info/exclude`: never `git add` it.
* The task store is committed as of this note (the three batches' notes included; none of their tasks is
  `completed`: they close at their merges).

## The three stopped batches, in the order to resume them

1. **s551d** -- worktree `.claude/worktrees/agent-a2df5dbec69a620c9`, WIP `210fcf56` (rebased on `6fbaf413`,
   generation **v2-20400**), brief `s551/s551d-prompt.md` + MEMBER 4 added by message (the design is in its
   `scratch/s551d/STOP.md` and in DECIDED `## s551`).  Members: (1) deep recursion: MEASURED, NOT FIXABLE by a
   setting -- SBCL has no `--binding-stack-size`, the binding stack is a build-time 1 MB, about 15,300 frames of a
   named sub; listed as ns-deep-recursion, #1929 holds "what NOT to retry"; (2) #2556 the tidy one-line stack
   death: done; (3) #5799: already fixed by s550c, a guard row added; (4) **#6560, the ordinary silent wrong**: a
   sub replaced at run time (Memoize, a mock, an eval redefinition) lost its context at `insensitive-call` sites;
   fixed by `p-insensitive-call` (the site keeps its context behind one global that flips at a replacement).
   REVIEWED EARLY on `d0a1b819`: `~/pcl-agent-scratch/s551/review/p-d/` m1.pl, m2.pl -- 25 shapes, perl's on the
   tree (main wrong on 11 lines), also `PCL_OPT=none` and a warm cache.  OWED, in its STOP.md's order: rebase onto
   main; the full sweep; the instruments; the full gate (never taken in this batch); records.  AT ITS MERGE READ: the
   bench table -- the method-call row moved 0.265 -> 0.294 s with identical emission, explained by the agent as code
   PLACEMENT in the runtime (one unused defun before `p-method-call` brings it back): re-measure on the final tree
   and decide whether a placement fix belongs in the batch; the lever-off column is there for the owner.
2. **s551c** -- worktree `.claude/worktrees/agent-aa6eca77926c8c9fd`, WIP `33c9243c` (on `6fbaf413`), brief
   `s551/s551c-prompt.md`.  All four members committed (`0aff2ba7` #6521 the stash delete of one key = THE OWNER'S
   PRIORITY, a self-contained commit; `c56c9154` #6523; `87ee5ed5` #6522; `05f8a5b3` #6520 `PCL_GC_LOG`).  Measured so
   far: 4,000 gensym + slot calls under 0.3 s (main 7-10 s); the fast server holds 3,000 requests a second for 20
   minutes with a flat heap floor (main died at 522 s).  REVIEWED EARLY (member 1, `4ca15474`):
   `~/pcl-agent-scratch/s551/review/p-c/` s1.pl (16 stash probes: no regression; the differences left are main's)
   and g2.pl.  NOT YET PROBED by me: members 2-4 (how #6523 was fixed -- a GC policy or the handle tables -- and what
   it costs a short program; read its bench).  OWED, in its STOP.md's order: rebase; objchurn 10 min; the #5518
   re-take; everyday; the sweep; the full gate; THE SERVER HOUR (an exclusive leg, last); records.  If it bumped the
   generation, the number must be above main's.  If member 2 stalls, `0aff2ba7` can merge alone.
3. **s551f** -- worktree `.claude/worktrees/agent-afb14bb7312b78be7`, WIP `9e506488` (on `120f387e`), brief
   `s551/s551f-prompt.md`: THE FOURTH KIND, CPAN-D (distributions with a pure-Perl dependency closure; strata Moo /
   other, 60 + 60).  The tool is written and tested (`tools/rosetta-corpus --corpus cpand`, the closure resolver in
   `PCLDistPrereq`); THE BUILD IS CUT at position 274 of 4,000 of the walk; **THE ONE RUN HAS NOT STARTED**.  Its
   STOP.md says how to continue the walk in the same order without re-fetching.  It takes its number on the main of
   the day it runs (say which code).

   AT THE STOP: 160 candidates read, 20 admitted (M 1, O 19), **131 refused `xs-dep`**, 4 `unresolved`, 1
   `needs-build`.  The yield is about one in eight and the Moo stratum will stay short at 4,000 walked: that is the
   kind as ruled ("the whole closure pure Perl"), not a fault -- THE TABLE OF THE MODULES THAT REFUSE THE MOST
   CLOSURES is the road map this batch owes; read it before amending anything.  TWO READINGS RULED (tell the
   resuming agent): (a) "half B is never fetched" is about CANDIDATES: a DEPENDENCY that falls in half B is fetched
   and loaded, the closures that reach half B are counted, and every half-B distribution loaded as a dependency is
   marked in the corpus table so that a later fresh draw from half B can flag it (`seen-as-dep`); (b) a `.xs` / `.c` /
   `.h` file outside `t/` and `xt/` makes a closure `xs-dep`, as kind 3 read it.  The brief's "64 MB" for kind 3
   was its OUTPUT cap (kind 3's address space was about 4 GB); this kind's 256 MB address-space cap stands (a Moo
   program under perl took 20 MB).

## Owed by the reviewing session
* **THE ROUND**: three code merges are unrounded (-145, -146, -147); take it after s551d and s551c merge (one round
  for all five), or at once if they are delayed: the CPAN board's tree half, the companion `--all --quick` and the
  full run with stamps, ONE run of each script sample, the CPAN-R whole run (s550f expects +2 distributions, s551a
  3 files, s551e the Moo files on the board).
* The worktrees of merged batches are removed (done for s551a, s551b, s551e); the local branch `s551b-unsquashed`
  (the soak batch's WIP history; content = the merged commit) can be deleted.
* The next fix brief: the head of s551f's census; else `tools/task-triage.pl` (#6372, what is left of the files
  that do not transpile).  A cheap one found by s551e's bars: `done_testing` returns undef (perl 1) -- one line in
  `cl/pcl-test.lisp`, with the harness cadence (ns-tap-layer-rare).
* THE META REVIEW is due in s552-s553.

## Decisions that are the owner's (none blocks the three batches)
* ~~Deep recursion~~ **RULED by the owner at the session's end: ON HOLD** -- about 15,000 calls deep is an
  acceptable limit; it stays listed (ns-deep-recursion); #1929 / #2113 go in no brief (DECIDED `## s551`).
* ~~#2610~~ **RULED by the owner after the session's end: an OPT-IN FLAG on the `pcl` command, `--ask-perl-about-imports`, off by default**
  (never automatic: a `use` line can have side effects); the design to brief is on the task and in DECIDED `## s551`.
  A brief for it is a candidate for s552 (it covers the generated-constant and computed-re-export shapes).
* The three decisions of `docs/method-review-s550.md` section 8; the README proposal (#5807); #6308; s550b's cost
  flag; s551a's complexity flag (the prototype table is a source-order chain of facts; +2.0 % transpile time on
  Test::More); the s545 review's decisions 4-7.
