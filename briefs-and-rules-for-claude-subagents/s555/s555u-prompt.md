# s555u -- THE ONE MEASUREMENT of design #7671: can `use Test::More` be perl's own Test::More (over the Test2 stack that already runs as text), instead of the 2,602 lines of Lisp that answer for it today?  NO CODE under `Pl/`, `cl/`, `lib/`.  The owner asked for this measurement on 2026-12-25.  Task IDs **7800-7809**.

You are an EXECUTION agent (the current Opus) on the PCL project (Perl -> Common Lisp transpiler; the main checkout `/home/bernt/pcl` is never edited by you).  **FIRST ACTION:** your exact model id into `$W/scratch/s555u/MODEL.txt` (`$W` = your isolated worktree), then `git -C "$W" rebase main` (alone, check `$?`).  The rulebook is `briefs-and-rules-for-claude-subagents/s473/COMMON.md` (read it WHOLE).  Perl for every script (no `unless`); never `git stash`; you never push, never set a task `completed`, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes; tasks through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle).  Keep `scratch/s555u/STOP.md` current after every step.

**TWO HARD RULES OF THIS NIGHT.** (1) Perl text never goes into a Bash command: write every program and script with the WRITE tool under `scratch/s555u/` and let Bash only RUN files by path, in short plain commands (two agents hung for good on a Bash call carrying a heredoc of Perl).  (2) Never read `docs/not-supported.md` (445 KB), `docs/claude-md/REFERENCE.md` (120 KB), `cl/pcl-runtime.lisp` or `cl/pcl-test.lisp` whole: `grep -n`, then line ranges.

**READ FIRST:** task #7671 WHOLE (`~/.claude/tasks/pcl/7671.json`: the three shapes A / B / C and its paragraph "What must be measured before a brief" -- that paragraph IS your member list); `docs/tap-assertion-audit.md`; `docs/shipped-modules.md` (how a module is "provided" and how a shim or a facts overlay is found); `docs/caching.md` (what a warm run is: the module cache, the compile policy); s555h's section of `docs/DECIDED.md` (the test layer's export door as it is now) and s545b's (the Test2 stack running as text).

## The members

1. **THE DISCRIMINATING RUN.**  Make perl's own Test::More reachable under PCL WITHOUT the Lisp layer answering for it, by the cheapest honest route (the task suggests a copy of the installed `Test/More.pm` under another package name with Test::Builder un-provided for that run; if the runtime has a switch that un-provides the family, use it and say which; do NOT edit `cl/` to get there -- a scratch copy of the modules under `scratch/s555u/lib` and `use lib` is the tool).  Then, perl beside PCL, each number the MIN OF 5 on a box with no `bench` leg holding (`~/pcl-agent-scratch/s513/HEAVY.holder*`; wait if one holds -- never time beside a bench):
   - a ten-row program (`ok`, `is`, `isnt`, `like`, `is_deeply`, `cmp_ok`, `can_ok`, `isa_ok`, `subtest`, `done_testing`): does its TAP equal perl's byte for byte (STDOUT, STDERR diagnostics of one failing row, exit status)?
   - START TIME: the same program COLD (first run, empty cache for these modules: use a private `PCL_CACHE` / confined dir so you never clear the shared cache) and WARM (second and third run), against today's layer (the same ten rows through the provided Test::More: the task quotes 0.32 s) and against perl;
   - THE COST OF ONE `ok`: a loop of 10,000 `ok(1)` and of 10,000 `is($i, $i)`, real module vs the layer vs perl;
   - memory: peak RSS of the warm ten-row run, both ways.
   What breaks on the way (a module of the Test2 closure that does not load, a construct PCL refuses) is a FINDING: list each with its message; file a task only for one that is not filed (`grep` the store first).
2. **THE SIZE OF (d)**: how many files of the CPAN board and of the samples load a module that asks Test::Builder for more than `new`, `ok`, `diag`, `level` (the task says how to count: grep).  A table: method asked, files.
3. **EMITTED NAMES**: whether emitted text anywhere names a TAP function other than unqualified (the corpus and `lib/`: grep the emission, as the task says) -- what a move to real packages would have to re-emit.
4. **THE TEN TASKS**: for the ten open `tap-layer` tasks the design says exist only because the module is Lisp (the task lists them; `tools/task-triage.pl --list mechanism:tap-layer`), run each one's reproducer through YOUR route of member 1: SAME as perl / STILL WRONG / cannot run.  #7562 and #7563 FIRST (the two ordinary silent wrongs with no fix batch).

## The verdict you write

One paragraph, numbers first, in the design's own terms: **A** (perl's own modules for programs; the Lisp layer stays for `t/test.pl` only) if the warm start is within about twice today's and the ten rows equal perl; otherwise **B** and why; plus what A would cost per `ok` and at first run.  You do not start either.

## Records and report

`docs/tap-assertion-audit.md` gains a dated section "The measurement of s555u" (the tables, the verdict paragraph); a MEASURED note appended to task #7671 (never `completed`); `docs/session-log.md` `## Session s555u`; one line in `docs/DECIDED.md` `## s555u`.  Heavy runs (none is expected: these are single programs) through `~/pcl-agent-scratch/s513/heavy.sh s555u-<name> leg LOG CMD`.

Final message, read by the reviewing session: `MEASURED: <sha>` first; the model id; the verdict paragraph; member 1's table; member 4's table; tasks filed; what you did NOT measure and why.
