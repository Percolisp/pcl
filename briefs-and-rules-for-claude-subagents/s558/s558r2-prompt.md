# s558r2 -- DRAW ROUND 2 OF KIND 4 (`CPAN-D4`): the second of the FOUR budgeted draw-and-fix rounds of the accepted details plan (`docs/details-plan-s556.md` 1c (4), 1f, section 10) for CPAN distributions whose whole dependency closure is pure Perl (calendar row `fresh-draw-cpand`, 2 of 2 sessions).  A build, ONE run, a census and the `DESTROY` count: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX.  Task IDs **9430-9469**.  No generation.

You are an EXECUTION agent (the current Opus as pinned by the launcher; stop only if you are NOT an Opus model) on
the PCL project, in a NEW isolated worktree `$W` (`git rev-parse --show-toplevel`; `cd "$W" && ...` or `git -C "$W"`
every time; the main checkout `/home/bernt/pcl` is never edited by you).  FIRST ACTION: your exact model id into
`$W/scratch/s558r2/MODEL.txt`; THEN `git -C "$W" -c rerere.enabled=false rebase main` (alone in its command).

**YOUR BRIEF IS `briefs-and-rules-for-claude-subagents/s556/s556r2-prompt.md` (draw round 1 of this kind, which merged
as CPAN-D3), WORD FOR WORD, with the changes below** -- and so its frame (`s555/s555d-prompt.md`): read both WHOLE
first, and what they name.  For THE BOX read "The frame" of `s558/resume-launches.md` and the frame of
`s556/resume-after-kill.md` it points at: ONE leg and ONE probe of yours at a time, every leg `HEAVY_BOUNDED=1
~/pcl-agent-scratch/s513/heavy.sh s558r2-<name> leg LOG CMD`.  Then `docs/rosetta-plan.md` section 10i WHOLE (round
1's records: the form of yours) and `docs/details-plan-s556.md` sections 0, 1, 3 and 10.  Where the brief says
`s556r2` read `s558r2`; `cpandc` -> **`cpandd`**; `CPAN-D3` -> **`CPAN-D4`**.

## The changes

1. **The candidates are the positions the CPAN-R4 walk (s556r1: first hex digit e) classified `non-core-dep`**, in
   its order, from its journal and its kept tarballs (sha256 checked against that journal).  Past its 1,500 the
   walk goes on IN e in the same order to at most 4,000 walked.  **Digit f is NOT touched** (s558r1 walks it for
   kind 3 today; its `non-core-dep` positions are round 3's of this kind).  The 1,287 unwalked positions of c-d
   stay where they are.  SAY IN YOUR REPORT what is left for rounds 3 and 4 of this kind.
2. Refusals by the tables AS THEY ARE ON YOUR BASE (every `baselines/cpan*-corpus.tsv`, now also `cpanrd`, `cpandc`).
4. The descriptor **`cpandd`** (label **`CPAN-D4`**).  Two other draws add a descriptor each to the same two tool
   files today (s558x `cpanxc`, s558r1 `cpanre`): small edits, one place each; at a rebase keep EVERY descriptor.
5. **The run is taken on main AS IT IS WHEN YOUR BUILD AND `verify` ARE DONE**: rebase onto main then (alone in its
   command; only your tool files can conflict), and say the MAIN-READY number, sha and generation measured.  It
   must hold MAIN-READY-219 (`d9b5144d2`, v2-26750); three more fix batches (the term reducer's steps, the
   interpolation tail, THE IMPORT RECORD -- the one this kind leans on most) merge today and are in your
   measurement if they are on main by then: say which are.  The box is loaded: a file that is TIMEOUT in the run is
   run once more ALONE, both results reported, the number as printed.

## The reading, FIXED HERE before the run (the reviewing session, 2027-01-02)

First runs of this kind on unread distributions: CPAN-D2 67.7 % (63 of 93), CPAN-D3 70.0 % (63 of 90).  One
standard deviation at N about 90 is about 5 points.

| CPAN-D4's first run | reading |
|---|---|
| **75 % or more** | a standard deviation above the last draw: the fixes since -197 (round 1's head among them) carry |
| **60 % or less** | two under it: something regressed or the part e differs -- the census says which |
| between | the level of an unread distribution of this kind is about 69 %, three times measured |

**THE NUMBER THE PLAN IS JUDGED BY**: the count of NEW ORDINARY SILENT WRONGS your census files.  The two draws
before you found 10 in 183 units (5.5 per 100; interval 2.6 - 10.1; they read 4.3 and 6.7).  ADD YOUR LINE to
`tools/draw-forecast.pl`, quote its output for the kind, and the ROW for `docs/details-plan-s556.md` section 10
(round 2, kind 4; what the rule of 9a says).  A cause held by a batch in flight today is keyed on its task and NOT
filed again: #8830 #8792 #781 #2779 #2053 #4324 #3820 (imports), #9270 #9084 #2741 #5232 #7650 #8400 #6639 #9123
(interpolation), #9290 #9291 #9340 #9341 #9343 (the line register).

## The two census steps of round 1

- **A, the walk with stand-ins, is NOT repeated.**  Its answer stands (details plan 10: of 20 failing distributions
  14 reach perl's output, 12 after the first cause alone -- a failing distribution hides little behind its first
  cause).  Use the time for the census.
- **B, THE `DESTROY` COUNT, IS repeated at depth 1**, decided by READING as round 1 says (one line per
  distribution: the file, the line, what the destructor does; whether a compile-time proof that the object never
  leaves its block would have run it at scope exit, #2370's design, or only reference counting could).  The counts
  so far: 5 of 93 (CPAN-D2), 0 of 90 (CPAN-D3).  Yours makes the denominator about 275: THE NUMBER GOES TO THE
  OWNER with #2370's decision.

## Records

As round 1's, with `docs/rosetta-plan.md` the next free letter of section 10 ("Draw round 2 of the budget (CPAN-D4,
s558r2)"), `docs/DECIDED.md` `## s558r2`, `docs/session-log.md`; the calendar line `tools/review-calendar.pl --done
fresh-draw-cpand --session s558 --commit <the sha measured>` ready to run; the new corpus as a calendar row
PROPOSED; the lines for CLAUDE.md "Test Status" and `docs/STATUS.md` in your report.

Final report as round 1's last paragraph (without the walk), `MERGE-READY: <sha>` first.
