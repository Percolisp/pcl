# s558r1 -- DRAW ROUND 2 OF KIND 3 (`CPAN-R5`): the second of the FOUR budgeted draw-and-fix rounds of the accepted details plan (`docs/details-plan-s556.md` 1c (4), 1f, section 10) for CPAN distributions with core-only dependencies (calendar row `fresh-draw-cpanr`, 2 of 2 sessions).  A build, ONE run and a census: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX.  Task IDs **9400-9429**.  No generation.

You are an EXECUTION agent (the current Opus as pinned by the launcher; stop only if you are NOT an Opus model) on
the PCL project, in a NEW isolated worktree `$W` (`git rev-parse --show-toplevel`; `cd "$W" && ...` or `git -C "$W"`
every time; the main checkout `/home/bernt/pcl` is never edited by you).  FIRST ACTION: your exact model id into
`$W/scratch/s558r1/MODEL.txt`; THEN `git -C "$W" -c rerere.enabled=false rebase main` (alone in its command).

**YOUR BRIEF IS `briefs-and-rules-for-claude-subagents/s556/s556r1-prompt.md` (draw round 1 of this kind, which merged
as CPAN-R4), WORD FOR WORD, with the changes below** -- and so its frame chain (`s555/s555c-prompt.md`,
`s553/s553d-prompt.md`): read all three WHOLE first, and what they name.  For THE BOX read "The frame" of
`s558/resume-launches.md` and the frame of `s556/resume-after-kill.md` it points at: ONE leg and ONE probe of yours
at a time, every leg `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh s558r1-<name> leg LOG CMD`.  Then
`docs/rosetta-plan.md` section 9n WHOLE (round 1's records: the form of yours) and `docs/details-plan-s556.md`
sections 0, 1, 3 and 10.  Where the brief says `s556r1` read `s558r1`; `cpanrd` -> **`cpanre`**; `CPAN-R4` ->
**`CPAN-R5`**.

## The changes

2. **The part walked is first hex digit f** (2,704 names: the part that was RESERVED for this draw).  With it the
   frame's reserved parts are SPENT.  SAY IN YOUR REPORT, in five lines, the rule for rounds 3 and 4: the positions
   behind each earlier walk's bound were never fetched (9n: half A 17,271 names, B1 6,696, c-d 3,787 less what
   CPAN-D3 walked, e 1,196 less what s558r2 walks today) -- propose WHICH tail in WHICH order, and say why a name
   there is as unread as a reserved one (or why not).  Do not build it.
3. Refusals by the tables AS THEY ARE ON YOUR BASE (every `baselines/cpan*-corpus.tsv`, now also `cpanrd`, `cpandc`).
   Two other draws build today and add a descriptor each to the same two tool files (`tools/lib/PCLRosetta.pm`,
   `tools/rosetta-corpus`): s558x (`cpanxc`) and s558r2 (`cpandd`).  Small edits, one place each; at a rebase keep
   EVERY descriptor.  Their tables are not yours to read.
5. **The run is taken on main AS IT IS WHEN YOUR BUILD AND `verify` ARE DONE**: rebase onto main then (alone in its
   command; only your tool files can conflict), and say the MAIN-READY number, sha and generation measured.  It
   must hold MAIN-READY-219 (`d9b5144d2`, v2-26750); three more fix batches (the term reducer's steps, the
   interpolation tail, the import record) merge today and are in your measurement if they are on main by then --
   say which are.  The box is loaded: a file that is TIMEOUT in the run is run once more ALONE, both results
   reported, the number as printed.

## The reading, FIXED HERE before the run (the reviewing session, 2027-01-02)

First runs of this kind on unread distributions: CPAN-R2 70.1 % (89 of 127), CPAN-R3 76.6 % (98 of 128), CPAN-R4
72.0 % (95 of 132).  One standard deviation at N about 130 is about 4 points.

| CPAN-R5's first run | reading |
|---|---|
| **77 % or more** | a standard deviation above the level of the three: the fixes since -197 carry into unread distributions |
| **64 % or less** | two under the last draw: something regressed or the part f differs -- the census says which (a `fixed-key` row is named in the report's first lines) |
| between | the level of an unread distribution of this kind is about 73 %, four times measured: twenty-two merges of fixes did not move it |

**THE NUMBER THE PLAN IS JUDGED BY**: the count of NEW ORDINARY SILENT WRONGS your census files (as round 1 defines
them).  The three draws before you found 11 in 387 units (2.8 per 100; interval 1.4 - 5.1; they read 1.6, 3.9 and
3.0).  ADD YOUR LINE to `tools/draw-forecast.pl`, quote its output for the kind, and the ROW for
`docs/details-plan-s556.md` section 10 (round 2, kind 3).  A cause held by a batch in flight today is keyed on its
task and NOT filed again: #8830 #8792 #781 #2779 #2053 #4324 #3820 (imports), #9270 #9084 #2741 #5232 #7650 #8400
#6639 #9123 (interpolation), #9290 #9291 #9340 #9341 #9343 (the line register).

## Records

As round 1's, with `docs/rosetta-plan.md` the next free letter of section 9 ("Draw round 2 of the budget (CPAN-R5,
s558r1)"), `docs/DECIDED.md` `## s558r1`, `docs/session-log.md`; the calendar line `tools/review-calendar.pl --done
fresh-draw-cpanr --session s558 --commit <the sha measured>` ready to run; the new corpus as a calendar row
PROPOSED; the lines for CLAUDE.md "Test Status" and `docs/STATUS.md` in your report.

Final report as round 1's last paragraph, `MERGE-READY: <sha>` first.
