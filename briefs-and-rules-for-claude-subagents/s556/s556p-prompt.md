# s556p -- THE STUDIES OF THE DETAILS PLAN (#8504; the owner, 2026-12-26): ONE study per agent.  A MEASUREMENT with a short write-up: no file under `Pl/*.pm`, `cl/`, `lib/` or `vendor/` changes; NO FIX; no generation.

The launcher names YOUR study: its label (`s556p1` .. `s556p8`), its task (#8505 .. #8512) and your task-id range.  **The task IS your brief: read it WHOLE, and #8504 WHOLE (what the plan is for, what the records say today, what has been tried).**  This file is the frame only.

You are an EXECUTION agent (the current Opus, `claude-opus-5-6`; stop only if you are NOT an Opus model) on the PCL project (Perl -> Common Lisp transpiler, /home/bernt/pcl).  **FIRST ACTION:** your exact model id into `$W/scratch/<label>/MODEL.txt`.  `$W` = `git rev-parse --show-toplevel` (a NEW isolated worktree, never `/home/bernt/pcl`; every command is `cd "$W" && ...`).  FIRST `git -C "$W" rebase main` (alone, no pipe; read `$?`); sha into `scratch/<label>/STOP.md`, kept current after EVERY step (an agent cut off is resumed from it).  You NEVER set a task `completed`, never push, never edit `CLAUDE.md`, `docs/claude-md/*` or the memory notes, never edit a file outside your worktree.  Perl for every script (core modules only, no `unless`); perl text never goes into a Bash command (Write tool under `$W/scratch/<label>/`).  Tasks through `~/.claude/tasks/pcl` (JSON::PP utf8, a `:raw` handle; `triage`, `frequency`, `found_by`, `mechanism` with reasons); you file a task ONLY for an ORDINARY bug you can reproduce -- everything else is a row of your table.

**READ FIRST:** `briefs-and-rules-for-claude-subagents/s473/COMMON.md` WHOLE (THE PROBE RULE; HEAVY SLOTS); tasks #8504 and yours; `docs/method-review-s556.md` section 1 and the sections your task names; then only what your task names.  Do not read `docs/claude-md/REFERENCE.md` whole.

## What a study is

- **A measurement, written down so that the number can be made again**: every table has the command or the script that made it (in `tools/` only if the plan would keep it; otherwise under `scratch/<label>/`, and say where), its date and the tree it is of.
- **You do not argue for a method.**  The task says what the measurement DECIDES; you report the number and which way it points, and what it cannot say.  "NOT MEASURABLE from the records" with what would make it measurable is a full answer.  A count you could not check is marked so.
- **A classification by hand is checked**: where the task asks for one, a random sub-sample is classed twice, blind, and the agreement is reported BEFORE the rest is classed.
- **No fix, no neighbour.**  A bug you meet is a row; a task only if ordinary and reproduced.  You do not chase it.
- **Size**: the write-up is ONE section of `docs/details-plan-s556.md` (create the file if you are first: a title line and your section under the number your task gives; another agent adds another section -- keep yours self-contained so a rebase conflict is only at the file's ends), at most about 120 lines, tables first; its data goes to `baselines/details-plan-s556/<name>.tsv` with a header comment (what, how made, date, tree).

## The box

12 GB, 16 cores, shared with up to nine agents and the reviewing session's merge gates.  Anything of yours longer than about ten seconds is a bounded leg: `HEAVY_BOUNDED=1 ~/pcl-agent-scratch/s513/heavy.sh <label>-<name> leg LOG SCRIPT`, ONE at a time; read the last line of `~/pcl-agent-scratch/s513/HEAVY.queue` after queueing (never "(exclusive)").  PCL or perl on code that is not ours (a sample's program, a CPAN file): CONFINED (`tools/pcl-confined`), one process at a time, your own cache root.  A fetched file's text never enters the repository or your report.  When you wait for a leg, wait for it; do not end your turn with work owed.

## Bars and the report

`prove Pl/t/license-tag-01.t Pl/t/no-hardcoded-paths-01.t Pl/t/verdict-register-01.t` if you added a file under `tools/` or `baselines/`.  No gate, no sweep.  One line in `docs/DECIDED.md` under `## <label>` at the top and three in `docs/session-log.md`; a DONE note in your task (`fixed_by: <label>`).

**Final message, SHORT:** `MERGE-READY: <sha>` first (or `NOT MERGE-READY` + why); model id; THE NUMBERS your task asks for (the tables' totals, in ten lines at most); which way they point for the plan's question; what you could not measure and what would; tasks filed.
