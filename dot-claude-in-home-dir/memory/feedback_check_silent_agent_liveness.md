---
name: feedback-check-silent-agent-liveness
description: A launched agent that sends no interim note is checked on disk within the hour (transcript time, worktree, last transcript record); an agent can hang forever on a Bash call that never executes
metadata:
  type: feedback
---

A background agent the harness lists as "running" can be hung for good. s555 (2026-12-25): the batch s555m hung
at 02:09 and was found at 06:09 -- four hours of an eight-agent night -- because every other batch sent interim
notes and this one's silence was read as long work.  Its relaunch hung again 40 seconds into its first probe
(06:10) and was found at 06:36, by the check below.

**What the hang was (both times, read from the last records of the agent's transcript):** the agent's last
record is an `assistant` `tool_use` of **Bash** and NO tool result ever follows; the command was never executed
(the directory its first word creates does not exist; no process has its cwd in the worktree).  Both commands
were long shell heredocs carrying Perl text with `$$$r`, `$#$$a`, `$${x}` (the batch's subject was `"$$$r"` in a
string).  The harness progress line kept showing the agent's last intention ("Writing ... test cases") -- it is
NOT a sign of life.  My first diagnosis (a 445 KB doc read whole) was a guess and wrong: read the transcript's
last record before naming a cause.

**How to apply:**
1. At every merge or report, and at least hourly, for EVERY running agent: transcript mtime
   (`ls -lL --time-style=+%H:%M /tmp/claude-1000/<project>/<session>/tasks/<agentId>.output`; the real file is
   `~/.claude/projects/<project>/<session>/subagents/agent-<id>.jsonl`), `git -C <worktree> log -1`, its
   `scratch/<label>/STOP.md`.  A live agent's transcript moves at every step; one that is waiting on its own queued
   leg has said so in a note.
2. A stale transcript: print ONLY its last two or three records, trimmed (`tail -n 3 FILE | perl -MJSON::PP ...`
   with `substr`), never the file.  `stop=tool_use` with no result = hung.
3. Way out: `TaskStop`, then `SendMessage` to the same id -- it RESUMES from its transcript with its reading
   intact (a message sent BEFORE the stop only queues and is lost).  A fresh launch is needed only when the
   worktree is empty.
4. Tell agents whose subject is Perl text full of sigils: probe programs and edit scripts are written with the
   WRITE tool, sources edited with EDIT, and Bash only runs files by path -- short, plain commands.
5. Still true, though it was not the cause here: a brief names the section or the `ns-` id to grep for in
   `docs/not-supported.md` (445 KB) and `docs/claude-md/REFERENCE.md` (120 KB), never "read".

Related: [[feedback_check_queue_on_repeated_waiting_notices]], [[feedback_two_agents_at_a_time]].
