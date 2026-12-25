---
name: feedback-check-silent-agent-liveness
description: A launched agent that sends no interim note within its first hour is checked on disk (transcript time, worktree commits, scratch files); briefs never send an agent to read a very large doc whole
metadata:
  type: feedback
---

A background agent the harness lists as "running" can be dead. s555 (2026-12-25): the batch s555m stopped one
minute after its launch at 02:08 and was found at 06:09 -- four hours of an eight-agent night -- because every
other batch sent interim notes and this one's silence was read as long work.  Its worktree had no commit, its
`scratch/<label>/STOP.md` still said "nothing done yet", and its transcript file
(`/tmp/claude-1000/<project>/<session>/tasks/<agentId>.output`, a symlink: `ls -lL`) had not been written since
02:09, while live agents' transcripts are written at every step.  A message sent to such an agent is only "queued
for its next tool round" and is never delivered; `TaskStop` then a FRESH launch is the way out.

**Why:** the likely cause was the brief: it sent the agent to read `docs/not-supported.md` "FIRST" for one member,
and that file is 445 KB (`docs/claude-md/REFERENCE.md` is 120 KB).  An agent that reads such a file whole can die
without a word.

**How to apply:** (1) at every merge or report, and at least hourly, list the running agents and for any that has
sent NO note since its launch check the three signs above (transcript mtime, `git -C <worktree> log`, the scratch
directory) -- one command for all of them; (2) a brief names the SECTION or the `ns-` id to grep for in a large
file and says in words "never read it whole"; the launch message repeats it for `not-supported.md`,
`REFERENCE.md` and the big source files; (3) each brief asks for a first reply within minutes ("one line: what you
found, what you start with") when the batch is a relaunch.  Related: [[feedback_check_queue_on_repeated_waiting_notices]],
[[feedback_two_agents_at_a_time]].
