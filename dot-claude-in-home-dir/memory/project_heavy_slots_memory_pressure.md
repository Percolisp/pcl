---
name: project_heavy_slots_memory_pressure
description: On this 12 GB laptop four heavy slots beside a browser got GNOME killed by systemd-oomd (s536); default to three unless the USER says the box is otherwise idle
metadata:
  type: project
---

2026-11-08 21:23: `systemd-oomd` killed GNOME Shell for memory pressure and took the terminal, the reviewing session and every agent and heavy leg with it (no reboot, nothing committed lost).  Four legs had started in one second when an exclusive bench released its slots (load 55), beside a browser that peaked at 7.9 GB.  Four slots had run clean for eight hours before the browser started.

**Why:** the USER's word for four slots was that the laptop was otherwise idle; a browser later made that false and nothing re-checked it.  `journalctl -b | grep -i oomd` names the killer in one line.

**How to apply:** `~/pcl-agent-scratch/s513/heavy.sh` is the three-slot script again (`heavy.sh.four-slot-s536` beside it).  Use four only on the USER's word that nothing else is running, for that sitting.  After such a kill: read each leg's `=== heavy.sh ... END` line (no END line = VOID), clear the dead `HEAVY.holder*`, resume from each worktree's `STOP.md`; the resume brief of s536 is `briefs-and-rules-for-claude-subagents/s536/resume-after-oom.md`.  Related: [[feedback_no_redundant_bg_wait]].

2026-11-28 18:59 (s543), a second kill of the whole session: this time ONE PROBE, not the leg count.  An agent's probe `my @a; $a[time] = 1` ran under real perl as a bare `timeout 30 perl` (10.5 GB; the kernel OOM killer, then systemd failed the terminal's scope).  Four agents ran at the time on the USER's word that the box was idle; after the stop the USER capped the session at THREE subtasks.  **How to apply:** the probe rule (`~/pcl-agent-scratch/s513/probe.sh`, 2 GB / 120 s, own scope) is now a bullet of `s473/COMMON.md` -- name it in every launch message; `journalctl -k | grep -i 'out of memory'` names the killed process and its size, and the probe files' mtimes name the batch.  Legs that hold a slot survive such a kill (own scopes); waiters die.  The resume brief: `briefs-and-rules-for-claude-subagents/s543/resume-1128b.md`.  Agent count: [[feedback_two_agents_at_a_time]].
