---
name: feedback-measure-box-before-holding
description: "When a session is told to fill the machine, measure load and memory before holding a launch; a self-imposed \"no new launch\" hold left the box half empty in s557"
metadata:
  node_type: memory
  type: feedback
  originSessionId: 3f7bffba-f52b-4c6f-ad73-99f9773a2611
  modified: 2027-01-02T01:00:33.776Z
---

When the owner has told a session to run as many subtasks as fit in memory and processor, a launch is held only on a
MEASUREMENT, never on a plan of my own ("no new launch until the round finishes").

**What happened (s557, 2027-01-01 about 21:00):** the owner asked whether the memory and the processors were really
being filled.  Measured: load 10 of 16 cores, 9.6 GB of 13 free, four legs.  I had stopped launching on my own
rule, and the six-slot cap of `~/pcl-agent-scratch/s513/heavy.sh` was the second limit (six held, two waiting, 9.9 GB
free).  I withdrew the hold, launched eight more batches over the evening and added slots 7 and 8 (they open at
9.5 and 10.5 GB of MemAvailable).

**Why:** an idle core or an idle gigabyte is session time lost; the owner pays for the session by the hour of box.

**How to apply:** at every notice run `uptime`, `free -m`, read the `HEAVY.holder.*` files and count the
`HEAVY.wait.*` tickets.  Room = load under the core count AND memory for one more leg AND no ticket waiting; then
launch the next batch from the held list.  Waiting tickets with free memory mean the SLOT cap is the limit: raise it
on the measured memory, not the launch count.  This applies only while the owner's fill-the-box word holds (it is
given per session: [[feedback_two_agents_at_a_time]]); the memory rules of [[project_heavy_slots_memory_pressure]]
stay above it.  (The interpretation "per hour of box" is mine.)
