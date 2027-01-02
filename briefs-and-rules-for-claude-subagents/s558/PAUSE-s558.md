# s558 -- running notes (newest section last)

Started 2027-01-02 09:43 (the box one minute after a boot) from `session-start.md` and `s557/resume-after-stop.md`.
Main at the start: records tip `1568f1bd2`, code MAIN-READY-216 `800606fb5`, generation v2-26600.

## START (2027-01-02)

- **The owner at the start:** continue; and, as in the earlier sessions, run as many subtasks as fit in memory and
  processor.  Read as: the two-at-a-time default and the ask-first word are lifted FOR s558 (a resume and a new batch
  are launched without asking; a launch is held only on a measurement of the box).
- **The machine:** 13 GB, 11.2 GB available, load 0.9 at the start; `localsearch-3` 279 MB (the fix of 12-27 holds);
  two stale `HEAVY.holder` files of s557 (dead pids after the boot) removed; the watchdog `s513/memwatch.pl` started
  09:45.
- **CI:** the runs of the -215 / -216 push, of the round's push and of the session-end push are all GREEN
  (53225070911, 53226396516, 53227050724); the install matrix GREEN on its schedule run of 2026-12-28.
- **PPI pull request #459:** OPEN, no new comment since 2026-12-12 (reading unchanged: no PPI commit without the
  owner).
- **My tools:** the six scripts of `s557/review/` copied to `~/pcl-agent-scratch/s558/review/`, the session name and
  the output paths changed inside `merge-gate.sh` and `status-bump.pl`.
