# The way of working, reviewed a fourth time (s556)

The fourth review of HOW we work (the first three: `docs/method-review-s545.md`, `-s550.md`, `-s553.md`).  Period:
2026-12-22 (the third review, MAIN-READY-155) to 2026-12-26 (MAIN-READY-190): s553 after the review, s554, s555.

**Sections 2 to 12 are the EVIDENCE, collected by a batch of their own (s556w); they hold counts and no judgement.**
Everything is read at `cf1112a50`.  The hand classifications are in `baselines/method-review-s556/` (`found-fixed.tsv`,
`fresh-draws.tsv`, `calendar.tsv`, `merges.tsv`, `slips.tsv`), each with a header saying how a row was decided.  "The
notes" = `briefs-and-rules-for-claude-subagents/sNNN/PAUSE-sNNN.md` and `resume-after-stop.md`.

## 1. The answer

(the reviewing session writes this)

## 2. What the third review promised

| # | promise (`method-review-s553.md`) | state | commit, file or task |
|---|---|---|---|
| 3a | the census of a kind with closures gets the WALK (stand-ins past each cause) | NOT DONE | rosetta-plan 11g: no stand-in was run; 10h: each failing distribution reduced by hand; no task holds it |
| 3b | a cause is weighed by the closures of the frame that load it | NOT DONE | the 12-25 selection counts rows and distributions of `baselines/*-causes.tsv`; no task holds it |
| 3c | "batches per distribution" recorded for a chain | NOT DONE | no such record after s553; no task holds it |
| 4a | the round and the fresh draw are batches with a place | DONE | s553r, s555z; s553d, s554d, s555c, s555d, s555x |
| 4b | a counter "merges since the round: N" in the status paragraph | PARTLY | not in the paragraph; `tools/review-calendar.pl` (s553k) prints it per row |
| 4c | one fresh draw per worked kind per two sessions | PARTLY | kinds 2 3 4 5 read; kind 1's draw admitted one program (7i) |
| 4d | a promise of a review is filed as a task the same day | PARTLY | #6881 (closed by s554d, `01999d308`); 3a 3b 3c 8b and 9.3 have no task |
| 5 | a rule that guards a resource says what it protects | PARTLY | an exclusive ticket waits 5 minutes (was 20); on 12-25 09:53 a launch rule of this kind idled three agents (section 10) |
| 6 | ONE list of the owner's open decisions; the hand-over quotes it | PARTLY | `docs/plan-post-s433.md` 4, last edited 2026-12-23 (`7f6cc5559`); the s555 hand-over carries its own list (section 9) |
| 8a | a merge note carries tokens, tool calls, wall time | PARTLY | in s553's notes for s553a s553b s553d s553x; in no merge note of s554 or s555 (section 6) |
| 8b | addresses masked at a sample's admission and comparison | NOT DONE | no mask in the sample tools; #6881's closing note does not name it; no task holds it |
| 9.1 | tables kept as generators | DONE | s553t, `tools/closed-set/run-all` |
| 9.2 | a `mechanism` on every task, a cluster gets ONE structural batch | DONE | s553m, `tools/task-triage.pl --mechanisms`; design tasks #7072-#7075 #7300-#7302 #7461 #7670-#7672 |
| 9.3 | the scaling map with DERIVED axes and a baseline of exponents | NOT DONE | named as owed in `s553/resume-after-stop.md`; no task holds it |
| 9.4 | a computed review calendar with a guard | DONE | s553k, `baselines/review-calendar.tsv`, `Pl/t/review-calendar-01.t` |
| 9.5 | every session starts with the calendar and ONE instruments batch | DONE | `session-start.md`; s554i, s555i |
| 9.6 | when much is due the session is a review session with no fix batch | PARTLY | s554 and s555 both declared it; s554 launched s554v and s554f, s555 launched fix batches from 00:46 on the owner's word |

Of 17 promises 6 are DONE, 6 PARTLY and 5 NOT DONE, and no task holds any of the five.
(By: `grep` over the task store, the briefs, `docs/DECIDED.md`, `tools/`; the notes.)
