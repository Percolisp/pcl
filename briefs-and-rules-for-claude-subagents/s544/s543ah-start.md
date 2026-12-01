# s543ah -- THE ROUND: the START FACTS of 2026-12-01 12:1x (the reviewing session, s544).  They OVERRIDE `s543/s543ah-prompt.md` wherever the two differ; everything else in that brief holds word for word.

- **main is `ed478822`** = CODE **MAIN-READY-128 `e0b259bd`**, generation **v2-18000**, + one record commit (no code, no
  baseline row).  Rebase onto `ed478822`; **the ONE sha the whole round measures is `ed478822`** (`round4/main-tree`,
  `MAIN-SHA`).  A new generation since the last round: everything compiles cold on its first run.
- **EIGHT code merges are unrounded, not seven, and the last two are numbered differently from the brief**: -121
  `9f1d8de6` (s543y), -122 `12128893` (s543z), -123 `01737c52` (s543aa), -124 `3d465097` (s543ab), -125 `11d57830`
  (s543ae), -126 `a5525714` (s543af, overload dispatch as one function), **-127 `e6a88b0a` (s544a: a plain-scalar object
  without a `=` handler is COPIED before a mutating overloaded operator -- `cl/` only)** and **-128 `e0b259bd` (s543ag,
  THE BUILTIN CLASS TABLE)**.  Where the brief says "-127 (s543ag)" read -128.
- **Expected movers of the two new merges -- check each, do not assume.**  s544a: JSON-PP's booleans (`++$false` in
  `t/003_types.t`: 80 / 0 before and after, by the batch), Math-BigInt / BigRat / bigint rows (a class WITH `=`: `++`
  through `+=` is copied now where it was not), any dist whose class is a blessed scalar reference with its own `++` /
  `+=`.  s543ag: what its session-log section names -- companion `op/unlink.t` 4/2 -> 6/0, `op/select.t` 3/6 -> 7/2,
  `op/lock.t` no TAP -> 1/3 (a renumbered `*summary*` row), all ALREADY edited by hand in the batch (check them, do
  not re-attribute them); on the board the Test-Simple files whose emission differs behaved the same.
- **Rows edited by hand since the brief was written** (check, do not re-attribute): `op/lex.t` 37-52, eleven rows
  re-keyed `#1876` -> `NS:ns-extra-paired-delimiters` (the reviewing session, s544: the feature was ruled OUT); the
  s543ag rows above.
- **Task IDs: 5860-5879** (NOT 5830-5849: 5830-5832 were used by s544a).  Label `s543ah`, scratch
  `$W/scratch/s543ah/`, the round's directory `~/pcl-agent-scratch/s543/round4/` as briefed.
- **The numbers of main now**: gate 382 files / 12,743 rows PASS; sweep TOTAL passing 18,829; EVERYDAY 116 of 122;
  ROSETTA 626 of 650; triage 13 ordinary + 103 rare (906 open).  The round's own comparison numbers are the brief's
  (the round s543ac on -120).
- **The box**: ONE other batch runs, **s544b** (three ordinary bugs: a `cl/` handle fix, a `Pl/` `local` lowering fix,
  a `cl/` array-element representation fix; its own worktree; bounded legs and, near its end, ONE exclusive bench leg).
  It has been told that your exclusive legs come first: it queues nothing and runs no probe while one of yours holds or
  waits.  You still read `HEAVY.holder` and the tail of `HEAVY.queue` before every leg and `free -g` (12 GB) before a
  board or companion chunk.  The full companion (`--all --jobs 4 --bless-stamps`, `PCL_SESSION=s544`) needs the box
  quiet: if s544b's bench leg holds, wait for it.
- **First-class question, unchanged**: every NEW `no method found` row of the board and the companion decided against
  perl; report the count even if it is zero.
- Records go where the brief says (`docs/session-log.md` `## Session s543ah`, `docs/DECIDED.md`, the baselines by
  edit, `docs/cpan-board-failure-review-s521.md` / STATUS numbers quoted in the report for the reviewing session to
  apply); do not edit `CLAUDE.md` or `MEMORY.md`; do not push.
