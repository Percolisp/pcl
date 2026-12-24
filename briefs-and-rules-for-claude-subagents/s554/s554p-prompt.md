# s554p -- THE PARSER REVIEW'S SECOND LOOK, the measuring half (calendar row `parser-review`: 26,690 changed lines against a threshold of 24,000 since `docs/parser-review-s525.md`).  READ-ONLY: you change no file of the repository; you write only under `~/pcl-agent-scratch/s554/parser-inv/`.  No heavy slot, no gate, no task written (ids 7340-7349 are yours only for a finding that is a BUG: then one task each, with the fields of `s473/COMMON.md`).

You are an EXECUTION agent (the current Opus, `claude-opus-5-6` accepted; your model id into `~/pcl-agent-scratch/s554/parser-inv/MODEL.txt` first) on the PCL project (Perl -> Common Lisp transpiler).  You read the MAIN checkout `/home/bernt/pcl` as it is (code = MAIN-READY-162 `8499c9ba1`; records commits above it change no code) and never edit, stage or commit there.  The judgement -- is the structure better or worse, what follows -- is the reviewing session's; yours is the measurement, taken the way the first review took it so that the two columns can be compared.

**READ FIRST:** `docs/parser-review-s525.md` WHOLE (its section 1 says how each inventory was taken; its section 5 is the program, task #3694); `docs/ppi-fix-at-source-s527.md` sections 1 and 11 (the repairs deleted since); `docs/codegen-review-s526.md` section 0 (what moved out of the parser's files); `docs/DECIDED.md` (grep `parser-review`, `#3694`, `scope walk`, `repair pass`).

## What to measure (each number of the first review again, by ITS method; where its method is not written down, say how you counted)

1. **Size**: the lines of the files the calendar row counts (`baselines/review-calendar.tsv` row `parser-review`: its path list) at `c3706d71` and now, per file; the net growth per quarter since.
2. **The pass inventory of `Parser2::parse`**: every pass in call order -- name, what it does in one line, whether it may RE-SERIALIZE AND RE-PARSE the document (and how many rounds at most), whether it is a repair of a PPI mis-lex.  Then the DIFF against the first review's inventory: passes ADDED since (each with the commit and batch that added it: `git log -S`), passes DELETED, passes that changed kind.
3. **The repairs**: every `_repair_*` / `_fix_ppi_*` / `_merge_*` function left under `Pl/`, each with the `Pl/PPIBugs.pm` registry row it belongs to (or "none").
4. **The scope walks**: the implementations that answer "which declaration does this name belong to" (the first review counted 18): the list today, and which of them `Pl/Binder.pm` has replaced or still stands beside.
5. **The term-vs-operator question**: the predicates of `Pl/PExpr.pm` and friends (the first review: 34 predicates and two 1,800-line loops): the list today with line counts of the two loops.
6. **The rename suffix families** (`__file__`, `__state__`, ...): the list today, per family its finder, its vetoes / refusals, its readers in strings and evals.
7. **THE STANDING RULE of the first review** ("no new scope walk, no new suffix family, no new repair pass"): every commit since `c3706d71` that broke it, by sha and batch -- or "none found", with how you searched.
8. **The program of its section 5**: per item, done / partly / not started, with the commit or the DECIDED line that says so.
9. **The profile**: the first review's parse-time profile repeated on the same inputs if its section names them (else the three largest files of `lib/` and `perl-tests/op/sprintf.t`): the share of transpile time per group of passes.  Run it ONE process at a time; this is a share, not a timing claim.
10. **Where the open tasks point**: `tools/task-triage.pl --mechanisms` rows `ppi-lexing`, `operand-grammar`, `bareword-resolution`, `interpolation-scan`, `lexical-cell-identity`, `statement-lowering`, `static-import-facts`: per row, the three functions the open tasks' texts name most.

## The product

`~/pcl-agent-scratch/s554/parser-inv/REPORT.md`: ONE table "measure | s525 | today | how counted" for 1-7, then the lists (2's diff, 3, 4, 6, 8), then 9 and 10.  Facts and counts; no recommendation.  A number you could not reproduce by the first review's method is marked so.  Final message: `INVENTORY-READY` + the table (under 60 lines) + what you could not measure.
