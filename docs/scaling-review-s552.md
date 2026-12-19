# The scaling review (s552, the owner's question, high priority)

Where do the parser, the code generator and the runtime take time or memory
that grows FASTER than their input?  Three reviews, one instrument, this one
document: **Part 1 the parser (s552p, task #6588)**, **Part 2 the code
generator (s552q, #6589)**, Part 3 the runtime (s552s, #6590).  A REVIEW: it measures,
names, reads and proposes; no line under `Pl/`, `cl/` or `lib/` changed.  The
brief: `briefs-and-rules-for-claude-subagents/s552/s552-scaling-review-prompt.md`.

**Why.**  Batch s552e met a transpile QUADRATIC in the statements of one block
(#6720: `Pl::Parser2::_blk_tail` recurses once per statement and copies the
rest of the list at every level) and a second quadratic beside it
(`Pl::PExpr::StringInterpolation::_postderef_qq_active_for`).  Neither was
found by reading; both were found in an hour by GROWING ONE AXIS AND SAMPLING
THE STACK.  This review applies that method to every axis a program can grow
along, then reads the phase's files for the shapes the findings had.

## 1. The method

- **An AXIS** is a generator `sub ($n)` returning a valid perl program whose
  size along ONE dimension is `$n` and whose output is a short line (perl runs
  it first: the program is valid, and PCL's answer is compared -- a differing
  answer is a WRONG and is reported first).
- Each axis at N, 2N, 4N.  Per size, PER PHASE, time (user + sys CPU of the
  child, min of 3 when a run takes under 5 s) and peak memory (peak RSS):
  - **P** PPI alone (the vendored PPI building the document as PCL builds it);
  - **T** the transpile, `pl2cl FILE`;
  - **Ct** SBCL loading the emitted TEXT and running it (a first run's path);
  - **Cf** then `compile-file` of the same text in the same image (the first
    run's exit build: what the module and script caches store);
  - **R** the run from the fasl, beside perl's own time and peak RSS (the data
    axes of Part 3; perl is the oracle of complexity).
- **THE NUMBER**: `k = log(v(4N) / v(N)) / log 4` for time and for memory, on
  values NET of the same phase on the one-line program `print "ok\n";` (its
  start-up cost otherwise flattens every exponent).  FLAG `k > 1.3`, and any
  cap hit.  `*` = the exponent is N -> 2N because 4N was lost to a cap.
- **THE FENCE**: every measured child runs in a `systemd-run --user --scope`
  with `MemoryMax` = 3 GB, under `ulimit -v` 3 GB and `timeout` 120 s.  A run
  that hits a cap IS a data point: `CAP` (out of memory under the address
  cap), `OOM` (killed by the scope), `HEAP` / `STACK` (SBCL's 1 GB dynamic
  space or its control stack exhausted), `TIMEOUT`; `PRED(Ns)` = not started,
  the two sizes before it predict more than 1.5 x the timeout.
- **THE SAMPLER** (`--sample`): the largest size of each axis that ran is
  transpiled once more under a SIGPROF stack sampler at 50 ms (the reviewing
  session's `Sampler.pm`, copied into the tool), which reports the leaf and
  inclusive sub names, self time by package, the time charged to the
  innermost `Pl::` module and to the innermost `Pl::` FUNCTION (a PPI walk or
  a perl builtin is charged to the PCL function that asked for it).  The
  stack walk is capped at 400 frames: in a deep recursion the OUTER frames'
  inclusive shares are undercounted (`main::parse_source` can read 37 % where
  its callees read 71 %); leaf shares are exact.
- **HOW BIG IS REAL** (section 3): the distribution of each super-linear axis
  over four populations of real code, so every finding carries its cost at
  the 95th percentile and at the maximum of real code.
- Then **THE READ**: the parser's files read for the shapes the findings had
  (section 4.2: each finding is the function sampled AND read).

## 2. The instrument: `tools/scaling-probe.pl`

```
tools/scaling-probe.pl --list                                  # every axis, its group, base N
tools/scaling-probe.pl --axis NAME[,NAME] [--phase P,T,C] [--sizes N1,N2,N3] [--sample]
tools/scaling-probe.pl --group source --phase P,T,C --sample --out DIR   # THE MAP
tools/scaling-probe.pl --file PATH [--file PATH] [--phase P,T] [--sample] # a real file, never run
tools/scaling-probe.pl --population [corpus|lib|perllib|cpand] [--pop-tsv F]  # section 3
tools/scaling-probe.pl --gen NAME N                            # print one generated program
```

- Core perl only; `PCLPaths::root`; SBCL started through `PCLSbcl` (the cached
  core); `pl2cl` run with `PCL_MEM_CAPPED=1` (its own 4 GB re-exec is replaced
  by the probe's fence) and without the transpile server.
- Output: the table on stdout; under `--out DIR` the raw rows (`raw.tsv`:
  axis, phase, N, CPU, wall, RSS, status, reps, load, and since Part 3 the
  live heap after a full GC for an R row, section 6.2), the table
  (`table.tsv`), every generated program and its emitted Lisp, every sampler
  report (`AXIS/N/sampler.txt`).
- **A fix batch's bar is ONE cell, before and after**:
  `tools/scaling-probe.pl --axis use-constant --phase T --sizes 100,200,400`.
  A real file's bar: `tools/scaling-probe.pl --file lib/Errno.pm --phase T`.
- `--file` never RUNS the file (no perl oracle, P and T only).  A CPAN file
  is transpiled only under `tools/pcl-confined` -- not through this tool
  (section 4.4 has the recipe and why).
- Axes added while reading (beyond the brief's starting list): `stmts-one-line`
  (the same statements on ONE line: the inlining cap is keyed on the emitted
  size, which line numbers change), `sub-ifs` (#6630's shape), `subs-bodies`,
  `same-name-loops`, `methods-self` (the binder's per-name scan),
  `use-same`, `require-modules`, `file-lexicals-subs`, `counter-literal`
  (#6593 on purpose).  Not measured: formats (`ns-format-write`).
- Its regression rows: `tools/t/scaling-probe.t` (every generator valid under
  perl, one end-to-end cell, the population mode over `lib/`).

## 3. How big is real (the population)

`tools/scaling-probe.pl --population` reads every file of four sets AS TEXT
(vendored PPI, nothing run) and measures each super-linear axis: the corpus
(`perl-tests/*.t`, corpus-diff's 111 files), PCL's `lib/` (54), perl's own lib
(755 `.pm` files of the perl that runs the tool) and the CPAN-D closures (the
2,036 files of `docs/rosetta-plan.md` section 10's 94 distributions and their
pure-Perl dependencies, as fetched for the confined runs) -- 2,956 files.  The measures that price a finding are
built to COUNT WHAT THE FUNCTION WALKS, so one calibration on the axis turns
the count into seconds:

| measure | counts | prices | seconds per unit (calibrated on the axis, checked on real files) |
|---|---|---|---|
| `promo_work` | over EVERY `my` name (any depth): named subs of the file x statements after it in its block | #6741 | 1.5 us (axis 200 / 400: 8.0 M / 64.2 M units = 12 / 93 s; B/Deparse.pm 6.2 M predicts 9.3 s, measured 8.3-9.2 s) |
| `use_constants` | `use constant` lines of one file | #6740 | 1.0e-4 s x N^2 (lib/Errno.pm, 134: 1.8 s) |
| `expr_ops` | operators in one comma-free run | #6742 | 7.4e-6 s x N^2 (Regexp::Common::zip, 735: 4.0 s) |
| `pdq_steps` | over interpolating strings: their preceding siblings at every Block / Document level | #6743 (postderef_qq) | 0.85-1.7 us |
| `eval_steps` | the same over string-eval words | #6743 (presumed_features) | about 4.8 us (the whole per-site scan; signatures.t 1.4 s) |
| `ppi_ser` | characters of statement text the PPI `_continues` line stringifies | #6744 | measured instead: deleting the line, 2,956 files md5-identical, PPI CPU 76.0 -> 69.7 s, at most 0.45-0.65 s on one file |

The full table (median of ALL, p95 and max per set; `--pop-tsv` keeps one row
per file, `scratch/s552p/population.tsv` in the review's worktree):

| measure | corpus p95 / max | lib p95 / max | perl lib p95 / max | CPAN-D p95 / max | ALL median / p95 / max | file of the max |
|---|---|---|---|---|---|---|
| `lines` | 1120 / 2085 | 685 / 2566 | 2043 / 26602 | 900 / 66358 | 127 / 1193 / 66358 | <CPAN-D corpus>/Data-Password-zxcvbn-German/lib/Data/Password/zxcvbn/RankedDictionaries/German.pm |
| `stmts` | 1078 / 2574 | 897 / 2271 | 1026 / 6872 | 471 / 34946 | 54 / 650 / 34946 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `block_stmts` | 240 / 1106 | 141 / 363 | 78 / 575 | 45 / 364 | 14 / 65 / 1106 | perl-tests/signatures.t |
| `block_mys` | 11 / 21 | 7 / 20 | 13 / 29 | 9 / 74 | 2 / 10 / 74 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `sub_stmts` | 10 / 479 | 15 / 31 | 29 / 84 | 19 / 356 | 5 / 22 / 479 | perl-tests/substr.t |
| `toplet_stmts` | 179 / 342 | 74 / 353 | 48 / 548 | 19 / 170 | 0 / 36 / 548 | <perl lib>/B/Deparse.pm |
| `subs` | 23 / 129 | 59 / 340 | 43 / 531 | 25 / 409 | 3 / 31 / 531 | <perl lib>/B/Deparse.pm |
| `packages` | 7 / 20 | 4 / 14 | 2 / 12 | 2 / 17 | 1 / 2 / 20 | perl-tests/method.t |
| `uses` | 15 / 30 | 18 / 136 | 18 / 69 | 12 / 68 | 4 / 14 / 136 | lib/Errno.pm |
| `use_same` | 5 / 18 | 11 / 134 | 2 / 49 | 2 / 62 | 1 / 2 / 134 | lib/Errno.pm |
| `use_constants` | 1 / 6 | 11 / 134 | 1 / 49 | 1 / 62 | 0 / 1 / 134 | lib/Errno.pm |
| `same_name_mys` | 13 / 34 | 16 / 35 | 25 / 172 | 16 / 272 | 2 / 17 / 272 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `ppi_ser` | 9152 / 85187 | 11864 / 58388 | 29231 / 363426 | 9588 / 4882132 | 209 / 14617 / 4882132 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `expr_ops` | 9 / 102 | 9 / 22 | 10 / 27 | 8 / 735 | 3 / 9 / 735 | <CPAN-D>/Regexp-Common-2024080801/lib/Regexp/Common/zip.pm |
| `promo_work` | 24858 / 319796 | 48816 / 404790 | 34669 / 6221138 | 8949 / 65183792 | 66 / 16320 / 65183792 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `depth` | 5 / 8 | 5 / 6 | 6 / 9 | 5 / 11 | 2 / 6 / 11 | <CPAN-D>/Perl-Tidy-20260826/lib/Perl/Tidy/Formatter.pm |
| `str_len` | 456 / 689 | 110 / 246 | 442 / 22180 | 157 / 22128 | 31 / 298 / 22180 | <perl lib>/CPAN/FirstTime.pm |
| `heredoc_lines` | 22 / 37 | 0 / 0 | 7 / 642 | 3 / 400 | 0 / 6 / 642 | <perl lib>/CPAN/FirstTime.pm |
| `interp` | 325 / 1006 | 47 / 72 | 92 / 1340 | 41 / 2148 | 2 / 70 / 2148 | <CPAN-D>/Regexp-Common-2024080801/lib/Regexp/Common/zip.pm |
| `pdq_steps` | 51120 / 572718 | 1913 / 8112 | 4066 / 398947 | 915 / 145611 | 15 / 2346 / 572718 | perl-tests/signatures.t |
| `eval_steps` | 1714 / 284402 | 0 / 68 | 49 / 550 | 21 / 1672 | 0 / 39 / 284402 | perl-tests/signatures.t |
| `list_elems` | 25 / 49 | 73 / 603 | 41 / 1119 | 257 / 60001 | 4 / 257 / 60001 | <CPAN-D corpus>/Data-Password-zxcvbn-German/lib/Data/Password/zxcvbn/RankedDictionaries/German.pm |
| `qw_words` | 12 / 60 | 80 / 528 | 29 / 354 | 12 / 672 | 1 / 16 / 672 | <CPAN-D>/URI-Find-20160806/lib/URI/Find/Schemeless.pm |
| `regex_len` | 118 / 296 | 54 / 159 | 185 / 4134 | 64 / 24267 | 0 / 91 / 24267 | <CPAN-D>/Regexp-Grammars-1.058/lib/Regexp/Grammars.pm |
| `elsif_arms` | 2 / 10 | 6 / 15 | 5 / 20 | 3 / 41 | 0 / 4 / 41 | <CPAN-D>/UTF8-R2-0.31/lib/UTF8/R2.pm |
| `file_mys` | 12 / 21 | 11 / 21 | 10 / 56 | 6 / 49 | 1 / 8 / 56 | <perl lib>/Unicode/UCD.pm |

**What real code pays** (the calibrations above over the 2,956 files):

| finding | files >= 0.1 s | >= 1 s | >= 10 s | the max |
|---|---|---|---|---|
| #6741 `_promote_captured` | 50 | 8 | 1 | Perl::Tidy::Formatter 98 s (T TIMES OUT at 120 s); B/Deparse.pm 9.3 s; Perl::Tidy::Tokenizer 6.5 s; Module::Build::Base 1.9 s; Perl::Tidy::VerticalAligner 1.6 s; Math::BigFloat 1.4 s; Math::BigInt 1.3 s; Perl::Tidy 1.0 s |
| #6740 `_sited_record` | 7 | 2 | 0 | lib/Errno.pm 1.8 s, lib/Fcntl.pm 1.1 s, Perl::Tidy::Formatter 0.38 s, lib/Socket.pm 0.35 s, Archive::Tar::Constant 0.24 s |
| #6742 PExpr's reduction loop | 1 | 1 | 0 | Regexp::Common::zip 4.0 s; next perl-tests/concat.t 0.08 s |
| #6743 `_postderef_qq_active_for` | 7 | 0 | 0 | perl-tests/signatures.t ~0.75 s, B/Deparse.pm ~0.5 s |
| #6743 the eval-site walk | 1 | 1 | 0 | perl-tests/signatures.t 1.4 s; outside perl's tests 0.01 s |

At p95 every finding costs under 0.1 s: the parser's super-linear cost is a
TAIL -- the largest real files, where it is the whole transpile (Formatter)
or a third of it (Deparse).  Two linear axes have tails of their own: the
largest list literal is 60,001 elements (Data::Password::zxcvbn's German
dictionary; `list-literal` is linear at about 0.37 ms an element: about 22 s
predicted) and the largest string 22,180 characters (CPAN::FirstTime).

## 4. Part 1: the parser (s552p, #6588)

**Scope**: PPI as PCL uses it, `Pl/Parser.pm`, `Pl/PExpr*`, `Pl/InterpScan.pm`,
`Pl/Stmt.pm`, `Pl/Binder.pm` and the scope machinery of `Pl/Parser2.pm`'s
passes, `Pl/PPIBugs.pm`, the module-facts readers (`Pl/Environment.pm`,
`Pl/ProtoCache.pm`), `Pl/AskPerl.pm`; owner doc `docs/parser-review-s525.md`.
A cell whose time is in the statement lowering, the emitter or SBCL is NAMED
here for Part 2 (s552q) and left.

### 4.1 The map

77 source-shape axes, phases P / T / C, sampled at the largest size that ran
(2026-12-19, a shared box: the CPU times carry its load; the exponents are what
counts).  72 axes ran first; the 23 whose generator started a counter at a
literal were RE-TAKEN with the counter starting at `@ARGV` (#6593: SBCL's
type derivation on a literal-started raw lexical, the reviewing session's
reduction), and five were added with the re-take: `counter-literal` (that
shape, on purpose), `sub-ifs`, `subs-bodies`, `same-name-loops`,
`methods-self`.  Every
C cell that ran compared its answer with perl: **no WRONG answer**.  Owner:
`p` = this part, `q` = Part 2, `#N` = a task.  T = `pl2cl` CPU s, k_t; MB,
k_m; Ct / Cf shown when flagged.

| axis | N / 2N / 4N | the cells | owner |
|---|---|---|---|
| `stmts-print` | 500/1000/2000 | T 0.90/2.03/5.54 s k1.41, 77/137/361 MB k1.81 | q #6720 + p pdq |
| `stmts-our` | 500/1000/2000 | T 0.87/1.77/4.37 s k1.27, 77/128/312 MB k1.68 | q (_lower_decl_stmt_kinds) |
| `stmts-assign` | 500/1000/2000 | T 1.20/2.42/5.54 s k1.21, 78/138/362 MB k1.79 | q #6720 |
| `stmts-sub` | 500/1000/2000 | T 1.25/2.38/5.79 s k1.21, 79/140/366 MB k1.78; Ct 0.69/2.11/5.76 s k1.54, 165/251/571 MB k1.02; Cf 0.71/2.02/5.86 s k1.53, 193/282/787 MB k1.15 | q #6720 / C q |
| `stmts-loop` | 500/1000/2000 | T 1.38/2.82/FAIL(255) s k1.16*, 80/143/372 MB k1.69* | q (C, 64k gate) |
| `stmts-hash` | 500/1000/2000 | T 1.16/2.40/5.74 s k1.23, 80/142/370 MB k1.76; Ct 0.02/0.06/0.67 s k2.57, 48/61/89 MB k1.01; Cf 0.03/0.08/0.17 s k1.47, 65/103/94 MB k0.55 | q #6720 |
| `stmts-if` | 400/800/1600 | T 1.80/3.95/12.89 s k1.50, 77/130/314 MB k1.69; Cf 0.21/0.68/3.00 s k1.95, 130/217/101 MB k-0.28 | q #6720 |
| `stmts-one-line` | 500/1000/2000 | T 1.17/2.19/5.41 s k1.22, 78/138/362 MB k1.80 | q #6720 |
| `stmt-modifiers` | 400/800/1600 | T 1.16/2.50/5.67 s k1.26, 72/113/263 MB k1.69 | q (inline cliff) |
| `for-modifiers` | 300/600/1200 | T 1.97/3.60/8.96 s k1.16, 72/106/222 MB k1.54; Ct 5.50/26.97/- s k2.30*, 333/969/- MB k1.65*; Cf 5.46/HEAP/- s k-, 405/1027/- MB k- | q (C heap) |
| `my-decls` | 500/1000/2000 | T 3.49/CAP/- s k-, 638/3064/- MB k- | q CLForm |
| `my-decls-sub` | 500/1000/2000 | T 5.18/CAP/- s k-, 641/3061/- MB k- | q CLForm |
| `locals` | 300/600/1200 | T 2.18/7.16/CAP s k1.78*, 235/1164/3059 MB k2.60*; Ct HEAP/-/- s k-, 1025/-/- MB k-; Cf HEAP/-/- s k-, 1025/-/- MB k- | q CLForm |
| `use-constant` | 300/600/1200 | T 16.84/73.55/PRED(321s) s k2.14*, 65/84/0 MB k1.33* | p #6740 |
| `begin-blocks` | 200/400/800 | T 0.83/1.39/2.90 s k1.00, 60/71/103 MB k1.37 | - |
| `subs` | 300/600/1200 | T 1.43/3.21/10.12 s k1.48, 62/71/91 MB k0.99 | p pkg-walk |
| `subs-called` | 300/600/1200 | T 1.93/4.79/FAIL(255) s k1.41*, 73/106/196 MB k1.33* | q (64k gate) |
| `packages` | 300/600/1200 | T 2.62/5.20/15.21 s k1.30, 65/78/104 MB k1.01; Ct 3.03/7.88/18.70 s k1.32, 103/127/176 MB k0.53 | p pkg-walk / C q |
| `proto-subs` | 300/600/1200 | T 2.42/5.63/15.25 s k1.38, 76/112/216 MB k1.37 | q (C mem) |
| `proto-calls` | 400/800/1600 | T 1.62/3.00/6.34 s k1.06, 73/114/264 MB k1.68 | - |
| `lexical-subs` | 200/400/800 | T 1.64/4.44/14.02 s k1.60, 60/67/82 MB k1.00 | p pkg-walk (_rename_lexical_subs) |
| `use-same` | 300/600/1200 | T 2.42/7.59/26.64 s k1.77, 76/135/357 MB k1.82 | p pkg-walk (_package_of_element) |
| `use-modules` | 20/40/80 | T 0.37/0.56/0.89 s k1.04, 55/57/62 MB k0.76 | - (cold facts, linear) |
| `require-modules` | 20/40/80 | T 0.36/0.49/0.78 s k0.96, 55/57/62 MB k0.78 | - (linear) |
| `nest-if` | 50/100/200 | T 0.36/0.55/1.34 s k1.46, 60/83/229 MB k2.24; Ct 0.03/0.07/0.19 s k1.59, 43/49/64 MB k0.94; Cf 0.03/0.06/0.20 s k1.62, 54/67/106 MB k1.13 | q CLForm |
| `nest-for` | 40/80/160 | T 0.37/0.64/1.67 s k1.59, 56/65/103 MB k1.88; Ct 0.12/1.65/38.86 s k4.21, 52/73/95 MB k0.92; Cf 0.12/1.49/30.15 s k4.07, 74/90/146 MB k0.83 | q (C k4) |
| `nest-block` | 50/100/200 | T 0.57/1.61/7.17 s k2.14, 95/287/1580 MB k2.57; Ct 0.05/0.12/0.44 s k1.78, 45/57/90 MB k1.22 | q CLForm |
| `nest-anon-sub` | 30/60/120 | T 0.99/4.40/34.67 s k2.67, 95/278/1562 MB k2.57; Ct 0.08/0.21/0.64 s k1.53, 56/84/120 MB k1.02; Cf 0.07/0.21/0.71 s k1.74, 81/92/206 MB k1.02 | q VarAnnotator |
| `nest-closure-vars` | 30/60/120 | T 3.49/25.90/PRED(192s) s k2.94*, 168/780/0 MB k2.65*; Ct 0.10/0.31/- s k1.62*, 64/106/- MB k1.31*; Cf 0.12/0.28/- s k1.31*, 98/126/- MB k0.56* | q VarAnnotator/CLForm |
| `elsif-chain` | 200/400/800 | P 0.71/4.07/16.68 s k2.30; T 3.07/8.55/CAP s k1.52*, 154/651/3063 MB k2.56* | p PPI _continues + q CLForm |
| `ternary-chain` | 100/200/400 | T 0.80/1.98/7.25 s k1.71, 65/108/365 MB k2.30; Ct 0.24/0.75/3.86 s k2.02, 67/131/191 MB k1.14; Cf 0.24/0.73/3.98 s k2.04, 104/162/236 MB k0.81 | q CLForm / C |
| `expr-plus-const` | 300/600/1200 | T 1.40/4.52/CAP s k1.80*, 119/435/2523 MB k2.51*; Ct 0.09/0.32/- s k1.94*, 48/67/- MB k1.28*; Cf 0.08/0.28/- s k1.82*, 65/100/- MB k1.29* | p PExpr loop + q CLForm |
| `expr-plus-var` | 300/600/1200 | T 1.24/5.15/CAP s k2.19*, 120/436/2519 MB k2.50*; Ct 0.09/0.30/- s k1.75*, 48/66/- MB k1.29*; Cf 0.09/0.29/- s k1.79*, 64/100/- MB k1.33* | p PExpr loop + q CLForm |
| `expr-concat` | 300/600/1200 | T 1.10/3.51/CAP s k1.81*, 120/437/2517 MB k2.50*; Ct 0.12/0.45/- s k1.90*, 68/103/- MB k1.07*; Cf 0.12/0.42/- s k1.90*, 97/153/- MB k0.99* | p PExpr loop + q CLForm |
| `expr-and` | 300/600/1200 | T 1.33/3.92/CAP s k1.67*, 121/440/2517 MB k2.48*; Ct 0.54/2.07/- s k1.95*, 79/165/- MB k1.55*; Cf 0.50/2.20/- s k2.15*, 92/235/- MB k1.91* | p PExpr loop + q CLForm |
| `paren-depth` | 100/200/400 | T 0.40/0.62/1.41 s k1.33, 66/95/236 MB k1.85; Ct 0.04/0.09/0.29 s k1.73, 45/59/104 MB k1.38; Cf 0.03/0.09/0.22 s k1.55, 60/96/117 MB k1.00 | q CLForm |
| `list-literal` | 1000/2000/4000 | T 0.61/0.99/1.73 s k0.88, 57/61/70 MB k1.03 | - |
| `qw-words` | 1000/2000/4000 | T 0.29/0.34/0.39 s k0.37, 54/56/63 MB k1.18; Cf 0.04/0.11/0.34 s k1.62, 50/59/47 MB k-0.31 | - |
| `hash-literal` | 500/1000/2000 | T 0.64/1.07/1.96 s k0.93, 57/62/74 MB k1.06 | - |
| `nested-aref` | 100/200/400 | T 0.38/0.72/2.50 s k1.65, 71/140/604 MB k2.43 | q CLForm |
| `nested-href` | 100/200/400 | T 0.47/0.94/3.42 s k1.66, 76/173/819 MB k2.50 | q CLForm |
| `assign-targets` | 300/600/1200 | T 0.40/0.56/0.90 s k0.77, 56/59/66 MB k0.98; Ct 2.57/15.50/PRED(189s) s k2.59*, 292/928/0 MB k1.79*; Cf 2.66/15.92/PRED(189s) s k2.59*, 300/928/0 MB k1.77* | q (C: N boxes in one p-let) |
| `call-args` | 500/1000/2000 | T 0.47/0.66/1.08 s k0.76, 55/57/62 MB k0.91 | - |
| `method-chain` | 200/400/800 | T 0.77/3.08/CAP s k2.22*, 155/820/2852 MB k2.91*; Cf 0.05/0.13/- s k1.36*, 66/80/- MB k0.61* | q CLForm |
| `subscript-chain` | 200/400/800 | T 0.94/3.50/CAP s k2.07*, 169/754/2841 MB k2.59* | q CLForm |
| `aref-chain` | 200/400/800 | T 0.93/3.52/CAP s k2.10*, 170/686/2837 MB k2.42* | q CLForm |
| `map-chain` | 100/200/400 | T 0.87/2.12/6.96 s k1.61, 77/150/564 MB k2.18; Ct 0.06/0.23/0.66 s k1.82, 59/132/283 MB k1.69; Cf 0.06/0.10/0.27 s k1.10, 80/135/287 MB k1.33 | q CLForm |
| `grep-sort-chain` | 100/200/400 | T 0.82/2.07/7.65 s k1.73, 77/150/565 MB k2.19 | q CLForm |
| `str-single` | 20000/40000/80000 | T 0.28/0.32/0.40 s k0.45, 59/66/82 MB k1.10 | - |
| `str-double` | 20000/40000/80000 | T 0.30/0.33/0.45 s k0.48, 60/67/82 MB k1.00 | - |
| `str-interp` | 300/600/1200 | T 0.29/0.31/0.40 s k0.40, 54/55/58 MB k0.92 | - |
| `str-interp-block` | 100/200/400 | T 0.35/0.46/0.68 s k0.68, 54/55/58 MB k0.93; Ct 0.02/0.04/0.10 s k1.43, 42/49/66 MB k1.05; Cf 0.02/0.04/0.14 s k1.49, 53/66/105 MB k1.17 | - |
| `str-escapes` | 3000/6000/12000 | T 0.26/0.27/0.36 s k0.44, 53/55/57 MB k0.93 | - |
| `strs-interp` | 400/800/1600 | T 1.22/2.66/8.55 s k1.48, 72/113/262 MB k1.69; Ct 0.04/0.11/2.37 s k2.96, 50/63/94 MB k1.00; Cf 0.12/0.21/2.06 s k2.11, 90/94/102 MB k0.15 | p pdq + q C |
| `heredoc-lines` | 3000/6000/12000 | T 0.75/FAIL(255)/- s k-, 73/78/- MB k- | q (64k gate) |
| `heredocs` | 200/400/800 | T 0.69/1.31/2.76 s k1.13, 60/72/113 MB k1.51; Ct 0.02/0.04/0.10 s k1.51, 42/48/60 MB k0.92; Cf 0.02/0.04/0.12 s k1.33, 54/66/107 MB k1.17 | - |
| `regex-chars` | 5000/10000/20000 | T 0.26/0.28/0.32 s k0.29, 53/54/55 MB k0.71 | - |
| `regex-alts` | 300/600/1200 | T 0.25/0.26/0.26 s k0.06, 53/53/53 MB kflat | - |
| `regex-groups` | 200/400/800 | T 0.25/0.26/0.26 s k0.06, 53/53/53 MB kflat | - |
| `regex-literals` | 300/600/1200 | T 1.16/2.27/5.88 s k1.29, 68/94/183 MB k1.53; Ct 3.93/HEAP/- s k-, 545/928/- MB k-; Cf 4.10/HEAP/- s k-, 584/928/- MB k- | q (C heap) |
| `subst-literals` | 300/600/1200 | T 2.43/5.24/12.13 s k1.21, 93/182/511 MB k1.74 | q (C cliff) |
| `tr-ops` | 300/600/1200 | T 1.27/2.36/5.43 s k1.15, 67/94/184 MB k1.56; Ct 1.48/HEAP/- s k-, 264/752/- MB k-; Cf 1.58/HEAP/- s k-, 271/752/- MB k- | q (C heap) |
| `closures-count` | 200/400/800 | T 3.47/FAIL(255)/- s k-, 380/1593/- MB k- | q (64k gate, CLForm) |
| `closure-captures` | 200/400/800 | T 1.64/6.39/CAP s k2.06*, 233/1150/2656 MB k2.61* | q CLForm |
| `file-lexicals-subs` | 200/400/800 | T 12.57/93.27/PRED(692s) s k2.91*, 67/87/0 MB k1.18* | p #6741 |
| `labels` | 200/400/800 | T 1.88/5.34/19.05 s k1.75, 65/84/140 MB k1.36; Ct HEAP/-/- s k-, 1014/-/- MB k-; Cf HEAP/-/- s k-, 1014/-/- MB k- | q #6720 (_goto_labels) + C heap |
| `gotos` | 200/400/800 | T 1.90/FAIL(255)/- s k-, 78/138/- MB k- | q (64k gate) |
| `string-evals` | 50/100/200 | T 0.35/0.45/0.75 s k0.97, 54/55/60 MB k1.10; Cf 0.06/0.13/0.46 s k1.58, 93/97/172 MB k0.66 | - |
| `eval-blocks` | 100/200/400 | T 0.62/1.06/1.98 s k1.06, 56/60/74 MB k1.30 | - |
| `comments` | 5000/10000/20000 | T 0.53/0.83/1.52 s k0.91, 57/63/73 MB k1.00 | - |
| `pod` | 5000/10000/20000 | T 0.34/0.38/0.54 s k0.50, 54/56/61 MB k1.09 | - |
| `data-lines` | 5000/10000/20000 | T 0.35/0.45/0.68 s k0.68, 61/70/89 MB k1.01 | - |
| `counter-literal` | 50/100/200 | T 0.31/0.39/0.55 s k0.88, 53/55/59 MB k1.15; Ct 0.18/1.22/11.17 s k3.02, 62/99/195 MB k1.29; Cf 0.18/1.14/9.01 s k2.86, 91/109/247 MB k1.01 | #6593 |
| `sub-ifs` | 250/500/1000 | T 2.75/5.83/13.31 s k1.18, 76/109/201 MB k1.33 | q (policy cliff) |
| `subs-bodies` | 50/100/200 | T 3.38/6.33/15.86 s k1.15, 77/100/149 MB k0.99; Cf 3.04/7.18/HEAP s k1.24*, 416/760/1043 MB k0.94* | q (fasl build heap) |
| `same-name-loops` | 300/600/1200 | T 1.92/3.97/9.63 s k1.23, 72/107/224 MB k1.53 | - |
| `methods-self` | 200/400/800 | T 1.61/3.15/7.74 s k1.21, 65/77/101 MB k0.97 | - |

### 4.2 The findings, ranked by seconds at the real maximum

**F1 -- #6741: the file-lexical promotion is CUBIC.**  Axis `file-lexicals-subs`
(N file-level `my $vI`, each read by a named sub after it): T 12.6 / 93.3 s at
200 / 400, k_t 2.91, PRED 692 s at 800; memory flat.  Real: **Perl::Tidy::Formatter
98 s predicted -- its transpile TIMES OUT at 120 s** (confined, sampled: 55 % of
the first 105 s here; the sampling never reached the lowering), B/Deparse.pm
8.3-9.2 s of 29-31 s, Perl::Tidy::Tokenizer 6.5 s; p95 0.01-0.07 s.
*Sampled*: `_rename_captured_file_lexicals` -> `_promote_captured` 96 %,
leaf `_elem_within` 46 %, `PPI::Element::__equals` 15 %, `PPI::Element::parent`
10 %.  *Read*: `_rename_captured_file_lexicals` calls `_promote_captured` for
EVERY `my` name the unit's `_scan_lex_facts` finds -- at any depth, the `my`s
of every sub body too -- and `_promote_captured` computes "the subs after the
decl" BEFORE it asks whether any sub captures the name: for each named sub of
the unit, `grep { $sub == $_ || _elem_within($sub, $_) } @post` over every
statement after the decl in its block, each test a parent walk to the root
through PPI's overloaded `==`.  Cost = (named subs) x SUM over `my` names of
(statements after it) x (depth).  *Fix* (~25 lines, verdicts identical): an
index built once per call -- per sub, one ancestor walk recording under each
ancestor the child that contains it; per extent, a position map -- so "the
subs after the decl" is a lookup of the subs recorded under the extent with a
position past the decl's, in the original order.  The argument that the list
is the same, and the proof a fix batch runs (`PromoDump.pm`: every
promotion's predicate output and verdict, base vs tree, over the corpus,
`lib/`, perl-tests and perl's `t/`; name resolution, so the sweep too), are
in the task.  Taken as the first member of the scaling fix batch.

**F2 -- #6742: PExpr reduces an operator run in O(N^2).**  Axes `expr-plus-var`,
`expr-plus-const`, `expr-concat`, `expr-and`: T 1.1-1.4 / 3.5-5.2 s / CAP (3 GB)
at 300 / 600 / 1200, k_t 1.7-2.2 (the memory, k_m 2.5, is the emitter's: Part 2).
Real: **Regexp::Common::zip, 735 `.` concatenations in one hash value: T 10.5 s,
4.0 s in `Pl::PExpr::parse`** (op_info, is_token_operator the leaves), 3.7 s in
`CLForm::to_string`; the next file 0.08 s.  *Read*: `PExpr.pm` "Loop, replacing
highest precedence 'op'" rescans the whole term list, calling `op_info` per
term, once per reduction.  *Fix*: (a) memoize op_info / the operator name per
term for the duration of one loop (~15 lines; the same selection at every
round, proof = the PExpr tree dumped for every expression, base vs tree);
(b) precedence climbing only if (a) is not enough.  Rare by size.

**F3 -- #6740: N `use constant` lines are O(N^2) Data::Dumper calls.**  Axis
`use-constant`: T 16.8 / 73.6 s at 300 / 600, k 2.14.  Real: lib/Errno.pm 1.8 s
of 2.4-2.6 s (75 %; 4.4 s on a busier box), lib/Fcntl.pm 1.1 s; 7 files over
0.1 s.  *Read*: `Pl::Environment::_sited_record` keeps every re-merged stash
fact and compares each new one with all of them through `_proto_shape_key`
(a Dumper).  *Fix*: the shape key memoized with the fact (provably the same
answers; the task holds the argument and `ChainDump.pm`).  Taken.

**F4 -- #6743: "what is in effect here" has seven walk-back readers.**  Axes
`use-same` (`use strict; use warnings;` x N: 26.6 s at 1200, k 1.77,
`_package_of_element` 75 %), `subs` (k 1.48, `_effective_pkg` 54 %),
`lexical-subs` (k 1.60), `stmts-print` (31 % `_postderef_qq_active_for`).
Real: perl-tests/signatures.t 2.7 s together (the eval-site walk 1.4 s,
`Binder::_pkg_at` 0.55 s, postderef 0.75 s), B/Deparse.pm ~1.1 s, lib/POSIX.pm
0.3 s.  *Read*: four package walkers (`Parser2::_effective_pkg`,
`_package_of_element`, `_pkg_stmt_in_effect_at` and its two wrappers,
`Binder::_pkg_at`), PPI's `presumed_features` at every string eval, and
`_postderef_qq_active_for` per interpolating string each walk up from the
site scanning every PRECEDING sibling at every level.  *Fix*: (A) one
per-parent index of the deciding children (package statements, includes),
validated like PPI's own position cache -- every reader keeps its predicate
and order and stops at the same statement; (B) then the regions machinery
(`Parser.pm` `*_regions_of` / `*_at`) gains package regions and postderef_qq
for the readers that have a location.  Proof: `SiteAnswers.pm` (every
answer of the seven, base vs tree) + the sweep.

**F5 -- #6744: a dead line in PPI's lexer stringifies statements.**  Axis
`elsif-chain`: **P** 0.71 / 4.07 / 16.68 s at 200 / 400 / 800, k 2.30 (81 % of
PPI's time).  *Read*: `vendor/PPI/lib/PPI/Lexer.pm:799-800`
`return 1 if ref $Statement !~ /\b(?:Scheduled|Sub|Compound|Given|When|Package)$/;`
parses as `ref(!($Statement =~ /.../))` -- the regex runs on the statement
STRINGIFIED (PPI overloads `""` to the content) and the line never returns:
O(arms x chain text) per chain; upstream since 2014.  Deleting the dead line
gives md5-identical token streams and node classes over the 2,956 files, PPI
CPU 76.0 -> 69.7 s over them (-8 %), at most 0.45-0.65 s on one file
(Perl::Tidy::Formatter: 4.79 -> 4.34 s).  Rule 13's
route (the `pcl` branch, two commits, a `docs/ppi-upstream-bugs.md` section,
a `docs/ppi-bug-report.t` row).

**Named for Part 2 and left** (the C-phase and emission cells, each with the
smallest N at the cap, the phase and the emitted text's shape, were sent to
s552q with the map): #6720 (`_blk_tail` / `_goto_labels` /
`Stmt::lowered_statements`: the T time of every long block -- 12-23 % of the
large real files' transpile, 3.8 s on B/Deparse.pm); the emitter's text grows
as N^2 in every chain axis (a nesting level is an indented line: `my-decls`
500 = 1.3 MB at depth 503, T CAP at 1000; `nest-block` 200 = 2.4 MB at depth
805); `VarAnnotator::_tw_region_facts` (`nest-anon-sub` k 2.67); the cliff
just under the 20,000-char inlining cap (`stmt-modifiers` 400: 3.7 s, 800: 0.8 s)
and under the 64,000-char policy cap (`sub-ifs` 250: 7.1 s / 918 MB, 500:
1.1 s); SBCL heap at 26 k chars (`labels` 200); `nest-for` C k 4.2;
`assign-targets` C k 2.6; the fasl build's memory growing per sub
(`subs-bodies` HEAP at 200 while the text load stays at 150 MB); the
64,000-char refusal of plain programs (`gotos` 400, `closures-count` 400,
`stmts-loop` 2000).  #6593 itself (`counter-literal`, C k 3.0).

### 4.3 The FINE axes (linear or flat; one line each)

- **Strings**: `str-single`, `str-double`, `str-escapes` (80,000 / 12,000 characters, T k 0.4-0.5); `str-interp` (1,200 interpolated variables in one string, k 0.4); `str-interp-block` (T k 0.7).
- **Regex text**: `regex-chars` (20,000 characters, k 0.3), `regex-alts` (1,200 alternatives, flat), `regex-groups` (800 groups, flat).
- **List and hash literals**: `list-literal` (4,000 elements, k 0.9: 0.37 ms an element), `qw-words` (k 0.4), `hash-literal` (k 0.9), `call-args` (k 0.8).
- **Heredocs**: `heredocs` (800, T k 1.13); `heredoc-lines` linear up to the 64,000-char refusal (Part 2).
- **Comments, POD, DATA**: `comments`, `pod`, `data-lines` (20,000 lines each, k 0.5-0.9).
- **`use` / `require` of DIFFERENT modules**: `use-modules`, `require-modules` (80 modules, T k 1.0; Ct about 0.33 s per module on a cold cache, linear).
- **Evals**: `string-evals` (200, T k 0.97), `eval-blocks` (400, k 1.06).
- **Subs and calls at moderate size**: `begin-blocks` (k 1.0), `proto-calls` (k 1.06), `methods-self` (800 methods with `my $self = shift`, k 1.21, memory flat), `same-name-loops` (1,200 `for my $i`, k 1.23 -- the binder's per-name scan is not a cost at this size), `subs-bodies` (T k 1.15).
- **Statements of one block below the #6720 share**: `stmts-our` (k 1.27), `stmts-one-line` (k 1.22), `stmt-modifiers` (k 1.26), `for-modifiers` (k 1.16), `sub-ifs` (k 1.18), `regex-literals`, `subst-literals`, `tr-ops` (T k 1.15-1.29) -- their T memory k 1.5-1.8 is #6720's.

### 4.4 The instrument's limits, as found

- **A literal-started counter measures #6593, not the axis.**  A generator
  whose body is `my $s = 0; $s += I;` x N times SBCL's type derivation; every
  generator now starts at `@ARGV` and adds different values, and ONE axis
  (`counter-literal`) keeps the shape on purpose.  A new axis must do the same.
- **The C phase of a REAL file is not run**: `--file` is P and T only (a
  module's C phase is loading it, which needs its dependencies and runs its
  code); the C cost of large real modules (B/Deparse.pm's 531 subs, the
  `subs-bodies` heap) is open for Part 2.
- **Nothing past the 120 s cap**: a cell that times out is a data point, not a
  number.  Perl::Tidy::Formatter's T is "more than 120 s"; what comes after
  F1 there is unknown until F1 is fixed.  A sampler killed by the timeout
  writes nothing: the sampled Formatter run used a copy of the sampler with an
  `alarm 105` that exits through END.
- **CPAN files only under `tools/pcl-confined`**, which keeps a whitelist of
  the environment (`SAMPLER_OUT` does not pass) and a read-only file system
  except its `--work` directory: the sampled runs wrote `sampler.txt` into the
  work directory.  `--file` on a CPAN file is therefore not the tool's job;
  the recipe is `probe.sh tools/pcl-confined --work DIR --show SAMPLER_DIR
  perl -I<tree> -I<sampler dir> -MPCLScalingSampler <tree>/pl2cl FILE`.
- **The sampler's 400-frame cap** undercounts the OUTER frames' inclusive
  shares in a deep recursion (the leaf shares are exact).
- **A shared box**: CPU time carries the load (lib/Errno.pm read 4.4 s at one
  hour and 2.4 s at another, the same 75 % share).  Exponents and shares are
  stable; absolute seconds are within about 2x.
- **The population measures price ONE finding each** and were calibrated on
  its axis; `promo_work` was wrong in its first form (file-level `my` only --
  it missed the sub bodies and under-priced Formatter by 1,000x) and was
  corrected by reading the function again: a measure is right only when it
  counts what the code walks.

### 4.5 What could not be measured

Formats (`ns-format-write`); the R phase as its own timing (the map took
P, T, C; Ct includes the text run, and every R answer was compared with
perl); the C phase of real files (above); Perl::Tidy::Formatter's full
transpile (above).

### 4.6 The real files (T under the sampler)

| file | set | P s | T s | the parser's super-linear shares of T |
|---|---|---|---|---|
| Perl/Tidy/Formatter.pm (48,605 lines) | CPAN-D | 5.0 | TIMEOUT (120) | #6741 55 % of the first 105 s |
| B/Deparse.pm | perl lib | 0.9 | 29.2-30.7 | #6741 27-30 %; #6720 12 % (q); #6743 ~4 % |
| Text/CSV_PP.pm | CPAN-D | 0.6 | 12.8 | #6720 22 % (q); #6741 11 % |
| Regexp/Common/zip.pm | CPAN-D | -- | 10.5 | #6742 38 %; CLForm 35 % (q) |
| perl-tests/signatures.t | corpus | 0.25 | 8.1-8.5 | #6743 ~33 %; #6720 23 % (q); #6741 6 % |
| lib/POSIX.pm | lib | 0.2 | 5.1-5.2 | #6741 11-14 %; #6743 ~6 % |
| Unicode/UCD.pm | perl lib | 0.3 | 5.2-5.4 | #6720 23 % (q); #6741 11 % |
| CPAN/FirstTime.pm | perl lib | 0.2 | 12.8 CPU (3.9 in perl itself) | the cold facts of its 30 modules (children, linear) |
| lib/Errno.pm | lib | 0.05 | 2.4-2.6 | #6740 75 % |

## 5. Part 2: the code generator (s552q, #6589)

**Scope**: the statement lowering (`Pl/Parser2.pm` `_lower_block` /
`_lower_block_1` / `_blk_*`, `_lower_compound`, the size gates),
`Pl/VarAnnotator.pm`, `Pl/CLForm.pm`, `Pl/ExprToCL.pm`, `Pl/Passes.pm`, the
`pl2cl` assembly, and **phase C**: what SBCL pays to compile and load what
they emit.  Owner doc `docs/codegen-review-s526.md`.  Known going in and not
re-reviewed: #6720 (`_blk_tail`'s recursion, s552f: Part 1 measured it at
12-23 % of the large real files' T) and #6593 (SBCL on a literal-started raw
counter, s552g); F5 below adds SBCL facts for #6593.

**The instrument's code-generator views** (added by this part):
- `--split`: T's CPU and peak-RSS rise charged, exclusive, to the `pl2cl`
  phase that spent them -- ppi, binder, rename, analyze (VarAnnotator), lower,
  exprparse, exprcl, passes, print (`CLForm::to_string`), gate, assemble,
  other -- through a sampler module (`PCLScalingSplit`) that wraps each
  phase's entry points.
- `--emit`: the emitted text's bytes, its bytes without indentation, its
  paren depth, its top-level forms, its largest form, its longest line.
- Axes: the `-our` twins `stmts-assign-our`, `regex-literals-our`,
  `labels-our`, `for-modifiers-our` (the same statements with the counter
  declared `our`: N top-level forms where the `my` version makes ONE), and
  `fh-lexicals`, `states`, `ours-sub`, `locals-file`.

Throw-away probes outside the tool (`scratch/s552q/` of the review's
worktree): `formsplit.lisp` (one emitted form compiled whole vs one lambda per
statement), `chunk.lisp` (F1's options, compiled and run), `lift.lisp` (F1's
option C' written out for real: chunks as top-level functions, compiled, run,
output compared; `MODE=count` over the population), `cfroom.lisp` /
`cfwho.lisp` / `cfreal.lisp` / `cfdrop.lisp` (F2: compile-file probed after
every form), `dxrepro/` (F2 in plain SBCL), `sprof*.lisp` (sb-sprof of SBCL's
compile), `tapcmp.sh` (lifted vs emitted TAP, the sweep's way), `hole.sh` /
`runcost.sh` / `rawcount.lisp` (5.3 choice 3).  All on SBCL 2.6.0 unless
marked; 2.5.2 is a core built in the install-matrix container.

### 5.1 The map

The cells Part 1 named for this part, re-taken with `--split --emit` (T) or
read from Part 1's map (C), and the code generator's own axes.

| axis | sizes | what grows | finding |
|---|---|---|---|
| `my-decls` | 100/200/400 | print 0.03/0.17/0.91 s, rise 6/43/306 MB (k_m 2.80); 840 KB of text at 400, 96 % of it indentation; CAP at 1000 | F3 #213 |
| `locals`, `locals-file`, `fh-lexicals` | 100/200/400 | print (fh-lexicals 739 MB at 200, CAP at 400); `locals-file` 200 refused (a 78,316-char form) | F3, F6 |
| `method-chain` | 100/200/400 | print 0.06/0.29/1.95 s, rise 17/109/790 MB (k_m 2.78); depth 803; 17 KB without indentation (k 0.69) | F3 |
| `subscript-chain`, `nested-href`, `aref-chain` | 100/200/400 | print k_t 2.4-2.5, k_m 2.8; depth 2N | F3 |
| `elsif-chain` | 100/200/400 | print 1.29 s / 545 MB at 400 (k_m 2.72); its P is Part 1's #6744 | F3 |
| `nest-block` | 25/50/100 | print k_m 2.70 (240 MB at 100), lower k 1.9 (0.28 s) | F3 |
| `ternary-chain`, `map-chain`, `expr-plus-var` | 100-600 | exprparse k 1.8-1.9 (Part 1's #6742), print k_m 2.5-2.7 | #6742 + F3 |
| `closures-count` | 100/200/300 | print k 2.2; 300 refused (the 64k gate) | F3, F6 |
| `nest-closure-vars` | 15/30/60 | **analyze 0.28/1.99/17.69 s, k 2.99**; print 699 MB at 60 | F4 #6761 + F3 |
| `nest-anon-sub` | 15/30/60 | analyze 0.06/0.20/1.63 s, k 2.38 | F4 |
| `stmts-our` | 250/500/1000 | lower 0.08/0.23/0.60 s k 1.45, rise 35 MB at 1000 | fine (5.5) |
| `regex-literals` vs `-our` | 150/300/600 | Cf 2.30/4.05/HEAP vs 0.41/0.86/1.49 s | F1 #6760 |
| `for-modifiers` vs `-our` | 150/300/600 | Ct 1.95/5.93/32.37 s, 969 MB vs 0.32/0.58/1.06 s | F1 |
| `labels` vs `-our` | 50/100/200 | Cf 0.45/HEAP vs 0.07/0.12/0.23 s | F1 |
| `stmts-assign` vs `-our` | 250/500/1000 | Ct 0.84 vs 0.87 s at 1000: no difference | F1 (the control) |
| `tr-ops`, `subst-literals` | 300/600 | Ct HEAP at 600 (Part 1's map) | F1 |
| `strs-interp` | 400/800/1600 | Ct 0.04/0.11/2.37 s (k 2.96): N `$s .= "v$xI"` after a `my` | F1 |
| `stmt-modifiers` | 400/800/1600 | Ct 3.86/0.63/1.26 s: the cliff under the 20,000-char inlining cap | F1, F6 |
| `sub-ifs` | 250/500/1000 | Ct 6.08 s / 745 MB at 250, 1.01 s at 500: the cliff under the 64,000-char policy cap | F1, F6 |
| `assign-targets` | 300/600/1200 | Ct 2.57/15.50 s (k 2.59): N raw bindings in one `p-let` | F1 (a); rare (5.5) |
| `nest-for` | 40/80/160 | Ct 0.12/1.65/38.86 s (k 4.2): N nested loops, one function | F1 (a); rare (5.5) |
| `subs-bodies` | 50/100/200 | Cf 3.04/7.18/HEAP s, 416/760/1043 MB, while the text load stays at 150 MB | **F2 #6762** |
| `counter-literal` | 100/200/400/478/800 | Ct k 3.0 (Part 1); the compile of the one form 1.43/12.4/98.2/TIMEOUT/0.14 s (478: the last size under the 20,000-char cap) | F5 (#6593) |
| `gotos` | 200/400 | 400 refused: 15.7k of source emits a 65,435-char form | F1 (second face), F6 |
| `stmts-loop`, `subs-called`, `proto-subs`, `heredoc-lines` | 2000/1200/1200/6000 | refused by the 64k gate | F6 |

Every C cell that ran gave perl's answer: no WRONG.

### 5.2 The findings, ranked by seconds at the real maximum

**F1 -- #6760: the statements after a file-level `my` are ONE SBCL function,
and SBCL compiles it superlinearly.**

*The shape.*  `my $x` lowers to `(p-let (($x ...)) REST-OF-THE-BLOCK)`, so at
file level everything after the first `my` is one top-level form: one SBCL
function.  The `-our` twins are the same statements as N forms:

| axis | one form | N forms |
|---|---|---|
| regex-literals 300 / 600 | Cf 4.05 s / 581 MB; HEAP | 0.86 / 1.49 s, 100 MB |
| for-modifiers 300 / 600 | Ct 5.93 s / 333 MB; 32.4 s / 969 MB (Cf HEAP) | 0.58 / 1.06 s |
| labels 50 / 100 | Cf 0.45 s / 242 MB; HEAP | 0.07 / 0.12 s |
| stmts-assign 1000 | 0.84 s | 0.87 s |

SBCL 2.5.2 the same: regex-literals 300 3.82 s / 350 MB whole vs 0.51 s / 33 MB split.

*What a user sees* (the reviewing session's `fm600.pl`, run through `./pcl`
as a user runs it: `my @a = (1, 2, 3); my $s = @ARGV;`, 600 x
`$s += $_ for @a;`, a print): silent for 316 s, then the right `sum 3600`,
then EXIT STATUS 1 with no message at a peak RSS of 1,064 MB -- the exit build
(compile-file of the same form, in the heap the text load left) dies
fatally after its stderr is closed.  Run 2 is identical: no fasl was
written, so every run pays.  Perl prints at once.  (The status-1 half is
batch s552e's forked exit build.)

*Real code.*  A first run compiles the one form TWICE (the text load, then
the exit build; a fasl hit compiles nothing), each 2-4x dearer than the
same statements split:
- perl-tests/arith.t (33.7k chars): 1.76 s / 123 MB vs 0.38 s / 9 MB;
- local.t (16.5k): 1.80 s / 223 MB vs 0.63 / 41; infnan.t (41k): 1.14 s / 228 MB vs 0.48 / 40;
- 2.5.2: arith.t 1.47 / 116 vs 0.37 / 11; local.t 1.77 / 255 vs 0.57 / 49; infnan.t 1.00 / 278 vs 0.59 / 10;
- bop.t, sort.t, chop.t, do.t, method.t, signatures.t gain nothing from a split.

*Who meets it* (`lift.lisp MODE=count` over the 211 population files whose
remainder after the first file-level `my` holds more than 25 statements):
the 25 corpus files that emit a big one form -- scripts and test files.
`lib/`, perl's lib and the CPAN-D closures emit NONE: a module's file-level
`my`s that named subs capture are promoted to cells and its named subs are
their own forms.  The populations hold no CPAN `t/` file (owed, 5.7).

*Sampled* (sb-sprof of SBCL's compile): three per-function mechanisms.
- (a) constraint propagation: `sb-c::join-type-constraints` is 45 % of
  regex-literals 300 and 81 % of for-modifiers 300 (`type-from-constraints`,
  `%adjoin-eq`, `find-vars`); it grows with the blocks x the lexical
  variables of the one function.
- (b) lifetime analysis on non-local exits (`compute-initial-conflicts`,
  `compute-live-vars`, `setup-environment-tn-conflicts`): labelled loops, the
  family s550c met (the `$NLX_MAX` note); `labels` 100 is a HEAP at 26k chars.
- (c) the inlining cliff: under 20,000 collapsed characters the runtime ops
  are inline and the form compiles dearer than just over it (F6).

*Read.*  `Pl/Parser2.pm` `_oversized_top_decls` promotes a file-level `my`
only when the SOURCE after it passes `$RUN_NEST_MAX` = 20,000 characters or
holds more than `$NLX_MAX` = 40 eval blocks.  Nothing counts statements,
loops, labels or regexes.  *Second face* (loud at transpile time): `gotos`
400 is 15.7k of source, never promoted, and emits a 65,435-char form that the
64k gate refuses.

*Option C', measured* (5.3 choice 1) -- each run of up to K = 25
statements becomes a top-level function of the lexicals it uses, called in
place (`lift.lisp`, the real emission rewritten; cpu / live rise):

| cell | whole | lifted |
|---|---|---|
| regex-literals 300 | 3.34 s / 363 MB | 1.04 s / 53 MB |
| for-modifiers 300 | 4.99 / 185 | 0.74 / 64 |
| labels 50 | 0.38 / 136 | 0.14 / 39 |
| arith.t | 1.59 / 123 | 0.31 / 25 |
| infnan.t | 1.04 / 228 | 0.27 / 44 |
| local.t (the closed-block rule) | 1.20 / 223 | 0.64 / 109 |
| loopctl.t (the closed-block rule) | 0.66 / 257 | 0.31 / 64 |
| stmts-loop 400 (a loop body) | 2.02 / 193 | 0.27 / 14 |
| stmts-sub 2000 (a sub body, 72k chars) | 5.14 / 321 | 0.61 / 56 |
| signatures.t (a 22k form, already over the inlining cap) | 0.03 | 0.05 |

Outputs compared: regex-literals 300, stmts-sub 2000 and arith.t by the
output's md5 under the probe; local.t, loopctl.t, infnan.t and arith.t the way
the sweep runs a test (the sweep's own transpile, loaded by
`p-load-with-recovery` with `cl/pcl-test.lisp` and the skip registry from
`perl-tests/`, once as emitted and once lifted), TAP row by row: identical,
319 / 67 / 1,112 / 183 rows (local.t's 9 `not ok` the same in both).  No
other lifted output was compared.  Over the population C' lifts ALL 2,007
statements of the corpus's big lists (none of them writes a raw lexical:
the accumulator script, which does, is 5.3 choice 3), leaves no parent over
K (the largest: 8), needs no demotion; in named sub bodies over 4,000 chars
(perl's lib 6 subs, CPAN-D 1) it lifts 220 of 225 statements (5 kept: a
mid-body `return`).
Two rules came out of the count: the variable rule (5.3 choice 3) and the
CLOSED-BLOCK rule -- a scope-headed statement that is not the last of its
list is a closed `{ my ...; }` block (a declaration's scope runs to the end of
ITS list) and is lifted whole; without it loopctl.t kept 92 statements in its
parent and local.t 29.

*What could break*, each probed in place (`chunk.lisp` K=0 vs K=1,
identical): goto across chunks, `next OUTER`, `local`, `wantarray` and a
sub's tail value, a string eval writing a lexical, BEGIN / END / `__DATA__`,
die and caller lines, `return` inside eval.  Still to prove on the real
emitter: the string-eval capture alist (a chunk sees only its parameters, so
a string eval inside one must receive every lexical in scope: the eval-cache
key changes), line tracking's registers, the #6154 retry and the 64k gate,
`caller` frames (a chunk is a Lisp function, not a perl sub, and must not be
a frame).  The design sketch, these proofs and the bars are in #6760; the
choice is the owner's (5.3).

**F2 -- #6762: SBCL's compile-file keeps the compiler IR of every top-level
form that holds a dynamic-extent value until the FILE ends.**
- *Measured* (a probe form at compile time after every 10th sub: a full GC,
  the live heap above the start; `*pcl-fasl-build*` t, as a module's fasl
  build): `subs-bodies` 50 holds 57 / 113 / 170 / 226 / 282 MB after 10 / 20 /
  30 / 40 / 50 subs -- 5.6 MB a sub, linear; 100 and 200 exhaust a fresh
  1 GB image (fatal).  After compile-file returns: 0.4 MB.  The TEXT load of
  the same file stays at 150 MB (it compiles each form by `eval`, no fasl
  output).
- *Real modules* (held at the last form: live / SBCL compiler objects /
  forms keyed): `lib/Math/BigInt/Calc.pm` (59 subs) 250 / 152 MB / 46;
  Math::BigInt (170) 109 / 68 / 34; Math::BigFloat (106) 192 / 119 / 29;
  ExtUtils::ParseXS (44) 209 / 128 / 35; ExtUtils::MM_Unix (106) 248 / 158 /
  103, 17.7 s; CPAN::Distribution (100) a HEAP in the probe image.  Through
  the real door (`./pcl -e 'require CPAN::Distribution'`, a cold cache): ok in
  35 s at a **peak RSS of 969 MB**, 31 MB under the 1 GB dynamic space.  The
  build is IN the user's process (`%p-build-module-fasl-1`), so past the
  limit a module's first use dies with "Heap exhausted, game over".
- *The root* (`sb-ext:search-roots` from a weak pointer to one `sb-c:tn`):
  compile-file's frame -> the `sb-c::fasl-output` -> its EQ-TABLE -> a key of
  type `sb-c::lvar` (51 of them after 50 subs) -> its `cdynamic-extent` ->
  ctran -> cblock ... -> the tn.  *Read* (SBCL 2.6.0; 2.5.2 the same lines):
  `%dynamic-extent-start`'s ir2-convert calls `(find-constant lvar)` -- the
  stack lvar of a dynamic-extent allocation becomes a CONSTANT whose value is
  the lvar; dumping the code's constants runs `emit-make-load-form`, which
  for a compiler structure dumps an empty list and enters the lvar as an
  eq-table key (`fasl-note-handle-for-constant`).  The table is strong and
  lives for the file; the lvar reaches its whole component.
- *Plain SBCL* (no PCL): 200 defuns, each a dynamic-extent list in a loop and
  a dynamic-extent `flet`: 400 lvars keyed, 33.6 MB at the last form; the
  same file without the two declarations: 0 keyed, 2.3 MB.  An upstream
  report has its repro.
- *The cure, priced* (a probe): a compile-time form after every sub that
  removes the lvar keys -- `subs-bodies` 50 / 100 / 200 hold 6.5 / 7.1 /
  8.3 MB, compile in 2.1 / 4.1 / 8.8 s (linear), and the fasl of 200 loads
  and prints perl's answer.  The options are 5.3 choice 6.

**F3 -- #213 (extended): `CLForm::to_string` is cubic in MEMORY in the output
depth; the text is quadratic only in its indentation.**
- `my-decls` 100 / 200 / 400: print 0.03 / 0.17 / 0.91 s, rise 6 / 43 /
  306 MB; 500: 3.64 s / 638 MB (1.3 MB of text at depth 503); 1000: CAP
  (3 GB).  Every chain axis is the same face: method-chain 400 790 MB,
  subscript-chain 789, nested-href 748, elsif-chain 545, nest-block 100 240
  (Part 1: 200 = 2.4 MB at depth 805), nest-closure-vars 60 699.
- Text: `my-decls` 400 is 840 KB, 36.8 KB of it without leading spaces (k 0.93
  without the indentation).
- *Read*: the printer builds each level's indented text as a perl string; the
  enclosing level re-indents and copies it, and perl keeps each level's
  buffers alive, so the memory is (depth) x (text below).
- *Real*: output depth max 47 (pack.t); the print phase of every real file
  measured costs at most 0.24 s and 3 MB.  **Rare by size.**
- *Fix* (in #213, no owner choice): a `_flat` width budget so a subtree is
  measured once; ONE output buffer written depth-first instead of strings
  returned up the recursion.  *Bars*: `my-decls` 1000 under 1 s / 100 MB;
  emission byte-identical (corpus-diff IDENTICAL, emission-ab).

**F4 -- #6761: VarAnnotator's closure-capture gate re-scans every nested
anonymous sub's whole text once per captured name.**
- `nest-closure-vars` 15 / 30 / 60: analyze 0.28 / 1.99 / 17.69 s, k 2.99;
  `nest-anon-sub` k 2.38; s552p's sampler on nest-closure-vars 60:
  `_text_gate_tags` 54 %.
- *Read*: `_tw_region_facts` finds every anonymous sub of a statement at any
  depth and runs `_text_gate_tags` (13 regexes over the block's whole text)
  per captured name; `analyze` re-runs for every nested sub body, map / grep /
  sort / eval block and C-style for.
- *Real*: block depth p95 6, max 11; at 15 nested closures it costs 0.28 s.
  Rare by depth.
- *Fix*: memoize the gate per (name, block) for one unit and take the block's
  text once (~15 lines, verdicts identical).  *Bars*: the axis' analyze k
  near 2; corpus-diff IDENTICAL.

**F5 -- for #6593 (s552g): SBCL's iteration limits and two emission-side
changes, measured.  The limits are a MITIGATION, not a cure.**
- #6593's counter is the reoptimize loop of `ir1-optimize-phase-1`: each
  round of constraint propagation narrows the literal-started counter by one
  step.
- `counter-literal` (`my $s = 0;` then N x `$s += I;`, one form): the CPU of
  the big form's compile (min of 3 under 5 s; 120 s cap), SBCL 2.6.0 / 2.5.2
  (2.5.2 in a one-CPU container: compare within a version).  N = 478 is the
  largest whose form stays under the 20,000-char inlining cap; 800 is over
  it.  k over 100 -> 400.  Run cost: the 10 counting rows (r1, r2, intloop_,
  cfor, arith, useint, collatz, boolsum, boxarith, sigarith), min of 3, each
  column against its own run's default.

| column | 100 | 200 | 400 | 478 | 800 | k | run cost |
|---|---|---|---|---|---|---|---|
| default (`*reoptimize-limit*` 10, `*max-optimize-iterations*` 3) | 1.43 / 0.74 | 12.44 / 7.63 | 98.2 / 90.5 | TIMEOUT / TIMEOUT | 0.14 / 0.09 | 3.05 / 3.47 | - |
| `*reoptimize-limit*` 1 | 0.14 / 0.09 | 1.00 / 0.54 | 6.52 / 5.46 | 9.59 / 8.70 | 0.15 / 0.09 | 2.77 / 2.96 | none: every row within 8 % (and 16 bench rows, min of 5, earlier) |
| `*reoptimize-limit*` 2 | 0.23 / 0.14 | 1.59 / 0.86 | 10.25 / 11.88 | 19.62 / 15.66 | 0.14 / 0.09 | 2.74 / 3.20 | none (within 12 %) |
| `*max-optimize-iterations*` 1 | 0.04 / 0.02 | 0.14 / 0.07 | 0.40 / 0.30 | 0.59 / 0.40 | 0.15 / 0.09 | 1.66 / 1.95 | r1 +7 % / +21 % (+35 % in an earlier min of 5: its loop compare becomes `generic-<`); intloop_, boolsum +12 % on 2.6.0 |
| both at 1 | 0.03 / 0.02 | 0.11 / 0.06 | 0.39 / 0.29 | 0.56 / 0.38 | 0.15 / 0.09 | 1.85 / 1.93 | r1 +4 % / +16 %; boolsum +21 % on 2.6.0 |
| EMISSION: the literal start made opaque (a notinline identity at the raw variable's `p-let`) | 0.04 / 0.02 | 0.18 / 0.07 | 0.49 / 0.32 | 0.75 / 0.45 | 0.15 / 0.09 | 1.81 / 2.00 | r1 +15 % / +37 %, cfor +22 % / +19 %, sigarith +24 % / +41 % |
| EMISSION: the cap's notinline wrap at any size | 0.01 / 0.01 | 0.02 / 0.02 | 0.06 / 0.04 | 0.07 / 0.05 | (the default) | 1.29 / 1.00 | r1 3.7x / 4.9x, collatz 2.9x / 3.3x, cfor 2.4x / 2.9x, boolsum 2.5x / 2.1x, sigarith 2.4x, arith 1.6x, intloop_ 1.3-1.5x; r2, useint, boxarith unchanged |

- **The 800 column is not a knob.**  Over 20,000 collapsed characters
  `_cap_inlining_if_huge` wraps the form in `(locally (declare (notinline
  p-+ ...)))`: the counter's adds are full calls and the type derivation has
  nothing to chew -- the cliff of Part 1's `stmt-modifiers` cell seen from
  the other side.  Every column is 0.09-0.15 s there.  So the worst case of
  this shape in ONE form is the size just under the cap (478 statements here,
  fewer with longer statements): over 120 s at the default.
- **`*reoptimize-limit*` 1 or 2 is a mitigation**: 10-15x cheaper at every
  size, no run cost, the exponent unchanged (2.7-3.2); a 5-second wall moves
  from about 150 statements to about 350, and the cap's edge costs about 9 s.
  It is NEUTRAL on F1's giant forms (2.6.0 / 2.5.2: regex-literals 300 3.31
  / 3.34 s, for-modifiers 300 4.94 / 5.02, arith.t 1.57 / 1.31, local.t 1.49
  / 1.52, labels 50 0.38 / 0.37, infnan.t 1.10 / 0.90, stmts-loop 400 2.19 /
  2.00, stmts-sub 2000 5.42 / 4.75: within noise of the default; fm600 at
  it: 299 s).
- **No column is flat at no run cost.**  The flat one (k 1.0-1.3) is the
  notinline wrap -- the cap's own remedy applied at every size -- and it
  costs the counting loops 1.3-4.9x, which is why the cap starts at 20,000
  characters.  `*max-optimize-iterations*` 1 (alone or with the other) and
  the opaque start keep the cap's edge under 0.75 s at k 1.7-2.0, for up to
  +20-40 % on the raw counting rows and nothing measurable on the others.
- `sb-c::*constraint-propagate*` NIL is not an option: SBCL dies with an
  internal BUG ("full call to sb-c::%instance-typep") on PCL's box `typep`
  on both versions (a transform that runs only after constraint propagation
  never fires); 7 of the 16 bench rows do not compile, and where one does the
  run is 3-4x slower (arith 0.046 -> 0.187 s, collatz 0.45 -> 1.39 s).
- *What SBCL says*: both limits are unexported `sb-c::` defparameters.
  `*max-optimize-iterations*` has a docstring ("type inference may take
  arbitrarily long to converge") and SBCL's own test `compiler-2.pure.lisp`
  `:zombie-casts.2` binds it to 1; `*reoptimize-limit*` has no docstring, no
  test and no contrib use.
- *Where PCL would bind it*: every compile of generated code goes through
  `load` of text (the script, extension and no-cache loaders, `pcl`'s own
  `(load ...)`, `p-load-with-recovery`), `compile-file`
  (`%p-build-module-fasl-1`: modules and the exit build), string eval's
  `(eval form)` and `cl/pcl-build-exe.lisp` -- ONE `setf` in the runtime
  (saved in the core), or a `let` at six to eight doors.  A version guard and
  a canary row go with either.  5.3 choice 5.

**F6 -- the size limits, their refusals and their cliffs** (question 7).

| limit | where | what happens | met by (real) | met by (generated) |
|---|---|---|---|---|
| `$RUN_FORM_MAX` 64,000 collapsed chars | Parser2 `_gate_oversized_run_form` | the unit is REFUSED (loud), after one split retry of a bare block (#6154) | CPAN-D CP932IBM-R2 t/1003, 1022, 1023 (`ns-form-above-64k`) | stmts-loop 2000 (77,820), gotos 400 (65,435 from 15.7k of source), subs-called 1200, proto-subs 1200, heredoc-lines 6000, closures-count 300, locals-file 200 (78,316) |
| `$SUB_BODY_MAX` 600,000; the cheap policy from 64,000 | Parser2 `_gate_oversized_sub` | refused past 600k; between the two the cheap policy -- a CLIFF: sub-ifs 250 (under 64k) Ct 6.08 s / 745 MB, 500 (over) 1.01 s | Digest-SHA-PurePerl's unrolled rounds (#6154 face 2) | sub-ifs |
| `$HUGE_FORM_CHARS` 20,000 | Parser.pm `_cap_inlining_if_huge` | a form over it compiles with the runtime ops notinline -- a CLIFF: stmt-modifiers 400 (under) Ct 3.86 s, 800 (over) 0.63 s | 11 of the 25 corpus one forms are over it (arith.t, bop.t, infnan.t, ...); local.t (16.5k) and chop.t (16.8k) are under and pay it | stmt-modifiers |
| `$RUN_NEST_MAX` 20,000 source chars / `$NLX_MAX` 40 eval blocks | Parser2 `_oversized_top_decls` | the file-level `my` is promoted; the rest becomes N forms | infnan.t has 34 evals (under) | gotos |
| `$SPLIT_MIN` 2,000 source chars | Parser2 | a bare block is split on the 64k retry | Text-Template-Compact | - |
| `$CONST_TREE_MIN_CHARS` 16,000 | ExprToCL | a constant literal table becomes quoted data | Parse-IASLog, Net-Domain-TLD tables | - |
| `ONE_LINE_MAX` 95 | CLForm | layout only | every file | - |
| SBCL: 1 GB dynamic space, 512 MB control stack | the core | HEAP (fatal) | F1, F2 | - |

The cliffs are F1's mechanism with a partial remedy at a fixed size: the
cost peaks just under each cap, because the cheap policy (`compilation-speed`
over `speed`) switches constraint propagation off by SBCL's own policy gate
and notinline ops give it less to propagate.  C' removes both caps' reason
to exist (5.3 choice 4).

**What real code pays** (the real maxima measured):

| finding | the real maximum | at p95 | the generated maximum |
|---|---|---|---|
| F1 #6760 | twice per first run: arith.t +1.4 s a compile, local.t +1.2 s and 223 MB; 25 corpus files emit a big one form | test scripts: 179 statements after the first `my` | fm600: 316 s silent, then exit status 1 |
| F2 #6762 | CPAN::Distribution's first use: 969 MB peak RSS (1 GB fatal); MM_Unix / Calc.pm about 250 MB held | every module's first use holds the IR of its dynamic-extent-bearing subs (Math::BigInt: 34 of 170, 109 MB) | subs-bodies 100: HEAP |
| F3 #213 | print 0.24 s / 3 MB (pack.t, depth 47) | under 0.05 s | my-decls 1000: CAP (3 GB) |
| F4 #6761 | under 0.28 s (depth max 11) | - | nest-closure-vars 60: 17.7 s |
| F5 (#6593) | s552g's | - | counter-literal 478 (the cap's edge): over 120 s; 9 s at `*reoptimize-limit*` 1 |

### 5.3 The design choices for the owner

The code generator is decided by the owner and the reviewing session
together; this part names no fix beyond its recommendation.  Each choice with
what it measured:

**1. How to cut the one SBCL function (F1).**

| option | compile | run cost | measured on |
|---|---|---|---|
| (A) promote the file-level `my` on a statement count | as N forms | a file-level raw counting loop 12x (0.024 -> 0.29 s: the lexical becomes a global cell, the ops generic); a sub-call loop 1.6x; no help inside a long sub or loop body | bench rows r1 r2 |
| (B) the cheap policy on any form over K statements | regex-literals 300 4.22 -> 0.93 s, local.t 1.73 -> 0.42, arith.t 1.76 -> 0.51; for-modifiers and labels unchanged | 3.3x on everything in the form | chunk.lisp |
| (C) chunks in place (`flet` + notinline) | regex 1.81 s at K=25, for-modifiers 1.94, labels 0.25; arith.t, local.t, ref.t nothing | 1.75x on a raw loop the chunk closes over | chunk.lisp: local functions stay in ONE SBCL component |
| (C') chunks LIFTED to top-level functions of the lexicals they use | 3-8x less (5.2 F1's table), live rise 3-14x less | none on a parent that keeps its raw loops; a raw loop the overflow moves into a chunk 1.5-2x (choice 3) | lift.lisp, the real emission |
| (D) SBCL's analysis off (`*constraint-propagate*` NIL) | - | does not compile 7 of 16 bench rows; 3-4x slower where it does | 5.2 F5 |
| SBCL's iteration limits | neutral on F1's forms | none | 5.2 F5 |

Recommendation: (C').

**2. Where C' applies, and K.**  ONE post-pass over a lowered statement list
(`_lower_block`), so the file level, sub bodies and loop bodies take the same
path (rule 11; stmts-sub 2000 5.14 -> 0.61 s, stmts-loop 400 2.02 -> 0.27 s).
Boundaries: never inside a tagbody or a catch prefix (the goto machinery's
one statement); a `my`, a `local` or a licensed `open` ends a chunk; a chunk
holding `next` / `last` / `redo` / `return` to a target outside it stays put.
K: 25 measured; K = 50 loses 30-60 % of the gain and K = 100 about half (the
proxy, leaves compiled apart).  Recommendation: K = 25.

**3. What a chunk does with a raw lexical it WRITES.**  A box, array, hash
or code value is passed as the object, and a raw lexical only read is passed
by value, under every rule.  The question is the statement that WRITES a raw
lexical of the parent:
- RAW=keep: the statement stays in the parent;
- RAW=return: the lexical is passed in and returned (`multiple-value-setq`);
  the chunk's parameter is untyped, so each write is a generic operation;
- demotion: the lexical becomes a box (r1 3.9x, r2 1.5x; r1 = a 5e6-step raw
  counting loop, r2 = a 2e6-call loop);
- MIXED (the reviewing session's rule): a STRAIGHT-LINE statement that writes
  a raw lexical is lifted as under return; a statement holding a LOOP that
  writes one stays in the parent, unless the parent would still hold more
  than K statements -- then those loops are lifted too, as under return (the
  OVERFLOW).

*Keep cures the corpus and not the accumulator script.*  Every program C' was
measured on above declares its counter `my $s = @ARGV` -- not a constant, so
the counter is a BOX (Part 1's axes do it to stop constant folding; the
for-modifiers 300 cell of 5.2 F1, 4.99 -> 0.74 s, ran under keep with a box
counter) -- and the corpus's long lists write no raw lexical.  The
accumulator script -- `my $total = 0;` at file level and many statements
adding to it -- is raw, and keep lifts nothing of it.  The real lifted text
(K = 25), run the way `%p-run-script-cached-1` runs a script: the text, then
the exit build in the same image (`hole.sh`; every run printed perl's
answer; the runs over 120 s were stopped by the cap):

| program | its counter | keep | return | mixed |
|---|---|---|---|---|
| fm600: `my $s = @ARGV;` then 600 x `$s += $_ for @a;` | a box | lifts 602 of 602 (25 chunks): output at 1.14 s, the first run 2.5 s CPU (text 1.13, exit build 1.35) / 236 MB, the second run 0.01 s; today 316 s, then exit status 1 | the same text | the same text |
| fm600r: `my $s = 0;` then the same 600 | raw; every statement a loop that writes it | lifts 1 (the print): no output in 120 s | lifts 602 (25 chunks): output at 1.61 s, the first run 3.5 s / 229 MB, the second 0.02 s | the parent would keep 600 loops: the overflow lifts them -- the same text as return |
| counter-literal 478: `my $s = 0;` then 478 x `$s += I;` | raw; straight-line | lifts 1: no output in 120 s | 479 in 20 chunks: output at 0.21 s, the first run 0.36 s / 94 MB, the second 0.02 s | the same text as return |
| r1M: 30 x `$s += I;` then r1's loop | raw | lifts 1 of 32 | lifts all 32, the loop in a chunk | lifts the 30, the loop stays in the parent |
| r1O: 30 small raw loops then r1's loop | raw; 31 loops | lifts 1 of 32 | lifts all 32 | the overflow: the same text as return |

*The run cost* (`runcost.sh`: each program's three texts in ONE image,
called in turn, min of 11, two rounds; a loaded box -- load 11 of 16 cores,
so the two rounds and two identical texts differ by up to 25 %): r1M keep
0.031-0.035 s, mixed 0.030-0.032 (its loop is keep's code), return
0.047-0.048; r1O keep 0.028-0.030, return and mixed (one text) 0.045-0.057;
r1 forced into chunks at K = 1, keep 0.033-0.042, return and mixed (one text)
0.056-0.078.  On a quieter box earlier (`drun2.log`, min of 3) r1 at K = 1
was 0.021 under keep and 0.031-0.034 under return.  So a raw loop
run inside a chunk costs 1.5-2x; a straight-line write in a chunk costs
nothing measurable (r1M's 30, once each).

*Who writes a raw lexical* (`rawcount.lisp` over the 211 files of 5.2 F1):
70 statements of file-level lists in 14 files (12 of them hold a loop) and 330
statements of named sub bodies in 94 files (123 hold a loop).  Inside a list
of more than K statements: only chars.t's 33 `$c = "\cA";` (in one
67-statement list, a form under 4,000 characters); the 222 statements of sub
bodies over K write none.  So keep and
mixed lift the same 2,227 of the 2,232 statements of the population's big
lists, with no overflow: the population does not hold the accumulator script,
and the rule is chosen on the programs above.

Recommendation: MIXED.  Keep leaves the accumulator script -- ordinary script
style -- in the one function (no output in 120 s at 478 or 600 statements);
return cures it but puts every raw loop into a chunk; mixed cures it too
(the same texts as return on counter-literal 478, fm600r and r1O) and keeps a
raw loop typed in the parent while the parent fits in K.  What it costs:
nothing where the parent fits in K (r1M); where it does not, the overflow
moves every raw-writing loop of that list into a chunk, 1.5-2x on the loop
(r1O, fm600r).  Not measured: an overflow that lifts only as many loops as
the parent needs to fit in K.

**4. What C' retires.**  The promotion triggers (`$RUN_NEST_MAX`,
`$NLX_MAX`), the #6154 bare-block split retry and the cheap policy over 64k
exist to keep one function small; with C' they guard nothing the chunks do
not, and the 64k gate is met only by one huge statement.  Retiring them
changes emission for the files that meet them today (the cheap policy's
3.3x run cost goes away with it).  Recommendation: keep the 64k refusal for
one statement; retire the others in the C' batch, each with its own
measurement.

**5. #6593's shape: a limit, an emission change, or both** (5.2 F5; at the
cap's edge, 478 statements of `$s += I` after `my $s = 0`, 2.6.0 / 2.5.2):
- nothing: over 120 s;
- `*reoptimize-limit*` 1: 9.6 / 8.7 s, 10-15x cheaper at every size, no run
  cost, the exponent unchanged -- a mitigation;
- `*max-optimize-iterations*` 1 (alone or with the first): 0.6 / 0.4 s; the
  raw counting row r1 +7-35 %;
- the opaque literal start (emission, at a raw numeric `p-let`): 0.75 / 0.45 s;
  r1 +15-37 %, sigarith up to +41 %;
- the notinline wrap at every size (emission): 0.07 / 0.05 s and flat; the
  counting loops 1.3-4.9x.
- The limits are unexported internals: a version guard and a canary row; ONE
  `setf` in the runtime (in the core, every door) or a `let` at six to eight
  doors.
Recommendation: `*reoptimize-limit*` 1 by one guarded `setf` (free); the
choice between `*max-optimize-iterations*` 1 and the opaque start for the
rest is #6593's (s552g), on the bench on a quiet box.

**6. The fasl build's retention (F2 #6762).**
- (i) the `p-sub` macro's `*pcl-fasl-build*` branch (already its own
  expansion) adds a compile-time call that removes the dynamic-extent lvars
  from the fasl-output's eq-table: about 6 lines over SBCL internals
  (`sb-c::*compile-object*`, `sb-c::fasl-output-eq-table`) -- priced at 282 MB
  -> 6.5 MB held and HEAP -> 8.3 MB at 200 subs, linear compile; no emitted
  text changes; a version guard and a canary row.
- (ii) an upstream SBCL report with the plain repro (200 defuns: 400 keys,
  33.6 MB vs 0 / 2.3 MB without dynamic extent); does not help the 2.5.2
  floor.
- (iii) build a large module's fasl in pieces (several compile-file calls,
  the fasls concatenated): the peak bounded by a piece; more code, the
  reader's package state at each cut.
- (iv) emit no dynamic-extent declarations: a consing cost per call, not
  measured.
Recommendation: (i) and (ii) together.

**7. The printer's indentation (F3).**  The quadratic text is only
indentation (5.4 question 2); a cap past depth 40 would bound the text where
the one-buffer printer bounds only the memory, at the cost of
unreadable-by-indentation code past depth 40 (real depth max 47).
Recommendation: the one-buffer printer alone (#213); no cap.

### 5.4 The launch questions, answered

**(1) Nesting: which statements nest the rest of their block.**  Read in
`_lower_block_1` and `%BLOCK_ARM`, checked on emitted text:

| statement | output | nests the rest? |
|---|---|---|
| `my $x [= E];` | `(p-let (($x ...)) REST)` | yes, one level |
| `local ...;` | `p-local-cell` / `p-local-*` (unwind-protect + symbol-macrolet) around REST | yes, one level and one unwind-protect |
| `open my $fh, ...` (licensed by `fh-scope-close`) | `p-let` + `p-scope-close` (an unwind-protect) | yes, two levels |
| `local $_` | `(let (($_ ...)) REST)` | yes |
| `our $x;`, `state $x` | a global, a renamed global cell | no |
| a label, a loop, a bare block | its own form | no |

How deep real output gets (`--emit`, paren depth): pack.t 47, do.t 45,
Calc.pm 36, infnan.t 36, signatures.t 30, sort.t 29; in the source
`block_mys` (section 3) p95 10, max 74 (Perl::Tidy::Formatter).  What a level
costs SBCL: a raw `p-let` level almost nothing (`my-decls` 500 compiles in
0.30 s); a `local` level is an unwind-protect (`locals` HEAP at 300).  The
cost of a nest is the cost of the ONE function it makes (F1), not its depth;
the 512 MB control stack was never the limit, and past depth 500 the PRINTER
runs out first (F3).  A FLAT emission (one `let*` per block) would cure
nothing in SBCL (the one function is the problem) and nothing in the printer
(the indentation follows the paren depth of the code inside it); the cures
are C' and F3's printer.

**(2) Indentation.**  The quadratic text is only whitespace: `my-decls` 400
is 840,275 bytes, 36,801 without leading spaces; `locals` 400 1,032,458 and
51,862; every chain axis has text k 1.9-2.0 and k 0.6-0.9 without the
indentation.  Real files are 11-56 % indentation (do.t 95 KB, 42 KB without;
infnan.t 107 / 54; signatures.t 323 / 286).  The reader and the compiler do
not care; the cost is the printer's memory (F3) and the cache's disk.

**(3) One form vs N forms, both SBCLs, and the first run.**  F1 (both
versions).  `%p-run-script-cached-1`: on a miss it loads the TEXT
(`%p-load-script-text`: SBCL compiles each top-level form as it evaluates
it); at exit it builds the fasl (`%p-run-exit-build`: compile-file of the
same text in the same image, unless the heap is past
`*p-exit-build-heap-fraction*` 1/2); a fasl hit compiles nothing.  So a
script's one form is compiled twice on its first run and after every edit,
and a heap exhaustion in the second compile is fatal (fm600).  A module's
first use builds its fasl in the user's process (`%p-build-module-fasl-1`),
where F2 holds the IR of every form compiled so far.

**(4) What one statement costs SBCL.**  `macroexpand-all` sizes: `(p-line N)`
21 chars; `(p-post++ $c)` 315; a regex test `(p-if (p-scalar-ctx (p-=~ $s
(p-regex ...))) (p-post++ $c))` 539 (a load-time-value site cache plus the
`%p-regex-op` call).  136 runtime functions are declaimed inline and their
bodies are invisible to `macroexpand-all`.  The expansion is linear and
small; what grows is the per-function analysis (F1) and the per-file IR (F2).

**(5) The passes.**  `Pl/Passes.pm` has two kinds: `enabled(NAME)` hash
probes at their sites, O(1); and one pass, `classic-sort` (`Pl/ClassicSort.pm`
`_walk` walks each top-level form once, `_all_fresh` is bounded by the sort's
arguments, the FORM_HOOK observer runs once per form).  All linear;
`--split` charges `passes` at most 0.05 s on every axis and real file.

**(6) VarAnnotator.**  `_analyze_tree` is ONE region walk (`_tw_region_facts`
per statement, `_tw_stmts`) and a per-name loop of hash lookups; the fallback
text gate (`_text_gate_tags` over the unparsed statement texts) is per name x
fallback text, small in practice; the super-linear one is the closure-capture
gate (F4).  `--split`'s `analyze` costs at most 0.55 s on the real files
measured (pack.t; sort.t 0.50, signatures.t 0.46): linear work on large files.

**(7) Every size limit.**  F6.

### 5.5 The FINE axes (one line each)

- `stmts-assign`, `stmts-assign-our`, `regex-literals-our`, `labels-our`, `for-modifiers-our`: C linear (k 0.9-1.0): N top-level forms are linear.
- `stmts-our`: lower k 1.45, 0.60 s and 35 MB at 1,000 `our` statements; real `file_mys` max 56.
- `nest-for`: C k 4.2 (F1's mechanism (a) on nested loops), but 0.12 s at 40 nested loops; real depth max 11.
- `assign-targets`: C k 2.6 at 300+ targets in one `my (...)` list; real lists of targets are a handful.
- `nest-if`, `paren-depth`, `heredocs`, `str-interp-block`, `string-evals`: C k 1.4-1.6 or under 0.3 s at their largest size; F1's mechanism at small scale.
- `packages`: Ct k 1.32, 18.7 s at 1,200 packages (real max 20: method.t).
- `passes` (at most 0.05 s), `gate`, `exprcl` (k under 1.3; nested-href 0.16 s at 400).
- `print` on every real file: under 0.25 s and 3 MB.

### 5.6 The instrument's limits, as found

- A `MODE=run` of a test file under the throw-away probes prints nothing
  (perl's `test.pl` is not set up there); the lifted test files were
  compared through the sweep's own harness instead (`tapcmp.sh`: the sweep's
  transpile, `lift.lisp MODE=write` prints the lifted program as text under
  the `:invert` readtable, `p-load-with-recovery` loads both).
- compile-file of a real module needs the module's own `@INC` preamble and
  `*pcl-pl2cl-path*` evaluated first (its compile-time `use`s load their
  dependencies); `cfreal.lisp` does both.  B/Deparse.pm and Unicode::UCD
  cannot be measured that way (XS dependencies: `B`, `Unicode::Normalize`).
- `sb-ext:search-roots` finds the probe's own frame first when the probe
  holds the object in a variable or prints it: the target must be reached
  only through a weak pointer made in a function that has returned.
- A shared box (load 5-8): CPU times carry the load; the ratios and the
  memory numbers are the findings.

### 5.7 What could not be measured

- The C phase of B/Deparse.pm (its compile-time `use B`, XS) and the CPAN-D
  modules' fasl builds under confinement (Perl::Tidy's transpile under
  `tools/pcl-confined` failed to start in the review's script: owed).
- F1's count over the CPAN-R / CPAN-D `t/` files (scripts like the corpus;
  none of the four populations holds one).
- C' on the real emitter: the string-eval capture alist, line tracking,
  `caller` (F1 "still to prove").
- Perl::Tidy::Formatter (its T times out, Part 1 F1).
- Timing on a quiet box: every number here is CPU time on a shared box, min
  of 3 where under 5 s.
