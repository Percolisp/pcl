# The scaling review (s552, the owner's question, high priority)

Where do the parser, the code generator and the runtime take time or memory
that grows FASTER than their input?  Three reviews, one instrument, this one
document: **Part 1 the parser (s552p, task #6588)**, Part 2 the code generator
(s552q, #6589), Part 3 the runtime (s552s, #6590).  A REVIEW: it measures,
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
  axis, phase, N, CPU, wall, RSS, status, reps, load), the table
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
