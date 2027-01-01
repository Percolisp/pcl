# The scaling review (s552, the owner's question, high priority)

Where do the parser, the code generator and the runtime take time or memory
that grows FASTER than their input?  Three reviews, one instrument, this one
document: **Part 1 the parser (s552p, task #6588)**, **Part 2 the code
generator (s552q, #6589)**, **Part 3 the runtime (s552s, #6590)**.  **Part 4 (s555a, section 7)** multiplies the input of real programs.  A REVIEW: it measures,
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
  live heap after a full GC for an R row, section 6), the table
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

STATUS 2026-12-25 (s555m): the cubic term went with s552f; the quadratic one
behind it (#6801: every promoted name walked every later token; 85 % of
Formatter's 590 s) is FIXED: the pass reads a name's tokens from one index of
the segment (`Parser2::_use_index`), and the span pass renames through the same
rewriter.  Formatter 590 -> 129 s, Tokenizer 94 -> 30 s (both sampled, load 10;
206 s and 122 -> 43 s at load 15), output byte-identical.  What is left of Formatter is spread out: PPI's
own code is 51 % of the samples, called from many passes; the largest single
PCL function is `_ppi_new` (8.5 %).  `PPI::Node::find` is 33 % inclusive: the next
lever (#8020).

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

STATUS 2026-12-23 (s553c): choice 6 (i) is IN (`%p-drop-dx-constant-keys`, called
at compile time by each `p-sub` of a fasl build): 100 / 200 subs of a canary file
hold 1.2 / 1.5 MB, SBCL alone 76 / 152, the same on 2.5.2 and 2.6.0.  (ii) is a
draft for the owner; (iii) and (iv) not needed for this.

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

STATUS 2026-12-23 (s553c): `*reoptimize-limit*` is 1 (one guarded `setf` at the
end of the runtime; a canary row): `counter-literal` 200 Ct 11.17 -> 1.51 s, Cf
9.01 -> 1.06 s.  The exponent stays (k 2.1-2.4 over 50 -> 200): the rest of
#6593 is open.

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

## 6. Part 3: the runtime (s552s, #6590)

**Scope**: what a RUNNING program pays as its DATA grows -- `cl/pcl-runtime.lisp`
(50,117 lines), `cl/pcl-test.lisp`, the sources of the generated three
(`cl/pack-impl.pl`, `lib/mro.pm`, `lib/warnings.pm`), the module loader and
the caches at run time, the string representation's bytes / characters
boundary, the regex engine's entry, the output path.  Owner doc
`docs/runtime-review-s525.md`.  Known going in and not re-reviewed: #6591
(`vec` / `substr` under `use bytes`: re-taken as cells and extended, F1 and
6.4), the constant factors of `docs/speed-low-hanging-review-s540.md` and
`docs/where-the-time-goes.md` (a constant ratio to perl is the speed
program's, not this review's: `unpack` 40-124x, #74), #6704 (the
thread-local-slot limit) and #6720.

**The method, for a run.**  Each axis is ONE program whose data grows (a
string's length, an array's or a hash's size, a loop's iterations, a
directory's entries), transpiled and compiled ONCE per size and then RUN
beside perl on the same program: time and peak RSS, the exponent k over N ..
4N, and the RATIO to perl at every size.  A finding is a ratio that GROWS
with N (PCL's exponent above perl's); a shape quadratic in perl too is a
control (`-control` axes, and perl's own k > 1.3 printed as "the oracle").
sb-sprof (`:cpu`, at 5 ms) names the function on every flagged cell, and the
function is then READ.  Retention axes keep their live data constant and
read the live heap after a full GC.

**The instrument's runtime views** (added by this part to
`tools/scaling-probe.pl`):
- Axes: the groups `data` (strings `data-str-*`, buffers `data-buf-*`,
  regexes `data-re-*`, arrays `data-arr-*`, hashes `data-hash*`, objects
  `data-obj-*`, calls `data-call-*`, numbers `data-num-*`, I/O `data-io-*`,
  `local` on big aggregates `data-local-*`, the GC `data-gc-live-heap`,
  `require` `data-require-loaded`, the test harness `data-test-*`) and
  `retention` (`retain-*`): 6.1 lists them all.
- Phases: **R** = the compiled program's run (the fasl loaded into the
  cached core, its own cache directory, one discarded warm-up at the first
  size, and at every size for an axis that brings its own modules); **Cc** = the compile alone; **R.live** = the image's CPU and the
  live heap after a full GC (raw.tsv's last column).
- Rows: `R/perl` (the ratio at each size, net of the empty program; RATIO
  when it grows 1.6x over the last window N .. 4N with a PCL net of 0.2 s at
  4N, MEMRATIO the same for peak RSS with 30 MB), `Rlive` (retention axes:
  the live heap per size, net; LIVE when it reaches 4 MB and doubles over
  the window).
- Sizing: an axis grows past its three sizes while PCL's net is under 1 s
  (or perl's under 0.1 s), never past a PCL net of 5 s or perl's 30 s, at
  most `--grow-max K` sizes (8); `--no-grow` keeps the three.
- `--sprof [cpu|alloc|both]` on every flagged R cell (`--sprof-all`: every
  cell), at the largest size whose CPU stayed under 20 s.
- Re-measuring one cell after a fix:
  `tools/scaling-probe.pl --axis data-re-lexer-alt --phase R --sizes 2500,5000,10000`.

Throw-away probes outside the tool (`scratch/s552s/` of the review's
worktree): `sprof1.sh` (sample one program), `live1.sh` (the live heap and
the side tables' entry counts after a full GC), `popgrep.pl` (6.3),
`mapmd.pl` (6.1's table).  SBCL 2.6.0; perl 5.40.3.

### 6.1 The map

Every runtime axis, phase R, beside perl (`tools/scaling-probe.pl --group
data,retention --phase R --sprof`, run as seven `heavy.sh` legs A, A2, B, C, D,
D2, E; the whole output under `scratch/s552s/map/` and `scratch/s552s/logs/`
of the review's worktree).  N = the data size (characters, elements,
iterations, depth); PCL R s = the compiled run's CPU; k = the exponent over
the last window N .. 4N, net of the empty program; R/perl = the ratio at each
size (`-` where perl's time is under 0.01 s); the memory column is the peak
RSS, or for a retention axis the LIVE heap after a full GC, net.  A long run
of sizes shows its first two and last two.  Every axis gave perl's answer: no
WRONG.

| axis | N | PCL R s | k | perl s | R/perl | PCL MB (peak; live for retention) | verdict |
|---|---|---|---|---|---|---|---|
| `data-concat` | 200k/400k/../12.8M/25.6M | 0.01/0.01/../0.17/0.34 | 1.00 | 0.00/0.00/../0.17/0.35 | -/-/../1.0/1.0 | 34/36/../145/258 | fine |
| `data-str-append-hash` | 50k/100k/../3.2M/6.4M | 0.01/0.01/../0.11/0.21 | 1.01 | 0.00/0.00/../0.06/0.14 | -/-/../1.7/1.5 | 33/34/../82/131 | fine |
| `data-str-append-elem` | 50k/100k/../3.2M/6.4M | 0.01/0.01/../0.11/0.21 | 1.03 | 0.00/0.00/../0.04/0.10 | -/-/../2.5/2.0 | 33/34/../82/131 | fine |
| `data-str-append-obj` | 50k/100k/../3.2M/6.4M | 0.02/0.04/../0.66/1.25 | 0.94 | 0.00/0.00/../0.24/0.51 | -/-/../2.7/2.4 | 51/67/../122/195 | fine |
| `data-str-append-our` | 50k/100k/../3.2M/6.4M | 0.01/0.01/../0.08/0.15 | 1.01 | 0.00/0.00/../0.04/0.09 | -/-/../1.8/1.6 | live 0.4/0.8/../24.7/49.5 | fine (live = the string: 4 bytes a character + buffer headroom) |
| `data-str-append-closure` | 50k/100k/200k/400k | 0.71/2.79/12.95/66.13 | 2.29 | 0.00/0.00/0.00/0.02 | -/-/-/3306.4 | 105/105/107/128 | **F2 #6781** |
| `data-str-append-ref` | 50k/100k/../3.2M/6.4M | 0.01/0.02/../0.19/0.39 | 1.03 | 0.00/0.00/../0.12/0.18 | -/-/../1.5/2.1 | 33/34/../82/131 | fine |
| `data-str-append-arg` | 50k/100k/../3.2M/6.4M | 0.02/0.03/../0.45/0.92 | 1.00 | 0.00/0.01/../0.28/0.52 | -/2.2/../1.6/1.8 | 42/51/../109/157 | fine |
| `data-str-concat-assign` | 50k/100k/../3.2M/6.4M | 0.01/0.01/../0.10/0.19 | 1.00 | 0.00/0.00/../0.08/0.16 | -/-/../1.2/1.1 | 34/34/../89/145 | fine |
| `data-str-interp-assign` | 50k/100k/200k | 1.19/5.17/26.59 | 2.24 | 0.00/0.00/0.00 | -/-/- | 105/105/116 | **F3 #6782** |
| `data-str-prepend-control` | 20k/40k/80k | 0.27/0.84/3.27 | 1.81 | 0.00/0.03/0.11 | -/27.9/29.7 | 105/105/105 | control: quadratic in perl; ratio ~29x |
| `data-str-substr-read` | 50k/100k/../3.2M/6.4M | 0.02/0.04/../0.75/1.30 | 0.89 | 0.00/0.02/../0.46/0.86 | -/1.9/../1.6/1.5 | 36/40/../108/132 | fine |
| `data-str-substr-4arg` | 50k/100k/200k | 4.10/23.16/93.06 | 2.25 | 0.00/0.00/0.02 | -/-/4652.9 | 100/106/129 | **F1 #6780** |
| `data-str-substr-lvalue` | 50k/100k/200k | 4.91/23.93/TIMEOUT | 2.29* | 0.00/0.01/0.02 | -/2392.5/- | 100/107/130 | **F1 #6780** (TIMEOUT at 200k) |
| `data-str-substr-bytes` | 5k/10k/../40k/80k | 0.13/0.43/../6.15/27.70 | 2.07 | 0.00/0.00/../0.00/0.01 | -/-/../-/2769.0 | 34/34/../36/38 | **#6591** |
| `data-str-vec-sieve` | 5k/10k/../80k/160k | 0.07/0.26/../14.58/55.41 | 1.97 | 0.00/0.00/../0.03/0.05 | -/-/../485.7/1108.1 | 51/87/../125/125 | **#6591** (+ F1 #6780) |
| `data-str-vec-read` | 5k/10k/../40k/80k | 0.17/0.54/../7.79/27.43 | 1.88 | 0.00/0.00/../0.00/0.00 | -/-/../-/- | 33/33/../34/34 | **#6591** |
| `data-str-length-cond` | 50k/100k/../3.2M/6.4M | 0.01/0.02/../0.38/0.74 | 0.98 | 0.00/0.00/../0.17/0.34 | -/-/../2.2/2.1 | 33/33/../57/81 | fine |
| `data-str-index-scan` | 50k/100k/../3.2M/6.4M | 0.02/0.02/../0.51/1.02 | 1.01 | 0.00/0.00/../0.16/0.32 | -/-/../3.1/3.2 | 33/33/../57/81 | fine |
| `data-str-rindex-scan` | 50k/100k/200k | 26.80/107.31/PRED(430s) | 2.00* | 0.00/0.00/0.01 | -/-/- | 33/34/0 | **F4 #6783** (200k predicted 430 s) |
| `data-str-chop-loop` | 50k/100k/200k | 2.06/9.36/43.29 | 2.20 | 0.00/0.01/0.01 | -/935.7/4328.2 | 130/125/148 | **F1 #6780** |
| `data-str-front-consume` | 20k/40k/80k/160k | 0.36/1.42/7.34/38.71 | 2.39 | 0.00/0.00/0.00/0.01 | -/-/-/3870.6 | 113/121/130/143 | **F1 #6780** |
| `data-str-front-subst` | 20k/40k/80k | 0.70/2.96/13.67 | 2.15 | 0.02/0.07/0.26 | 34.5/42.1/52.6 | 124/131/135 | control: quadratic in perl (k 1.85); ratio 35-53x |
| `data-str-wide-substr` | 50k/100k/200k | 0.02/0.03/0.05 | 0.97 | 6.36/25.28/102.16 | 0.0/0.0/0.0 | 36/39/46 | fine (PERL quadratic: 102 s at 200k) |
| `data-str-wide-ord` | 50k/100k/200k | 0.02/0.03/0.04 | 0.92 | 6.70/26.63/97.56 | 0.0/0.0/0.0 | 36/39/46 | fine (PERL quadratic: 98 s at 200k) |
| `data-str-ops` | 50k/100k/../800k/1.6M | 0.07/0.12/../1.03/2.48 | 1.12 | 0.00/0.00/../0.08/0.17 | -/-/../12.9/14.5 | 86/89/../198/311 | fine (linear; 13-24x constant) |
| `data-str-split-chars` | 50k/100k/../800k/1.6M | 0.03/0.05/../0.76/1.84 | 1.42 | 0.02/0.04/../0.46/0.94 | 1.4/1.2/../1.6/1.9 | 72/90/../371/959 | fine-ish: k 1.42, ratio 1.0 to 1.9 (the GC on a growing live heap) |
| `data-str-split-join` | 50k/100k/../800k/1.6M | 0.04/0.06/../0.87/1.99 | 1.35 | 0.01/0.04/../0.39/0.82 | 3.3/1.4/../2.2/2.4 | 78/93/../367/783 | fine-ish: k 1.35, ratio 1.4 to 2.4 over 32x (the GC on a growing live heap, as split-chars) |
| `data-str-unpack-all` | 50k/100k/../400k/800k | 6.50/0.63/../2.26/4.48 | 0.92 | 0.00/0.01/../0.05/0.11 | -/62.3/../45.2/40.6 | 439/100/../142/206 | fine (linear; 40-62x constant: #74; the first size built the cache) |
| `data-str-unpack-walk` | 20k/40k/../320k/640k | 0.22/0.39/../2.62/5.30 | 0.99 | 0.00/0.00/../0.05/0.11 | -/-/../52.3/48.1 | 89/91/../108/134 | fine (linear; 48-70x constant: #74) |
| `data-str-unpack-skip` | 20k/40k/../320k/640k | 0.36/0.63/../5.29/9.84 | 1.01 | 0.00/0.00/../0.06/0.13 | -/-/../88.1/75.7 | 90/90/../108/139 | fine (linear; 76-124x constant: #74) |
| `data-str-sprintf-items` | 20k/40k/80k | 1.09/4.06/15.89 | 1.94 | 0.00/0.00/0.01 | -/-/1588.8 | 48/65/85 | **F5 #6784** |
| `data-str-numify` | 50k/100k/../3.2M/6.4M | 0.01/0.02/../0.32/0.62 | 0.95 | 0.00/0.01/../0.31/0.63 | -/1.5/../1.0/1.0 | 40/48/../84/84 | fine |
| `data-str-interp-assign-plain` | 50k/100k/200k | 3.87/22.58/118.23 | 2.47 | 0.00/0.00/0.00 | -/-/- | 109/136/211 | **F3 #6782** |
| `data-str-elem-self-concat` | 50k/100k/200k | 1.98/8.38/25.42 | 1.84 | 0.00/0.00/0.01 | -/-/2540.7 | 105/105/115 | **F3 #6782** (the token spelling on an element) |
| `data-str-elem-interp-assign` | 50k/100k/200k | 0.83/3.71/20.27 | 2.32 | 0.00/0.00/0.00 | -/-/- | 105/106/127 | **F3 #6782** |
| `data-str-our-interp-assign` | 50k/100k/200k | 0.95/4.04/21.02 | 2.24 | 0.00/0.00/0.00 | -/-/- | 105/105/116 | **F3 #6782** |
| `data-str-sub-last-append` | 20k/40k/80k/160k | 0.20/0.62/2.28/9.93 | 2.01 | 0.00/0.00/0.00/0.01 | -/-/-/991.8 | 105/105/105/105 | **F2 #6781** |
| `data-str-sub-return-append` | 20k/40k/../320k/640k | 0.01/0.01/../0.06/0.09 | 0.78 | 0.00/0.00/../0.02/0.04 | -/-/../2.5/2.0 | 36/40/../83/87 | fine (the control of F2: `return;`) |
| `data-str-method-last-append` | 20k/40k/80k/160k | 0.21/0.62/2.37/10.08 | 2.02 | 0.00/0.00/0.00/0.01 | -/-/-/1006.7 | 107/108/108/109 | **F2 #6781** |
| `data-re-match-g` | 50k/100k/../800k/1.6M | 0.02/0.02/../0.12/0.23 | 0.96 | 0.00/0.00/../0.03/0.06 | -/-/../3.8/3.7 | 37/37/../42/48 | fine |
| `data-re-match-g-capture` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.17/0.37 | 0.96 | 0.00/0.01/../0.08/0.19 | -/2.7/../2.1/1.9 | 43/49/../93/99 | fine |
| `data-re-lexer-G` | 20k/40k/../320k/640k | 0.02/0.02/../0.11/0.23 | 0.91 | 0.00/0.00/../0.09/0.20 | -/-/../1.2/1.1 | 42/47/../87/160 | fine |
| `data-re-lexer-alt` | 20k/40k/80k | 28.18/TIMEOUT/- | - | 0.01/0.01/0.05 | 2817.5/-/- | 48/53/- | **F8 #6787** |
| `data-re-match-list` | 50k/100k/../400k/800k | 0.08/0.12/../0.52/1.08 | 1.10 | 0.04/0.08/../0.34/0.64 | 1.7/1.4/../1.5/1.7 | 84/89/../173/268 | fine |
| `data-re-subst-g` | 50k/100k/../800k/1.6M | 0.04/0.07/../0.50/1.25 | 1.15 | 0.01/0.01/../0.13/0.27 | 3.3/6.4/../3.8/4.6 | 50/64/../145/307 | fine |
| `data-re-subst-e` | 20k/40k/../320k/640k | 0.03/0.05/../0.20/0.68 | 1.31 | 0.01/0.03/../0.28/0.32 | 1.9/1.5/../0.7/2.1 | 44/52/../122/228 | fine (k 1.31; the ratio 0.7-2.1, noise) |
| `data-re-split-re` | 50k/100k/200k/400k | 0.17/0.31/0.61/1.13 | 0.96 | 0.09/0.27/0.49/1.00 | 1.8/1.1/1.2/1.1 | 72/90/115/212 | fine |
| `data-re-no-match` | 50k/100k/../800k/1.6M | 0.03/0.04/../0.17/0.31 | 0.91 | 0.00/0.00/../0.00/0.00 | -/-/../-/- | 37/37/../42/49 | fine |
| `data-re-growing` | 20k/40k/../320k/640k | 0.03/0.03/../0.12/0.15 | 0.30 | 0.02/0.13/../19.00/63.55 | 0.9/0.1/../0.0/0.0 | 39/42/../81/86 | fine (PERL quadratic: 63.6 s at 640k) |
| `data-re-growing-start` | 20k/40k/../320k/640k | 0.01/0.02/../0.09/0.19 | 0.99 | 0.01/0.06/../13.70/56.14 | 0.8/0.2/../0.0/0.0 | 39/42/../81/86 | fine (PERL quadratic: 56.1 s at 640k) |
| `data-re-tr-count` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.15/0.28 | 0.91 | 0.00/0.00/../0.01/0.02 | -/-/../14.0/13.6 | 33/33/../39/45 | fine |
| `data-re-pos-walk` | 20k/40k/../320k/640k | 0.02/0.03/../0.15/0.28 | 0.91 | 0.00/0.01/../0.08/0.16 | -/2.3/../1.8/1.7 | 41/46/../86/90 | fine |
| `data-arr-unshift` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.11/0.25 | 1.00 | 0.00/0.00/../0.05/0.10 | -/-/../2.0/2.4 | 44/56/../142/196 | fine |
| `data-arr-splice-front` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.14/0.23 | 0.89 | 0.00/0.01/../0.11/0.22 | -/2.2/../1.2/1.0 | 45/58/../87/96 | fine |
| `data-arr-splice-mid-control` | 5k/10k/../40k/80k | 0.05/0.18/../2.75/11.04 | 2.02 | 0.00/0.00/../0.03/0.14 | -/-/../91.3/78.8 | 34/37/../48/64 | control: quadratic in perl (k 1.90); ratio 67-91x, constant |
| `data-arr-pop` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.04/0.07 | 1.02 | 0.00/0.00/../0.06/0.13 | -/-/../0.6/0.5 | 33/34/../46/61 | fine |
| `data-arr-index-grow` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.03/0.05 | 0.97 | 0.00/0.00/../0.04/0.09 | -/-/../0.5/0.5 | 34/35/../47/61 | fine |
| `data-arr-push-ref` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.05/0.08 | 0.88 | 0.00/0.00/../0.06/0.12 | -/-/../0.7/0.6 | 34/36/../59/80 | fine |
| `data-arr-cfor-scalar` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.05/0.08 | 0.99 | 0.00/0.00/../0.10/0.20 | -/-/../0.4/0.4 | 34/35/../51/69 | fine |
| `data-arr-cfor-lastidx` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.04/0.06 | 0.91 | 0.00/0.00/../0.10/0.21 | -/-/../0.3/0.3 | 33/34/../39/45 | fine |
| `data-arr-neg-index` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.04/0.07 | 1.02 | 0.00/0.00/../0.09/0.20 | -/-/../0.3/0.3 | 33/33/../39/45 | fine |
| `data-arr-sort-str` | 20k/40k/../320k/640k | 0.02/0.04/../0.40/0.89 | 1.08 | 0.01/0.03/../0.37/0.77 | 1.5/1.0/../1.1/1.1 | 38/43/../114/197 | fine |
| `data-arr-sort-num` | 20k/40k/../320k/640k | 0.01/0.02/../0.12/0.26 | 1.11 | 0.00/0.01/../0.12/0.25 | -/1.4/../0.9/1.0 | 36/39/../85/148 | fine |
| `data-arr-sort-sub` | 20k/40k/../160k/320k | 0.09/0.16/../0.60/1.20 | 0.92 | 0.02/0.04/../0.17/0.35 | 4.1/3.8/../3.5/3.4 | 84/87/../109/117 | fine |
| `data-arr-sort-schwartz` | 20k/40k/../320k/640k | 0.05/0.09/../0.82/2.63 | 1.34 | 0.03/0.05/../0.62/1.58 | 1.4/1.7/../1.3/1.7 | 45/58/../218/312 | fine (k 1.34 like perl's 1.22; ratio 1.0-1.7) |
| `data-arr-list-ops` | 50k/100k/../400k/800k | 0.17/0.31/../0.75/1.75 | 1.23 | 0.20/0.38/../0.72/1.51 | 0.8/0.8/../1.0/1.2 | 90/117/../302/606 | fine (the x2.27 is noise around parity) |
| `data-arr-return-list` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.15/0.32 | 1.01 | 0.00/0.01/../0.20/0.41 | -/1.9/../0.7/0.8 | 41/49/../118/203 | fine |
| `data-arr-args` | 50k/100k/../800k/1.6M | 0.03/0.06/../0.42/0.92 | 1.08 | 0.02/0.04/../0.37/0.78 | 1.2/1.2/../1.1/1.2 | 44/55/../177/283 | fine |
| `data-arr-delete-exists` | 50k/100k/../800k/1.6M | 0.01/0.02/../0.12/0.22 | 0.93 | 0.00/0.00/../0.10/0.21 | -/-/../1.1/1.0 | 36/39/../83/95 | fine |
| `data-arr-list-append-control` | 2k/4k/8k/16k | 0.03/0.10/0.32/1.10 | 1.77 | 0.02/0.09/0.38/1.42 | 1.2/1.0/0.8/0.8 | 50/88/111/105 | control: quadratic in perl |
| `data-arr-sort-numstr` | 20k/40k/../320k/640k | 0.02/0.04/../0.30/0.60 | 1.04 | 0.00/0.02/../0.27/0.57 | -/1.5/../1.1/1.0 | 39/45/../129/197 | fine |
| `data-push-shift` | 200k/400k/../3.2M/6.4M | 0.01/0.02/../0.11/0.22 | 1.01 | 0.00/0.02/../0.23/0.44 | -/0.7/../0.4/0.5 | 36/40/../89/145 | fine |
| `data-hash` | 200k/400k/../1.6M/3.2M | 0.06/0.11/../0.66/1.57 | 1.39 | 0.17/0.32/../1.63/3.29 | 0.3/0.3/../0.4/0.5 | 70/101/../289/475 | fine (k 1.39 like perl's 1.09 at PCL 0.3-0.5x perl; the GC on a growing heap) |
| `data-hash-delete` | 50k/100k/../800k/1.6M | 0.02/0.04/../0.35/0.97 | 1.40 | 0.01/0.04/../0.55/1.25 | 1.6/0.8/../0.6/0.8 | 42/51/../162/285 | fine (k 1.40 like perl's 1.29; PCL faster) |
| `data-hash-count-loop` | 20k/40k/80k | 1.52/5.55/23.48 | 1.98 | 0.00/0.00/0.02 | -/-/1173.7 | 106/106/111 | **F6 #6785** |
| `data-hash-bool-loop` | 20k/40k/../320k/640k | 0.01/0.02/../0.09/0.18 | 1.14 | 0.00/0.00/../0.14/0.38 | -/-/../0.6/0.5 | 36/39/../81/120 | fine |
| `data-hash-each` | 50k/100k/../800k/1.6M | 0.03/0.04/../0.41/0.91 | 1.22 | 0.02/0.07/../0.98/2.10 | 0.9/0.5/../0.4/0.4 | 47/61/../201/322 | fine |
| `data-hash-iterate` | 50k/100k/../800k/1.6M | 0.03/0.06/../0.58/1.49 | 1.35 | 0.05/0.14/../1.68/3.63 | 0.5/0.4/../0.3/0.4 | 50/67/../321/514 | fine (k 1.35; PCL 0.3-0.5x perl) |
| `data-hash-slice-copy` | 50k/100k/../800k/1.6M | 0.04/0.07/../0.81/1.80 | 1.41 | 0.07/0.23/../2.54/5.53 | 0.4/0.3/../0.3/0.3 | 56/79/../234/401 | fine (k 1.41 at a ratio 0.2-0.4: PCL faster; the GC) |
| `data-hash-nested` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.22/0.50 | 1.12 | 0.01/0.03/../0.56/1.24 | 1.0/0.7/../0.4/0.4 | 41/50/../184/277 | fine |
| `data-hash-exists-miss` | 50k/100k/../800k/1.6M | 0.03/0.05/../0.48/1.04 | 1.30 | 0.02/0.07/../0.81/1.73 | 1.1/0.6/../0.6/0.6 | 49/66/../186/289 | fine |
| `data-hash-delete-each` | 50k/100k/../800k/1.6M | 0.03/0.05/../0.42/1.02 | 1.24 | 0.01/0.06/../0.74/1.62 | 2.3/0.7/../0.6/0.6 | 47/61/../201/308 | fine |
| `data-hash-long-keys` | 2k/4k/../32k/64k | 0.01/0.04/../0.25/0.40 | 0.88 | 0.00/0.00/../0.02/0.06 | -/-/../12.1/6.6 | 49/64/../263/333 | fine |
| `data-hash-list-assign-control` | 1k/2k/4k/8k | 0.06/0.17/0.62/2.49 | 1.99 | 0.03/0.12/0.52/2.39 | 1.8/1.3/1.2/1.0 | 85/88/95/99 | control: quadratic in perl (k 2.16) |
| `data-obj-new-call` | 20k/40k/../320k/640k | 0.05/0.08/../0.39/0.75 | 0.91 | 0.00/0.02/../0.16/0.32 | -/3.5/../2.4/2.3 | 78/85/../86/87 | fine |
| `data-obj-isa-depth` | 50/100/200/400 | 0.48/1.51/4.88/20.00 | 1.87 | 0.00/0.00/0.00/0.01 | -/-/-/1999.6 | 67/89/98/101 | **F10 #4523** (depth = N classes) |
| `data-obj-can-isa` | 20k/40k/../320k/640k | 0.08/0.16/../1.19/2.13 | 0.97 | 0.00/0.00/../0.06/0.12 | -/-/../19.8/17.7 | 47/60/../85/85 | fine |
| `data-obj-autoload` | 20k/40k/../320k/640k | 0.08/0.14/../0.96/1.86 | 0.96 | 0.00/0.01/../0.14/0.28 | -/13.6/../6.8/6.6 | 53/67/../88/88 | fine |
| `data-obj-dyn-method` | 20k/40k/../320k/640k | 0.01/0.02/../0.09/0.14 | 0.79 | 0.00/0.00/../0.04/0.08 | -/-/../2.0/1.6 | 39/44/../85/85 | fine |
| `data-obj-overload` | 20k/40k/../320k/640k | 0.04/0.06/../0.23/0.43 | 0.86 | 0.00/0.01/../0.09/0.18 | -/5.1/../2.5/2.4 | 57/80/../85/85 | fine |
| `data-call-recurse` | 1k/2k/4k/8k | 0.01/0.01/0.01/0.02 | flat | 0.00/0.00/0.00/0.01 | -/-/-/1.1 | 34/34/35/38 | fine |
| `data-call-caller-depth` | 500/1k/2k/4k | 0.02/0.03/0.05/0.07 | 0.78 | 0.00/0.01/0.03/0.06 | -/2.2/1.4/1.1 | 43/54/75/85 | fine |
| `data-call-die-depth` | 500/1k/2k/4k | 0.02/0.03/0.04/0.07 | 0.74 | 0.00/0.00/0.01/0.02 | -/-/3.8/3.3 | 38/42/50/67 | fine |
| `data-call-die-unwind` | 500/1k/2k/4k | 0.01/0.01/0.01/0.01 | flat | 0.00/0.00/0.00/0.00 | -/-/-/- | 34/34/35/36 | fine |
| `data-call-local` | 50k/100k/../800k/1.6M | 0.02/0.03/../0.12/0.20 | 0.80 | 0.00/0.00/../0.07/0.13 | -/-/../1.6/1.5 | 44/56/../83/84 | fine |
| `data-call-closures` | 50k/100k/../800k/1.6M | 0.01/0.02/../0.19/0.45 | 1.20 | 0.02/0.05/../0.47/0.92 | 0.4/0.3/../0.4/0.5 | 43/53/../205/335 | fine |
| `data-call-string-eval` | 200/400/../3.2k/6.4k | 0.19/0.34/../2.49/6.14 | 1.08 | 0.00/0.00/../0.00/0.01 | -/-/../-/613.0 | 87/87/../92/98 | fine |
| `data-call-sort-cmp-big` | 20k/40k/../320k/640k | 0.04/0.09/../0.75/1.64 | 1.09 | 0.02/0.06/../1.05/2.74 | 1.7/1.3/../0.7/0.6 | 40/47/../118/166 | fine |
| `data-num-factorial` | 200/400/../3.2k/6.4k | 0.01/0.01/../0.01/0.02 | flat | 0.00/0.00/../0.00/0.00 | -/-/../-/- | 33/33/../39/60 | by design: ns-integers-unbounded (memory k 2.42; time flat) |
| `data-num-fib` | 500/1k/../8k/16k | 0.01/0.01/../0.01/0.01 | flat | 0.00/0.00/../0.00/0.00 | -/-/../-/- | 33/33/../36/46 | by design: ns-integers-unbounded (memory k 2.04; time flat) |
| `data-num-int` | 100k/200k/../1.6M/3.2M | 0.01/0.01/../0.06/0.10 | 0.87 | 0.00/0.01/../0.10/0.20 | -/0.7/../0.6/0.5 | 36/39/../81/83 | fine |
| `data-num-sum-past-64` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.03/0.05 | 1.06 | 0.00/0.00/../0.01/0.02 | -/-/../2.0/1.9 | 34/36/../57/81 | fine |
| `data-io-print-lines` | 50k/100k/../800k/1.6M | 0.03/0.04/../0.21/0.39 | 0.88 | 0.00/0.00/../0.06/0.13 | -/-/../3.4/2.9 | 46/58/../84/85 | fine |
| `data-io-readline` | 50k/100k/../800k/1.6M | 0.05/0.10/../0.55/1.08 | 0.95 | 0.00/0.01/../0.14/0.29 | -/8.8/../3.9/3.7 | 58/82/../84/84 | fine |
| `data-io-slurp` | 50k/100k/200k/400k | 0.13/0.25/0.48/1.18 | 1.14 | 0.02/0.05/0.10/0.22 | 6.2/4.8/4.7/5.3 | 92/124/254/359 | fine |
| `data-io-read-chunks` | 50k/100k/../800k/1.6M | 0.04/0.06/../0.27/0.50 | 0.81 | 0.00/0.00/../0.06/0.13 | -/-/../4.4/3.8 | 56/79/../135/136 | fine |
| `data-io-read-append` | 50k/100k/200k | 0.32/1.34/6.86 | 2.23 | 0.00/0.00/0.01 | -/-/685.6 | 121/242/350 | **F1 #6780** |
| `data-io-sysread-append` | 50k/100k/200k | 0.30/1.35/6.30 | 2.20 | 0.00/0.01/0.02 | -/133.9/314.8 | 125/214/284 | **F1 #6780** |
| `data-io-memfh-write` | 50k/100k/../800k/1.6M | 0.08/0.14/../0.96/1.99 | 0.96 | 0.00/0.00/../0.05/0.11 | -/-/../19.0/18.0 | 68/85/../338/500 | fine |
| `data-io-memfh-read` | 50k/100k/../400k/800k | 0.10/0.16/../0.66/1.40 | 1.08 | 0.01/0.03/../0.12/0.26 | 8.9/5.2/../5.5/5.4 | 67/87/../240/383 | fine |
| `data-io-getc` | 20k/40k/../320k/640k | 0.05/0.09/../0.56/1.11 | 0.97 | 0.02/0.05/../0.43/0.87 | 2.1/1.6/../1.3/1.3 | 51/69/../84/84 | fine |
| `data-io-seek-read` | 20k/40k/../160k/320k | 0.10/0.19/../0.67/1.32 | 0.92 | 0.04/0.11/../0.42/0.81 | 2.3/1.6/../1.6/1.6 | 43/53/../84/85 | fine |
| `data-io-utf8-lines` | 20k/40k/../320k/640k | 0.02/0.03/../0.16/0.29 | 0.87 | 0.01/0.01/../0.08/0.16 | 1.0/2.0/../1.9/1.8 | 39/45/../84/84 | fine |
| `data-io-eof-loop` | 20k/40k/../320k/640k | 0.02/0.03/../0.19/0.38 | 0.95 | 0.00/0.00/../0.04/0.10 | -/-/../4.5/3.8 | 42/50/../84/84 | fine |
| `data-io-open-close` | 2k/4k/../32k/64k | 0.04/0.07/../0.43/0.84 | 0.97 | 0.01/0.02/../0.20/0.40 | 3.0/3.1/../2.1/2.1 | 45/57/../87/88 | fine |
| `data-io-record-reads` | 50k/100k/../800k/1.6M | 0.03/0.05/../0.28/0.47 | 0.88 | 0.00/0.00/../0.08/0.15 | -/-/../3.4/3.1 | 54/75/../85/85 | fine |
| `data-buf-index-append` | 20k/40k/80k | 0.68/4.78/29.16 | 2.72 | 0.00/0.01/0.02 | -/477.6/1457.5 | 102/107/132 | **F11 #6789** |
| `data-buf-lexer-append` | 20k/40k/80k | 0.65/2.54/12.76 | 2.16 | 0.20/1.32/7.40 | 3.2/1.9/1.7 | 110/110/121 | control: quadratic in perl (k 2.60) |
| `data-buf-substr-append` | 20k/40k/../320k/640k | 0.02/0.04/../0.17/0.34 | 0.86 | 0.00/0.01/../0.06/0.19 | -/2.9/../2.8/1.8 | 41/49/../104/144 | fine |
| `data-buf-eq-append` | 5k/10k/../40k/80k | 0.07/0.14/../0.87/3.53 | 1.81 | 0.00/0.00/../0.12/1.00 | -/-/../7.2/3.5 | 108/114/../113/113 | control: quadratic in perl (k 2.82) |
| `data-gc-live-heap` | 200k/400k/800k | 0.72/1.30/2.61 | 0.94 | 0.42/0.60/0.74 | 1.7/2.2/3.5 | 199/316/614 | fine (the ratio is the build; the loop share k ~0.6) |
| `data-local-big-hash-elem` | 50k/100k/../800k/1.6M | 0.03/0.04/../0.33/0.70 | 1.12 | 0.04/0.07/../0.65/1.19 | 0.5/0.5/../0.5/0.6 | 48/59/../167/296 | fine |
| `data-local-big-array` | 50k/100k/../800k/1.6M | 0.01/0.01/../0.03/0.04 | 1.06 | 0.00/0.00/../0.09/0.20 | -/-/../0.3/0.2 | 34/34/../39/46 | fine |
| `data-local-big-hash` | 50k/100k/../800k/1.6M | 0.02/0.04/../0.34/0.65 | 1.03 | 0.03/0.07/../0.57/1.07 | 0.5/0.4/../0.6/0.6 | 45/55/../164/296 | fine |
| `data-require-loaded` | 50k/100k/../800k/1.6M | 0.06/0.14/../0.72/1.32 | 1.13 | 0.01/0.01/../0.04/0.10 | 5.6/13.8/../17.9/13.1 | 62/86/../86/87 | fine (linear; ~13x constant) |
| `data-test-is-deeply` | 5k/10k/../40k/80k | 0.09/0.16/../0.47/1.19 | 1.11 | 0.24/0.45/../1.75/3.16 | 0.4/0.3/../0.3/0.4 | 61/80/../183/296 | fine |
| `data-test-explain` | 5k/10k/20k/40k | 0.09/0.24/0.81/2.48 | 1.71 | 0.10/0.10/0.14/0.26 | 0.9/2.3/5.8/9.5 | 50/58/75/113 | **F12 #6790** |
| `data-test-many-oks` | 20k/40k/../320k/640k | 0.09/0.10/../0.69/1.34 | 0.99 | 0.36/0.61/../4.65/9.94 | 0.2/0.2/../0.1/0.1 | 48/55/../103/136 | fine |
| `use-modules` | 20/40/../160/320 | 0.06/0.09/../0.20/0.30 | 0.69 | 0.00/0.00/../0.00/0.01 | -/-/../-/29.6 | 54/64/../95/101 | fine (warm: linear; leg E2, a warm-up at every size) |
| `require-modules` | 20/40/../160/320 | 0.04/0.06/../0.17/0.34 | 0.68 | 0.00/0.00/../0.00/0.01 | -/-/../-/33.1 | 54/64/../100/110 | fine (warm: linear; leg E2, a warm-up at every size) |
| `retain-eval-same` | 2k/4k/8k | 1.87/3.56/6.40 | 0.89 | 0.01/0.00/0.01 | 186.0/-/639.2 | live 0.2/0.2/0.2 | fine (flat live heap; the ratio is perl at 0.00 s); a cached eval still costs ~0.9 ms an EXECUTION: #2191 |
| `retain-pos-abandoned` | 20k/40k/80k/160k | 0.76/1.50/2.76/HEAP | 0.94 | 0.00/0.00/0.01/0.02 | -/-/275.1/- | live 78.9/157.8/315.7/- | **F7 #6786** (160k: heap exhausted, the program dies) |
| `retain-each-abandoned` | 20k/40k/80k/160k | 0.18/0.34/0.69/1.72 | 1.19 | 0.08/0.15/0.30/0.59 | 2.2/2.2/2.3/2.9 | live 39.3/78.6/157.2/314.3 | **F7 #6786** |
| `retain-array-each-abandoned` | 20k/40k/../320k/640k | 0.03/0.04/../0.29/0.63 | 1.19 | 0.00/0.01/../0.10/0.21 | -/3.4/../2.8/2.9 | live 5.1/10.2/../81.6/163.3 | **F7 #6786** |
| `retain-eval-distinct` | 100/200/../1.6k/3.2k | 0.10/0.19/../1.27/2.49 | 0.96 | 0.00/0.00/../0.00/0.00 | -/-/../-/- | live 0.2/0.4/../1.4/2.7 | by design: the eval cache, 0.85 KB a distinct text, no bound (F13) |
| `retain-temp-strings` | 20k/40k/../160k/320k | 0.47/0.93/../3.59/7.21 | 1.01 | 0.00/0.00/../0.01/0.02 | -/-/../358.6/360.2 | live 0.0/0.0/../0.0/0.0 | fine (linear; 360x constant: perl folds `x 1000` at compile time) |
| `retain-list-returns` | 20k/40k/../320k/640k | 0.04/0.06/../0.25/0.47 | 0.89 | 0.01/0.02/../0.19/0.40 | 2.7/2.5/../1.3/1.2 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-closures` | 20k/40k/../320k/640k | 0.01/0.01/../0.06/0.09 | 0.73 | 0.00/0.00/../0.07/0.15 | -/-/../0.7/0.5 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-local` | 20k/40k/../320k/640k | 0.01/0.02/../0.07/0.10 | 0.75 | 0.00/0.00/../0.02/0.05 | -/-/../2.9/1.9 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-regex-match` | 20k/40k/../320k/640k | 0.02/0.04/../0.14/0.26 | 0.80 | 0.00/0.01/../0.06/0.13 | -/2.7/../2.2/1.9 | live 0.1/0.1/../0.0/0.0 | fine |
| `retain-regex-distinct` | 2k/4k/../32k/64k | 0.02/0.04/../0.26/0.56 | 1.13 | 0.00/0.00/../0.03/0.06 | -/-/../8.2/9.2 | live 5.7/11.3/../90.8/181.6 | **F13 #6791** |
| `retain-qr-distinct` | 2k/4k/../32k/64k | 0.02/0.04/../0.26/0.56 | 1.14 | 0.00/0.00/../0.04/0.08 | -/-/../6.3/6.9 | live 5.7/11.3/../90.8/181.6 | **F13 #6791** |
| `retain-eval-die` | 20k/40k/../320k/640k | 0.04/0.06/../0.31/0.86 | 1.22 | 0.00/0.00/../0.04/0.09 | -/-/../7.5/9.5 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-objects` | 20k/40k/../320k/640k | 0.04/0.07/../0.32/0.60 | 0.88 | 0.00/0.01/../0.10/0.20 | -/5.8/../3.1/3.0 | live 0.1/0.1/../0.1/0.1 | fine |
| `retain-objects-destroy` | 20k/40k/../160k/320k | 0.12/0.23/../0.80/1.52 | 0.98 | 0.01/0.01/../0.06/0.14 | 11.5/22.3/../13.2/10.8 | live 0.1/0.1/../0.1/0.1 | fine |
| `retain-queue` | 20k/40k/../320k/640k | 0.02/0.04/../0.12/0.17 | 0.57 | 0.00/0.01/../0.07/0.11 | -/2.9/../1.6/1.5 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-hash-churn` | 20k/40k/../320k/640k | 0.03/0.05/../0.30/0.61 | 0.68 | 0.01/0.01/../0.11/0.24 | 1.9/4.1/../2.7/2.5 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-buffer-front` | 20k/40k/../320k/640k | 0.12/0.22/../1.23/2.66 | 1.04 | 0.00/0.00/../0.03/0.06 | -/-/../40.7/44.2 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-open-close` | 2k/4k/../32k/64k | 0.05/0.11/../0.74/1.35 | 0.98 | 0.02/0.04/../0.30/0.61 | 2.3/2.6/../2.4/2.2 | live 0.2/0.4/../0.7/0.8 | fine |
| `retain-open-noclose` | 2k/4k/../32k/64k | 0.06/0.10/../0.64/1.39 | 0.97 | 0.01/0.04/../0.36/0.64 | 4.7/2.2/../1.8/2.2 | live 0.4/0.5/../0.9/1.0 | fine |
| `retain-hash-keys-distinct` | 20k/40k/../320k/640k | 0.03/0.04/../0.17/0.41 | 1.03 | 0.00/0.00/../0.07/0.15 | -/-/../2.3/2.7 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-can-distinct` | 20k/40k/../160k/320k | 0.08/0.15/../0.54/1.10 | 0.81 | 0.01/0.04/../0.14/0.30 | 7.0/3.5/../3.8/3.6 | live 2.7/5.4/../5.6/8.7 | fine (perl grows more) |
| `retain-sprintf-formats` | 20k/40k/../160k/320k | 0.28/0.39/../1.53/3.21 | 0.99 | 0.00/0.01/../0.03/0.11 | -/38.6/../50.8/29.1 | live 0.0/0.0/../0.0/0.0 | fine |
| `retain-pack-templates` | 20k/40k/80k | 13.57/18.06/27.77 | 0.52 | 0.00/0.00/0.01 | -/-/2776.3 | live 0.9/0.9/0.8 | fine |
| `retain-split-distinct` | 2k/4k/../32k/64k | 0.03/0.05/../0.36/0.90 | 1.18 | 0.00/0.00/../0.05/0.16 | -/-/../7.1/5.6 | live 5.7/11.5/../92.3/184.6 | **F13 #6791** |
| `retain-symref-distinct` | 2k/4k/../32k/64k | 0.03/0.05/../0.23/0.43 | 1.05 | 0.00/0.00/../0.03/0.05 | -/-/../7.3/8.4 | live 0.9/1.9/../15.1/30.1 | by design: grows in perl too (the globs) |

### 6.2 The findings, ranked by seconds at a real size

**How they are ranked.**  A running program's "real maximum" is its DATA,
and none of the populations runs on data of size: the Rosetta and PWC
programs run on their examples, the CPAN tests on their fixtures.  So each
finding is ranked by its measured cost carried, on its own exponent, to a
size an ordinary production input reaches -- **one megabyte of text, or
100,000 records / calls** -- and by how many real files carry its shape
(6.3).  Every number below is the R phase's CPU on a shared box (load 4-14),
min of 3 where under 5 s; the ratios to perl are the finding, not the
seconds' last digit.  The F-numbers are the order the findings were found in
(the tasks cite them); the table is the rank.

| rank | finding | task | at a reference input | PCL | perl | files with the shape (CPAN-D / PWC-A) |
|---|---|---|---|---|---|---|
| 1 | F8 a failing `\G` scans the rest of the string | #6787 | a `/gc` lexer over 100 KB / 1 MB | 28 s (measured) / ~45 min | 0.01 s | 135 / 15 |
| 2 | F1 a partial write copies the whole string | #6780 | a 1 MB buffer consumed in 100-byte records | ~60 s | ~0 | 824 / 504 (4-arg substr), 594 / 131 (lvalue) |
| 3 | F7 pos / `each` side tables not weak (memory) | #6786 | a `my $s` matched with //g (or /gc) once per loop iteration | every such string kept until exit; 160,000 of 1 KB exhaust the 1 GB heap: the program DIES | constant | 135 / 15 (`/gc`), 2,948 / 184 (`each`) |
| 4 | F6 `keys` counted builds the key list | #6785 | a count after each of 100,000 inserts | ~37 s | 0.03 s | 5,461 / 425 |
| 5 | F13 the regex scanner cache keeps every distinct pattern (memory) | #6791 | 100,000 distinct words matched one by one | ~280 MB kept until exit | constant | (data-derived patterns: not countable) |
| 6 | F3 `$s = "${s}..."` is not an append | #6782 | 1 MB built in 20-character pieces | ~16 s | ~0 | 297 / 229 |
| 7 | F2 a sub ending in an append copies the buffer | #6781 | 1 MB emitted in 20-character pieces through it | ~10 s | ~0 | 705 / 10 |
| 8 | F4 `rindex` with a position is O(position) | #6783 | a 1 MB text walked back line by line | ~7 min | ~0 | 32 / 3 |
| 9 | F9 scalar `readdir` is O(entries) per call | #6788 | a directory of 100,000 entries | ~16 s | ~0 | 123 / 8 |
| 10 | F11 a truth test / `eq` / `index` on a growing object buffer copies it | #6789 | 1 MB appended to `$self->{buf}` in 100-byte pieces, tested after each | a few s | ~0 | <= 1,527 / 2 (upper bound) |
| 11 | F10 an inherited method call costs depth^2 | #4523 (extended) | 1,000,000 calls 30 classes up | ~9 s | ~0.1 s | (depth not measured) |
| 12 | F12 `explain` keeps an alist of the refs printed | #6790 | `explain` of 40,000 refs | 2.5 s (measured) | 0.26 s | 2,137 / 14 |
| 13 | F5 `sprintf` with N conversions | #6784 | `sprintf('%s,' x N, LIST)`, N = 80,000 | 15.9 s (measured) | 0.01 s | 2 / 1 |
| -- | (#6591, extended) `vec` / `substr` / `length` under `use bytes` scan | #6591 | a `vec` sieve of 160,000 bits | 55 s (measured) | 0.05 s | 176 / 11 (`vec` writes) |

**The order to fix** (this review's proposal; the reviewing session decides,
and F3 / F6 are the code generator's, held with it): (1) **F8 #6787** -- the
lexer idiom of every hand-written tokenizer, 28 s at 100 KB, a contained fix
in the regex entry; (2) **F7 #6786** (HIGH by the reviewing session's ruling)
-- an ordinary loop DIES of heap, three `:weakness :key` lines plus a
measurement of the //g hot path; (3) **F1 #6780** starting with its cheapest
third (c), `read` / `sysread` at `length $buf` as an append (the file and
socket readers), then the front (a); then F13 #6791 (a cap: the choice
below), F11 #6789 (the choice below), and the small runtime ones (F4, F9,
F12, F5: a few lines each).  F6 #6785 is the commonest shape (5,461 CPAN-D
files) and the alternative third if the code generator is opened.

**F1 -- #6780: a write into PART of a string copies the WHOLE string.**
4-argument `substr`, lvalue `substr`, `chop`, `read` / `sysread` at an
offset and a `vec` write each build a new string of the full length:

| cell | sizes | PCL s | k | perl s |
|---|---|---|---|---|
| `data-str-front-consume` (`substr($buf, 0, 4, '')` until empty) | 20k/40k/80k/160k | 0.36/1.42/7.34/38.71 | 2.39 | 0.00 .. 0.01 |
| `data-str-substr-4arg` (`substr($s, $i, 1, 'c')` over the string) | 50k/100k/200k | 4.10/23.16/93.06 | 2.25 | 0.00/0.00/0.02 |
| `data-str-substr-lvalue` (`substr($s, $i, 1) = 'c'`) | 50k/100k/200k | 4.91/23.93/TIMEOUT | 2.29 | 0.00/0.01/0.02 |
| `data-str-chop-loop` (`chop` until empty) | 50k/100k/200k | 2.06/9.36/43.29 | 2.20 | 0.00/0.01/0.01 |
| `data-str-vec-sieve` (#6591's sieve) | 5k .. 160k | 0.07 .. 55.41 | 1.97 | 0.00 .. 0.05 |
| `data-io-read-append` (`read($fh, $buf, 4096, length $buf)` over N lines, ~21 N bytes) | 50k/100k/200k | 0.32/1.34/6.86 | 2.23 | 0.00/0.00/0.01 |
| `data-io-sysread-append` (the same with `sysread`) | 50k/100k/200k | 0.30/1.35/6.30 | 2.20 | 0.00/0.01/0.02 |

*Sampled*: `pcl:p-substr` 70-80 % inclusive, `p-chop-one` / `p-chop-single`
99 %; the self time is allocation (`pthread_sigmask`, `gc_alloc_large`) and
"elsewhere" (the copy routines, 65-70 %).  *Read*: `p-substr`'s 4-argument
arm builds `(concatenate 'string (subseq s 0 st) replacement (subseq s
end))` and `box-set`s it; `p-chop-single` is a `subseq`; `%p-read-impl`
with an offset concatenates the old head and the data; `p-vec-set`
`copy-seq`s.  *Why*: a PCL string is a VALUE (`my $t = $s` shares the Lisp
string), so a write must not be seen through other holders, and copying is
the safe way.  Perl writes in place (`sv_insert`: same length over the old
characters, else the shorter side moved; a removal at offset 0 is `sv_chop`,
the OOK offset, O(1)).  The str-buffer / :strbuf machinery solved exactly
this for APPENDS (a private, growing buffer whose characters [0, fill) never
change: the "LIVE READ" note above `%p-live-text`).  *At a real size*: a
1 MB input consumed in 100-byte records is about 60 s (the front-consume
cell's 12 ns a copied character), in 4-byte records 25 minutes; a
100,000-character string patched at every other position, 24 s.  A file
read with `read($fh, $buf, 4096, length $buf)`: 4 MB in 6.9 s, 16 MB about
110 s (the exponent).  *Proposed*: (a) the FRONT -- a :strbuf cell gets a start
offset (perl's OOK), so `substr($x, 0, K, '')` advances it; compatible with
the cell's invariant, every live reader stays right; (b) the MIDDLE --
writes into the private buffer, which breaks the invariant, so the readers
that keep a view (the match record's displaced prefix) must copy what they
keep or check a write generation; (c) the END -- `read` / `sysread` at
offset `length $buf`, the reader's idiom, is an APPEND and can take the `.=`
path's :strbuf push with no change to the invariant: the cheapest third,
and the one a file or socket reader meets.  The owner's design
(runtime-review-s525).
*Could break*: aliasing (the buffer must stay PRIVATE), `\substr` /
the lvalue cell, pos(), tie / magic (keep the copy path), `use bytes`.
*Bars*: the five cells linear with perl; gate, sweep, companion
op/substr.t, op/vec.t, op/chop.t, op/sysio.t, op/read.t.  *Owner*: the
runtime (`docs/runtime-review-s525.md`, `docs/where-the-time-goes.md`'s
str-buffer).  *Not a finding*: `s/^(....)//` until empty is quadratic in
PERL too (k 1.85: the capture keeps a copy of the subject), ratio 35-53x.

**STATUS 2026-12-22 (s553b): (c) BUILT.**  `read` / `sysread` at `length $buf`
pushes into the growing buffer, for a lexical, an element and `$$r`:
`data-io-read-append` 50k/100k/200k 0.60/2.50/12.70 -> 0.04/0.07/0.12 s (k 2.22
-> 0.89; perl 0.02 at 200k), `-sysread-append` 0.45/2.27/10.94 -> 0.04/0.07/0.12 s
(k 2.32 -> 0.92).  (a) the front is a design note with measured costs in #6780 (the
buffer's header becomes a displaced array whose offset moves: 78 ns a cut, no
slower reads); (a) and (b) stay open.

**F2 -- #6781: a sub whose LAST statement is an append copies the buffer at
every call.**  `sub add { $buf .= $_[0] }` returns the appended scalar; the
leave rule (`%p-leavesub-scalar`, applied in every context, :void included
by design) unboxes it, and a :strbuf box's getter answers a `subseq` of the
whole buffer:

| cell | sizes | PCL s | k | perl s |
|---|---|---|---|---|
| `data-str-append-closure` (`my $f = sub { $s .= $_[0] }`) | 50k/100k/200k/400k | 0.71/2.79/12.95/66.13 | 2.29 | 0.00 .. 0.02 |
| `data-str-sub-last-append` (named sub, leg A2) | 20k/40k/80k/160k | 0.20/0.62/2.28/9.93 | 2.01 | 0.00 .. 0.01 |
| `data-str-method-last-append` (`$_[0]{out} .= $_[1]`) | 20k/40k/80k/160k | 0.21/0.62/2.37/10.08 | 2.02 | 0.00 .. 0.01 |
| `data-str-sub-return-append` (with `return;`, the control) | 20k .. 640k | 0.01 .. 0.09 | 0.78 | 0.00 .. 0.04 |

*Sampled*: `sb-kernel:vector-subseq` 76 % inclusive under the sub.  *Read*:
`p-sub-frame` -> `%p-leavesub` (its docstring: ":void does NOT skip the
copy", because the void regime binds :void around a whole discarded
statement, so a consumed inner call sees :void too) -> `%p-leavesub-scalar`
-> `unbox` -> the :strbuf getter `(subseq buf 0)`; the next append drops the
snapshot.  Perl: no copy in void context, a copy-on-write share in scalar
context.  The family of #2881 / #3830 (readers that must not snapshot).
*At a real size*: an emitter writing a 1 MB document in 20-character pieces
through such a method: 50,000 calls, about 10 s (the cell's 0.4 ns a copied
character).  *Proposed*: (A) a LAZY snapshot -- a :strbuf box leaves as a
fresh box whose getter copies [0, fill-at-leave) of the buffer's current
data vector on first read (correct by the :strbuf invariant; a discarded
value is never copied); (B) exact void calls -- a statement whose root is a
call sets a discard flag the callee's frame reads and clears at entry.
*Bars*: the cell and `data-str-sub-last-append` / `-method-last-append`
linear, `-sub-return-append` unchanged; gate, sweep, the bench's call rows
(the leave rule is inline on every return).  *Owner*: the runtime.

**STATUS 2026-12-22 (s553b): FIXED, shape (A).**  A frame leaves with a lazy copy
(`%p-strbuf-copy`): 20k/40k/80k `-append-closure` 0.34/1.04/3.79 -> 0.01/0.02/0.04 s
(k 1.77 -> 1.00), `-sub-last-append` 0.33/0.96/3.82 -> 0.02/0.02/0.04 s,
`-method-last-append` 0.37/1.00/3.98 -> 0.02/0.03/0.06 s; `-sub-return-append` flat.

**F3 -- #6782: `$s = "${s}ab"` is not lowered as the append it is.**  The
token spelling `$s = $s . 'ab'` is (VarAnnotator's `append_rest`: the
str-buffer verdict, `%pcl-str-append`); the interpolated spelling becomes
`(setf $s (p-string-concat $s "ab"))`, a new string per iteration:
`data-str-interp-assign` 50k/100k/200k: 1.19/5.17/26.59 s (k 2.24), perl
0.00 (5.28+ compiles it to one OP_MULTICONCAT appending to its target);
`data-str-concat-assign`, the token spelling, is linear (PCL/perl 1.0-1.3).  The
other spellings (leg A2): `$s = "$s, $_"` 3.87/22.58/118.23 s (k 2.47),
`our $s; $s = "${s}ab"` 0.95/4.04/21.02, `$o{buf} = "$o{buf}ab"`
0.83/3.71/20.27, and the TOKEN spelling on an element, `$o{buf} = $o{buf} .
"ab"`, 1.98/8.38/25.42 (`%p-concat-2` 69 %): an append only for a raw
lexical.
*Sampled*: `%p-join-strings` 69 % inclusive.  *Read*: `append_rest`
(VarAnnotator 167) accepts the tokens `$s = $s . REST` only.  *At a real
size*: a 1 MB string built in 20-character pieces, about 16 s.
*Proposed*: `append_rest` (the ONE recogniser) also accepts a double-quoted
string whose first interpolated part is exactly `$s` / `${s}` (InterpScan
decides; never `$s[..]`, `$s{..}`, `$s->`, `$s::x`) and hands on the rest
as `$s .= "REST"`.  *Could break*: a `.=` overload (perl calls `.` here:
keep to the raw-slot verdict), a tied `$s`, `"$s"` alone.  *Bars*: the
interp cells linear; corpus-diff, emission-ab, gate, sweep, generation bump.
*Owner*: the code generator (section 5; `docs/codegen-review-s526.md`).

STATUS 2026-12-23 (s553c): FIXED for the raw lexical (`append_rest` takes the
string; `%pcl-str-append` / `%pcl-str-append-interp`): 200k 26.6 -> 0.01 s and
118 -> 0.05 s, linear to 400k.  `our`, elements and boxed lexicals: #6950.

**F4 -- #6783: `rindex($s, $x, $pos)` costs O($pos).**
`data-str-rindex-scan` (a backward walk) 50k/100k: 26.80/107.31 s (k 2.00;
200k predicted 430 s), perl 0.00; the forward twin `index` is linear (3.2x
perl).  *Sampled*: CL `search` 94 % inclusive, the generic element reads
(`vector-hairy-data-vector-ref/check-bounds` 27 %, `eql` 10 %).  *Read*:
`p-rindex`'s normal arm is `(search sub s :from-end t :end2 end-pos)`; an
SBCL probe: with `:end2 nil` SBCL's string search answers at once, WITH
`:end2` it takes the generic path, which scans [0, end2) forward and keeps
the last hit (2.2 ms a call at 200,000 characters).  *At a real size*: a
1 MB text walked back line by line (20,000 calls), about 7 minutes.
*Proposed*: a backward loop from the position (first character, then
`string=` on the piece), ~15 lines; the same loop forward would remove
index's 3x.  *Bars*: the cell linear; gate, sweep, companion op/index.t.
*Owner*: the runtime.  (The generic `search` is also #4966's mechanism, in
cl-ppcre's constant-prefix scan.)

**STATUS 2026-12-22 (s553b): FIXED.**  One typed loop per direction
(`%p-string-search`) that stops at the first hit: `data-str-rindex-scan`
5k/10k/20k 0.58/2.26/9.28 -> 0.01/0.01/0.01 s (k 2.02 -> flat);
`data-str-index-scan` at 400k 0.15 -> 0.06 s (3.5x -> 2.6x perl).

**F5 -- #6784: `sprintf` with N conversions is quadratic in N** (rare).
`data-str-sprintf-items` (`sprintf('%s,' x N, 1 .. N)`, 5 times)
20k/40k/80k: 1.09/4.06/15.89 s (k 1.94), perl 0.00 .. 0.01.  *Sampled*:
`nth` 99.1 % self.  *Read*: `p-sprintf` flattens its arguments into a LIST
and `sprintf-one` (and the `*` width / precision / vector-flag arms) read
`(nth i args)`.  *Proposed*: coerce to a simple-vector once, `svref`.
*Real*: the repeated-template spelling is rare (CPAN-D 2 files, PWC-A 1,
Rosetta 6); a short template with a long list is not affected.

**STATUS 2026-12-22 (s553b): FIXED.**  The arguments are a simple-vector:
20k/40k/80k 1.86/7.75/30.52 -> 0.03/0.06/0.10 s (k 2.02 -> 0.96).  In the same
place #6921: a reference is one argument, it used to spread.

**F6 -- #6785: `keys %h` in a scalar position builds the key list to count
it.**  `$c += keys %h` lowers to `(p-incf $c (p-keys %h))`, `scalar(keys
%h)` to `(p-scalar (p-keys %h))`; `p-keys` always builds the vector of
every key (`keys` is not in ExprToCL's %WANTARRAY_SENSITIVE and p-keys
ignores the context).  Probe (`data-hash-count-loop`'s program, a count
after each insert) 10k/20k/40k: 0.69/1.93/6.77 s, perl 0.00-0.01.  The
O(1) answer exists: `%p-hash-user-count`.  *At a real size*: a count per
record over 100,000 records, about 37 s (the map: 20k/40k/80k
1.52/5.55/23.48 s, k 1.98; `if (%h)` and `scalar(%h)` are linear).  *Proposed*: a scalar-context
`keys` (and `values`) lowers to a count form that resets the iterator and
answers `%p-hash-user-count`, through the context classification
`scalar(@a)` already uses.  *Real*: the commonest shape of all here --
CPAN-D 5,461 files / 13,296 sites, PWC-A 425 / 530 -- though most count
once.  *Owner*: the code generator + one runtime function.

STATUS 2026-12-23 (s553c): FIXED in every slot whose context is scalar at compile
time (`p-keys-count`): 80k took 23.48 s; now 20k takes 0.02 s and 2.56M
1.68 s (k 1.09), 0.5-1.0 of perl's time.  A void `keys %h;` and a tail `keys` called in scalar context
still build the list: #6951.

**F7 -- #6786: three side tables keyed on a value are not weak** (memory;
HIGH by the reviewing session's ruling: the program DIES).
`*p-match-pos*` (a box's pos() state), `*hash-iterators*` and
`*array-iterators*` (an unfinished `each`) are plain `eq` tables; every other
value-keyed table of the runtime is `:weakness :key`.  A scalar whose pos()
stays set -- every `/gc` lexer ends that way, since a failing /gc match KEEPS
pos -- and a container whose `each` was left early stay reachable from the
table with their whole contents.  Measured with the live heap after a full
GC and the tables' entry counts (`scratch/s552s/live1.sh`):

| program | N 5k / 20k | live MB | table entries |
|---|---|---|---|
| `retain-pos-abandoned` (a fresh 1 KB string, `if ($s =~ /b/g)`) | 5k / 20k | 42.8 / 101.9 | 5,000 / 20,000 |
| a `\G.../gc` lexer sub on a 50-word string | 5k / 20k | 28.5 / 44.7 | 5,000 / 20,000 |
| `retain-each-abandoned` (a fresh 20-key hash, one `each`) | 5k / 20k | 32.9 / 62.3 | 5,000 / 20,000 |
| `retain-array-each-abandoned` | 5k / 20k | 24.3 / 28.1 | 5,000 / 20,000 |

The map's Rlive rows (leg D2): `retain-pos-abandoned` 20k/40k/80k
78.9/157.8/315.7 MB live, and at 160k the program DIES (SBCL "Heap
exhausted, game over" at 1 GB); `retain-each-abandoned` 20k .. 160k
39.3 .. 314.3 MB; `retain-array-each-abandoned` 20k .. 640k 5.1 .. 163.3 MB.
Perl frees all of them (pos() is magic ON the scalar, the iterator a field
OF the hash).  *Proposed*: `:weakness :key` on the three tables (three
lines), measuring the //g hot path before and after; the alternative is a
pos slot on the box.  *At a real size*: a lexer called once per record keeps
every record's string: a log of any size read line by line through
such a sub keeps every line it was given, until the program exits.  *Owner*: the runtime.
*STATUS 2026-12-22 (s553a): FIXED, by a scrub and not by weak tables.*
`:weakness :key` measured 2.1x on a `//g` step, 1.6x-2.2x on `each`, 4.6x on a
scalar store while any pos() is set; the tables stay strong and drop their dead
entries where an entry is CREATED past a limit (ir-spec 10-side): counts are
bounded, not 0.  Live heap at 20k/40k/80k/160k: pos 14.4/12.5/8.7/1.2 MB
(before 78.9/157.8/315.7/dies), hash `each` 7.2/6.3/4.4/0.7 (39.3 .. 314.3),
array `each` 1.0/0.9/0.7/0.2 (5.1 .. 40.8); peak RSS flat (78-85, 66-75, 38-48
MB); times linear and as before (k 1.00 / 0.95 / 0.88).  Perl's own shape is
the decision #6901.

**F8 -- #6787: a `\G` match that FAILS at pos() scans the rest of the
string.**  The perlop lexer (`if (/\G([a-z]+)/gc) {...} elsif (/\G(\d+)/gc)
{...}`) is quadratic: `data-re-lexer-alt` 2.5k/5k/10k/20k/40k tokens
0.83/2.36/7.45/28.18 s/TIMEOUT, perl 0.00-0.01; its one-branch twin
`data-re-lexer-G` (every attempt matches) is linear, 1.1-1.6x perl.
*Sampled*: the cl-ppcre matcher closures 96 % inclusive, the [a-z] class test
(`%pcl-cc-table-test`) 18 % self: tried at every later position.  *Read*: a
pattern every match of which begins with \G is compiled with the \G DROPPED
(ANCHORED-G, the note above `*p-gpos*`) and the m// arms -- scalar //g, the
single match, list //g -- scan UNANCHORED from pos() and reject a match that
does not start there (`%p-starts-at-p`) afterwards; a hit at pos stops the
scan at once, a miss walks to the end.  Perl tries one start
(PREGf_ANCH_GPOS).  *Proposed*: an ANCHORED-G attempt tries pos() only: the
vendored cl-ppcre's non-multiline start anchor matches at the scan's :start
(`closures.lisp` 365), and its scanner has a one-attempt path for a
start-anchored regex.  *At a real size*: a tokenizer over 100 KB, half a
minute; over 1 MB, about 45 minutes.  *Real*: `/gc` in CPAN-D 135 files /
874 sites; Text::Balanced's extract_* functions (about 30 sites).  *Owner*:
the runtime's regex entry.
*STATUS 2026-12-22 (s553a): FIXED as proposed* (one start-anchored attempt, no
suffix search ahead).  `data-re-lexer-alt` 20k/40k/80k/160k tokens
0.04/0.05/0.09/0.15 s, k 0.78, 1.7x perl at 160k (before 2.5k .. 20k
0.44/1.78/7.24/30.75, k 2.04); `data-re-lexer-G` as before (0.08 s at 160k,
1.4x perl).  An `s///` with a leading `\G` that misses still scans: #6902, rare.

**F9 -- #6788: scalar `readdir` costs O(entries) per call** (rare by size).
`%p-readdir-impl` keeps the names as a LIST and answers `(nth idx entries)`
after `(length entries)`: a `while (defined(my $f = readdir $dh))` over
10k/20k/40k entries 0.38/0.85/2.78 s, perl 0.00.  *Proposed*: a
simple-vector (`svref`), a few lines.  *Real*: 123 CPAN-D files; the cost
needs a directory of tens of thousands of entries.  File::Find reads in list
context (not affected).

**STATUS 2026-12-22 (s553b): FIXED.**  The names are a simple-vector: 10k/20k/40k
entries 0.19/0.78/3.31 -> 0.00/0.00/0.00 s.

**F10 -- #4523 (extended): an inherited method call costs depth^2 per
call.**  `data-obj-isa-depth` (a chain of N classes, the method at the root,
20,000 calls): N 50/100/200/400 0.48/1.51/4.88/20.00 s (k 1.87), perl
0.00-0.01.  *Sampled*: `find-in-class` 99 % inclusive; `string=*` 39 % and
`equal` 32 % self under `%member-test`.  *Read*: `p-method-call` walks @ISA
again at every call (no inherited cache: #4523, the s534a design), and each
step checks the PATH so far, a list, with `member :test #'equal`: depth^2/2
string compares a call.  At ordinary depths (2-10) this is a constant of
about 1 us a call; it grows with deep component stacks.  *Proposed*: the
visited check as a hash set (the quadratic term), and #4523's cache, whose
hit validation re-reads one link per class (linear in the depth: measure the
cell before and after).  *Owner*: the runtime (`docs/method-lookup-eval-s534.md`).

**F11 -- #6789: a test or a search on a growing object buffer copies it.**
#2881 and #3830 made substr, `=~`, `length` and `defined` read a :strbuf
box LIVE; every other rvalue read of a hash element (an object field) that
holds one goes through `%p-hash-unbox-elem` to the cell's getter, which
answers `(subseq buf 0)` once per append.  `data-buf-index-append`
(`$o{buf} .= "line $_\n"` then `index($o{buf}, "\n", $p)` until no newline)
20k/40k/80k: 0.68/4.78/29.16 s (k 2.72), perl 0.00-0.02; probes with a
truth test `if ($o{buf})` or `$o{buf} eq "x"` after each append: 20k/40k
1.27/4.14 and 1.20/4.27 s, perl ~0.  A raw lexical buffer is linear (the
str-buffer verdict holds the string itself: 0.43 s at 40k).  *Sampled*:
`%p-hash-unbox-elem` 98.5 % inclusive, `vector-subseq` 81 %.  *Two fix
shapes, a CHOICE for the fix batch* (runtime; measured in plain SBCL 2.6.0,
scratchpad `disp.lisp` / `disp2.lisp`): (i) the getter answers a displaced
VIEW instead of the snapshot -- displaced to the buffer's DATA VECTOR, as
the match record's view already is, never to the adjustable buffer: SBCL
registers each array displaced to an adjustable one on its target, and
making one then costs 6.9 / 13.8 / 27.7 / 60.1 us at 1,000 / 2,000 / 4,000 /
8,000 views (quadratic) against 0.05 us on a simple vector; reading through a
view costs `string=` 2.2x and a `char` loop 3.7x (`search` the same), every
consumer that coerces to a simple-string copies it again, and a kept view
pins its data vector (the snapshot it replaces: 1.1 ms a megacharacter);
(ii) the readers that keep nothing (the truth test, `eq` / `ne` / `cmp`,
`index` / `rindex`) take the BOX through the compiler macro substr, m//,
`length` and `defined` already have (`%p-peek-form`, `cl/pcl-runtime.lisp`
15850-15870) and read `%p-live-text`: no emission change, no slower reads;
the cost is one compiler macro and one live arm per reader.

**STATUS 2026-12-22 (s553b): FIXED, shape (ii)**, and the peek reaches a variable
subscript and `$r->{k}` / `$r->[i]`: `data-buf-index-append` 10k/20k/40k
0.37/1.34/6.34 -> 0.01/0.02/0.03 s, `data-buf-eq-append` 0.15/0.37/1.04 ->
0.01/0.02/0.03 s.  Not seen: an element as an operand of `&&` / `||` (5 sites in
233 emitted corpus files; #6789).

**F12 -- #6790: `explain` is quadratic in the references it prints** (rare).
`cl/pcl-test.lisp`'s Dumper keeps the references printed so far in an ALIST
(`*dumper-seen*`) and `assoc`s each new one: `data-test-explain` (N hash
refs) 5k/10k/20k/40k 0.09/0.24/0.81/2.48 s, perl 0.10-0.26 (ratio 0.9 to
9.5); `%assoc-eq` 92 % self.  *Proposed*: an `eq` hash table per call.
`is_deeply` and N `ok`s are linear (PCL faster than perl).

**F13 -- #6791: the regex scanner cache keeps every distinct pattern**
(memory).  `*pcl-scanner-cache*` maps pattern + options to a compiled
scanner and is never cleared; its docstring's premise ("distinct patterns are
bounded") holds for literals, not for a pattern interpolated from data.
Rlive: `retain-regex-distinct` (`/$p/` with a new `$p` each iteration),
`retain-qr-distinct` (`qr/b$_/`) and `retain-split-distinct` (`split /$sep/`)
2k .. 64k: 5.7 .. 181.6 / 184.6 MB live, 2.84 KB a pattern; perl's peak RSS
stays 8 MB.  A qr// object carries its own scanner, so for a qr the entry only
keeps it alive.  *The cap, a CHOICE for the fix batch* (runtime): a hit of an interpolated
pattern costs about 0.06 us over a literal's match (1,000,000 `/$p/`: 0.48
s, the literal 0.42 s), a miss -- a compile -- about 8.7 us; so a cap of C
entries keeps at most C x 2.84 KB and costs one recompile per pattern used
again after its eviction.  A: `clrhash` at C (no per-hit bookkeeping); B: an
LRU (one write per hit, to measure against the 0.06 us).  Either way a qr
object's scanner need not enter the table.  The string-eval
cache has the same shape by design: `retain-eval-distinct` 100 .. 3,200
distinct texts, 0.2 .. 2.7 MB (0.85 KB a text) -- its bound is none.
*At a real size*: 100,000 distinct words matched one by one, about 280 MB.
*STATUS 2026-12-22 (s553a): FIXED: two generations of 4,096 entries*, in the
scanner cache AND in the op memo in front of it (which kept every pattern too).
A alone has the storm: 1,000,000 matches over 4,097 patterns 6.02 s with a
`clrhash` at 4,096, 0.67 s with two generations, 0.51 s with no cap, perl 1.16.
Live heap at 8k/16k/32k/64k: 22.7/22.3/21.2/19.1 MB (before 22.7 .. 181.6), the
same for `qr` and `split`; times linear (k 0.97 / 0.96 / 0.89).  A qr object
still enters the memo (`qr/a$x/` in a loop is not compiled again).  THE
POPULATION: 59 CPAN-D test files and the 472 PWC-A programs hold at most 84
patterns each.

### 6.3 The population: which real files carry each finding's shape

A runtime finding is a SHAPE of code meeting a SIZE of data.  The corpora
give the shapes; none gives production data (6.7).  The shapes were counted
as text (`scratch/s552s/popgrep.pl` of the review's worktree: one regex per
shape, bounded to a line, files under 2 MB) over the populations of section 3
-- Rosetta (2,889 files), PWC-A (19,787), PWC-IN (242), CPAN-R (2,739),
CPAN-D (155,751: the corpus with its closures), PCL's `lib/` (58).  Files /
sites; a text count over-counts a little (a shape in POD or a string) and
under-counts spellings across lines.

| shape | Rosetta | PWC-A | PWC-IN | CPAN-R | CPAN-D | lib/ |
|---|---|---|---|---|---|---|
| `cond-match-g` | 0 / 0 | 7 / 8 | 0 / 0 | 4 / 14 | 111 / 245 | 0 / 0 |
| `each` | 25 / 38 | 184 / 197 | 4 / 4 | 107 / 173 | 2948 / 5591 | 2 / 4 |
| `elem-buf-read` | 4 / 8 | 2 / 2 | 0 / 0 | 35 / 49 | 1527 / 3608 | 0 / 0 |
| `explain` | 0 / 0 | 14 / 17 | 1 / 2 | 31 / 57 | 2137 / 3489 | 0 / 0 |
| `front-subst` | 29 / 41 | 267 / 401 | 3 / 3 | 135 / 289 | 5120 / 12373 | 6 / 18 |
| `interp-self-assign` | 3 / 3 | 229 / 297 | 0 / 0 | 4 / 4 | 297 / 434 | 4 / 5 |
| `keys-scalar` | 16 / 21 | 425 / 530 | 3 / 3 | 82 / 140 | 5461 / 13296 | 4 / 17 |
| `match-gc` | 1 / 2 | 15 / 18 | 1 / 1 | 6 / 142 | 135 / 874 | 0 / 0 |
| `read-append` | 0 / 0 | 0 / 0 | 0 / 0 | 1 / 2 | 56 / 75 | 0 / 0 |
| `readdir-scalar` | 0 / 0 | 8 / 8 | 0 / 0 | 3 / 3 | 123 / 191 | 0 / 0 |
| `rindex-pos` | 0 / 0 | 3 / 3 | 0 / 0 | 2 / 6 | 32 / 133 | 0 / 0 |
| `sprintf-x-list` | 6 / 6 | 1 / 2 | 0 / 0 | 0 / 0 | 2 / 2 | 0 / 0 |
| `sub-append-elem` | 1 / 1 | 1 / 1 | 0 / 0 | 20 / 36 | 565 / 1053 | 0 / 0 |
| `sub-last-append` | 5 / 5 | 10 / 12 | 0 / 0 | 6 / 8 | 705 / 1364 | 1 / 3 |
| `substr-lvalue` | 8 / 11 | 131 / 181 | 0 / 0 | 8 / 28 | 594 / 2418 | 2 / 2 |
| `substr4` | 66 / 84 | 504 / 703 | 5 / 8 | 21 / 55 | 824 / 1959 | 6 / 9 |
| `substr4-front` | 0 / 0 | 37 / 44 | 0 / 0 | 0 / 0 | 187 / 396 | 0 / 0 |
| `vec-set` | 5 / 10 | 11 / 14 | 0 / 0 | 5 / 7 | 176 / 410 | 0 / 0 |

Shapes: `substr4` = `substr($v, A, B, R)`; `substr4-front` = the same at
offset 0 with an empty replacement (consuming a buffer); `substr-lvalue` =
`substr(...) = ...`; `vec-set` = `vec(...) = ...`; `read-append` = `read` /
`sysread` with `length` as the offset; `sub-last-append` = a sub body whose
last statement is a `.=`; `sub-append-elem` = `$self->{k} .=` / `$_[0]->{k}
.=`; `interp-self-assign` = `$s = "$s..."` / `"${s}..."`; `front-subst` =
`$v =~ s/^...//`; `cond-match-g` = a //g match as an `if` / `unless`
condition; `match-gc` = a `/gc` match; `each`; `keys-scalar` = `keys` in a
count or boolean position; `rindex-pos` = `rindex` with three arguments;
`readdir-scalar` = `$x = readdir` / `while (readdir`; `sprintf-x-list` = a
repeated template (`'%s,' x @list`).

### 6.4 The read of `cl/` (section 3's shapes)

Every hit of the brief's shapes in `cl/pcl-runtime.lisp` (50,117 lines),
`cl/pcl-test.lisp` and the sources of the generated three, either turned into
a cell (and then a finding or FINE) or dismissed with what bounds it.

- **`append` / `nconc` / `concatenate` building a result in a loop.**  The
  partial-write family (F1: `p-substr` 4-argument, `%p-read-impl` at an
  offset) is the hit that matters.  Dismissed: `%p-glob-words`'s `nconc` (per
  WORD of the glob pattern: the source), `%pcl-isa-ancestry`'s `nconc` (per
  class of one MRO), `%p-load-unit`'s CHECK / INIT `append` (copies the new
  unit's own few blocks), `%p-split-empty-regex` (once per call).
- **`length` / `nth` / `last` / `nthcdr` on a list per iteration.**
  `sprintf-one` / `p-sprintf` (F5), `%p-readdir-impl` (F9).  Dismissed:
  `p-getpwent` / `p-getgrent` / `p-getprotoent` index the system's list per
  call (quadratic in /etc/passwd's lines: hundreds), `p-aref`'s list arm (a
  list value indexed once), `%p-version-less-p` (a version's parts),
  `p-sort-cmp` / `p-return` / `p-array-fill` (macro expansion: the source).
- **`copy-seq` / `subseq` / `replace` of a whole value per element
  operation.**  F1 (`p-chop-single`, `p-vec-set`, the substr arms), F2 (the
  :strbuf getter's snapshot on leave).  `p-sort` / `p-reverse` copy once per
  call (linear: `data-arr-sort-*`, `data-str-reverse`).
- **A scan of a whole value per call where perl reads a flag.**  #6591
  (`%p-wide-char-p` under `use bytes`: `p-vec`, `p-substr-bytes`, and --
  added to #6591 by this part -- `length` under `use bytes`, a `for ($i = 0;
  $i < length($s); ...)` loop 0.41/0.95/3.09 s at 25k/50k/100k characters,
  perl 0.00); `keys` in a scalar position (F6: `p-keys` builds the vector).
  `p-index` scans from its position (linear; 3.2x perl); `p-rindex` with a
  position takes SBCL's generic `search` (F4).
- **`position` / `find` / `assoc` / `member` over a structure that grows.**
  `p-eval-lex-lookup` (the alist of one eval's captured lexicals: the
  source), `%p-mod-dep-resolves-as-recorded-p` (an `assoc` over one module's
  recorded dependencies, per dependency: tens), `%p-class-sub-known-p` (one
  class's snapshot).  In `cl/pcl-test.lisp`: `%test-deep-referents`
  (`is_deeply`'s seen list, an `assoc` by `string=`) and `%dumper-value`
  (`explain`'s seen list, an `assoc` by `eq`) are per reference over every
  reference seen so far -- the cells `data-test-is-deeply` /
  `data-test-explain` (6.1).
- **A vector grown by one without amortisation.**  Six `adjust-array`
  sites: three double (`%pcl-str-append` 8380, `%p-strbuf-push` 14366,
  `%p-flatten-grow` 16459); `%p-array-grow-discarding` and `%p-array-fill-range`
  size exactly but once per whole-array ASSIGNMENT (O(n) anyway); the tied
  `@_` signature arm grows by one per supplied argument (a call's
  arguments).  `$#a = $i` in a loop: linear (0.26 s for 600,000 elements).
- **`format nil` / `princ-to-string` per element; `intern` / `find-symbol`
  per access.**  Number stringification is a per-value cost (linear:
  `data-str-numify`, `data-str-join`); a symbolic reference interns its name
  per access (the name's length; the stash is a hash table).
- **A hash table hashing a long string per lookup.**  `*p-eval-string-cache*`
  (`equal` on the eval TEXT: perl compiles the whole text too; its bound is
  6.1's `retain-eval-*` rows), the scanner cache keyed on the pattern (the
  pattern's length per look-up; #5063 for an interpolated pattern) -- and
  never cleared: F13.
- **Side tables keyed on a value.**  Every one was read for weakness: F7.
- **Recursion over a list's length.**  None on data: `%p-flatten-list-general`
  recurses into a nested list (its depth), not along one.
- **The regex entry: what is copied per match.**  `%p-store-match` keeps
  the subject (shared, not copied) and copies the register offsets into
  reused vectors; `$&`, `$1` and the rest are derived on first read.  A
  match on a growing string is linear in PCL (`data-re-growing`) and
  quadratic in PERL (its copy-on-write share of the subject breaks at every
  append: 63.6 s at 640,000).
- **The output path.**  `print` to a handle in a loop, `printf`, a
  `$|`-unbuffered handle: the `data-io-*` cells (6.1).
- **The module loader at run time.**  `require` of a loaded module is an
  `%INC` look-up (`data-require-loaded`); N modules loaded: the `use-modules`
  / `require-modules` R cells (6.1), the manifest check per module
  (`docs/caching.md`): directory probes per recorded dependency.

### 6.5 The FINE axes (one line each; a constant ratio is the speed program's)

- Appends: `.=` into a lexical, a hash / array element, an object field, an `our`, a deref, `@_` (`data-str-append-*`), the token spelling `$s = $s . X` on a lexical, `data-concat`: linear, 1.0-2.5x perl.  A string costs 4 bytes a character plus the buffer's doubling headroom (49.5 MB live for 6.4 M characters; perl 6.4 MB): constant.
- String readers: `substr` read, `length`, `index` scanning forward (3.2x), `ord` / `substr` on a wide string (linear; PERL is quadratic there: 102 s at 200k), `tr` counting (14x), `reverse` / `uc` / `lc` / `ucfirst` / `sprintf "%s"` / `x` / `eq` / a missing `index` over 100k characters (`data-str-ops`, 13-24x), numification, `unpack` (linear, 40-124x: #74's template memoization).
- `split //` into characters: k 1.42 against perl's 1.08, the ratio 1.0 to 1.9 up to 1.6 M characters, 959 MB peak against 281; `split` + `join` of words: k 1.35 against 1.09, the ratio 1.4 to 2.4 over 32x.  Allocation and the GC on a growing live heap (the samples: `string`, `replace`, `extend-vector`, `pthread_sigmask`), no function that grows.  Mild exponents of the same kind, PCL at or below perl: `data-hash` (k 1.39, PCL 0.3-0.5x perl), `data-hash-delete` (1.40 against 1.29), `data-hash-iterate` (1.35, 0.3-0.5x), `data-arr-sort-schwartz` (1.34 against 1.22), `data-re-subst-e` (1.31 against 1.10).
- Regexes: `//g` walks with and without captures, the one-branch `\G` lexer, list `//g`, `s///g`, `s///e`, `split` on a regex, a miss, `pos` walks, `tr`: linear, 1.1-6x.  A match on a GROWING string is linear in PCL and quadratic in PERL (`data-re-growing`: 63.6 s at 640k; perl's copy-on-write share breaks at every append).
- Arrays: push / pop / shift / unshift, `splice` at the front, index growth, negative indexes, `$#a` and `scalar(@a)` loop bounds, `delete` / `exists`, sort (string, numeric, a comparator sub, Schwartzian, mixed), map / grep, list returns, `@_` of N arguments: linear, 0.3-4x.  A middle `splice` is quadratic in both (67-91x, constant).
- Hashes: insert, delete, `each`, iteration, slices, nested, `exists` on a miss, `delete` during `each`, 2,000-character keys, `if (%h)` / `scalar(%h)`: linear, 0.3-12x (PCL often faster).  `%h = (%h, k => v)` is quadratic in both.
- Objects: `new` + method, `can` / `isa` (18-29x), AUTOLOAD (7-14x), a method by name in a variable, overloading: linear.
- Calls: recursion to 8,000 deep, `caller` and `die` at depth 4,000, `local` in a loop, closures, a big sort comparator: linear.  A string eval costs about 0.8-0.9 ms an EXECUTION, a new text or the same one (linear; the cached CL text is read and compiled again at each execution: #2191, which the review measured again -- 2,000 x `eval '1 + 1'` 1.87 s, sb-sprof: the SBCL compiler).
- Numbers: integer loops, a sum past 2**64: linear.  `data-num-factorial` / `-fib` grow MEMORY (k 2.0-2.4, time flat at these sizes) BY DESIGN: ns-integers-unbounded keeps the exact integer where perl flattens to a double; its documented hazard, measured once: an unmasked `$h = $h * 33 + ord` over 40k / 80k / 160k characters 0.43 / 0.94 / 2.78 s, perl 0.00.
- I/O: `print` N lines, `<$fh>`, a slurp, `read` in chunks (no offset), `getc`, `seek` + `read`, `:utf8` lines, `eof` loops, N `open` / `close`, record reads (`$/ = \N`), in-memory handles read: linear, 1.3-9x; in-memory handles written 18-26x (linear).
- `local` on a big hash element, a whole big array or hash: linear, PCL faster than perl.
- `require` of a loaded module (an `%INC` look-up): linear, ~13x.  N small modules `use`d or `require`d on a warm cache (leg E2): 20 .. 320 modules 0.06 .. 0.30 s and 0.04 .. 0.34 s, linear.  The test harness: `is_deeply` of N structures and N `ok`s are linear and faster than perl.
- The GC with a growing live heap: `data-gc-live-heap` (a constant 2,000,000-iteration garbage loop beside 200k .. 800k kept elements) -- the ratio's growth is the BUILD of the kept data; the loop's own share grows 0.16 to 0.38 s (k about 0.6).
- Retention, flat: temporary strings, list returns, closures, `local`, one regex matched N times, `eval` + `die`, objects with and without `DESTROY`, a queue, hash churn, a buffer consumed from the front, open + close, `open` without `close` (the handle leaves its block), distinct hash keys (deleted), distinct `sprintf` formats, distinct `pack` templates, the same eval text N times.  `can` with N distinct names grows LESS than perl.  N distinct symbolic package variables (`${"main::v$_"}`) grow in both (perl keeps the globs too): 64,000 of them ran at `a6a4fe53` (+30 MB live; perl +20 MB peak) -- a data point for #6704, whose limit is about 3,500 assigned package variables.

### 6.6 The instrument's limits, as found

- **A run-time cache build is not the axis's first datum.**  The R phase
  runs the compiled program with its own cache directory; a program whose
  FIRST run builds something (the `unpack` template cache, a module's fasl)
  read 6.5 s / 439 MB at its smallest size and 0.6 s at the next.  Every R
  axis now runs one discarded warm-up at its first size, and an axis that
  brings its own modules at EVERY size: leg E's `use-modules` read one
  cold run at 160 modules (the image 5.86 s, the wall 44.6 s with the
  transpiling children) beside a warm 0.14 s at 80, because a run of 5 s or
  more is not repeated; leg E2 re-took the module loader.
- **Growth stops at a PCL net of 5 s.**  A quadratic cell grown to 15 s
  spent its next size on the 120 s timeout; sb-sprof samples the largest
  size whose CPU stayed under 20 s, never a timed-out one.
- **The Rlive view is for retention axes only.**  A data axis keeps its data
  live on purpose (`our $s`, like perl); its live heap is not a finding.
- **perl's own exponent above 1.3 is the ORACLE** (printed as a note): a
  shape quadratic in perl (`s/^(....)//` until empty, `$s = "ab$s"`, a
  middle `splice`, `@a = (@a, $x)`, a match on a growing string) is a
  control, and only the RATIO's growth counts there.
- **The ratio is noisy below 0.2 s of PCL time** (the RATIO flag needs a PCL
  net of 0.2 s): `data-arr-list-ops`'s x2.27 is PCL 0.8x-1.2x of perl around
  parity on a shared box -- not a finding.
- **A shared box** (load 4-14, written at the head and end of each leg's
  log): CPU times carry the load; the exponents, the memory and a ratio that
  GROWS are the findings.  The constant ratios of 6.5 (3.2x, 13-24x, ...)
  are min of 3 on that box, descriptive only: no exclusive bench leg was
  taken, so none is a speed number to quote (the speed program's bench
  is).
- **The population is TEXT** (`scratch/s552s/popgrep.pl`): a shape's files
  and sites, never its data size; the corpora run on their examples, so a
  finding's "real size" is an extrapolation on the cell's own exponent to a
  reference input (1 MB of text, 100,000 records), said as such.

### 6.7 What could not be measured

**NOT YET MEASURED** (the session ended; the continuation's first work):
- **An exclusive bench leg** for any ratio to be quoted as a speed number
  (6.6): none was taken.
- **A cold-cache module load** as an axis (the first run of N modules): one
  datum only (6.6), the first-run family #6710.
- **The soak shape of 6.8** (a proposal for #6786 / #6791, not run).
- **Real data sizes** of the populations (below).

Known limits, by design or listed:
- The real data sizes of real programs: no corpus runs on production data
  (the Rosetta and PWC programs on their examples, the CPAN tests on their
  fixtures).  The ranking is by the reference input (6.2).
- `DESTROY`-timed retention (`DESTROY` runs at exit only: a known limit,
  `docs/not-supported.md`); a filehandle that leaves its block
  (ns-escaping-filehandle): retention by design, not measured here.
- Deep recursion beyond about 15,000 frames (ns-deep-recursion) and the
  thread-local-slot limit of about 3,500 package variables (#6704): known
  limits, not re-measured.
- A quiet-box timing table: every number is CPU time on a shared box; no
  exclusive bench leg was taken.  Every finding's perl time is at or near
  0.00 s, so the findings are stated as exponents and seconds, never as a
  ratio.
- The module loader on a COLD cache (a program's first run): the R phase
  discards it by design; leg E's one cold datum (160 fresh modules, 44.6 s
  of wall time, most of it the transpiling children) belongs to the
  first-run family (#6710), not measured as an axis here.

### 6.8 Why the soak test did not see F7 (#6786) or F13 (#6791)

The soak (`docs/soak-test.md`; exit criterion 3 met on the server's second
hour by the proposed criterion) is blind to this class because none of its
programs RUNS the shapes:

| program | a scalar `//g` (or `/gc`) on a fresh `my` | an `each` left early | a pattern built from data |
|---|---|---|---|
| `server.pl` (200 requests a second) | no: one `m{...}` without `/g` per request | no `each` | no: literal patterns only |
| `logproc.pl` (5,000 lines a second) | no: two literal matches without `/g`, one `s/\d+/N/g` (a substitution, not a scalar match) | no (the word appears in a comment) | no |
| `objchurn.pl` | no regex | no `each` | no |

So the live heap had nothing to grow by.  How fast it WOULD grow: F7 keeps
about 1 KB per abandoned scalar of a 100-200 character line (the /gc lexer
probe: +1.1 KB a call on a 250-character string), F13 2.84 KB per distinct
pattern, an abandoned `each` on a 20-key hash about 2 KB.  Criterion 3's
bound is 20 kB a minute, so the soak would FAIL at about 20 leaked scalars,
7 new patterns or 10 abandoned iterators A MINUTE -- at the server's 200
requests a second, a leak on one request in 600 is enough.

**A proposal for the task (not a change, #6786 / #6791 carry it): one added
request shape in `server.pl`** -- parse the request's query string with a
lexer sub on a fresh lexical, route by a prefix pattern built from the
request, and look up one header with an `each` that stops at the match:

```perl
sub parse_query { my $q = shift; my %f;
    while ($q =~ /\G(\w+)=(\w*)&?/gc) { $f{$1} = $2 }        # F7: pos stays set (a /gc miss keeps it)
    return \%f }
my $route = $path =~ /^\Q$user\E\// ? 'own' : 'other';      # F13: one pattern per distinct $user
while (my ($k, $v) = each %$hdr) { last if $k eq 'host' }  # F7: the iterator left early
```

with `server-client.pl` sending `/u<id>/...?a=1&b=2` and a growing `<id>`.
Under perl the floor stays flat; under PCL today the hour fails criterion 3
by about three orders of magnitude, and it passes once #6786 and #6791 are
fixed -- so the shape is the soak-level bar for both.

## 7. Part 4: real programs with multiplied input (s555a)

Base `2291c6ac0` (generation v2-23200), 2026-12-25.  A measurement, no fix.
Parts 1 to 3 grow ONE axis of a program written for it.  This part takes
other people's programs that read input (PWC-IN 242, PWC-FED 298) and
multiplies the INPUT: which causes does ordinary code meet by itself?

### 7.1 The method

1. A program is given its own input times k by a mechanical rule: a list of
   arguments or lines repeated, or repeated with counted values; a long
   argument repeated; a number multiplied.  A program with no such input has
   ONE literal list, string or number of its text multiplied (the factor
   comes from the environment, so the text is compiled once).
2. The rules are chosen on PERL's runs alone: a rule counts when perl
   succeeds at three sizes or more and its time or its output changes.
3. Sizes 1, 8, 64, 512, and 4096 where cheap (2 to 32 for programs whose
   work is exponential); then 8 and 64 times the top for rows still small.
4. perl and PCL run in the confinement of the corpus runner, perl under 1.5
   GB, PCL with its 1 GB heap; the clock is 60 s for perl, 120 s for PCL.
5. CPU seconds, best of 3 (perl) and of 2 (PCL, warm), NET of the same
   program's run at size 1; the exponent is `tools/scaling-probe.pl`'s.
6. (a) = PCL's exponent over perl's by more than 0.3 at the last step;
   (b) = PCL more than 20 times perl at the largest size, without (a);
   (c) = the output is right at size 1 and differs at a larger size;
   (d) = PCL does not finish where perl does.
7. The box was shared: load 5.7 to 23.3 (median 8.3) over the measuring
   legs.  Seconds are descriptive; the lists were taken again (7.4).

### 7.2 What was measured

| | programs / pairs |
|---|---|
| rows of the two samples (some programs are in both: 367 distinct) | 540 |
| already different from perl at size 1, not measured | 13 |
| no rule scales them | 163 |
| scalable: rows / distinct programs | 364 / 300 |
| (program, rule) pairs measured | 512 |
| of these, PCL's net time grows past 0.04 s at the largest size | 168 |
| pairs taken 8 and 64 times further (still small, output equal) | 238 |

Over the 170 pairs of the main run with a ratio: 32 at or under perl's time,
105 up to 5 times, 13 up to 10, 8 up to 20, 12 above 20 (8 of them in list
(b), the others in (a)).  Most programs of
these samples do little work per input item, so 339 of 512 pairs are flat
even at the largest size: they say nothing about scaling.

### 7.3 The lists

**(d) not finished, 7 programs.**

| program, rule | at | perl | cause |
|---|---|---|---|
| PWC-FED 00639 number | x512, heap | 0.22 s | exact integers: ns-integers-unbounded |
| PWC-FED 01011 number | x512, heap | 1.9 s | the same |
| PWC-FED 06185 repeat-count | x512, heap | 0.93 s, 811 MB | the 1 GB heap: #5518 |
| PWC-FED 02963 repeat-count | x262144, heap | 3.2 s, 1.4 GB | `split //` of the whole input: #5518 |
| PWC-FED 01546 number | x262144, heap | 1.5 s, 112 MB | a string built by `.=` and returned, 4 bytes a character: #5518, with #8110 |
| PWC-IN 07466 string1 | x4096, heap | 0.04 s | a void `map` keeps its values: **#8114** |
| PWC-IN 02942 string1 | x512, over 120 s | 0.01 s | a string eval of one long expression: #5891, #6742 |

**(a) worse exponent, 5 pairs; 3 are findings of growth.**

| program, rule | exponent PCL / perl | at the top | cause |
|---|---|---|---|
| PWC-FED 00504 number | 3.6 / 2.4 | 50.6 s / 2.1 s | ns-integers-unbounded |
| PWC-FED 00533 repeat-count | 2.6 / 0.4 | 6.3 s / 0.02 s | the same (`use integer`) |
| PWC-FED 02512 lines-count | 1.7 / 1.1 | 3.1 s / 0.05 s | `.=` into a string that leaves its sub: **#8110** |
| PWC-FED 04421 repeat-count | 2.0 / too small | 5.4 s / 0.25 s | all pairs through `unpack "%64b*"`: #74, a constant (50 us a call, perl 0.25) |
| PWC-FED 00470 number | -- | 2.0 s / 0.4 s | exponential work, three sizes only: no finding |

One more at the larger sizes, PWC-FED 00290 (1.5 / 1.1), where PCL takes half
of perl's time: no finding.

**(b) above 20 times perl, 9 programs.**

| program, rule | ratio | cause |
|---|---|---|
| PWC-FED 07423, 00928 number | 23 to 32 | a string built from the BACK: **#8113** (quadratic in perl too; 07423 at x262144: 85 s / 2.7 s) |
| PWC-FED 04252 repeat | 21 | ns-integers-unbounded |
| PWC-IN 06257 list2-repeat | 24 | Data::Dumper on thousands of small lists: perl's is XS, PCL's is the Perl half |
| 00475 repeat, list1-count (in both samples) | 22 | an `s///` whose pattern is interpolated is translated at every call: #5063 (by a reduction, not by a profile: about 42 us, a literal pattern 3.5 us, perl 1.4); then Data::Dumper |
| PWC-FED 01845 number | 74 (0.35 s / 0.005 s) | `'0' x N` with N in the millions: 4 bytes a character; linear |
| PWC-IN 00220 number3, 01226 number2, 00360 list2-count | -- | under the floor of the clock, or a lost reading at size 1: no finding |

The groups of two or more programs in (b): #8113, by two authors on the same
challenge, and Data::Dumper (10 to 14 times perl's XS over five shapes of
data, 40,000 items 1.2 to 1.9 s; no task: `docs/speed-low-hanging-review-s540.md`
names it as one of its two exceptions).

**(c) the output differs only at a larger size: 26 pairs, 18 programs.**
Every pair was read to its cause.

| cause | pairs | programs | key |
|---|---|---|---|
| an exact integer where perl has gone over to a double (or wraps, under `use integer`) | 13 | 00504 00533 00639 01011 (in both samples) 01325 01910 04005 04252 08697 | ns-integers-unbounded |
| `&` between two digit STRINGS (`@ARGV`) is numeric | 5 | 03260 03488 09632 | ns-number-flag |
| a regex with `(?{ })` / `(??{ })` | 4 | 00467 01932 | ns-regex-code-blocks |
| recursion past about 15,000 calls | 2 | 00243 04569 | ns-deep-recursion |
| List::Util `product` / `sum` / `sum0` of numeric STRINGS: perl adds up in doubles, PCL exactly | 1 | 01156 | **#8111** (new, silent) |
| a chain of `goto &sub` past about 7,660 hops | 1 | 01662 | **#8112** (listed; the depth in the list is wrong) |

How the first row was checked: at x8 and x64 all 576 of perl's answers of
00533 are PCL's exact product wrapped to 64 bits and divided; in 08697 rows
0 to 120 are exact in PCL and 69 of them are inexact in perl; in the others
every differing number is perl's 15-digit rounding of PCL's integer, or
`Inf` where the integer is past a double.  ns-number-flag is worth a second
look by the owner: three authors each summed `$x & $y` over pairs of `@ARGV`,
and from two-digit arguments on perl gives them its STRING operator.

**The causes, new and old.**

- **#8110** (ordinary by size): `.=` in a loop is quadratic once the finished
  string leaves as a value (`return $s`, `push @o, $s`, `f($s)`, ...):
  160,000 appends 20.5 s, perl 0.02.  2 programs (02512, 01546).
- **#6950, wider than its text**: `$s = $s . X` and `$s = "${s}X"` at file
  level are quadratic as soon as the program holds ONE other use of `$s` (a
  later match, a reset, `\$s`): 40,000 appends 2.0 to 3.2 s, alone 0.1 s.
  Found by a reduction; 1 of the 540 programs writes the shape.
- **#8114** (ordinary by size): `map { $s .= $_ } @l;` in void context keeps
  every value: 20,000 elements exhaust the heap.  1 program.
- **#8113** (rare), **#8111** (rare, silent), **#8112** (rare): above.
- Known and met again: ns-integers-unbounded 9 programs, #5518 3, #74 1,
  #5891 / #6742 1, #5063 1.

### 7.4 The repeat, and what the numbers cannot carry

**The repeat.**  The fifteen rows of the lists of the main run were taken a
second time (load 11.9 to 19.2).  The same five did not finish and the
exponents held (3.2, 2.3, 1.8, 2.2 in the order of the table).  The ratios
move by a third: 17 to 32 for the two rows of #8113, 14 for 04252, 17 for
04421 and for 06257, 60 for 02512; "20" is a line drawn in noise, the
causes are not.

**A flaw found by the repeat, and repaired.**  PWC-IN 02468 stood in list (a)
and no reduction showed its cause.  The warm-up had run in another work
directory than the measured runs, and PCL's script cache depends on it: the
first measured run of a pair was a compile.  The best of two hid that, except
where the compile took more than 1.5 s.  45 pairs were measured again; 02468
left the list and PWC-FED / PWC-IN 00475 came in (its growth had been
subtracted away).

**What the numbers cannot carry.**

- **Not covered**: 163 rows that no rule scales (81 have no input and no
  literal to multiply, 72 give the same work whatever the input, 22 ran in
  perl at under three sizes, 6 other; a row can have two reasons); the 13 that
  already differ; programs that read files or a data structure of their own.
- **Not covered by the rules**: repetition keeps the number of DISTINCT items
  small in the `repeat` rules, so a cost per distinct hash key or per
  distinct regex shows only under the `-count` rules.
- A string eval's transpile runs in a process the CPU clock does not count.
  No finished pair over a second had a wall time above 3 times its CPU time;
  the one timeout above is such a program.
- The first run of a text (transpile, compile) is not in any number here.
- The size at which a program dies is known only to a factor of 8.

### 7.5 Worth keeping as an instrument?

Yes, as a rare one: once per fresh draw of a kind-2 sample, not per round.
Five tasks came from 300 programs, two of them ordinary shapes that the 129
single-axis cells of Part 3 had not met, because there each buffer stays
where it was built.  Most of the time went into the pairs that are flat.  It
would take: the input rules and the size ladder moved into
`tools/rosetta-corpus` as a verb (`scale`), beside its confined runner; the
chosen rule per program kept in a baseline, so that a run measures only the
168 pairs that grow (all 512 took 48 minutes); the 26 known differences
keyed like the board's rows.  The reading of the lists stays by hand: no
exponent tells `ns-integers-unbounded` from a defect.  NOT BUILT.

## 8. Fixes of s557k (2027-01-01): four walks, emission byte-identical

`pl2cl` alone, CPU seconds and peak MB, base = main 100202923, one run each on
a shared box (load 17-20).

| cell | sizes | base | tree | k time | k memory |
|---|---|---|---|---|---|
| `subs` | 300 / 600 / 1200 | 3.18 / 6.77 / 18.45 s; 94 MB | 2.52 / 4.43 / 7.83 s; 80 MB | 1.36 -> 0.91 | 0.99 -> 0.98 |
| `expr-concat` | 150 / 300 / 600 | 0.86 / 1.66 / 5.27 s; 71 / 123 / 439 MB | 0.67 / 0.87 / 1.29 s; 61 / 67 / 84 MB | 1.81 -> 0.94 | 2.29 -> 1.17 |
| `my-decls` | 125 / 250 / 500 | 1.02 / 2.07 / 5.30 s; 74 / 149 / 635 MB | 0.97 / 1.46 / 2.67 s; 60 / 68 / 93 MB | 1.38 -> 1.05 | 2.45 -> 1.43 |
| ternary with a parenthesis per level | 100 / 300 / 500 / 1000 | 1.7 / 12.8 s / over 3 GB / - ; 131 / 1,453 MB | 0.9 / 1.6 / 2.8 / 7.4 s; 72 / 125 / 220 / 602 MB | | |
| Regexp::Common::zip (735 operators) | | 15.3 s, 853 MB | 5.1 s, 114 MB | | |

- **#5661**: `_promote_captured` was linear already (s552f, s555m).  What was
  left in the cell was `_effective_pkg`, 46 % at 1,200 subs: a walk over every
  statement before a sub, per sub.  It reads the kept list of s552f's
  `postderef_qq` reader (`_children_before`), the second reader of #6743 there.
- **#6742**: `_next_op` takes the next operator from a kept LEVEL of the run
  (the operators of its highest precedence): one scan per precedence, where
  there was one per operator.
- **#213, the printer's half**: `CLForm` writes into one list of pieces, and
  "does this form fit on the line" stops reading at the line's width.
- **#7572**: the parser was 4 % of it.  Beside the printer, `gen_tree_val_form`
  printed its whole operand at every level to look for a match in it
  (`_holds_match_op` reads the form and remembers), and
  `_blank_string_innards` split the unit's text into single characters.
  The answers are dropped when a form is rewritten in place, which only
  `Pl::CLForm::rewrite` does (#9181, s557v).  The other cure, a fingerprint of
  the form (its length, its children's addresses) beside the answer, does not
  see an edit two levels down unless every level is checked again at every ask:
  0.39 s of 2.25 s at 300 levels and 5.2 s of 14.3 s at 1,000, against 0.00 and
  0.01 s (a loaded box).
- **Not touched: the text itself** grows with the square of the depth, because
  each level is indented (#213's other half, the owner's decision): 21 MB at
  1,000 levels, 51 KB without the indentation.  It is what is left of the
  memory exponents above and of most of the 7.4 s.
