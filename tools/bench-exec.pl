#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# bench-exec.pl — execution-speed comparison of PCL (v2) vs Perl, STARTUP
# SUBTRACTED.  Measures only the time spent running the benchmark's hot loop,
# not process startup, parsing, or fasl load.
#
#   perl tools/bench-exec.pl                 # run all benches, best-of-5
#   BENCH_K=3 perl tools/bench-exec.pl       # best-of-3 (faster, noisier)
#   perl tools/bench-exec.pl intloop fib     # only benches whose name matches
#
# METHOD (why the numbers are fair):
#   Each bench runs twice per engine — once with a BIG iteration count and once
#   with a SMALL one — where N is read at RUN TIME from $ENV{N}, so the compiled
#   code is byte-identical between the two runs.  exec = t(big) - t(small)
#   therefore cancels, for BOTH engines equally: process startup, Perl parse /
#   PCL SBCL-compile, and fasl/core load.  What remains is the loop itself.
#   Best-of-K (minimum) suppresses scheduler noise.
#
#   PCL is run against a saved SBCL core with cl/pcl-runtime.lisp baked in
#   (built fresh here, removed on exit) so runtime compilation (~1.2 s) is not
#   timed.  The per-program loop still compiles at load, but that cost is in
#   BOTH the big and small runs, so it subtracts out.
#
# EVERY ROW IS VERIFIED BEFORE IT IS TIMED (task #814, s459am).  A run that
# CRASHES is fast, and a subtraction of two crashes is 0.0000 — so without a
# correctness check the table's most attractive number is its least trustworthy
# one.  Each row therefore runs both engines once at N_big and compares stdout;
# a mismatch or a non-zero PCL exit prints BROKEN and the row is NOT timed.
# That is exactly how the regexg row was reading 0.0009 s / 0.01x: it ran on
# SBCL's 2 MB default control stack (this file was a SEVENTH SBCL runner
# hand-writing its own option string — the #324 drift, see tools/lib/PCLSbcl.pm)
# and died in `'a' x 200000` identically at N=5 and N=0.  The command line now
# comes from PCLSbcl like every other runner's, and #880 fixed the p-str-x
# stack blowup underneath it.
#
# EXTENDING: add a row to @benches: [ name, perl-source, N_big, N_small ].
#   Use the $HN prefix so the hot loop reads a lexical $n, never %ENV.  Keep the
#   source valid Perl that also transpiles under PCL — the verification pass
#   tells you at once if it does not.  N_big must make the row's own work large
#   against the ~1 s constant term both runs pay (SBCL compiles the program at
#   load): a signal below the run-to-run spread subtracts to noise.
use v5.30;
use strict;
use warnings;
use Time::HiRes qw(time);
use File::Temp qw(tempfile);
use File::Basename qw(dirname);
use Cwd qw(abs_path);

my $ROOT;
BEGIN { $ROOT = dirname(dirname(abs_path($0))) }
use lib "$ROOT/tools/lib";
use PCLSbcl qw(sbcl_prefix_str);

my $PL2CL = "$ROOT/pl2cl";
my $RT    = "$ROOT/cl/pcl-runtime.lisp";
my $K     = $ENV{BENCH_K} // 5;                 # best-of-K
my @only  = @ARGV;                              # optional name filters

# Hoist $ENV{N} into a lexical ONCE so the hot loop never touches %ENV.
my $HN = 'my $n = $ENV{N};';

# name => [perl-source, N_big, N_small]
my @benches = (
  ['intloop+=', "$HN my \$s=0; for (1..\$n) { \$s += \$_ } print \"\$s\\n\";",            5_000_000, 0],
  ['intloop=',  "$HN my \$s=0; for (1..\$n) { \$s = \$s + \$_ } print \"\$s\\n\";",        5_000_000, 0],
  ['cfor',      "$HN my \$s=0; for (my \$i=0; \$i<\$n; \$i++) { \$s = \$s + \$i } print \"\$s\\n\";", 5_000_000, 0],
  # ---- THE ARITHMETIC-OP ROWS (task #1514, s473r) -------------------------
  # `arith` carries #1514's own loop: three binary ops, an int() and a `%` in
  # one statement over a raw-numeric slot.  It exists because intloop/cfor
  # measure `+` alone, and `+`/`*` were ALREADY open-coded at their call sites
  # (hand-replacement: replacing p-+/p-* with CL + and * moves the row 0.8 %) —
  # so the standing rows were blind to int(), `/` and `%`, which is where that
  # loop's time actually was.  `useint` is the SAME arithmetic under `use
  # integer`, the pragma that wraps every operand in p-int; the bar is that it
  # is not SLOWER than `arith` (it was 1.5x slower when #1514 was filed).
  ['arith',     "$HN my \$s=0; for my \$i (1..\$n) { \$s = (\$s * 3 + int(\$i / 7)) % 1000003 } print \"\$s\\n\";", 3_000_000, 0],
  ['useint',    "use integer; $HN my \$s=0; for my \$i (1..\$n) { \$s = (\$s * 3 + \$i / 7) % 1000003 } print \"\$s\\n\";", 3_000_000, 0],
  ['arrhash',   "$HN my (\@a,\%h,\$s); for (1..\$n) { \$h{x}=\$_; \$a[3]=\$_+1; \$s=\$s+\$h{x}+\$a[3] } print \"\$s\\n\";", 2_000_000, 0],
  # A COMPUTED hash key: `my $k = …; $h{$k}++` in a loop (task #995).  The
  # arrhash row above uses a LITERAL key, so it cannot see the shape this row
  # exists for — a per-iteration `my` whose only "write" is being a subscript.
  # Until s466bd VarAnnotator read `$h{$k}++` as a write to $k and boxed it:
  # one make-p-box + one box-set per iteration (15.4 % + 8.1 % of an
  # sb-sprof profile of exactly this program).  The row is the metric for
  # that class of false positive; keep the key STRING-valued, since a raw
  # string slot is the verdict the fix restores.
  ['arrhash-k',  "$HN my (\%h,\@a); for my \$i (1..\$n) { my \$k = \"k\" . (\$i % 500); \$h{\$k}++; push \@a, \$i } print scalar(keys \%h), \" \", scalar(\@a), \"\\n\";", 600_000, 0],
  ['fib(27)x',  "$HN sub fib { my \$m=shift; \$m<2 ? \$m : fib(\$m-1)+fib(\$m-2) } my \$r=0; \$r=fib(27) for 1..\$n; print \"\$r\\n\";", 30, 0],
  # Multi-statement recursive sub: exercises the sub-body :void regime
  # (task #60) — fib above coalesces to a single-statement body and skips it.
  ['gcdrec',    "$HN sub gcd { my (\$x,\$y)=\@_; return gcd(\$x-\$y,\$y) if \$x>\$y; return gcd(\$x,\$y-\$x) if \$x<\$y; \$x } my \$r=0; \$r += gcd(\$_ % 97 + 1, 89) for 1..\$n; print \"\$r\\n\";", 100_000, 0],
  # ---- THE EXPLICIT-`return` ROWS (task #1046, s469bh) ---------------------
  # Every row above ends its subs in an IMPLICIT tail expression (fib) or in
  # `return … if …` statement MODIFIERS (gcdrec) — and neither shape reaches
  # the `tail-return` transform (Pl/Passes.pm; Parser2 _lower_body_regime), so
  # the standing bench was BLIND to the return protocol: #994 measured ~31 %
  # on an explicit tail `return` in a one-off scratch instrument and no row
  # here could see it.  These four are the twins that can: each ends its sub
  # in a plain `return EXPR` that IS the body's last statement.
  #
  # They are METRICS, not targets — never tune the runtime for one.  The way
  # to read them is a PCL_OPT A/B of the same tree, which the transpile picks
  # up from the environment:
  #     perl tools/bench-exec.pl fibret gcdret subret methret
  #     PCL_OPT=-tail-return perl tools/bench-exec.pl fibret gcdret subret methret
  # fib/fibret and gcdrec/gcdret are ALSO a cross-row pair, but the two rows
  # differ in more than the return (fibret's body is two statements), so the
  # PCL_OPT A/B is the attributable number and the twin is context.
  ['fibret',    "$HN sub fibret { my \$m=shift; return \$m<2 ? \$m : fibret(\$m-1)+fibret(\$m-2) } my \$r=0; \$r=fibret(27) for 1..\$n; print \"\$r\\n\";", 30, 0],
  # gcdrec's twin: same algorithm, but the BASE case is the guarded block and
  # the RECURSION is the body's last statement, so the tail `return` is the
  # exit taken on every recursive step instead of once per chain.  The shape
  # was chosen by measurement, not taste: the obvious spelling (two `if
  # (…) { return gcd… }` blocks and a trailing `return $x`) leaves the
  # recursive returns NON-tail and the row then reads -0.0 % under
  # PCL_OPT=-tail-return — it measures the transform not firing.  A row must
  # be able to see what it exists for; gcdrec (the modifier spelling) is
  # still here as the twin that does not reach the transform at all.
  # Unlike fibret this sub takes its parameters through `my (…) = @_`.
  ['gcdret',    "$HN sub gcdret { my (\$x,\$y)=\@_; if (\$x==\$y) { return \$x } return \$x>\$y ? gcdret(\$x-\$y,\$y) : gcdret(\$x,\$y-\$x) } my \$r=0; \$r += gcdret(\$_ % 97 + 1, 89) for 1..\$n; print \"\$r\\n\";", 100_000, 0],
  # A PLAIN (non-recursive) sub call in a loop: the per-call protocol with
  # nothing else in it — no recursion depth, no method dispatch.  3M calls
  # puts perl at ~0.9 s, well above the ~1 s constant term's spread.
  ['subret',    "$HN sub add1 { my \$x = shift; return \$x + 1 } my \$s=0; for my \$i (1..\$n) { \$s += add1(\$i) } print \"\$s\\n\";", 3_000_000, 0],
  # The same protocol behind an ANONYMOUS sub called through a code ref
  # (s539d, #233): the anon wrapper's frame is the one `caller` inside a
  # closure reads, so its per-call cost is measured on its own row.
  ['anoncall',  "$HN my \$f = sub { \$_[0] + 1 }; my \$s=0; \$s = \$f->(\$s) for 1 .. \$n; print \"\$s\\n\";", 3_000_000, 0],
  # The same two shapes called with an ARRAY (s552h, #6708): a call through a
  # reference now spreads an array itself when the function is the RUNTIME's
  # (a Lisp lambda list), so it asks which kind of function it holds.  A
  # perl NAMED sub answers at once (it is a closure); a non-capturing
  # ANONYMOUS sub pays the question (a closurep test, the argument scan and
  # the function's name) -- these two rows are where that shows.
  ['refarr',    "$HN sub add2 { \$_[0] + \$_[1] } my \$f = \\&add2; my \@a = (1, 2); my \$s=0; \$s += \$f->(\@a) for 1 .. \$n; print \"\$s\\n\";", 3_000_000, 0],
  ['anonarr',   "$HN my \$f = sub { \$_[0] + \$_[1] }; my \@a = (1, 2); my \$s=0; \$s += \$f->(\@a) for 1 .. \$n; print \"\$s\\n\";", 3_000_000, 0],
  # The same protocol behind a METHOD call, which is ~15x a plain call
  # (section 7 of docs/faster-codegen-suggestions.md) — so N is smaller and
  # the return's share of the row is correspondingly smaller.  That contrast
  # against subret is the point: it says how much of a dispatch-heavy program
  # the return protocol can be.
  ['methret',   "$HN package C; sub new { bless { v => \$_[1] }, \$_[0] } sub bump { my \$self = shift; return \$self->{v} + 1 } package main; my \$o = C->new(1); my \$s=0; for my \$i (1..\$n) { \$s += \$o->bump } print \"\$s\\n\";", 1_000_000, 0],
  # ---- THE INHERITED-DISPATCH ROWS (s534a, task #582) ----------------------
  # methret's method is defined in the object's OWN class, which is the one
  # shape the own-class method cache (s473s) answers -- so until these rows
  # the table had no inherited call at all, and "method calls are about par
  # with perl" was true of exactly one shape.  Same callee, same loop as
  # methret; only WHERE the method lives changes:
  #   methinh   the method one @ISA level up (B isa A);
  #   methinh3  three levels up (D isa C isa B isa A) -- PPI's Token ->
  #             Element chains are 2-4 deep;
  #   methpoly  ONE call site over objects of four sibling classes that all
  #             inherit the method -- PPI's shape, where one `->` sees many
  #             classes;
  #   ovlbool   a boolean test of an object whose `bool` overload is two
  #             levels up (PPI::Token::Word isa PPI::Token isa PPI::Element,
  #             which overloads bool).
  # docs/method-lookup-eval-s534.md has what each costs and why.
  ['methinh',   "$HN package A; sub new { bless { v => \$_[1] }, \$_[0] } sub bump { my \$self = shift; return \$self->{v} + 1 } package B; our \@ISA = ('A'); package main; my \$o = B->new(1); my \$s=0; for my \$i (1..\$n) { \$s += \$o->bump } print \"\$s\\n\";", 1_000_000, 0],
  ['methinh3',  "$HN package A; sub new { bless { v => \$_[1] }, \$_[0] } sub bump { my \$self = shift; return \$self->{v} + 1 } package B; our \@ISA = ('A'); package C; our \@ISA = ('B'); package D; our \@ISA = ('C'); package main; my \$o = D->new(1); my \$s=0; for my \$i (1..\$n) { \$s += \$o->bump } print \"\$s\\n\";", 1_000_000, 0],
  ['methpoly',  "$HN package A; sub new { bless { v => \$_[1] }, \$_[0] } sub bump { my \$self = shift; return \$self->{v} + 1 } package P1; our \@ISA = ('A'); package P2; our \@ISA = ('A'); package P3; our \@ISA = ('A'); package P4; our \@ISA = ('A'); package main; my \@o = (P1->new(1), P2->new(2), P3->new(3), P4->new(4)); my \$s=0; for my \$i (1..\$n) { \$s += \$o[\$i % 4]->bump } print \"\$s\\n\";", 1_000_000, 0],
  ['ovlbool',   "$HN package A; use overload 'bool' => sub { 1 }, fallback => 1; sub new { bless { v => \$_[1] }, \$_[0] } package B; our \@ISA = ('A'); package C; our \@ISA = ('B'); package main; my \$o = C->new(1); my \$s=0; for my \$i (1..\$n) { \$s++ if \$o } print \"\$s\\n\";", 1_000_000, 0],
  ['collatz',   "$HN my \$c=0; for my \$i (1..\$n) { my \$m=\$i; while (\$m>1) { \$m = \$m%2 ? 3*\$m+1 : \$m/2; \$c++ } } print \"\$c\\n\";", 300_000, 0],
  # N_big was 100_000 until s461aq (#881): 100k appends is ~0.003 s of perl and
  # ~0.005 s of PCL, both far under the run-to-run spread of the ~1 s constant
  # term both runs pay to compile the program — so the row's own ratio was a
  # ratio of two noise samples (it printed 1.00x, 1.64x and 1.79x in three
  # consecutive runs of the SAME two trees).  20M puts perl at ~0.5 s.  This is
  # the same N_big rule regexg was fixed under (#814): the row's work must be
  # large against that constant term or the subtraction measures nothing.
  ['strcat',    "$HN my \$s=''; for (1..\$n) { \$s .= 'x' } print length(\$s), \"\\n\";", 20_000_000, 0],
  # pack/unpack: perl's is C (pp_pack.c); PCL's is the TRANSPILED pure-Perl
  # oracle (cl/pack-impl.pl → cl/pcl-pack.lisp), which re-parses the template
  # string per call — expect a big ratio; this row tracks oracle overhead,
  # not codegen quality.  Small N accordingly.
  ['pack',      "$HN my \$s=0; for (1..\$n) { \$s += length(pack('N n C a3', \$_, \$_ % 65536, \$_ % 256, 'abc')) + length(pack('V d', \$_, \$_ * 1.5)) } print \"\$s\\n\";", 20_000, 0],
  ['packunpk',  "$HN my \$s=0; for (1..\$n) { my (\$x,\$y,\$z) = unpack('N n C', pack('N n C', \$_, \$_ % 65536, \$_ % 256)); \$s += \$x + \$z } print \"\$s\\n\";", 20_000, 0],
  # The runtime paths the s413 Lisp de-duplication touched (#387 families 13,
  # 21, 23, 37, 42, 46): array fill, slices, an overloaded binop, symbolic
  # refs, slice assignment.  A/B these HEAD-vs-tree when editing those.
  ['arrfill',   "$HN my \@a; my \$s=0; for (1..\$n) { \@a = (1..20, \$_); \$s += \@a } print \"\$s\\n\";", 200_000, 0],
  ['slices',    "$HN my \@a = (1..50); my \%h = map { \$_ => \$_ } 1..50; my \@k = (1..10); my \$s=0; for (1..\$n) { my \@v = \@a[1..5]; my \@w = \@h{\@k}; \$s += \$v[0] + \$w[9] } print \"\$s\\n\";", 200_000, 0],
  ['sliceasgn', "$HN my \@a = (1..20); my \%h; my \$s=0; for (1..\$n) { \@a[1..3] = (7,8,9); \@h{'a','b'} = (\$_, 2); \$s += \$a[2] + \$h{a} } print \"\$s\\n\";", 200_000, 0],
  # `my @c = @src` — a WHOLE-ARRAY copy into a fresh lexical, the commonest
  # list assignment there is, and until s463av (#981) no row covered it: the
  # slice rows assign 5 and 10 elements, which is too few for the destination's
  # growth to show against their hash traffic.  At 50 it is 20 % of the shape
  # (measured both ways at the #981 fix).  50 elements x 1e6 puts perl at
  # ~0.74 s, comfortably above the ~1 s constant term's spread.
  ['listcopy',  "$HN my \@src = (1..50); my \$s=0; for (1..\$n) { my \@c = \@src; \$s += scalar(\@c) } print \"\$s\\n\";", 1_000_000, 0],
  # `push @a, SCALAR` on a LOCAL array, on its own (task #996 A3, s469bh).
  # arrhash-k pushes too, but under a hash increment that dominates it, so
  # no row could price the append.  The array is never referenced, never
  # passed whole, never captured — the shape A3's facts are about.
  ['pushloc',   "$HN my \@a; for my \$i (1..\$n) { push \@a, \$i * 2 } print scalar(\@a), \" \", \$a[0], \" \", \$a[-1], \"\\n\";", 2_000_000, 0],
  # The two CLASSIC sort comparators (task #996 A5, s469bh): 50 elements
  # sorted N times.  perl's sort is a mergesort with an inlined `<=>` /
  # `cmp`; PCL's runs the emitted comparator lambda per comparison, through
  # a `catch :p-return`, a *wantarray* bind and — under raw element storage —
  # TWO make-p-box calls per comparison, since p-sort boxes each raw element
  # before it hands the pair to the block.  ~50*log2(50) ≈ 280 comparisons
  # per sort, so 20k sorts is ~5.6M comparisons: comfortably above the ~1 s
  # constant term both runs pay.  The list is rebuilt inside the loop
  # because sort returns a COPY and the source must not become pre-sorted.
  ['sortnum',   "$HN my \@src = map { (\$_ * 37) % 101 } 1..50; my \$s=0; for (1..\$n) { my \@x = sort { \$a <=> \$b } \@src; \$s += \$x[0] + \$x[49] } print \"\$s\\n\";", 20_000, 0],
  ['sortstr',   "$HN my \@src = map { \"k\" . ((\$_ * 37) % 101) } 1..50; my \$s=0; for (1..\$n) { my \@x = sort { \$a cmp \$b } \@src; \$s += length(\$x[0]) + length(\$x[49]) } print \"\$s\\n\";", 20_000, 0],
  # READ-ONLY foreach over an ARRAY (task #862 ARM A, the boxed-aggregates
  # design's §4.4 proven arm).  The loop variable aliases each element, which
  # under raw element storage PROMOTES every slot to a box — once, but
  # promotion is monotone, so the array then pays box indirection on every
  # later read forever.  This row is the arm's own metric; the never-promoting
  # index spelling `for my $i (0..$#a) { $s += $a[$i] }` is the floor it is
  # chasing.
  ['feread',    "$HN my \@a = (1..1000); my \$s=0; for (1..\$n) { for my \$x (\@a) { \$s += \$x } } print \"\$s\\n\";", 30_000, 0],
  # THE FILEHANDLE HOT PATH (s473f).  Every `print {$fh}` and every
  # `readline($fh)` resolves the designator first (%p-resolve-fh, then
  # p-get-stream), so a change to what a handle-holding box CONTAINS — the
  # #1308/#1233 representation question — is paid here and nowhere else.  The
  # file is a temp under $TMPDIR and the loop is the I/O, not the arithmetic.
  # Both rows write/read a real fd so the row measures the resolver plus the
  # stream call, which is what a representation change moves.
  ['fhprint',   "$HN my \$f = (\$ENV{TMPDIR}||'/tmp') . \"/pcl-bench-fhprint.\$\$\"; open(my \$fh, '>', \$f) or die; for (1..\$n) { print {\$fh} \"x\\n\" } close(\$fh); my \$sz = -s \$f; unlink \$f; print \"\$sz\\n\";", 2_000_000, 0],
  ['fhread',    "$HN my \$f = (\$ENV{TMPDIR}||'/tmp') . \"/pcl-bench-fhread.\$\$\"; open(my \$w, '>', \$f) or die; print {\$w} \"line\\n\" for 1..2000; close(\$w); my \$s=0; for (1..\$n) { open(my \$fh, '<', \$f) or die; while (defined(my \$l = readline(\$fh))) { \$s += length(\$l) } close(\$fh) } unlink \$f; print \"\$s\\n\";", 300, 0],
  # s540c (#2006 PART 2): an OPEN per iteration -- open, read one line, drop
  # (the block's exit closes it).  What the collector adds to every open: the
  # finalizer that replaces SBCL's own, cancelled again by the close.
  ['fhopen',    "$HN my \$f = (\$ENV{TMPDIR}||'/tmp') . \"/pcl-bench-fhopen.\$\$\"; open(my \$w, '>', \$f) or die; print {\$w} \"line\\n\" for 1..3; close(\$w); my \$s=0; for (1..\$n) { open(my \$fh, '<', \$f) or die; my \$l = <\$fh>; \$s += length(\$l) } unlink \$f; print \"\$s\\n\";", 100_000, 0],
  # #883: the SAME read-only foreach over a MULTI-array list.  `for my $x
  # (@a, @b)` lowers to p-foreach-raw over (p-flatten-args (list @a @b)), and
  # the flattener promotes every source slot as it builds the flattened
  # vector — so ARM A's verdict fires but the allocation it exists to avoid
  # has already happened, and @a/@b pay box indirection on every later read.
  # Element count and total work are matched to `feread` (2 x 500 = 1000
  # elements, same 30k outer repeats) so the two rows subtract cleanly: if
  # this row is near feread's ratio the flattener is NOT the cost.
  ['feread2',   "$HN my \@a = (1..500); my \@b = (501..1000); my \$s=0; for (1..\$n) { for my \$x (\@a, \@b) { \$s += \$x } } print \"\$s\\n\";", 30_000, 0],
  # The same 1000 elements over THREE arrays (task #1184, s470bn): the control
  # that says whether the multi-array loop's cost scales with the ARRAY COUNT
  # or only with the element count.  Under the flattening path it scaled with
  # neither visibly (the flatten walks the elements either way); under the
  # `foreach-arrays` run it must stay level with feread2, because the extra
  # array costs one more entry in the run's ends table and nothing per element.
  # Matched to feread and feread2 on both axes so the three subtract cleanly.
  ['feread3',   "$HN my \@a = (1..334); my \@b = (335..667); my \@c = (668..1000); my \$s=0; for (1..\$n) { for my \$x (\@a, \@b, \@c) { \$s += \$x } } print \"\$s\\n\";", 30_000, 0],
  # THE FLATTENER, on the one shape that still reaches it (task #1517, s473v).
  # `f(@a)` passes an ARRAY to a sub, which lowers to `p-flatten-args` and
  # costs a three-way `cond` plus a vector-push-extend PER ELEMENT; perl
  # ALIASES @a into @_ and does no per-element work at all.  So this row is a
  # RATIO OUTLIER BY CONSTRUCTION and must be read as ABSOLUTE SECONDS (plan
  # §A.0's metric), exactly as the `pack` rows are.
  #
  # It exists because `feread2`, the row #883 was sized against, NO LONGER
  # REACHES THE FLATTENER: `for my $x (@a, @b)` takes the `foreach-arrays` run
  # since #1184/#1409 and `grep -c p-flatten-args` on its emission is 0.  The
  # callee returns `scalar(@_)` so the flattened list is CONSUMED (a callee
  # that ignored @_ would let a future optimisation delete the work the row
  # exists to price), and the sum is printed so both engines must agree.
  ['feargs',    "$HN my \@a = (1..1000); my \$s=0; sub fargs { return scalar(\@_) } for (1..\$n) { \$s += fargs(\@a) } print \"\$s\\n\";", 20_000, 0],
  ['ovlsub',    "$HN package V; use overload '-' => sub { V->new(\$_[2] ? \$_[1] - \$_[0]{v} : \$_[0]{v} - (ref \$_[1] ? \$_[1]{v} : \$_[1])) }, '\"\"' => sub { \$_[0]{v} }; sub new { bless { v => \$_[1] }, \$_[0] } package main; my \$x = V->new(1000); my \$s = 0; for (1..\$n) { my \$y = \$x - 3; \$s += \"\$y\" } print \"\$s\\n\";", 100_000, 0],
  ['symref',    "$HN no strict 'refs'; our \$g = 2; our \@ga = (1,2,3); my \$s=0; for (1..\$n) { \$s += \${'main::g'} + \${'g'} + scalar(\@{'main::ga'}) } print \"\$s\\n\";", 200_000, 0],
  # Scalar-context m//g per-match cost (task #680): N repeats of a 200k-char
  # /./g loop = N*200k matches.  The subject build is identical between big
  # and small runs, so it subtracts out with startup.
  # N_big was 5 until s459am (#814) — 1M matches, ~0.06 s of perl, which is
  # under the run-to-run spread of the ~1 s both runs pay to compile the
  # program, so even once the row stopped CRASHING it would have measured
  # mostly noise.  30 puts perl at ~0.36 s and PCL at ~0.8 s.
  # ---- THE MACRO ROWS (task #1187, s470bn; docs/plan-speed-and-ir-s470.md A.1)
  # The rows above are MICRObenchmarks: each isolates one emitted shape.  These
  # three are whole PROGRAMS built out of the real lib/ modules, because A.0's
  # metric is PCL's absolute seconds on representative work, and a profile of a
  # microbench can only rank the shape it was written for.  Each is measured at
  # N and 2N (the intercept is the constant term, the slope the per-iteration
  # cost); the SHAPE of each is in docs/plan-speed-and-ir-s470.md A.1.
  #
  # `json-rt` — JSON::PP encode+decode of a ~42 kB nested document.  EVERY leaf
  #   is a STRING deliberately: PCL's JSON::PP encoded an integer as \"1\" where
  #   perl encodes 1 (task #1185), so a document with numbers in it would make
  #   the two engines do different work AND print different sums.
  #   That verification hole is therefore REAL and this row was blind to it:
  #   #1185/#1995 (fixed s492a, `utf8::is_utf8` of a non-string) was invisible
  #   here by construction.  The document is left UNCHANGED all the same — it
  #   is a PERFORMANCE row and its numbers are a series going back to s470bn,
  #   which a changed document would silently break.  The correctness claim
  #   lives in `Pl/t/is-utf8-01.t` instead, which compares JSON::PP's output
  #   against perl's for numbers, floats and numeric-looking strings.  (The
  #   DECODE side still brings integers back as strings — task #1513, no
  #   64-bit integer boundary — so a number-carrying variant of this row would
  #   still have to avoid re-encoding what it decoded.)
  ['json-rt',   "$HN use strict; use warnings; use JSON::PP; my \$doc = { meta => { name => \"bench\", tags => [map { \"t\$_\" } 1..40], nested => { a => \"1\", b => [map { \"n\$_\" } 1..30] } }, rows => [ map { { id => \"id-\$_\", name => \"row-\$_\", vals => [map { sprintf(\"%03d\", \$_) } 1..12], flag => (\$_ % 2 ? \"y\" : \"n\"), text => \"some text for row \$_ with a few words\" } } 1..120 ] }; my \$j = JSON::PP->new->canonical; my \$len = 0; for (1 .. \$n) { my \$s = \$j->encode(\$doc); my \$back = \$j->decode(\$s); \$len += length(\$s) + scalar(\@{\$back->{rows}}) } print \"\$len\\n\";", 100, 0],
  # `moo-objs` — a Moo class with three attributes: constructor, rw accessor,
  #   ro accessor, a method building another object.  The OO mix.
  ['moo-objs',  "$HN use strict; use warnings; package Pt; use Moo; has x => (is => 'rw', default => sub { 0 }); has y => (is => 'rw', default => sub { 0 }); has label => (is => 'ro', default => sub { \"p\" }); sub shifted { my (\$self, \$d) = \@_; return Pt->new(x => \$self->x + \$d, y => \$self->y - \$d, label => \$self->label) } sub norm { my \$self = shift; return \$self->x * \$self->x + \$self->y * \$self->y } package main; my \$s = 0; for my \$i (1 .. \$n) { my \$p = Pt->new(x => \$i % 100, y => (\$i * 7) % 100, label => \"l\" . (\$i % 5)); \$p->x(\$p->x + 1); my \$q = \$p->shifted(3); \$s += \$q->norm + length(\$q->label); } print \"\$s\\n\";", 20_000, 0],
  # `textproc` — regex-heavy line processing of a ~200 kB blob: split, a match
  #   with a capture, substr, uc, `.=`, a scalar m//g pos() scan, and a
  #   hand-rolled wrap.  Text::Wrap was the plan's named example and does NOT
  #   run under PCL (task #1186), so the row wraps by hand.
  ['textproc',  "$HN use strict; use warnings; my \@src = map { \"line \$_: the quick brown fox jumps over the lazy dog, number \$_, tag=t\" . (\$_ % 17) } 1 .. 2000; my \$blob = join(\"\\n\", \@src); my \$s = 0; for (1 .. \$n) { my \$out = ''; for my \$l (split /\\n/, \$blob) { next unless \$l =~ /tag=t(\\d+)/; my \$tag = \$1; my \$up = uc(substr(\$l, 0, 20)); \$out .= \"\$up|\$tag;\"; \$s++ while \$l =~ /o/g; } \$s += length(\$out); my \$para = join(' ', \@src[0 .. 19]); my (\$col, \$wrapped) = (0, ''); for my \$w (split /\\s+/, \$para) { if (\$col + length(\$w) > 40) { \$wrapped .= \"\\n \"; \$col = 2 } \$wrapped .= \"\$w \"; \$col += length(\$w) + 1; } \$s += length(\$wrapped); } print \"\$s\\n\";", 400, 0],
  ['regexg',    "$HN my \$x = 'a' x 200000; my \$c = 0; for (1..\$n) { \$c = 0; while (\$x =~ /./g) { \$c++ } } print \"\$c\\n\";", 30, 0],
  # `subste` — MANY s/// on SHORT subjects, one of them with an interpolated
  # (/e) replacement.  `regexg` above measures ONE match op scanning a huge
  # string, so its per-CALL cost is invisible; this row is the opposite and is
  # the shape CPAN code actually has (escaping, trimming, per-field cleanup —
  # JSON::PP's encoder is exactly this).  It is the row task #1251 was sized
  # against: before it, every one of these evaluations re-ran the perl->ppcre
  # pattern translation and rebuilt the scanner-cache key.
  ['subste',    "$HN my \@w = map { \"field-\$_ value\" } 1..20; my \$c = 0; for (1..\$n) { for my \$s (\@w) { my \$u = \$s; \$u =~ s/([aeiou])/uc(\$1)/ge; \$u =~ s/\\s+/_/g; \$c += length(\$u) } } print \"\$c\\n\";", 3000, 0],
  # ---- THE COMPLEXITY-CLASS ROWS (task #2098, s494p) ----------------------
  # Each was QUADRATIC before round 35 and is amortized linear after it; a row
  # that turns slow again means its lever regressed (the array WINDOW for the
  # first three, the loop-modifier desugar / append spelling for the last two).
  ['shiftq',    "$HN my \@a = (1..\$n); my \$s = 0; \$s += shift \@a while \@a; print \"\$s\\n\";", 2_000_000, 0],
  ['unshiftq',  "$HN my \@a; unshift \@a, \$_ for 1..\$n; print scalar(\@a), \" \$a[0] \$a[-1]\\n\";", 1_000_000, 0],
  ['splice0',   "$HN my \@a = (1..\$n); my \$s = 0; while (\@a) { my (\$x) = splice(\@a, 0, 1); \$s += \$x } print \"\$s\\n\";", 1_000_000, 0],
  ['catmod',    "$HN my \$s = ''; \$s .= 'xy' for 1..\$n; print length(\$s), \"\\n\";", 10_000_000, 0],
  ['catself',   "$HN my \$s = ''; for my \$i (1..\$n) { \$s = \$s . 'xy' } print length(\$s), \"\\n\";", 10_000_000, 0],
  # The two `map` shapes of task #2198: a block returning TWO elements (every
  # element takes %p-map-copy-scalar's fresh box since #2005) and its
  # one-element control.
  ['mapmulti',  "$HN my \$s = 0; for (1..\$n) { my \@p = map { (\$_, \$_ * 2) } 1 .. 200; \$s += \@p } print \"\$s\\n\";", 60_000, 0],
  ['mapsingle', "$HN my \$s = 0; for (1..\$n) { my \@p = map { \$_ * 2 } 1 .. 400; \$s += \@p } print \"\$s\\n\";", 60_000, 0],
  # Round 36 (s499f): a WHOLE-HASH copy per iteration, as a `my` declaration and
  # as an assignment to an existing hash (task #2424, the Mian-Chowla shape),
  # and `**' on the digits of a number (task #2425, the Digit-fifth-powers shape).
  ['hashcopy',  "$HN my \%b = map { (\"k\$_\" => \$_) } 1 .. 1000; my (\%a, \$t); for my \$i (1..\$n) { my \%c = \%b; \%a = \%c; \$t += \$a{'k' . (\$i % 1000 + 1)} } print \"\$t\\n\";", 4_000, 0],
  # s501t (#155): a TIED hash and array, read and written in a loop -- the
  # feature's own cost against perl's (every access is a method call on both
  # sides).  A runtime without aggregate tie prints a different sum, so an A/B
  # against such a runtime reads BROKEN on this row by design.
  ['tiehash',   "$HN require Tie::Hash; require Tie::Array; my (\%h, \@a); tie \%h, 'Tie::StdHash'; tie \@a, 'Tie::StdArray'; my \$s = 0; for my \$i (1..\$n) { \$h{k} = \$i; \$a[1] = \$i; \$s += \$h{k} + \$a[1]; push \@a, 1 if \$i % 100 == 0 } print \"\$s \", scalar(\@a), \"\\n\";", 200_000, 0],
  ['powdigit',  "$HN my \$s = 0; for my \$k (1..\$n) { for my \$d (split '', \$k) { \$s += \$d ** 5 } } print \"\$s\\n\";", 400_000, 0],
  # s517a (#3242, the stable booleans): a comparison RESULT used as a NUMBER
  # (the counting idiom -- %to-number-raw's +p-yes+ / +p-no+ arm) and STORED
  # then tested (p-true-p's arm).  docs/stable-booleans-design-s516.md §4.
  ['boolsum',   "$HN my \$s = 0; for my \$i (1..\$n) { \$s += (\$i % 3 == 0) } print \"\$s\\n\";", 5_000_000, 0],
  ['boolif',    "$HN my \$s = 0; for my \$i (1..\$n) { my \$ok = \$i % 2 == 0; \$s++ if \$ok } print \"\$s\\n\";", 5_000_000, 0],
  # s507b (#2680 / #2661): an EMPTY sub called in scalar and list context, and
  # split with a plain string (the fast path), awk mode, and a regex STRING.
  ['emptysub',  "$HN sub nop { } my \$s=0; for my \$i (1..\$n) { nop(\$i); my \@l = (nop(), \$i); \$s += \@l } print \"\$s\\n\";", 2_000_000, 0],
  ['splitcomma', "$HN my \$l = join(',', 1 .. 20); my \$s=0; for (1..\$n) { my \@f = split(',', \$l); \$s += \@f } print \"\$s\\n\";", 300_000, 0],
  ['splitspace', "$HN my \$l = join(' ', 1 .. 20); my \$s=0; for (1..\$n) { my \@f = split(' ', \$l); \$s += \@f } print \"\$s\\n\";", 300_000, 0],
  ['splitstrre', "$HN my \$l = join('.', 1 .. 20); my \$s=0; for (1..\$n) { my \@f = split('\\\\.', \$l); \$s += \@f } print \"\$s\\n\";", 300_000, 0],
  # s507b (#2084 (2)): `local` on an ordinary package scalar inside a called
  # sub -- the p-local-cell save/install/restore path that gained a tie test.
  ['localvar',  "$HN our \$g = 0; sub lv { local \$g = \$_[0]; \$g + 1 } my \$s=0; for my \$i (1..\$n) { \$s += lv(\$i) } print \"\$s\\n\";", 2_000_000, 0],
  # Round 37 (s500p): a double stringified and sprintf'd per iteration (task
  # #2510, the Heronian `sprintf("%.0f", $h) eq $h` shape); join over an
  # array and an interpolated slice (#2511, Self-describing-numbers); grep in
  # scalar context over an array (#2512, Permutation-test); arithmetic, a
  # comparison, `&` and `>>=` on still-BOXED scalars (a list declaration
  # declines the raw verdict, #2513, the Fusc shape).
  ['fprint',    "$HN my \$c = 0; for my \$i (1..\$n) { my \$x = sqrt(\$i) * 1.5; \$c++ if sprintf('%.0f', \$x) eq \$x; \$c += length(\"\$x\") } print \"\$c\\n\";", 300_000, 0],
  ['joinarr',   "$HN my \@a = (1 .. 8); my \$c = 0; for (1..\$n) { my \$s = join(',', \@a); my \$t = \"\@a[0..3]\"; \$c += length(\$s) + length(\$t) } print \"\$c\\n\";", 300_000, 0],
  ['grepcnt',   "$HN my \@p = map { \$_ % 3 ? 1 : 0 } 1 .. 20; my \$c = 0; for (1..\$n) { my \$k = grep \$_, \@p; \$c += \$k } print \"\$c\\n\";", 200_000, 0],
  ['boxarith',  "$HN my \$t = 0; for my \$k (1..\$n) { my (\$p, \$q, \$i) = (0, 1, \$k); while (\$i) { if (\$i & 1) { \$p += \$q } else { \$q += \$p } \$i >>= 1 } \$t += \$p > 1000 ? 1 : \$p } print \"\$t\\n\";", 200_000, 0],
  # s494u (#2092): lc/uc/ucfirst at a /d site over lines holding raw UTF-8
  # bytes -- the path that pays the well-formedness sniff; the checksum folds
  # in the high bytes, so a regime slip changes the output and the row BREAKS.
  # ... and the pure-ASCII path it must NOT slow: many short uc/lc calls.
  ['ucshort',   "$HN my \@v = ('e', 'Ab', 'oXo', 'word'); my \$c = 0; for my \$i (1..\$n) { my \$w = \$v[\$i % 4]; \$c += length(uc(\$w)) + ord(lc(\$w)) } print \"\$c\\n\";", 2_000_000, 0],
  # s501q (perf round 38): a SIGNATURE sub's arithmetic (#2514 -- the classic
  # spelling's raw verdicts), an array passed WHOLE to a copying callee whose
  # map block's value is a slice (#2515, the Perfect-shuffle shape), and a
  # literal LIST declaration feeding `.=` (#2114, the str-buffer licence).
  ['sigarith',  "use feature 'signatures'; no warnings; sub f (\$a, \$b) { my \$s = 0; my \$d = 0; while (\$d < 10) { \$s += \$d * \$a + \$b; \$d += 1 } \$s } $HN my \$t = 0; for my \$i (1..\$n) { \$t += f(\$i, 2) } print \"\$t\\n\";", 200_000, 0],
  ['passarr',   "sub ps { my (\@d) = \@_; my \$m = \@d / 2; map { \@d[\$_, \$_ + \$m] } 0 .. \$m - 1 } $HN my \@a = (1 .. 40); my \$c = 0; for (1..\$n) { \@a = ps(\@a); \$c += \$a[1] } print \"\$c\\n\";", 50_000, 0],
  ['listdeclcat', "$HN my \$c = 0; for (1..\$n) { my (\$s, \$i) = ('', 0); while (\$i++ < 200) { \$s .= 'ab' } \$c += length \$s } print \"\$c\\n\";", 20_000, 0],
  ['lcbytes',"$HN my \@l = map { \"Ligne \\xC3\\xA9t\\xC3\\xA9 NO \$_ CAF\\xC3\\x89 fin\" } 1 .. 200; my \$c = 0; for (1..\$n) { for my \$s (\@l) { my \$t = lc(\$s) . uc(\$s) . ucfirst(\$s); \$c += ord(substr(\$t, 7, 1)) + length(\$t) } } print \"\$c\\n\";", 2_000, 0],
  # s512p (perf round 41, #2723): an END-ANCHORED match on a growing string --
  # append a line and test the tail; cl-ppcre scanned the whole string per match.
  # (The append-then-read residue that remains is #2881.)
  ['endanch',  "$HN my %h; my \$m = 0; for my \$i (1 .. \$n) { \$h{u} .= \"line \$i\\n\"; \$m++ if \$h{u} =~ /9\\n\\z/ } print \"\$m\\n\";", 30_000, 0],
  # s513c (perf round 42, #2880): the accumulator spelled `my $u;` -- no
  # initializer -- was a :scalar slot, a fresh concatenation per append.
  ['accum',    "$HN my \$u; for my \$i (1 .. \$n) { \$u .= \"line \$i\\n\" } print length(\$u), \"\\n\";", 30_000, 0],
  # s513c (#2881): append, then READ the growing string -- each read copied it whole.
  ['accumread', "$HN my %h; my \$m = 0; for my \$i (1 .. \$n) { \$h{u} .= \"line \$i\\n\"; \$m++ if substr(\$h{u}, -2, 1) eq \"9\" } print \"\$m\\n\";", 30_000, 0],
  # s536b (#4305): element / count reads THROUGH a reference -- the container
  # entries that ask the dereference overloads first.  refderef is a program
  # with no `@{}` / `%{}` anywhere (the one fixnum test); refderefov is the
  # same loop in a program where SOME class overloads `@{}` (every deref then
  # asks p-find-overload of an unblessed reference).
  ['refderef',  "$HN my \$r = [1 .. 10]; my \$h = { a => 1 }; my \$s = 0; for my \$i (1 .. \$n) { \$s += \$r->[\$i % 10] + \$h->{a} + scalar(\@\$r) } print \"\$s\\n\";", 2_000_000, 0],
  ['refderefov', "$HN package O; use overload '\@{}' => sub { [] }, fallback => 1; package main; my \$r = [1 .. 10]; my \$h = { a => 1 }; my \$s = 0; for my \$i (1 .. \$n) { \$s += \$r->[\$i % 10] + \$h->{a} + scalar(\@\$r) } print \"\$s\\n\";", 2_000_000, 0],
  # s538b (#2371, DESTROY at program exit): the cost of `bless`.  blessnew is a
  # program with no DESTROY / AUTOLOAD anywhere (one global read per bless);
  # blessnew-d the same loop in a program where ANOTHER class has a DESTROY
  # (every bless registers its referent in the weak registry); blessdes the
  # objects' own class has one (registration + the exit-time DESTROY of the
  # objects still alive at exit -- which the subtraction keeps, it is real).
  ['blessnew',   "$HN package P; sub new { bless { v => \$_[1] }, \$_[0] } package main; my \$s = 0; for my \$i (1 .. \$n) { my \$o = P->new(\$i); \$s += \$o->{v} } print \"\$s\\n\";", 1_000_000, 0],
  ['blessnew-d', "$HN package Q; sub DESTROY { \$Q::d++ } package P; sub new { bless { v => \$_[1] }, \$_[0] } package main; my \$s = 0; for my \$i (1 .. \$n) { my \$o = P->new(\$i); \$s += \$o->{v} } print \"\$s\\n\";", 1_000_000, 0],
  ['blessdes',   "$HN package P; sub new { bless { v => \$_[1] }, \$_[0] } sub DESTROY { \$P::d++ } package main; my \$s = 0; for my \$i (1 .. \$n) { my \$o = P->new(\$i); \$s += \$o->{v} } print \"\$s\\n\";", 1_000_000, 0],
);

# ---- build a fresh runtime core (like tools/prove-core) --------------------
my @CORES;
END { unlink $_ for @CORES }
$SIG{$_} = sub { unlink $_ for @CORES; exit 1 } for qw(INT TERM);

sub build_core {                 # save a core with $rt_source baked in
  my ($rt_source, $label) = @_;
  my ($cfh, $core) = tempfile('pcl-bench-core.XXXXXX', TMPDIR => 1, UNLINK => 0);
  close $cfh; unlink $core;
  push @CORES, $core;

  # The runtime derives *pcl-runtime-directory* from its own *load-truename*,
  # and the lazily-loaded extensions (pack/mro/warnings/xs) are found under it.
  # So a B runtime kept OUTSIDE cl/ builds a core whose `pack` cannot load —
  # which shows up as `BROKEN: pclB exit 1` on the two pack rows and is an
  # artefact of where the file sits, not of what is in it.  Stage any source
  # that is not already beside $RT into cl/ for the build.
  # NOT under BENCH_EMIT_B (s539d): there B's runtime is a whole tree's, built
  # in place beside its own extensions and its own pl2cl -- a staged copy
  # derives A's tree from its path and then talks to B's pl2cl, a mix whose
  # module loads (moo-objs, json-rt) failed in the pl2cl server client.
  my $staged;
  if (dirname(abs_path($rt_source)) ne dirname(abs_path($RT))
      && !($ENV{BENCH_EMIT_B} && $rt_source =~ m{/cl/pcl-runtime\.lisp\z})) {
    my ($sfh, $sfile) = tempfile('bench-rt-XXXXXX', SUFFIX => '.lisp',
                                 DIR => dirname($RT), UNLINK => 0);
    close $sfh;
    open my $in, '<', $rt_source or die "bench-exec: $rt_source: $!\n";
    open my $out, '>', $sfile    or die "bench-exec: $sfile: $!\n";
    print $out $_ while <$in>;
    close $in; close $out;
    $staged = $sfile;
    push @CORES, $sfile;         # same cleanup list (unlinked on exit/INT/TERM)
    $rt_source = $sfile;
  }

  print STDERR "bench-exec: building runtime core ($label) ...\n";
  system(qq{sbcl --noinform --non-interactive --load "$rt_source" }
       . qq{--eval "(sb-ext:save-lisp-and-die \\"$core\\" :executable nil)" >/dev/null 2>&1});
  my $ok = -s $core;
  unlink $staged if defined $staged;
  die "bench-exec: core build failed ($label: $rt_source)\n" if !$ok;
  return $core;
}

# RUNTIME A/B (s463av, task #950).  BENCH_RT_B=<other cl/pcl-runtime.lisp> adds
# a SECOND core built from that source and times both PCL sides INTERLEAVED
# (below).  Emission is identical for the two — only the runtime differs — so
# the one transpile is shared and the columns differ by exactly the runtime.
# Use it for any runtime-side change: a policy declaim, a hot-path rewrite, a
# base-commit worktree's runtime.  Without it the tool behaves as before.
my $RT_B = $ENV{BENCH_RT_B};
my $CORE   = build_core($RT, 'A');
my $CORE_B = defined $RT_B ? build_core($RT_B, 'B') : undef;

# The SBCL command line comes from the ONE builder every other runner uses
# (tools/lib/PCLSbcl.pm) — this file hand-wrote its own until s459am and so ran
# PCL on the 2 MB default control stack, which is #324 all over again.  Only
# the CORE is ours: it is built above from this tree's runtime on purpose.
my $SBCL   = sbcl_prefix_str(core => $CORE, runtime => $RT);
my $SBCL_B = defined $CORE_B
           ? sbcl_prefix_str(core => $CORE_B, runtime => $RT_B) : undef;

# B's EVAL SERVER (s513d).  A program's preamble names the pl2cl that
# transpiled it (*pcl-pl2cl-path*), and a string eval the program runs is
# compiled by THAT pl2cl's --server.  The B runtime must talk to its own tree's
# server: the eval wire is versioned (cl/pcl-runtime.lisp *p-eval-wire*), and a
# base runtime driving this tree's server hung the s513d bench for 68 minutes
# before the tag existed (it is an immediate error now).  So when B's runtime
# sits in a tree (<X>/cl/pcl-runtime.lisp beside <X>/pl2cl), B runs a copy of
# the program whose preamble names <X>/pl2cl.  The emission stays the shared
# one; only which compiler answers B's string evals changes.
my $PL2CL_B;
if (defined $RT_B && $RT_B =~ m{\A(.*)/cl/pcl-runtime\.lisp\z} && -x "$1/pl2cl") {
  $PL2CL_B = "$1/pl2cl";
}

# WHOLE-TREE A/B (s539d).  BENCH_EMIT_B=1 makes B TRANSPILE with its own tree's
# pl2cl (found as above) instead of running A's emission on B's runtime, so a
# change that moves BOTH the emission and the runtime -- a new frame shape
# whose macro and whose emitted wrapper change together -- is timed end to
# end: A = this tree, B = the other tree, still interleaved on one box.
# BENCH_OPT_A / BENCH_OPT_B set PCL_OPT for that side's transpile (the cost of
# a Kind-A gate, e.g. BENCH_RT_B=<this tree's runtime> BENCH_OPT_B=line-track).
my $EMIT_B = $ENV{BENCH_EMIT_B};
die "bench-exec: BENCH_EMIT_B needs BENCH_RT_B=<tree>/cl/pcl-runtime.lisp beside an executable <tree>/pl2cl\n"
  if $EMIT_B && !defined $PL2CL_B;
sub opt_env { my ($v) = @_; defined $v ? "PCL_OPT='$v' " : '' }

# INTERLEAVED best-of-K over several (command, N) series at once.  Every series
# gets its round-r sample before any series gets its round-(r+1) sample, so a
# drift in machine load during the row — a sibling agent starting a sweep — hits
# all series alike instead of landing wholly on whichever one ran last.  This is
# what makes an A/B verdict trustworthy on a SHARED box; on a quiet one it is
# identical in expectation to the old series-at-a-time loop.  Returns one
# minimum per series, in order.
sub best_interleaved {
  my (@series) = @_;             # each: [ $cmd, $n ]
  my @min = (undef) x @series;
  for my $round (1 .. $K) {
    for my $i (0 .. $#series) {
      my ($cmd, $n) = @{ $series[$i] };
      local $ENV{N} = $n;
      my $t = time();
      system("$cmd >/dev/null 2>&1");
      my $e = time() - $t;
      $min[$i] = $e if !defined $min[$i] || $e < $min[$i];
    }
  }
  return @min;
}

# stdout of one run, plus the exit status.  A row is timed only when the two
# engines AGREE here: a crashed run is fast, and two crashes subtract to zero.
sub run_out {
  my ($cmd, $n) = @_;
  local $ENV{N} = $n;
  my $out = `$cmd 2>/dev/null`;
  my $rc  = $?;
  $out =~ s/\s+\z//;
  return ($out, $rc);
}

printf "PCL v2 vs Perl — execution time (startup subtracted), best-of-%d\n", $K;
printf "runtime B: %s\n", $RT_B if defined $RT_B;
printf "emission B: %s\n", $PL2CL_B if $EMIT_B;
printf "PCL_OPT A: %s\n", $ENV{BENCH_OPT_A} if defined $ENV{BENCH_OPT_A};
printf "PCL_OPT B: %s\n", $ENV{BENCH_OPT_B} if defined $ENV{BENCH_OPT_B};
print "\n";
if (defined $RT_B) {
  printf "%-11s %10s %10s %10s %9s %9s\n",
         'bench', 'perl(s)', 'pclA(s)', 'pclB(s)', 'B/A', 'A/perl';
  printf "%-11s %10s %10s %10s %9s %9s\n",
         '-'x11, '-'x10, '-'x10, '-'x10, '-'x9, '-'x9;
}
else {
  printf "%-11s %10s %10s %9s\n", 'bench', 'perl(s)', 'pcl(s)', 'pcl/perl';
  printf "%-11s %10s %10s %9s\n", '-'x11, '-'x10, '-'x10, '-'x9;
}

for my $b (@benches) {
  my ($name, $src, $big, $small) = @$b;
  next if @only && !grep { index($name, $_) >= 0 } @only;

  my ($pfh, $pfile) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $pfh $src; close $pfh;
  my $perl_cmd = "perl $pfile";

  my ($lfh, $lfile) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  close $lfh;
  system(opt_env($ENV{BENCH_OPT_A}) . "$PL2CL $pfile > $lfile 2>/dev/null");
  my $pcl_cmd = "$SBCL --load $lfile";
  my $lfile_b = $lfile;
  if ($EMIT_B || defined $ENV{BENCH_OPT_B}) {
    (my $bfh, $lfile_b) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    close $bfh;
    my $b_pl2cl = $EMIT_B ? $PL2CL_B : $PL2CL;
    system(opt_env($ENV{BENCH_OPT_B}) . "$b_pl2cl $pfile > $lfile_b 2>/dev/null");
  }
  elsif (defined $PL2CL_B) {
    open my $in, '<', $lfile or die "bench-exec: $lfile: $!";
    my $text = do { local $/; <$in> };
    close $in;
    $text =~ s{\(setf pcl::\*pcl-pl2cl-path\* #P"[^"]*"\)}{(setf pcl::*pcl-pl2cl-path* #P"$PL2CL_B")};
    (my $bfh, $lfile_b) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $bfh $text;
    close $bfh;
  }
  my $pcl_cmd_b = defined $SBCL_B ? "$SBCL_B --load $lfile_b" : undef;

  # Verify before timing (#814): both engines must print the same thing at
  # N_big, and PCL must exit 0.  Otherwise the row is BROKEN, not fast.
  # In A/B mode BOTH runtimes are verified — a "faster" runtime that stopped
  # computing the row's answer is the failure this check exists to catch.
  my ($pout, $prc) = run_out($perl_cmd, $big);
  my @engines = ([$pcl_cmd, 'pcl']);
  push @engines, [$pcl_cmd_b, 'pclB'] if defined $pcl_cmd_b;
  my $broken;
  for my $e (@engines) {
    my ($cout, $crc) = run_out($e->[0], $big);
    next if $crc == 0 && $cout eq $pout;
    $broken = $crc != 0 ? sprintf('%s exit %d', $e->[1], $crc >> 8)
            :             sprintf('perl=%.30s %s=%.30s', $pout, $e->[1], $cout);
    last;
  }
  if (defined $broken) {
    my $cols = defined $RT_B ? 5 : 4;
    printf "%-11s%s   BROKEN: %s\n", $name, ('      -' x ($cols - 1)), $broken;
    next;
  }

  my @series = ([$perl_cmd, $big], [$perl_cmd, $small],
                [$pcl_cmd,  $big], [$pcl_cmd,  $small]);
  push @series, [$pcl_cmd_b, $big], [$pcl_cmd_b, $small] if defined $pcl_cmd_b;
  my ($pb, $ps, $cb, $cs, $bb, $bs) = best_interleaved(@series);

  my $perl_exec = $pb - $ps;
  my $pcl_exec  = $cb - $cs;
  $_ < 0 and $_ = 0 for $perl_exec, $pcl_exec;
  my $ratio = $perl_exec > 0 ? sprintf('%.2fx', $pcl_exec / $perl_exec) : 'n/a';

  if (!defined $pcl_cmd_b) {
    printf "%-11s %10.4f %10.4f %9s\n", $name, $perl_exec, $pcl_exec, $ratio;
    next;
  }
  my $pclb_exec = $bb - $bs;
  $pclb_exec = 0 if $pclb_exec < 0;
  my $ba = $pcl_exec > 0 ? sprintf('%+.1f%%', 100 * ($pclb_exec / $pcl_exec - 1))
         :                 'n/a';
  printf "%-11s %10.4f %10.4f %10.4f %9s %9s\n",
         $name, $perl_exec, $pcl_exec, $pclb_exec, $ba, $ratio;
}

print "\nratio < 1.00x = PCL faster; > 1.00x = PCL slower.\n";
