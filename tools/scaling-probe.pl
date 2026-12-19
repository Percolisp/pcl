#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# scaling-probe.pl -- grow ONE axis of a program and measure what each phase
# of PCL pays for it: time and peak memory at N, 2N, 4N (8N), and the
# EXPONENT of each (task #6588, the scaling review s552; the document is
# docs/scaling-review-s552.md, which says how to read the table).
#
# Usage:
#   tools/scaling-probe.pl [--axis NAME[,NAME..]] [--group source|data|retention|all]
#                          [--phase P,T,C,Ct,Cf,R] [--sizes N1,N2,N3 | --scale F]
#                          [--eight] [--reps 3] [--sample] [--out DIR]
#                          [--cap-mb 3072] [--timeout 120] [--fence scope|none]
#                          [--opt PCL_OPT] [--keep] [--list] [--gen NAME N]
#   tools/scaling-probe.pl --file PATH [--file PATH..] [--phase P,T] [--sample]
#                          a REAL file, one size, never run under perl (a CPAN
#                          file: the whole tool under tools/pcl-confined)
#   tools/scaling-probe.pl --population [corpus|lib|perllib|cpand..] [--pop-tsv F]
#                          HOW BIG IS REAL (the brief's section 4): median / p95
#                          / max and the file of the max, per source measure
#
# WHY.  Batch s552e met a transpile QUADRATIC in the statements of one block
# (#6720: `_blk_tail` recursed once per statement and copied the rest of the
# list at every level) and a second one beside it; neither was found by
# reading, both in an hour by GROWING ONE AXIS AND SAMPLING THE STACK.  This
# tool is that method as a table: an AXIS is a generator `sub ($n)` returning
# a program whose size along ONE dimension is $n and whose output is a short
# line (so perl confirms the program is valid and PCL's answer is compared --
# a differing answer is reported as WRONG, first).
#
# THE PHASES, each a separate child, each timed (user+sys CPU, min of --reps
# when a run takes under 5 s) and measured (peak RSS, /usr/bin/time's %M):
#   P   PPI alone: the vendored PPI building the document as PCL does
#       (`keep_line_endings`), in a perl that loads nothing else;
#   T   the transpile, `pl2cl FILE` (the parse, analysis and emission;
#       --sample splits it with a stack sampler);
#   Ct  SBCL loading the emitted TEXT -- a first run's path (`runpcl`'s
#       command: each top-level form evaluated, the program run; `use`d
#       modules transpiled and loaded from text, their pl2cl children counted);
#   Cf  then, in the SAME image, `compile-file` of the text as the first
#       run's exit build does (`%p-build-module-fasl-1` under
#       *p-build-after-run*: nothing of the program runs again).  Ct and Cf
#       are ONE child (phase C); its image writes each half's CPU and the
#       peak RSS after the text (VmHWM); Cf's memory is the child's peak;
#   R   the run: the fasl loaded (the module cache on, in a private
#       directory: the min of --reps is warm), beside PERL's own time and
#       peak RSS on the same program -- perl is the oracle of complexity.
#
# THE NUMBER: k = log(v(4N) / v(N)) / log 4, for time and for memory, taken
# on the values NET of the same phase on a one-line program (a constant start
# cost otherwise flattens every exponent).  A net value too small to measure
# (under 0.03 s / 3 MB at 4N) prints `flat`.  FLAG: k > 1.3, or any cap hit
# (the run that hits a cap IS a data point: CAP = out of memory under the
# address-space cap, OOM = killed by the scope's memory limit, HEAP / STACK =
# SBCL's heap or control stack exhausted, TIMEOUT).  When 4N is lost to a cap
# the exponent is taken from N -> 2N and marked `*`.  A size whose run the
# two sizes before it predict past 1.5x the timeout is not started (PRED).
#
# THE FENCE.  Every child runs inside `systemd-run --user --scope` with
# MemoryMax = --cap-mb (the shape of the s513 probe rule's probe.sh), under
# `ulimit -v` of the same size and `timeout --timeout`.  --fence none drops
# the scope (the ulimit and the timeout stay) for a box without systemd.
#
# THE SAMPLER (--sample): the largest size of each axis that ran is
# transpiled once more under a SIGPROF stack sampler at 50 ms (NOT 10 ms:
# the walk over a deep stack then eats the run) -- the reviewing session's
# Sampler.pm of s552, copied here -- which prints the leaf and inclusive
# sub names and two splits: self time by package, and time charged to the
# innermost Pl:: frame (a PPI walk is charged to the PCL pass that asked).
#
# OUTPUT: the table on stdout; under --out DIR (default a temp dir, kept with
# --keep or --out) the raw measurements `raw.tsv`, the table `table.tsv`,
# each generated program and each sampler report.
#
# A fix batch's bar is ONE cell, before and after:
#   tools/scaling-probe.pl --axis stmts-print --phase T --sizes 1000,2000,4000
#
# THE CODE GENERATOR'S TWO VIEWS (s552q, task #6589):
#   --split  T once more at EVERY size with the phase entry subs wrapped: CPU
#            and the RISE of the peak RSS charged to the innermost open phase
#            (ppi, binder, rename, analyze, lower, exprparse, exprcl, passes,
#            print, gate, assemble; `other` = the rest: startup, the repairs
#            and pre-passes) -- each phase's exponent, so a flagged T cell
#            names its phase in memory as well as in time (the sampler is
#            time only).  The split run's own numbers are not the table's.
#   --emit   the EMITTED TEXT per size (no child: read from prog.lisp):
#            bytes, bytes without leading indentation, the deepest paren
#            nesting, the number of top-level forms, the largest top-level
#            form (whitespace-collapsed characters, the measure of the 64k
#            run-form gate) and the longest line, with the exponents.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::RealBin/lib";
use PCLPaths ();
use PCLSbcl ();
use Getopt::Long qw(GetOptions);
use File::Temp qw(tempdir);
use File::Path qw(make_path);
use File::Basename qw(dirname);
use Scalar::Util ();
use POSIX ();
use Cwd ();

my $ROOT = PCLPaths::root($FindBin::RealBin);

my %opt = (reps => 3, 'cap-mb' => 3072, timeout => 120, fence => 'scope');
GetOptions(\%opt, 'axis=s', 'group=s', 'phase=s', 'sizes=s', 'scale=f', 'eight',
           'reps=i', 'sample', 'out=s', 'cap-mb=i', 'timeout=i', 'fence=s',
           'opt=s', 'keep', 'list', 'gen=s', 'population', 'pop-tsv=s', 'file=s@', 'help',
           # s552q (the code generator review): --split / --emit, see "s552q" below
           'split', 'emit',
           # s552s (the runtime review): --grow-max / --no-grow / --sprof, see "s552s" below
           'grow-max=i', 'no-grow', 'sprof:s', 'sprof-all')
  or usage(2);
$opt{'grow-max'} //= 8;
if (defined $opt{sprof}) {
    $opt{sprof} = 'cpu' if $opt{sprof} eq '';
    $opt{sprof} =~ /^(?:cpu|alloc|both)$/ or die "scaling-probe: --sprof cpu|alloc|both\n";
}
usage(0) if $opt{help};

# ===================================================================== AXES
# name => { group, base, desc, gen => sub ($n) -> TEXT or { main => TEXT,
# files => { REL => TEXT } }, phases => default phase list for the group }.
# A generator's program prints a SHORT answer that depends on $n where it can,
# so a wrong lowering shows as WRONG, not as the same `ok`.
my @AXES;
sub axis { push @AXES, { @_ } }
sub lines { my ($n, $f) = @_; join '', map { $f->($_) } 1 .. $n }

# --- statements in one block (#6720's axis; the calibration shapes) -------
axis(name => 'stmts-print', group => 'source', base => 500,
     desc => '`print "x$_\n";` x N, one flat file (#6720 calibration)',
     gen => sub { lines($_[0], sub { qq{print "x\$_\\n";\n} }) });
axis(name => 'stmts-our', group => 'source', base => 500,
     desc => '`our $xI = I;` x N, one flat file (#6720 calibration)',
     gen => sub { lines($_[0], sub { "our \$x$_[0] = $_[0];\n" }) . qq{print "\$x$_[0]\\n";\n} });
# EVERY counter below starts at `@ARGV` (0 at run time, opaque to SBCL): a raw
# lexical that starts at a LITERAL and is assigned literal-derived values N
# times explodes SBCL's own type derivation (#6593) -- a generator with that
# body measures #6593, not its axis.  ONE axis measures it on purpose:
axis(name => 'counter-literal', group => 'source', base => 50,
     desc => '`my $s = 0;` + `$s += I;` x N: SBCL type derivation on a literal-started raw lexical (#6593, on purpose)',
     gen => sub { "my \$s = 0;\n" . lines($_[0], sub { "\$s += $_[0];\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'stmts-assign', group => 'source', base => 500,
     desc => '`$s += I;` x N, one flat file',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += $_[0];\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'stmts-sub', group => 'source', base => 500,
     desc => '`$s += I;` x N inside ONE sub body',
     gen => sub { "sub f {\n  my \$s = \@ARGV;\n" . lines($_[0], sub { "  \$s += $_[0];\n" })
                  . "  return \$s;\n}\nprint f(), \"\\n\";\n" });
axis(name => 'stmts-loop', group => 'source', base => 500,
     desc => '`$s += I;` x N inside ONE foreach body',
     gen => sub { "my \$s = \@ARGV;\nfor my \$i (1) {\n" . lines($_[0], sub { "  \$s += $_[0] * \$i;\n" })
                  . "}\nprint \"\$s\\n\";\n" });
axis(name => 'sub-ifs', group => 'source', base => 250,
     desc => 'ONE sub of N `if ($tok eq "tI") { $r += $x * I; $x = "v$r" if $r > I }` (#6630\'s shape)',
     gen => sub { "sub f {\n  my (\$tok, \$x) = \@_; my \$r = \@ARGV;\n"
                  . lines($_[0], sub { "  if (\$tok eq 't$_[0]') { \$r += \$x * $_[0]; \$x = \"v\$r\" if \$r > $_[0]; }\n" })
                  . "  return \$r;\n}\nprint f('t3', 2), \"\\n\";\n" });
axis(name => 'subs-bodies', group => 'source', base => 50,
     desc => 'N subs of 20 statements each (a large module: per-sub work over the whole file?)',
     gen => sub { lines($_[0], sub { my $i = $_[0]; "sub f$i {\n  my (\$x) = \@_; my \$r = \@ARGV;\n"
                    . join('', map { "  \$r += \$x * $_; \$x = \"v\$r\" if \$r > $_;\n" } 1 .. 9)
                    . "  return \$r;\n}\n" })
                  . qq{print f1(2) + f$_[0](2), "\\n";\n} });
axis(name => 'same-name-loops', group => 'source', base => 300,
     desc => 'N loops `for my $i (1 .. 2) { $s += $i * I }`: N bindings of ONE name',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "for my \$i (1 .. 2) { \$s += \$i * $_[0] }\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'methods-self', group => 'source', base => 200,
     desc => 'N methods `sub mI { my $self = shift; return $self->{n} + I }` (one name bound N times)',
     gen => sub { "package O;\nsub new { return bless { n => 1 }, shift }\n"
                  . lines($_[0], sub { "sub m$_[0] { my \$self = shift; return \$self->{n} + $_[0] }\n" })
                  . "package main;\nmy \$o = O->new;\n" . qq{print \$o->m1 + \$o->m$_[0], "\\n";\n} });
axis(name => 'stmts-hash', group => 'source', base => 500,
     desc => '`$h{I} = I;` x N, one flat file',
     gen => sub { "my %h;\n" . lines($_[0], sub { "\$h{$_[0]} = $_[0];\n" })
                  . qq{print scalar(keys %h), "\\n";\n} });
axis(name => 'stmts-if', group => 'source', base => 400,
     desc => '`if ($x) { $s += I }` x N (compound statements in one block)',
     gen => sub { "my \$x = 1; my \$s = \@ARGV;\n" . lines($_[0], sub { "if (\$x) { \$s += $_[0] }\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'stmts-one-line', group => 'source', base => 500,
     desc => 'N statements `$s += I;` on ONE line',
     gen => sub { "my \$s = \@ARGV; " . lines($_[0], sub { "\$s += $_[0]; " }) . qq{print "\$s\\n";\n} });
axis(name => 'stmt-modifiers', group => 'source', base => 400,
     desc => '`$s += I if $x;` x N (statement modifiers)',
     gen => sub { "my \$x = 1; my \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += $_[0] if \$x;\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'for-modifiers', group => 'source', base => 300,
     desc => '`$s += $_ for 1 .. 2;` x N (loop modifiers)',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += \$_ * $_[0] for 1 .. 2;\n" })
                  . qq{print "\$s\\n";\n} });

# --- declarations -----------------------------------------------------------
axis(name => 'my-decls', group => 'source', base => 500,
     desc => '`my $vI = I;` x N, one flat file',
     gen => sub { lines($_[0], sub { "my \$v$_[0] = $_[0];\n" }) . qq{print \$v1 + \$v$_[0], "\\n";\n} });
axis(name => 'my-decls-sub', group => 'source', base => 500,
     desc => '`my $vI = I;` x N inside ONE sub body',
     gen => sub { "sub f {\n" . lines($_[0], sub { "  my \$v$_[0] = $_[0];\n" })
                  . "  return \$v1 + \$v$_[0];\n}\nprint f(), \"\\n\";\n" });
axis(name => 'locals', group => 'source', base => 300,
     desc => '`local $gI = I;` x N inside one sub',
     gen => sub { my $n = $_[0]; "our (" . join(', ', map { "\$g$_" } 1 .. $n) . ");\nsub f {\n"
                  . lines($n, sub { "  local \$g$_[0] = $_[0];\n" }) . "  return \$g1 + \$g$n;\n}\n"
                  . qq{print f(), "\\n";\n} });
axis(name => 'use-constant', group => 'source', base => 300,
     desc => '`use constant CI => I;` x N, then one use of the first and last',
     gen => sub { my $n = $_[0]; lines($n, sub { "use constant C$_[0] => $_[0];\n" })
                  . qq{print C1 + C$n, "\\n";\n} });
axis(name => 'begin-blocks', group => 'source', base => 200,
     desc => '`BEGIN { $b += I }` x N',
     gen => sub { "our \$b;\n" . lines($_[0], sub { "BEGIN { \$b += $_[0] }\n" }) . qq{print "\$b\\n";\n} });

# --- subs, packages, modules ------------------------------------------------
axis(name => 'subs', group => 'source', base => 300,
     desc => 'N subs `sub fI { return I }`, the first and last called',
     gen => sub { my $n = $_[0]; lines($n, sub { "sub f$_[0] { return $_[0] }\n" })
                  . qq{print f1() + f$n(), "\\n";\n} });
axis(name => 'subs-called', group => 'source', base => 300,
     desc => 'N subs, each called once (`$s += fI();`)',
     gen => sub { my $n = $_[0]; lines($n, sub { "sub f$_[0] { return $_[0] }\n" })
                  . "my \$s = \@ARGV;\n" . lines($n, sub { "\$s += f$_[0]();\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'packages', group => 'source', base => 300,
     desc => 'N `package PI; our $v = I; sub f { $v }` sections',
     gen => sub { my $n = $_[0]; lines($n, sub { "package P$_[0]; our \$v = $_[0]; sub f { return \$v }\n" })
                  . "package main;\n" . qq{print P1::f() + P$n\::f(), "\\n";\n} });
axis(name => 'proto-subs', group => 'source', base => 300,
     desc => 'N subs `sub pI($) { $_[0] + I }`, each called once paren-less',
     gen => sub { my $n = $_[0]; lines($n, sub { "sub p$_[0](\$) { return \$_[0] + $_[0] }\n" })
                  . "my \$s = \@ARGV;\n" . lines($n, sub { "\$s += p$_[0] 1;\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'proto-calls', group => 'source', base => 400,
     desc => 'one `sub p($$)` called paren-less N times',
     gen => sub { "sub p(\$\$) { return \$_[0] + \$_[1] }\nmy \$s = \@ARGV;\n"
                  . lines($_[0], sub { "\$s += p $_[0], 1;\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'lexical-subs', group => 'source', base => 200,
     desc => 'N `my sub lI { I }`, the first and last called',
     gen => sub { my $n = $_[0]; "use v5.26;\n" . lines($n, sub { "my sub l$_[0] { return $_[0] }\n" })
                  . qq{print l1() + l$n(), "\\n";\n} });
axis(name => 'use-same', group => 'source', base => 300,
     desc => '`use strict; use warnings;` repeated N times',
     gen => sub { lines($_[0], sub { "use strict;\nuse warnings;\n" }) . qq{print "ok $_[0]\\n";\n} });
axis(name => 'use-modules', group => 'source', base => 20,
     desc => 'N small modules (5 exported prototyped subs each) `use`d from lib/',
     gen => sub { modules_case($_[0], 'use') });
axis(name => 'require-modules', group => 'source', base => 20,
     desc => 'the same N modules `require`d (no import)',
     gen => sub { modules_case($_[0], 'require') });

sub modules_case {
    my ($n, $how) = @_;
    my %files;
    for my $i (1 .. $n) {
        my @subs = map { "f${i}_$_" } 1 .. 5;
        $files{"lib/M$i.pm"} = "package M$i;\nuse strict;\nuse Exporter 'import';\n"
            . "our \@EXPORT = qw(@subs);\n"
            . join('', map { "sub f${i}_$_(\$) { return \$_[0] + $_ }\n" } 1 .. 5) . "1;\n";
    }
    my $main = "use lib 'lib';\n";
    if ($how eq 'use') {
        $main .= lines($n, sub { "use M$_[0];\n" }) . "my \$s = \@ARGV;\n"
               . lines($n, sub { "\$s += f$_[0]_1 1;\n" });
    } else {
        $main .= lines($n, sub { "require M$_[0];\n" }) . "my \$s = \@ARGV;\n"
               . lines($n, sub { "\$s += M$_[0]::f$_[0]_1(1);\n" });
    }
    return { main => $main . qq{print "\$s\\n";\n}, files => \%files };
}

# --- nesting ----------------------------------------------------------------
axis(name => 'nest-if', group => 'source', base => 50,
     desc => '`if ($x) {` nested N deep',
     gen => sub { my $n = $_[0]; "my \$x = 1; my \$s = \@ARGV;\n" . ("if (\$x) {\n" x $n) . "\$s += $n;\n"
                  . ("}\n" x $n) . qq{print "\$s\\n";\n} });
axis(name => 'nest-for', group => 'source', base => 40,
     desc => '`for my $iK (1) {` nested N deep',
     gen => sub { my $n = $_[0]; "my \$s = \@ARGV;\n" . lines($n, sub { "for my \$i$_[0] (1) {\n" })
                  . "\$s += \$i1 + $n;\n" . ("}\n" x $n) . qq{print "\$s\\n";\n} });
axis(name => 'nest-block', group => 'source', base => 50,
     desc => 'bare blocks `{` nested N deep, a `my` in each',
     gen => sub { my $n = $_[0]; "my \$s = \@ARGV;\n" . lines($n, sub { "{ my \$v$_[0] = 1;\n" })
                  . "\$s = \$v1 + $n;\n" . ("}\n" x $n) . qq{print "\$s\\n";\n} });
axis(name => 'nest-anon-sub', group => 'source', base => 30,
     desc => 'anonymous subs nested N deep, each called',
     gen => sub { my $n = $_[0]; my $e = "$n";
                  $e = "(sub { return $e })->()" for 1 .. $n;
                  "my \$r = $e;\nprint \"\$r\\n\";\n" });
axis(name => 'nest-closure-vars', group => 'source', base => 30,
     desc => 'anonymous subs nested N deep, each level declaring a lexical the innermost reads',
     gen => sub { my $n = $_[0]; my $body = "return " . join(' + ', map { "\$v$_" } 1 .. $n) . ";";
                  for my $k (reverse 1 .. $n) { $body = "my \$v$k = 1; return (sub { $body })->();" }
                  "my \$r = (sub { $body })->();\nprint \"\$r\\n\";\n" });
axis(name => 'elsif-chain', group => 'source', base => 200,
     desc => 'an `if / elsif` chain of N arms',
     gen => sub { my $n = $_[0]; "my \$x = " . ($n - 1) . "; my \$r;\nif (\$x == 0) { \$r = 0 }\n"
                  . join('', map { "elsif (\$x == $_) { \$r = $_ }\n" } 1 .. $n - 1)
                  . "else { \$r = -1 }\n" . qq{print "\$r\\n";\n} });
axis(name => 'ternary-chain', group => 'source', base => 100,
     desc => 'a ternary chain `$x == 0 ? 0 : $x == 1 ? 1 : ...` of N arms',
     gen => sub { my $n = $_[0]; "my \$x = " . ($n - 1) . ";\nmy \$r = "
                  . join('', map { "\$x == $_ ? $_ :\n" } 0 .. $n - 1) . " -1;\n" . qq{print "\$r\\n";\n} });

# --- one expression ---------------------------------------------------------
axis(name => 'expr-plus-const', group => 'source', base => 300,
     desc => 'one expression `1 + 2 + ... + N` (constants)',
     gen => sub { "my \$s = " . join(' + ', 1 .. $_[0]) . ";\nprint \"\$s\\n\";\n" });
axis(name => 'expr-plus-var', group => 'source', base => 300,
     desc => 'one expression `$x + $x + ...` of N terms',
     gen => sub { "my \$x = 1;\nmy \$s = " . join(' + ', ('$x') x $_[0]) . ";\nprint \"\$s\\n\";\n" });
axis(name => 'expr-concat', group => 'source', base => 300,
     desc => 'one expression `$x . $x . ...` of N terms',
     gen => sub { "my \$x = 'a';\nmy \$s = " . join(' . ', ('$x') x $_[0]) . ";\nprint length(\$s), \"\\n\";\n" });
axis(name => 'expr-and', group => 'source', base => 300,
     desc => 'one expression `$x && $x && ...` of N terms',
     gen => sub { "my \$x = 1;\nmy \$s = " . join(' && ', ('$x') x ($_[0] - 1), $_[0]) . ";\nprint \"\$s\\n\";\n" });
axis(name => 'paren-depth', group => 'source', base => 100,
     desc => 'one expression nested N parentheses deep `(((... $x + 1 ...) + 1) + 1)`',
     gen => sub { my $n = $_[0]; "my \$x = \@ARGV;\nmy \$s = " . ('(' x $n) . '$x' . (' + 1)' x $n) . ";\nprint \"\$s\\n\";\n" });
axis(name => 'list-literal', group => 'source', base => 1000,
     desc => 'one list literal `(1, 2, ..., N)`',
     gen => sub { "my \@a = (" . join(', ', 1 .. $_[0]) . ");\nprint scalar(\@a), \" \$a[-1]\\n\";\n" });
axis(name => 'qw-words', group => 'source', base => 1000,
     desc => 'one `qw(w1 ... wN)`',
     gen => sub { "my \@a = qw(" . join(' ', map { "w$_" } 1 .. $_[0]) . ");\nprint scalar(\@a), \" \$a[-1]\\n\";\n" });
axis(name => 'hash-literal', group => 'source', base => 500,
     desc => 'one hash literal `(k1 => 1, ..., kN => N)`',
     gen => sub { "my %h = (" . join(', ', map { "k$_ => $_" } 1 .. $_[0]) . ");\nprint scalar(keys %h), \" \$h{k$_[0]}\\n\";\n" });
axis(name => 'nested-aref', group => 'source', base => 100,
     desc => 'a data literal `[[[ ... ]]]` nested N deep',
     gen => sub { my $n = $_[0]; "my \$d = " . ('[' x $n) . "$n" . (']' x $n) . ";\nmy \$k = 0;\n"
                  . "while (ref \$d) { \$d = \$d->[0]; \$k++ }\nprint \"\$k \$d\\n\";\n" });
axis(name => 'nested-href', group => 'source', base => 100,
     desc => 'a data literal `{a => {a => ... }}` nested N deep',
     gen => sub { my $n = $_[0]; "my \$d = " . ('{a => ' x $n) . "$n" . ('}' x $n) . ";\nmy \$k = 0;\n"
                  . "while (ref \$d) { \$d = \$d->{a}; \$k++ }\nprint \"\$k \$d\\n\";\n" });
axis(name => 'assign-targets', group => 'source', base => 300,
     desc => 'one list assignment of N targets `my ($a1, ..., $aN) = (1 .. N)`',
     gen => sub { my $n = $_[0]; "my (" . join(', ', map { "\$a$_" } 1 .. $n) . ") = (1 .. $n);\n"
                  . qq{print \$a1 + \$a$n, "\\n";\n} });
axis(name => 'call-args', group => 'source', base => 500,
     desc => 'one call with N arguments `f(1, ..., N)`',
     gen => sub { "sub f { return scalar(\@_) . ' ' . \$_[-1] }\nprint f(" . join(', ', 1 .. $_[0]) . "), \"\\n\";\n" });
axis(name => 'method-chain', group => 'source', base => 200,
     desc => 'a chain of N method calls `$o->m->m->...`',
     gen => sub { "package O; sub new { return bless { n => 0 }, shift } sub mm { \$_[0]{n}++; return \$_[0] }\n"
                  . "package main;\nmy \$o = O->new;\nmy \$r = \$o" . ('->mm' x $_[0]) . ";\nprint \$r->{n}, \"\\n\";\n" });
axis(name => 'subscript-chain', group => 'source', base => 200,
     desc => 'a chain of N hash subscripts `$x->{a}{a}...`',
     gen => sub { my $n = $_[0]; "my \$x = {};\n\$x->" . ('{a}' x $n) . " = $n;\nmy \$k = 0;\n"
                  . "while (ref \$x) { \$x = \$x->{a}; \$k++ }\nprint \"\$k \$x\\n\";\n" });
axis(name => 'aref-chain', group => 'source', base => 200,
     desc => 'a chain of N array subscripts `$x->[0][0]...`',
     gen => sub { my $n = $_[0]; "my \$x = [];\n\$x->" . ('[0]' x $n) . " = $n;\nmy \$k = 0;\n"
                  . "while (ref \$x) { \$x = \$x->[0]; \$k++ }\nprint \"\$k \$x\\n\";\n" });
axis(name => 'map-chain', group => 'source', base => 100,
     desc => 'a chain of N `map { $_ + 1 }` over a 3-element list',
     gen => sub { "my \@b = " . ('map { $_ + 1 } ' x $_[0]) . "(1, 2, 3);\nprint \"\@b\\n\";\n" });
axis(name => 'grep-sort-chain', group => 'source', base => 100,
     desc => 'a chain of N alternating `grep { $_ }` / `sort { $a <=> $b }`',
     gen => sub { "my \@b = " . join('', map { $_ % 2 ? 'grep { $_ } ' : 'sort { $a <=> $b } ' } 1 .. $_[0])
                  . "(3, 1, 2);\nprint \"\@b $_[0]\\n\";\n" });

# --- strings, heredocs, regexes ---------------------------------------------
axis(name => 'str-single', group => 'source', base => 20000,
     desc => "a single-quoted string of N characters",
     gen => sub { "my \$s = '" . ('a' x $_[0]) . "';\nprint length(\$s), \"\\n\";\n" });
axis(name => 'str-double', group => 'source', base => 20000,
     desc => 'a double-quoted string of N characters, no interpolation',
     gen => sub { "my \$s = \"" . ('a' x $_[0]) . "\";\nprint length(\$s), \"\\n\";\n" });
axis(name => 'str-interp', group => 'source', base => 300,
     desc => 'a double-quoted string with N interpolations `"$x $x ..."`',
     gen => sub { "my \$x = 'ab';\nmy \$s = \"" . join(' ', ('$x') x $_[0]) . "\";\nprint length(\$s), \"\\n\";\n" });
axis(name => 'str-interp-block', group => 'source', base => 100,
     desc => 'a double-quoted string with N `@{[ $x ]}`',
     gen => sub { "my \$x = 'ab';\nmy \$s = \"" . join(' ', ('@{[ $x ]}') x $_[0]) . "\";\nprint length(\$s), \"\\n\";\n" });
axis(name => 'str-escapes', group => 'source', base => 3000,
     desc => 'a double-quoted string of N escapes `"\t\t..."`',
     gen => sub { "my \$s = \"" . ('\t' x $_[0]) . "\";\nprint length(\$s), \"\\n\";\n" });
axis(name => 'strs-interp', group => 'source', base => 400,
     desc => 'N statements each with one interpolating string `$s .= "v$x";`',
     gen => sub { "my \$x = 1; my \$s = '';\n" . lines($_[0], sub { "\$s .= \"v\$x$_[0]\";\n" })
                  . qq{print length(\$s), "\\n";\n} });
axis(name => 'heredoc-lines', group => 'source', base => 3000,
     desc => 'one interpolating heredoc of N lines',
     gen => sub { "my \$x = 'ab';\nmy \$s = <<\"END\";\n" . lines($_[0], sub { "line \$x $_[0]\n" })
                  . "END\nprint length(\$s), \"\\n\";\n" });
axis(name => 'heredocs', group => 'source', base => 200,
     desc => 'N one-line interpolating heredocs',
     gen => sub { "my \$x = 'ab'; my \$s = '';\n" . lines($_[0], sub { "\$s .= <<\"E$_[0]\";\nl \$x $_[0]\nE$_[0]\n" })
                  . qq{print length(\$s), "\\n";\n} });
axis(name => 'regex-chars', group => 'source', base => 5000,
     desc => 'one regex literal of N characters',
     gen => sub { "my \$s = 'a' x $_[0];\nprint((\$s =~ /^" . ('a' x $_[0]) . "\$/) ? \"y\\n\" : \"n\\n\");\n" });
axis(name => 'regex-alts', group => 'source', base => 300,
     desc => 'one regex of N alternatives',
     gen => sub { "my \$s = 'a$_[0]';\nprint((\$s =~ /^(?:" . join('|', map { "a$_" } 1 .. $_[0]) . ")\$/) ? \"y\\n\" : \"n\\n\");\n" });
axis(name => 'regex-groups', group => 'source', base => 200,
     desc => 'one regex of N capture groups',
     gen => sub { "my \$s = 'a' x $_[0];\nmy \@m = \$s =~ /^" . ('(a)' x $_[0]) . "\$/;\nprint scalar(\@m), \"\\n\";\n" });
axis(name => 'regex-literals', group => 'source', base => 300,
     desc => 'N statements each with its own regex literal',
     gen => sub { "my \$s = 'abc'; my \$c = \@ARGV;\n" . lines($_[0], sub { "\$c++ if \$s =~ /b|x$_[0]/;\n" })
                  . qq{print "\$c\\n";\n} });
axis(name => 'subst-literals', group => 'source', base => 300,
     desc => 'N statements each with its own `s///`',
     gen => sub { "my \$s = 'abc'; my \$t; my \$c = \@ARGV;\n"
                  . lines($_[0], sub { "(\$t = \$s) =~ s/b/x$_[0]/; \$c++ if \$t ne \$s;\n" })
                  . qq{print "\$c\\n";\n} });
axis(name => 'tr-ops', group => 'source', base => 300,
     desc => 'N statements each with a `tr///`',
     gen => sub { "my \$s = 'abcabc'; my \$c = \@ARGV;\n" . lines($_[0], sub { "\$c += (\$s =~ tr/a-c//);\n" })
                  . qq{print "\$c\\n";\n} });

# --- closures, labels, evals ------------------------------------------------
axis(name => 'closures-count', group => 'source', base => 200,
     desc => 'N anonymous subs, each capturing its own file lexical',
     gen => sub { my $n = $_[0]; "my \@f;\n" . lines($n, sub { "my \$v$_[0] = $_[0]; push \@f, sub { return \$v$_[0] };\n" })
                  . qq{print \$f[0]->() + \$f[-1]->(), "\\n";\n} });
axis(name => 'closure-captures', group => 'source', base => 200,
     desc => 'ONE anonymous sub capturing N file lexicals',
     gen => sub { my $n = $_[0]; lines($n, sub { "my \$v$_[0] = $_[0];\n" })
                  . "my \$f = sub { return " . join(' + ', map { "\$v$_" } 1 .. $n) . " };\n"
                  . qq{print \$f->(), "\\n";\n} });
axis(name => 'file-lexicals-subs', group => 'source', base => 200,
     desc => 'N file lexicals, each read by its own NAMED sub (capture promotion)',
     gen => sub { my $n = $_[0]; lines($n, sub { "my \$v$_[0] = $_[0];\nsub g$_[0] { return \$v$_[0] }\n" })
                  . qq{print g1() + g$n(), "\\n";\n} });
axis(name => 'labels', group => 'source', base => 200,
     desc => 'N labelled loops `LI: for my $j (1) { next LI }`',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "L$_[0]: for my \$j (1) { \$s += $_[0]; next L$_[0] }\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'gotos', group => 'source', base => 200,
     desc => 'N `goto LI; ...; LI:` pairs in one block',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "goto L$_[0];\n\$s += 1000;\nL$_[0]: \$s += $_[0];\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'string-evals', group => 'source', base => 50,
     desc => 'N string-eval call sites `$s += eval "I";`',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += eval \"$_[0]\";\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'eval-blocks', group => 'source', base => 100,
     desc => 'N `eval { $s += I };` blocks in one file',
     gen => sub { "my \$s = \@ARGV;\n" . lines($_[0], sub { "eval { \$s += $_[0] };\n" }) . qq{print "\$s\\n";\n} });

# --- text that is not code --------------------------------------------------
axis(name => 'comments', group => 'source', base => 5000,
     desc => 'N comment lines and one statement',
     gen => sub { lines($_[0], sub { "# comment line $_[0]\n" }) . qq{print "ok $_[0]\\n";\n} });
axis(name => 'pod', group => 'source', base => 5000,
     desc => 'a POD block of N lines and one statement',
     gen => sub { "=pod\n\n" . lines($_[0], sub { "line $_[0] of pod\n\n" }) . "=cut\n\n" . qq{print "ok $_[0]\\n";\n} });
axis(name => 'data-lines', group => 'source', base => 5000,
     desc => 'a `__DATA__` section of N lines, counted by the program',
     gen => sub { "my \$c = 0;\n\$c++ while <DATA>;\nprint \"\$c\\n\";\n__DATA__\n" . lines($_[0], sub { "data line $_[0]\n" }) });

# --- DATA-SIZE examples (the runtime review's; phase R beside perl) ---------
axis(name => 'data-concat', group => 'data', base => 200000,
     desc => '`$s .= "a"` N times, then length',
     gen => sub { "my \$s = ''; \$s .= 'a' for 1 .. $_[0];\nprint length(\$s), \"\\n\";\n" });
axis(name => 'data-push-shift', group => 'data', base => 200000,
     desc => '`push` N elements, then `shift` them all',
     gen => sub { "my \@a; push \@a, \$_ for 1 .. $_[0]; my \$s = 0;\n\$s += shift \@a while \@a;\nprint \"\$s\\n\";\n" });
axis(name => 'data-hash', group => 'data', base => 200000,
     desc => 'insert N keys into a hash, then look each up',
     gen => sub { "my %h; \$h{\$_} = \$_ for 1 .. $_[0]; my \$s = 0;\n\$s += \$h{\$_} for 1 .. $_[0];\nprint \"\$s\\n\";\n" });

# --- MEMORY-RETENTION example (constant live data; peak RSS must not grow) --
axis(name => 'retain-eval-same', group => 'retention', base => 2000,
     desc => 'the SAME string eval N times in a loop (live data constant)',
     gen => sub { "my \$s = 0;\nfor my \$i (1 .. $_[0]) { \$s += eval '1 + 1' }\nprint \"\$s\\n\";\n" });

# --- s552q (the code generator review, #6589): the emitted SHAPE -----------
# A file-level `my` makes the rest of the file ONE top-level form (a `p-let`
# around it); without one, every statement is a top-level form of its own.
# Each `-our` axis is its neighbour above with the SAME statements and the
# counters declared `our`: the pair is the one-form-vs-many-forms measurement
# of phase C.  And the statement kinds that nest the REST of their block in
# the output (`my`, `local`, a lexical filehandle) beside two that do not.
axis(name => 'stmts-assign-our', group => 'source', base => 500,
     desc => '`$s += I;` x N after `our $s` (stmts-assign as N top-level forms)',
     gen => sub { "our \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += $_[0];\n" }) . qq{print "\$s\\n";\n} });
axis(name => 'regex-literals-our', group => 'source', base => 300,
     desc => 'regex-literals with `our` counters (N top-level forms)',
     gen => sub { "our \$s = 'abc'; our \$c = \@ARGV;\n" . lines($_[0], sub { "\$c++ if \$s =~ /b|x$_[0]/;\n" })
                  . qq{print "\$c\\n";\n} });
axis(name => 'labels-our', group => 'source', base => 200,
     desc => 'labels with an `our` counter (N top-level forms)',
     gen => sub { "our \$s = \@ARGV;\n" . lines($_[0], sub { "L$_[0]: for my \$j (1) { \$s += $_[0]; next L$_[0] }\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'for-modifiers-our', group => 'source', base => 300,
     desc => 'for-modifiers with an `our` counter (N top-level forms)',
     gen => sub { "our \$s = \@ARGV;\n" . lines($_[0], sub { "\$s += \$_ * $_[0] for 1 .. 2;\n" })
                  . qq{print "\$s\\n";\n} });
axis(name => 'fh-lexicals', group => 'source', base => 100,
     desc => '`open my $fI, \'<\', $0` x N inside ONE sub (a lexical handle nests the rest twice: let + scope-close)',
     gen => sub { my $n = $_[0]; "sub f {\n  my \$c = \@ARGV;\n"
                  . lines($n, sub { "  open my \$f$_[0], '<', \$0 or die; \$c++ if defined <\$f$_[0]>;\n" })
                  . "  return \$c;\n}\nprint f(), \"\\n\";\n" });
axis(name => 'states', group => 'source', base => 300,
     desc => '`state $sI = I;` x N inside ONE sub (a declaration that does NOT nest)',
     gen => sub { my $n = $_[0]; "use feature 'state';\nsub f {\n" . lines($n, sub { "  state \$s$_[0] = $_[0];\n" })
                  . "  return \$s1 + \$s$n;\n}\nprint f(), \"\\n\";\n" });
axis(name => 'ours-sub', group => 'source', base => 300,
     desc => '`our $oI = I;` x N inside ONE sub (a declaration that does NOT nest)',
     gen => sub { my $n = $_[0]; "sub f {\n" . lines($n, sub { "  our \$o$_[0] = $_[0];\n" })
                  . "  return \$o1 + \$o$n;\n}\nprint f(), \"\\n\";\n" });
axis(name => 'locals-file', group => 'source', base => 100,
     desc => '`local $gI = I;` x N at FILE level (each nests the rest of the file)',
     gen => sub { my $n = $_[0]; "our (" . join(', ', map { "\$g$_" } 1 .. $n) . ");\n"
                  . lines($n, sub { "local \$g$_[0] = $_[0];\n" }) . qq{print \$g1 + \$g$n, "\\n";\n} });

# ============================================ s552s: THE RUNTIME'S AXES (#6590)
# (the runtime review, docs/scaling-review-s552.md Part 3).  DATA axes grow
# the DATA a small program works on -- bytes, elements, keys, depth,
# iterations -- and are RUN beside perl (phase R); perl is the oracle of
# complexity, so an axis is a finding when PCL's exponent is higher than
# perl's or the ratio PCL / perl GROWS with N, not when both are quadratic
# (the `-control` axes are quadratic in perl too, on purpose).  RETENTION
# axes run a loop N times whose LIVE data is constant: the live heap after a
# full GC at the end (Rlive) and the peak RSS must not grow with N.
# A template's __N__ is the size; every counter starts at `@ARGV` (#6593).
# Without --sizes, a data / retention axis GROWS: N, 2N, 4N, ... until PCL's
# run is measurable (net 1 s, and perl's net 0.1 s) or long (15 s), at most
# --grow-max sizes; the exponents are taken over the LAST three sizes.
sub dax {
    my ($name, $group, $base, $desc, $tmpl, %extra) = @_;
    axis(name => $name, group => $group, base => $base, desc => $desc, %extra,
         gen => sub { (my $t = $tmpl) =~ s/__N__/$_[0]/g; $t });
}

# --- strings: append to every kind of place --------------------------------
dax('data-str-append-hash', 'data', 50000, '`$h{s} .= "ab"` x N (append to a hash element)', <<'P');
my %h = (s => ''); $h{s} .= 'ab' for 1 .. __N__;
print length($h{s}), "\n";
P
dax('data-str-append-elem', 'data', 50000, '`$a[0] .= "ab"` x N (append to an array element)', <<'P');
my @a = (''); $a[0] .= 'ab' for 1 .. __N__;
print length($a[0]), "\n";
P
dax('data-str-append-obj', 'data', 50000, '`$self->{buf} .= $x` in a method, x N (an object buffer)', <<'P');
package Buf; sub new { return bless { buf => '' }, shift } sub add { $_[0]{buf} .= $_[1]; return }
package main; my $o = Buf->new; $o->add('ab') for 1 .. __N__;
print length($o->{buf}), "\n";
P
dax('data-str-append-our', 'data', 50000, '`$s .= "ab"` x N on a package variable', <<'P');
our $s = ''; $s .= 'ab' for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-append-closure', 'data', 50000, '`$s .= $_[0]` x N in a closure over a lexical (a boxed capture)', <<'P');
my $s = ''; my $f = sub { $s .= $_[0] }; $f->('ab') for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-append-ref', 'data', 50000, '`$$r .= "ab"` x N through a reference', <<'P');
my $s = ''; my $r = \$s; $$r .= 'ab' for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-append-arg', 'data', 50000, '`$_[0] .= "ab"` x N through @_ aliasing', <<'P');
sub app { $_[0] .= 'ab'; return } my $s = ''; app($s) for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-concat-assign', 'data', 50000, '`$s = $s . "ab"` x N (perl appends in place)', <<'P');
my $s = ''; $s = $s . 'ab' for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-interp-assign', 'data', 50000, '`$s = "${s}ab"` x N (perl appends in place)', <<'P');
my $s = ''; $s = "${s}ab" for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-interp-assign-plain', 'data', 50000, '`$s = "$s, $_"` x N (the plain `$s` spelling)', <<'P');
my $s = ''; $s = "$s, $_" for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-elem-self-concat', 'data', 50000, '`$o{buf} = $o{buf} . "ab"` x N (an element appended by assignment)', <<'P');
my %o = (buf => ''); $o{buf} = $o{buf} . "ab" for 1 .. __N__;
print length($o{buf}), "\n";
P
dax('data-str-elem-interp-assign', 'data', 50000, '`$o{buf} = "$o{buf}ab"` x N', <<'P');
my %o = (buf => ''); $o{buf} = "$o{buf}ab" for 1 .. __N__;
print length($o{buf}), "\n";
P
dax('data-str-our-interp-assign', 'data', 50000, '`$s = "${s}ab"` x N on an `our $s` (a box, not a raw slot)', <<'P');
our $s = ''; $s = "${s}ab" for 1 .. __N__;
print length($s), "\n";
P
dax('data-str-sub-last-append', 'data', 20000, 'a sub whose LAST statement is `$buf .= $_[0]` (its value is the sub\'s return) called N times in void context', <<'P');
my $buf = ''; my $c = @ARGV;
sub add { $buf .= $_[0] }
add('ab') for 1 .. __N__;
print length($buf) + $c, "\n";
P
dax('data-str-method-last-append', 'data', 20000, 'a method whose LAST statement is `$self->{out} .= $_[1]` called N times in void context', <<'P');
package Out; sub new { bless { out => '' }, shift } sub emit { $_[0]{out} .= $_[1] }
package main; my $o = Out->new; $o->emit('ab') for 1 .. __N__;
print length($o->{out}) + @ARGV, "\n";
P
dax('data-str-sub-return-append', 'data', 20000, 'a sub that appends and then `return;`s (the control for the two above)', <<'P');
my $buf = ''; my $c = @ARGV;
sub add { $buf .= $_[0]; return }
add('ab') for 1 .. __N__;
print length($buf) + $c, "\n";
P
dax('data-str-prepend-control', 'data', 20000, '`$s = "ab$s"` x N (quadratic in perl too: a CONTROL)', <<'P');
my $s = ''; $s = "ab$s" for 1 .. __N__;
print length($s), "\n";
P
# --- strings: walk a string of N characters --------------------------------
dax('data-str-substr-read', 'data', 50000, '`substr($s, $i, 1)` for every position of a string of 2N chars', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for my $i (0 .. length($s) - 1) { $c++ if substr($s, $i, 1) eq 'b' }
print "$c\n";
P
dax('data-str-substr-4arg', 'data', 50000, '`substr($s, $i, 1, "c")` at every other position (an in-place edit)', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for (my $i = 1; $i < length $s; $i += 2) { substr($s, $i, 1, 'c') }
$c += ($s =~ tr/c//); print "$c\n";
P
dax('data-str-substr-lvalue', 'data', 50000, '`substr($s, $i, 1) = "c"` at every other position', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for (my $i = 1; $i < length $s; $i += 2) { substr($s, $i, 1) = 'c' }
$c += ($s =~ tr/c//); print "$c\n";
P
dax('data-str-substr-bytes', 'data', 5000, '`substr($s, $i, 1)` under `use bytes` over a string of 2N chars (#6591)', <<'P');
use bytes; my $s = 'ab' x __N__; my $c = @ARGV;
for my $i (0 .. length($s) - 1) { $c++ if substr($s, $i, 1) eq 'b' }
print "$c\n";
P
dax('data-str-vec-sieve', 'data', 5000, 'a `vec` bit-vector sieve of Eratosthenes up to N (#6591 calibration)', <<'P');
my $n = __N__; my $v = ''; my $c = @ARGV;
for my $i (2 .. $n) { next if vec($v, $i, 1); $c++; for (my $j = $i * $i; $j <= $n; $j += $i) { vec($v, $j, 1) = 1 } }
print "$c\n";
P
dax('data-str-vec-read', 'data', 5000, '`vec($s, $i, 8)` for every byte of a string of N bytes', <<'P');
my $s = 'ab' x (__N__ / 2); my $c = @ARGV;
for my $i (0 .. length($s) - 1) { $c += vec($s, $i, 8) }
print "$c\n";
P
dax('data-str-length-cond', 'data', 50000, '`$i++ while $i < length $s` over a string of 2N chars', <<'P');
my $s = 'ab' x __N__; my $i = @ARGV;
$i++ while $i < length $s;
print "$i\n";
P
dax('data-str-index-scan', 'data', 50000, '`index($s, "b", $p)` from each hit to the next over 2N chars', <<'P');
my $s = 'ab' x __N__; my ($c, $p) = (scalar(@ARGV), 0);
while (($p = index($s, 'b', $p)) >= 0) { $c++; $p++ }
print "$c\n";
P
dax('data-str-rindex-scan', 'data', 50000, '`rindex($s, "b", $p - 1)` from the end to the start over 2N chars', <<'P');
my $s = 'ab' x __N__; my ($c, $p) = (scalar(@ARGV), length $s);
while ($p > 0 && ($p = rindex($s, 'b', $p - 1)) >= 0) { $c++ }
print "$c\n";
P
dax('data-str-chop-loop', 'data', 50000, '`chop $s` until empty, a string of 2N chars', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
while (length $s) { chop $s; $c++ }
print "$c\n";
P
dax('data-str-front-consume', 'data', 20000, '`substr($buf, 0, 4, "")` until empty (a buffer eaten from the front; perl: O(1) each)', <<'P');
my $buf = 'abcd' x __N__; my $c = @ARGV;
while (length $buf) { my $chunk = substr($buf, 0, 4, ''); $c++ if $chunk eq 'abcd' }
print "$c\n";
P
dax('data-str-front-subst', 'data', 20000, '`$buf =~ s/^(....)//` until empty (a buffer eaten from the front by a regex)', <<'P');
my $buf = 'abcd' x __N__; my $c = @ARGV;
while ($buf =~ s/^(....)//) { $c++ if $1 eq 'abcd' }
print "$c\n";
P
dax('data-str-wide-substr', 'data', 50000, '`substr` at every position of a NON-ASCII string of 2N chars', <<'P');
my $s = "\x{263A}b" x __N__; my $c = @ARGV;
for my $i (0 .. length($s) - 1) { $c++ if substr($s, $i, 1) eq 'b' }
print "$c\n";
P
dax('data-str-wide-ord', 'data', 50000, '`ord(substr(...))` over a NON-ASCII string of 2N chars, then `length`', <<'P');
my $s = "\x{e9}\x{263A}" x __N__; my $c = @ARGV;
for my $i (0 .. length($s) - 1) { $c += ord(substr($s, $i, 1)) & 1 }
print $c + length($s), "\n";
P
dax('data-str-ops', 'data', 50000, '20 x each of reverse, uc, lc, ucfirst, tr, sprintf %s, x 2, eq, index (miss), length on a string of 2N chars', <<'P');
my $s = 'ab' x __N__; my $t = $s; my $c = @ARGV;
for (1 .. 20) {
  $c += length(scalar reverse $s) + length(uc $s) + length(lc $s) + length(ucfirst $s);
  (my $u = $s) =~ tr/a/c/; $c += length(sprintf('%s', $u)) + length($s x 2);
  $c++ if $s eq $t; $c += index($s, 'z'); $c += length $s;
}
print "$c\n";
P
dax('data-str-split-chars', 'data', 50000, '`split //` of a string of 2N chars, 5 times', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for (1 .. 5) { my @ch = split //, $s; $c += @ch }
print "$c\n";
P
dax('data-str-split-join', 'data', 50000, '`join(",", 1 .. N)` then `split /,/` of it, 5 times', <<'P');
my $c = @ARGV;
for (1 .. 5) { my $s = join(',', 1 .. __N__); my @f = split /,/, $s; $c += @f + length $s }
print "$c\n";
P
dax('data-str-unpack-all', 'data', 50000, '`unpack("C*")` and `pack("C*")` of N bytes, 5 times', <<'P');
my $s = 'ab' x (__N__ / 2); my $c = @ARGV;
for (1 .. 5) { my @b = unpack('C*', $s); my $t = pack('C*', @b); $c += @b + length $t }
print "$c\n";
P
dax('data-str-unpack-walk', 'data', 20000, '`unpack("N", substr($s, $i, 4))` over a buffer of 4N bytes (binary parsing)', <<'P');
my $s = pack('N*', 1 .. __N__); my $c = @ARGV;
for (my $i = 0; $i < length $s; $i += 4) { $c += unpack('N', substr($s, $i, 4)) }
print "$c\n";
P
dax('data-str-unpack-skip', 'data', 20000, '`unpack("x$i N", $s)` over a buffer of 4N bytes (a skip count into one string)', <<'P');
my $s = pack('N*', 1 .. __N__); my $c = @ARGV;
for (my $i = 0; $i < length $s; $i += 4) { $c += unpack("x$i N", $s) }
print "$c\n";
P
dax('data-str-sprintf-items', 'data', 20000, '`sprintf("%s," x N, 1 .. N)`, 5 times', <<'P');
my $c = @ARGV;
for (1 .. 5) { my $s = sprintf('%s,' x __N__, 1 .. __N__); $c += length $s }
print "$c\n";
P
dax('data-str-numify', 'data', 50000, '`"$_"` then `+ 0` of N numbers (stringify / numify)', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $t = "$_"; $c += $t + 0.5 }
print "$c\n";
P

# --- regexes ----------------------------------------------------------------
dax('data-re-match-g', 'data', 50000, '`$c++ while $s =~ /b/g` over 2N chars', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
$c++ while $s =~ /b/g;
print "$c\n";
P
dax('data-re-match-g-capture', 'data', 50000, '`$c += length $1 while $s =~ /(b)/g` over 2N chars', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
$c += length $1 while $s =~ /(b)/g;
print "$c\n";
P
dax('data-re-lexer-G', 'data', 20000, '`while ($s =~ /\G(\d+),?/gc)` over N numbers (a tokenizer)', <<'P');
my $s = join(',', 1 .. __N__); my $c = @ARGV;
while ($s =~ /\G(\d+),?/gc) { $c += $1 }
print "$c\n";
P
dax('data-re-lexer-alt', 'data', 20000, 'a lexer: `if (/\G\d+/gc) ... elsif (/\G,/gc) ...` with failing alternatives, over N numbers', <<'P');
my $s = join(',', 1 .. __N__) . ';'; my ($c, $k) = (scalar(@ARGV), 0);
while (1) {
  if    ($s =~ /\G([a-z]+)/gc) { $k++ }
  elsif ($s =~ /\G(\d+)/gc)    { $c += $1 }
  elsif ($s =~ /\G,/gc)        { $k++ }
  else  { last }
}
print "$c $k ", pos($s), "\n";
P
dax('data-re-match-list', 'data', 50000, '`my @m = ($s =~ /(\d+)/g)` over N numbers, 5 times', <<'P');
my $s = join(' ', 1 .. __N__); my $c = @ARGV;
for (1 .. 5) { my @m = ($s =~ /(\d+)/g); $c += @m }
print "$c\n";
P
dax('data-re-subst-g', 'data', 50000, '`s/b/c/g` over 2N chars, 5 times', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for (1 .. 5) { (my $t = $s) =~ s/b/c/g; $c += ($t =~ tr/c//) }
print "$c\n";
P
dax('data-re-subst-e', 'data', 20000, '`s/(\d+)/$1 + 1/ge` over N numbers', <<'P');
my $s = join(' ', 1 .. __N__); my $c = @ARGV;
$s =~ s/(\d+)/$1 + 1/ge; $c += length $s;
print "$c\n";
P
dax('data-re-split-re', 'data', 50000, '`split /\s*,\s*/` of N fields, 5 times', <<'P');
my $s = join(' , ', 1 .. __N__); my $c = @ARGV;
for (1 .. 5) { my @f = split /\s*,\s*/, $s; $c += @f }
print "$c\n";
P
dax('data-re-no-match', 'data', 50000, '`$s =~ /x/` (no match) and `/^a.*z$/` over 2N chars, 20 times', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
for (1 .. 20) { $c++ if $s =~ /x/; $c++ if $s =~ /^a.*z$/; $c++ if $s =~ /b$/ }
print "$c\n";
P
dax('data-re-growing', 'data', 20000, '`$s .= "ab"; $c++ if $s =~ /ab$/` N times (a match on a growing string)', <<'P');
my $s = ''; my $c = @ARGV;
for (1 .. __N__) { $s .= 'ab'; $c++ if $s =~ /ab$/ }
print "$c\n";
P
dax('data-re-growing-start', 'data', 20000, '`$s .= "ab"; $c++ if $s =~ /^ab/` N times (an anchored match on a growing string)', <<'P');
my $s = ''; my $c = @ARGV;
for (1 .. __N__) { $s .= 'ab'; $c++ if $s =~ /^ab/ }
print "$c\n";
P
dax('data-re-tr-count', 'data', 50000, '`$c += ($s =~ tr/b//)` over 2N chars, 20 times', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
$c += ($s =~ tr/b//) for 1 .. 20;
print "$c\n";
P
dax('data-re-pos-walk', 'data', 20000, '`/\G./gc` one character at a time with `pos` read, 2N chars', <<'P');
my $s = 'ab' x __N__; my $c = @ARGV;
while ($s =~ /\G(.)/gc) { $c++ if pos($s) % 2 && $1 eq 'a' }
print "$c\n";
P

# --- arrays -----------------------------------------------------------------
dax('data-arr-unshift', 'data', 50000, '`unshift @a, $_` x N, then sum', <<'P');
my @a; unshift @a, $_ for 1 .. __N__; my $c = @ARGV; $c += $_ for @a;
print "$c $a[0]\n";
P
dax('data-arr-splice-front', 'data', 50000, '`splice(@a, 0, 1)` until empty (perl: O(1) each)', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
while (@a) { my ($x) = splice(@a, 0, 1); $c += $x }
print "$c\n";
P
dax('data-arr-splice-mid-control', 'data', 5000, '`splice(@a, @a / 2, 1)` until empty (O(N) a call in perl too: a CONTROL)', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
while (@a) { my ($x) = splice(@a, @a / 2, 1); $c += $x }
print "$c\n";
P
dax('data-arr-pop', 'data', 50000, '`push` N, then `pop` until empty', <<'P');
my @a; push @a, $_ for 1 .. __N__; my $c = @ARGV;
$c += pop @a while @a;
print "$c\n";
P
dax('data-arr-index-grow', 'data', 50000, '`$a[$i] = $i` for i ascending (growth by index store)', <<'P');
my @a; $a[$_] = $_ for 0 .. __N__ - 1; my $c = @ARGV; $c += @a;
print "$c $a[-1]\n";
P
dax('data-arr-push-ref', 'data', 50000, '`push @{$h{k}}, $_` x N (an array inside a hash)', <<'P');
my %h; push @{ $h{k} }, $_ for 1 .. __N__; my $c = @ARGV; $c += @{ $h{k} };
print "$c\n";
P
dax('data-arr-cfor-scalar', 'data', 50000, '`for (my $i = 0; $i < scalar(@a); $i++)` over N', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
for (my $i = 0; $i < scalar(@a); $i++) { $c += $a[$i] }
print "$c\n";
P
dax('data-arr-cfor-lastidx', 'data', 50000, '`for (my $i = 0; $i <= $#a; $i++)` over N', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
for (my $i = 0; $i <= $#a; $i++) { $c += $a[$i] }
print "$c\n";
P
dax('data-arr-neg-index', 'data', 50000, '`$a[-1 - $i % 10]` x N on an array of N', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
$c += $a[-1 - $_ % 10] for 1 .. __N__;
print "$c\n";
P
dax('data-arr-sort-str', 'data', 20000, '`sort @w` of N strings, 3 times', <<'P');
my @w = map { 'w' . ($_ * 7919 % __N__) } 1 .. __N__; my $c = @ARGV;
for (1 .. 3) { my @s = sort @w; $c += length $s[0] }
print "$c\n";
P
dax('data-arr-sort-num', 'data', 20000, '`sort { $a <=> $b } @n` of N numbers, 3 times', <<'P');
my @n = map { $_ * 7919 % __N__ } 1 .. __N__; my $c = @ARGV;
for (1 .. 3) { my @s = sort { $a <=> $b } @n; $c += $s[-1] }
print "$c\n";
P
dax('data-arr-sort-sub', 'data', 20000, '`sort by_num @n` (a named comparator) of N numbers, 3 times', <<'P');
sub by_num { $a <=> $b }
my @n = map { $_ * 7919 % __N__ } 1 .. __N__; my $c = @ARGV;
for (1 .. 3) { my @s = sort by_num @n; $c += $s[-1] }
print "$c\n";
P
dax('data-arr-sort-schwartz', 'data', 20000, 'a Schwartzian transform over N strings', <<'P');
my @w = map { 'w' . ($_ * 7919 % __N__) } 1 .. __N__; my $c = @ARGV;
my @s = map { $_->[1] } sort { $a->[0] <=> $b->[0] or $a->[1] cmp $b->[1] } map { [length, $_] } @w;
print $c + @s, " $s[0]\n";
P
dax('data-arr-list-ops', 'data', 50000, '5 x each of reverse, map, grep, copy, slice, join, foreach alias on an array of N', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
for (1 .. 5) {
  my @r = reverse @a; my @m = map { $_ * 2 } @a; my @g = grep { $_ % 3 } @a;
  my @b = @a; my @sl = @a[0 .. $#a]; my $j = join(',', @a);
  $_ += 1 for @b;
  $c += $r[0] + $m[-1] + @g + $b[0] + @sl + length $j;
}
print "$c\n";
P
dax('data-arr-return-list', 'data', 50000, 'a sub returning an array of N (`wantarray ? @a : ...`), 10 calls', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
sub f { return wantarray ? @a : scalar @a }
for (1 .. 10) { my @b = f(); $c += @b; $c += f() }
print "$c\n";
P
dax('data-arr-args', 'data', 50000, '`f(@a)` with N arguments (an @_ of N aliases), 20 calls', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
sub cnt { my $s = 0; $s += $_ for @_; return scalar(@_) + $s }
$c += cnt(@a) for 1 .. 20;
print "$c\n";
P
dax('data-arr-delete-exists', 'data', 50000, '`delete $a[$i]` on every other element, then `exists` over N', <<'P');
my @a = (1 .. __N__); my $c = @ARGV;
for (my $i = 1; $i < @a; $i += 2) { delete $a[$i] }
for my $i (0 .. $#a) { $c++ if exists $a[$i] }
print "$c\n";
P
dax('data-arr-list-append-control', 'data', 2000, '`@a = (@a, $_)` x N (quadratic in perl too: a CONTROL)', <<'P');
my @a; @a = (@a, $_) for 1 .. __N__; my $c = @ARGV; $c += @a;
print "$c\n";
P

# --- hashes -----------------------------------------------------------------
dax('data-hash-delete', 'data', 50000, 'insert N keys, then `delete` each', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
$c += delete $h{$_} for 1 .. __N__;
print $c + keys(%h), "\n";
P
dax('data-hash-count-loop', 'data', 20000, '`scalar(keys %h)` after each of N inserts (perl: a stored count)', <<'P');
my %h; my $c = @ARGV;
for (1 .. __N__) { $h{$_} = 1; $c += scalar(keys %h) }
print "$c\n";
P
dax('data-hash-bool-loop', 'data', 20000, '`$c++ if %h` after each of N inserts (a hash in boolean context)', <<'P');
my %h; my $c = @ARGV;
for (1 .. __N__) { $h{$_} = 1; $c++ if %h; $c++ if scalar(%h) }
print "$c\n";
P
dax('data-hash-each', 'data', 50000, '`while (my ($k, $v) = each %h)` over N keys', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
while (my ($k, $v) = each %h) { $c += $v }
print "$c\n";
P
dax('data-hash-iterate', 'data', 50000, '`for (keys %h)`, `values %h`, `sort keys %h` over N keys', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
$c += $h{$_} for keys %h; $c += $_ for values %h; my @s = sort keys %h; $c += @s;
print "$c\n";
P
dax('data-hash-slice-copy', 'data', 50000, 'a hash slice of N keys and `%g = %h`, 3 times', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my @k = (1 .. __N__); my $c = @ARGV;
for (1 .. 3) { my @v = @h{@k}; my %g = %h; $c += @v + keys %g }
print "$c\n";
P
dax('data-hash-nested', 'data', 50000, '`$h{$i % 100}{$i} = 1` x N, then count', <<'P');
my %h; $h{$_ % 100}{$_} = 1 for 1 .. __N__; my $c = @ARGV;
$c += keys %{ $h{$_} } for keys %h;
print "$c\n";
P
dax('data-hash-exists-miss', 'data', 50000, '`exists $h{"x$_"}` (a miss) x N on a hash of N keys', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
for (1 .. __N__) { $c++ if exists $h{"x$_"}; $c++ if exists $h{$_} }
print "$c\n";
P
dax('data-hash-delete-each', 'data', 50000, '`delete $h{$k}` of the current key during `each` over N keys', <<'P');
my %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
while (my ($k, $v) = each %h) { $c += $v; delete $h{$k} }
print $c + keys(%h), "\n";
P
dax('data-hash-long-keys', 'data', 2000, '1,000 keys of N characters: insert and look up', <<'P');
my $p = 'k' x __N__; my %h; my $c = @ARGV;
$h{$p . $_} = $_ for 1 .. 1000; $c += $h{$p . $_} for 1 .. 1000;
print "$c\n";
P
dax('data-hash-list-assign-control', 'data', 1000, '`%h = (%h, $_ => 1)` x N (quadratic in perl too: a CONTROL)', <<'P');
my %h; %h = (%h, $_ => 1) for 1 .. __N__; my $c = @ARGV; $c += keys %h;
print "$c\n";
P

# --- objects and calls ------------------------------------------------------
dax('data-obj-new-call', 'data', 20000, 'N objects `P->new(v => $_)`, each with two accessor calls', <<'P');
package P; sub new { my ($cl, %a) = @_; return bless { %a }, $cl } sub v { return $_[0]{v} }
sub set { $_[0]{v} = $_[1]; return $_[0] }
package main; my $c = @ARGV;
for (1 .. __N__) { my $o = P->new(v => $_); $c += $o->set($_ + 1)->v }
print "$c\n";
P
axis(name => 'data-obj-isa-depth', group => 'data', base => 50,
     desc => 'a method of the ROOT class called 20,000 times on an object N classes deep (`@ISA` chain)',
     gen => sub { my $n = $_[0];
                  "package C1; sub new { return bless {}, shift } sub meth { return 1 }\n"
                  . join('', map { "package C$_; our \@ISA = ('C" . ($_ - 1) . "');\n" } 2 .. $n)
                  . "package main; my \$o = C$n->new; my \$c = \@ARGV;\n"
                  . "\$c += \$o->meth for 1 .. 20000;\n\$c++ if \$o->isa('C1'); \$c++ if \$o->can('meth');\nprint \"\$c\\n\";\n" });
dax('data-obj-can-isa', 'data', 20000, '`can` / `isa` / `ref` x N on an object 3 classes deep', <<'P');
package A; sub new { return bless {}, shift } sub meth { 1 }
package B; our @ISA = ('A'); package C; our @ISA = ('B');
package main; my $o = C->new; my $c = @ARGV;
for (1 .. __N__) { $c++ if $o->can('meth'); $c++ if $o->isa('A'); $c++ if ref($o) eq 'C' }
print "$c\n";
P
dax('data-obj-autoload', 'data', 20000, 'N calls of an AUTOLOADed method (never installed)', <<'P');
package Q; our $AUTOLOAD; sub new { return bless {}, shift }
sub AUTOLOAD { my $n = $AUTOLOAD; $n =~ s/.*:://; return if $n eq 'DESTROY'; return length $n }
package main; my $o = Q->new; my $c = @ARGV;
$c += $o->frob for 1 .. __N__;
print "$c\n";
P
dax('data-obj-dyn-method', 'data', 20000, '`$o->$name()` with a method name in a variable x N', <<'P');
package R; sub new { return bless {}, shift } sub m1 { 1 } sub m2 { 2 }
package main; my $o = R->new; my $c = @ARGV; my @n = ('m1', 'm2');
for (1 .. __N__) { my $m = $n[$_ % 2]; $c += $o->$m() }
print "$c\n";
P
dax('data-obj-overload', 'data', 20000, 'N additions of an overloaded `+` object', <<'P');
package V; use overload '+' => sub { V->new($_[0]{v} + (ref $_[1] ? $_[1]{v} : $_[1])) }, '0+' => sub { $_[0]{v} };
sub new { return bless { v => $_[1] }, $_[0] }
package main; my $x = V->new(0); my $c = @ARGV;
$x = $x + 1 for 1 .. __N__;
print $c + $x->{v}, "\n";
P
dax('data-call-recurse', 'data', 1000, 'a recursion N deep (`r($d - 1)`), 20 times', <<'P', max => 8000);
no warnings 'recursion';
sub r { my $d = shift; return $d ? 1 + r($d - 1) : 0 }
my $c = @ARGV; $c += r(__N__) for 1 .. 20;
print "$c\n";
P
dax('data-call-caller-depth', 'data', 500, '`caller(0)` at every level of a recursion N deep, 20 times', <<'P', max => 4000);
no warnings 'recursion';
sub r { my $d = shift; my @c = caller(0); return $d ? (@c ? 1 : 0) + r($d - 1) : 0 }
my $c = @ARGV; $c += r(__N__) for 1 .. 20;
print "$c\n";
P
dax('data-call-die-depth', 'data', 500, '`eval { die "x\n" }` at every level of a recursion N deep, 20 times', <<'P', max => 4000);
no warnings 'recursion';
sub r { my $d = shift; eval { die "x\n" }; return $d ? ($@ eq "x\n" ? 1 : 0) + r($d - 1) : 0 }
my $c = @ARGV; $c += r(__N__) for 1 .. 20;
print "$c\n";
P
dax('data-call-die-unwind', 'data', 500, '`die` at the bottom of a recursion N deep, caught at the top, 20 times', <<'P', max => 4000);
no warnings 'recursion';
sub r { my $d = shift; die "bottom $d\n" if !$d; return 1 + r($d - 1) }
my $c = @ARGV; for (1 .. 20) { eval { r(__N__) }; $c++ if $@ eq "bottom 0\n" }
print "$c\n";
P
dax('data-call-local', 'data', 50000, '`local $g = $_[0]` in a sub called N times', <<'P');
our $g = 0; sub f { local $g = $_[0]; return $g + 1 }
my $c = @ARGV; $c += f($_) for 1 .. __N__;
print "$c $g\n";
P
dax('data-call-closures', 'data', 50000, 'N closures created, kept and called', <<'P');
my @f; for my $i (1 .. __N__) { push @f, sub { return $i } } my $c = @ARGV;
$c += $_->() for @f;
print "$c\n";
P
dax('data-call-string-eval', 'data', 200, 'N string evals of DIFFERENT text', <<'P');
my $c = @ARGV; $c += eval "$_ + 1" for 1 .. __N__;
print "$c\n";
P
dax('data-call-sort-cmp-big', 'data', 20000, '`sort { $h{$a} <=> $h{$b} } keys %h` over N keys', <<'P');
my %h; $h{"k$_"} = $_ * 7919 % __N__ for 1 .. __N__; my $c = @ARGV;
my @k = sort { $h{$a} <=> $h{$b} } keys %h;
print $c + @k, " $h{$k[-1]}\n";
P

# --- numbers ----------------------------------------------------------------
dax('data-num-factorial', 'data', 200, '`$f *= $_` for 1 .. N (perl: an NV, then inf; PCL: an exact integer)', <<'P');
my $f = 1 + @ARGV; $f *= $_ for 1 .. __N__;
print $f > 1e300 ? "big\n" : "small\n";
P
dax('data-num-fib', 'data', 500, 'Fibonacci `($a, $b) = ($b, $a + $b)` N times (perl: NV past 2**64)', <<'P');
my ($x, $y) = (0 + @ARGV, 1); ($x, $y) = ($y, $x + $y) for 1 .. __N__;
print $y > 1e300 ? "big\n" : $y > 1e15 ? "mid\n" : "$y\n";
P
dax('data-num-int', 'data', 100000, 'integer and float sums over 1 .. N', <<'P');
my $s = @ARGV; my $f = 0.5 * @ARGV;
for (1 .. __N__) { $s += $_ * $_ % 7; $f += 1 / $_ }
printf "%d %.3f\n", $s, $f;
P
dax('data-num-sum-past-64', 'data', 50000, '`$s += 2**62` N times (perl: NV; PCL: a 2-word integer)', <<'P');
my $s = @ARGV; $s += 4611686018427387904 for 1 .. __N__;
print $s > 1e18 ? "big\n" : "small\n";
P

# --- I/O ----------------------------------------------------------------------
dax('data-io-print-lines', 'data', 50000, '`print $fh "..."` N lines to a file', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
print -s 'io.txt', "\n";
P
dax('data-io-readline', 'data', 50000, '`while (<$fh>)` over a file of N lines (written first)', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; while (my $l = <$i>) { chomp $l; $c += length $l } close $i;
print "$c\n";
P
dax('data-io-slurp', 'data', 50000, 'a slurp (`local $/`) and a list read of a file of N lines, 3 times', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
my $c = @ARGV;
for (1 .. 3) { open my $i, '<', 'io.txt' or die; my $t = do { local $/; <$i> }; close $i; $c += length $t;
               open $i, '<', 'io.txt' or die; my @l = <$i>; close $i; $c += @l }
print "$c\n";
P
dax('data-io-read-chunks', 'data', 50000, '`read($fh, $buf, 4096)` over a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; my $buf;
while (my $r = read($i, $buf, 4096)) { $c += $r } close $i;
print "$c\n";
P
dax('data-io-read-append', 'data', 50000, '`read($fh, $buf, 4096, length $buf)` (append at an offset) over a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $buf = ''; my $c = @ARGV;
1 while read($i, $buf, 4096, length $buf); close $i;
print $c + length($buf), "\n";
P
dax('data-io-sysread-append', 'data', 50000, '`sysread($fh, $buf, 4096, length $buf)` over a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $buf = ''; my $c = @ARGV;
1 while sysread($i, $buf, 4096, length $buf); close $i;
print $c + length($buf), "\n";
P
dax('data-io-memfh-write', 'data', 50000, '`print $fh` N lines to an in-memory handle (`open $fh, ">", \$buf`)', <<'P');
my $buf = ''; open my $o, '>', \$buf or die; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
print length($buf), "\n";
P
dax('data-io-memfh-read', 'data', 50000, '`while (<$fh>)` over an in-memory handle of N lines', <<'P');
my $t = join('', map { "line $_ abcdefghij\n" } 1 .. __N__); my $c = @ARGV;
open my $i, '<', \$t or die; while (my $l = <$i>) { $c += length $l } close $i;
print "$c\n";
P
dax('data-io-getc', 'data', 20000, '`getc` over a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; while (defined(my $ch = getc $i)) { $c++ } close $i;
print "$c\n";
P
dax('data-io-seek-read', 'data', 20000, '`seek` + `read` of 10 bytes at N positions of a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; my $sz = -s 'io.txt';
for (1 .. __N__) { seek($i, ($_ * 7919) % ($sz - 10), 0); read($i, my $b, 10); $c += length $b; $c++ if tell($i) > 0 }
close $i; print "$c\n";
P
dax('data-io-utf8-lines', 'data', 20000, '`<$fh>` under `:encoding(UTF-8)` over N lines of non-ASCII text', <<'P');
open my $o, '>:encoding(UTF-8)', 'io.txt' or die "io.txt: $!"; print $o "line $_ \x{e9}\x{263A}\n" for 1 .. __N__; close $o;
open my $i, '<:encoding(UTF-8)', 'io.txt' or die; my $c = @ARGV; while (my $l = <$i>) { $c += length $l } close $i;
print "$c\n";
P
dax('data-io-eof-loop', 'data', 20000, '`until (eof $fh) { <$fh> }` over N lines, and `$.`', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; until (eof $i) { my $l = <$i>; $c += $. } close $i;
print "$c\n";
P
dax('data-io-open-close', 'data', 2000, '`open` / `<$fh>` / `close` of one file N times', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_\n" for 1 .. 10; close $o; my $c = @ARGV;
for (1 .. __N__) { open my $i, '<', 'io.txt' or die; my $l = <$i>; $c += length $l; close $i }
print "$c\n";
P
dax('data-io-record-reads', 'data', 50000, '`local $/ = \100; <$fh>` over a file of N lines', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_ abcdefghij\n" for 1 .. __N__; close $o;
open my $i, '<', 'io.txt' or die; my $c = @ARGV; { local $/ = \100; while (my $r = <$i>) { $c += length $r } } close $i;
print "$c\n";
P

# --- buffers read while they grow, local on big aggregates, the GC, require -
dax('data-buf-index-append', 'data', 20000, 'append a line to `$o{buf}`, then `index($o{buf}, "\n", $p)` from the last hit (a line reader)', <<'P');
my %o = (buf => ''); my ($c, $p) = (scalar(@ARGV), 0);
for (1 .. __N__) { $o{buf} .= "line $_\n"; while ((my $nl = index($o{buf}, "\n", $p)) >= 0) { $c++; $p = $nl + 1 } }
print "$c $p\n";
P
dax('data-buf-lexer-append', 'data', 20000, 'append a token to `$o{buf}`, then `/\G(\d+),/gc` from the saved pos (an incremental lexer)', <<'P');
my %o = (buf => ''); my ($c, $p) = (scalar(@ARGV), 0);
for (1 .. __N__) { $o{buf} .= "$_,"; pos($o{buf}) = $p; while ($o{buf} =~ /\G(\d+),/gc) { $c += $1 } $p = pos($o{buf}) }
print "$c $p\n";
P
dax('data-buf-substr-append', 'data', 20000, 'append a line to `$o{buf}`, then `substr($o{buf}, -1)` (the live read)', <<'P');
my %o = (buf => ''); my $c = @ARGV;
for (1 .. __N__) { $o{buf} .= "line $_\n"; $c++ if substr($o{buf}, -1) eq "\n"; $c += length($o{buf}) > 0 }
print "$c\n";
P
dax('data-buf-eq-append', 'data', 5000, 'append to `$o{buf}`, then `$o{buf} ne ""` and `$o{buf} =~ /b\z/` (reads of the whole value after each append)', <<'P');
my %o = (buf => ''); my $c = @ARGV;
for (1 .. __N__) { $o{buf} .= "ab"; $c++ if $o{buf} ne ''; $c++ if $o{buf} =~ /b\z/ }
print "$c\n";
P
dax('data-gc-live-heap', 'data', 200000, 'a LIVE structure of N small arrays, then a FIXED 2,000,000 temporary strings (does the GC cost grow with the live heap?)', <<'P');
my @keep = map { [$_, "k$_"] } 1 .. __N__; my $c = @ARGV;
for (1 .. 2000000) { my $t = "x$_" . 'y'; $c += length $t }
print $c + @keep, "\n";
P
dax('data-local-big-hash-elem', 'data', 50000, '`local $h{1}` in a sub called 20,000 times, %h of N keys', <<'P');
our %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
sub f { local $h{1} = 5; return $h{1} } $c += f() for 1 .. 20000;
print $c + keys(%h), "\n";
P
dax('data-local-big-array', 'data', 50000, '`local @a = (1, 2)` in a sub called 2,000 times, @a of N elements (perl: saves the array, O(1))', <<'P');
our @a = (1 .. __N__); my $c = @ARGV;
sub g { local @a = (1, 2); return scalar @a } $c += g() for 1 .. 2000;
print $c + @a, "\n";
P
dax('data-local-big-hash', 'data', 50000, '`local %h = (a => 1)` in a sub called 2,000 times, %h of N keys', <<'P');
our %h; $h{$_} = $_ for 1 .. __N__; my $c = @ARGV;
sub g { local %h = (a => 1); return scalar keys %h } $c += g() for 1 .. 2000;
print $c + keys(%h), "\n";
P
dax('data-arr-sort-numstr', 'data', 20000, '`sort { $a <=> $b }` of N numeric STRINGS (perl numifies each once), 3 times', <<'P');
my @n = map { '' . ($_ * 7919 % __N__) } 1 .. __N__; my $c = @ARGV;
for (1 .. 3) { my @s = sort { $a <=> $b } @n; $c += $s[-1] }
print "$c\n";
P
dax('data-require-loaded', 'data', 50000, '`require Carp` N times (loaded after the first: an %INC look-up)', <<'P');
my $c = @ARGV; for (1 .. __N__) { require Carp; $c++ }
print "$c\n";
P
# the test harness (cl/pcl-test.lisp) on a big structure: a CPAN test's shape
dax('data-test-is-deeply', 'data', 5000, '`is_deeply` of two equal arrays of N hash refs (Test::More)', <<'P');
use Test::More;
my @a = map { { k => $_, v => [$_] } } 1 .. __N__; my @b = map { { k => $_, v => [$_] } } 1 .. __N__;
is_deeply(\@a, \@b, 'deep');
done_testing();
P
dax('data-test-explain', 'data', 5000, '`explain` (Test::More\'s Dumper) of an array of N hash refs', <<'P');
use Test::More;
my @a = map { { k => $_ } } 1 .. __N__; my @e = explain(\@a);
ok(scalar(@e) == 1, 'one string'); done_testing();
P
dax('data-test-many-oks', 'data', 20000, 'N/2 `ok` calls (a test file with N/2 tests)', <<'P');
use Test::More;
ok($_, "t$_") for 1 .. __N__ / 2;
done_testing();
P

# --- memory retention: the loop's LIVE data is constant --------------------
# the runtime's side tables keyed on a VALUE (a box, a hash, an array) and not
# weak: an entry left behind keeps its key alive (s552s's read of cl/)
dax('retain-pos-abandoned', 'retention', 20000, 'a fresh `my $s` (1,000 chars) per iteration, matched once with `/b/g` in a condition (its pos() stays set)', <<'P');
my $c = @ARGV;
for (1 .. __N__) { my $s = ('a' x 999) . "b$_"; $c++ if $s =~ /b/g }
print "$c\n";
P
dax('retain-each-abandoned', 'retention', 20000, 'a fresh 20-key `my %h` per iteration, one `each` call (the iteration is abandoned)', <<'P');
my $c = @ARGV;
for my $i (1 .. __N__) { my %h = map { ("k$_" => $i) } 1 .. 20; my ($k, $v) = each %h; $c += $v }
print "$c\n";
P
dax('retain-array-each-abandoned', 'retention', 20000, 'a fresh 20-element `my @a` per iteration, one `each @a` call', <<'P');
my $c = @ARGV;
for my $i (1 .. __N__) { my @a = ($i) x 20; my ($k, $v) = each @a; $c += $v }
print "$c\n";
P
dax('retain-eval-distinct', 'retention', 100, 'N string evals of DIFFERENT text (the eval cache grows by design: its bound?)', <<'P');
my $c = @ARGV; $c += eval "$_ + 1" for 1 .. __N__;
print "$c\n";
P
dax('retain-temp-strings', 'retention', 20000, 'a 1,000-char temporary string per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $t = ('x' x 1000) . $_; $c += length $t }
print "$c\n";
P
dax('retain-list-returns', 'retention', 20000, 'a 50-element list returned and dropped per iteration', <<'P');
sub f { return (1 .. 50) } my $c = @ARGV;
for (1 .. __N__) { my @x = f(); $c += @x }
print "$c\n";
P
dax('retain-closures', 'retention', 20000, 'a closure created, called and dropped per iteration', <<'P');
my $c = @ARGV; for my $i (1 .. __N__) { my $v = $i; my $f = sub { return $v + 1 }; $c += $f->() }
print "$c\n";
P
dax('retain-local', 'retention', 20000, '`local $g` in a sub called per iteration', <<'P');
our $g = 0; sub f { local $g = $_[0]; return $g } my $c = @ARGV;
$c += f($_) for 1 .. __N__;
print "$c\n";
P
dax('retain-regex-match', 'retention', 20000, 'a capturing match per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { "abc$_" =~ /(b)(c)(\d+)/ and $c += length $3 }
print "$c\n";
P
dax('retain-regex-distinct', 'retention', 2000, 'a match against a DIFFERENT interpolated pattern per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $p = "a$_"; $c++ if "xa${_}y" =~ /$p/ }
print "$c\n";
P
dax('retain-qr-distinct', 'retention', 2000, 'a DIFFERENT `qr//` object made and dropped per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $re = qr/b$_/; $c++ if "ab$_" =~ $re }
print "$c\n";
P
dax('retain-eval-die', 'retention', 20000, '`eval { die "x$_\n" }` per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { eval { die "x$_\n" }; $c++ if $@ }
print "$c\n";
P
dax('retain-objects', 'retention', 20000, 'an object (no DESTROY) made and dropped per iteration', <<'P');
package P; sub new { return bless { v => $_[1] }, $_[0] }
package main; my $c = @ARGV; for (1 .. __N__) { my $o = P->new($_); $c += $o->{v} }
print "$c\n";
P
dax('retain-objects-destroy', 'retention', 20000, 'an object WITH a DESTROY method made and dropped per iteration', <<'P');
package D; sub new { return bless { v => $_[1], pad => 'x' x 100 }, $_[0] } sub DESTROY { }
package main; my $c = @ARGV; for (1 .. __N__) { my $o = D->new($_); $c += $o->{v} }
print "$c\n";
P
dax('retain-queue', 'retention', 20000, 'a queue: `push` a ref, `shift` when over 100 (an array used as a FIFO)', <<'P');
my @q; my $c = @ARGV; for (1 .. __N__) { push @q, [$_]; $c += (shift @q)->[0] if @q > 100 }
print $c + @q, "\n";
P
dax('retain-hash-churn', 'retention', 20000, 'a hash: insert key i, delete key i - 100 (a sliding window)', <<'P');
my %h; my $c = @ARGV; for (1 .. __N__) { $h{$_} = [$_]; my $d = delete $h{$_ - 100}; $c += $d->[0] if $d }
print $c + keys(%h), "\n";
P
dax('retain-buffer-front', 'retention', 20000, 'a buffer: append 100 bytes, remove 100 from the front, per iteration', <<'P');
my $b = ''; my $c = @ARGV; for (1 .. __N__) { $b .= 'x' x 100; $c += length substr($b, 0, 100, '') }
print $c + length($b), "\n";
P
dax('retain-open-close', 'retention', 2000, '`open` / read / `close` of one file per iteration', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_\n" for 1 .. 10; close $o; my $c = @ARGV;
for (1 .. __N__) { open my $f, '<', 'io.txt' or die "io.txt: $!"; my $l = <$f>; $c += length $l; close $f }
print "$c\n";
P
dax('retain-open-noclose', 'retention', 2000, '`open` / read of one file per iteration, the lexical handle DROPPED (perl closes it)', <<'P');
open my $o, '>', 'io.txt' or die "io.txt: $!"; print $o "line $_\n" for 1 .. 10; close $o; my $c = @ARGV;
for (1 .. __N__) { open my $f, '<', 'io.txt' or die "io.txt: $!"; my $l = <$f>; $c += length $l }
print "$c\n";
P
dax('retain-hash-keys-distinct', 'retention', 20000, 'a one-key hash with a DIFFERENT key per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my %h = ("k$_" => 1); $c += keys %h }
print "$c\n";
P
dax('retain-can-distinct', 'retention', 20000, '`can("mI")` with a DIFFERENT method name per iteration (a miss)', <<'P');
package P; sub new { return bless {}, shift }
package main; my $o = P->new; my $c = @ARGV;
for (1 .. __N__) { $c++ if !$o->can("m$_") }
print "$c\n";
P
dax('retain-sprintf-formats', 'retention', 20000, '`sprintf("%${w}d")` with a DIFFERENT format per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $w = $_ % 5000 + 1; $c += length sprintf("%${w}d|%d", 1, $_) }
print "$c\n";
P
dax('retain-pack-templates', 'retention', 20000, '`pack("A$n")` with a DIFFERENT template per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $n = $_ % 5000 + 1; $c += length pack("A$n N", 'x', $_) }
print "$c\n";
P
dax('retain-split-distinct', 'retention', 2000, '`split /$sep/` with a DIFFERENT separator per iteration', <<'P');
my $c = @ARGV; for (1 .. __N__) { my $sep = "x$_"; my @f = split /$sep/, "ax${_}b"; $c += @f }
print "$c\n";
P
dax('retain-symref-distinct', 'retention', 2000, 'a DIFFERENT package variable written through a symbolic reference per iteration (perl keeps them too)', <<'P');
no strict 'refs'; my $c = @ARGV; for (1 .. __N__) { ${"main::v$_"} = $_; $c += ${"main::v$_"} }
print "$c\n";
P

my %AXIS = map { $_->{name} => $_ } @AXES;

if ($opt{list}) {
    printf "%-20s %-9s %7s  %s\n", 'axis', 'group', 'base N', 'what grows';
    printf "%-20s %-9s %7d  %s\n", $_->{name}, $_->{group}, $_->{base}, $_->{desc} for @AXES;
    exit 0;
}
if (defined $opt{gen}) {          # --gen NAME N: print the program (main text) and stop
    my $n = shift @ARGV // die "--gen NAME N\n";
    my $a = $AXIS{$opt{gen}} or die "no axis $opt{gen} (--list)\n";
    my $p = $a->{gen}->($n);
    print ref $p ? $p->{main} : $p;
    exit 0;
}
if ($opt{population}) { population(@ARGV); exit 0 }

# ================================================================= SELECTION
# --file PATH (repeatable, or comma-separated): a REAL file as a one-size
# "axis" -- phases P and T by default (C with --phase); perl never runs it
# (a CPAN file is read as text: run the whole tool under tools/pcl-confined),
# so it has no WRONG check.  The bar of a fix on a real file.
my @sel;
for my $f (map { split /,/ } @{ $opt{file} || [] }) {
    my $abs = Cwd::abs_path($f);
    die "scaling-probe: no file `$f'\n" if !defined $abs || !-f $abs;
    (my $nm = $abs) =~ s{.*/}{};
    push @sel, { name => "file:$nm", group => 'file', base => 1, desc => $abs, file => $abs,
                 gen => sub { open my $h, '<:raw', $abs or die "$abs: $!"; local $/; my $t = <$h>; $t } };
}
if (@sel) {
    # the files alone
} elsif (defined $opt{axis}) {
    for my $nm (split /,/, $opt{axis}) {
        my @m = $AXIS{$nm} ? ($AXIS{$nm}) : grep { $_->{name} =~ /^\Q$nm\E/ } @AXES;
        die "scaling-probe: no axis `$nm' (--list)\n" if !@m;
        push @sel, @m;
    }
} else {
    my $g = $opt{group} // 'source';
    @sel = grep { $g eq 'all' || $_->{group} eq $g } @AXES;
}
my %DEFAULT_PHASES = (source => 'P,T,C', data => 'R', retention => 'R', file => 'P,T');
sub phases_for {
    my ($ax) = @_;
    my @p = split /,/, ($opt{phase} // $DEFAULT_PHASES{ $ax->{group} });
    my @out;
    for (@p) {
        if    ($_ eq 'C') { push @out, 'Ct', 'Cf' }
        elsif (/^(?:P|T|Ct|Cf|R)$/) { push @out, $_ }
        else { die "scaling-probe: unknown phase `$_' (P T C Ct Cf R)\n" }
    }
    return @out;
}
sub sizes_for {
    my ($ax) = @_;
    return (1) if $ax->{file};
    return split /,/, $opt{sizes} if defined $opt{sizes};
    my $b = int($ax->{base} * ($opt{scale} // 1) + 0.5) || 1;
    return ($b, 2 * $b, 4 * $b);
}
# s552s: a data / retention axis run with R and no --sizes GROWS (see the
# runtime's axes above): sizes are added by doubling until the run is
# measurable or long, and its exponents are taken over the LAST three sizes.
sub grows {
    my ($ax) = @_;
    return 0 if $ax->{file} || defined $opt{sizes} || $opt{'no-grow'};
    return 0 if $ax->{group} ne 'data' && $ax->{group} ne 'retention';
    return scalar grep { $_ eq 'R' } phases_for($ax);
}

my $OUT = $opt{out} // tempdir('scaling-probe-XXXXXX', TMPDIR => 1, CLEANUP => !$opt{keep});
make_path($OUT);
$OUT = Cwd::abs_path($OUT);
open my $RAW, '>>', "$OUT/raw.tsv" or die "$OUT/raw.tsv: $!";
{ my $o = select $RAW; $| = 1; select $o; }
$| = 1;

# =================================================================== FENCE
my @SCOPE;
if ($opt{fence} eq 'scope') {
    for my $x (['--expand-environment=no'], []) {
        my @p = ('systemd-run', '--user', '--scope', '-q', @$x);
        if (system({ $p[0] } @p, '-p', 'MemoryMax=64M', 'true') == 0) { @SCOPE = @p; last }
    }
    die "scaling-probe: no usable `systemd-run --user --scope`; --fence none runs without the scope\n"
      if !@SCOPE;
} elsif ($opt{fence} ne 'none') {
    die "scaling-probe: --fence scope|none\n";
}
-x '/usr/bin/time' or die "scaling-probe: needs /usr/bin/time (GNU time) for the peak RSS\n";

my $RUNTIME = "$ROOT/cl/pcl-runtime.lisp";
my @SBCL = ('sbcl', PCLSbcl::sbcl_prefix(runtime => $RUNTIME));
my $PPI_DRIVER = write_file("$OUT/ppi-driver.pl", <<'EOD');
# phase P: the vendored PPI alone, the document built as PCL builds it
use strict; use warnings; use Pl::VendorPPI; use Time::HiRes ();
my $f = shift; open my $h, '<:raw', $f or die "$f: $!"; local $/; my $src = <$h>;
my @t0 = times; my $w0 = Time::HiRes::time();
my $doc = PPI::Document->new(\$src, keep_line_endings => 1) or die "PPI failed: " . PPI::Document->errstr . "\n";
my @t1 = times;
printf "ppi_cpu=%.3f ppi_wall=%.3f\n", $t1[0] + $t1[1] - $t0[0] - $t0[1], Time::HiRes::time() - $w0;
EOD
my $SAMPLER_DIR = "$OUT/sampler-lib";
make_path($SAMPLER_DIR);
write_file("$SAMPLER_DIR/PCLScalingSampler.pm", sampler_source());
write_file("$SAMPLER_DIR/PCLScalingSplit.pm", split_source());     # s552q

# One child, fenced: returns { cpu, wall, rss_mb, rc, status, out, err }.
sub run_child {
    my (%c) = @_;
    my $tf = "$c{base}.time";
    unlink $tf;
    my $kb = $opt{'cap-mb'} * 1024;
    my @cmd = (@SCOPE ? (@SCOPE, '-p', "MemoryMax=$opt{'cap-mb'}M", '-p', 'MemorySwapMax=256M') : (),
               '/usr/bin/time', '-o', $tf, '-f', '%e %U %S %M',
               'timeout', '-k', '5', $opt{timeout},
               'sh', '-c', 'ulimit -v "$1" 2>/dev/null; shift; exec "$@"', 'pcl-scaling-cap', $kb,
               @{ $c{cmd} });
    my $pid = fork // die "fork: $!";
    if (!$pid) {
        chdir $c{cwd} or POSIX::_exit(126);
        open STDIN, '<', '/dev/null';
        open STDOUT, '>', $c{out} or POSIX::_exit(126);
        open STDERR, '>', $c{err} or POSIX::_exit(126);
        %ENV = (%ENV, %{ $c{env} || {} });
        delete @ENV{qw(PCL_XSERVER PCL_XSERVER_TRIED)};
        exec { $cmd[0] } @cmd or POSIX::_exit(127);
    }
    waitpid($pid, 0);
    my $rc = $? >> 8;
    my $sig = $? & 127;
    my ($wall, $u, $s, $kbm) = (0, 0, 0, 0);
    if (open my $t, '<', $tf) {
        my @l = grep { /^[0-9.]+ [0-9.]+ [0-9.]+ [0-9]+$/ } <$t>;
        ($wall, $u, $s, $kbm) = split ' ', $l[-1] if @l;
    }
    my $err = slurp($c{err});
    my $status = 'ok';
    if    ($rc == 124) { $status = 'TIMEOUT' }
    elsif ($err =~ /Heap exhausted/) { $status = 'HEAP' }     # before the wall test: a heap abort can land at the limit
    elsif ($err =~ /Control stack exhausted|control stack guard page/i) { $status = 'STACK' }
    elsif ($err =~ /Out of memory|Cannot allocate memory|mmap: .*failed|could not allocate/i) { $status = 'CAP' }
    elsif ($wall >= $opt{timeout} - 1) { $status = 'TIMEOUT' }
    elsif ($rc == 137 || $sig == 9) { $status = 'OOM' }
    elsif ($rc != 0 || $sig) { $status = "FAIL($rc)" }
    return { cpu => $u + $s, wall => $wall, rss_mb => $kbm / 1024, rc => $rc, status => $status,
             out => $c{out}, err => $c{err} };
}

# The commands of each phase, for a case directory DIR holding prog.pl.
#   C  = ONE SBCL child for Ct and Cf: the TEXT is loaded and run (the first
#        run's path, as runpcl and `pcl` run a script without a fasl), then
#        compile-file under *p-build-after-run* -- the first run's exit build
#        (%p-run-exit-build: nothing of the program runs again).  The image
#        writes C.ct after the text (its CPU and VmHWM, the peak RSS so far)
#        and C.cf after the compile (its CPU).  Ct = (text CPU, VmHWM after the text);
#        Cf = (compile CPU, the whole child's peak RSS).  Modules are
#        transpiled and loaded from text (*pcl-skip-cache*).
my $HWM = '(lambda () (with-open-file (s "/proc/self/status") (loop for l = (read-line s nil) while l when (and (> (length l) 6) (string= "VmHWM:" l :end2 6)) return (parse-integer l :start 6 :junk-allowed t))))';
my $R_LIVE = '(let ((cpu (/ (get-internal-run-time) internal-time-units-per-second))) (sb-ext:gc :full t) (with-open-file (o "R.live" :direction :output :if-exists :supersede) (format o "cpu=~,3F live=~D~%" cpu (sb-kernel:dynamic-usage))))';
sub phase_cmd {
    my ($phase, $dir) = @_;
    my %env = (PCL_MEM_CAPPED => 1, (defined $opt{opt} ? (PCL_OPT => $opt{opt}) : ()));
    if ($phase eq 'P')    { return ([$^X, "-I$ROOT", $PPI_DRIVER, 'prog.pl'], \%env) }
    if ($phase eq 'T')    { return ([$^X, "-I$ROOT", "$ROOT/pl2cl", 'prog.pl'], \%env) }
    if ($phase eq 'C') {
        return ([@SBCL, '--eval', '(setf pcl::*pcl-skip-cache* t)',
                 '--eval', '(defparameter cl-user::*scaling-t0* (get-internal-run-time))',
                 '--load', "$dir/prog.lisp",
                 '--eval', qq{(with-open-file (o "$dir/C.ct" :direction :output :if-exists :supersede) (format o "ct=~,3F hwm=~D~%" (/ (- (get-internal-run-time) cl-user::*scaling-t0*) internal-time-units-per-second) (funcall $HWM)))},
                 '--eval', qq{(let* ((t1 (get-internal-run-time)) (ok (let ((pcl::*p-build-after-run* t)) (pcl::%p-build-module-fasl-1 "$dir/prog.lisp" "$dir/prog.fasl")))) (with-open-file (o "$dir/C.cf" :direction :output :if-exists :supersede) (format o "cf=~,3F~%" (/ (- (get-internal-run-time) t1) internal-time-units-per-second))) (unless ok (sb-ext:exit :code 3)))}],
                \%env);
    }
    # s552s: Cc = the compile ALONE (no text run): what R needs when Ct / Cf
    # are not asked for -- a data axis' program would otherwise run twice.
    if ($phase eq 'Cc') {
        return ([@SBCL, '--eval', '(setf pcl::*pcl-skip-cache* t)',
                 '--eval', qq{(let ((pcl::*p-build-after-run* t)) (or (pcl::%p-build-module-fasl-1 "$dir/prog.lisp" "$dir/prog.fasl") (sb-ext:exit :code 3)))}],
                \%env);
    }
    # R loads the fasl with the module cache ON, in a private directory: the
    # first rep fills it, the min of --reps is the warm run a user sees.
    # s552s: when the load returns the image writes R.live -- its CPU so far
    # (the run's time: the full GC and the exit after it are not the
    # program's) and the LIVE heap after a full GC (the retention measure).
    if ($phase eq 'R')    { return ([@SBCL, '--load', "$dir/prog.fasl", '--eval', $R_LIVE], { %env, PCL_CACHE_DIR => "$OUT/pcl-cache" }) }
    if ($phase eq 'perl') { return ([$^X, 'prog.pl'], {}) }
    die "phase $phase";
}

# Measure one phase at one size: min CPU of --reps when a run is short.  For
# C the answer is two records, (Ct, Cf).
sub measure {
    my ($phase, $dir, $tag, $extra_env) = @_;
    my ($cmd, $env) = phase_cmd($phase, $dir);
    $env = { %$env, %{ $extra_env || {} } };
    my @cmd = @$cmd;
    if ($extra_env && $extra_env->{SAMPLER_OUT}) {     # the sampler rides on T
        splice @cmd, 1, 0, "-I$SAMPLER_DIR", '-MPCLScalingSampler';
    }
    if ($extra_env && $extra_env->{SPLIT_OUT}) {       # s552q: so does the phase split
        splice @cmd, 1, 0, "-I$SAMPLER_DIR", '-MPCLScalingSplit';
    }
    my $out = $phase eq 'T' ? "$dir/prog.lisp" : "$dir/$phase.out";
    $out = "$dir/split.lisp" if $extra_env && $extra_env->{SPLIT_OUT};   # s552q: prog.lisp stays the table's
    my ($best, $minrss, $n) = (undef, undef, 0);
    my $minlive;
    while (1) {
        unlink "$dir/C.ct", "$dir/C.cf", "$dir/R.live";
        my $r = run_child(cmd => \@cmd, cwd => $dir, env => $env, out => $out,
                          err => "$dir/$phase.err", base => "$dir/$phase");
        $n++;
        if ($phase eq 'R' && $r->{status} eq 'ok') {      # s552s: the image's own figures
            my ($cpu, $live) = slurp("$dir/R.live") =~ /cpu=([0-9.]+) live=(\d+)/;
            if (defined $cpu) {
                $r->{cpu} = $cpu;
                $minlive = $live / 1048576 if !defined $minlive || $live / 1048576 < $minlive;
            }
        }
        if ($phase eq 'C') {
            my ($ct, $hwm) = slurp("$dir/C.ct") =~ /ct=([0-9.]+) hwm=(\d+)/;
            my ($cf) = slurp("$dir/C.cf") =~ /cf=([0-9.]+)/;
            $r->{status} = 'FAIL(no C.cf)' if $r->{status} eq 'ok' && !defined $cf;
            # Ct's time is the child's CPU less the compile's: /usr/bin/time counts
            # the pl2cl children that transpile `use`d modules at run time too.
            $ct = $r->{cpu} - $cf if defined $cf && $r->{cpu} >= $cf;
            @$r{qw(ct ct_rss cf)} = ($ct, defined $hwm ? $hwm / 1024 : undef, $cf);
        }
        if ($r->{status} ne 'ok') { ($best, $minrss) = ($r, $r->{rss_mb}); last }   # a cap hit is the datum
        $best = $r if !$best || $r->{cpu} < $best->{cpu};
        $minrss = $r->{rss_mb} if !defined $minrss || $r->{rss_mb} < $minrss;
        last if $n >= $opt{reps} || $r->{cpu} >= 5 || $extra_env;
    }
    $best->{rss_mb} = $minrss;
    $best->{reps} = $n;
    $best->{live_mb} = $minlive if defined $minlive;
    return $best if $phase ne 'C';
    my %common = (status => $best->{status}, reps => $n, out => $best->{out}, err => $best->{err},
                  wall => $best->{wall}, rc => $best->{rc});
    if ($best->{status} ne 'ok') {   # which half died: the text run ended when C.ct exists
        my $ct = defined $best->{ct}
            ? { %common, status => 'ok', cpu => $best->{ct}, rss_mb => $best->{ct_rss} }
            : { %common, cpu => $best->{cpu}, rss_mb => $best->{rss_mb} };
        return ($ct, { %common, cpu => $best->{cpu}, rss_mb => $best->{rss_mb} });
    }
    return ({ %common, cpu => $best->{ct}, rss_mb => $best->{ct_rss} },
            { %common, cpu => $best->{cf}, rss_mb => $best->{rss_mb} });
}

# =================================================================== RUN
my %BASE;     # phase -> { cpu, rss_mb } of the one-line program `print "ok\n";`
sub baseline {
    my ($phase) = @_;
    return $BASE{$phase} if $BASE{$phase};
    my $dir = "$OUT/_empty";
    if (!-d $dir) { make_path($dir); write_file("$dir/prog.pl", qq{print "ok\\n";\n}) }
    my @chain = $phase eq 'R' ? ('T', 'Cc', 'R') : $phase =~ /^C[tf]$/ ? ('T', 'C') : ($phase);
    for my $p (@chain) {
        next if $BASE{$p} || ($p eq 'C' && $BASE{Ct});
        my @r = measure($p, $dir, 'base');
        die "scaling-probe: the one-line program fails phase $p ($r[-1]{status}); see $dir\n"
          if grep { $_->{status} ne 'ok' } @r;
        if ($p eq 'C') { @BASE{qw(Ct Cf)} = @r } else { $BASE{$p} = $r[0] }
    }
    return $BASE{$phase};
}

# Would this phase at size N blow the timeout?  Predicted from the two sizes
# before it (their exponent, at least 1); a run predicted past 1.5x the
# timeout is not started -- it is reported as PRED and flags the cell.
sub predicted_too_big {
    my ($res, $sizes, $i) = @_;
    return undef if $i < 2;
    my ($a, $b) = map { $res->{ $sizes->[$_] } } $i - 2, $i - 1;
    return undef if !$a || !$b || $a->{status} ne 'ok' || $b->{status} ne 'ok' || $a->{cpu} <= 0.05;
    my $k = log(($b->{cpu} || 0.01) / $a->{cpu}) / log($sizes->[$i - 1] / $sizes->[$i - 2]);
    $k = 1 if $k < 1;
    my $t = $b->{cpu} * ($sizes->[$i] / $sizes->[$i - 1]) ** $k;
    return $t > 1.5 * $opt{timeout} ? sprintf('PRED(%.0fs)', $t) : undef;
}

my @TABLE;
print "# scaling-probe on ", short_head(), " -- ", scalar(localtime), "; load ", load(), "; out $OUT\n";
print "# fence: ", (@SCOPE ? "systemd scope MemoryMax=$opt{'cap-mb'}M + " : ''), "ulimit -v $opt{'cap-mb'} MB + timeout $opt{timeout} s; time = user+sys CPU s (min of $opt{reps} when < 5 s); mem = peak RSS MB\n";
print "# k = exponent N -> 4N on values NET of the one-line program (* = N -> 2N, a cap took 4N); FLAG: k > 1.3 or a cap hit\n";
printf "%-20s %-5s %-17s %-26s %-7s %-26s %-7s %s\n", 'axis', 'phase', 'sizes', 'time s', 'k_t', 'mem MB', 'k_m', 'flags';

for my $ax (@sel) {
    my @sizes = sizes_for($ax);
    my @phases = phases_for($ax);
    my %need = map { $_ => 1 } @phases;
    $need{T} = 1 if grep { /^(?:Ct|Cf|R)$/ } @phases;
    $need{C} = 1 if grep { /^(?:Ct|Cf|R)$/ } @phases;
    my $compile_only = $need{R} && !$need{Ct} && !$need{Cf};     # s552s: Cc, not the text run
    my $grow = grows($ax);                                         # s552s
    my (%res, %dead, @wrong);
    my $i = 0;
    while ($i < @sizes) {
        my $n = $sizes[$i];
        my $dir = "$OUT/$ax->{name}/$n";
        make_path($dir);
        my $prog = $ax->{gen}->($n);
        my %files = ref $prog ? %{ $prog->{files} } : ();
        write_file("$dir/prog.pl", ref $prog ? $prog->{main} : $prog);
        for my $rel (keys %files) { make_path(dirname("$dir/$rel")); write_file("$dir/$rel", $files{$rel}) }
        # perl first: the oracle of validity, of the answer and (phase R) of complexity.
        my $pr = $ax->{file} ? { status => 'ok', cpu => 0, rss_mb => 0, wall => 0, out => undef }
                             : measure('perl', $dir, $n);
        rawrow($ax, 'perl', $n, $pr) if !$ax->{file};
        if ($pr->{status} ne 'ok') {
            print "# $ax->{name} N=$n: PERL fails ($pr->{status}) -- the generator is wrong; axis skipped\n";
            last;
        }
        $res{perl}{$n} = $pr;
        my $want = $ax->{file} ? undef : slurp($pr->{out});
        for my $ph (qw(P T C R)) {
            next if !$need{$ph} || $dead{$ph};
            if ($ph =~ /^(?:C|R)$/ && ($dead{T} || !-s "$dir/prog.lisp")) { $dead{$ph} = 'after T'; next }
            if ($ph eq 'C' && $compile_only) {                     # s552s: compile, do not run
                unlink "$dir/prog.fasl";
                my ($r) = measure('Cc', $dir, $n);
                $res{Cc}{$n} = $r;
                rawrow($ax, 'Cc', $n, $r);
                $dead{C} = $r->{status} if $r->{status} ne 'ok';
                next;
            }
            if ($ph eq 'R' && ($dead{C} || !-s "$dir/prog.fasl")) { $dead{$ph} = 'after C'; next }
            my $key = $ph eq 'C' ? 'Ctotal' : $ph;
            if (my $p = predicted_too_big($res{$key} || {}, \@sizes, $i)) {
                my $r = { status => $p, cpu => 0, rss_mb => 0, wall => 0 };
                $dead{$ph} = $p;
                if ($ph eq 'C') { $res{Ct}{$n} = $res{Cf}{$n} = $r } else { $res{$ph}{$n} = $r }
                rawrow($ax, $ph, $n, $r);
                next;
            }
            # s552s: the axis' FIRST run warms the cache dir (a module or an
            # extension the program first needs at run time is built into it
            # once: data-str-unpack-all's first R was 6.5 s / 439 MB, its next
            # size 0.6 s); the warm-up run is discarded.  A size that brings
            # its OWN modules (a lib/ beside the program: use-modules) has new
            # files at every size, so it warms up at every size: use-modules'
            # 160 measured one cold run (image 5.86 s, wall 44.6 s with the
            # transpiling children) beside a warm 0.14 s at 80, because a run
            # of 5 s or more is not repeated.
            run_child(cmd => (phase_cmd('R', $dir))[0], cwd => $dir, env => (phase_cmd('R', $dir))[1],
                      out => "$dir/Rwarm.out", err => "$dir/Rwarm.err", base => "$dir/Rwarm")
                if $ph eq 'R' && ($i == 0 || -d "$dir/lib");
            my @r = measure($ph, $dir, $n);
            if ($ph eq 'C') {
                $res{$_}{$n} = shift @r for qw(Ct Cf);
                $res{Ctotal}{$n} = { %{ $res{Cf}{$n} }, cpu => $res{Ct}{$n}{cpu} + $res{Cf}{$n}{cpu} };
                rawrow($ax, $_, $n, $res{$_}{$n}) for qw(Ct Cf);
                $dead{C} = $res{Cf}{$n}{status} if $res{Cf}{$n}{status} ne 'ok';
            } else {
                $res{$ph}{$n} = $r[0];
                rawrow($ax, $ph, $n, $r[0]);
                if ($r[0]{status} ne 'ok') { $dead{$ph} = $r[0]{status}; next }
            }
            if ($ph eq 'T') {
                my $e = slurp($r[0]{err} // '');
                push @wrong, "N=$n T: dropped statement(s)" if $e =~ /^PCL: statement dropped/m;
                $res{E}{$n} = emit_measure("$dir/prog.lisp") if $opt{emit};   # s552q
            }
            my $chk = $ph eq 'C' ? $res{Ct}{$n} : $ph eq 'R' ? $res{R}{$n} : undef;
            if ($chk && $chk->{status} eq 'ok' && defined $want) {
                my $got = slurp($chk->{out});
                if ($got ne $want) {
                    push @wrong, sprintf("N=%d %s: perl said %s, PCL said %s", $n, $ph eq 'C' ? 'Ct' : 'R',
                                         one_line($want), one_line($got));
                }
            }
        }
        # --eight: an 8N size when 4N fit easily (T under 10 s, under 500 MB)
        if ($opt{eight} && $i == $#sizes && @sizes == 3 && !$opt{sizes}) {
            my $t = $res{T}{$n};
            push @sizes, 2 * $n if $t && $t->{status} eq 'ok' && $t->{cpu} < 10 && $t->{rss_mb} < 500;
        }
        # s552s: a data / retention axis grows until its run is measurable
        # (PCL net 1 s and perl net 0.1 s) or long (PCL net 5 s -- a quadratic
        # axis then stops below the timeout -- or perl 30 s).
        if ($grow && $i == $#sizes && @sizes < $opt{'grow-max'} && $res{R}{$n} && $res{R}{$n}{status} eq 'ok') {
            my $rn = $res{R}{$n}{cpu} - baseline('R')->{cpu};
            my $pn = $res{perl}{$n}{cpu} - baseline('perl')->{cpu};
            my $more = ($rn < 1.0 || $pn < 0.1) && $rn < 5 && $pn < 30;
            $more = 0 if $ax->{max} && 2 * $n > $ax->{max};
            push @sizes, 2 * $n if $more;
        }
        $i++;
    }
    next if !$res{perl};
    $dead{Ct} = $dead{Cf} = $dead{C} if $dead{C};
    # s552s: the window of the exponents -- a grown axis' last three sizes
    my @okR = grep { $res{R}{$_} && $res{R}{$_}{status} eq 'ok' } @sizes;
    my @win = $grow && @sizes > 3 ? @sizes[-3 .. -1] : @sizes[0 .. 2];
    @win = @okR[-3 .. -1] if $grow && @okR >= 3 && grep { !$res{R}{$_} || $res{R}{$_}{status} ne 'ok' } @win;
    my @rflags;
    for my $ph (qw(P T Cf Ct R)) {
        next if !grep { $_ eq $ph } @phases;
        my @f = report_row($ax, $ph, \@sizes, $res{$ph} || {}, \@wrong, $dead{$ph},
                           win => \@win, ($ph eq 'R' ? (ref => $res{perl}) : ()));
        push @rflags, @f if $ph eq 'R';
    }
    if (grep { $_ eq 'R' } @phases) {                                            # s552s
        report_row($ax, 'perl', \@sizes, $res{perl}, [], undef, win => \@win);
        push @rflags, report_ratio($ax, \@sizes, $res{R} || {}, $res{perl}, \@win);
        push @rflags, report_live($ax, \@sizes, $res{R} || {}, \@win);
        my @real = grep { !/^\(/ } @rflags;
        if ($opt{sprof} && @okR && ($opt{'sprof-all'} || @real)) {
            # the largest size that ran in 20 s (sampling slows a run; a timed-out
            # profile names nothing), else the smallest OK one
            my @fit = grep { ($res{R}{$_}{cpu} // 0) <= 20 } @okR;
            my $pn = @fit ? $fit[-1] : $okR[0];
            sprof_r($ax, "$OUT/$ax->{name}/$pn", $pn);
        }
    }
    report_emit($ax, \@sizes, $res{E}) if $opt{emit} && $res{E};                  # s552q
    split_t($ax, \@sizes, $res{T}) if $opt{split} && $res{T};                      # s552q
    if ($opt{sample} && $res{T}) {
        my ($big) = grep { $res{T}{$_} && $res{T}{$_}{status} eq 'ok' } reverse @sizes;
        sample_t($ax, "$OUT/$ax->{name}/$big", $big) if $big;
    }
}
write_table();
print "# done ", scalar(localtime), "; raw rows $OUT/raw.tsv; table $OUT/table.tsv\n";
exit 0;

# =============================================================== REPORTING
sub kexp {
    my ($v1, $v4, $f, $min) = @_;   # f = size ratio; min = the measurable floor at the big size
    return 'flat' if $v4 < $min;
    return 'grow' if $v1 <= $min / 10;   # from (almost) nothing: no ratio to take
    return sprintf '%.2f', log($v4 / $v1) / log($f);
}

# The exponents of one row over the window (n1, n2, n4), net of the baseline.
sub kpair {
    my ($r, $b, $n1, $n2, $n4) = @_;
    my ($kt, $km) = ('-', '-');
    my $ok = sub { my $n = shift; defined $n && $r->{$n} && $r->{$n}{status} eq 'ok' };
    my $net = sub { my ($n, $k) = @_; my $v = $r->{$n}{$k} - $b->{$k}; $v < 0 ? 0 : $v };
    if ($ok->($n1) && $ok->($n4)) {
        $kt = kexp($net->($n1, 'cpu'), $net->($n4, 'cpu'), $n4 / $n1, 0.03);
        $km = kexp($net->($n1, 'rss_mb'), $net->($n4, 'rss_mb'), $n4 / $n1, 3);
    } elsif ($ok->($n1) && $ok->($n2)) {
        $kt = kexp($net->($n1, 'cpu'), $net->($n2, 'cpu'), $n2 / $n1, 0.03) . '*';
        $km = kexp($net->($n1, 'rss_mb'), $net->($n2, 'rss_mb'), $n2 / $n1, 3) . '*';
    }
    return ($kt, $km);
}

# s552s: %o = (win => [n1, n2, n4] -- the exponents' window (a grown axis:
# its last three sizes), ref => perl's results for an R row: R is flagged
# only where its exponent is at least 0.3 above perl's (both quadratic is
# perl's own shape: a `-control` axis)).  Returns the flags.
sub report_row {
    my ($ax, $ph, $sizes, $r, $wrong, $dead, %o) = @_;
    my $b = baseline($ph);
    my (@t, @m, @flags);
    for my $n (@$sizes) {
        my $x = $r->{$n};
        if (!$x) { push @t, '-'; push @m, '-'; next }
        if ($x->{status} ne 'ok') { push @t, $x->{status}; push @m, sprintf('%.0f', $x->{rss_mb}); push @flags, "$x->{status}\@$n"; next }
        push @t, sprintf('%.2f', $x->{cpu});
        push @m, sprintf('%.0f', $x->{rss_mb});
    }
    my @win = $o{win} ? @{ $o{win} } : @$sizes[0 .. 2];
    my ($kt, $km) = kpair($r, $b, @win);
    my ($pkt, $pkm) = $o{ref} ? kpair($o{ref}, baseline('perl'), @win) : ('-', '-');
    for my $k ([$kt, 'TIME', $pkt], [$km, 'MEM', $pkm]) {
        my ($v) = $k->[0] =~ /^([0-9.]+)/;
        next if !defined $v || $v <= 1.3;
        if ($ph eq 'perl') { push @flags, "($k->[1] k=$v: the oracle)"; next }   # s552s: a note, never a flag
        my ($pv) = $k->[2] =~ /^([0-9.]+)/;
        if (defined $pv && $v - $pv < 0.3) { push @flags, "($k->[1] k=$v like perl's $pv)"; next }
        push @flags, "$k->[1] k=$v" . ($o{ref} ? " (perl $k->[2])" : '');
    }
    push @flags, map { "WRONG $_" } @$wrong;
    push @flags, "stopped: $dead" if $dead && !grep { /^\Q$dead\E\@/ } @flags;
    my $sz = join '/', @$sizes;
    my $line = sprintf "%-20s %-5s %-17s %-26s %-7s %-26s %-7s %s\n",
        $ax->{name}, $ph, $sz, join('/', @t), $kt, join('/', @m), $km, join('; ', @flags);
    print $line;
    push @TABLE, [$ax->{name}, $ax->{group}, $ph, $sz, join('/', @t), $kt, join('/', @m), $km, join('; ', @flags), $ax->{desc}];
    return @flags;
}

# s552s: the RATIO row of an R axis -- PCL's net CPU and net peak RSS over
# perl's at each size, and how much the ratio grew over the window: a constant
# ratio is the speed program's business, a ratio that GROWS is this review's
# (flagged at x1.6 over the window, i.e. an exponent 0.34 above perl's, when
# PCL's net run at the top size is at least 0.2 s / its net memory 30 MB).
sub report_ratio {
    my ($ax, $sizes, $r, $p, $win) = @_;
    my ($br, $bp) = (baseline('R'), baseline('perl'));
    my (%rt, %rm, @flags);
    for my $n (@$sizes) {
        next if !$r->{$n} || $r->{$n}{status} ne 'ok' || !$p->{$n};
        my ($rc, $pc) = ($r->{$n}{cpu} - $br->{cpu}, $p->{$n}{cpu} - $bp->{cpu});
        my ($rmm, $pm) = ($r->{$n}{rss_mb} - $br->{rss_mb}, $p->{$n}{rss_mb} - $bp->{rss_mb});
        $rt{$n} = [$rc < 0 ? 0 : $rc, $pc >= 0.01 ? $rc / $pc : undef];
        $rm{$n} = [$rmm < 0 ? 0 : $rmm, $pm >= 2 ? ($rmm < 0 ? 0 : $rmm) / $pm : undef];
    }
    my ($n1, $n4) = ($win->[0] // 0, $win->[2] // $win->[1] // 0);
    my $grow = sub {
        my ($h, $floor) = @_;
        return '-' if !$h->{$n1} || !$h->{$n4} || !defined $h->{$n1}[1] || !defined $h->{$n4}[1] || $h->{$n1}[1] <= 0;
        my $g = $h->{$n4}[1] / $h->{$n1}[1];
        return sprintf('x%.2f', $g) . ($h->{$n4}[0] >= $floor ? '' : '(small)');
    };
    my ($gt, $gm) = ($grow->(\%rt, 0.2), $grow->(\%rm, 30));
    push @flags, "RATIO $gt" if $gt =~ /^x([0-9.]+)$/ && $1 >= 1.6;
    push @flags, "MEMRATIO $gm" if $gm =~ /^x([0-9.]+)$/ && $1 >= 1.6;
    my $fmt = sub { my ($h, $n) = @_; return '-' if !$h->{$n} || !defined $h->{$n}[1]; sprintf '%.1f', $h->{$n}[1] };
    my $sz = join '/', @$sizes;
    my ($t, $m) = (join('/', map { $fmt->(\%rt, $_) } @$sizes), join('/', map { $fmt->(\%rm, $_) } @$sizes));
    printf "%-20s %-5s %-17s %-26s %-7s %-26s %-7s %s\n", $ax->{name}, 'R/pl', $sz, $t, $gt, $m, $gm, join('; ', @flags);
    push @TABLE, [$ax->{name}, $ax->{group}, 'R/perl', $sz, $t, $gt, $m, $gm, join('; ', @flags), 'PCL net / perl net; the growth over the window'];
    return @flags;
}

# s552s: the LIVE heap after a full GC at the end of the run (Rlive), net of
# the one-line program's: a retention axis' loop keeps constant live data, so
# a live heap that grows with N is a leak (flagged at 4 MB net and x2 over the
# window).  Printed for every retention axis.
sub report_live {
    my ($ax, $sizes, $r, $win) = @_;
    my $b = baseline('R');
    return () if !defined $b->{live_mb};
    # a DATA axis may keep its data in a package variable to the end (`our $s`
    # grown to N: live, as in perl) -- its memory is the peak RSS row's
    return () if $ax->{group} ne 'retention';
    my %net;
    for my $n (@$sizes) {
        next if !$r->{$n} || $r->{$n}{status} ne 'ok' || !defined $r->{$n}{live_mb};
        my $v = $r->{$n}{live_mb} - $b->{live_mb};
        $net{$n} = $v < 0 ? 0 : $v;
    }
    my ($n1, $n4) = ($win->[0] // 0, $win->[2] // $win->[1] // 0);
    return () if !defined $net{$n1} || !defined $net{$n4};
    my $k = kexp($net{$n1}, $net{$n4}, $n4 / $n1, 1);
    my @flags;
    push @flags, sprintf('LIVE +%.1f MB', $net{$n4}) if $net{$n4} >= 4 && $net{$n4} >= 2 * ($net{$n1} > 0.5 ? $net{$n1} : 0.5);
    my $sz = join '/', @$sizes;
    my $m = join('/', map { defined $net{$_} ? sprintf('%.1f', $net{$_}) : '-' } @$sizes);
    printf "%-20s %-5s %-17s %-26s %-7s %-26s %-7s %s\n", $ax->{name}, 'Rlive', $sz, '-', '-', $m, $k, join('; ', @flags);
    push @TABLE, [$ax->{name}, $ax->{group}, 'Rlive', $sz, '-', '-', $m, $k, join('; ', @flags), 'live heap MB after a full GC at the end, net'];
    return @flags;
}

# s552s: SBCL's statistical profiler on the fasl of one size (--sprof cpu |
# alloc | both): the flat report (self, total, cumulative) to sprof-MODE.txt
# beside the case, and its lines over 2 % of self time on stdout.  The
# function a finding names is read from here.
sub sprof_r {
    my ($ax, $dir, $n) = @_;
    for my $mode ($opt{sprof} eq 'both' ? qw(cpu alloc) : ($opt{sprof})) {
        my $rep = "$dir/sprof-$mode.txt";
        unlink $rep;
        my $r = run_child(cmd => [@SBCL, '--eval', '(require :sb-sprof)',
                                  '--eval', qq{(sb-sprof:with-profiling (:max-samples 400000 :mode :$mode :sample-interval 0.005 :report nil) (load "$dir/prog.fasl"))},
                                  '--eval', qq{(with-open-file (o "$rep" :direction :output :if-exists :supersede) (sb-sprof:report :type :flat :max 60 :stream o))}],
                          cwd => $dir, env => { PCL_MEM_CAPPED => 1, PCL_CACHE_DIR => "$OUT/pcl-cache" },
                          out => "$dir/sprof.out", err => "$dir/sprof.err", base => "$dir/sprof");
        print "# sprof $mode $ax->{name} N=$n ($r->{status}, cpu $r->{cpu} s): $rep\n";
        my (@rows, $else);
        for (split /\n/, slurp($rep)) {
            print "#   $_\n" if /^\s*Number of samples/;
            $else = $1 if /^\s*\d+\s+([0-9.]+)\s+elsewhere/;
            push @rows, [$1, $2, $3] if /^\s*\d+\s+\d+\s+([0-9.]+)\s+\d+\s+([0-9.]+)\s+\d+\s+[0-9.]+\s+\S+\s+(.*)$/;
        }
        my $k = 0;
        for (grep { $_->[0] >= 2 } @rows) { printf "#   self %5.1f%%  total %5.1f%%  %s\n", @$_; last if ++$k >= 12 }
        print "#   (elsewhere: $else % -- samples in no known function: foreign code, a copy routine)\n" if $else && $else >= 5;
        # the runtime's own functions by INCLUSIVE share (where the self time is
        # in SBCL internals or "elsewhere", this names the PCL function that asked)
        $k = 0;
        for (sort { $b->[1] <=> $a->[1] } grep { $_->[2] =~ /^pcl:|%p|^\(.*pcl::/ && $_->[1] >= 5 } @rows) {
            printf "#   total %5.1f%%  self %5.1f%%  %s\n", $_->[1], $_->[0], $_->[2];
            last if ++$k >= 8;
        }
    }
}

sub rawrow {
    my ($ax, $ph, $n, $r) = @_;
    print $RAW join("\t", $ax->{name}, $ph, $n, sprintf('%.3f', $r->{cpu}), sprintf('%.2f', $r->{wall}),
                    sprintf('%.1f', $r->{rss_mb}), $r->{status}, $r->{reps} // 1, load(),
                    $r->{live_mb} // '-'), "\n";                                # s552s: R's live heap (R.live)
}

sub write_table {
    open my $t, '>', "$OUT/table.tsv" or die "$OUT/table.tsv: $!";
    print $t join("\t", qw(axis group phase sizes time_s k_time mem_mb k_mem flags what)), "\n";
    print $t join("\t", @$_), "\n" for @TABLE;
    close $t;
}

# ================================================================= SAMPLER
sub sample_t {
    my ($ax, $dir, $n) = @_;
    my $rep = "$dir/sampler.txt";
    my $r = measure('T', $dir, $n, { SAMPLER_OUT => $rep });
    print "# sampler $ax->{name} N=$n (T $r->{status}, cpu $r->{cpu} s): $rep\n";
    if (open my $h, '<', $rep) {
        my @l = <$h>;
        my $sec = '';
        for (@l) {
            if (/^-- (.*)/) { $sec = $1; print "#   -- $sec\n"; next }
            print "#   $_" if $sec =~ /^(?:by phase|by innermost Pl:: module)/ || ($sec =~ /^(?:leaf|inclusive|by innermost Pl:: function)/ && /^\s+\d+\s+([0-9.]+)%/ && $1 >= 4);
            print "#   $_" if /^samples/;
        }
    }
}

# The reviewing session's Sampler.pm (s552, ~/pcl-agent-scratch/s552/review/),
# copied: SIGPROF every 50 ms, the leaf sub and every sub on the stack counted
# once per sample (the stack walk is capped at 400 frames -- a 12,000-frame
# recursion is otherwise walked whole at every tick).  Added here: the self
# time by package -> phase, and the time charged to the innermost Pl:: frame.
sub sampler_source { return <<'EOS' }
package PCLScalingSampler;
use strict; use warnings; use Time::HiRes qw(setitimer ITIMER_PROF);
my (%leaf, %incl, %self_pkg, %pl_frame, %pl_func, %phase, $n);
my @PHASE = ([qr/^PPI::/ => 'ppi (PPI itself)'],
             [qr/^Pl::(?:PExpr|InterpScan|Stmt|PPIBugs|PPIExpect|Environment|ProtoCache|Manifest|AskPerl|RegexTier|CaseMods|VendorPPI)\b|^Pl::Parser::/ => 'parse (Parser.pm, PExpr, InterpScan, Stmt, facts)'],
             [qr/^Pl::Parser2::/ => 'lower (Parser2: passes + lowering)'],
             [qr/^Pl::(?:VarAnnotator|Binder|BlockAnalyzer|GlobalPartition)::/ => 'analysis (VarAnnotator, Binder)'],
             [qr/^Pl::(?:CLForm|ExprToCL|Passes|DataForm|OpcodeTree|ClassicSort)::/ => 'emit (CLForm, ExprToCL, Passes)']);
sub _phase_of { my $s = shift; for (@PHASE) { return $_->[1] if $s =~ $_->[0] } return undef }
$SIG{PROF} = sub {
  $n++; my %seen; my $i = 0; my $first = 1; my ($ph, $plf, $plfn);
  while ($i < 400 and my @c = caller($i++)) {
    my $s = $c[3]; next if $s eq '(eval)' || $s =~ /^PCLScalingSampler::/;
    if ($first) { $leaf{$s}++; $first = 0; (my $p = $s) =~ s/::[^:]*$//; $self_pkg{$p}++ }
    $incl{$s}++ unless $seen{$s}++;
    $ph //= _phase_of($s);
    $plf //= $s =~ /^(Pl::\w+(?:::\w+)*)::[^:]+$/ ? $1 : undef;
    $plfn //= $s if $s =~ /^Pl::/;
  }
  $phase{$ph // 'other (perl core, startup)'}++;
  $pl_frame{$plf // '(no Pl:: frame)'}++;
  $pl_func{$plfn // '(no Pl:: frame)'}++;
};
setitimer(ITIMER_PROF, 0.05, 0.05);
END { setitimer(ITIMER_PROF, 0, 0); open my $o, '>', $ENV{SAMPLER_OUT} or die; $n ||= 1; print $o "samples $n\n";
  my $top = sub { my ($t, $h, $max) = @_; print $o "-- $t\n"; my $k = 0;
    for (sort { $h->{$b} <=> $h->{$a} || $a cmp $b } keys %$h) { printf $o "%6d %5.1f%% %s\n", $h->{$_}, 100*$h->{$_}/$n, $_; last if ++$k >= $max } };
  $top->('by phase (leaf-first: the innermost frame that belongs to a phase)', \%phase, 10);
  $top->('by innermost Pl:: module (a PPI walk charged to the pass that asked)', \%pl_frame, 12);
  $top->('by innermost Pl:: function (what a PPI walk or a perl builtin was doing for)', \%pl_func, 16);
  $top->('self by package', \%self_pkg, 12);
  $top->('leaf', \%leaf, 14);
  $top->('inclusive', \%incl, 40); }
1;
EOS

# ===================================== s552q: THE T SPLIT AND THE EMITTED TEXT
# (the code generator review, task #6589; docs/scaling-review-s552.md Part 2)

# --split: T once more per size under PCLScalingSplit; one line per phase that
# holds at least 2 % of the largest size's CPU or peak rise, with exponents.
sub split_t {
    my ($ax, $sizes, $tres) = @_;
    my (%v, @ok);
    for my $n (@$sizes) {
        next if !$tres->{$n} || $tres->{$n}{status} ne 'ok';
        my $dir = "$OUT/$ax->{name}/$n";
        my $r = measure('T', $dir, $n, { SPLIT_OUT => "$dir/split.txt" });
        next if $r->{status} ne 'ok';
        for (split /\n/, slurp("$dir/split.txt")) {
            my ($ph, $fr, $cpu, $mb) = /^(\S+)\s+(\S+)\s+([0-9.-]+)\s+([0-9.-]+)$/ or next;
            $v{$ph}{$n} = [$cpu, $mb, $fr];
        }
        push @ok, $n;
    }
    return if !@ok;
    open my $st, '>>', "$OUT/split.tsv" or die "$OUT/split.tsv: $!";
    for my $ph (sort keys %v) {
        print $st join("\t", $ax->{name}, $ph, $_, @{ $v{$ph}{$_} }), "\n" for grep { $v{$ph}{$_} } @ok;
    }
    close $st;
    my ($n1, $nl) = ($ok[0], $ok[-1]);
    my $tot = $v{TOTAL}{$nl} or return;
    print "# split $ax->{name} (T per phase, exclusive; cpu s / peak-RSS rise MB at ", join('/', @ok), "):\n";
    for my $ph (grep { $_ ne 'TOTAL' } sort { ($v{$b}{$nl}[0] // 0) <=> ($v{$a}{$nl}[0] // 0) } keys %v) {
        my $big = $v{$ph}{$nl} or next;
        next if $big->[0] < 0.02 * $tot->[0] && $big->[1] < 0.02 * $tot->[1];
        my $kk = sub { my $i = shift; my ($a, $b) = map { $v{$ph}{$_} ? $v{$ph}{$_}[$i] : 0 } $n1, $nl;
                       $n1 == $nl ? '-' : kexp($a < 0 ? 0 : $a, $b < 0 ? 0 : $b, $nl / $n1, $i ? 3 : 0.03) };
        printf "#   %-10s cpu %-22s k=%-5s  rise %-22s k=%-5s  frames %s\n", $ph,
            join('/', map { sprintf '%.2f', $v{$ph}{$_} ? $v{$ph}{$_}[0] : 0 } @ok), $kk->(0),
            join('/', map { sprintf '%.0f', $v{$ph}{$_} ? $v{$ph}{$_}[1] : 0 } @ok), $kk->(1),
            $big->[2];
    }
}

sub split_source { return <<'EOS' }
package PCLScalingSplit;
# The phase split of one transpile (tools/scaling-probe.pl --split, s552q):
# the phase entry subs are wrapped; CPU and the RISE of the peak RSS (VmHWM)
# are charged to the innermost open phase (exclusive); a direct recursion of
# one phase is one frame.  Written at END to $ENV{SPLIT_OUT}.
use strict; use warnings; no warnings 'recursion';
my @LABELS = (
  [ppi       => qw(Pl::Parser::_ppi_parse)],
  [binder    => qw(Pl::Binder::build_for)],
  [rename    => qw(Pl::Parser2::_rename_spanning_lexicals Pl::Parser2::_rename_state_vars
                   Pl::Parser2::_rename_exception_mys Pl::Parser2::_rename_rereading_embedded_mys
                   Pl::Parser2::_rename_captured_file_lexicals Pl::Parser2::_rename_free_eval_captures
                   Pl::Parser2::_rename_lexical_subs)],
  [analyze   => qw(Pl::VarAnnotator::analyze)],
  [lower     => qw(Pl::Parser2::_lower_block Pl::Parser2::_lower_sub)],
  [exprparse => qw(Pl::PExpr::parse_expr_to_tree Pl::Parser::_parse_expression_form)],
  [exprcl    => qw(Pl::ExprToCL::gen_node_form)],
  [passes    => qw(Pl::Passes::run)],
  [print     => qw(Pl::CLForm::to_string Pl::CLForm::to_flat Pl::CLForm::to_program)],
  [gate      => qw(Pl::Parser2::_gate_oversized_run_form Pl::Parser2::_gate_oversized_sub
                   Pl::CLForm::quoted_weight Pl::CLForm::string_weight Pl::Parser::_cap_inlining_if_huge)],
  [assemble  => qw(Pl::Parser2::_forward_global_decls Pl::Parser2::_interleaved_defs)],
);
my (%cpu, %rise, %frames, @stack);
sub _hwm {   # touches no global the transpiler reads: $_, $., $!, $@ stay the caller's
  local ($_, $., $!, $@);
  open my $h, '<', '/proc/self/status' or return 0;
  my $buf = '';
  sysread $h, $buf, 4096;
  return $buf =~ /^VmHWM:\s+(\d+)/m ? $1 : 0;
}
sub _cpu { my @t = times; return $t[0] + $t[1] }
my ($T0, $H0) = (_cpu(), _hwm());
sub _wrap {
  my ($label, $name) = @_;
  no strict 'refs'; no warnings 'redefine';
  return 0 if !defined &{$name};
  my $orig = \&{$name};
  *{$name} = sub {
    no warnings 'recursion';
    return &$orig if @stack && $stack[-1][0] eq $label;
    my $f = [$label, _cpu(), _hwm(), 0, 0];     # label, cpu0, hwm0, children's cpu, children's rise
    push @stack, $f;
    my $g = bless [$f], 'PCLScalingSplit::Guard';
    return &$orig;
  };
  return 1;
}
sub PCLScalingSplit::Guard::DESTROY {
  my $f = $_[0][0];
  my ($ct, $cr) = (_cpu() - $f->[1], _hwm() - $f->[2]);
  pop @stack while @stack && $stack[-1] != $f;
  pop @stack;
  $cpu{$f->[0]} += $ct - $f->[3];
  $rise{$f->[0]} += $cr - $f->[4];
  $frames{$f->[0]}++;
  if (@stack) { $stack[-1][3] += $ct; $stack[-1][4] += $cr }
}
INIT {   # pl2cl requires some of these at run time: load them first, then wrap
  for my $m (qw(Pl::Parser Pl::Parser2 Pl::Binder Pl::VarAnnotator Pl::ExprToCL Pl::Passes Pl::CLForm Pl::PExpr)) {
    eval "require $m; 1";
  }
  for my $l (@LABELS) { my ($lab, @subs) = @$l; _wrap($lab, $_) for @subs }
}
END {
  my $out = $ENV{SPLIT_OUT} or return;
  open my $o, '>', $out or return;
  my ($tt, $hh) = (_cpu() - $T0, _hwm() - $H0);
  my ($st, $sh) = (0, 0);
  for my $l (@LABELS) {
    my $k = $l->[0];
    printf $o "%s %d %.3f %.1f\n", $k, $frames{$k} // 0, $cpu{$k} // 0, ($rise{$k} // 0) / 1024;
    $st += $cpu{$k} // 0;
    $sh += $rise{$k} // 0;
  }
  printf $o "other - %.3f %.1f\n", $tt - $st, ($hh - $sh) / 1024;
  printf $o "TOTAL - %.3f %.1f\n", $tt, _hwm() / 1024;
}
1;
EOS

# --emit: the emitted text of one size, read from prog.lisp with a reader-
# aware scan (strings, |symbols|, #\chars and ; comments do not count).
sub emit_measure {
    my ($f) = @_;
    my $t = slurp($f);
    my %m = (bytes => length $t, lines => ($t =~ tr/\n//), depth => 0, forms => 0, largest => 0, longest => 0);
    (my $s = $t) =~ s/^[ \t]+//mg;
    $m{noindent} = length $s;
    for (split /\n/, $t) { $m{longest} = length if length > $m{longest} }
    my ($d, $start) = (0, 0);
    while ($t =~ /\G(?:[^"();|#\\]+|"(?:[^"\\]|\\.)*"|;[^\n]*|#\\.|\|(?:[^|\\]|\\.)*\||(\()|(\))|.)/gs) {
        if (defined $1) {
            $start = $-[0] if $d == 0;
            $d++;
            $m{depth} = $d if $d > $m{depth};
        } elsif (defined $2) {
            $d--;
            if ($d == 0) {
                $m{forms}++;
                (my $c = substr($t, $start, $+[0] - $start)) =~ s/\s+/ /g;
                $m{largest} = length $c if length $c > $m{largest};
            }
        }
    }
    return \%m;
}

sub report_emit {
    my ($ax, $sizes, $e) = @_;
    my @ok = grep { $e->{$_} } @$sizes;
    return if !@ok;
    open my $et, '>>', "$OUT/emit.tsv" or die "$OUT/emit.tsv: $!";
    for my $n (@ok) {
        print $et join("\t", $ax->{name}, $n, map { $e->{$n}{$_} } qw(bytes noindent lines depth forms largest longest)), "\n";
    }
    close $et;
    my $k = sub { my $key = shift; @ok < 2 ? '-' : kexp($e->{$ok[0]}{$key}, $e->{$ok[-1]}{$key}, $ok[-1] / $ok[0], 1) };
    my $row = sub { my ($key, $div) = @_; join('/', map { sprintf '%.0f', $e->{$_}{$key} / ($div || 1) } @ok) };
    printf "# emit %s at %s: text KB %s (k=%s), without indentation KB %s (k=%s); depth %s (k=%s); top-level forms %s; largest form %s chars (k=%s); longest line %s\n",
        $ax->{name}, join('/', @ok), $row->('bytes', 1024), $k->('bytes'), $row->('noindent', 1024), $k->('noindent'),
        $row->('depth'), $k->('depth'), $row->('forms'), $row->('largest'), $k->('largest'), $row->('longest');
}

# ============================================================== POPULATION
# --population [SET|DIR|FILE ...]: HOW BIG IS REAL?  Reads each file AS TEXT
# through the vendored PPI (nothing is run) and prints, per measure, the
# median, the 95th percentile, the maximum and the file holding it.  SETs:
#   corpus   perl-tests/*.t (tools/corpus-diff.pl's population)
#   lib      PCL's own lib/**/*.pm
#   perllib  perl's own library ($Config{privlib}, its .pm files)
#   cpand    the CPAN-D closures (PCLPaths::cpand_dir: corpus + deps, */lib/**/*.pm)
# Default: all four.  --pop-tsv FILE keeps one row per file.
my @POP_MEASURES;   # filled in a BEGIN: the population run starts before this line runs
BEGIN { @POP_MEASURES = (
  [lines          => 'lines of the file'],
  [stmts          => 'statements in the file (all levels)'],
  [block_stmts    => 'statements in the LARGEST block (one statement list; #6720 grows on it)'],
  [block_mys      => '`my` / `state` statements in ONE block, the most (each nests the rest of its block: one `let` level)'],
  [sub_stmts      => 'statements in the largest NAMED sub body (top level of the body)'],
  [toplet_stmts   => 'file-level statements after the first file-level `my` (one SBCL top-level form)'],
  [subs           => 'named subs'],
  [packages       => 'package statements'],
  [uses           => 'use / no / require statements'],
  [use_same       => '`use` statements naming ONE module, the most (each re-merges the module facts)'],
  [use_constants  => '`use constant` statements'],
  [same_name_mys  => '`my` / `state` / `our` declarations of ONE name in the file, the most (the binder scans every binding of a name per reference)'],
  [ppi_ser        => 'characters PPI::Lexer::_continues serializes (`ref $Statement !~ /.../` stringifies the statement so far at each of its top-level tokens), file total'],
  [expr_ops       => 'binary / unary operators in ONE comma-free run of an expression, the most (PExpr rescans the run for the highest-precedence operator at every reduction)'],
  [promo_work     => 'sum over EVERY `my` name (any depth) of (named subs of the file) x (statements after it in its block): the subs x post-statements walk of _promote_captured'],
  [depth          => 'deepest block nesting'],
  [str_len        => 'longest string literal (characters)'],
  [heredoc_lines  => 'longest heredoc (lines)'],
  [interp         => 'interpolating strings / heredocs'],
  [pdq_steps      => 'sibling steps of the per-string feature walk (sum over interpolating strings of their preceding siblings, every level)'],
  [eval_steps     => 'sibling steps of the per-site walk at a STRING eval (PPI presumed_features + the site scan: sum over string-eval words of their preceding siblings, every level)'],
  [list_elems     => 'longest list / anon constructor (top-level commas + 1)'],
  [qw_words       => 'longest qw()'],
  [regex_len      => 'longest regex / substitution literal (characters)'],
  [elsif_arms     => 'longest if / elsif chain (arms)'],
  [file_mys       => 'file-level `my` / `our` / `state` statements'],
) }

sub pop_files {
    my @args = @_ ? @_ : qw(corpus lib perllib cpand);
    my %sets;
    require Config;
    for my $a (@args) {
        my @f;
        if    ($a eq 'corpus')  { @f = sort glob("$ROOT/perl-tests/*.t") }
        elsif ($a eq 'lib')     { @f = find_files("$ROOT/lib", qr/\.pm$/) }
        elsif ($a eq 'perllib') { @f = find_files($Config::Config{privlib}, qr/\.pm$/) }
        elsif ($a eq 'cpand')   { my $d = PCLPaths::cpand_dir();
                                  @f = grep { m{/lib/} } find_files("$d/deps", qr/\.pm$/), find_files("$d/corpus", qr/\.pm$/) }
        elsif (-d $a)           { @f = find_files($a, qr/\.(?:pm|pl|t)$/) }
        elsif (-f $a)           { @f = ($a) }
        else { die "scaling-probe: --population: no set, directory or file `$a'\n" }
        $sets{$a} = \@f;
    }
    return \%sets, \@args;
}

sub find_files {
    my ($dir, $re) = @_;
    my @out;
    return () if !-d $dir;
    require File::Find;
    File::Find::find({ no_chdir => 1, wanted => sub { push @out, $File::Find::name if -f $_ && defined $File::Find::name && -f $_ && $_ =~ $re } }, $dir);
    return sort @out;
}

sub population {
    my ($sets, $order) = pop_files(@_);
    unshift @INC, $ROOT;
    require Pl::VendorPPI;
    my %rows;      # set -> [ { file, measure => v } ]
    my $tsv;
    if ($opt{'pop-tsv'}) {
        open $tsv, '>', $opt{'pop-tsv'} or die "$opt{'pop-tsv'}: $!";
        print $tsv join("\t", 'set', 'file', map { $_->[0] } @POP_MEASURES), "\n";
    }
    for my $set (@$order) {
        my $nf = 0;
        for my $f (@{ $sets->{$set} }) {
            next if -s $f > 4_000_000;              # a data blob, not code
            my $m = eval {
                local $SIG{ALRM} = sub { die "timeout\n" };
                alarm 60;
                my $r = measure_file($f);
                alarm 0;
                $r;
            };
            alarm 0;
            next if !$m;
            $m->{file} = $f;
            push @{ $rows{$set} }, $m;
            print $tsv join("\t", $set, $f, map { $m->{ $_->[0] } } @POP_MEASURES), "\n" if $tsv;
            $nf++;
        }
        print STDERR "# population $set: $nf files read\n";
    }
    for my $set (@$order, 'ALL') {
        my @r = $set eq 'ALL' ? map { @{ $rows{$_} || [] } } @$order : @{ $rows{$set} || [] };
        next if !@r;
        printf "\n## %s: %d files\n%-14s %8s %8s %9s  %s\n", $set, scalar @r, 'measure', 'median', 'p95', 'max', 'file holding the max';
        for my $mm (@POP_MEASURES) {
            my $k = $mm->[0];
            my @s = sort { $a->{$k} <=> $b->{$k} } @r;
            my $q = sub { $s[ int($_[0] * $#s + 0.5) ]{$k} };
            (my $where = $s[-1]{file}) =~ s{^\Q$ROOT\E/}{};
            printf "%-14s %8d %8d %9d  %s\n", $k, $q->(0.5), $q->(0.95), $s[-1]{$k}, $where;
        }
    }
    print "\n# measures:\n", map { sprintf "#   %-14s %s\n", @$_ } @POP_MEASURES;
}

# One file's measures, from ONE walk of its PPI document.
sub measure_file {
    my ($f) = @_;
    open my $h, '<:raw', $f or return undef;
    local $/;
    my $src = <$h>;
    my $doc = PPI::Document->new(\$src, keep_line_endings => 1) or return undef;
    my %m = map { $_->[0] => 0 } @POP_MEASURES;
    $m{lines} = ($src =~ tr/\n//);
    my $first_my;
    my @kids = $doc->schildren;
    for my $i (0 .. $#kids) {
        my $k = $kids[$i];
        next if !$k->isa('PPI::Statement::Variable');
        $m{file_mys}++;
        $first_my //= $i if ($k->type // '') eq 'my';
    }
    {   # _promote_captured runs for EVERY `my` name of the unit (any depth, sub
        # bodies too): every named sub of the unit x every statement after the
        # decl in its block, each pair an _elem_within parent walk
        my $nsubs = grep { $_->block && ($_->isa('PPI::Statement::Scheduled') || $_->name) }
                    @{ $doc->find('PPI::Statement::Sub') || [] };
        my ($pw, %after) = (0);
        for my $v (@{ $doc->find('PPI::Statement::Variable') || [] }) {
            next if ($v->type // '') ne 'my';
            my $par = $v->parent or next;
            next if !($par->isa('PPI::Structure::Block') || $par->isa('PPI::Document'));
            if (!$after{ Scalar::Util::refaddr($par) }) {
                my @sib = grep { $_->isa('PPI::Statement') } $par->schildren;
                $after{ Scalar::Util::refaddr($par) } = { map { (Scalar::Util::refaddr($sib[$_]) => $#sib - $_) } 0 .. $#sib };
            }
            my $di = $after{ Scalar::Util::refaddr($par) }{ Scalar::Util::refaddr($v) };
            my $names = () = $v->symbols;
            $pw += $nsubs * $di * ($names || 1) if defined $di;
        }
        $m{promo_work} = $pw;
    }
    $m{toplet_stmts} = defined $first_my ? scalar(grep { $_->isa('PPI::Statement') } @kids[$first_my + 1 .. $#kids]) : 0;
    my %same;
    for my $inc (@{ $doc->find('PPI::Statement::Include') || [] }) {
        next if ($inc->type // '') ne 'use';
        my $mod = $inc->module // next;
        $same{$mod}++;
    }
    for (values %same) { $m{use_same} = $_ if $_ > $m{use_same} }
    $m{use_constants} = $same{constant} // 0;
    my %nm;
    for my $v (@{ $doc->find('PPI::Statement::Variable') || [] }) {
        $nm{$_}++ for $v->variables;
    }
    for (values %nm) { $m{same_name_mys} = $_ if $_ > $m{same_name_mys} }
    for my $ex (@{ $doc->find(sub { $_[1]->isa('PPI::Statement') || $_[1]->isa('PPI::Structure') }) || [] }) {
        my $run = 0;
        for my $c ($ex->schildren) {
            next if !$c->isa('PPI::Token::Operator');
            my $o = $c->content;
            if ($o eq ',' || $o eq '=>') { $run = 0; next }
            $run++;
            $m{expr_ops} = $run if $run > $m{expr_ops};
        }
    }
    for my $st (@{ $doc->find(sub { $_[1]->isa('PPI::Statement') && !$_[1]->__LEXER__normal }) || [] }) {
        my $so_far = 0;
        for my $c ($st->children) {
            $m{ppi_ser} += $so_far if $c->significant && $so_far;
            $so_far += length $c->content;
        }
    }
    walk_node($doc, \%m, 0, 0);
    return \%m;
}

sub walk_node {
    my ($node, $m, $depth, $steps_above) = @_;
    my $is_list = $node->isa('PPI::Document') || $node->isa('PPI::Structure::Block');
    my @kids = $node->children;
    if ($is_list) {
        my $n = grep { $_->isa('PPI::Statement') } @kids;
        $m->{block_stmts} = $n if $n > $m->{block_stmts};
        my $nm = grep { $_->isa('PPI::Statement::Variable') && ($_->type // '') =~ /^(?:my|state)$/ } @kids;
        $m->{block_mys} = $nm if $nm > $m->{block_mys};
        $depth++ if $node->isa('PPI::Structure::Block');
        $m->{depth} = $depth if $depth > $m->{depth};
        my $p = $node->parent;
        if ($p && $p->isa('PPI::Statement::Sub') && !$p->isa('PPI::Statement::Scheduled') && $n > $m->{sub_stmts}) {
            $m->{sub_stmts} = $n;
        }
    }
    if ($node->isa('PPI::Structure::List') || $node->isa('PPI::Structure::Constructor')) {
        for my $e (grep { $_->isa('PPI::Statement') } @kids) {
            my $c = 1 + grep { $_->isa('PPI::Token::Operator') && ($_->content eq ',' || $_->content eq '=>') } $e->children;
            $m->{list_elems} = $c if $c > $m->{list_elems};
        }
    }
    if ($node->isa('PPI::Statement')) {
        $m->{stmts}++;
        $m->{subs}++     if $node->isa('PPI::Statement::Sub') && !$node->isa('PPI::Statement::Scheduled') && defined $node->name;
        $m->{packages}++ if $node->isa('PPI::Statement::Package');
        $m->{uses}++     if $node->isa('PPI::Statement::Include');
        if ($node->isa('PPI::Statement::Compound') && ($node->type // '') eq 'if') {
            my $arms = 1 + grep { $_->isa('PPI::Token::Word') && $_->content eq 'elsif' } $node->children;
            $m->{elsif_arms} = $arms if $arms > $m->{elsif_arms};
        }
    }
    my $si = 0;    # the significant-sibling index, for the per-string walk's cost
    for my $k (@kids) {
        my $here = $is_list ? $steps_above + $si : $steps_above;
        $si++ if $k->significant;
        if ($k->isa('PPI::Node')) { walk_node($k, $m, $depth, $here); next }
        if ($k->isa('PPI::Token::Quote') || $k->isa('PPI::Token::HereDoc')) {
            my $interp = $k->isa('PPI::Token::Quote::Double') || $k->isa('PPI::Token::Quote::Interpolate')
                      || ($k->isa('PPI::Token::HereDoc') && $k->content !~ /^<<~?\s*'/);
            if ($k->isa('PPI::Token::HereDoc')) {
                my @hl = $k->heredoc;
                $m->{heredoc_lines} = @hl if @hl > $m->{heredoc_lines};
                my $len = length join '', @hl;
                $m->{str_len} = $len if $len > $m->{str_len};
            } else {
                my $len = length $k->content;
                $m->{str_len} = $len if $len > $m->{str_len};
            }
            if ($interp) { $m->{interp}++; $m->{pdq_steps} += $here }
        } elsif ($k->isa('PPI::Token::Word') && $k->content eq 'eval'
                 && !(($k->snext_sibling // '') && $k->snext_sibling->isa('PPI::Structure::Block'))) {
            $m->{eval_steps} += $here;
        } elsif ($k->isa('PPI::Token::QuoteLike::Words')) {
            my $w = () = $k->literal;
            $m->{qw_words} = $w if $w > $m->{qw_words};
        } elsif ($k->isa('PPI::Token::Regexp') || $k->isa('PPI::Token::QuoteLike::Regexp')) {
            my $len = length $k->content;
            $m->{regex_len} = $len if $len > $m->{regex_len};
        }
    }
}

# =================================================================== UTIL
sub write_file { my ($f, $t) = @_; open my $h, '>', $f or die "$f: $!"; print $h $t; close $h; return $f }
sub slurp { my ($f) = @_; open my $h, '<', $f or return ''; local $/; my $t = <$h>; return $t // '' }
sub one_line { my $t = shift; my @l = split /\n/, $t; my $s = join '|', @l[0 .. ($#l < 2 ? $#l : 2)];
               $s .= "|...(" . scalar(@l) . " lines)" if @l > 3; return length $s > 120 ? substr($s, 0, 117) . '...' : $s }
sub load { open my $h, '<', '/proc/loadavg' or return '?'; my ($l) = split ' ', scalar <$h>; return $l }
sub short_head { my $h = `git -C "$ROOT" rev-parse --short HEAD 2>/dev/null`; chomp $h; return $h || '?' }
sub usage {
    my ($rc) = @_;
    print STDERR "usage: tools/scaling-probe.pl [--axis NAME,..] [--group source|data|retention|all]\n"
               . "         [--phase P,T,C,Ct,Cf,R] [--sizes N1,N2,N3 | --scale F] [--eight] [--reps 3]\n"
               . "         [--sample] [--split] [--emit] [--out DIR] [--keep] [--cap-mb 3072] [--timeout 120]\n"
               . "         [--fence scope|none] [--opt PCL_OPT] [--list] [--gen NAME N]\n"
               . "  (the header of tools/scaling-probe.pl says more)\n";
    exit $rc;
}
