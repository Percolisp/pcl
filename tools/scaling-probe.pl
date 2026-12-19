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
           'split', 'emit')
  or usage(2);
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
    # R loads the fasl with the module cache ON, in a private directory: the
    # first rep fills it, the min of --reps is the warm run a user sees.
    if ($phase eq 'R')    { return ([@SBCL, '--load', "$dir/prog.fasl"], { %env, PCL_CACHE_DIR => "$OUT/pcl-cache" }) }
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
    while (1) {
        unlink "$dir/C.ct", "$dir/C.cf";
        my $r = run_child(cmd => \@cmd, cwd => $dir, env => $env, out => $out,
                          err => "$dir/$phase.err", base => "$dir/$phase");
        $n++;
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
    my @chain = $phase eq 'R' ? ('T', 'C', 'R') : $phase =~ /^C[tf]$/ ? ('T', 'C') : ($phase);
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
            if ($ph eq 'R' && ($dead{C} || !-s "$dir/prog.fasl")) { $dead{$ph} = 'after C'; next }
            my $key = $ph eq 'C' ? 'Ctotal' : $ph;
            if (my $p = predicted_too_big($res{$key} || {}, \@sizes, $i)) {
                my $r = { status => $p, cpu => 0, rss_mb => 0, wall => 0 };
                $dead{$ph} = $p;
                if ($ph eq 'C') { $res{Ct}{$n} = $res{Cf}{$n} = $r } else { $res{$ph}{$n} = $r }
                rawrow($ax, $ph, $n, $r);
                next;
            }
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
        $i++;
    }
    next if !$res{perl};
    $dead{Ct} = $dead{Cf} = $dead{C} if $dead{C};
    for my $ph (qw(P T Cf Ct R)) {
        next if !grep { $_ eq $ph } @phases;
        report_row($ax, $ph, \@sizes, $res{$ph} || {}, \@wrong, $dead{$ph});
    }
    report_row($ax, 'perl', \@sizes, $res{perl}, [], undef) if grep { $_ eq 'R' } @phases;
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

sub report_row {
    my ($ax, $ph, $sizes, $r, $wrong, $dead) = @_;
    my $b = baseline($ph);
    my (@t, @m, @flags);
    for my $n (@$sizes) {
        my $x = $r->{$n};
        if (!$x) { push @t, '-'; push @m, '-'; next }
        if ($x->{status} ne 'ok') { push @t, $x->{status}; push @m, sprintf('%.0f', $x->{rss_mb}); push @flags, "$x->{status}\@$n"; next }
        push @t, sprintf('%.2f', $x->{cpu});
        push @m, sprintf('%.0f', $x->{rss_mb});
    }
    my ($n1, $n2, $n4) = @$sizes;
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
    for my $k ([$kt, 'TIME'], [$km, 'MEM']) {
        my ($v) = $k->[0] =~ /^([0-9.]+)/;
        push @flags, "$k->[1] k=$v" if defined $v && $v > 1.3;
    }
    push @flags, map { "WRONG $_" } @$wrong;
    push @flags, "stopped: $dead" if $dead && !grep { /^\Q$dead\E\@/ } @flags;
    my $sz = join '/', @$sizes;
    my $line = sprintf "%-20s %-5s %-17s %-26s %-7s %-26s %-7s %s\n",
        $ax->{name}, $ph, $sz, join('/', @t), $kt, join('/', @m), $km, join('; ', @flags);
    print $line;
    push @TABLE, [$ax->{name}, $ax->{group}, $ph, $sz, join('/', @t), $kt, join('/', @m), $km, join('; ', @flags), $ax->{desc}];
}

sub rawrow {
    my ($ax, $ph, $n, $r) = @_;
    print $RAW join("\t", $ax->{name}, $ph, $n, sprintf('%.3f', $r->{cpu}), sprintf('%.2f', $r->{wall}),
                    sprintf('%.1f', $r->{rss_mb}), $r->{status}, $r->{reps} // 1, load()), "\n";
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
