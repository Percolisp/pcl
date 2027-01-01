#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# s557d (#7072 step 1; docs/place-lowering-design-s557.md 4a): what a call hands
# its callee in @_ is the PLACE the argument is, through every operator that
# hands a place on -- a list, `||', `do {}', `x', a list slice, an assignment, a
# ternary's arm, `${ f() }' -- and a missing element is created by a WRITE to it
# only where the call itself takes it.  One program, perl its oracle; each row
# is one argument handed to a writing and a reading sub, a code ref, a method
# and a `$' prototype.  The guard of the mechanism: place-one-answerer-01.t.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $root = "$RealBin/../..";

# '' every callee; 'l' not the `$' prototype (a list there, or a raw variable #165)
my @args = (
  [ '($h{a}, $x)' ], [ '($y, ($h{a}))' ], [ '($r->{k}, $y)' ], [ '($r->{z}, $y)' ], [ '(@a, $h{a})' ],
  [ '(($h{z}))' ], [ '($x, $y)' ],
  [ '($h{a}) x 2' ], [ '($h{z}) x 2', 'l' ], [ '($h{a}, $r->{k}) x 2', 'l' ], [ '($x) x 2', 'l' ], [ '$h{a} x 2' ],
  [ '($h{a}, 1)[0]' ], [ '($h{z}, 1)[0]' ], [ '($x, $h{a})[1]' ], [ '($x, $h{a})[0, 1]' ], [ '(@a)[1]' ], [ '(1, 2)[5]' ],
  [ '$c && $h{z}' ], [ '$c && $h{a}' ], [ '$h{y} || $h{z}' ], [ '$h{z} // $h{a}' ], [ '$h{z} && 1' ], [ '$c && $r->{z}' ],
  [ '$c && ($h{a}, $x)' ], [ '$c && ($h{z} || $h{zz})' ], [ '$c && @a', 'l' ], [ '$c && substr($x, 0, 1)' ],
  [ 'do { $h{z} }' ], [ 'do { $h{a} }' ], [ 'do { $r->{k} }' ], [ 'do { 1; $h{a} }' ], [ 'do { $c ? $h{z} : 1 }' ],
  [ 'do { ($h{z}, $h{a}) }' ], [ 'do { do { $h{a} } }' ], [ 'do { $h{a} = 4 }' ], [ 'do { substr($x, 0, 1) }' ],
  [ '$c ? $h{z} : 1' ], [ '$c ? $h{a} = 5 : $y' ], [ '$c ? $h{z} = 5 : $y' ], [ '$c ? $x = 5 : $h{a}' ],
  [ '$c ? ($h{a}, $x) : $y' ], [ '$c ? @h{"a", "z"} : $y' ], [ '$c ? do { $h{a} } : 1' ], [ '$c ? ($c && $h{z}) : 1' ],
  [ '$h{a} = $h{nokey}' ], [ '($h{a} .= 5)' ], [ '++$x' ], [ '++$h{a}' ], [ '@h{"a", "z"}' ], [ '@a[0, 3]' ],
  [ '${ gr() }' ], [ '${ $sr }' ], [ 'scalar(${ gr() })' ], [ 'scalar($h{a} || 1)' ], [ 'scalar($x = 5)' ], [ 'scalar(substr($x, 0, 1))' ],
  [ '($c ? $h{a} : 1, $x)' ], [ '($h{a} || 1, $x)' ], [ '(substr($x, 0, 1), $y)' ], [ '(f2(1), $h{a})', 'p' ],
);
my $prog = <<'P';
no warnings; our @OUT; our $GR; sub gr { \$GR } sub f2 { return $_[0] }
my (%h, @a, $r, $x, $y, $c, $sr);
sub d { my $v = shift; !defined $v ? 'U' : ref $v eq 'ARRAY' ? '[' . join(',', map d($_), @$v) . ']' : ref $v eq 'HASH' ? '{' . join(',', map "$_=" . d($v->{$_}), sort keys %$v) . '}' : $v }
sub R { %h = (a => 1, y => 0); @a = (1, 2); $r = {k => 1}; $x = 10; $y = 20; $c = 1; $sr = \$x; $GR = 'g'; @OUT = () }
sub P { push @OUT, 'DIED' if $@; print join(' ', "$_[0]=", d(\%h), d(\@a), d($r), $x, $y, $GR, @OUT), "\n" }
sub w { $_[0] = 7; return } sub pw ($) { $_[0] = 7; return } sub rd { my $n = @_; push @OUT, map d($_), @_; return }
sub all { $_ .= 'q' for @_; return } sub mw { shift; $_[0] = 7; return }
my $C = \&w; my $A = \&all;
P
for my $i (0 .. $#args) {
  my ($arg, $skip) = (@{ $args[$i] }, '');
  my @call = $skip eq 'p' ? () : ("w($arg)", "\$C->($arg)", "main->mw($arg)");
  push @call, "rd($arg)";
  push @call, "pw($arg)" if $skip ne 'l' && $arg !~ / x \d\z/;
  push @call, "\$A->($arg)" if $arg !~ /\b1\b/;
  $prog .= "R(); eval { $call[$_]; 1 }; P('r$i.$_');\n" for 0 .. $#call;
}

# The same record read by other consumers: whole statements.
my @stmts = (
  [ 4783, '{ my $q = \\(scalar($x)); $$q = 7; my $s = \\(scalar($h{zz})); $$s = 3; my $t = \\(scalar(@a)); $$t = 9 }' ],
  [ 8420, '($h{b} = $h{nokey}) .= "x"; { my $q = \\($h{e} = $h{nokey}) }' ],
);
$prog .= "R(); eval { $stmts[$_][1]; 1 }; P('s$_.0');\n" for 0 .. $#stmts;

my ($pfh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $pfh $prog;
close $pfh;
my $perl = `$^X $pl 2>&1`;
my ($cfh, $clf) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
print $cfh PCLCore::transpile("$root/pl2cl $pl");
close $cfh;
my @sbcl_rt = PCLCore::sbcl_prefix("$root/cl/pcl-runtime.lisp");
my $pcl = `sbcl @sbcl_rt --load $clf 2>&1`;

my $rows = sub { my ($t, $i) = @_; return join("\n", grep { /^$i\./ } split /\n/, $t) };
plan tests => 2 + @args + @stmts;
like($perl, qr{^s$#stmts\.}m, "perl ran the whole program");
for my $i (0 .. $#args) {
  is($rows->($pcl, "r$i"), $rows->($perl, "r$i"), "f($args[$i][0])");
}
is($rows->($pcl, "s$_"), $rows->($perl, "s$_"), "#$stmts[$_][0]: $stmts[$_][1]") for 0 .. $#stmts;
# every kind in a `$' slot of a sub that writes no argument: the compiler says nothing
my ($qfh, $ql) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $qfh 'sub v ($) { 1 } sub g { 1 } my ($x, @a, %h) = (1); ',
  map "v($_);\n", 'g()', '1', 'scalar(@a)', '@a', '$x + 1', '$h{a}', '($x, 1)[0]', '(1) x 2', 'do { g() }', '$x || g()', '$x ? g() : 1', '++$x', 'substr($x, 0)', 'my $z = 1', '\$x';
close $qfh;
is(`$^X $root/pl2cl $ql 2>&1 >/dev/null`, '', 'no warning from the compiler');
