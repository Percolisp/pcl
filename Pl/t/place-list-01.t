#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# s557s (#7072 step 2; docs/place-lowering-design-s557.md): the items of a
# foreach, map, grep or sort list are the PLACES its operands are, through every
# operator that hands a place on -- a list, `||', `do {}', `x', a list slice, an
# assignment, a ternary's arm, sort and reverse -- and a missing element is
# created by the LIST only where the list itself takes it: below `||', `do {}'
# and a list slice it is perl's read-only undef.  One program, perl its oracle;
# each row is one list handed to every consumer, writing and reading.  The
# One lexical in a raw slot for each operator, and the
# emission of the plain loops, follow.  The sibling for a call's arguments: place-arg-01.t; the guard of the mechanism:
# place-one-answerer-01.t.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $root = "$RealBin/../..";

# id => one statement over LIST
my @CONSUMER = (
  [ fr => 'for (LIST) { push @OUT, d($_) }' ],
  [ fm => '$_ .= "q" for LIST;' ],
  [ f2 => 'for my $e (LIST, $w) { $e .= "q" }' ],
  [ mw => 'push @OUT, map { $_ .= "q" } LIST;' ],
  [ gr => 'push @OUT, scalar(my @j = grep { 1 } LIST);' ],
  [ sb => 'my @j = sort { lc $a cmp lc $b } LIST; push @OUT, d(\@j);' ],      # walks its items as map does
  [ sp => 'my @j = sort { $a cmp $b } LIST; push @OUT, d(\@j);' ],            # an operator: creates nothing
  [ fs => '$_ .= "q" for sort { $a cmp $b } LIST;' ],
  [ fv => '$_ .= "q" for reverse(LIST);' ],
);

# LIST, and the consumers left out: #9220 a literal that map, sort or reverse
# hands on can be written; #9221 a slice that sort or reverse hands on is created
my @LISTS = (
  [ '$x' ], [ '$h{a}' ], [ '$h{zz}' ], [ '$a[3]' ], [ '$r->{z}{y}' ], [ '$$sr' ], [ '${ gr() }' ],
  [ '($y, ($h{a}))' ], [ '(1, $x)', qw(mw fs fv) ], [ '($x, 1)', qw(mw fs fv) ], [ '(@a, $h{a})' ], [ '%h' ],
  [ '($x, @h{"a", "zz"})', qw(fs fv) ], [ '@a[0, 3]', qw(fs fv) ],
  [ '(@a)[8]' ], [ '($h{k}, $h{a})[0, 1]' ], [ '($x, $h{a})[1]' ],
  [ '($x) x 2' ], [ '($h{zz}) x 2' ], [ '($h{a}, $r->{k}) x 2' ], [ '$h{a} x 2' ],
  [ '$c ? $h{zz} : 0' ], [ '$c ? ($h{a}, $x) : $y' ], [ '$c ? (@a, $h{a}) : 0' ], [ '($x, (@a, $y))' ],
  [ '$h{zz} || $h{a}' ], [ '$c && $h{zz}' ], [ '$h{zz} // $r->{k}' ], [ '($h{zz} || $h{a}, $x)' ], [ '$c && ($h{a}, $r->{k})' ], [ '$x || $y' ],
  [ 'do { $h{zz} }' ], [ 'do { 1; $h{a} }' ], [ 'do { ($h{zz}, $h{a}) }' ],
  [ '$h{a} = 5' ], [ 'scalar($h{zz})' ], [ '+$h{a}' ],
  [ 'substr($x, 0, 1)' ], [ '(substr($h{a}, 0, 1), $y)' ], [ 'f2($h{a})' ],
  [ 'sort { $a cmp $b } ($h{zz}, $h{a})' ], [ 'reverse($h{a}, $h{zz})' ], [ 'map { $_ } $h{a}' ],
);

# One lexical nothing else writes, below each operator (#165 #1008 #7873 #8422)
my @RAW = (
  'my $f = 1; for (do { $f }) { $_ = 5 } p($f);', 'my $f = 1; $_ = 5 for do { 1; $f }; p($f);',
  'my $f = 1; map { $_ = 5 } do { $f }; p($f);', 'my $f = 1; my $r = \do { $f }; $$r = 5; p($f);',
  'my ($f, $g) = (0, 1); for ($f || $g) { $_ = 5 } p($f, $g);', 'my $f = 0; my $g = 1; map { $_ = 5 } $f || $g; p($f, $g);',
  'my $f = 1; my $g = 1; grep { $_ = 5 } $f && $g; p($f, $g);', 'my $f = 1; map { $_ .= 5 } ($f) x 2; p($f);',
  'my $f = 1; for (($f) x 2) { $_ .= 5 } p($f);', 'my $f = 1; my $g = 2; map { $_ .= 5 } ($f, $g)[1]; p($f, $g);',
  'my $f = 2; my $g = 1; $_ = 5 for sort { $a <=> $b } $f, $g; p($f, $g);', 'my $f = 1; my $g = 2; map { $_ = 5 } reverse $f, $g; p($f, $g);',
  'my ($x, $y); $y = " "; for (pos $x || pos $y) { $_++ } p(pos $y);', 'my ($x, $y) = ("  "); pos($x) = 1; for (pos $x || pos $y) { $_++ } p(pos $x);',
  'my $s = "abc"; my $t = ""; map { $_ = "zz" } $t || substr($s, 0, 1); p($s);', 'my $s = "abc"; for (do { 1; substr($s, 0, 1) }) { $_ = "zz" } p($s);',
  'my $f = 1; my $g = 2; our $v; sub wv { $v = 9 } for $v ($f || $g) { wv() } p($f, $g);',
);
my $prog = <<'P';
no warnings; our @OUT; our $GR; sub gr { \$GR } sub f2 { return $_[0] }
my (%h, @a, $r, $x, $y, $c, $sr, $w);
sub d { my $v = shift; !defined $v ? 'U' : ref $v eq 'ARRAY' ? '[' . join(',', map d($_), @$v) . ']' : ref $v eq 'HASH' ? '{' . join(',', map "$_=" . d($v->{$_}), sort keys %$v) . '}' : $v }
sub R { %h = (a => 1); @a = (1, 2); $r = {k => 1}; $x = 10; $y = 20; $c = 1; $w = 'w'; $sr = \$x; $GR = 'g'; @OUT = () }
sub P { push @OUT, 'DIED' if $@; print join(' ', "$_[0]=", d(\%h), d(\@a), d($r), $x, $y, $GR, $w, sort @OUT), "\n" }
P
for my $i (0 .. $#LISTS) {
  my ($list, @out) = @{ $LISTS[$i] };
  for my $k (@CONSUMER) {
    next if grep { $_ eq $k->[0] } @out;
    (my $code = $k->[1]) =~ s/LIST/$list/;
    $prog .= "R(); eval { $code 1 }; P('r$i.$k->[0]');\n";
  }
}
$prog .= "{ package Raw; sub p { print join(' ', \$main::L, map { \$_ // 'U' } \@_), \"\\n\" }\n"
       . join('', map { "\$main::L = 'w$_.'; sub w$_ { $RAW[$_] } eval { w$_(); 1 } or p(\"DIED\");\n" } 0 .. $#RAW) . "}\n";

my ($pfh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $pfh $prog;
close $pfh;
if ($ENV{PLACE_LIST_PROG}) { open my $o, '>', $ENV{PLACE_LIST_PROG} or die; print $o $prog; close $o }
my $perl = `$^X $pl 2>&1`;
my ($cfh, $clf) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
print $cfh PCLCore::transpile("$root/pl2cl $pl");
close $cfh;
my @sbcl_rt = PCLCore::sbcl_prefix("$root/cl/pcl-runtime.lisp");
my $pcl = `sbcl @sbcl_rt --load $clf 2>&1`;

my $rows = sub { my ($t, $i) = @_; return join("\n", grep { /^$i\./ } split /\n/, $t) };
like($perl, qr{^w$#RAW\.}m, 'perl ran the whole program');
is($rows->($pcl, "r$_"), $rows->($perl, "r$_"), "over $LISTS[$_][0]") for 0 .. $#LISTS;
is($rows->($pcl, "w$_"), $rows->($perl, "w$_"), $RAW[$_]) for 0 .. $#RAW;

# What no item needs is not paid for: an array, and a plain sort of elements.
my ($qfh, $qf) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $qfh 'my @a = (1); my %h; for my $v (@a) { } my @m = map { $_ } @a; my @g = grep { $_ } @a; my @s = sort { $a cmp $b } $h{a}, $h{b};', "\n";
close $qfh;
my $cl = PCLCore::transpile("$root/pl2cl $qf");
like($cl, qr{\(p-foreach \(\$v \@a\).*\(p-map \(lambda \(\$_\) [^@]*\) \@a\).*\(p-grep \(lambda \(\$_\) [^@]*\) \@a\)}s, 'foreach, map and grep walk an array as it stands');
unlike($cl, qr/-(?:box|argbox|cell) [%\@]/, '... and neither map, grep nor a plain sort asks for an element\'s box');
done_testing;
