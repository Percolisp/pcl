#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later
# anon-array-flatten-01.t — AN ANONYMOUS ARRAY CONSTRUCTOR FLATTENS A LIST
# AT EVERY DEPTH (task #4205, s531d).
#
# perl's [ LIST ] flattens LIST completely: a ternary arm that is itself a
# list -- `[ $p ? ((7) x $n) : () ]`, `[ $p ? (@a, 6) : () ]` -- spreads
# into the new array.  PCL emits the ternary's arm as a vector HOLDING the
# inner list's vector, and p-array-init flattened only ONE level, so the
# inner vector became one element: a reference (`[ARRAY(..)]`).
# Template::Plugin::Table::col's `$self->{_PAD} ? ((undef) x $blanks) : ()`
# printed `ARRAY(0x4)` into a rendered table.  The list assignment
# `my @x = (...)` was always right: %p-flatten-list's walk recurses.
#
# Every expected line is perl 5.40.3's output (nothing here is
# version-dependent: no feature newer than 5.8).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 4;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    is(run_cl($code), $expected, $name);
}

test_cl('a list nested in a ternary arm spreads into [ ... ] (#4205)',
        <<'PL', <<'OUT');
my $p = 1; my $n = 2; my @a = (4, 5); my %h = (k => 1);
sub show { my $r = shift; print scalar(@$r), " [", join(",", map { defined $_ ? (ref $_ ? "REF" : $_) : "u" } @$r), "]\n" }
show([ $p ? ((7) x $n) : () ]);
show([ $p ? ((undef) x $n) : () ]);
show([ $p ? (@a, 6) : () ]);
show([ 0 ? () : ((1) x 3) ]);
show([ ($p ? ((3) x 2) : ()), 9 ]);
show([ $p ? (%h) : () ]);
show([ $p ? ((@a) x 2) : () ]);
show([ $p ? ((7) x $n) : (), $p ? (8) : () ]);
my @e; show([ $p ? (@e, @e) : 1 ]);
my $r = [ $p ? ((7) x $n) : () ]; $r->[0] = 9; print "$r->[0] $r->[1]\n";
PL
2 [7,7]
2 [u,u]
3 [4,5,6]
3 [1,1,1]
3 [3,3,9]
2 [k,1]
4 [4,5,4,5]
3 [7,7,8]
0 []
9 7
OUT

test_cl('references inside a nested list stay ONE element each; controls',
        <<'PL', <<'OUT');
my $p = 1; my @a = (4, 5);
sub show { my $r = shift; print scalar(@$r), " [", join(",", map { defined $_ ? (ref $_ ? "REF" : $_) : "u" } @$r), "]\n" }
show([ (1, (2, (3))) ]);
show([ ((1) x 2), ((2) x 0) ]);
show([ $p ? (1, (2)) : () ]);
show([ $p ? ([1], {}) : () ]);
show([ $p ? (\@a, 3) : () ]);
show([ ((@a) x 2) ]);
show([ map { ($_) x 2 } 1, 2 ]);
show([ $p ? (map { ($_, [$_]) } 1, 2) : () ]);
show([ $p ? (undef, (undef)) : () ]);
my @x = ($p ? ((7) x 2) : ()); print scalar(@x), "\n";
PL
3 [1,2,3]
2 [1,1]
2 [1,2]
2 [REF,REF]
2 [REF,3]
4 [4,5,4,5]
4 [1,1,2,2]
4 [1,REF,2,REF]
2 [u,u]
2
OUT

# #6680 (s552c): the same list through the OTHER consumers.  A ternary arm (and the
# right side of && || //) in LIST context lowered to a `(vector @a @b)` list temp; a
# call's arguments, join, map, grep, sort, reverse, push, sprintf spread ONE level, so
# each array arrived as ARRAY(0x..), and `for ($c ? (@a) : ())` aliased copies.
# The arm is now a flat list (Pl/ExprToCL.pm _flat_list_operand_form, ir-spec).
# Row 7 is the scalar / return context the fix must not touch; row 9 is
# namespace::clean's -except spelling.  Every line is perl 5.40.3's.
test_cl('a list in a ternary arm or a short-circuit operand is flat in every list consumer (#6680)',
        <<'PL', <<'OUT');
my @r = (1, 2); my @s = (3); my $t = 1; my $f = 0; my %h = (k => 'v');
sub cnt { scalar @_ } sub two { (8, 9) }
sub show { my $w = wantarray; defined $w ? ($w ? 'L' : 'S') : 'V' }
print "1 ", join(" ", $t ? (@r, @s) : ()), " | ", cnt($t ? (@r, @s) : ()), " | ", join(" ", map { $_ } ($t ? (@r) : ())), "\n";
print "2 ", join(" ", grep { 1 } ($t ? (@r, @s) : ())), " | ", join(" ", sort ($t ? (@s, @r) : ())), " | ", join(" ", reverse($t ? (@r, @s) : ())), "\n";
my @p; push @p, ($t ? (@r, @s) : ()); print "3 @p | ", sprintf("%s-%s-%s", ($t ? (@r, @s) : ())), "\n";
print "4 ", join(" ", $t && (@r, @s)), " | ", join(" ", $f || (@r, @s)), " | ", join(" ", undef // (@r, @s)), "\n";
print "5 ", join(" ", $t ? ($f ? () : (@r, @s)) : ()), " | ", join(" ", $f || ($t && (@r, @s))), "\n";
print "6 ", join(" ", sort($t ? (%h, b => 2) : ())), " | ", join(" ", $t ? (two(), 7) : ()), " | ", join(" ", $t ? (show(), @r[1, 0]) : ()), "\n";
sub f_ret { return $t ? (@r, @s) : () } my @l = f_ret(); my $sc = f_ret();
my $n = $t ? (@r, @s) : (1, 2); print "7 ", scalar(@l), " $sc $n\n";
my @a = (1, 2); $_ *= 10 for ($t ? (@a) : ()); my @b = (5); sub inc { $_++ for @_ } inc($t ? (@a, @b) : ()); print "8 @a @b\n";
my %e = map {( $_ => 1 )} ( $t ? ( ref [] eq 'ARRAY' ? @{ ['x', 'y'] } : 'z' ) : () ); print "9 ", join(",", sort keys %e), "\n";
PL
1 1 2 3 | 3 | 1 2
2 1 2 3 | 1 2 3 | 3 2 1
3 1 2 3 | 1-2-3
4 1 2 3 | 1 2 3 | 1 2 3
5 1 2 3 | 1 2 3
6 2 b k v | 8 9 7 | L 2 1
7 3 1 1
8 11 21 6
9 x,y
OUT

# #9100 (s557q): an arm that is a parenthesised ternary whose own arm is `(ONE
# scalar)`.  The element was read as one scalar and lowered to `(vector 3)`, so the
# consumer got ARRAY(0x..) (Pl/ExprToCL.pm _form_hands_on_list_temp, ir-spec).  Row 7
# holds the arms that ARE lists, row 8 aliasing.  Every line is perl 5.40.3's.
test_cl('a parenthesised scalar as the arm of a nested ternary is that scalar (#9100)',
        <<'PL', <<'OUT');
my ($x, $y, $t, $u) = (0, 0, 1); my $s = 's'; my %h = (k => 'v'); my @a = (7, 8); my @e;
sub f { scalar(@_) . ":@_" } sub f2 { (8, 9) } sub f0 { () } sub inc { $_++ for @_ }
print "1 ", f($x ? 1 : ($y ? 2 : (3))), " ", $x ? 1 : ($y ? 2 : (0)), "|\n";
print "2 ", f($x ? 1 : ($t ? (2) : 3)), " ", f($x ? 1 : ($y ? 2 : ((3)))), " ", f($x ? 1 : (($y ? 2 : (3)))), " ", f($x ? 1 : ($y ? 2 : ($y ? 4 : (5)))), "\n";
print "3 ", f($t ? ($y ? 2 : ($s)) : 1), " ", f($t ? ($y ? 2 : ($h{k})) : 1), " ", f($t ? ($y ? 2 : ("<$s>")) : 1), " ", f($t ? ($y ? 2 : (-3)) : 1), "\n";
print "4 ", f($x || ($y ? 2 : (3))), " ", f($t && ($y ? 2 : (3))), " ", f($u // ($y ? 2 : (3))), " ", f($t ? (1, ($y ? 2 : (3)), 4) : 0), "\n";
my @p; push @p, $x ? 1 : ($y ? 2 : (3)); my $r = { a => $x ? 1 : ($y ? 2 : (4)) };
print "5 @p $$r{a} ", join("-", map { $x ? 1 : ($y ? 2 : ($_)) } 5, 6), " ", sprintf("%s", $x ? 1 : ($y ? 2 : (7))), " ", join("-", sort($x ? 1 : ($y ? 2 : (8)))), "\n";
eval { die $x ? 1 : ($y ? 2 : ("dead\n")) }; print "6 $@";
print "7 ", join(" ", f($x ? 1 : ($y ? 2 : (3, 4))), f($x ? 1 : ($y ? 2 : (@a))), f($x ? 1 : ($y ? 2 : ())), f($x ? 1 : ($y ? 2 : (@e))), f($x ? (1) : (f2())), f($x ? 1 : ($y ? 2 : (f2()))), f($x ? 1 : ($y ? 2 : (f0())))), "\n";
my ($m, $n) = (10, 20); inc($x ? $m : ($y ? $m : ($n))); $_ *= 2 for ($x ? $m : ($y ? $n : ($m))); print "8 $m $n\n";
PL
1 1:3 0|
2 1:2 1:3 1:3 1:5
3 1:s 1:v 1:<s> 1:-3
4 1:3 1:3 1:3 3:1 3 4
5 3 4 5-6 7 8
6 dead
7 2:3 4 2:7 8 0: 0: 2:8 9 2:8 9 0:
8 20 21
OUT
