#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# my-decl-tail-01.t — task #314 families F-A1, F-B and F-A2: what may follow a
# declared name inside its own statement — `my VAR <non-'=' trailing>;`, its
# `our` twin `our NAMES <non-assignment trailing>;`, and the one thing that
# LOOKS like a trailing expression but is not: an attribute list.
#
#   my @raw, @upgraded, @utf8;
#
# Perl declares ONLY the first variable here.  The rest of the statement is an
# ordinary expression in void context whose first operand happens to be the
# fresh lvalue, so `@upgraded` and `@utf8` are PACKAGE variables (perl warns
# "Parenthesize" but compiles it, and opbasic/*.t files run without strict, so
# real code does this).  PCL handled the SCALAR spelling since s3xx and refused
# the CONTAINER one with `Parser2 TODO: unsupported declaration` — one
# predicate too narrow.  That refusal was the whole of opbasic/cmp.t: 12078
# assertions, 96% of the E4.1 flip's cost on the companion suite.
#
# The second half of the family is what the statement DECLARES, as seen by the
# capture analysis: while `_collect_lexical_names` answered "every symbol in
# the statement" (its unknown-shape fallback), a later named sub reading one of
# the TAIL names refused with "file lexical 'x' captured by sub f" — for a name
# that is a package global.  Both consumers now ask ONE predicate,
# `_lead_decl_with_expr_tail` (CLAUDE.md 11).
#
# Every expectation below is the live `perl` answer (probed s393).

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

plan tests => 17;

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

# ── the shape opbasic/cmp.t opens with ──────────────────────────────────────
test_cl('array comma-list my: first is lexical, the rest are package vars',
    q{my @raw, @upgraded, @utf8;
push @raw, "r"; push @upgraded, "u"; push @utf8, "8";
print scalar(@raw), scalar(@upgraded), scalar(@utf8), "\n";
print "$raw[0]$upgraded[0]$utf8[0]\n";},
    "111\nru8\n");

test_cl('hash comma-list my',
    q{my %h, %g; $h{a}=1; $g{b}=2;
print scalar(keys %h), scalar(keys %g), "\n";},
    "11\n");

test_cl('mixed sigils in one comma-list my',
    q{my @a, $b, %c; push @a,7; $b=8; $c{k}=9; print "$a[0]$b$c{k}\n";},
    "789\n");

# The trailing operator does not have to be a comma — any non-'=' operator
# leaves the first name declared and the rest an expression.
test_cl('container with a non-comma trailing operator',
    q{my @a . "x"; push @a, 5; print scalar(@a), "\n";},
    "1\n");

# ── the tail names really are GLOBALS, not lexicals ─────────────────────────
# A named sub is hoisted OUTSIDE the file's lets, so if the collector had
# called @up a file lexical this would refuse to compile at all.
test_cl('a tail name read by a named sub is a package global, not a capture',
    q{my @raw, @up; push @up, "g"; sub g2 { return $up[0] } print g2(), "\n";},
    "g\n");

test_cl('same, scalar spelling (the pre-existing half of the bug)',
    q{my $a1, $b1; $b1 = "g"; sub g3 { return $b1 } print g3(), "\n";},
    "g\n");

# ── scoping of the one name that IS declared ────────────────────────────────
test_cl('the declared container is block-scoped like any other my',
    q{my @a; push @a,1;
{ my @a, @b; push @a,2; push @b,3; print scalar(@a), scalar(@b), "\n"; }
print scalar(@a), "\n";},
    "11\n1\n");

test_cl('inside a sub body',
    q{sub f { my @x, @y; push @x,1; push @y,2; return scalar(@x).scalar(@y) }
print f(), "\n";},
    "11\n");

test_cl('a fresh container per loop iteration',
    q{for my $i (1..2) { my @a, @b; push @a,$i; print scalar(@a); } print "\n";},
    "11\n");

# ── the `our` twin of the same shape (#314 family F-B, s395) ────────────────
# `our NAMES <tail>` is the same statement: declare the package cell(s), then
# evaluate `NAMES <tail>` as an ordinary expression.  It was refused with
# `Parser2 TODO: unsupported our declaration` because the gate demanded an
# ASSIGNMENT operator after the name — which made op/inccode.t (89 rows) and
# op/repeat.t (50) whole TRANSPILE-FAIL files over one tied `FETCH`.
test_cl('`our $count++` declares the cell and increments it',
    q{package Foo;
sub bump { our $count++; return $count }
package main;
print Foo::bump(), Foo::bump(), $Foo::count, "\n";},
    "122\n");

test_cl('a non-assignment tail still runs its side effects',
    q{sub side { print "S"; return 1 }
our $x, side();
$x = 4;
print "$x\n";},
    "S4\n");

test_cl('container `our @a, @b;` declares both as package arrays',
    q{our @a, @b;
push @a, 1; push @b, 2, 3;
print scalar(@a), scalar(@b), "$a[0]$b[1]\n";},
    "1213\n");

# ── an ATTRIBUTE is not a tail (#314 family F-A2, s395) ─────────────────────
# PPI spells `my $x : shared = 1` as Symbol, Operator(':'), Word — so the ':'
# read as "a non-'=' operator after the name" and the statement lowered as a
# bare `my $x` plus the void expression `$x : shared = 1`.  perl prints 1;
# PCL printed EMPTY.  The attributes are stripped before any decl matcher runs
# now, so the declaration is an ordinary initialised one again.
# (Probed against perl with MODIFY_*_ATTRIBUTES stubs installed, which is what
# makes these declarations legal perl at all.)
test_cl('an attributed scalar declaration still initialises',
    q{BEGIN { *MODIFY_SCALAR_ATTRIBUTES = sub { return } }
my $x : shared = 1;
print "$x\n";},
    "1\n");

test_cl('the op/attrs.t opening statement: attributed list declaration',
    q{BEGIN { *MODIFY_SCALAR_ATTRIBUTES = sub { return };
         *MODIFY_ARRAY_ATTRIBUTES  = sub { return };
         *MODIFY_HASH_ATTRIBUTES   = sub { return } }
my ($cows, @go, %bong) : teapots = qw[ jibber jabber joo ];
print "$cows/@go/", scalar(keys %bong), "\n";},
    "jibber/jabber joo/0\n");

# ── a CAPTURED lead name (#5505, s543ab) ────────────────────────────────────
# `my $count, $other;` in a block whose named sub uses `$count` refused the
# WHOLE FILE ("lexical 'count' possibly captured by nested sub bump"; at file
# level "file lexical 'fl' captured by sub rfl") while `my $count;` alone
# compiles: the `my-lead` lowering binds VAR in a `let` around the void tail,
# and no promotion was offered the declaration.  The statement is now split
# into `my VAR; TAIL;` before every name pass (Parser2::_split_my_comma_tail),
# which also makes the list spelling `my ($p, $q), $z` and `state $s, $t`
# compile (both refused as unsupported shapes).  Perl-probed (Rosetta 0306's
# shape in neutral names).  INVERSE: base 25acbf98 refused the file.
test_cl('#5505: a `my VAR, TAIL` whose VAR a named sub captures is `my VAR; TAIL`',
    q{no warnings; use feature 'state';
{ my $count, $other; sub bump { $count++; return $count } }
print bump(), bump(), "\n";
my $fl, $pkg1; sub rfl { ++$fl } rfl(); print rfl(), " [", defined $pkg1 ? $pkg1 : "u", "]\n";
sub insub { my $c, $p2; my sub inc { ++$c } inc(); inc() } print insub(), insub(), "\n";
{ my $a1, my $b1; sub ab { ++$a1 . ":" . ++$b1 } } print ab(), " ", ab(), "\n";
{ my ($p4, $q4), $z4 = 3; sub pq { ++$p4 } } print pq(), pq(), " $main::z4\n";
{ my @raw, @up; sub addr { push @raw, @_; scalar @raw } } print addr(1), addr(2), "\n";
sub st8 { state $s8, $t8; ++$s8 } print st8(), st8(), "\n";},
    "12\n2 [u]\n22\n1:1 2:2\n12 3\n12\n12\n");

# ── A PHASE BLOCK's declaration with a low-precedence tail (#6992, s553f) ───
# `my ($t) = "is_Str" =~ /^is_(.+)/ or next;` in a BEGIN / END / INIT / CHECK
# block took the tail INTO the initializer: the right side ran in scalar context
# (1 for the capture) and `my $z = 0 or $y = 4` stored the tail's value.  One
# scalar or an `our` list; the statement is one expression now, as outside a
# phase block.  Perl-probed.
test_cl('#6992: `my (LIST) = EXPR or TAIL` in a phase block: list context, the tail outside the assignment',
    q{BEGIN { for my $s (qw(is_A x is_B)) { my ($t) = $s =~ /^is_(.+)/ or next; print "$t " } print "\n" }
BEGIN { my ($k) = (5, 6) or die; our ($o) = (7, 8) or die; our ($p, $q) = (3, 4) or die; print "$k $o $p $q\n" }
BEGIN { my $z = 0 or my $y = 4; our $w = 0 or $y = 5; my ($n) = (5, 6) and print "and "; my ($d) = (5, 6) || 9; print "$z $y $w $n $d\n" }
BEGIN { my (undef, $x) = (1, 2) or die; my ($r) = [1, 2]; my $c = my @l = (4, 5); print "$x @$r $c @l\n" }
{ package Foo; BEGIN { our ($v) = (3, 4) or die; our $w = 5; print "$v $Foo::v $Foo::w\n" } }
CHECK { my ($k) = (5, 6) or die; print "C$k\n" } INIT { my ($k) = (5, 6) or die; print "I$k\n" }
use constant X => do { my ($t) = "ab" =~ /(a)/ or die; $t }; print X, "\n";
eval 'BEGIN { my ($t) = "ab" =~ /(b)/ or die; print "$t\n" } 1' or print $@;
END { my ($k) = (5, 6) or die; print "E$k\n" }},
    "A B \n5 7 3 4\nand 0 5 0 5 6\n2 1 2 2 4 5\n3 3 5\nC5\nI5\na\nb\nE5\n");

# ── INVERSE guard: the ordinary declarations must not have moved ────────────
test_cl('plain `my @a = (…)` and bare `my @a;` are untouched',
    q{my @a = (1,2,3); my @b; push @b, 9;
print scalar(@a), scalar(@b), "\n";},
    "31\n");
