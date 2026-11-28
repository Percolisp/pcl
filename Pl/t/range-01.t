#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# range-01.t - Tests for range operator edge cases from range.t failures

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

plan tests => 20;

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
    my $got = run_cl($code);
    is($got, $expected, $name);
}

# ── range.t test 34: non-alphanumeric start → just return start ───────────
# "*x" contains "*" so magical increment doesn't apply → return ("*x")

test_cl('"*x".."az" → just "*x" (non-magical start)',
    'print join(":", "*x".."az"), "\n";',
    "*x\n");

# ── Tests 44-48: undef/empty strings with "B" ────────────────────────────
# Perl: undef treated as "" for magical (non-numeric) ranges

test_cl('"" .. "B" → ("") — empty start in string range',
    'my @r = map { "[$_]" } ("".."B");
     print join(":", @r), "\n";',
    "[]\n");

test_cl('undef .. "B" → ("") — undef as "" for string range',
    'my @r = map { "[$_]" } (undef.."B");
     print join(":", @r), "\n";',
    "[]\n");

test_cl('"B" .. "" → () — empty end stops range',
    'my @r = map { "[$_]" } ("B".."");
     print scalar(@r), "\n";',
    "0\n");

test_cl('"B" .. undef → () — undef end stops range',
    'my @r = map { "[$_]" } ("B"..undef);
     print scalar(@r), "\n";',
    "0\n");

test_cl('undef .. undef → ("") — both undef',
    'my @r = map { "[$_]" } (undef..undef);
     print join(":", @r), "\n";',
    "[]\n");

# ── Tests 53-57: same but with foreach loops ────────────────────────────

test_cl('foreach undef.."B" → ("")',
    'my @foo; push @foo, $_ for undef.."B";
     my @r = map { "[$_]" } @foo;
     print join(":", @r), "\n";',
    "[]\n");

test_cl('foreach "".."B" → ("")',
    'my @foo; push @foo, $_ for "".."B";
     my @r = map { "[$_]" } @foo;
     print join(":", @r), "\n";',
    "[]\n");

test_cl('foreach "B"..undef → ()',
    'my @foo; push @foo, $_ for "B"..undef;
     print scalar(@foo), "\n";',
    "0\n");

test_cl('foreach "B".."" → ()',
    'my @foo; push @foo, $_ for "B".."";
     print scalar(@foo), "\n";',
    "0\n");

test_cl('foreach undef..undef → ("")',
    'my @foo; push @foo, $_ for undef..undef;
     my @r = map { "[$_]" } @foo;
     print join(":", @r), "\n";',
    "[]\n");

# ── Regression: normal string ranges still work ─────────────────────────

test_cl('"ax".."az" still works',
    'print join(":", "ax".."az"), "\n";',
    "ax:ay:az\n");

# ── A TIED OPERAND IS FETCHED ONCE (task #1430, s473h) ─────────────────────
# perl's pp_flop reads both operands once and only then decides numeric vs
# string.  PCL's segment fill (`@a = A .. B`, task #1204) classified the range,
# then called `p-..` for the STRING arm, which classified AGAIN — and
# classification UNBOXES, which for a tied scalar is a FETCH.  The numeric arm
# never had the bug because it never called back into `p-..`.
# perl's own t/op/tie_fetch_count.t rows 71-72 are exactly this.

my $TIE = q{my $count = 0;
sub TIESCALAR { my $pack = shift; bless [@_], $pack }
sub FETCH { $count++; @{$_[0]} == 1 ? ${$_[0]}[0] : shift @{$_[0]} }
sub STORE { unshift @{$_[0]}, $_[1] }
my @dummy;
};

test_cl('#1430 $tied .. "a" FETCHes once (the string range)',
    $TIE . q{tie my $v => 'main', "z";
             @dummy = $v .. "a"; print "$count\n";},
    "1\n");

test_cl('#1430 "a" .. $tied FETCHes once (the string range)',
    $TIE . q{tie my $v => 'main', "z";
             @dummy = "a" .. $v; print "$count\n";},
    "1\n");

test_cl('#1430 the NUMERIC spellings still FETCH once',
    $TIE . q{tie my $n => 'main', 3;
             @dummy = $n .. 1; my $a = $count; $count = 0;
             @dummy = 1 .. $n; print "$a $count\n";},
    "1 1\n");

test_cl('#1430 `my @out = $tied .. "c"` FETCHes once too',
    $TIE . q{tie my $v => 'main', "a";
             my @out = ($v .. "c"); print "$count @out\n";},
    "1 a b c\n");

# The flip-flop (scalar-context `..`) must not change: it reads its operand
# once per evaluation, and the shipped fix touches only the LIST range's
# string arm.
test_cl('#1430 the scalar-context flip-flop is unchanged',
    'my @lines = ("start","a","b","end","c"); my @sel;'
  . 'for (@lines) { push @sel, $_ if /start/ .. /end/ }'
  . 'print "@sel\n";',
    "start a b end\n");

# …and every string-range shape still builds the same list.
test_cl('#1430 string ranges are unchanged by the split',
    'print join(",", "az".."bb"), "|", join(",", "A".."C"), "|",'
  . '      scalar(my @z = ("e".."a")), "|", join(",", "-x".."-z"), "\n";',
    "az,ba,bb|A,B,C|22|-x\n");

# #5517 (s543aa): a foreach over EXACTLY ONE RANGE counts -- perl never builds
# the list, whatever the endpoints are spelled as and in both forms.  PCL
# counted only the block form over a literal or variable end; the statement
# MODIFIER (`... for 1 .. BIG`) and a `use constant` end built the whole list
# and, past 1e8 elements, died "Out of memory during list extend" with a raw
# Lisp backtrace (the `for 1 .. Inf` + `last` idiom).  The counting choice is
# made where both forms pass, the foreach macro's expander, on the shape of
# its list.  A range that IS materialized and too large dies perl-shaped (a
# trappable `panic: memory wrap at FILE line N.`; it was a bare CL error with
# no location).  Probed vs perl 5.40.3 (scratch/s543aa/probes/m7);
# INVERSE: the first row fails on 9b762281, the second (the breaking shapes:
# a string range, a mixed list, reverse, float / empty ends, a label, $_
# written in the body) passes on both.
test_cl('#5517 a foreach over one range counts in every form and end spelling',
    'use constant BIG => 1e10; my $n = 5e9; my @o;'
  . ' do { last if $_ > 2; push @o, $_ } for 1 .. 1e10; do { last if $_ > 4; push @o, $_ } for 3 .. $n;'
  . ' do { last if $_ > 6; push @o, $_ } for (5 .. BIG); for my $i (7 .. BIG) { last if $i > 8; push @o, $i }'
  . ' for (9 .. BIG) { last if $_ > 9; push @o, $_ } print "@o\n";'
  . ' my $m = ~0 >> 1; eval { my @r = 1 .. ($m - 1) };'
  . ' print $@ =~ /\Apanic: memory wrap at \S+ line \d+\.\n\z/ ? "refused\n" : "other: $@";',
    "1 2 3 4 5 6 7 8 9\nrefused\n");
test_cl('#5517 string, mixed, reversed and edge ranges are unchanged',
    'my @s; push @s, $_ for "08" .. "11"; push @s, $_ for "a" .. "c"; push @s, $_ for (1 .. 2, 7);'
  . ' push @s, $_ for reverse 1 .. 3; push @s, $_ for 1.7 .. 2.9; push @s, $_ for 5 .. 2;'
  . ' O: for my $i (1 .. 2) { for (1 .. 3) { next O if $_ == 2; push @s, "$i$_" } }'
  . ' for (1 .. 2) { $_ *= 10; push @s, $_ } print "@s\n";',
    "08 09 10 11 a b c 1 2 7 3 2 1 1 2 11 21 10 20\n");
