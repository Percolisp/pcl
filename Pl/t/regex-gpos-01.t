#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# regex-gpos-01.t — the \G anchor (match at the current pos()).
#
# cl-ppcre has no \G.  When every match must begin with it, the m// compile puts
# :pcl-scan-start in front of the pattern (%pcl-mark-tree): the scanner tries the
# position it is started at -- pos() -- and no other (#6787), so the match anchors
# at the previous endpoint and stops at the first gap, instead of skipping ahead
# the way a plain /g would.  This is what tokenizer-style loops
# (Text::Balanced, parser combinators) rely on.
# See do-regex-match and "THE \G ANCHOR" in cl/pcl-runtime.lisp.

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

plan tests => 10;

sub run_cl {
    my ($code, $lisp_before, $lisp_after) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $lisp_before // "", $cl_code, $lisp_after // "";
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

# Scalar /g loop with \G: tokenize alternating non-digits/digits.
test_cl('\G in a scalar while /g loop walks contiguous tokens',
    'my $s = "abc123def456"; my @n;'
  . 'while ($s =~ /\G(\D*)(\d+)/g) { push @n, $2; }'
  . 'print "@n\n";',
    "123 456\n");

# \G ANCHORS: it must stop at the first gap, not skip ahead like plain /g.
test_cl('\G stops at the first gap (does not skip ahead)',
    'my $s = "12 34xx56"; my @g;'
  . 'while ($s =~ /\G(\d+)\s*/g) { push @g, $1; }'
  . 'print "@g\n";',
    "12 34\n");

# Contrast: plain /g (no \G) DOES skip the gap.
test_cl('plain /g (no \G) skips the gap',
    'my $s = "12 34xx56"; my @g;'
  . 'while ($s =~ /(\d+)/g) { push @g, $1; }'
  . 'print "@g\n";',
    "12 34 56\n");

# \G in list context: all contiguous matches at once.
test_cl('\G /g in list context returns the contiguous run',
    'my $t = "1,2,3,4"; my @all = ($t =~ /\G(\d+),?/g);'
  . 'print "@all\n";',
    "1 2 3 4\n");

# List context stops at a gap too.
test_cl('\G list context stops at the first non-matching position',
    'my $t = "1,2,X,4"; my @all = ($t =~ /\G(\d+),?/g);'
  . 'print "@all\n";',
    "1 2\n");

# Non-leading \G via an interpolated qr// (Text::Balanced shape).
test_cl('\G embedded in an interpolated qr// anchors correctly',
    'my $re = qr/\G(\w)/; my $t = "abc"; my @c;'
  . 'while ($t =~ /$re/g) { push @c, $1; }'
  . 'print "@c\n";',
    "a b c\n");

# Two-field key=value tokenizer — the canonical \G use case.
test_cl('\G key=value tokenizer captures both fields per step',
    'my $code = "foo=42;bar=7;"; my @t;'
  . 'while ($code =~ /\G(\w+)=(\d+);/g) { push @t, "$1:$2"; }'
  . 'print "@t\n";',
    "foo:42 bar:7\n");

# #6787: a leading \G tries ONE position.  The mechanism: \X in the pattern asks
# %p-gcb-cluster-end once per start position tried, so a miss at pos() on a
# 5,000-character string is one call for each of the three ways an m// runs
# (scalar //gc, list //gc, no /g); it was one per later position.  The pattern's
# constant suffix is not searched for ahead either (the /G miss that has one).
like(run_cl('my $s = "a" x 5000; pos($s) = 2; my $n = 0;'
          . '$n++ if $s =~ /\G\Xb/gc; my @l = $s =~ /\G\X[b]/gc; $n++ if $s =~ /\G\X[c]/;'
          . 'print "n=$n l=", scalar(@l), " pos=", pos($s), "\n";',
            "(defvar cl-user::*tried* 0)\n(sb-int:encapsulate 'pcl::%p-gcb-cluster-end 'count"
          . " (lambda (f &rest a) (incf cl-user::*tried*) (apply f a)))\n",
            "\n(format t \"~&tried=~D~%\" cl-user::*tried*)\n"),
     qr/^n=0 l=0 pos=2\ntried=3$/m, '#6787: a \G miss tries pos() and no later position');

# The perlop lexer, timed in one run against perl: linear, where every failing
# branch used to walk the rest of the string (10,000 tokens: 7 s).
{
    my $code = 'my $s = join(",", 1 .. 10000) . ";"; my $c = 0; my $t0 = times;'
      . 'while (1) { if ($s =~ /\G([a-z]+)/gc) { $c-- } elsif ($s =~ /\G(\d+)/gc) { $c += $1 }'
      . ' elsif ($s =~ /\G,/gc) { $c++ } else { last } }'
      . 'printf "%d %d %.3f\n", $c, pos($s), times() - $t0;';
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my ($pv, $pt) = `$^X $file` =~ /^(\d+ \d+) (\S+)$/;
    my ($cv, $ct) = run_cl($code) =~ /^(\d+ \d+) (\S+)$/m;
    ok(defined $cv && $cv eq $pv && $ct <= 8 * $pt + 0.5,
       '#6787: a /gc lexer with a failing branch is linear')
      or diag("perl $pv in $pt s, PCL " . ($cv // 'nothing') . " in " . ($ct // '?') . " s");
}

# The anchored list match runs the one //g list arm: a group that took no part
# is undef in its place (it was dropped from a list assignment and a count).
test_cl('a \G list match keeps an unmatched group in its place',
    'my $s = "aba"; my ($a, $b, $c, $d) = $s =~ /\G(?:(a)|(b))/g;'
  . 'print join("|", map { $_ // "u" } $a, $b, $c, $d), " ", scalar(() = $s =~ /\G(?:(a)|(b))/g), "\n";',
    "a|u|u|b 6\n");
