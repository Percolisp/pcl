#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# vec-01.t - Tests for vec() builtin and lvalue assignment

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

# ── Reading vec (should already work) ──────────────────────────────────────

test_cl("vec read: bit 0 of undef is 0",
    'my $foo; print vec($foo, 0, 1), "\n";',
    "0\n");

test_cl("vec read: 8-bit from string",
    'my $s = "A"; print vec($s, 0, 8), "\n";',
    "65\n");

test_cl("vec read: beyond string is 0",
    'my $s = "A"; print vec($s, 10, 8), "\n";',
    "0\n");

# ── Writing vec (lvalue assignment) ────────────────────────────────────────

test_cl("vec lvalue: set 8-bit value",
    'my $s; vec($s, 0, 8) = 0x41; print $s, "\n";',
    "A\n");

test_cl("vec lvalue: set second 8-bit",
    'my $s = "AB"; vec($s, 1, 8) = 0x43; print $s, "\n";',
    "AC\n");

test_cl("vec lvalue: set 1-bit (bit 0)",
    'my $foo; vec($foo, 0, 1) = 1; print vec($foo, 0, 1), "\n";',
    "1\n");

test_cl("vec lvalue: bit 20 roundtrip",
    'my $foo; vec($foo, 20, 1) = 1; print vec($foo, 20, 1), "\n";',
    "1\n");

test_cl("vec lvalue: length after setting bit 20",
    'my $foo; vec($foo, 20, 1) = 1; print length($foo), "\n";',
    "3\n");

test_cl("vec lvalue: 8-bit extend",
    'my $foo; vec($foo, 0, 1) = 1; vec($foo, 1, 8) = 0xf1;
     print vec($foo, 1, 8), "\n";',
    "241\n");

test_cl("vec lvalue: 2-nibble read back",
    'my $foo; vec($foo, 0, 1) = 1; vec($foo, 1, 8) = 0xf1;
     print vec($foo, 2, 4), "\n";',
    "1\n");

test_cl("vec lvalue: high nibble read back",
    'my $foo; vec($foo, 0, 1) = 1; vec($foo, 1, 8) = 0xf1;
     print vec($foo, 3, 4), "\n";',
    "15\n");

test_cl("vec lvalue: 32-bit write and read",
    'my $Vec; vec($Vec, 0, 32) = 0xbaddacab;
     print vec($Vec, 0, 32), "\n";',
    "3135089835\n");

# ── Error handling ──────────────────────────────────────────────────────────

test_cl("vec error: illegal bits=3",
    'my $foo = "x"; my $x = eval { vec $foo, 0, 3 };
     print $@ =~ /Illegal number of bits/ ? "ok" : "fail:$@", "\n";',
    "ok\n");

test_cl("vec error: illegal bits=0",
    'my $foo = "x"; my $x = eval { vec $foo, 0, 0 };
     print $@ =~ /Illegal number of bits/ ? "ok" : "fail:$@", "\n";',
    "ok\n");

test_cl("vec error: illegal bits=-13",
    'my $foo = "x"; my $x = eval { vec $foo, 0, -13 };
     print $@ =~ /Illegal number of bits/ ? "ok" : "fail:$@", "\n";',
    "ok\n");

test_cl("vec error: negative offset lvalue",
    'my $foo = "x"; my $x = eval { vec($foo, -1, 4) = 2 };
     print $@ =~ /Negative offset/ ? "ok" : "fail:$@", "\n";',
    "ok\n");

test_cl("vec: beyond end returns 0",
    'my $foo = "x"; print vec($foo, 7, 8) == 0 ? "ok" : "fail", "\n";',
    "ok\n");

# s543z, task #5516: the VALUE of an update of a vec lvalue is the FIELD as
# stored (perl answers the lvalue read back), not the untruncated number.
# Probed perl 5.40.3 (the 64-bit width is left out: perl's NV saturation at
# 2**64 is docs/not-supported.md ns-integers-unbounded).
test_cl("vec update value: ++ / -- / = / OP= answer the stored field, every width (#5516)",
    'no warnings; my @o;
     for my $bits (1, 2, 4, 8, 16, 32) {
       my $max = 2 ** $bits - 1;
       my $s = ""; vec($s, 0, $bits) = $max; my $pre = ++vec($s, 0, $bits);
       my $t = ""; my $asg = (vec($t, 1, $bits) = $max + 2);
       my $u = ""; vec($u, 0, $bits) = $max; my $plus = (vec($u, 0, $bits) += 3);
       my $v = ""; my $dec = --vec($v, 0, $bits);
       push @o, "$pre $asg $plus $dec";
     }
     my $x = "\x80"; my $sh = (vec($x, 0, 8) <<= 1);
     my $y = "\xff"; my $post = vec($y, 0, 8)++;
     my $r = ""; my $str = (vec($r, 0, 8) = "300");
     print join("|", @o), " $sh $post ", vec($y, 0, 8), " $str\n";',
    "0 1 0 1|0 1 2 3|0 1 2 15|0 1 2 255|0 1 2 65535|0 1 2 4294967295 0 255 0 44\n");

test_cl("vec update value: a byte counter carries into the next byte (#5516, the loop never ended)",
    'my $mask = ""; my $n = 0;
     COUNT: { $n++; last COUNT if $n > 70000; for my $i (0 .. 1) { ++vec($mask, $i, 8) and redo COUNT } }
     print "$n ", join(",", map { vec($mask, $_, 8) } 0 .. 1), "\n";',
    "65536 0,0\n");

test_cl("substr update value: = / .= / += answer the new text, not the replaced one (s543z)",
    'my $p = "hello"; my $a = (substr($p, 0, 2) = "XYZ");
     my $q = "hello"; my $b = (substr($q, 1, 2) .= "Z");
     my $r = "a5cde"; my $c = (substr($r, 1, 1) += 3);
     my $s = "hello"; my $d = (substr($s, 0) = "W");
     my $t = "hello"; my $e = substr($t, 0, 2, "Q");
     print "$a $p|$b $q|$c $r|$d $s|$e $t\n";',
    "XYZ XYZllo|elZ helZlo|8 a8cde|W W|he Qllo\n");
