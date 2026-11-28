#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# sprintf-invalid-01.t — invalid sprintf conversions.
#
# Perl leaves an unrecognised conversion (e.g. %C, %I, %Z, %vc) verbatim in the
# output and warns "Invalid conversion in sprintf"; it must NOT consume an
# argument, and a malformed spec suppresses the trailing "Redundant argument"
# warning.  (sprintf.t INVALID-marker cluster.)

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

plan tests => 15;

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

# The classic harness shape: collect warning markers and the verbatim output.
my $harness = <<'PL';
my $w;
local $SIG{__WARN__} = sub {
    if    ($_[0] =~ /^Invalid conversion/) { $w .= ' INVALID' }
    elsif ($_[0] =~ /^Redundant argument/) { $w .= ' REDUNDANT' }
    elsif ($_[0] =~ /^Missing argument/)   { $w .= ' MISSING' }
};
sub fmt { $w = undef; my $x = sprintf(shift, @_); $x .= $w if $w; $x }
PL

# Invalid uppercase letters are left verbatim + warn INVALID, no REDUNDANT.
test_cl('invalid %C verbatim + INVALID',
    $harness . q{print fmt('%C', ''), "\n";}, "%C INVALID\n");
test_cl('invalid %I verbatim + INVALID',
    $harness . q{print fmt('%I', ''), "\n";}, "%I INVALID\n");
test_cl('invalid %Z verbatim + INVALID',
    $harness . q{print fmt('%Z', ''), "\n";}, "%Z INVALID\n");
test_cl('invalid %S verbatim + INVALID',
    $harness . q{print fmt('%S', ''), "\n";}, "%S INVALID\n");

# Vector flag: only integer conversions valid; %vc is invalid and the arg
# pointer is restored so the following %d picks up the first arg.
test_cl('invalid %vc then %d (arg pointer restored)',
    $harness . q{print fmt('%vc,%d', 63, 64, 65), "\n";}, "%vc,63 INVALID\n");

# Malformed spec with embedded space stays verbatim.
test_cl('malformed "%6. 6s" verbatim + INVALID',
    $harness . q{print fmt('%6. 6s', ''), "\n";}, "%6. 6s INVALID\n");

# Valid conversions still behave: D/U/O synonyms, %X upper, normal %d.
test_cl('valid %D synonym for %ld', q{printf "%D\n", 0x7fffffff;}, "2147483647\n");
test_cl('valid %X upper hex',       q{printf "%X\n", 255;},        "FF\n");

# Normal Redundant warning still fires when there is NO invalid conversion.
test_cl('normal REDUNDANT still fires',
    $harness . q{print fmt('%d', 1, 2), "\n";}, "1 REDUNDANT\n");

# Integer overflow: a width/precision exceeding a C int (2**31-1) dies
# "Integer overflow in format string ..." instead of leaking an SBCL type
# error.  Covers literal precision, *-arg width, *-arg precision (even huge
# negative, which overflows before the "negative = omitted" rule).
sub like_cl {
    my ($name, $code, $re) = @_;
    like(run_cl($code), $re, $name);
}
like_cl('literal precision overflow dies Integer overflow',
    q{my $r = eval { sprintf "%.18446744073709551615a", 1.1 }; print $@;},
    qr/^Integer overflow in format string for sprintf /);
like_cl('*-arg width overflow dies Integer overflow',
    q{my $r = eval { sprintf "%*s", ~0, "abc" }; print $@;},
    qr/Integer overflow/);
like_cl('*-arg precision (huge negative) overflow dies Integer overflow',
    q{my $r = eval { sprintf "%.*s", -1-(~0>>1), "abc" }; print $@;},
    qr/Integer overflow/);
# A normal small width/precision must NOT trip the overflow guard.
test_cl('normal width/precision unaffected by overflow guard',
    q{printf "%5.2f|%*d|%.*f\n", 3.14159, 4, 7, 2, 3.14159;}, " 3.14|   7|3.14\n");

# ---- s543z, task #1475: two float edges (valid conversions, kept here with
# the rest of the sprintf rows).  (a) NEGATIVE ZERO keeps its sign through
# every float conversion (%f %e %g %E %G %a, width, zero pad, `+') while %d,
# %s and stringification print 0; an integer zero (`0 * -1') is +0.  (b) the
# `#' flag keeps the decimal point of %g's two forms at any precision.
# Probed perl 5.40.3.
test_cl('#1475 negative zero keeps its sign in the float conversions only',
    'my $z = -0.0; my $w = 0 * -1.5; my $i = 0 * -1;'
  . 'printf "%.1f|%f|%g|%.0g|%e|%.0e|%E|%G|%a|%d|%s|[%5.1f]|[%-6g]|%+g|%08.2f\n", ($z) x 15;'
  . 'printf "%.1f|%g|%s|%.1f|%+g\n", $w, $w, "" . $w, $i, $i;',
    "-0.0|-0.000000|-0|-0|-0.000000e+00|-0e+00|-0.000000E+00|-0|-0x0p+0|0|0|[ -0.0]|[-0    ]|-0|-0000.00\n"
  . "-0.0|-0|0|0.0|+0\n");

test_cl('#1475 the # flag keeps the decimal point of %g at precision 0 and when no fraction digit is left',
    'printf "%#.0g|%#.0e|%#g|%#g|%#.0f|%#.1g|%#g|%#.3g|%#x|%#o|%#G\n",'
  . ' 12345.6789, 12345.6789, 12345.6789, 233526.673484633, 3, 1, 100000, 1, 0, 0, 1e-5;',
    "1.e+04|1.e+04|12345.7|233527.|3.|1.|100000.|1.00|0|0|1.00000E-05\n");
