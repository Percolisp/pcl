#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# hexfloat-01.t — hex/binary/octal float literals (Pl/Parser.pm: _decimal_hex_floats
# on the tokens, _preprocess_source for the two PPI splits) must convert NUMERIC literals while leaving identical-looking
# text inside quoted strings untouched.
#
# Regression (session 216): '0x1p+0' as a single-quoted string was being rewritten
# to '1' because the float-literal substitution ran over the whole source, including
# string contents. This corrupted the entire sprintf2.t hex-float test data table.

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

plan tests => 8;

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

# single-quoted hex-float-looking text stays literal
test_cl('single-quoted 0x1p+0 stays literal',
    q{my $s = '0x1p+0'; print "$s\n";},
    "0x1p+0\n");

# double-quoted too
test_cl('double-quoted 0x1p+0 stays literal',
    q{my $s = "0x1p+0"; print "$s\n";},
    "0x1p+0\n");

# inside a list (the sprintf2.t data-table shape)
test_cl('hex-float string in a list element',
    q{my @a = ('%a', '1', '0x1p+0'); print "$a[2]\n";},
    "0x1p+0\n");

# binary- and octal-float-looking strings stay literal too
test_cl('binary-float string stays literal',
    q{my $s = '0b10p-2'; print "$s\n";},
    "0b10p-2\n");

# a REAL hex-float numeric literal is still converted to its decimal value
test_cl('real hex-float literal 0x1.8p+1 == 3',
    q{my $x = 0x1.8p+1; print "$x\n";},
    "3\n");

# sprintf %a of an actual number still produces the hex float
test_cl('sprintf %a still works',
    q{printf "%a\n", 1;},
    "0x1p+0\n");

# #9083: every spelling the compiler changes is a TOKEN of code: the same words
# in text, a comment or a here-doc behind an apostrophe stay as written.
test_cl('numbers, types, CORE:: declarators and old package names in code and in text',
    <<'PL', <<'OUT');
# the sub doesn't count, nor John's for my Dog $x
package Dog; package main; our $n = ''; sub get { $n }
print 0x1p3, ' ', 0x1.8p-1, ' ', 0x.8p0, ' ', -0xa_bp+1_2, ' ', 0b1.1p0, ' ', 010.1p0, "\n";
for my Dog $x (1, 2) { $n .= $x } foreach our Dog $y (3) { $n .= $y } for CORE::my $v (4, 5) { $n .= $v }
CORE::my $z = 6; { CORE::local $n = "$n$z"; print get(), "\n"; } $CORE::my = 7; CORE::our @o = ($CORE::my); print "$n@o\n";
sub a'b'c { 8 } sub 'H'_x { 9 } sub x'y { 10 } print a::b::c(), H::_x(), x::y(), "\n";
print <<E1, qq{the sub doesn't exist, for my Dog \$x 0x1p3 CORE::my \$x\n}, "sub don't" =~ /sub don't/ ? 1 : 0, "\n";
sub John's 0x1p3 CORE::my \$x, for my Dog \$x
E1
PL
8 0.75 0.5 -700416 1.5 8.125
123456
123457
8910
sub John's 0x1p3 CORE::my $x, for my Dog $x
the sub doesn't exist, for my Dog $x 0x1p3 CORE::my $x
1
OUT

# #9083: the digits inside a hex float are no octal (`00p0`, `010p1`) and no
# binary (`0b1p0`) float of their own; beside one, those two still are.
test_cl('an octal or binary float inside a hex float is part of it',
    <<'PL', <<'OUT');
print join(' ', 0x0.00p0, 0x1.00p0, 0x2.00p0, 0x1.00p1, 0x1.010p4, 0x1.p0, 0x.00p0), "\n";
print join(' ', 0x0b1p0, 0x0b1.8p0, 0X0B1P1, 0x1.0b1p12, 0x0b1.p0), "\n";
print join(' ', 010.1p0, 0b1.1p0, 0x10 .010p0, 0x1.00p1 + 010p1), "\n";
PL
0 1 2 2 16.0625 1 0
177 177.5 354 4273 177
8.125 1.5 168 18
OUT
