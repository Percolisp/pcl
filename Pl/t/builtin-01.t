#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# builtin-01.t -- the `builtin::` namespace as perl 5.40.3 has it (s543z,
# task #5502): every function perl's `builtin` exports is defined, the import
# of a name perl does not export DIES at the `use` (the old import skipped a
# name the runtime lacked, so `use builtin 'indexed'` imported nothing and the
# first call died far from the cause), the version bundle `:5.40` and its
# `use v5.40` spelling import perl's thirteen names.
#
# THE EXPECTATIONS ARE PROBED TEXT (perl 5.40.3), not a live perl oracle: CI's
# perl is 5.38, which has no builtin::inf / nan / load_module and refuses the
# `:5.40` bundle (COMMON.md, the s509 rule).  No row reads the environment.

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

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    return $output;
}

sub probed {
    my ($code, $want, $desc) = @_;
    is(run_cl($code), $want, $desc);
}

probed('no warnings;
use builtin qw(indexed);
my @p = indexed("x", "y"); print "@p\n";
my $n = indexed("a", "b", "c"); print "$n\n";
my @a = qw(u v);
foreach my ($i, $v) (indexed @a) { print "$i=$v\n" }
my @src = (10, 20); $_ = 0 for indexed @src; print "@src\n";
print join(",", builtin::indexed("p", "q")), "\n";
',
  "0 x 1 y\n6\n0=u\n1=v\n10 20\n0,p,1,q\n",
  '#5502: indexed -- index/value pairs, the count in scalar context, copies (not aliases), the n-ary foreach');

probed('no warnings;
my $i = builtin::inf; my $n = builtin::nan;
print "$i ", -$i, " ", ($n == $n ? "eq" : "ne"), " $n\n";
print builtin::is_tainted("x") ? 1 : 0, "\n";
print builtin::load_module("List::Util"), " ", (defined &List::Util::max ? 1 : 0), "\n";
print join("|", map { builtin::trim($_) } ("\x0b y \x0b", "\x{2003}z\x{a0}", "\x{85}w\x{85}", "  ", " a b ")), "|\n";
print join(",", map { builtin::ceil($_) } (1.2, -1.2, 7, 9**9**9, 1e300)), "\n";
print join(",", map { builtin::floor($_) } (1.8, -1.2, 7, -9**9**9, -1e300, 9**9**9 / 9**9**9)), "\n";
',
  "Inf -Inf ne NaN\n0\nList::Util 1\ny|z|w||a b|\n2,-1,7,Inf,1e+300\n1,-2,7,-Inf,-1e+300,NaN\n",
  '#5502: inf nan is_tainted load_module; trim strips Unicode white space; ceil / floor keep Inf, NaN and a huge NV');

probed('print eval q{use builtin "no_such_name"; 1} ? "ok\n" : $@ =~ /^\x27no_such_name\x27 is not recognised as a builtin function/ ? "unknown\n" : "other: $@";
print eval q{use builtin "openhandle"; 1} ? "ok\n" : $@ =~ /^\x27openhandle\x27 is not recognised as a builtin function/ ? "pcl-own\n" : "other: $@";
print eval q{use builtin ":5.38"; 1} ? "ok\n" : $@ =~ /^Builtin version bundle ":5.38" is not supported by Perl 5.40.3/ ? "old\n" : "other: $@";
print eval q{use builtin ":5.040"; 1} ? "ok\n" : $@ =~ /^Invalid version bundle ":5.040"/ ? "invalid\n" : "other: $@";
print eval q{use builtin ":5.39", "trim"; 1} ? "ok\n" : "other: $@";
',
  "unknown\npcl-own\nold\ninvalid\nok\n",
  '#5502: an import perl refuses dies at the use, trappably -- a name perl lacks (also PCL\'s own primitives), an old or malformed bundle');

{
  my $out = run_cl('print "before\n";
use builtin "indexd";
print "after\n";
');
  ok($out =~ /'indexd' is not recognised as a builtin function/ && $out !~ /before|after/,
     '#5502: a misspelt builtin import dies at COMPILE time, before the first statement runs (was: imported nothing)')
    or diag($out);
}

probed('no warnings;
use builtin ":5.40";
my @x = (1, true, false);
print scalar(@x), " ", (builtin::is_bool($x[1]) ? 1 : 0), " ", trim(" t "), " ", (true + 1), " ", join(",", indexed("a")), " ", ceil(1.5), "\n";
',
  "3 1 t 2 0,a 2\n",
  '#5502: the :5.40 bundle imports its names, true / false as () TERMS');

probed('use v5.40;
no warnings;
print trim(" c "), "|", (true ? "T" : "F"), "|", floor(1.5), "|", reftype([]), "|", join(",", indexed("q")), "\n";
',
  "c|T|1|ARRAY|0,q\n",
  '#5502: use v5.40 imports the :5.40 builtin bundle (perlbuiltin "Version Bundles")');

probed('no warnings;
use builtin "trim";
no builtin "trim";
print trim(" b "), "|\n";
',
  "b|\n",
  '#5502: no builtin removes nothing -- perl 5.40.3 has no builtin::unimport');

# s545c (#5887): the import list is read by the ONE static word-list reader,
# so a qw of ANY delimiter imports (and `true` / `false` are `()` terms: the
# `?` after `false` is a ternary).  INVERSE: main bd11b41e died
# "Undefined subroutine &main::false" (qw/ / ! | were not read).
probed('no warnings;
use builtin qw/true false/;
my $x = false;
print "1 ", ($x ? "t" : "f"), (false ? "t" : "f"), (true ? "t" : "f"), " ", scalar(my @l = (1, true, false)), "\n";
{ use builtin qw!trim!; use builtin qw|ceil|; use builtin (\'floor\', qw/reftype/); print "2 [", trim(" a "), "] ", ceil(1.2), floor(1.8), " ", reftype([]), "\n"; }
',
  "1 fft 3\n2 [a] 21 ARRAY\n",
  '#5887: use builtin qw/.../ (any qw delimiter, a mixed list) imports');
