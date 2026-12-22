#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Regression tests for two bugs found while getting Data::Dumper to run
# (session after s264):
#
#  1. local($ref->{key}) = EXPR  (parenthesized list-form local on a
#     subscripted lvalue) used to clobber the base scalar instead of
#     localizing the element.
#
#  2. A BEGIN block inside an expression-level do{} that sits in an elsif
#     CONDITION, inside a named sub of a non-main package, used to hoist the
#     BEGIN into the middle of the generated p-if chain ("too many elements
#     in p-if").

use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $pl2cl = './pl2cl';
# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to keep its own `my $runtime = 'cl/pcl-runtime.lisp'` and `--load`
# it, which recompiles the whole runtime on EVERY row -- 2.89 CPU-s a row
# against 0.007 s from the core (measured s473u, #1544) -- ran on the default
# 2 MB stack, and depended on prove's cwd for that relative path.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

sub run_pcl {
  my ($code) = @_;
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
  print $fh $code;
  close $fh;
  my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
  my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
  print $cl_fh $cl_code;
  close $cl_fh;
  my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $output =~ s/^;.*\n//gm;
  $output =~ s/PCL Runtime loaded\n?//g;
  unlink $pl_file, $cl_file;
  return $output;
}

plan tests => 6;

# 1. local($ref->{key}) = EXPR localizes the element and restores it,
#    WITHOUT clobbering the base hashref.
{
  my $out = run_pcl(<<'CODE');
my $s = { apad => "x", other => "keep" };
{
  local($s->{apad}) = "new";
  print "in:", (ref($s) ? "H" : "N"), ":", $s->{apad}, ":", $s->{other}, "\n";
}
print "out:", $s->{apad}, ":", $s->{other}, "\n";
CODE
  like($out, qr/in:H:new:keep/, 'local($ref->{k}) keeps $s a hashref inside');
  like($out, qr/out:x:keep/,    'local($ref->{k}) restores the element after');
}

# 2. local($hash{key}) = EXPR (direct hash element, paren form)
{
  my $out = run_pcl(<<'CODE');
our %h = (a => 1, b => 2);
{
  local($h{a}) = 99;
  print "in:", $h{a}, ":", $h{b}, "\n";
}
print "out:", $h{a}, ":", $h{b}, "\n";
CODE
  like($out, qr/in:99:2.*out:1:2/s, 'local($h{k}) paren form localizes element');
}

# 3. BEGIN inside do{} in an elsif condition, inside a packaged named sub.
{
  my $out = run_pcl(<<'CODE');
package Foo;
use constant SC => 1;
sub classify {
  my ($val) = @_;
  my $out = "";
  my $type = ref $val;
  if ($type) { $out = "ref"; }
  elsif (!defined($val)) {
    $out .= "undef";
  }
  elsif (SC && do {
    BEGIN { SC and warnings->unimport("experimental::builtin") }
    $val > 3
  }) {
    $out .= "big";
  }
  else {
    $out .= "small";
  }
  return $out;
}
package main;
print Foo::classify(undef), "\n";
print Foo::classify(5), "\n";
print Foo::classify(1), "\n";
CODE
  like($out, qr/undef\nbig\nsmall/, 'BEGIN in do{} in elsif condition compiles & runs');
}

# 4. Data::Dumper end-to-end (it stresses all of the above plus the XSLoader
#    pure-Perl fallback).  Skip gracefully if the core module is unavailable.
SKIP: {
  skip "Data::Dumper not installed", 1
    unless eval { require Data::Dumper; 1 };
  my $out = run_pcl(<<'CODE');
use Data::Dumper;
$Data::Dumper::Sortkeys = 1;
$Data::Dumper::Indent = 0;
print Dumper({ a => 1, b => [2,3] }), "\n";
CODE
  like($out, qr/\$VAR1 = \{'a' => 1,'b' => \[2,3\]\};/,
       'Data::Dumper runs via pure-Perl fallback');
}

# 5. `local TERM OP= V` applies OP to the fresh value, and `local TERM = LIST or
#    TAIL` has the assignment as the low operator's left side (#6993, s553f): the
#    first lost its store (Exporter's level in a wrapper import), the second ran
#    LIST in scalar context.  Perl-probed; every line differs on 59b14244.
{
  my $code = <<'CODE';
no warnings; our $z = 3; $X::L = 0; our %h = (k => 'q'); our @a = (1, 2); our ($p, $q) = (1, 2);
sub s1 { "[$X::L]" } sub f { wantarray ? (5, 6) : 'S' } sub v { local $z += 6 }
{ local $X::L += 1; print "1 ", s1() } { local $X::L .= "a"; print s1() } { local $z ||= 4; print "<$z>" } { local $z //= 5; print "<$z>" } print s1(), "$z\n";
{ local $h{k} .= "a"; local $a[0] -= 5; my $r = \%h; local $r->{n} |= 4; print "2 $h{k} @a $h{n}" } print " $h{k} @a ", exists $h{n} ? 1 : 0, "\n";
{ local $z .= "<$z>"; print "3 $z " } for my $c (0, 1) { local $z x= 2 if $c; local $q -= 1 unless $c; print "$z,$q " } print v(), "$z$q\n";
{ local ($p) = f() or die; print "4 $p" } { local ($p, $q) = f() or die; print " $p$q" } { local $p = 5 and print " and "; print $p } { local $p = 0 or $z = 4; print " $p$z" } print " $p$q\n";
BEGIN { our $b = 3; { local $b += 1; print "0 $b" } local ($b) = (7, 8) or die; print " $b\n" }
CODE
  is(run_pcl($code), "0 1 7\n1 [1][a]<4><5>[0]3\n2 a -5 2 4 q 1 2 0\n3 <> 3,-1 ,2 632\n4 5 56 and 5 04 12\n",
     '`local X OP= V` and `local X = LIST or TAIL` (#6993)');
}
