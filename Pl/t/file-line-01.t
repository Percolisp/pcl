#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Tests for __FILE__ and __LINE__ compile-time tokens

use strict;
use warnings;

use Test::More;
use File::Temp qw(tempfile);

use lib '.';
use Pl::Parser2;
use FindBin;
use lib "$FindBin::Bin";
use PCLCore;

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to spell `sbcl --noinform --non-interactive --load
# cl/pcl-runtime.lisp` itself, which recompiles the whole runtime on EVERY row
# -- 2.89 CPU-s a row against 0.007 s from the core (measured s473u, #1544) --
# and ran on the default 2 MB stack, which is exactly the drift #344 exists to
# stop.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");

# Helper to get just the generated code (skip preamble)
sub get_generated_code {
    my $code = shift;
    my $text = Pl::Parser2->parse_code($code);
    # Skip preamble lines (in-package, @INC setup, etc.)
    my @lines = split /\n/, $text;
    my @code;
    for my $line (@lines) {
        next if $line =~ /^\(in-package/;
        next if $line =~ /^\(setf pcl::\*pcl-pl2cl-path/;
        next if $line =~ /^\(setf pcl::\@INC/;
        next if $line =~ /^\(make-array/;
        next if $line =~ /^\(vector-push-extend/;
        next if $line =~ /^$/;
        push @code, $line;
    }
    return join("\n", @code);
}

# Helper to run CL code and get output
sub run_lisp {
    my $code = shift;
    my ($fh, $filename) = tempfile(SUFFIX => '.lisp');
    print $fh $code;
    close $fh;
    my $output = `sbcl @sbcl_rt --load "$filename" 2>&1`;
    unlink $filename;
    return $output;
}

diag '-------- __FILE__ Token:';

# Test 1: __FILE__ from stdin returns '-'
{
        my $output = get_generated_code('print __FILE__;');
    like($output, qr/"-"/, '__FILE__ from code string returns "-"');
}

# Test 2: __FILE__ in expression
{
        my $output = get_generated_code('my $f = __FILE__;');
    like($output, qr/\$f\s+"-"/, '__FILE__ can be assigned to variable');
}

# Test 3: __FILE__ with concatenation
{
        my $output = get_generated_code('print "File: " . __FILE__;');
    like($output, qr/p-\.\s+"File: "\s+"-"/, '__FILE__ can be concatenated');
}

diag '-------- __LINE__ Token:';

# Test 4: __LINE__ basic
{
        my $output = get_generated_code('print __LINE__;');
    like($output, qr/p-print\s+1/, '__LINE__ returns line number');
}

# Test 5: __LINE__ preserves actual line number
{
    my $code = "# comment\nprint __LINE__;\n";  # __LINE__ on line 2
        my $output = get_generated_code($code);
    like($output, qr/p-print\s+2/, '__LINE__ reflects actual source line');
}

# Test 6: __LINE__ in expression
{
        my $output = get_generated_code('my $l = __LINE__;');
    like($output, qr/\$l\s+1/, '__LINE__ can be assigned to variable');
}

# Test 7: Multiple __LINE__ on different lines
{
    my $code = "print __LINE__;\nprint __LINE__;\nprint __LINE__;\n";
        my $text = Pl::Parser2->parse_code($code);
    like($text, qr/p-print\s+1/, 'First __LINE__ is 1');
    like($text, qr/p-print\s+2/, 'Second __LINE__ is 2');
    like($text, qr/p-print\s+3/, 'Third __LINE__ is 3');
}

diag '-------- __FILE__ and __LINE__ Together:';

# Test 8: Both tokens in same statement
{
        my $output = get_generated_code('print __FILE__, ":", __LINE__;');
    like($output, qr/"-".*":".*1/s, '__FILE__ and __LINE__ work together');
}

# Test 9: In conditional
{
        my $output = get_generated_code('die "Error at " . __FILE__ . ":" . __LINE__ if $err;');
    like($output, qr/p-die.*p-\.\s+.*"-".*":".*1/s, '__FILE__ and __LINE__ work in die message');
}

diag '-------- Runtime Execution:';

# Test 10: Actually run the code
{
        my $lisp_code = Pl::Parser2->parse_code('print __FILE__, "\n"; print __LINE__, "\n";');
    my $result = run_lisp($lisp_code);
    like($result, qr/-/, '__FILE__ outputs stdin marker');
    like($result, qr/1/, '__LINE__ outputs line number');
}

# Test 11: __LINE__ preserves correct line in runtime
{
    my $code = <<'PERL';
# First line
# Second line
print __LINE__, "\n";
PERL
        my $lisp_code = Pl::Parser2->parse_code($code);
    my $result = run_lisp($lisp_code);
    like($result, qr/^3\s*$/m, '__LINE__ on third line outputs 3');
}

# Test 12: __FILE__ with real file
{
    my ($fh, $filename) = tempfile(SUFFIX => '.pl');
    print $fh 'print __FILE__, "\n";';
    close $fh;

        my $lisp_code = Pl::Parser2->parse_file($filename);
    my $result = run_lisp($lisp_code);
    like($result, qr/\Q$filename\E/, '__FILE__ outputs actual filename');
    unlink $filename;
}

diag '-------- Edge Cases:';

# Test 13: __FILE__ inside string interpolation (should NOT interpolate)
{
        my $output = get_generated_code('print "__FILE__";');
    like($output, qr/"__FILE__"/, '__FILE__ in quotes is literal string');
}

# Test 14: __LINE__ inside string interpolation (should NOT interpolate)
{
        my $output = get_generated_code('print "__LINE__";');
    like($output, qr/"__LINE__"/, '__LINE__ in quotes is literal string');
}

# Test 15: __FILE__ and __LINE__ are not valid identifiers (barewords)
{
        my $output = get_generated_code('my $line = __LINE__ + 1;');
    like($output, qr/p-\+\s+\d+\s+1/, '__LINE__ works in arithmetic');
}

diag '-------- __PACKAGE__ Token:';

# Test 16: __PACKAGE__ in main returns "main"
{
        my $output = get_generated_code('print __PACKAGE__;');
    like($output, qr/"main"/, '__PACKAGE__ in main returns "main"');
}

# Test 17: __PACKAGE__ in named package
{
        my $output = get_generated_code('package Foo; print __PACKAGE__;');
    like($output, qr/"Foo"/, '__PACKAGE__ returns current package name');
}

# Test 18: __PACKAGE__ in nested package
{
        my $output = get_generated_code('package Foo::Bar::Baz; print __PACKAGE__;');
    like($output, qr/"Foo::Bar::Baz"/, '__PACKAGE__ works with nested packages');
}

# Test 19: __PACKAGE__ can be assigned
{
        my $output = get_generated_code('my $pkg = __PACKAGE__;');
    like($output, qr/\$pkg\s+"main"/, '__PACKAGE__ can be assigned to variable');
}

# Test 20: __PACKAGE__ in string (should NOT interpolate)
{
        my $output = get_generated_code('print "__PACKAGE__";');
    like($output, qr/"__PACKAGE__"/, '__PACKAGE__ in quotes is literal string');
}

# Test 21: __PACKAGE__ used with bless (common pattern)
{
        my $output = get_generated_code('package MyClass; sub new { bless {}, __PACKAGE__ }');
    like($output, qr/p-bless.*"MyClass"/, '__PACKAGE__ works in bless');
}

# Test 21b: __PACKAGE__ as a method invocant resolves to the current package
# (regression: previously emitted (p-resolve-invocant "__PACKAGE__"), which made
#  the runtime dispatch a method on a class literally named "__PACKAGE__").
{
        my $output = get_generated_code('package Foo; sub run { __PACKAGE__->greet }');
    like($output, qr/p-method-call\s+"Foo"\s+"greet"/,
         '__PACKAGE__->method resolves invocant to current package');
    unlike($output, qr/p-(?:resolve|class)-invocant "__PACKAGE__"/,
         '__PACKAGE__->method does not emit a literal "__PACKAGE__" invocant');
}

# Test 22: __PACKAGE__ in arithmetic (concatenation)
{
        my $output = get_generated_code('package Foo; my $s = __PACKAGE__ . "::method";');
    like($output, qr/p-\.\s+"Foo"\s+"::method"/, '__PACKAGE__ works in concatenation');
}

# Test 23: Multiple packages - __PACKAGE__ tracks correctly
{
    my $code = 'package A; my $a = __PACKAGE__; package B; my $b = __PACKAGE__;';
        my $output = get_generated_code($code);
    like($output, qr/\$a__excl__\d+\s+"A"/, '__PACKAGE__ is "A" in package A');
    like($output, qr/\$b__excl__\d+\s+"B"/, '__PACKAGE__ is "B" in package B');
}

# Test 24: Runtime execution
{
        my $lisp_code = Pl::Parser2->parse_code('package TestPkg; print __PACKAGE__, "\n";');
    my $result = run_lisp($lisp_code);
    like($result, qr/TestPkg/, '__PACKAGE__ outputs package name at runtime');
}

done_testing();
