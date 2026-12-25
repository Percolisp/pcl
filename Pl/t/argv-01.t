#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Tests for @ARGV and shift/pop context handling

use strict;
use warnings;

use Test::More;
use lib '.';
use Pl::Parser2;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);

# The text of sub NAME's emission from its body form on ('' when it has none):
# after the lambda list and the facts plist.
sub sub_head {
    my ($output, $name) = @_;
    return $output =~ /\(p-sub pl-$name\s+\(&rest %_args\)\s+\((?:[^()]|\([^()]*\))*\)\s+\((.*)/s ? $1 : '';
}

# Helper to get just the generated code (skip preamble)
sub get_generated_code {
    my $code = shift;
    my $text = Pl::Parser2->parse_code($code);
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

diag "";
diag "-------- @ARGV variable:";

# Test 1: @ARGV is recognized as a variable
{
        my $output = get_generated_code('my @args = @ARGV;');
    like($output, qr/\@ARGV/, '@ARGV is recognized');
}

# Test 2: Access @ARGV elements
{
        my $output = get_generated_code('my $first = $ARGV[0];');
    like($output, qr/\@ARGV/, '$ARGV[0] accesses @ARGV');
}

# Test 3: @ARGV in foreach
{
        my $output = get_generated_code('foreach my $arg (@ARGV) { print $arg; }');
    like($output, qr/\@ARGV/, '@ARGV in foreach loop');
}

diag "";
diag "-------- shift/pop at top level (should use \@ARGV):";

# Test 4: shift at top level defaults to @ARGV
{
        my $output = get_generated_code('my $arg = shift;');
    like($output, qr/p-shift\s+\@ARGV/, 'shift at top level uses @ARGV');
}

# Test 5: pop at top level defaults to @ARGV
{
        my $output = get_generated_code('my $last = pop;');
    like($output, qr/p-pop\s+\@ARGV/, 'pop at top level uses @ARGV');
}

# Test 6: Multiple shifts at top level
{
        my $output = get_generated_code('my $a = shift; my $b = shift;');
    my @matches = ($output =~ /p-shift\s+\@ARGV/g);
    is(scalar @matches, 2, 'Multiple shifts at top level all use @ARGV');
}

diag "";
diag "-------- shift/pop inside subs (should use \@_):";

# Test 7: shift inside sub defaults to @_.  v2 optimizes a LEADING
# `my $x = shift;` into the raw-params calling convention — the sub's
# arguments are consumed directly as the parameter binding (never @ARGV).
{
        my $output = get_generated_code('sub foo { my $x = shift; }');
    like($output, qr/p-raw-params \(\(\$x :\w[\w-]*\)\)/, 'shift inside sub uses @_');
}

# Test 8: pop inside sub defaults to @_
{
        my $output = get_generated_code('sub foo { my $x = pop; }');
    like($output, qr/p-pop\s+\@_/, 'pop inside sub uses @_');
}

# Test 9: shift used in typical constructor pattern
{
        my $output = get_generated_code('sub new { my $class = shift; bless {}, $class; }');
    like($output, qr/p-raw-params \(\(\$class :\w[\w-]*\)\)/, 'shift in constructor uses @_');
}

# Test 10: Nested subs both consume THEIR OWN @_, so BOTH get raw-params: a
# sub inside the body, named or anonymous, is called with an @_ of its own, so
# its `shift` says nothing about the outer one's (#7820; ir-spec "The licence
# for both body shapes' @_-free forms").  Neither touches @ARGV.
{
        my $output = get_generated_code('
        sub outer {
            my $a = shift;
            sub inner {
                my $b = shift;
            }
        }
    ');
    # $a and $b are exception-partition, so #296 renames the lexicals before
    # the params fast path sees them — the suffix pins that the RENAMED name
    # still collapses to p-raw-params.
    my %head = map { ($_ => sub_head($output, $_)) } qw(outer inner);
    ok($head{outer} =~ /^p-raw-params \(\(\$a__excl__\d+ :\w[\w-]* :perl "\$a" :why :exception-global\)\)/
       && $head{inner} =~ /^p-raw-params \(\(\$b__excl__\d+ :\w[\w-]* :perl "\$b" :why :exception-global\)\)/
       && $output !~ /p-shift\s+\@(?:_|ARGV)/,
       'Both nested subs use @_') or diag($output);
}

# Tests 10b-10d: the other side of Test 10 (#7820).  An outer whose OWN body
# looks at @_ again after the shift -- its count, or a bare `&inner` that hands
# it on -- keeps the explicit binding, nested sub or not; and every one of the
# four subs answers as perl's does, called with and without arguments.
{
    my $code = <<'PERL';
sub outer { my $a = shift; sub inner { my $a = shift; return "i:" . ($a // 'u') . ":" . scalar(@_) } return "o:" . ($a // 'u') . " " . inner(7, 8, 9) . " " . inner() }
sub keep { my $a = shift; my $n = @_; sub inner2 { my $a = shift; return "i:" . ($a // 'u') . ":" . scalar(@_) } return "k:" . ($a // 'u') . ":$n " . inner2(7, 8, 9) }
sub pass { my $a = shift; sub inner3 { my $a = shift; return "i:" . ($a // 'u') . ":" . scalar(@_) } my $r = &inner3; return "p:" . ($a // 'u') . " $r" }
print join("|", outer(1, 2), outer(), keep(1, 2), keep(), pass(1, 2, 3), pass()), "\n";
PERL
    my $output = get_generated_code($code);
    for my $name (qw(keep pass)) {
        my ($body) = $output =~ /\(p-sub pl-$name\b(.*?)(?=\n\(|\z)/s;
        ok(sub_head($output, $name) =~ /^p-args-body\b/ && ($body // '') =~ /\(p-shift \@_\)/,
           "an outer body that reads \@_ after the shift keeps the binding: $name (#7820)") or diag($output);
    }
    SKIP: {
        skip 'sbcl not found', 1 if !`which sbcl 2>/dev/null`;
        my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
        print $fh $code;
        close $fh;
        is(scalar(`$RealBin/../../runpcl $pl_file 2>&1`), scalar(`$^X $pl_file 2>&1`),
           'each sub consumes its own @_ at run time (#7820)');
    }
}

diag "";
diag "-------- Mixed context:";

# Test 11: Top level shift, then sub with shift
{
        my $output = get_generated_code('
        my $file = shift;
        sub process { my $x = shift; }
    ');
    like($output, qr/p-shift\s+\@ARGV/, 'Top level shift uses @ARGV');
    like($output, qr/p-raw-params \(\(\$x :\w[\w-]*\)\)/, 'Sub shift uses @_');
}

# Test 12: Explicit @ARGV in sub (should stay @ARGV)
{
        my $output = get_generated_code('sub foo { my $x = shift @ARGV; }');
    like($output, qr/p-shift\s+\@ARGV/, 'Explicit shift @ARGV in sub stays @ARGV');
}

# Test 13: Explicit @_ at top level (should stay @_)
{
        my $output = get_generated_code('my $x = shift @_;');
    like($output, qr/p-shift\s+\@_/, 'Explicit shift @_ at top level stays @_');
}

diag "";
diag "-------- Scalar @ARGV:";

# Test 14: scalar @ARGV for count
{
        my $output = get_generated_code('my $count = scalar @ARGV;');
    like($output, qr/\@ARGV/, 'scalar @ARGV works');
}

# Test 15: if (@ARGV) check
{
        my $output = get_generated_code('if (@ARGV) { print "has args"; }');
    like($output, qr/\@ARGV/, '@ARGV in condition');
}

done_testing(19);
