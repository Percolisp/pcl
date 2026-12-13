#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# wantarray-01.t: wantarray() context propagation tests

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

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;

    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^caught .*\n//gm;
    $out =~ s/^compilation unit.*\n//gm;
    $out =~ s/^\s*Undefined.*\n//gm;
    $out =~ s/^-->.*\n//gm;
    $out =~ s/^==>.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    $expected .= "\n" unless $expected =~ /\n$/;
    my $out = run_cl($code);
    is($out, $expected, $name) or diag("Got: [$out]");
}

plan tests => 25;

# ── Bug 2: p-wantarray return values ──────────────────────────────────────

test_cl('wantarray returns 1 in list context',
    'sub f { wantarray() }
     my @a = (f());
     print $a[0] == 1 ? "yes" : "no", "\n";',
    'yes');

test_cl('wantarray returns "" in scalar context',
    'sub f { wantarray() }
     my $s = f();
     print defined($s) && !$s ? "yes" : "no", "\n";',
    'yes');

test_cl('wantarray returns undef in void context',
    'sub f { print defined(wantarray()) ? "def" : "undef", "\n" }
     f();',
    'undef');

# ── Bug 1: scalar-context isolation — the leakage bug ─────────────────────

test_cl('scalar call inside list-context sub does not leak',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { my $x = inner(); $x }
     push my @a, outer();
     print $a[0], "\n";',
    'scalar');

test_cl('list context correctly seen inside list-context sub',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { my @r = inner(); @r }
     my @a = outer();
     print $a[0], "\n";',
    'list');

# ── Bug 3: return propagation ──────────────────────────────────────────────

test_cl('return propagates list context',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { return inner() }
     my @a = (outer());
     print $a[0], "\n";',
    'list');

test_cl('return propagates scalar context',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { return inner() }
     my $s = outer();
     print $s, "\n";',
    'scalar');

# ── Tail-position propagation ─────────────────────────────────────────────

test_cl('tail expr propagates list context',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { inner() }
     my @a = (outer());
     print $a[0], "\n";',
    'list');

test_cl('tail expr propagates scalar context',
    'sub inner { wantarray() ? "list" : "scalar" }
     sub outer { inner() }
     my $s = outer();
     print $s, "\n";',
    'scalar');

# ── Method calls ──────────────────────────────────────────────────────────

test_cl('wantarray in method call list context',
    'package Tctx;
     sub new { bless {}, shift }
     sub ctx { wantarray() ? "list" : "scalar" }
     package main;
     my $t = Tctx->new;
     my @a = $t->ctx;
     print $a[0], "\n";',
    'list');

test_cl('wantarray in method call scalar context',
    'package Tctx;
     sub new { bless {}, shift }
     sub ctx { wantarray() ? "list" : "scalar" }
     package main;
     my $t = Tctx->new;
     my $s = $t->ctx;
     print $s, "\n";',
    'scalar');

# ── Ternary branches get parent context, not wantarray condition context ────
# This tested the gen_ternary bug: when the ternary condition is wantarray,
# the branches must still get the OUTER context (scalar here), not list.

test_cl('ternary branches use outer scalar context, not wantarray cond',
    'sub simple { wantarray() ? 1 : 2 }
     sub inline {
       my $a = wantarray() ? simple() : simple();
       $a;
     }
     my @b = inline();
     print "@b\n";',
    '2');  # simple() called in scalar ctx => returns 2; @b=(2)

test_cl('ternary branches use outer list context',
    'sub simple { wantarray() ? "L" : "S" }
     sub inline {
       my @r = wantarray() ? (simple()) : (simple());
       @r;
     }
     my @b = inline();
     print "@b\n";',
    'L');  # simple() in list ctx => "L"; @b=("L")

# ── Void context isolation: /g in sub body non-tail statement ───────────────
# When sub is called in list context, bare $a=~/(.)/g inside should still be
# a one-shot match (not collect all matches).

test_cl('/g regex in sub body non-tail stmt is void (not list)',
    'my $a;
     sub foo {
       $a = "abcd";
       $a =~ /(.)/g;
       return $1;
     }
     my @x = foo();
     print $x[0], "\n";',
    'a');  # if leaks list ctx, $1 would be "d"

# ── do BLOCK context propagation ────────────────────────────────────────────

test_cl('do BLOCK in list context returns last expression in list',
    'sub ctx { wantarray() ? "list" : "scalar" }
     my @r = do { ctx() };
     print $r[0], "\n";',
    'list');

test_cl('do BLOCK in scalar context returns last expression in scalar',
    'sub ctx { wantarray() ? "list" : "scalar" }
     my $s = do { ctx() };
     print $s, "\n";',
    'scalar');

# ── Context through || and && short-circuit RHS ─────────────────────────────

test_cl('|| RHS inherits list context',
    'sub ctx { wantarray() ? "list" : "scalar" }
     sub outer { my $f = 0; $f || ctx() }
     my @r = outer();
     print $r[0], "\n";',
    'list');

test_cl('|| RHS inherits scalar context',
    'sub ctx { wantarray() ? "list" : "scalar" }
     sub outer { my $f = 0; $f || ctx() }
     my $s = outer();
     print $s, "\n";',
    'scalar');

# ── Context through code-ref calls ──────────────────────────────────────────

test_cl('code ref call propagates list context',
    'my $f = sub { wantarray() ? "list" : "scalar" };
     my @r = $f->();
     print $r[0], "\n";',
    'list');

test_cl('code ref call propagates scalar context',
    'my $f = sub { wantarray() ? "list" : "scalar" };
     my $s = $f->();
     print $s, "\n";',
    'scalar');

# ── Nested sub context ───────────────────────────────────────────────────────

test_cl('innermost sub sees its own caller context, not grandparent',
    'sub inner { wantarray() ? "L" : "S" }
     sub middle { my $v = inner(); $v }   # scalar context to inner
     sub outer  { middle() }              # tail: inherits caller ctx
     my @r = outer();
     print $r[0], "\n";',
    'S');  # middle() forces inner() to scalar; outer list ctx doesn't leak

# ── #5460 (s543aa): the comma OPERATOR's non-last operands ───────────────────
# In void or scalar context every operand of a comma but the last is evaluated
# for its effects -- VOID; a sub's tail comma gives them the caller's context
# (probed: scalar included); in LIST context every operand is LIST.  PCL gave
# every non-last operand LIST (a //g match lost its pos, wantarray was true),
# and `return f(), g()` in scalar never ran f at all.  Probed vs perl 5.40.3
# (scratch/s543aa/probes/m6); INVERSE: both rows fail on 9b762281.
test_cl('a void and a scalar comma run their non-last operands in void',
    'sub w { my $t = shift; print "$t", (defined wantarray ? (wantarray ? "L" : "S") : "V"), " "; $t }
     w(1), w(2); my $s = (w(3), w(4)); my @l = (w(5), w(6)); print "| $s @l\n";
     my $str = "aaa"; my $x; $str =~ /a/g, $x = 1; print pos($str) // "u", " ";
     my $n = 0; $str =~ /\Ga/gc, $n++ while $n < 2; print pos($str) // "u", "\n";
     sub z { my $q = 0; my @r = (9, scalar((w(7), w(8)))); w(9), w(10); "@r" } print "| ", z(), "\n";',
    "1V 2V 3V 4S 5L 6L | 4 5 6\n1 3\n7V 8S 9V 10V | 9 8");
test_cl('a tail comma and return LIST give their operands the caller context',
    'sub w { my $t = shift; print "$t", (defined wantarray ? (wantarray ? "L" : "S") : "V"), " "; $t }
     sub tl { my $q = 1; w(1), w(2) } sub rt { return w(3), w(4) }
     my @a = tl(); my $b = tl(); tl(); print "| @a $b\n";
     my @c = rt(); my $d = rt(); rt(); print "| @c $d\n";',
    "1L 2L 1S 2S 1V 2V | 1 2 2\n3L 4L 3S 4S 3V 4V | 3 4 4");

# ── #6560 (s551d): a proven-insensitive sub REPLACED at run time ─────────────
# The compiler proves `:wantarray-insensitive` of ONE BODY and its call sites
# drop the context bind; a glob assignment, a `local *f` or an `eval "sub f"`
# gives the name another body that reads its context.  The site keeps its
# static context (p-insensitive-call) and binds it once the runtime's guard
# flips (ir-spec section 4).  Probed vs perl 5.40.3 (scratch/s551d/m4/p/g1.pl,
# g2.pl); INVERSE: both rows fail on 143bb968 (the first field: V for S, 30 for
# 20, 60 for 50 -- the void statement's context leaked into the scalar site).
test_cl('a mock replacing a proven sub sees each site\'s own context',
    'sub f { my $x = shift // 1; return $x + 0 } sub g { "g(@_)" }
     sub w { my $r = f(1); my @r = f(2); my $n = f(3) + 1; "$r|@r|$n" } sub t { f(4) } sub tr2 { return f(5) }
     print w(), "\n";
     { no warnings "redefine"; *f = sub { defined wantarray ? (wantarray ? (1, 2, 3) : "S") : "V" } }
     my $x = f() . "!"; my @a = f(); my $c = 1 ? f() : 0; my @c = 1 ? f() : 0;
     print w(), " | $x | @a | ", g(f()), " | $c | @c | ", scalar(t()), " ", t(), " | ", scalar(tr2()), " ", tr2(), "\n";',
    "1|2|4\nS|1 2 3|1 | S! | 1 2 3 | g(1 2 3) | S | 1 2 3 | S 123 | S 123");
test_cl('local *f and an eval redefinition of a proven sub see each site\'s context',
    'sub f { my $x = shift; return $x * 2 } sub w { my $r = f(1); my @r = f(2); "$r|@r|" . (f(3) + 1) }
     print w(), "\n";
     { no warnings "redefine"; local *f = sub { defined wantarray ? (wantarray ? 10 : 20) : 30 }; print w(), "\n" }
     print w(), "\n";
     eval q{no warnings "redefine"; sub f { defined wantarray ? (wantarray ? 40 : 50) : 60 } 1} or die $@;
     print w(), "\n";',
    "2|4|7\n20|10|21\n2|4|7\n50|40|51");
