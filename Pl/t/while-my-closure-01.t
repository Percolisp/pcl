#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A `my` in a while/until CONDITION is a fresh variable each iteration
# (task #3374, docs/ir-spec.md): a closure made in the body or the continue
# block keeps its own iteration's value (Path::Tiny's openw & co. are built in
# `while (my ($k, $v) = each %opens) { *{$k} = sub { ... $v ... } }`).
# The counter-case: a C-style for's `my` stays ONE variable.
# Every row compares against perl (5.38-safe: core only).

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

sub run_perl {
    my ($code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return `perl $file 2>&1`;
}

# Transpile and run CL, return output
sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;

    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s*Undefined.*\n//gm;
    $output =~ s/^-->.*\n//gm;
    $output =~ s/^==>.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_wm {
    my ($name, $code) = @_;
    my $perl_out = run_perl($code);
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL:   $cl_out");
}

# 1. #3374 the reproducer: each iteration's condition `my` is its own variable.
test_wm('while-condition my: closures keep their own iteration', <<'PERL');
my %h = (a => 1, b => 2); my %s;
while (my ($k, $v) = each %h) { $s{$k} = sub { $v } }
my @l = (3, 4); my @t;
while (my $x = shift @l) { push @t, sub { $x } }
print join(",", map { "$_=" . $s{$_}->() } sort keys %s), " ", join(",", map { $_->() } @t), "\n";
PERL

# 2. next / last / continue (a closure made there too) / redo.
test_wm('while-condition my: next, last, continue and redo', <<'PERL');
my @t; my @l = (1, 2, 3, 4, 5);
while (my $x = shift @l) {
  next if $x == 2;
  last if $x == 5;
  push @t, sub { "x$x" };
} continue { push @t, sub { "c$x" }; print "cont $x\n" }
print join(",", map { $_->() } @t), "\n";
@t = (); my @z = (1, 2); my $redo = 0;
while (my $y = shift @z) { push @t, sub { "y$y" }; if (!$redo++) { redo } }
print join(",", map { $_->() } @t), "\n";
PERL

# 3. until, nested whiles, two `my`s in one condition.
test_wm('until / nested / two condition mys', <<'PERL');
my @t; my @m = (3, 2, 1);
until (!(my $u = shift @m)) { push @t, sub { "u$u" } }
my @o = ([1, 2], [3, 4]);
while (my $r = shift @o) {
  my @in = @$r;
  while (my $e = shift @in) { push @t, sub { "$r->[0]:$e" } }
}
my @n = (7, 8);
while ((my $p = shift @n) && (my $q = 1)) { push @t, sub { "$p$q" } }
print join(",", map { $_->() } @t), "\n";
PERL

# 4. the counter-cases: a C-style for's `my` IS one variable across
#    iterations in perl, and a loop with no closure keeps its last value.
test_wm('C-style for my stays one variable; no-closure while unchanged', <<'PERL');
my @t;
for (my $i = 0; $i < 3; $i++) { push @t, sub { "i$i" } }
print join(",", map { $_->() } @t), "\n";
my @w = (5, 6); my $last;
while (my $v = shift @w) { $last = $v }
print "last=$last\n";
PERL

# 5. #3431: an expression-embedded `my` in the RIGHT side of a `my`
#    declaration (`my $l = X->n(my $t)`, IO-Compress's LexFile->new(my $name))
#    is a fresh variable each iteration, as in a plain statement -- in a for,
#    in a sub, in a while, in a list declaration, and captured by a closure.
test_wm('embedded my in a declaration RHS is per-iteration (#3431)', <<'PERL');
sub X::n { shift; foreach (@_) { print defined $_ ? "D " : "U "; $_ = "y" } 1 }
for my $k (1..2) { my $l = X->n(my $t); print "a $k $t\n" }
for my $k (1..2) { my ($l, $m) = (X->n(my $t), 1); print "d $k $t\n" }
sub g { for my $k (1..2) { my $l = X->n(my $t); print "g $k $t\n" } } g();
my $c = 0; while ($c++ < 2) { my $l = X->n(my $t); print "h $c $t\n" }
my @t; for my $k (1..2) { my $l = X->n(my $u); $u .= $k; push @t, sub { $u } }
print join(",", map { $_->() } @t), "\n";
PERL

# 6. #4544: the CHAINED scalar declarator `my $c = my $d = EXPR` -- `$d` is a
#    fresh lexical per call and per iteration (it was ONE shared cell: the
#    recursion read 2/0, the closures 2,2), a chained container too, and the
#    conditional and tail forms.
test_wm('chained scalar declarator is per-call / per-iteration (#4544)', <<'PERL');
sub f { my $n = shift; my $c = my $d = $n; f($n - 1) if $n > 0; "$c/$d" }
print "1 ", f(2), "\n";
my @s; for my $i (1 .. 3) { my $a2 = my $b2 = $i; push @s, sub { "$a2$b2" } }
print "2 ", join(",", map { $_->() } @s), "\n";
my @t; for my $i (1 .. 2) { my $p = my $q = my $r = $i * 10; push @t, sub { $p + $q + $r } }
print "3 ", join(",", map { $_->() } @t), "\n";
sub g { my $c = my $d = shift } print "4 ", g(7), "\n";
my @u; for my $i (1 .. 2) { my $c = my %h = (k => $i); push @u, sub { $h{k} } }
print "6 ", join(",", map { $_->() } @u), "\n";
sub k { my $c = my $d = $_[0] if $_[1]; defined $d ? "d=$d" : "d=undef" }
print "7 ", k(3, 1), " ", k(4, 0), "\n";
my @refs; sub rr { my $c = my $d = $_[0]; push @refs, \$d } rr(1); rr(2);
print "12 ", join(",", map { $$_ } @refs), " ", ($refs[0] == $refs[1] ? "same" : "diff"), "\n";
PERL

# 7. #4544 + #3431: a chained or embedded declarator of a DECLARATION that a
#    NAMED sub nested after it captures is promoted to its cell (the capture
#    promoter reads the same declarators the lowering let-binds) -- a sub body
#    refused the file ("possibly captured by nested sub"); file level too.
test_wm('a nested named sub capturing a chained / embedded declarator (#4544)', <<'PERL');
sub id { $_[0] }
sub run { my $l = id(my $t = 1); package T; sub g { ++$t } package main; T::g(); print "a $l $t\n" } run();
sub run2 { my $S = my $F = 0; package T2; sub g2 { ++$F; ++$S } package main; T2::g2(); T2::g2(); print "b F=$F S=$S\n" } run2();
my $l3 = id(my $t3 = 5); sub g3 { ++$t3 } g3(); print "c $l3 $t3\n";
my $S4 = my $F4 = 0; sub g4 { ++$F4; ++$S4 } g4(); print "d $S4 $F4\n";
PERL

# 8. #4625: an expression-embedded `my` SHADOWING an outer lexical of the same
#    name declares a NEW variable -- in a declaration's initializer and in a
#    plain statement, in a block and in a loop.  It wrote the OUTER one
#    (IO-Compress's `LexFile->new(my $in)` after an outer `$in = ''` croaked
#    "NO!!!!"; an inner `open my $fh` re-opened the outer handle).
test_wm('an embedded my shadows an outer same-name lexical (#4625)', <<'PERL');
sub L::new { shift; foreach (@_) { print defined $_ ? "D " : "U "; $_ = "x" } bless [@_], 'L' }
sub f {
    my $in; $in = '';
    { my $lex = L->new(my $in); print "1 $in\n"; }
    print "2 [$in]\n";
    for my $k (1 .. 2) { my $l = L->new(my $in); print "3 $k $in\n" }
    { L->new(my $in); print "4 $in\n"; }
    print "5 [$in]\n";
    open my $fh, '<', '/dev/null'; my $f1 = $fh;
    { open my $fh, '<', '/dev/null'; print "6 ", ($fh == $f1 ? "same" : "diff"), "\n"; }
    print "7 ", ($fh == $f1 ? "same" : "diff"), "\n";
}
f();
my $n = 5;
{ my $l = L->new(my $n); print "8 $n\n" }
print "9 $n\n";
sub g { $_[0] }
sub h { my $s = "a"; my @c; for my $i (1 .. 2) { push @c, sub { $s }; g(my $s = $i); push @c, sub { $s } } join ",", map { $_->() } @c }
print "10 ", h(), "\n";
sub m2 { my @a = (1, 2); { my $c = g(my @a = (3)); print "11 $c @a\n"; } "@a" }
print "12 ", m2(), "\n";
PERL

# 9. #4641 (s536e): the FILE-level embedded-`my` veto asks the BINDER whether a
#    named sub uses THIS binding -- a sub's own `@d` / `%d` / `&d` (another
#    sigil) and a sub defined BEFORE the declaration (it reads the global) no
#    longer veto, so the loop's `my $d` / `my $q` is fresh per iteration.  The
#    Capture-Tiny shape (#199) still shares: a later named sub uses the handle.
test_wm('the file-level embedded-my veto keys on the binding, not the bare name (#4641)', <<'PERL');
sub h { my @d = @_; my %d = (k => 1); scalar(@d) + keys(%d) }
sub k { &d() } sub d { 4 }
my @w; for my $i (1 .. 2) { my $c = my $d = 0; push @w, sub { ++$d }; $w[-1]->() for 1 .. $i }
print "10 ", join(",", map { $_->() } @w), " ", h(1), k(), "\n";
my @x; for my $i (1 .. 2) { foo(my $q = 0); push @x, sub { ++$q }; $x[-1]->() for 1 .. $i }
print "12 ", join(",", map { $_->() } @x), "\n";
sub foo { $_[0] } sub kk { my @q; }
our $g = "G";
sub before { "b=$g" }
foo(my $g = "L");
print before(), " $g\n";
open my $fh, '<', '/dev/null'; sub nf { defined(fileno $fh) ? "open" : "closed" }
print nf(), "\n";
PERL

# 10. #4642 (s536e): an embedded `my` its own statement mentions again -- the
#     other mentions read the OUTER variable (a `my` is visible only after its
#     statement) -- is renamed, so its let shadows nothing and the outer
#     variable is not written: element, `$#a` and interpolated mentions, a
#     package global, a loop, a closure per iteration, a string eval after it.
test_wm('an embedded my re-mentioned by its statement reads the outer variable (#4642)', <<'PERL');
sub f { my @env = ("A=1", "B=2", "A=3"); { chomp(my @env = grep { s/^A=// } @env); print "1 @env\n"; } print "2 ", scalar(@env), "\n"; }
f();
sub h { my $x = 5; { foo(my $x = $x + 1); print "4 $x\n" } print "5 $x\n" } sub foo { $_[0] } h();
sub g { my @a = (1, 2, 3); { push(my @a, $a[0] * 10, scalar(@a), $#a); print "6 @a\n"; } print "7 @a\n"; } g();
our @gl = (4, 5);
{ chomp(my @gl = map { "$_\n" } @gl); print "8 @gl\n"; }
print "9 @gl\n";
my @w; my $q = 10;
for my $i (1 .. 2) { foo(my $q = $q + $i); push @w, sub { ++$q }; }
print "10 ", join(",", map { $_->() } @w), " $q\n";
sub e { my $v = 1; { foo(my $v = $v + 1); print "11 ", eval('$v'), "\n"; } print "12 ", eval('$v'), "\n" } e();
sub hh { my %h = (a => 1); { foo(my %h = (b => $h{a} + 1)); print "13 ", join(",", %h), "\n"; } print "14 ", join(",", %h), "\n" } hh();
PERL

# 11. #6970: the same rule for every sigil and every way of KEEPING the
#     variable -- a reference, an element's reference, a closure over an array,
#     an alias in a callee's @_, a foreach / map alias, a string eval -- and a
#     condition `my` that its round does not assign starts empty.
test_wm('while-condition my: a kept variable is fresh for every sigil (#6970)', <<'PERL');
our @o; my @d; my @q;
sub show { print shift, " ", join('|', map { ref eq 'ARRAY' ? "[@$_]" : ref eq 'HASH' ? join('=', %$_) : ref eq 'CODE' ? $_->() : $$_ // 'u' } @o), "\n"; @o = (); @d = ([1, 5], [2, 6]); @q = (3, 4) }
show(0);
while (my @r = @{ shift @d || [] }) { push @o, \@r } show(1);
while (my $x = shift @q) { push @o, \$x } show(2);
while (my ($k, @r) = @{ shift @d || [] }) { push @o, \$k, \@r } show(3);
while (my @r = @{ shift @d || [] }) { push @o, sub { "@r" } } show(4);
while (my %r = @{ shift @d || [] }) { push @o, \%r } show(5);
while (my @r = @{ shift @d || [] }) { push @o, \$r[0], \(@r) } show(6);
while (my @r = @{ shift @d || [] }) { push @o, \$_ for @r } show(7);
sub keep { push @o, \$_[0] }
while (my $x = shift @q) { keep($x) } show(8);
while (my $x = shift @q) { push @o, map { \$_ } $x } show(9);
while (my $x = shift @q) { eval 'push @o, \$x; 1' or die } show(10);
my $redo = 0;
while (my $x = shift @q) { push @o, \$x; $x .= "b"; redo if !$redo++ } continue { $x .= "c"; push @o, \$x } show(11);
until (!(my $x = shift @q)) { push @o, \$x } show(12);
while (my @r = @{ shift @d || [] }) { while (my $e = shift @r) { push @o, \$e } } show(13);
my $txt = "l1\nl2\n"; open my $fh, '<', \$txt;
while (defined(my $line = <$fh>)) { chomp $line; push @o, \$line } show(14);
my $i = 0; while ($i++ < 3 and ($i > 9 or 1 and not my $y)) { $y .= "a$i"; print "15 $y\n" }
for (my $j = 0; $j < 3; $j++) { push @o, \$j } show(16);
sub f { my @d = ([1, 2], [3, 4]); my @l; while (my @r = @{ shift @d || [] }) { push @l, \@r } join '|', map { "@$_" } @l } print "17 ", f(), "\n";
PERL

done_testing();
